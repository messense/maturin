mod repair;

use self::repair::{finalize_staged_artifact, finalize_staged_artifacts};
use crate::auditwheel::{AuditedArtifact, Policy};
use crate::binding_generator::{
    BinBindingGenerator, BindingGenerator, CffiBindingGenerator, Pyo3BindingGenerator,
    UniFfiBindingGenerator, generate_binding,
};
use crate::compile::{
    compile_with_pgo, merge_out_dirs, missing_cdylib_error, warn_missing_py_init,
};
use crate::module_writer::{WheelWriter, add_data, write_pth};
use crate::pgo::{PgoContext, PgoPhase};
use crate::sbom::SbomData;
use crate::source_distribution::source_distribution;
use crate::target::{AuditWheelMode, PlatformTag, WheelTag, validate_wheel_filename_for_pypi};
use crate::ui;
use crate::util::zip_mtime;
use crate::{
    BridgeModel, BuildArtifact, BuildContext, BuiltArtifactTag, BuiltWheel, CompileTarget,
    Metadata24, PythonInterpreter, StableAbi, VirtualWriter, pyproject_toml::Format,
};
use anyhow::{Context, Result, anyhow, bail};
use cargo_metadata::CrateType;
use fs_err as fs;
use ignore::overrides::{Override, OverrideBuilder};
use itertools::Itertools;
use normpath::PathExt;
use pyo3_introspection::{introspect_cdylib, module_stub_files};
use std::collections::{BTreeSet, HashMap, HashSet};
use std::path::PathBuf;
use std::rc::Rc;
use tracing::instrument;

/// Orchestrates the build process using the data provided by [BuildContext].
///
/// This struct decouples the high-level build logic (the "verbs") from the
/// partitioned data contexts (the "nouns").
pub struct BuildOrchestrator<'a> {
    context: &'a BuildContext,
    pgo_phase: Option<PgoPhase>,
}

struct WheelInputs {
    audited: Vec<AuditedArtifact>,
    platform_tags: Vec<PlatformTag>,
    out_dirs: HashMap<String, PathBuf>,
}

impl<'a> BuildOrchestrator<'a> {
    /// Creates a new orchestrator for the given build context.
    pub fn new(context: &'a BuildContext) -> Self {
        Self {
            context,
            pgo_phase: None,
        }
    }

    fn with_pgo_phase(context: &'a BuildContext, phase: PgoPhase) -> Self {
        Self {
            context,
            pgo_phase: Some(phase),
        }
    }

    /// Returns the underlying build context.
    pub fn context(&self) -> &BuildContext {
        self.context
    }

    /// Checks which kind of bindings we have (pyo3 or cffi or bin) and calls the
    /// correct builder.
    #[instrument(skip_all)]
    pub fn build_wheels(&self) -> Result<Vec<BuiltWheel>> {
        if self.context.artifact.pgo_command.is_some() {
            ui::status!("🚀 Starting PGO build...");
            PgoContext::find_llvm_profdata()?;
        }
        let wheels = self.build_wheels_inner()?;
        if self.context.artifact.pgo_command.is_some() {
            ui::status!("🎉 PGO build complete!");
        }
        Ok(wheels)
    }

    /// Wrapper around a single wheel build that runs a PGO cycle if needed
    fn build_single_wheel<F>(
        &self,
        instrumentation_python: Option<&PythonInterpreter>,
        shared_sbom: &Option<SbomData>,
        build: F,
    ) -> Result<BuiltWheel>
    where
        F: for<'ctx> Fn(&BuildOrchestrator<'ctx>, &Option<SbomData>) -> Result<BuiltWheel>,
    {
        // Build-script package IDs and the SBOM must use the same dependency
        // graph as cargo rustc, including optional dependencies for this wheel.
        let mut scoped;
        let wheel;
        let sbom;
        let (orchestrator, sbom) = if self.has_conditional_targets() {
            scoped = self.context.clone();
            let options = scoped.cargo_options_for(instrumentation_python);
            scoped.project.cargo_metadata =
                crate::project_layout::ProjectResolver::resolve_cargo_metadata(
                    &scoped.project.manifest_path,
                    &options,
                )?
                .into();
            scoped.project.cargo_options = options;
            scoped.project.conditional_features.clear();
            sbom = SbomData::generate(&scoped)?;
            wheel = BuildOrchestrator::new(&scoped);
            (&wheel, &sbom)
        } else {
            (self, shared_sbom)
        };
        let Some(pgo_command) = orchestrator.context.artifact.pgo_command.clone() else {
            return build(orchestrator, sbom);
        };
        let instrumentation_python = instrumentation_python.context(
            "PGO builds require a Python interpreter. Please specify one with `--interpreter`.",
        )?;

        orchestrator.run_pgo_cycle(
            pgo_command,
            instrumentation_python,
            |instrumented| Ok(build(instrumented, sbom)?.path),
            |optimized| build(optimized, sbom),
        )
    }

    fn has_conditional_targets(&self) -> bool {
        let project = &self.context.project;
        !project.conditional_features.is_empty() && project.has_target_bindings()
    }

    /// Runs the shared PGO cycle: instrumented build, instrumentation, then optimized build.
    fn run_pgo_cycle<T, BuildInstrumented, BuildOptimized>(
        &self,
        pgo_command: String,
        instrumentation_python: &PythonInterpreter,
        build_instrumented_wheel: BuildInstrumented,
        build_optimized_wheels: BuildOptimized,
    ) -> Result<T>
    where
        BuildInstrumented: for<'ctx> FnOnce(&BuildOrchestrator<'ctx>) -> Result<PathBuf>,
        BuildOptimized: for<'ctx> FnOnce(&BuildOrchestrator<'ctx>) -> Result<T>,
    {
        let pgo_ctx = PgoContext::new(
            self.context.project.target_dir.join("maturin").join("pgo"),
            pgo_command,
        )?;

        ui::status!("📊 Phase 1/3: Building instrumented wheel...");
        let mut instrumented_ctx = self.clone_context_without_pgo();
        let instrumented_out =
            tempfile::TempDir::new().context("Failed to create temp dir for instrumented wheel")?;
        instrumented_ctx.artifact.out = instrumented_out.path().to_path_buf();

        let instrumented_orchestrator = BuildOrchestrator::with_pgo_phase(
            &instrumented_ctx,
            PgoPhase::Generate(pgo_ctx.profdata_dir_path().to_path_buf()),
        );
        let instrumented_wheel_path = build_instrumented_wheel(&instrumented_orchestrator)?;

        ui::status!("🔬 Phase 2/3: Running PGO instrumentation...");
        pgo_ctx.run_instrumentation(
            instrumentation_python,
            &instrumented_wheel_path,
            &self.context.project.project_layout.project_root,
            &self.context.project.pyproject_toml_path,
            self.context.project.pyproject_toml.as_ref(),
            &self.context.project.metadata24.requires_dist,
        )?;
        pgo_ctx.merge_profiles()?;

        ui::status!("⚡ Phase 3/3: Building PGO-optimized wheel...");
        let optimized_ctx = self.clone_context_without_pgo();
        let optimized_orchestrator = BuildOrchestrator::with_pgo_phase(
            &optimized_ctx,
            PgoPhase::Use(pgo_ctx.merged_profdata_path().to_path_buf()),
        );
        build_optimized_wheels(&optimized_orchestrator)
    }

    /// Standard wheel build pipeline (no PGO).
    #[instrument(skip_all)]
    pub(crate) fn build_wheels_inner(&self) -> Result<Vec<BuiltWheel>> {
        let sbom_data = if self.has_conditional_targets() {
            None
        } else {
            SbomData::generate(self.context)?
        };

        let interpreters: Vec<_> = self.context.python.interpreter.iter().collect();
        let wheels = match self.context.project.wheel_bridge() {
            BridgeModel::Bin(None) => vec![self.build_single_wheel(
                interpreters.first().copied(),
                &sbom_data,
                |orchestrator, sbom| orchestrator.build_bin_wheel(None, sbom),
            )?],
            BridgeModel::Bin(Some(..)) => {
                self.build_interpreter_wheels(&interpreters, &sbom_data)?
            }
            BridgeModel::PyO3(crate::PyO3 { stable_abi, .. }) => match stable_abi {
                Some(stable_abi) => self.build_stable_abi_wheels(stable_abi, &sbom_data)?,
                None => self.build_interpreter_wheels(&interpreters, &sbom_data)?,
            },
            BridgeModel::Cffi => vec![self.build_single_wheel(
                self.context.python.interpreter.first(),
                &sbom_data,
                |orchestrator, sbom| orchestrator.build_cffi_wheel(None, sbom),
            )?],
            BridgeModel::UniFfi => vec![self.build_single_wheel(
                interpreters.first().copied(),
                &sbom_data,
                |orchestrator, sbom| orchestrator.build_uniffi_wheel(None, sbom),
            )?],
        };

        self.validate_wheels_for_pypi(&wheels)?;

        Ok(wheels)
    }

    /// Validates built wheel filenames against PyPI platform tag rules when
    /// `--compatibility pypi` validation was requested.
    fn validate_wheels_for_pypi(&self, wheels: &[BuiltWheel]) -> Result<()> {
        if self.context.platform.pypi_validation {
            for wheel in wheels {
                let filename = wheel
                    .path
                    .file_name()
                    .and_then(|name| name.to_str())
                    .ok_or_else(|| anyhow!("Invalid wheel filename: {:?}", wheel.path))?;

                if let Err(error) = validate_wheel_filename_for_pypi(filename) {
                    bail!("PyPI validation failed: {}", error);
                }
            }
        }
        Ok(())
    }

    /// Clone the context with `pgo_command` disabled so PGO phases don't recurse.
    fn clone_context_without_pgo(&self) -> BuildContext {
        let mut ctx = self.context.clone();
        ctx.artifact.pgo_command = None;
        ctx
    }

    /// Builds a source distribution and returns the same metadata as [BuildOrchestrator::build_wheels]
    #[instrument(skip_all)]
    pub fn build_source_distribution(&self) -> Result<Option<BuiltWheel>> {
        fs::create_dir_all(&self.context.artifact.out)
            .context("Failed to create the target directory for the source distribution")?;

        match self.context.project.pyproject_toml.as_ref() {
            Some(pyproject) => {
                // `build --sdist` and `publish` unpack this archive before
                // selecting a wheel's interpreter. Include local dependencies
                // that any conditional feature can enable.
                let mut expanded;
                let project = &self.context.project;
                let project = if !project.conditional_features.is_empty()
                    && project.cargo_metadata.packages.iter().any(|pkg| {
                        pkg.source.is_none()
                            && pkg.dependencies.iter().any(|dep| dep.path.is_some())
                    }) {
                    expanded = project.clone();
                    let options = &mut expanded.cargo_options;
                    options.target = None;
                    options.features.extend(
                        project
                            .conditional_features
                            .iter()
                            .map(|f| f.feature.clone()),
                    );
                    expanded.cargo_metadata =
                        crate::project_layout::ProjectResolver::resolve_cargo_metadata(
                            &project.manifest_path,
                            options,
                        )?
                        .into();
                    &expanded
                } else {
                    project
                };
                let sdist_path = source_distribution(
                    project,
                    &self.context.artifact,
                    pyproject,
                    self.excludes(Format::Sdist)?,
                )
                .context("Failed to build source distribution")?;
                Ok(Some(BuiltWheel {
                    path: sdist_path,
                    tag: BuiltArtifactTag::Source,
                }))
            }
            None => Ok(None),
        }
    }

    /// Return the tags of the wheel that this build context builds.
    pub fn tags_from_bridge(&self) -> Result<Vec<WheelTag>> {
        let bridge = self.context.project.wheel_bridge();
        let platform_tags: &[PlatformTag] = if self.context.platform.platform_tag.is_empty() {
            &[PlatformTag::Linux]
        } else {
            &self.context.platform.platform_tag
        };
        let tags = match bridge {
            BridgeModel::PyO3(bindings) | BridgeModel::Bin(Some(bindings)) => {
                let interp = self
                    .context
                    .python
                    .interpreter
                    .first()
                    .context("no python interpreter resolved for tag computation")?;
                match bindings.stable_abi {
                    Some(stable_abi) => {
                        let platform = self.platform_tag_for(Some(interp), platform_tags)?;
                        let plan = self.plan_stable_abi_wheels(stable_abi);
                        let abi_tag = stable_abi.kind.wheel_tag();
                        let stable_abi_tag = plan.stable_abi.map(|(_, major, minor)| {
                            WheelTag::new([format!("cp{major}{minor}")], abi_tag, platform.clone())
                        });
                        // Some interpreters in this build may not support the selected stable ABI
                        // family, e.g. 3.14t when abi3t was selected for 3.15.
                        let version_specific_tags = plan
                            .version_specific
                            .iter()
                            .map(|interpreter| {
                                self.context
                                    .project
                                    .get_wheel_tag(interpreter, platform_tags)
                            })
                            .collect::<Result<Vec<_>>>()?;
                        let tags = stable_abi_tag
                            .into_iter()
                            .chain(version_specific_tags)
                            .collect::<Vec<_>>();
                        if tags.is_empty() {
                            bail!("No compatible Python interpreters found for stable ABI build");
                        }
                        tags
                    }
                    None => self
                        .context
                        .python
                        .interpreter
                        .iter()
                        .map(|python| self.context.project.get_wheel_tag(python, platform_tags))
                        .collect::<Result<Vec<_>>>()?,
                }
            }
            BridgeModel::Bin(None) | BridgeModel::Cffi | BridgeModel::UniFfi => {
                vec![self.get_universal_tag(platform_tags)?]
            }
        };
        Ok(tags)
    }

    fn add_pth(&self, writer: &mut VirtualWriter<WheelWriter>) -> Result<()> {
        if self.context.project.editable {
            write_pth(
                writer,
                &self.context.project.project_layout,
                &self.context.project.metadata24,
            )?;
        }
        Ok(())
    }

    fn excludes(&self, format: Format) -> Result<Override> {
        let project_dir = match self.context.project.pyproject_toml_path.normalize() {
            Ok(pyproject_toml_path) => pyproject_toml_path.into_path_buf(),
            Err(_) => self
                .context
                .project
                .manifest_path
                .normalize()?
                .into_path_buf(),
        };
        let project_root = project_dir
            .parent()
            .context("Project manifest path has no parent directory")?;
        let mut excludes = OverrideBuilder::new(project_root);
        if let Some(pyproject) = self.context.project.pyproject_toml.as_ref()
            && let Some(glob_patterns) = &pyproject.exclude()
        {
            for glob in glob_patterns
                .iter()
                .filter_map(|glob_pattern| glob_pattern.targets(format))
            {
                excludes.add(glob)?;
            }
        }
        // Ignore sdist output files so that we don't include them in the sdist
        if matches!(format, Format::Sdist)
            && let Some(glob_pattern) = sdist_output_exclude_pattern(
                project_root,
                &self.context.artifact.out,
                &self.context.project.metadata24.get_distribution_escaped(),
            )
        {
            excludes.add(&glob_pattern)?;
        }
        Ok(excludes.build()?)
    }

    /// Platform tags for stable ABI and universal wheels, which are not tagged
    /// through `PythonInterpreter::get_wheel_tag`. Native Cygwin still uses the
    /// interpreter's `sysconfig.get_platform()`, the only tag Cygwin's pip accepts.
    fn platform_tag_for(
        &self,
        interpreter: Option<&PythonInterpreter>,
        platform_tags: &[PlatformTag],
    ) -> Result<BTreeSet<String>> {
        let target = &self.context.project.target;
        if target.is_cygwin()
            && !target.cross_compiling()
            && let Some(platform) = interpreter
                .and_then(|interpreter| interpreter.probe.as_ref())
                .and_then(|probe| probe.platform.clone())
        {
            return Ok(BTreeSet::from([platform]));
        }
        self.context.project.get_platform_tag(platform_tags)
    }

    /// Returns the universal Python 3 wheel tag for the given platform tags.
    fn get_universal_tag(&self, platform_tags: &[PlatformTag]) -> Result<WheelTag> {
        let platform =
            self.platform_tag_for(self.context.python.interpreter.first(), platform_tags)?;
        Ok(WheelTag::new(
            ["py3".to_string()],
            ["none".to_string()],
            platform,
        ))
    }

    /// Returns user-specified platform tags, or falls back to the auditwheel
    /// policy tag (or `PlatformTag::Linux` on non-Linux / skipped builds) when
    /// no explicit tags were provided.
    fn resolve_platform_tags(&self, policy: Option<&Policy>) -> Vec<PlatformTag> {
        if self.context.platform.platform_tag.is_empty() {
            vec![policy.map_or(PlatformTag::Linux, Policy::platform_tag)]
        } else {
            self.context.platform.platform_tag.clone()
        }
    }

    /// Partitions resolved interpreters into the optional stable-ABI wheel
    /// (its matching interpreters and resolved minimum `(major, minor)` version)
    /// and any remaining interpreters that fall back to version-specific wheels.
    fn plan_stable_abi_wheels(&self, stable_abi: StableAbi) -> StableAbiWheelPlan<'_> {
        let min_version = stable_abi.version.min_version();
        // With mixed abi3 and abi3t features, selecting abi3t for a 3.15+
        // interpreter intentionally sends older interpreters to version-specific wheels.
        let bridge = self.context.project.bridge();
        let (stable_abi_interps, version_specific): (Vec<_>, Vec<_>) = self
            .context
            .python
            .interpreter
            .iter()
            .partition(|interp| bridge.is_stable_abi_for_interpreter(interp));
        let stable_abi = stable_abi_interps.first().copied().map(|first| {
            let (major, minor) = min_version.unwrap_or((first.major as u8, first.minor as u8));
            (stable_abi_interps, major, minor)
        });
        StableAbiWheelPlan {
            stable_abi,
            version_specific,
        }
    }

    /// Build at most one stable ABI wheel, with non-matching interpreters
    /// falling back to version-specific wheels.
    #[instrument(skip_all)]
    pub(crate) fn build_stable_abi_wheels(
        &self,
        stable_abi: &StableAbi,
        sbom_data: &Option<SbomData>,
    ) -> Result<Vec<BuiltWheel>> {
        let plan = self.plan_stable_abi_wheels(*stable_abi);

        if plan.stable_abi.is_none() && plan.version_specific.is_empty() {
            if let Some((major, minor)) = stable_abi.version.min_version() {
                bail!(
                    "No Python interpreters found for {} build (minimum version >= {}.{}). \
                     Please install a compatible Python interpreter or specify one with `--interpreter`.",
                    stable_abi.kind,
                    major,
                    minor,
                );
            } else {
                bail!(
                    "No Python interpreters found for {} build. \
                     Please install a compatible Python interpreter or specify one with `--interpreter`.",
                    stable_abi.kind,
                );
            }
        }

        let mut built_wheels = Vec::new();
        if let Some((stable_abi_interps, major, minor)) = plan.stable_abi {
            let first = stable_abi_interps[0];
            built_wheels.push(self.build_single_wheel(
                Some(first),
                sbom_data,
                |orchestrator, sbom_data| {
                    orchestrator.build_pyo3_wheel_stable_abi(
                        &stable_abi_interps,
                        *stable_abi,
                        major,
                        minor,
                        sbom_data,
                    )
                },
            )?);
        }
        let version_specific_abi_interps = plan.version_specific;
        if !version_specific_abi_interps.is_empty() {
            let interp_names: HashSet<_> = version_specific_abi_interps
                .iter()
                .map(|interp| interp.to_string())
                .collect();
            ui::warning!(
                "⚠️ Warning: {} does not yet support {} so the build artifacts will be version-specific.",
                stable_abi.kind,
                interp_names.iter().join(", ")
            );
            built_wheels
                .extend(self.build_interpreter_wheels(&version_specific_abi_interps, sbom_data)?);
        }
        Ok(built_wheels)
    }

    /// Single shared wheel-writing pipeline used by extension and binary wheels.
    ///
    /// `metadata24` is a parameter because binary wheels write a locally mutated metadata copy.
    #[allow(clippy::too_many_arguments)]
    fn write_wheel_inner<F, G>(
        &self,
        tag: &WheelTag,
        metadata24: &Metadata24,
        audited: &mut [AuditedArtifact],
        python_interpreter: Option<&PythonInterpreter>,
        make_generator: F,
        sbom_data: &Option<SbomData>,
        out_dirs: &HashMap<String, PathBuf>,
    ) -> Result<PathBuf>
    where
        F: FnOnce(Rc<tempfile::TempDir>) -> Result<Option<G>>,
        G: BindingGenerator,
    {
        let file_options = self
            .context
            .artifact
            .compression
            .get_file_options()
            .last_modified_time(zip_mtime());
        let tag_string = tag.to_string();
        fs::create_dir_all(&self.context.artifact.out)
            .context("Failed to create the target directory for the wheels")?;
        let writer = WheelWriter::new(
            &tag_string,
            &self.context.artifact.out,
            metadata24,
            file_options,
        )?;
        let mut writer = VirtualWriter::new(writer, self.excludes(Format::Wheel)?);
        self.add_external_libs(&mut writer, audited, python_interpreter)?;

        let temp_dir = writer.temp_dir()?;
        let mut generator = make_generator(temp_dir)?;
        generate_binding(
            &mut writer,
            generator.as_mut(),
            self.context,
            audited,
            out_dirs,
        )
        .context("Failed to add the files to the wheel")?;

        self.add_pth(&mut writer)?;
        add_data(
            &mut writer,
            metadata24,
            self.context.project.project_layout.data.as_deref(),
        )?;

        SbomData::write(
            sbom_data.as_ref(),
            self.context,
            &mut writer,
            &metadata24.get_dist_info_dir(),
        )?;

        let wheel_path = writer.finish(
            metadata24,
            &self.context.project.project_layout.project_root,
            std::slice::from_ref(tag),
            self.context.artifact.pre_existing_metadata_dir.as_deref(),
        )?;
        finalize_staged_artifacts(audited);
        Ok(wheel_path)
    }

    /// The extension-wheel writing loop. Handles metadata generation, file compression,
    /// and writing the final .whl archive to the output directory.
    fn write_wheel<F, G>(
        &self,
        tag: &WheelTag,
        audited: &mut [AuditedArtifact],
        python_interpreter: Option<&PythonInterpreter>,
        make_generator: F,
        sbom_data: &Option<SbomData>,
        out_dirs: &HashMap<String, PathBuf>,
    ) -> Result<PathBuf>
    where
        F: FnOnce(Rc<tempfile::TempDir>) -> Result<G>,
        G: BindingGenerator,
    {
        self.write_wheel_inner(
            tag,
            &self.context.project.metadata24,
            audited,
            python_interpreter,
            |temp_dir| make_generator(temp_dir).map(Some),
            sbom_data,
            out_dirs,
        )
    }

    /// Writes a PyO3 wheel for a stable ABI (`abi3` or `abi3t`).
    #[allow(clippy::too_many_arguments)]
    fn write_pyo3_wheel_stable_abi(
        &self,
        stable_abi: StableAbi,
        python_interpreter: Option<&PythonInterpreter>,
        major: u8,
        min_minor: u8,
        audited: &mut [AuditedArtifact],
        platform_tags: &[PlatformTag],
        sbom_data: &Option<SbomData>,
        out_dirs: &HashMap<String, PathBuf>,
    ) -> Result<(PathBuf, WheelTag)> {
        let platform = self.platform_tag_for(python_interpreter, platform_tags)?;
        let abi_tag = stable_abi.kind.wheel_tag();
        let tag = WheelTag::new([format!("cp{major}{min_minor}")], abi_tag, platform);

        let path = self.write_wheel(
            &tag,
            audited,
            python_interpreter,
            |temp_dir| {
                Ok(Pyo3BindingGenerator::new_stable_abi(
                    stable_abi.kind,
                    (major, min_minor),
                    python_interpreter,
                    temp_dir,
                ))
            },
            sbom_data,
            out_dirs,
        )?;
        Ok((path, tag))
    }

    /// For abi3 and abi3t we only need to build a single wheel and we don't
    /// even need a python interpreter for it
    #[instrument(skip_all)]
    pub(crate) fn build_pyo3_wheel_stable_abi(
        &self,
        interpreters: &[&PythonInterpreter],
        stable_abi: StableAbi,
        major: u8,
        min_minor: u8,
        sbom_data: &Option<SbomData>,
    ) -> Result<BuiltWheel> {
        let python_interpreter = interpreters.first().copied();
        let mut inputs = self.compile_and_audit(python_interpreter)?;
        let (wheel_path, tag) = self.write_pyo3_wheel_stable_abi(
            stable_abi,
            python_interpreter,
            major,
            min_minor,
            &mut inputs.audited,
            &inputs.platform_tags,
            sbom_data,
            &inputs.out_dirs,
        )?;

        ui::status!(
            "📦 Built wheel for {} Python ≥ {}.{} to {}",
            stable_abi.kind,
            major,
            min_minor,
            wheel_path.display()
        );
        Ok(BuiltWheel {
            path: wheel_path,
            tag: BuiltArtifactTag::interpreter(tag.python().clone()),
        })
    }

    /// Writes a PyO3 wheel for a specific Python interpreter.
    fn write_pyo3_wheel(
        &self,
        python_interpreter: &PythonInterpreter,
        audited: &mut [AuditedArtifact],
        platform_tags: &[PlatformTag],
        sbom_data: &Option<SbomData>,
        out_dirs: &HashMap<String, PathBuf>,
    ) -> Result<(PathBuf, WheelTag)> {
        let tag = self
            .context
            .project
            .get_wheel_tag(python_interpreter, platform_tags)?;

        let path = self.write_wheel(
            &tag,
            audited,
            Some(python_interpreter),
            |temp_dir| {
                // An embedding binary can narrow the wheel tag without changing
                // the extension's own stable ABI and filename.
                if let Some(abi) = self
                    .context
                    .project
                    .bridge()
                    .stable_abi_for_interpreter(python_interpreter)
                {
                    let version = abi.version.min_version().unwrap_or((
                        python_interpreter.major as u8,
                        python_interpreter.minor as u8,
                    ));
                    Ok(Pyo3BindingGenerator::new_stable_abi(
                        abi.kind,
                        version,
                        Some(python_interpreter),
                        temp_dir,
                    ))
                } else {
                    Ok(Pyo3BindingGenerator::new_version_specific(
                        python_interpreter,
                        temp_dir,
                    ))
                }
            },
            sbom_data,
            out_dirs,
        )?;
        Ok((path, tag))
    }

    /// Compile, audit, and write a single PyO3 wheel for one interpreter.
    #[instrument(skip_all)]
    pub(crate) fn build_single_pyo3_wheel(
        &self,
        python_interpreter: &PythonInterpreter,
        sbom_data: &Option<SbomData>,
    ) -> Result<BuiltWheel> {
        let mut inputs = self.compile_and_audit(Some(python_interpreter))?;
        let (wheel_path, tag) = self.write_pyo3_wheel(
            python_interpreter,
            &mut inputs.audited,
            &inputs.platform_tags,
            sbom_data,
            &inputs.out_dirs,
        )?;
        Ok(BuiltWheel {
            path: wheel_path,
            tag: BuiltArtifactTag::interpreter(tag.python().clone()),
        })
    }

    /// Build one wheel per interpreter, using the project's extension layout.
    #[instrument(skip_all)]
    fn build_interpreter_wheels(
        &self,
        interpreters: &[&PythonInterpreter],
        sbom_data: &Option<SbomData>,
    ) -> Result<Vec<BuiltWheel>> {
        let mut wheels = Vec::new();
        for &python_interpreter in interpreters {
            let wheel = self.build_single_wheel(
                Some(python_interpreter),
                sbom_data,
                |orchestrator, sbom_data| match self.context.project.bridge() {
                    BridgeModel::PyO3(_) => {
                        orchestrator.build_single_pyo3_wheel(python_interpreter, sbom_data)
                    }
                    BridgeModel::Cffi => {
                        orchestrator.build_cffi_wheel(Some(python_interpreter), sbom_data)
                    }
                    BridgeModel::UniFfi => {
                        orchestrator.build_uniffi_wheel(Some(python_interpreter), sbom_data)
                    }
                    BridgeModel::Bin(_) => {
                        orchestrator.build_bin_wheel(Some(python_interpreter), sbom_data)
                    }
                },
            )?;
            ui::status!(
                "📦 Built wheel for {} {}.{}{} to {}",
                python_interpreter.interpreter_kind,
                python_interpreter.major,
                python_interpreter.minor,
                python_interpreter.abiflags,
                wheel.path.display()
            );
            wheels.push(wheel);
        }

        Ok(wheels)
    }

    /// Stage the requested output before another Cargo invocation can rebuild it
    /// with different linker settings (e.g. a binary depending on an rlib).
    #[instrument(skip_all)]
    fn compile_artifact(
        &self,
        python_interpreter: Option<&PythonInterpreter>,
        selected: &CompileTarget,
    ) -> Result<(BuildArtifact, HashMap<String, PathBuf>)> {
        let is_bin = selected.target.is_bin();
        let result = compile_with_pgo(
            self.context,
            python_interpreter,
            std::slice::from_ref(selected),
            self.pgo_phase.as_ref(),
        )
        .context(if is_bin {
            "Failed to build a binary through cargo"
        } else {
            "Failed to build a native library through cargo"
        })?;
        let mut artifact = extract_artifact(&result.artifacts, is_bin)?;

        self.stage_artifact(&mut artifact)?;

        if !is_bin && self.context.project.bridge.is_pyo3() {
            let _ = warn_missing_py_init(
                &artifact.path,
                &self.context.project.project_layout.extension_name,
            );
        }
        Ok((artifact, result.out_dirs))
    }

    /// Audit every output and choose the least portable policy required by any of them.
    fn compile_and_audit(
        &self,
        python_interpreter: Option<&PythonInterpreter>,
    ) -> Result<WheelInputs> {
        let mut audited = Vec::new();
        let mut policies = Vec::new();
        let mut out_dirs = HashMap::new();
        for selected in &self.context.project.compile_targets {
            let (artifact, dirs) = self.compile_artifact(python_interpreter, selected)?;
            merge_out_dirs(&mut out_dirs, &selected.target, dirs);
            let audit_result = self.auditwheel(
                &artifact,
                &self.context.platform.platform_tag,
                python_interpreter,
                &selected.bridge,
            )?;
            policies.extend(audit_result.policy);
            audited.push(AuditedArtifact {
                is_bin: selected.target.is_bin(),
                artifact,
                external_libs: audit_result.external_libs,
                arch_requirements: audit_result.arch_requirements,
            });
        }
        let policy = policies.iter().min_by_key(|p| p.priority);
        Ok(WheelInputs {
            audited,
            platform_tags: self.resolve_platform_tags(policy),
            out_dirs,
        })
    }

    /// Compiles a cdylib and builds a wheel for it.
    fn build_cdylib_wheel<F, G>(
        &self,
        runtime: Option<&PythonInterpreter>,
        make_generator: F,
        sbom_data: &Option<SbomData>,
    ) -> Result<BuiltWheel>
    where
        F: FnOnce(Rc<tempfile::TempDir>) -> Result<G>,
        G: BindingGenerator,
    {
        let mut inputs = self.compile_and_audit(runtime)?;
        let tag = match runtime {
            Some(interp) => self
                .context
                .project
                .get_wheel_tag(interp, &inputs.platform_tags)?,
            None => self.get_universal_tag(&inputs.platform_tags)?,
        };
        let wheel_path = self.write_wheel(
            &tag,
            &mut inputs.audited,
            runtime,
            make_generator,
            sbom_data,
            &inputs.out_dirs,
        )?;
        let tag = if runtime.is_some() {
            BuiltArtifactTag::interpreter(tag.python().clone())
        } else {
            ui::status!("📦 Built wheel to {}", wheel_path.display());
            BuiltArtifactTag::Universal
        };
        Ok(BuiltWheel {
            path: wheel_path,
            tag,
        })
    }

    /// Builds a wheel with cffi bindings
    #[instrument(skip_all)]
    fn build_cffi_wheel(
        &self,
        runtime: Option<&PythonInterpreter>,
        sbom_data: &Option<SbomData>,
    ) -> Result<BuiltWheel> {
        // CFFI runs on the build host, even if an embedding binary targets another interpreter.
        let host;
        let selected = runtime.or_else(|| self.context.python.interpreter.first());
        let interpreter = if selected.is_some_and(|interp| interp.executable().is_none()) {
            let target = &self.context.project.target;
            let executable = self
                .context
                .python
                .host_python
                .clone()
                .unwrap_or_else(|| target.get_python());
            host = PythonInterpreter::check_executable(executable, target, &BridgeModel::Cffi)?;
            host.as_ref()
        } else {
            selected
        }
        .context("A python interpreter is required for cffi builds but one was not provided")?;
        let wheel = self.build_cdylib_wheel(
            runtime,
            |temp_dir| {
                CffiBindingGenerator::new(interpreter, temp_dir)
                    .context("Failed to initialize Cffi binding generator")
            },
            sbom_data,
        )?;

        if !self
            .context
            .project
            .metadata24
            .requires_dist
            .iter()
            .any(|requirement| requirement.name.as_ref() == "cffi")
        {
            ui::warning!(
                "⚠️  Warning: missing cffi package dependency, please add it to pyproject.toml. \
                e.g: `dependencies = [\"cffi\"]`. This will become an error."
            );
        }

        Ok(wheel)
    }

    /// Builds a wheel with uniffi bindings
    #[instrument(skip_all)]
    fn build_uniffi_wheel(
        &self,
        runtime: Option<&PythonInterpreter>,
        sbom_data: &Option<SbomData>,
    ) -> Result<BuiltWheel> {
        self.build_cdylib_wheel(
            runtime,
            |_temp_dir| Ok(UniFfiBindingGenerator::default()),
            sbom_data,
        )
    }

    /// Internal implementation for writing a binary wheel.
    fn write_bin_wheel(
        &self,
        python_interpreter: Option<&PythonInterpreter>,
        audited: &mut [AuditedArtifact],
        platform_tags: &[PlatformTag],
        sbom_data: &Option<SbomData>,
        out_dirs: &HashMap<String, PathBuf>,
    ) -> Result<(PathBuf, WheelTag)> {
        if !self.context.project.metadata24.scripts.is_empty()
            && !self.context.project.has_target_bindings()
        {
            bail!("Defining scripts and working with a binary doesn't mix well");
        }

        if self.context.project.target.is_wasi() {
            ui::warning!("⚠️  Warning: wasi support is experimental");
            if !self.context.project.metadata24.entry_points.is_empty() {
                bail!("You can't define entrypoints yourself for a binary project");
            }

            if self.context.project.project_layout.python.is_some() {
                bail!("Sorry, adding python code to a wasm binary is currently not supported")
            }
        }

        let tag = match (self.context.project.bridge(), python_interpreter) {
            (BridgeModel::Bin(None), _) => self.get_universal_tag(platform_tags)?,
            (BridgeModel::Bin(Some(..)), Some(python_interpreter)) => self
                .context
                .project
                .get_wheel_tag(python_interpreter, platform_tags)?,
            _ => unreachable!(),
        };

        let mut metadata24 = self.context.project.metadata24.clone();
        BinBindingGenerator::prepare_metadata(&mut metadata24, self.context, audited)
            .context("Failed to add the files to the wheel")?;

        let path = self.write_wheel_inner(
            &tag,
            &metadata24,
            audited,
            python_interpreter,
            |_temp_dir| Ok(None::<BinBindingGenerator>),
            sbom_data,
            out_dirs,
        )?;
        Ok((path, tag))
    }

    /// Builds a wheel that contains a binary
    #[instrument(skip_all)]
    fn build_bin_wheel(
        &self,
        python_interpreter: Option<&PythonInterpreter>,
        sbom_data: &Option<SbomData>,
    ) -> Result<BuiltWheel> {
        let mut inputs = self.compile_and_audit(python_interpreter)?;

        let (wheel_path, tag) = self.write_bin_wheel(
            python_interpreter,
            &mut inputs.audited,
            &inputs.platform_tags,
            sbom_data,
            &inputs.out_dirs,
        )?;
        // Interpreter-bound binary wheels (pyo3-bin) carry a real python tag; pure
        // standalone bins remain universal (`py3`).
        let artifact_tag = if python_interpreter.is_some() {
            BuiltArtifactTag::interpreter(tag.python().clone())
        } else {
            ui::status!("📦 Built wheel to {}", wheel_path.display());
            BuiltArtifactTag::Universal
        };
        Ok(BuiltWheel {
            path: wheel_path,
            tag: artifact_tag,
        })
    }

    /// Generate stub files by building the project then extracting the stubs from the build output
    #[instrument(skip_all)]
    pub fn generate_stubs(&self) -> Result<HashMap<PathBuf, String>> {
        match self.context.project.bridge() {
            BridgeModel::PyO3(_) => {
                let python_interpreter = self.context.python.interpreter.first();
                let extension_name = &self.context.project.project_layout.extension_name;
                let extension = self
                    .context
                    .project
                    .compile_targets
                    .iter()
                    .find(|t| !t.target.is_bin())
                    .context("Missing PyO3 library target")?;
                let (artifact, _) = self.compile_artifact(python_interpreter, extension)?;
                let module_introspection = introspect_cdylib(&artifact.path, extension_name)
                    .context(
                        "Failed to introspect the built libraries to generate type stubs, \
                         have you enabled the \"experimental-inspect\" PyO3 Cargo feature?",
                    );
                finalize_staged_artifact(&artifact);
                Ok(module_stub_files(&module_introspection?))
            }
            _ => bail!("Stub generation is only possible in PyO3 projects"),
        }
    }
}

struct StableAbiWheelPlan<'a> {
    stable_abi: Option<(Vec<&'a PythonInterpreter>, u8, u8)>,
    version_specific: Vec<&'a PythonInterpreter>,
}

/// Escape characters that `globset` (used by `ignore::overrides::OverrideBuilder`)
/// interprets as glob syntax so a path segment is matched literally.
fn escape_globset_literal(segment: &str) -> String {
    let mut escaped = String::with_capacity(segment.len());
    for ch in segment.chars() {
        if matches!(ch, '*' | '?' | '[' | ']' | '{' | '}' | '\\') {
            escaped.push('\\');
        }
        escaped.push(ch);
    }
    escaped
}

/// Build an anchored `globset` exclude pattern matching `{dist}-*.tar.gz`
/// inside `out_dir` when `out_dir` resolves inside `project_root`.
///
/// Uses `out_dir.normalize()` directly (matching `SDistWriter::new`, which
/// runs after `build_source_distribution` creates `out_dir`) so relative paths
/// and symlinks (such as `alias/..`) resolve identically to the written archive.
fn sdist_output_exclude_pattern(
    project_root: &std::path::Path,
    out_dir: &std::path::Path,
    dist_escaped: &str,
) -> Option<String> {
    let abs_out = out_dir.normalize().ok()?.into_path_buf();
    let rel_out = abs_out.strip_prefix(project_root).ok()?;
    let mut parts = Vec::new();
    for component in rel_out.components() {
        match component {
            std::path::Component::CurDir => {}
            std::path::Component::Normal(seg) => {
                parts.push(escape_globset_literal(&seg.to_string_lossy()));
            }
            _ => return None,
        }
    }
    if parts.is_empty() {
        Some(format!("/{dist_escaped}-*.tar.gz"))
    } else {
        Some(format!("/{}/{dist_escaped}-*.tar.gz", parts.join("/")))
    }
}

pub(crate) fn should_use_bin_shim(
    auditwheel: AuditWheelMode,
    is_wasi: bool,
    has_external_libs: bool,
) -> bool {
    matches!(auditwheel, AuditWheelMode::Repair) && !is_wasi && has_external_libs
}

fn extract_artifact(
    artifacts: &[HashMap<CrateType, BuildArtifact>],
    is_bin: bool,
) -> Result<BuildArtifact> {
    if is_bin {
        artifacts
            .first()
            .and_then(|a| a.get(&CrateType::Bin))
            .cloned()
            .context("Cargo didn't build a binary")
    } else {
        artifacts
            .first()
            .and_then(|a| a.get(&CrateType::CDyLib))
            .cloned()
            .ok_or_else(|| missing_cdylib_error(None))
    }
}

#[cfg(test)]
pub(crate) mod tests;
