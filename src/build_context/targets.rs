//! Resolution of explicit `[[tool.maturin.targets]]` bindings.

use super::CompileTarget;
use crate::bridge::{CrateDependencies, find_target_bridge, scoped_dependency_features};
use crate::project_layout::ProjectResolver;
use crate::pyproject_toml::CargoTarget;
use crate::{Bindings, BridgeModel, BuildContext, TargetTriple};
use anyhow::{Context, Result, bail};
use cargo_metadata::{CrateType, Metadata, TargetKind};
use std::collections::{BTreeMap, HashMap, HashSet};

/// A selected target whose bindings may still depend on the interpreter.
#[derive(Clone, Debug)]
pub(crate) struct ResolvedTarget {
    pub target: cargo_metadata::Target,
    pub bridge: BridgeModel,
    /// Recheck auto-detection once Python-dependent Cargo features are known.
    pub inferred: bool,
}

impl From<ResolvedTarget> for CompileTarget {
    fn from(resolved: ResolvedTarget) -> Self {
        CompileTarget {
            target: resolved.target,
            bridge: resolved.bridge,
        }
    }
}

/// Match the complete list before applying CLI overrides. Cargo target indices
/// distinguish a bin and library with the same name, but identify a library
/// listed under two of its crate types as a duplicate.
///
/// An sdist enables every Cargo feature to collect optional sources, so a
/// PyO3 dependency there doesn't mean a binary needs explicit bindings.
pub(crate) fn resolve_targets(
    metadata: &Metadata,
    deps: &CrateDependencies,
    targets: &[CargoTarget],
    cli: Option<Bindings>,
    project: Option<Bindings>,
    sdist_only: bool,
) -> Result<Vec<ResolvedTarget>> {
    let root = metadata
        .root_package()
        .context("No root package found in cargo metadata")?;
    let mut selected = BTreeMap::new();
    for config in targets {
        let name = config.name.as_str();
        let mut matches = root.targets.iter().enumerate().filter(|(_, target)| {
            // Examples, tests and build scripts may also have crate type `bin`.
            config.matches(target)
                && target.kind.iter().any(|k| {
                    matches!(
                        k,
                        TargetKind::Bin
                            | TargetKind::CDyLib
                            | TargetKind::Lib
                            | TargetKind::DyLib
                            | TargetKind::RLib
                            | TargetKind::StaticLib
                    )
                })
        });
        let Some((index, _)) = matches.next() else {
            let kind = config
                .kind
                .map(CrateType::from)
                .map(|k| format!(" of kind `{k}`"))
                .unwrap_or_default();
            bail!(
                "No Cargo library or binary target named `{name}`{kind} in root package `{}`",
                root.name
            );
        };
        if matches.next().is_some() {
            bail!(
                "Cargo target `{name}` is ambiguous; specify `kind` in `[[tool.maturin.targets]]`"
            );
        }
        if selected.insert(index, config.bindings).is_some() {
            bail!("Duplicate Cargo target `{name}` in `[[tool.maturin.targets]]`");
        }
    }

    if let Some(bindings) = cli {
        if bindings == Bindings::Bin {
            selected.retain(|&i, _| root.targets[i].is_bin());
            if selected.is_empty() {
                bail!("`--bindings bin` requires a binary in `[[tool.maturin.targets]]`");
            }
        } else if selected.keys().all(|&i| root.targets[i].is_bin()) {
            bail!("`--bindings {bindings}` requires a library in `[[tool.maturin.targets]]`");
        }
    }

    // Keep Cargo's order regardless of the order in pyproject.toml.
    let mut resolved = Vec::with_capacity(selected.len());
    for (index, local) in selected {
        let target = &root.targets[index];
        let bindings = if target.is_bin() {
            local.or(sdist_only.then_some(Bindings::Bin))
        } else {
            if cli.is_none() && project == Some(Bindings::Bin) {
                bail!(
                    "Project `bindings = \"bin\"` conflicts with library target `{}`",
                    target.name
                );
            }
            cli.or(local).or(project)
        };
        let bridge = find_target_bridge(metadata, deps, target, bindings)
            .with_context(|| format!("Invalid bindings for Cargo target `{}`", target.name))?;
        resolved.push(ResolvedTarget {
            target: target.clone(),
            bridge,
            inferred: bindings.is_none(),
        });
    }
    Ok(resolved)
}

/// Discovery considers optional dependencies before Python is known. Only
/// infer bindings from those actually enabled for the selected interpreters.
pub(super) fn finalize_bindings(
    targets: &mut [ResolvedTarget],
    metadata: &Metadata,
    options: &crate::CargoOptions,
    conditional: &[crate::pyproject_toml::ConditionalFeature],
    interpreters: &[crate::PythonInterpreter],
) -> Result<()> {
    // Explicit `pyo3` libraries also accept pyo3-ffi. An optional pyo3
    // discovered for a binary need not be active for the library.
    let can_use_ffi =
        |t: &ResolvedTarget| !t.target.is_bin() && t.bridge.is_pyo3_crate(crate::PyO3Crate::PyO3);
    if !targets.iter().any(|t| t.inferred || can_use_ffi(t)) {
        return Ok(());
    }
    let mut seen = HashSet::new();
    for python in interpreters {
        let active = options.for_interpreter(conditional, python);
        if !seen.insert(active.features.clone()) {
            continue;
        }
        let features = scoped_dependency_features(metadata, &active, "normal,no-proc-macro")?;
        let deps = CrateDependencies::from_scoped_features(metadata, features)?;
        for selected in targets.iter_mut() {
            let binding = if selected.inferred {
                None
            } else if can_use_ffi(selected) && !deps.contains("pyo3") && deps.contains("pyo3-ffi") {
                Some(Bindings::PyO3Ffi)
            } else {
                continue;
            };
            let bridge = find_target_bridge(metadata, &deps, &selected.target, binding)?;
            // If any interpreter only has pyo3-ffi, retain that common
            // dependency regardless of the order of `-i` arguments.
            if seen.len() > 1
                && selected.bridge.is_pyo3_crate(crate::PyO3Crate::PyO3Ffi)
                && bridge.is_pyo3_crate(crate::PyO3Crate::PyO3)
                && deps.contains("pyo3-ffi")
            {
                continue;
            }
            // Conditional stable ABI versions are resolved separately below.
            if seen.len() > 1
                && !(bridge.is_pyo3() && selected.bridge.is_pyo3())
                && bridge != selected.bridge
            {
                bail!(
                    "Target `{}` has different bindings across interpreters; set its `bindings` explicitly or build with one `-i` at a time",
                    selected.target.name
                );
            }
            selected.bridge = bridge;
        }
    }
    Ok(())
}

/// `cargo metadata` includes dev dependencies and doesn't know about conditional
/// Python features. Query the normal graph once per distinct wheel feature set.
pub(super) fn validate_wheel_features(context: &BuildContext) -> Result<()> {
    let project = &context.project;
    let targets = &project.compile_targets;
    if !targets
        .iter()
        .any(|t| !t.target.required_features.is_empty() || t.bridge.is_pyo3())
    {
        return Ok(());
    }
    let bridge = project.wheel_bridge();
    let needs_dependencies = targets
        .iter()
        .any(|t| t.target.required_features.iter().any(|f| f.contains('/')));
    let triples: &[&str] = if project.universal2 {
        &["aarch64-apple-darwin", "x86_64-apple-darwin"]
    } else {
        &[project.target.target_triple()]
    };
    let mut seen = HashSet::new();
    let mut validate = |interpreter| -> Result<()> {
        let mut options = context.cargo_options_for(interpreter);
        if !seen.insert(options.features.clone()) {
            return Ok(());
        }
        for &triple in triples {
            options.target = Some(TargetTriple::Regular(triple.to_owned()));
            let features = scoped_dependency_features(
                &project.cargo_metadata,
                &options,
                "normal,no-proc-macro",
            )?;
            // Cargo also accepts required-features from build dependencies.
            // They must never determine how a Python binary links.
            let requirements = needs_dependencies
                .then(|| {
                    scoped_dependency_features(&project.cargo_metadata, &options, "normal,build")
                })
                .transpose()?;
            // A conditional feature can enable a previously absent optional dependency.
            let resolved;
            let metadata =
                if needs_dependencies && options.features != project.cargo_options.features {
                    resolved =
                        ProjectResolver::resolve_cargo_metadata(&project.manifest_path, &options)?;
                    &resolved
                } else {
                    &project.cargo_metadata
                };
            for selected in targets {
                validate_required_features(
                    metadata,
                    &selected.target,
                    requirements.as_ref().unwrap_or(&features),
                )?;
            }
            for selected in targets {
                validate_binding_features(&selected.target, &selected.bridge, &features)?;
            }
        }
        Ok(())
    };
    if !bridge.is_pyo3() {
        return validate(None);
    }
    let mut stable = false;
    for interpreter in &context.python.interpreter {
        // Only the first matching interpreter builds the stable ABI wheel.
        if bridge.is_stable_abi_for_interpreter(interpreter) {
            if stable {
                continue;
            }
            stable = true;
        }
        validate(Some(interpreter))?;
    }
    Ok(())
}

fn validate_required_features(
    metadata: &Metadata,
    target: &cargo_metadata::Target,
    features: &HashMap<(String, semver::Version), Vec<String>>,
) -> Result<()> {
    let name = &target.name;
    let root = metadata
        .root_package()
        .context("No root package found in cargo metadata")?;
    let enabled = |package: &cargo_metadata::Package, feature: &str| {
        features
            .get(&(package.name.to_string(), package.version.clone()))
            .is_some_and(|fs| fs.iter().any(|f| f == feature))
    };
    let required_enabled = |required: &str| {
        let Some((key, feature)) = required.split_once('/') else {
            return enabled(root, required);
        };
        // Cargo uses the dependency key here, not the [lib] name of the crate.
        let Some(node) = metadata
            .resolve
            .as_ref()
            .and_then(|r| r.nodes.iter().find(|n| n.id == root.id))
        else {
            return false;
        };
        root.dependencies.iter().any(|dep| {
            dep.kind != cargo_metadata::DependencyKind::Development
                && dep.rename.as_deref().unwrap_or(&dep.name) == key
                && node.deps.iter().any(|edge| {
                    let pkg = &metadata[&edge.pkg];
                    pkg.name.as_str() == dep.name
                        && edge
                            .dep_kinds
                            .iter()
                            .any(|k| k.kind == dep.kind && k.target == dep.target)
                        && dep
                            .rename
                            .as_ref()
                            .is_none_or(|alias| edge.name == alias.replace('-', "_"))
                        && dep.path.as_ref().map_or_else(
                            || dep.req == semver::VersionReq::STAR || dep.req.matches(&pkg.version),
                            |path| pkg.manifest_path.parent() == Some(path),
                        )
                        && enabled(pkg, feature)
                })
        })
    };
    let missing: Vec<_> = target
        .required_features
        .iter()
        .filter(|f| !required_enabled(f))
        .map(String::as_str)
        .collect();
    if !missing.is_empty() {
        bail!(
            "Cargo target `{name}` is missing required features: {}",
            missing.join(", ")
        );
    }
    Ok(())
}

fn validate_binding_features(
    target: &cargo_metadata::Target,
    bridge: &BridgeModel,
    features: &HashMap<(String, semver::Version), Vec<String>>,
) -> Result<()> {
    let name = &target.name;
    if let Some(pyo3) = bridge.pyo3()
        && !features.contains_key(&(pyo3.crate_name.to_string(), pyo3.version.clone()))
    {
        bail!(
            "Cargo target `{name}` requires the `{}` dependency for this interpreter",
            pyo3.crate_name
        );
    }
    if matches!(bridge, BridgeModel::Bin(Some(_))) {
        for lib in ["pyo3-ffi", "pyo3"] {
            if features.iter().any(|((package, _), fs)| {
                package == lib && fs.iter().any(|f| f == "extension-module")
            }) {
                bail!(
                    "The `{lib}/extension-module` feature prevents embedding Python in binary `{name}`. \
                     Disable it and use PyO3 >= 0.26 so maturin can enable extension-module \
                     linking only for the library, or set `bindings = \"bin\"` if the binary \
                     does not use Python."
                );
            }
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::Bindings::{Bin, Cffi, PyO3, PyO3Ffi, UniFfi};
    use crate::bridge::synthetic_metadata;
    use crate::pyproject_toml::CargoCrateType as Kind;
    use crate::{BridgeModel, CargoOptions, PyO3Crate};
    use serde_json::json;

    fn target(name: &str, kind: Option<Kind>, bindings: Option<Bindings>) -> CargoTarget {
        CargoTarget {
            name: name.into(),
            kind,
            bindings,
        }
    }

    fn mixed(dependencies: Vec<(&str, &str, Vec<&str>)>) -> Metadata {
        synthetic_metadata(
            json!([
                {"name": "ext", "kind": ["lib"], "crate_types": ["lib"], "src_path": "src/lib.rs"},
                {"name": "cli", "kind": ["bin"], "crate_types": ["bin"], "src_path": "src/main.rs"},
                {"name": "util", "kind": ["bin"], "crate_types": ["bin"], "src_path": "src/bin/util.rs"}
            ]),
            dependencies,
        )
    }

    #[test]
    fn library_precedence_and_cli_selection() {
        let metadata = mixed(vec![]);
        let deps = CrateDependencies::resolve(&metadata, &CargoOptions::default()).unwrap();
        let mut entries = [
            target("cli", None, Some(Bin)),
            target("ext", Some(Kind::Lib), None),
        ];
        let resolve = |targets: &[CargoTarget], cli, project| {
            resolve_targets(&metadata, &deps, targets, cli, project, false)
        };
        // Maturin builds a plain lib as a cdylib, even with bins present.
        assert_eq!(
            resolve(&entries, None, None).unwrap()[0].bridge,
            BridgeModel::Cffi
        );
        assert_eq!(
            resolve(&entries, None, Some(UniFfi)).unwrap()[0].bridge,
            BridgeModel::UniFfi
        );
        entries[1].bindings = Some(Cffi);
        assert_eq!(
            resolve(&entries, None, Some(UniFfi)).unwrap()[0].bridge,
            BridgeModel::Cffi
        );
        assert!(resolve(&entries, None, Some(Bin)).is_err());
        let both = resolve(&entries, Some(UniFfi), Some(Bin)).unwrap();
        assert_eq!(both[0].bridge, BridgeModel::UniFfi);
        assert_eq!(both[1].bridge, BridgeModel::Bin(None));
        assert!(resolve(&entries[..1], Some(Cffi), None).is_err());
        assert!(resolve(&entries[1..], Some(Bin), None).is_err());
        let bins = resolve(&entries, Some(Bin), None).unwrap();
        assert_eq!(bins.len(), 1);
        assert_eq!(bins[0].target.name, "cli");
    }

    #[test]
    fn library_detection_and_embedding_are_independent_of_target_order() {
        let metadata = mixed(vec![
            ("pyo3", "0.29.0", vec!["abi3-py39"]),
            ("pyo3-ffi", "0.29.0", vec![]),
        ]);
        let deps = CrateDependencies::resolve(&metadata, &CargoOptions::default()).unwrap();
        let mut entries = [
            target("ext", None, None),
            target("cli", None, Some(PyO3Ffi)),
            target("util", None, Some(Bin)),
        ];
        for _ in 0..2 {
            let all = resolve_targets(&metadata, &deps, &entries, None, None, false).unwrap();
            assert!(all[0].bridge.is_pyo3_crate(PyO3Crate::PyO3));
            assert!(all[0].bridge.has_stable_abi());
            assert!(all[1].bridge.is_bin());
            assert!(all[1].bridge.is_pyo3_crate(PyO3Crate::PyO3Ffi));
            assert!(!all[1].bridge.has_stable_abi());
            assert_eq!(all[2].bridge, BridgeModel::Bin(None));
            entries.reverse();
        }
        let bins = resolve_targets(&metadata, &deps, &entries, Some(Bin), None, false).unwrap();
        assert!(bins[0].bridge.is_pyo3_crate(PyO3Crate::PyO3Ffi));
        assert_eq!(bins[1].bridge, BridgeModel::Bin(None));
        // Depending on PyO3 doesn't tell whether a binary embeds Python.
        entries[1].bindings = None;
        let err = resolve_targets(&metadata, &deps, &entries, Some(Bin), None, false).unwrap_err();
        let message = format!("{err:#}");
        assert!(
            message.contains("`cli`") && message.contains("bindings = \"bin\""),
            "{message}"
        );
    }

    #[test]
    fn rejects_wrong_bindings_and_missing_embedding_dependencies() {
        let metadata = mixed(vec![("pyo3-ffi", "0.29.0", vec![])]);
        let deps = CrateDependencies::resolve(&metadata, &CargoOptions::default()).unwrap();
        for (name, binding) in [("ext", Bin), ("cli", Cffi), ("cli", UniFfi), ("cli", PyO3)] {
            let entries = [target(name, None, Some(binding))];
            let err = resolve_targets(&metadata, &deps, &entries, None, None, false).unwrap_err();
            assert!(err.to_string().contains(name), "{err:#}");
            assert!(format!("{err:#}").contains(binding.as_str()), "{err:#}");
        }
    }

    #[test]
    fn forced_extension_module_only_blocks_embedding() {
        let metadata = mixed(vec![
            ("pyo3", "0.29.0", vec![]),
            ("pyo3-ffi", "0.29.0", vec!["extension-module"]),
        ]);
        let deps = CrateDependencies::resolve(&metadata, &CargoOptions::default()).unwrap();
        let mut entries = [
            target("ext", None, Some(PyO3)),
            target("cli", None, Some(Bin)),
        ];
        let features = HashMap::from([
            (("pyo3".into(), semver::Version::new(0, 29, 0)), vec![]),
            (
                ("pyo3-ffi".into(), semver::Version::new(0, 29, 0)),
                vec!["extension-module".into()],
            ),
        ]);
        let validate = |entries: &[CargoTarget]| {
            let targets = resolve_targets(&metadata, &deps, entries, None, None, false).unwrap();
            targets
                .iter()
                .try_for_each(|t| validate_binding_features(&t.target, &t.bridge, &features))
        };
        validate(&entries).unwrap();
        for bindings in [Some(PyO3), Some(PyO3Ffi)] {
            entries[1].bindings = bindings;
            let err = validate(&entries).unwrap_err();
            assert!(
                format!("{err:#}").contains("pyo3-ffi/extension-module"),
                "{err:#}"
            );
        }
    }

    #[test]
    fn matches_only_unique_root_targets_by_crate_type() {
        let metadata = synthetic_metadata(
            json!([
                {"name":"same", "kind":["cdylib","rlib"], "crate_types":["cdylib","rlib"], "src_path":"src/lib.rs"},
                {"name":"same", "kind":["bin"], "crate_types":["bin"], "src_path":"src/main.rs"},
                {"name":"sample", "kind":["example"], "crate_types":["bin"], "src_path":"examples/sample.rs"}
            ]),
            vec![("other", "1.0.0", vec![])],
        );
        let deps = CrateDependencies::resolve(&metadata, &CargoOptions::default()).unwrap();
        let bin = target("same", Some(Kind::Bin), Some(Bin));
        let lib = target("same", Some(Kind::RLib), Some(Cffi));
        for (other, message) in [
            (target("same", None, Some(Bin)), "ambiguous"),
            (target("same", Some(Kind::Lib), None), "kind `lib`"),
            (target("same", Some(Kind::CDyLib), None), "Duplicate"),
            (target("sample", Some(Kind::Bin), None), "sample"),
            (target("other", None, None), "other"),
        ] {
            let err = resolve_targets(&metadata, &deps, &[lib.clone(), other], None, None, false)
                .unwrap_err();
            assert!(err.to_string().contains(message), "{err:#}");
        }
        let both = resolve_targets(&metadata, &deps, &[bin, lib], None, None, false).unwrap();
        assert_eq!(both[0].bridge, BridgeModel::Cffi);
        assert_eq!(both[1].bridge, BridgeModel::Bin(None));
    }

    #[test]
    fn required_dependency_features_use_the_direct_dependency() {
        let mut metadata = mixed(vec![
            ("pyo3", "0.29.0", vec!["auto-initialize"]),
            ("other", "1.0.0", vec!["missing"]),
        ]);
        metadata.resolve.as_mut().unwrap().nodes[0].deps[1].name = "my_alias".into();
        metadata.packages[0].dependencies = serde_json::from_value(json!([
            {"name": "pyo3", "req":"*", "kind":null, "optional":false, "uses_default_features":true, "features":[]},
            {"name": "other", "rename":"my-alias", "req":"*", "kind":null, "optional":false, "uses_default_features":true, "features":[]}
        ])).unwrap();
        let features = HashMap::from([
            (
                ("pyo3".into(), semver::Version::new(0, 29, 0)),
                vec!["auto-initialize".into()],
            ),
            (
                ("other".into(), semver::Version::new(1, 0, 0)),
                vec!["missing".into()],
            ),
        ]);
        for (requirement, enabled) in [
            ("pyo3/auto-initialize", true),
            ("pyo3/missing", false),
            ("my-alias/missing", true),
            ("other/missing", false),
        ] {
            metadata.packages[0].targets[1].required_features = vec![requirement.into()];
            let result =
                validate_required_features(&metadata, &metadata.packages[0].targets[1], &features);
            if enabled {
                result.unwrap();
            } else {
                assert!(result.unwrap_err().to_string().contains(requirement));
            }
        }
    }

    #[test]
    fn reports_only_missing_required_features() {
        let mut metadata = mixed(vec![]);
        metadata.packages[0].targets[1].required_features =
            vec!["enabled".into(), "tools".into(), "extra".into()];
        let features = HashMap::from([(
            ("my-ext".into(), semver::Version::new(0, 1, 0)),
            vec!["enabled".into()],
        )]);
        let err =
            validate_required_features(&metadata, &metadata.packages[0].targets[1], &features)
                .unwrap_err();
        assert!(
            err.to_string()
                .contains("`cli` is missing required features: tools, extra"),
            "{err:#}"
        );
    }
}
