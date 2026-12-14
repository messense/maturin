//! Shared wheel repair infrastructure.
//!
//! This module contains the [`WheelRepairer`] trait and the shared utilities
//! for preparing external libraries for grafting into wheels.
//!
//! Platform-specific implementations live in:
//! - [`super::linux::ElfRepairer`]
//! - [`super::macos::MacOSRepairer`]

use crate::artifact::BuildArtifact;
use crate::util::hash_file;
use anyhow::{Context, Result};
use std::borrow::Borrow;
use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::{Path, PathBuf};

use fs_err as fs;

/// A build artifact bundled with the external shared libraries it depends on.
///
/// Keeps the artifact and its per-artifact dependency list together so they
/// cannot accidentally get out of sync when passed through the wheel-writing
/// pipeline.
#[derive(Debug)]
pub struct AuditedArtifact {
    /// The build artifact.
    pub artifact: BuildArtifact,
    /// Whether this artifact is an executable rather than an extension module.
    pub is_bin: bool,
    /// External shared libraries this artifact depends on that must be
    /// bundled into the wheel.
    pub external_libs: Vec<lddtree::Library>,
    /// **Universal2 only**: CPU architectures that require each library.
    ///
    /// Maps library realpath to the set of architectures (e.g., "arm64", "x86_64")
    /// that depend on it. Used during wheel repair to verify grafted dylibs
    /// contain all necessary architecture slices.
    ///
    /// Empty for single-arch builds and Linux builds.
    ///
    /// Note: Universal2 support may be removed when Apple drops x86_64 support
    pub arch_requirements: HashMap<PathBuf, HashSet<String>>,
}

impl Borrow<BuildArtifact> for AuditedArtifact {
    fn borrow(&self) -> &BuildArtifact {
        &self.artifact
    }
}

/// A library prepared for grafting into a wheel.
///
/// Created by [`prepare_grafted_libs`] with a hash-suffixed filename and a
/// writable temporary copy ready for platform-specific patching.
#[derive(Debug)]
pub struct GraftedLib {
    /// Original library name as it appears in dependency records.
    /// For ELF this is a leaf name like `libfoo.so.1`.
    /// For Mach-O this can be a full install name like `/usr/local/lib/libfoo.dylib`
    /// or `@rpath/libfoo.dylib`.
    pub original_name: String,
    /// New filename with hash suffix (e.g., `libfoo-ab12cd34.so.1`)
    pub new_name: String,
    /// Path to the writable temporary copy (ready for patching).
    pub dest_path: PathBuf,
    /// This library's references to other grafted libraries, as
    /// referenced name → new filename.
    pub renames: BTreeMap<String, String>,
    /// Runtime library search paths from the original library.
    pub rpath: Vec<String>,
    /// **Universal2 only**: CPU architectures that require this library.
    ///
    /// For universal2 macOS wheels, each architecture (arm64, x86_64) may have
    /// different dependencies. This field tracks which architectures actually
    /// need this library, so we can verify the grafted dylib contains (at least)
    /// those architectures.
    ///
    /// Empty for single-arch builds and Linux builds.
    ///
    /// Note: Universal2 support may be removed when Apple drops x86_64 support
    /// (expected ~2025-2026).
    pub required_archs: HashSet<String>,
}

/// Result of auditing a build artifact for external dependencies.
///
/// Contains the optional Linux platform policy (`Some` on Linux, `None` on
/// macOS/Windows or when auditwheel is skipped), discovered external libraries,
/// and (for universal2 macOS builds) architecture requirements.
#[derive(Debug)]
pub struct AuditResult {
    /// The determined Linux platform policy (e.g., manylinux/musllinux tag).
    /// Always `None` on non-Linux targets or when auditwheel is skipped.
    pub policy: Option<super::Policy>,
    /// External shared libraries that need to be bundled.
    pub external_libs: Vec<lddtree::Library>,
    /// **Universal2 only**: CPU architectures that require each library.
    ///
    /// Maps library realpath to the set of architectures (e.g., "arm64", "x86_64")
    /// that depend on it. Empty for single-arch builds and Linux builds.
    ///
    /// Note: Universal2 support may be removed when Apple drops x86_64 support
    pub arch_requirements: HashMap<PathBuf, HashSet<String>>,
}

impl AuditResult {
    /// Create an empty AuditResult with no policy and no external libraries.
    pub fn empty() -> Self {
        Self::new(Vec::new())
    }

    /// Create an AuditResult with no Linux policy (e.g., macOS or Windows).
    pub fn new(external_libs: Vec<lddtree::Library>) -> Self {
        Self {
            policy: None,
            external_libs,
            arch_requirements: HashMap::new(),
        }
    }

    /// Create an AuditResult carrying a resolved Linux policy.
    pub fn with_policy(policy: super::Policy, external_libs: Vec<lddtree::Library>) -> Self {
        Self {
            policy: Some(policy),
            external_libs,
            arch_requirements: HashMap::new(),
        }
    }
}

/// Wheel-internal paths for a single repair pass over all artifacts.
#[derive(Debug)]
pub struct RepairPaths<'a> {
    /// Shared graft directory, or the wheel root for top-level Windows extensions.
    pub libs_dir: &'a Path,
    /// Directory containing the extension module.
    pub extension_dir: &'a Path,
    /// Directory containing executables launched through a shim.
    pub scripts_dir: &'a Path,
}

impl RepairPaths<'_> {
    /// Only binaries that need grafted libraries are patched, and those are
    /// installed in platlib alongside the graft directory, not in `.data`.
    pub fn relative_libs_dir(&self, artifact: &AuditedArtifact) -> Result<PathBuf> {
        let from = if artifact.is_bin {
            self.scripts_dir
        } else {
            self.extension_dir
        };
        super::audit::relpath(self.libs_dir, from)
    }
}

/// What kind of in-place patching `WheelRepairer::patch` is being asked to
/// perform.
///
/// `Repair` is the wheel-build path: external libraries have been grafted
/// and the artifact's references / RPATH must be rewritten to point at the
/// bundled copies. `Editable` is the editable-install path: only the
/// runtime library search path is extended with the cargo target dirs so
/// the still-on-disk dependencies resolve at load time.
///
/// The discriminant is also used by `WheelRepairer::patch_required` to
/// predict, *before* any bytes are rewritten, which audited artifacts the
/// upcoming `patch` call will modify in place. The build pipeline uses
/// that prediction to keep a clean, unpatched copy at every artifact's
/// cargo output path (see `copy_back_cargo_outputs` in
/// `build_orchestrator/repair.rs` and #2969 / #3111).
#[derive(Debug)]
pub enum PatchKind<'a> {
    /// Wheel-build patching after `prepare_grafted_libs` has staged the
    /// external libraries.
    Repair {
        /// Libraries staged into a temporary directory ready to be added
        /// to the wheel and referenced from the patched artifacts.
        grafted: &'a [GraftedLib],
        /// For each audited artifact, in order, the libraries it references
        /// as referenced name → new filename.
        renames: &'a [BTreeMap<String, String>],
        /// Compute the relative RPATH / `@loader_path` per artifact.
        paths: RepairPaths<'a>,
    },
    /// Editable-install patching: extend the artifact's RPATH with the
    /// cargo target directories captured in `BuildArtifact::linked_paths`.
    Editable,
}

/// Platform-specific wheel repair operations.
///
/// Each platform (Linux/ELF, macOS/Mach-O) implements this trait to provide
/// its own dependency discovery and binary patching logic.
pub trait WheelRepairer {
    /// Audit an artifact for platform compliance and find external libraries
    /// that need to be bundled.
    ///
    /// Returns an [`AuditResult`] containing the platform policy, external
    /// library dependencies, and (for universal2) architecture requirements.
    fn audit(&self, artifact: &BuildArtifact, ld_paths: Vec<PathBuf>) -> Result<AuditResult>;

    /// Predict, per audited artifact, whether the next [`Self::patch`] call
    /// with the same `kind` will rewrite that artifact's bytes in place.
    ///
    /// Used by `add_external_libs` to reflink/copy the staged artifact back
    /// to its cargo output path *before* any in-place patching occurs, so
    /// cargo's incremental cache always sees the unpatched bytes (see
    /// #2969 / #3111).
    ///
    /// The default implementation is `!external_libs.is_empty()` for
    /// `Repair` and `false` for `Editable`. The `Repair` rule relies on
    /// the invariant that [`prepare_grafted_libs`] builds `grafted` from
    /// `audited.iter().flat_map(|a| &a.external_libs)`, so an artifact
    /// with empty `external_libs` is guaranteed to share no install
    /// names with the grafted set and is therefore left untouched by
    /// every current `patch` implementation. Repairers that touch
    /// artifacts beyond what their own `external_libs` would predict
    /// (e.g. an editable build with non-empty `linked_paths`) should
    /// override this.
    fn patch_required(&self, audited: &[AuditedArtifact], kind: &PatchKind<'_>) -> Vec<bool> {
        match kind {
            PatchKind::Repair { .. } => audited
                .iter()
                .map(|aa| !aa.external_libs.is_empty())
                .collect(),
            PatchKind::Editable => vec![false; audited.len()],
        }
    }

    /// Patch binary references in place.
    ///
    /// For [`PatchKind::Repair`], this runs after [`prepare_grafted_libs`]
    /// has copied and hash-renamed all external libraries. Implementations
    /// should:
    ///
    /// 1. Rewrite references in each artifact to point to the new names
    /// 2. Set appropriate metadata on grafted libraries (soname, install ID, etc.)
    /// 3. Update cross-references between grafted libraries
    /// 4. Perform any final steps (e.g., code signing on macOS)
    ///
    /// For [`PatchKind::Editable`], implementations should append the
    /// per-artifact `linked_paths` to the runtime library search path so
    /// that out-of-tree dependencies still resolve at load time. The
    /// default trait implementation is a no-op so non-Linux platforms get
    /// editable builds for free.
    ///
    /// Implementations must not modify the [`AuditedArtifact`] structs
    /// themselves — the per-artifact `staging` state is transitioned to
    /// `Patched` by the caller via `copy_back_cargo_outputs` *before*
    /// this method runs.
    fn patch(&self, audited: &[AuditedArtifact], kind: &PatchKind<'_>) -> Result<()>;

    /// Return a Python code snippet to prepend to `__init__.py` for runtime
    /// shared library discovery.
    ///
    /// `libs_dir_name` is the leaf directory name for bundled libraries (e.g.
    /// `"mypackage.libs"`). `depth` is the number of parent directories from
    /// the package's `__init__.py` to the site-packages root where `.libs/`
    /// lives.
    ///
    /// Returns `None` on platforms that don't need runtime patching:
    /// - Linux/ELF uses RPATH (`$ORIGIN`)
    /// - macOS/Mach-O uses `@loader_path`
    /// - Windows/PE needs `os.add_dll_directory()` injected into `__init__.py`
    fn init_py_patch(&self, _libs_dir_name: &str, _depth: usize) -> Option<String> {
        None
    }

    /// Return the wheel-internal directory name for grafted libraries.
    ///
    /// macOS uses `.dylibs` (matching delocate convention),
    /// Linux and Windows use `.libs` (matching auditwheel/delvewheel convention).
    fn libs_dir(&self, dist_name: &str) -> PathBuf {
        PathBuf::from(format!("{dist_name}.libs"))
    }
}

/// Libraries prepared for grafting, with the names each artifact and each
/// grafted library must rewrite.
pub struct GraftPlan {
    pub grafted: Vec<GraftedLib>,
    /// For each audited artifact, in order, its references to grafted
    /// libraries as referenced name → new filename.
    pub renames: Vec<BTreeMap<String, String>>,
    /// Original paths of the libraries that were copied.
    pub libs_copied: HashSet<PathBuf>,
}

/// Prepare external libraries for grafting into a wheel.
///
/// For each library:
/// 1. Resolves the real path on disk (fails if not found)
/// 2. Generates a hash-suffixed filename to avoid DLL hell
/// 3. Copies to `temp_dir` and makes the copy writable
///
/// Libraries with the same realpath or hashed filename share one copy.
/// Each artifact's references are resolved separately, because two
/// artifacts can find different files under one name, such as a build
/// script's library compiled once per Cargo target directory. Within one
/// artifact, which patching rewrites as a whole, or one grafted library, a
/// name must not refer to two different files.
///
/// The optional `arch_requirements` parameter is used for universal2 macOS builds
/// to track which CPU architectures require each library (by realpath). This
/// enables verification that grafted dylibs contain all necessary architecture
/// slices. For single-arch builds or Linux, pass `None`.
/// The optional `name_prefix` namespaces the grafted filename by distribution
/// (e.g. `<dist>-<stem>-<hash>.dll`) when libraries are placed at the wheel
/// root instead of a `<dist>.libs/` subdirectory, preventing two distributions
/// bundling the same DLL from colliding on uninstall.
pub fn prepare_grafted_libs(
    audited: &[AuditedArtifact],
    temp_dir: &Path,
    arch_requirements: Option<&HashMap<PathBuf, HashSet<String>>>,
    name_prefix: Option<&str>,
) -> Result<GraftPlan> {
    let mut grafted: Vec<GraftedLib> = Vec::new();
    let mut sources: Vec<&Path> = Vec::new();
    let mut libs_copied = HashSet::new();
    let mut realpath_to_idx = HashMap::new();
    let mut new_name_to_idx = HashMap::new();
    let mut renames = Vec::with_capacity(audited.len());
    let conflict = |name: &str, first: &Path, second: &Path| {
        anyhow::anyhow!(
            "Cannot repair wheel: library name '{name}' resolves to conflicting libraries '{}' and '{}'",
            first.display(),
            second.display()
        )
    };

    for artifact in audited {
        let mut by_name = HashMap::new();
        let mut artifact_renames = BTreeMap::new();
        for lib in &artifact.external_libs {
            let source_path = lib.realpath.as_deref().with_context(|| {
                format!(
                    "Cannot repair wheel, because required library {} could not be located.",
                    lib.path.display()
                )
            })?;
            let required_archs = arch_requirements.and_then(|reqs| reqs.get(source_path));

            let idx = if let Some(&idx) = realpath_to_idx.get(source_path) {
                idx
            } else {
                // Identical files at different paths can share a hashed filename.
                let new_name = hashed_lib_name_with_prefix(&lib.name, source_path, name_prefix)?;
                let idx = *new_name_to_idx
                    .entry(lib_name_key(&new_name))
                    .or_insert(grafted.len());
                realpath_to_idx.insert(source_path, idx);
                if idx == grafted.len() {
                    let dest_path = temp_dir.join(&new_name);
                    fs::copy(source_path, &dest_path)?;
                    // Make the copy writable so platform-specific tools can modify it.
                    let mut perms = fs::metadata(&dest_path)?.permissions();
                    #[allow(clippy::permissions_set_readonly_false)]
                    perms.set_readonly(false);
                    fs::set_permissions(&dest_path, perms)?;
                    libs_copied.insert(source_path.to_owned());
                    sources.push(source_path);
                    grafted.push(GraftedLib {
                        original_name: lib.name.clone(),
                        new_name,
                        dest_path,
                        renames: BTreeMap::new(),
                        rpath: Vec::new(),
                        required_archs: HashSet::new(),
                    });
                }
                idx
            };

            if let Some(previous) = by_name.insert(lib_name_key(&lib.name), idx)
                && previous != idx
            {
                return Err(conflict(&lib.name, sources[previous], source_path));
            }
            let existing = &mut grafted[idx];
            artifact_renames.insert(lib.name.clone(), existing.new_name.clone());
            for rpath in &lib.rpath {
                if !existing.rpath.contains(rpath) {
                    existing.rpath.push(rpath.clone());
                }
            }
            if let Some(reqs) = required_archs {
                existing.required_archs.extend(reqs.iter().cloned());
            }
        }

        // A grafted library finds its dependencies the way this artifact did.
        for lib in &artifact.external_libs {
            let idx = by_name[&lib_name_key(&lib.name)];
            for needed in &lib.needed {
                let Some(&dep) = by_name.get(&lib_name_key(needed)) else {
                    continue;
                };
                let new_name = grafted[dep].new_name.clone();
                if let Some(previous) = grafted[idx].renames.insert(needed.clone(), new_name)
                    && previous != grafted[dep].new_name
                {
                    let previous = new_name_to_idx[&lib_name_key(&previous)];
                    return Err(conflict(needed, sources[previous], sources[dep]));
                }
            }
        }
        renames.push(artifact_renames);
    }

    Ok(GraftPlan {
        grafted,
        renames,
        libs_copied,
    })
}

/// Match DLL names case-insensitively, even when cross-compiling.
fn lib_name_key(name: &str) -> String {
    if name
        .rsplit_once('.')
        .is_some_and(|(_, ext)| ext.eq_ignore_ascii_case("dll"))
    {
        name.to_ascii_lowercase()
    } else {
        name.to_owned()
    }
}

/// Extract the leaf filename from a library name.
///
/// Library names can be full paths on macOS (e.g., `/usr/local/lib/libfoo.dylib`
/// or `@rpath/libfoo.dylib`). This returns just the filename component.
pub(crate) fn leaf_filename(lib_name: &str) -> &str {
    Path::new(lib_name)
        .file_name()
        .and_then(|n| n.to_str())
        .unwrap_or(lib_name)
}

/// Generate a hash-suffixed filename for a library to avoid collisions.
///
/// Takes the leaf filename from `lib_name` (which may be a full path on macOS),
/// computes a short hash of the file content, and inserts it before the first
/// extension dot.
///
/// Examples:
/// - `libfoo.so.1` + hash `ab12cd34` → `libfoo-ab12cd34.so.1`
/// - `/usr/local/lib/libbar.dylib` + hash `ef56gh78` → `libbar-ef56gh78.dylib`
#[cfg(test)]
pub(crate) fn hashed_lib_name(lib_name: &str, lib_path: &Path) -> Result<String> {
    hashed_lib_name_with_prefix(lib_name, lib_path, None)
}

/// Like [`hashed_lib_name`], with an optional distribution prefix for libraries
/// placed directly at the wheel root (`<prefix>-<stem>-<hash><ext>`).
pub(crate) fn hashed_lib_name_with_prefix(
    lib_name: &str,
    lib_path: &Path,
    prefix: Option<&str>,
) -> Result<String> {
    let base = {
        let short_hash = &hash_file(lib_path)
            .with_context(|| format!("Failed to hash library {}", lib_path.display()))?[..8];

        let leaf = leaf_filename(lib_name);

        if let Some(pos) = leaf.find('.') {
            let (stem, ext) = leaf.split_at(pos);
            if stem.ends_with(&format!("-{short_hash}")) {
                leaf.to_string()
            } else {
                format!("{stem}-{short_hash}{ext}")
            }
        } else {
            format!("{leaf}-{short_hash}")
        }
    };

    Ok(match prefix {
        Some(prefix) if !base.starts_with(&format!("{prefix}-")) => format!("{prefix}-{base}"),
        _ => base,
    })
}

/// Log which libraries were grafted into the wheel.
pub fn log_grafted_libs(libs_copied: &HashSet<PathBuf>, libs_dir: &Path) {
    let mut grafted_paths: Vec<&PathBuf> = libs_copied.iter().collect();
    grafted_paths.sort();

    if libs_dir.as_os_str().is_empty() {
        eprintln!("🖨  Copied external shared libraries to wheel root:");
    } else {
        eprintln!(
            "🖨  Copied external shared libraries to package {} directory:",
            libs_dir.display()
        );
    }
    for lib_path in &grafted_paths {
        eprintln!("    {}", lib_path.display());
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;

    #[test]
    fn test_leaf_filename() {
        assert_eq!(leaf_filename("libfoo.so.1"), "libfoo.so.1");
        assert_eq!(leaf_filename("/usr/local/lib/libfoo.dylib"), "libfoo.dylib");
        assert_eq!(leaf_filename("@rpath/libfoo.dylib"), "libfoo.dylib");
    }

    #[test]
    fn test_hashed_lib_name() {
        let tmp_dir = tempfile::tempdir().unwrap();
        let lib_path = tmp_dir.path().join("libfoo.so.1");
        {
            let mut f = fs_err::File::create(&lib_path).unwrap();
            f.write_all(b"fake library content").unwrap();
        }
        let name = hashed_lib_name("libfoo.so.1", &lib_path).unwrap();
        // Should have format: libfoo-XXXXXXXX.so.1
        assert!(name.starts_with("libfoo-"));
        assert!(name.ends_with(".so.1"));
        assert_eq!(name.len(), "libfoo-".len() + 8 + ".so.1".len());

        // Idempotent: calling with already-hashed name should not double-hash
        let name2 = hashed_lib_name(&name, &lib_path).unwrap();
        assert_eq!(name, name2);
    }

    #[test]
    fn test_hashed_lib_name_macos_path() {
        let tmp_dir = tempfile::tempdir().unwrap();
        let lib_path = tmp_dir.path().join("libbar.dylib");
        {
            let mut f = fs_err::File::create(&lib_path).unwrap();
            f.write_all(b"fake dylib content").unwrap();
        }
        let name = hashed_lib_name("/usr/local/lib/libbar.dylib", &lib_path).unwrap();
        assert!(name.starts_with("libbar-"));
        assert!(name.ends_with(".dylib"));
    }

    #[test]
    fn test_hashed_lib_name_with_dist_prefix() {
        let dir = tempfile::tempdir().unwrap();
        let lib_path = dir.path().join("foo.dll");
        let mut f = fs_err::File::create(&lib_path).unwrap();
        f.write_all(b"same dll bytes").unwrap();

        let a = hashed_lib_name_with_prefix("foo.dll", &lib_path, Some("dist_a")).unwrap();
        let b = hashed_lib_name_with_prefix("foo.dll", &lib_path, Some("dist_b")).unwrap();
        assert!(a.starts_with("dist_a-foo-"));
        assert!(b.starts_with("dist_b-foo-"));
        assert_ne!(a, b);
    }

    fn library(name: &str, source: &Path, needed: &[&str]) -> lddtree::Library {
        lddtree::Library {
            name: name.to_string(),
            path: source.to_owned(),
            realpath: Some(source.to_owned()),
            needed: needed.iter().map(|n| n.to_string()).collect(),
            rpath: Vec::new(),
        }
    }

    fn audited_with_libs(external_libs: Vec<lddtree::Library>) -> AuditedArtifact {
        AuditedArtifact {
            is_bin: false,
            artifact: BuildArtifact {
                path: external_libs[0].path.with_extension("artifact"),
                import_lib_path: None,
                debuginfo_path: None,
                linked_paths: Vec::new(),
                thin_artifacts: Vec::new(),
                staging: crate::artifact::CargoOutputState::NotStaged,
            },
            external_libs,
            arch_requirements: HashMap::new(),
        }
    }

    fn audited_with_lib(name: &str, source: &Path) -> AuditedArtifact {
        audited_with_libs(vec![library(name, source, &[])])
    }

    #[test]
    fn test_prepare_grafted_libs_rejects_one_name_for_two_files_in_one_patch() {
        let src = tempfile::tempdir().unwrap();
        let first = src.path().join("first");
        let second = src.path().join("second");
        let shared = src.path().join("shared");
        fs::write(&first, b"first library").unwrap();
        fs::write(&second, b"second library").unwrap();
        fs::write(&shared, b"shared library").unwrap();
        // A library shared by both artifacts can reference only one copy.
        let sharing = |dependency: &Path| {
            audited_with_libs(vec![
                library("libshared.so", &shared, &["libanswer.so"]),
                library("libanswer.so", dependency, &[]),
            ])
        };

        for (name, audited) in [
            (
                "answer.dll",
                vec![audited_with_libs(vec![
                    library("Answer.DLL", &first, &[]),
                    library("answer.dll", &second, &[]),
                ])],
            ),
            // Universal2 slices are patched together.
            (
                "@rpath/libanswer.dylib",
                vec![audited_with_libs(vec![
                    library("@rpath/libanswer.dylib", &first, &[]),
                    library("@rpath/libanswer.dylib", &second, &[]),
                ])],
            ),
            ("libanswer.so", vec![sharing(&first), sharing(&second)]),
        ] {
            let dest = tempfile::tempdir().unwrap();
            let Err(err) = prepare_grafted_libs(&audited, dest.path(), None, None) else {
                panic!("{name} resolved to two files");
            };
            let err = err.to_string();
            assert!(err.contains(&format!("'{name}'")), "{err}");
            assert!(err.contains(first.to_str().unwrap()), "{err}");
            assert!(err.contains(second.to_str().unwrap()), "{err}");
        }
    }

    // A build script's library compiled in two Cargo target directories.
    #[test]
    fn test_prepare_grafted_libs_resolves_names_per_artifact() {
        let src = tempfile::tempdir().unwrap();
        let dest = tempfile::tempdir().unwrap();
        let path = |name: &str| {
            let path = src.path().join(name);
            fs::write(&path, name).unwrap();
            path
        };
        let (outer_a, answer_a) = (path("outer_a"), path("answer_a"));
        let (outer_b, answer_b) = (path("outer_b"), path("answer_b"));
        let audited = [
            audited_with_libs(vec![
                library("libouter.so", &outer_a, &["libanswer.so"]),
                library("libanswer.so", &answer_a, &[]),
            ]),
            audited_with_libs(vec![
                library("libouter.so", &outer_b, &["libanswer.so"]),
                library("libanswer.so", &answer_b, &[]),
            ]),
        ];
        let plan = prepare_grafted_libs(&audited, dest.path(), None, None).unwrap();
        assert_eq!(plan.grafted.len(), 4);
        let copy = |source: &str| {
            plan.grafted
                .iter()
                .find(|lib| fs::read_to_string(&lib.dest_path).unwrap() == source)
                .unwrap()
        };
        for (renames, side) in plan.renames.iter().zip(["a", "b"]) {
            let outer = copy(&format!("outer_{side}"));
            let answer = &copy(&format!("answer_{side}")).new_name;
            let expected = BTreeMap::from([
                ("libouter.so".to_owned(), outer.new_name.clone()),
                ("libanswer.so".to_owned(), answer.clone()),
            ]);
            assert_eq!(renames, &expected);
            let expected = BTreeMap::from([("libanswer.so".to_owned(), answer.clone())]);
            assert_eq!(outer.renames, expected);
        }
    }

    #[test]
    fn test_prepare_grafted_libs_deduplicates_realpaths_and_identical_dlls() {
        let src = tempfile::tempdir().unwrap();
        let dest = tempfile::tempdir().unwrap();
        let first = src.path().join("first");
        let second = src.path().join("second");
        fs::write(&first, b"same library").unwrap();
        fs::copy(&first, &second).unwrap();
        let audited = [
            audited_with_lib("Answer.DLL", &first),
            audited_with_lib("answer.dll", &second),
            audited_with_lib("alias.dll", &first),
            audited_with_lib("alias.dll", &second),
        ];
        let plan = prepare_grafted_libs(&audited, dest.path(), None, None).unwrap();
        assert_eq!(plan.libs_copied, HashSet::from([first]));
        assert_eq!(plan.grafted.len(), 1);
        let new_name = &plan.grafted[0].new_name;
        let names: Vec<_> = plan
            .renames
            .iter()
            .flat_map(|renames| renames.iter())
            .map(|(old, new)| {
                assert_eq!(new, new_name);
                old.as_str()
            })
            .collect();
        assert_eq!(
            names,
            ["Answer.DLL", "answer.dll", "alias.dll", "alias.dll"]
        );
    }

    #[test]
    fn test_prepare_grafted_libs_makes_readonly_source_writable() {
        let src_dir = tempfile::tempdir().unwrap();
        let dest_dir = tempfile::tempdir().unwrap();
        let src_lib = src_dir.path().join("libreadonly.so.1");
        fs_err::write(&src_lib, b"readonly shared library bytes").unwrap();
        let mut perms = fs_err::metadata(&src_lib).unwrap().permissions();
        perms.set_readonly(true);
        fs_err::set_permissions(&src_lib, perms).unwrap();

        let audited = [audited_with_lib("libreadonly.so.1", &src_lib)];
        let grafted = prepare_grafted_libs(&audited, dest_dir.path(), None, None)
            .unwrap()
            .grafted;
        assert_eq!(grafted.len(), 1);
        assert!(
            !fs_err::metadata(&grafted[0].dest_path)
                .unwrap()
                .permissions()
                .readonly(),
            "grafted copy must be writable for patchelf/install_name_tool"
        );
        fs_err::OpenOptions::new()
            .write(true)
            .open(&grafted[0].dest_path)
            .unwrap();

        // Restore write permission so TempDir cleanup succeeds on Windows too.
        let mut cleanup_perms = fs_err::metadata(&src_lib).unwrap().permissions();
        #[allow(clippy::permissions_set_readonly_false)]
        cleanup_perms.set_readonly(false);
        let _ = fs_err::set_permissions(&src_lib, cleanup_perms);
    }
}
