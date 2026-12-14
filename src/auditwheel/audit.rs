use crate::target::Target;
use anyhow::{Context, Result, bail};
use std::path::{Path, PathBuf};

/// Whether a target can rely on a Python runtime at load time.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum PythonLinkage {
    Library,
    StandaloneBin,
    /// Embedding binaries and legacy binaries without per-target bindings.
    Allowed,
}

/// Recognize CPython and PyPy runtimes consistently in the standalone check,
/// the manylinux/musllinux policy checks, and the list of libraries to graft.
pub(super) fn is_elf_libpython(name: &str) -> bool {
    static ELF_PYTHON: std::sync::LazyLock<regex::Regex> = std::sync::LazyLock::new(|| {
        regex::Regex::new(r"^lib(?:python3(?:\.\d+[dmut]*)?|pypy3(?:\.\d+)?-c)\.so(?:\.\d+)*$")
            .unwrap()
    });
    ELF_PYTHON.is_match(super::repair::leaf_filename(name))
}

/// A standalone binary must not depend on the Python runtime, even when
/// repair is disabled: embedding Python changes the wheel's interpreter tag.
/// Check direct imports here; repair also checks the resolved dependencies.
pub(crate) fn check_standalone_bin(path: &Path) -> Result<()> {
    use goblin::Object;
    use goblin::mach::{Mach, SingleArch};

    let bytes = fs_err::read(path)?;
    let dll;
    let python = match Object::parse(&bytes) {
        Ok(Object::Elf(elf)) => elf
            .libraries
            .into_iter()
            .find(|name| is_elf_libpython(name)),
        Ok(Object::PE(pe)) => {
            dll = super::pe_patch::python_dll(&bytes, &pe)?;
            dll.as_deref()
        }
        Ok(Object::Mach(Mach::Binary(macho))) => return check_mach_bin(path, &macho),
        Ok(Object::Mach(Mach::Fat(fat))) => {
            for arch in &fat {
                if let SingleArch::MachO(macho) = arch? {
                    check_mach_bin(path, &macho)?;
                }
            }
            None
        }
        // Leave format errors to the platform audit, if enabled.
        _ => None,
    };
    if let Some(name) = python {
        return Err(standalone_python_error(path, name, None));
    }
    Ok(())
}

pub(super) fn standalone_python_error(path: &Path, name: &str, via: Option<&str>) -> anyhow::Error {
    let via = via.map(|lib| format!(" via `{lib}`")).unwrap_or_default();
    anyhow::anyhow!(
        "Standalone binary `{}` links the Python runtime (`{name}`){via}. \
         Set `bindings = \"pyo3\"` in its `[[tool.maturin.targets]]` entry to embed Python.",
        path.display()
    )
}

fn check_mach_bin(path: &Path, macho: &goblin::mach::MachO<'_>) -> Result<()> {
    if let Some(name) = macho.libs.iter().find(|name| is_macos_libpython(name)) {
        return Err(standalone_python_error(path, name, None));
    }
    // The companion cdylib needs -undefined dynamic_lookup. Those rustflags
    // also reach the executable, which has no host to resolve strong imports.
    const DYNAMIC_LOOKUP_ORDINAL: u16 = 0xfe;
    for entry in macho.symbols() {
        let (name, symbol) = entry?;
        if symbol.is_undefined() && symbol.n_desc >> 8 == DYNAMIC_LOOKUP_ORDINAL {
            if name.starts_with("_Py") || name.starts_with("__Py") {
                return Err(standalone_python_error(path, name, None));
            }
            if symbol.n_desc & goblin::mach::symbols::N_WEAK_REF == 0 {
                bail!(
                    "Standalone binary `{}` has unresolved symbol `{name}`",
                    path.display()
                );
            }
        }
    }
    Ok(())
}

/// Match CPython and PyPy dylibs and framework builds, including
/// free-threaded Python. This is also needed without the macOS repair feature.
pub(super) fn is_macos_libpython(name: &str) -> bool {
    if Path::new(name).components().any(|c| {
        matches!(
            c.as_os_str().to_str(),
            Some("Python.framework" | "PythonT.framework")
        )
    }) {
        return true;
    }
    let leaf = super::repair::leaf_filename(name);
    if let Some(rest) = leaf.strip_prefix("libpython3") {
        return rest.starts_with('.') || rest.starts_with("t.") || rest.starts_with("d.");
    }
    static PYPY: std::sync::LazyLock<regex::Regex> = std::sync::LazyLock::new(|| {
        regex::Regex::new(r"^libpypy3(?:\.\d+)?-c(?:\.\d+)*\.dylib$").unwrap()
    });
    PYPY.is_match(leaf)
}

/// Get sysroot path from target C compiler
///
/// Currently only gcc is supported, clang doesn't have a `--print-sysroot` option
pub fn get_sysroot_path(target: &Target) -> Result<PathBuf> {
    use std::process::{Command, Stdio};

    if let Some(sysroot) = std::env::var_os("TARGET_SYSROOT").filter(|v| !v.is_empty()) {
        return Ok(PathBuf::from(sysroot));
    }

    let host_triple = target.host_triple();
    let target_triple = target.target_triple();
    if host_triple != target_triple
        && (target.is_macos() || target.is_ios())
        && let Some(sdkroot) = std::env::var_os("SDKROOT").filter(|v| !v.is_empty())
    {
        return Ok(PathBuf::from(sdkroot));
    }
    if host_triple != target_triple {
        let mut build = cc::Build::new();
        build
            // Suppress cargo metadata for example env vars printing
            .cargo_metadata(false)
            // opt_level, host and target are required
            .opt_level(0)
            .host(host_triple)
            .target(target_triple);
        let compiler = build
            .try_get_compiler()
            .with_context(|| format!("Failed to get compiler for {target_triple}"))?;
        // Only GNU like compilers support `--print-sysroot`
        if !compiler.is_like_gnu() {
            return Ok(PathBuf::from("/"));
        }
        let path = compiler.path();
        let out = Command::new(path)
            .arg("--print-sysroot")
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .output()
            .with_context(|| format!("Failed to run `{} --print-sysroot`", path.display()))?;
        if out.status.success() {
            return parse_sysroot_output(&out.stdout);
        } else {
            bail!(
                "Failed to get the sysroot path: {}",
                String::from_utf8_lossy(&out.stderr).trim()
            );
        }
    }
    Ok(PathBuf::from("/"))
}

fn parse_sysroot_output(stdout: &[u8]) -> Result<PathBuf> {
    let sysroot = String::from_utf8(stdout.to_vec())
        .context("Failed to read the sysroot path")?
        .trim()
        .to_owned();
    if sysroot.is_empty() {
        Ok(PathBuf::from("/"))
    } else {
        Ok(PathBuf::from(sysroot))
    }
}

/// Compute the relative path from `from` to `to`.
///
/// Both inputs must be either absolute or relative — mixing them (e.g.
/// one absolute and one relative) would otherwise produce nonsense `..`
/// chains, since their components would never match and the entire `from`
/// tail would be turned into `..` segments. That feeds the RPATH math with
/// garbage, so reject it up front with a clear error.
pub fn relpath(to: &Path, from: &Path) -> Result<PathBuf> {
    let to_is_absolute = to.is_absolute();
    let from_is_absolute = from.is_absolute();
    if to_is_absolute != from_is_absolute {
        bail!(
            "cannot compute relative path between an absolute and a relative path: `{}` and `{}`",
            from.display(),
            to.display()
        );
    }
    let mut suffix_pos = 0;
    for (f, t) in from.components().zip(to.components()) {
        if f == t {
            suffix_pos += 1;
        } else {
            break;
        }
    }
    let mut result = PathBuf::new();
    for _ in from.components().skip(suffix_pos) {
        result.push("..");
    }
    for comp in to.components().skip(suffix_pos) {
        result.push(comp.as_os_str());
    }
    Ok(result)
}

#[cfg(test)]
mod tests {
    use super::{parse_sysroot_output, relpath};
    use pretty_assertions::assert_eq;
    use std::path::{Path, PathBuf};

    #[test]
    fn test_relpath() {
        let cases = [
            ("", "", ""),
            ("/", "/usr", ".."),
            ("/", "/usr/lib", "../.."),
            ("pkg.libs", "pkg", "../pkg.libs"),
        ];
        for (to, from, expected) in cases {
            let to = Path::new(to);
            let from = Path::new(from);
            let result = relpath(to, from).unwrap();
            assert_eq!(result, Path::new(expected));
        }
    }

    #[test]
    fn test_relpath_rejects_mixed_absolute_and_relative() {
        let abs = Path::new(if cfg!(windows) {
            r"C:\usr\lib"
        } else {
            "/usr/lib"
        });
        let rel = Path::new("pkg.libs");

        let err1 = relpath(abs, rel).unwrap_err();
        assert!(
            err1.to_string()
                .contains("cannot compute relative path between an absolute and a relative path"),
            "unexpected error: {err1}"
        );
        let err2 = relpath(rel, abs).unwrap_err();
        assert!(
            err2.to_string()
                .contains("cannot compute relative path between an absolute and a relative path"),
            "unexpected error: {err2}"
        );
    }

    #[test]
    fn test_parse_sysroot_output() {
        assert_eq!(parse_sysroot_output(b"").unwrap(), PathBuf::from("/"));
        assert_eq!(parse_sysroot_output(b"   \n").unwrap(), PathBuf::from("/"));
        assert_eq!(
            parse_sysroot_output(b"/opt/aarch64-sysroot\n").unwrap(),
            PathBuf::from("/opt/aarch64-sysroot")
        );
        assert!(parse_sysroot_output(&[0xff]).is_err());
    }
}
