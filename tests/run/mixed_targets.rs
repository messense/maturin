//! A wheel can contain both an extension and binaries with different Python requirements.
use crate::common::pep517::{Pep517Case, test_pep517};
use crate::common::{
    BuildTargetDir, VenvPipMode, check_installed, create_virtualenv, default_test_python,
    install_pip_packages, other::copy_dir_recursive,
};
use anyhow::Result;
use fs_err as fs;
use std::collections::BTreeSet;
use std::io::Read;
use std::path::{Path, PathBuf};
use std::process::Command;

const PACKAGE: &str = "test-crates/mixed-targets";

fn cpython_tag(embedding: bool) -> Result<Option<String>> {
    // abi3-py39 requires GIL-enabled CPython. Embedding additionally needs the
    // development library, not just a runnable Python or a versioned soname.
    let probe = indoc::indoc! {r#"
        import os, sys, sysconfig
        config = sysconfig.get_config_var
        if sys.version_info < (3, 9) or sys.implementation.name != 'cpython' or config('Py_GIL_DISABLED'):
            sys.exit()
        if sys.argv[1] == 'true' and sys.platform.startswith('linux'):
            if not os.path.isfile(os.path.join(config('LIBDIR'), config('LDLIBRARY'))):
                sys.exit()
        cp = f'cp{sys.version_info.major}{sys.version_info.minor}'
        flags = config('ABIFLAGS') or ('d' if config('Py_DEBUG') else '')
        print(f'{cp}-{cp}{flags}')
    "#};
    let output = Command::new(default_test_python())
        .args(["-c", probe, &embedding.to_string()])
        .output()?;
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    Ok(std::str::from_utf8(&output.stdout)?
        .lines()
        .next()
        .map(str::to_owned))
}

#[test]
fn pep517_editable() -> Result<()> {
    if cpython_tag(true)?.is_some() {
        test_pep517(&Pep517Case::new("pep517-mixed-targets", PACKAGE).editable())?;
    }
    Ok(())
}

#[test]
fn compile_accepts_a_subset_of_cargo_targets() -> Result<()> {
    use clap::Parser;

    if cpython_tag(true)?.is_none() {
        return Ok(());
    }
    let target = BuildTargetDir::shared(PACKAGE);
    let _lock = target.lock()?;
    let options = maturin::BuildOptions::try_parse_from([
        "build",
        "--manifest-path",
        "test-crates/mixed-targets/Cargo.toml",
        "--interpreter",
        default_test_python().to_str().unwrap(),
        "--target-dir",
        target.path().to_str().unwrap(),
    ])?;
    let context = options.into_build_context().build()?;
    let targets = &context.project.compile_targets;
    let runner = targets.iter().find(|t| t.target.name == "runner").unwrap();
    let result = maturin::compile(
        &context,
        context.python.interpreter.first(),
        std::slice::from_ref(runner),
    )?;
    assert_eq!(result.artifacts.len(), 1);
    let binary = &result.artifacts[0][&cargo_metadata::CrateType::Bin];
    assert_eq!(binary.path.file_stem().unwrap(), "runner");
    #[cfg(windows)]
    {
        let bytes = fs::read(&binary.path)?;
        let pe = goblin::pe::PE::parse(&bytes)?;
        let python = &context.python.interpreter[0];
        let version = format!("{}{}", python.major, python.minor);
        assert!(
            pe.libraries.iter().any(|lib| {
                let name = lib.to_ascii_lowercase();
                name.starts_with(&format!("python{version}."))
                    || name.starts_with(&format!("python{version}_d."))
                    || name.starts_with(&format!("libpython{}.{}.", python.major, python.minor))
            }),
            "{:?}",
            pe.libraries
        );
    }
    Ok(())
}

#[test]
fn pep517_sdist_collects_optional_features_without_enabling_them_for_linking() -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let manifest = package.join("Cargo.toml");
    let mut contents = fs::read_to_string(&manifest)?;
    contents.push_str("\n[features]\nextension-module = [\"pyo3/extension-module\"]\n");
    fs::write(manifest, contents)?;
    let output = Command::new(env!("CARGO_BIN_EXE_maturin"))
        .current_dir(&package)
        .args(["pep517", "write-sdist", "--sdist-directory"])
        .arg(tmp.path())
        .output()?;
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(tmp.path().join("mixed_targets-0.1.0.tar.gz").is_file());

    let output = Command::new(env!("CARGO_BIN_EXE_maturin"))
        .current_dir(package)
        .args(["build", "--features", "extension-module"])
        // The default interpreter may be PyPy, which cannot embed Python.
        .args([
            "--target",
            if cfg!(windows) {
                "x86_64-unknown-linux-gnu"
            } else {
                "x86_64-pc-windows-msvc"
            },
        ])
        .args(["-i", "3.11"])
        .output()?;
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success());
    assert!(
        stderr.contains("runner")
            && stderr.contains("extension-module` feature prevents embedding"),
        "{stderr}"
    );
    Ok(())
}

// `write-sdist` enables every feature, including a PyO3 dependency that no
// wheel of this project enables.
#[test]
fn pep517_sdist_accepts_binaries_without_bindings() -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    fs::create_dir_all(package.join("src/bin"))?;
    fs::write(
        package.join("Cargo.toml"),
        indoc::indoc! {r#"
            [package]
            name = "optional-pyo3"
            version = "0.1.0"
            edition = "2021"
            [lib]
            name = "optional_pyo3"
            crate-type = ["cdylib"]
            [dependencies]
            pyo3 = { version = "0.29.0", optional = true }
            [features]
            embed = ["dep:pyo3"]
        "#},
    )?;
    fs::write(
        package.join("pyproject.toml"),
        indoc::indoc! {r#"
            [build-system]
            requires = ["maturin>=1.0,<2.0"]
            build-backend = "maturin"
            [project]
            name = "optional-pyo3"
            version = "0.1.0"
            [tool.maturin]
            targets = [{ name = "optional_pyo3", bindings = "cffi" }, { name = "tool" }]
        "#},
    )?;
    fs::write(package.join("src/lib.rs"), "")?;
    fs::write(package.join("src/bin/tool.rs"), "fn main() {}")?;
    let output = Command::new(env!("CARGO_BIN_EXE_maturin"))
        .current_dir(&package)
        .args(["pep517", "write-sdist", "--sdist-directory"])
        .arg(tmp.path())
        .output()?;
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(tmp.path().join("optional_pyo3-0.1.0.tar.gz").is_file());
    Ok(())
}

#[rstest::rstest]
#[case::normal("dependencies", "0.1.0")]
#[case::prerelease_path("dependencies", "0.1.0-alpha.1")]
#[case::build("build-dependencies", "0.1.0")]
fn required_features_use_manifest_dependency_names(
    #[case] section: &str,
    #[case] version: &str,
) -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let root = tmp.path();
    fs::create_dir(root.join("src"))?;
    fs::create_dir_all(root.join("helper/src"))?;
    fs::write(root.join("src/main.rs"), "fn main() {}")?;
    fs::write(root.join("build.rs"), "fn main() {}")?;
    fs::write(root.join("helper/src/lib.rs"), "")?;
    fs::write(
        root.join("helper/Cargo.toml"),
        indoc::indoc! {r#"
        [package]
        name = "helper-pkg"
        version = "0.1.0"
        edition = "2021"
        [lib]
        name = "custom_lib"
        [features]
        run = []
    "#}
        .replace("0.1.0", version),
    )?;
    fs::write(
        root.join("pyproject.toml"),
        indoc::indoc! {r#"
        [build-system]
        requires = ["maturin>=1.0,<2"]
        build-backend = "maturin"
        [tool.maturin]
        targets = [{ name = "run-helper", bindings = "bin" }]
    "#},
    )?;
    for (key, rename) in [("helper-pkg", ""), ("my-alias", "package = 'helper-pkg',")] {
        fs::write(
            root.join("Cargo.toml"),
            format!(
                indoc::indoc! {r#"
                    [package]
                    name = "run-helper"
                    version = "0.1.0"
                    edition = "2021"
                    [{section}]
                    {key} = {{ {rename} path = "helper", features = ["run"] }}
                    [[bin]]
                    name = "run-helper"
                    required-features = ["{key}/run"]
                "#},
                section = section,
                key = key,
                rename = rename
            ),
        )?;
        let output = Command::new(env!("CARGO_BIN_EXE_maturin"))
            .current_dir(root)
            .args(["build", "--auditwheel", "skip"])
            .output()?;
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
    Ok(())
}

#[test]
fn workspace_default_members_do_not_affect_wheel_bindings() -> Result<()> {
    let Some(tag) = cpython_tag(true)? else {
        return Ok(());
    };
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let manifest = package.join("Cargo.toml");
    let root = fs::read_to_string(&manifest)?.replace("\"abi3-py39\", ", "");
    fs::write(
        &manifest,
        format!("{root}\n[workspace]\nmembers = ['member']\ndefault-members = ['.', 'member']\n"),
    )?;
    fs::create_dir_all(package.join("member/src"))?;
    fs::write(package.join("member/src/lib.rs"), "")?;
    fs::write(
        package.join("member/Cargo.toml"),
        indoc::indoc! {r#"
        [package]
        name = "member"
        version = "0.1.0"
        edition = "2021"
        [dependencies]
        pyo3 = { version = "0.29.0", features = ["abi3-py39", "extension-module"] }
    "#},
    )?;
    let python = default_test_python();
    let path = build(&package, &python, &[], &tmp.path().join("embedded"))?;
    assert!(
        path.file_name()
            .unwrap()
            .to_string_lossy()
            .contains(&format!("-{tag}-")),
        "{path:?}"
    );
    let pyproject = package.join("pyproject.toml");
    let mut config: toml::Table = toml::from_str(&fs::read_to_string(&pyproject)?)?;
    config["tool"]["maturin"]["targets"]
        .as_array_mut()
        .unwrap()
        .retain(|target| target["name"].as_str() != Some("runner"));
    fs::write(pyproject, toml::to_string(&config)?)?;
    let path = build(&package, &python, &[], &tmp.path().join("standalone"))?;
    assert!(
        path.file_name()
            .unwrap()
            .to_string_lossy()
            .contains(&format!("-{tag}-")),
        "{path:?}"
    );
    Ok(())
}

#[rstest::rstest]
#[case::dev_only("", "", None)]
#[case::build_only("build-only", "", None)]
#[case::conditional_required("runner-enabled", "", None)]
#[case::conditional_dependency("helper/run", "", None)]
#[case::conditional_extension(
    "pyo3/extension-module",
    "",
    Some("extension-module` feature prevents embedding")
)]
#[case::cli_override(
    "runner-enabled",
    "pyo3/auto-initialize",
    Some("`fast` is missing required features: runner-enabled")
)]
fn wheel_features(
    #[case] conditional: &str,
    #[case] cli: &str,
    #[case] error: Option<&str>,
) -> Result<()> {
    use clap::Parser;
    if cpython_tag(true)?.is_none() {
        return Ok(());
    }
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let manifest = package.join("Cargo.toml");
    let mut cargo = fs::read_to_string(&manifest)?;
    if conditional.is_empty() || conditional == "build-only" {
        let kind = if conditional.is_empty() {
            "dev"
        } else {
            "build"
        };
        fs::write(package.join("build.rs"), "fn main() {}")?;
        cargo.push_str(&format!("\n[{kind}-dependencies]\npyo3 = {{ version = '0.29.0', features = ['extension-module'] }}\n"));
    } else {
        let pyproject = package.join("pyproject.toml");
        let mut config = fs::read_to_string(&pyproject)?;
        config.push_str(&format!(
            "\nfeatures = [{{ feature = '{conditional}', python-version = '>=3.9' }}]\n"
        ));
        if conditional == "runner-enabled" {
            cargo.push_str("\n[features]\nrunner-enabled = []\n[[bin]]\nname = 'fast'\nrequired-features = ['runner-enabled']\n");
        } else if conditional == "helper/run" {
            config.push_str("include = [{ path = 'data.txt', from = 'out-dir', crate_name = 'helper', to = 'assets/' }]\n");
            fs::create_dir_all(package.join("helper/src"))?;
            fs::write(
                package.join("helper/src/lib.rs"),
                "pub fn answer() -> i32 { 42 }",
            )?;
            fs::write(
                package.join("src/bin/fast.rs"),
                "fn main() { assert_eq!(helper::answer(), 42); }",
            )?;
            fs::write(
                package.join("helper/build.rs"),
                r#"fn main() {
                let out = std::path::PathBuf::from(std::env::var_os("OUT_DIR").unwrap());
                std::fs::write(out.join("data.txt"), "generated").unwrap();
            }"#,
            )?;
            fs::write(
                package.join("helper/Cargo.toml"),
                "[package]\nname = 'helper'\nversion = '0.1.0'\nedition = '2021'\n[features]\nrun = []\n",
            )?;
            cargo.push_str("\n[dependencies.helper]\npath = 'helper'\noptional = true\n[[bin]]\nname = 'fast'\nrequired-features = ['helper/run']\n");
        }
        fs::write(pyproject, config)?;
    }
    fs::write(&manifest, cargo)?;
    if conditional == "helper/run" {
        let pyproject = package.join("pyproject.toml");
        let mut config: toml::Table = toml::from_str(&fs::read_to_string(&pyproject)?)?;
        config["tool"]["maturin"]["targets"]
            .as_array_mut()
            .unwrap()
            .retain(|entry| entry["name"].as_str() == Some("fast"));
        fs::write(pyproject, toml::to_string(&config)?)?;
        build(
            &package,
            &default_test_python(),
            &["--sdist"],
            &tmp.path().join("from-sdist"),
        )?;
        let path = build(
            &package,
            &default_test_python(),
            &[],
            &tmp.path().join("dist"),
        )?;
        let mut wheel = zip::ZipArchive::new(fs::File::open(path)?)?;
        let mut data = String::new();
        wheel
            .by_name("assets/data.txt")?
            .read_to_string(&mut data)?;
        assert_eq!(data, "generated");
        #[cfg(feature = "sbom")]
        {
            let sbom: serde_json::Value = serde_json::from_reader(
                wheel
                    .by_name("mixed_targets-0.1.0.dist-info/sboms/mixed-targets.cyclonedx.json")?,
            )?;
            assert!(
                sbom["components"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .any(|c| c["name"] == "helper")
            );
        }
        return Ok(());
    }
    let mut options = maturin::BuildOptions::try_parse_from([
        "build",
        "--manifest-path",
        manifest.to_str().unwrap(),
        "--interpreter",
        default_test_python().to_str().unwrap(),
    ])?;
    if !cli.is_empty() {
        options.cargo.features.push(cli.into());
    }
    let result = options.into_build_context().build();
    if let Some(expected) = error {
        let err = result.unwrap_err();
        assert!(format!("{err:#}").contains(expected), "{err:#}");
    } else {
        result?;
    }
    Ok(())
}

#[rstest::rstest]
#[case::explicit(true)]
#[case::autodetect(false)]
fn conditional_embedding_dependency(#[case] explicit: bool) -> Result<()> {
    let Some(tag) = cpython_tag(true)? else {
        return Ok(());
    };
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let manifest = package.join("Cargo.toml");
    let cargo = fs::read_to_string(&manifest)?.replace("pyo3 = {", "pyo3 = { optional = true,");
    fs::write(
        &manifest,
        format!("{cargo}\n[[bin]]\nname = 'runner'\nrequired-features = ['pyo3']\n"),
    )?;
    let pyproject = package.join("pyproject.toml");
    let mut config = fs::read_to_string(&pyproject)?
        + "\nfeatures = [{ feature = 'pyo3', python-version = '>=3.9' }]\n";
    if !explicit {
        config = config
            .lines()
            .filter(|line| !line.contains("my_library"))
            .collect::<Vec<_>>()
            .join("\n")
            .replace(", bindings = \"pyo3\"", "");
    }
    fs::write(&pyproject, &config)?;
    let python = default_test_python();
    if !explicit {
        // A conditional PyO3 dependency still makes the binary choose.
        let output = Command::new(env!("CARGO_BIN_EXE_maturin"))
            .current_dir(&package)
            .args(["build", "-b", "bin", "-i"])
            .arg(&python)
            .output()?;
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains("Binary `runner` depends on `pyo3`"),
            "{stderr}"
        );
        return Ok(());
    }
    let wheel = build(&package, &python, &["-b", "bin"], &tmp.path().join("dist"))?;
    assert!(
        wheel
            .file_name()
            .unwrap()
            .to_string_lossy()
            .contains(&format!("-{tag}-"))
    );

    fs::write(&pyproject, config.replace(">=3.9", "<3.9"))?;
    let output = Command::new(env!("CARGO_BIN_EXE_maturin"))
        .current_dir(&package)
        .args(["build", "-b", "bin", "-i"])
        .arg(&python)
        .output()?;
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        !output.status.success() && stderr.contains("`runner` is missing required features: pyo3"),
        "{stderr}"
    );
    fs::write(&manifest, cargo)?;
    let output = Command::new(env!("CARGO_BIN_EXE_maturin"))
        .current_dir(&package)
        .args(["build", "-b", "bin", "-i"])
        .arg(&python)
        .output()?;
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        !output.status.success() && stderr.contains("`runner` requires the `pyo3` dependency"),
        "{stderr}"
    );
    build(
        &package,
        &python,
        &["-b", "bin", "--features", "pyo3"],
        &tmp.path().join("override"),
    )?;
    Ok(())
}

#[test]
fn cross_cffi_binding_keeps_the_requested_host_python() -> Result<()> {
    if cpython_tag(false)?.is_none() {
        return Ok(());
    }
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let config = package.join("pyproject.toml");
    fs::write(
        &config,
        fs::read_to_string(&config)?.replacen("\"pyo3\"", "\"cffi\"", 1),
    )?;
    let (_, host) = create_virtualenv("mixed-cross-cffi", None, VenvPipMode::BareUv)?;
    let mut options = maturin::BuildOptions::default();
    options.cargo.manifest_path = Some(package.join("Cargo.toml"));
    options.cargo.target = Some(maturin::TargetTriple::Regular(if cfg!(windows) {
        "x86_64-unknown-linux-gnu".into()
    } else {
        "x86_64-pc-windows-msvc".into()
    }));
    options.python.interpreter.push(host.clone());
    let context = options.into_build_context().build()?;
    assert_eq!(context.python.host_python.as_ref(), Some(&host));
    let runtime = &context.python.interpreter[0];
    assert!(runtime.executable().is_none());
    assert_eq!(runtime.ext_suffix.ends_with(".pyd"), !cfg!(windows));
    Ok(())
}

#[cfg(unix)]
#[test]
fn embedding_discovery_uses_generic_cpython_after_pypy() -> Result<()> {
    use std::os::unix::fs::{PermissionsExt, symlink};

    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let manifest = package.join("Cargo.toml");
    // Stop after interpreter selection, without needing a linker on PATH.
    fs::write(
        &manifest,
        fs::read_to_string(&manifest)?
            + "\n[features]\ncli = []\n[[bin]]\nname = 'runner'\nrequired-features = ['cli']\n",
    )?;
    let tools = tmp.path().join("tools");
    fs::create_dir(&tools)?;
    for name in ["cargo", "rustc"] {
        symlink(which::which(name)?, tools.join(name))?;
    }
    let target = maturin::Target::from_target_triple(None)?;
    let probe = |name: &str, kind: &str, minor: usize, release: &str| -> Result<()> {
        let metadata = serde_json::json!({
            "implementation_name": kind, "interpreter": kind, "major": 3, "minor": minor,
            "releaselevel": release, "system": target.get_python_os(), "platform": "",
            "ext_suffix": ".so", "abiflags": "", "gil_disabled": false, "debug": false,
        });
        let path = tools.join(name);
        fs::write(&path, format!("#!/bin/sh\nprintf '%s\\n' '{metadata}'\n"))?;
        fs::set_permissions(path, std::fs::Permissions::from_mode(0o755))?;
        Ok(())
    };
    probe("pypy3.11", "pypy", 11, "final")?;
    let mut command = Command::new(env!("CARGO_BIN_EXE_maturin"));
    command
        .current_dir(&package)
        .env("PATH", &tools)
        .args(["build", "--find-interpreter"]);
    let mut run = || -> Result<String> {
        let output = command.output()?;
        assert!(!output.status.success());
        Ok(String::from_utf8(output.stderr)?)
    };
    probe("python3", "cpython", 11, "final")?;
    let stderr = run()?;
    assert!(
        stderr.contains("`runner` is missing required features: cli"),
        "{stderr}"
    );
    probe("python3", "cpython", 11, "alpha")?;
    let stderr = run()?;
    assert!(stderr.contains("requires CPython"), "{stderr}");
    probe("python", "cpython", 10, "final")?;
    let config = package.join("pyproject.toml");
    fs::write(
        &config,
        fs::read_to_string(&config)?
            + "\n[project]\nname = 'mixed-targets'\nversion = '0.1.0'\nrequires-python = '>=3.11'\n",
    )?;
    let stderr = run()?;
    assert!(stderr.contains("requires CPython"), "{stderr}");
    Ok(())
}

#[test]
fn embedding_requires_cpython() -> Result<()> {
    use clap::Parser;

    // Cross discovery uses bundled sysconfigs, so CPython and PyPy are both
    // candidates regardless of which interpreters are installed on the host.
    let target = if cfg!(windows) {
        "x86_64-unknown-linux-gnu"
    } else {
        "x86_64-pc-windows-msvc"
    };
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let manifest = package.join("Cargo.toml");
    let options = maturin::BuildOptions::try_parse_from([
        "build",
        "--manifest-path",
        manifest.to_str().unwrap(),
        "--target",
        target,
        "--find-interpreter",
    ])?;
    let context = options.clone().into_build_context().build()?;
    assert!(context.python.interpreter.iter().any(|p| p.minor == 9));
    assert!(
        context
            .python
            .interpreter
            .iter()
            .all(|p| p.interpreter_kind.is_cpython() && p.minor >= 9)
    );
    let tags = maturin::BuildOrchestrator::new(&context).tags_from_bridge()?;
    assert_eq!(tags.len(), context.python.interpreter.len());
    for (python, tag) in context.python.interpreter.iter().zip(tags) {
        let cp = format!("cp3{}", python.minor);
        assert!(tag.python().contains(&cp));
        assert!(tag.abi().contains(&format!("{cp}{}", python.abiflags)));
    }

    // A conditional ABI floor applies only to the interpreters enabling it.
    // Free-threaded 3.14 cannot use abi3 and must stay version-specific.
    let original = fs::read_to_string(&manifest)?;
    let pyproject = package.join("pyproject.toml");
    let config = fs::read_to_string(&pyproject)?;
    fs::write(&manifest, original.replace("\"abi3-py39\", ", ""))?;
    fs::write(
        &pyproject,
        format!(
            "{config}\nfeatures = [{{feature = 'pyo3/abi3-py315', python-version = '>=3.10'}}]\n"
        ),
    )?;
    let context = options.clone().into_build_context().build()?;
    let found = &context.python.interpreter;
    assert!(found.iter().any(|p| p.minor == 8));
    assert!(!found.iter().any(|p| p.minor == 11));
    assert!(found.iter().any(|p| p.minor == 14 && p.gil_disabled));

    // PyPy would infer CFFI for the library, but cannot run the embedding bin.
    fs::write(
        &manifest,
        original.replace("pyo3 = {", "pyo3 = { optional = true,"),
    )?;
    fs::write(
        &pyproject,
        config.replacen(", bindings = \"pyo3\"", "", 1)
            + "\nfeatures = [{feature = 'pyo3', python-implementation = 'cpython'}]\n",
    )?;
    let context = options.clone().into_build_context().build()?;
    assert!(context.project.bridge().is_pyo3());
    assert!(
        context
            .python
            .interpreter
            .iter()
            .all(|p| p.interpreter_kind.is_cpython() && p.minor >= 9)
    );
    let mut explicit = options;
    explicit.python.find_interpreter = false;
    explicit.python.interpreter = vec!["3.11".into(), "pypy3.11".into()];
    let err = explicit.clone().into_build_context().build().unwrap_err();
    assert!(err.to_string().contains("requires CPython"), "{err:#}");

    fs::write(&manifest, original)?;
    let mut config: toml::Table = toml::from_str(&config)?;
    config["tool"]["maturin"]["targets"]
        .as_array_mut()
        .unwrap()
        .retain(|entry| entry["name"].as_str() != Some("runner"));
    fs::write(pyproject, toml::to_string(&config)?)?;
    let context = explicit.into_build_context().build()?;
    assert!(
        context
            .python
            .interpreter
            .iter()
            .any(|p| p.interpreter_kind.is_pypy())
    );
    Ok(())
}

#[test]
fn jointly_enabled_binding_dependency() -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let helper = package.join("helper");
    fs::create_dir_all(helper.join("src"))?;
    fs::write(helper.join("src/lib.rs"), "")?;
    fs::write(
        helper.join("Cargo.toml"),
        r#"
        [package]
        name = "helper"
        version = "0.1.0"
        edition = "2021"
        [features]
        python = ["dep:pyo3"]
        [dependencies]
        pyo3 = { version = "0.29.0", optional = true, features = ["abi3-py39"] }
    "#,
    )?;
    let manifest = package.join("Cargo.toml");
    let cargo = fs::read_to_string(&manifest)?;
    fs::write(
        &manifest,
        cargo.split("[dependencies]").next().unwrap().to_owned()
            + r#"
        [features]
        activate = ["dep:helper"]
        python = ["helper?/python"]
        [dependencies]
        helper = { path = "helper", optional = true }
    "#,
    )?;
    let pyproject = package.join("pyproject.toml");
    fs::write(
        &pyproject,
        r#"
        [build-system]
        requires = ["maturin>=1.0,<2.0"]
        build-backend = "maturin"
        [tool.maturin]
        targets = [{ name = "my_library", bindings = "pyo3" }, { name = "fast", bindings = "bin" }]
        features = [
            { feature = "activate", python-implementation = "cpython" },
            { feature = "python", python-implementation = "cpython" },
        ]
    "#,
    )?;
    let mut options = maturin::BuildOptions::default();
    options.cargo.manifest_path = Some(manifest);
    options.cargo.target = Some(maturin::TargetTriple::Regular(if cfg!(windows) {
        "x86_64-unknown-linux-gnu".into()
    } else {
        "x86_64-pc-windows-msvc".into()
    }));
    options.python.interpreter = vec!["3.11".into()];
    let context = options.clone().into_build_context().build()?;
    assert!(context.project.bridge().has_stable_abi());
    options.python.interpreter = vec!["pypy3.11".into()];
    let err = options.into_build_context().build().unwrap_err();
    assert!(
        err.to_string()
            .contains("`my_library` requires the `pyo3` dependency for this interpreter"),
        "{err:#}"
    );
    Ok(())
}

#[test]
fn universal2_embedding_requires_both_python_minimums() -> Result<()> {
    use clap::Parser;

    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let manifest = package.join("Cargo.toml");
    let cargo = fs::read_to_string(&manifest)?.replace(
        "[dependencies]",
        "[target.aarch64-apple-darwin.dependencies]",
    ) + "\n[target.x86_64-apple-darwin.dependencies]\npyo3 = { version = '0.29.0', features = ['abi3-py312'] }\n";
    fs::write(&manifest, cargo)?;
    let mut options = maturin::BuildOptions::try_parse_from([
        "build",
        "--manifest-path",
        manifest.to_str().unwrap(),
        "-b",
        "bin",
        "--target",
        "universal2-apple-darwin",
        "-i",
        "3.11",
    ])?;
    let err = options.clone().into_build_context().build().unwrap_err();
    assert!(err.to_string().contains("require Python 3.12"), "{err:#}");
    // Cross discovery uses bundled sysconfigs instead of installed interpreters.
    if !cfg!(target_os = "macos") {
        options.python.interpreter.clear();
        options.python.find_interpreter = true;
        let context = options.into_build_context().build()?;
        let found = &context.python.interpreter;
        assert!(found.iter().any(|p| p.minor == 12));
        assert!(found.iter().all(|p| p.minor >= 12));
    }
    Ok(())
}

#[test]
fn universal2_requires_compatible_extension_abis() -> Result<()> {
    use clap::Parser;

    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let pyproject = package.join("pyproject.toml");
    let mut config: toml::Table = toml::from_str(&fs::read_to_string(&pyproject)?)?;
    config["tool"]["maturin"]["targets"]
        .as_array_mut()
        .unwrap()
        .retain(|entry| entry["name"].as_str() != Some("runner"));
    fs::write(pyproject, toml::to_string(&config)?)?;
    let manifest = package.join("Cargo.toml");
    let options = maturin::BuildOptions::try_parse_from([
        "build",
        "--manifest-path",
        manifest.to_str().unwrap(),
        "--target",
        "universal2-apple-darwin",
        "--interpreter",
        "3.12",
    ])?;
    let context = options.clone().into_build_context().build()?;
    assert!(
        context
            .project
            .wheel_bridge()
            .pyo3()
            .unwrap()
            .stable_abi
            .is_some()
    );
    let cargo = fs::read_to_string(&manifest)?.replace(
        "[dependencies]",
        "[target.aarch64-apple-darwin.dependencies]",
    ) + "\n[target.x86_64-apple-darwin.dependencies]\npyo3 = '0.29.0'\n";
    fs::write(manifest, cargo)?;
    let err = options.into_build_context().build().unwrap_err();
    assert!(
        format!("{err:#}").contains("universal2 requires the same PyO3 ABI"),
        "{err:#}"
    );
    Ok(())
}

#[test]
fn conditional_uniffi_library_uses_active_dependencies() -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    fs::create_dir_all(package.join("uniffi/src"))?;
    fs::write(package.join("uniffi/src/lib.rs"), "")?;
    fs::write(
        package.join("uniffi/Cargo.toml"),
        "[package]\nname = 'uniffi'\nversion = '0.28.0'\nedition = '2021'\n",
    )?;
    let manifest = package.join("Cargo.toml");
    let cargo = fs::read_to_string(&manifest)?;
    fs::write(
        &manifest,
        format!(
            "{}\nuniffi = {{ path = 'uniffi', optional = true }}\n",
            cargo.split("pyo3 =").next().unwrap()
        ),
    )?;
    let mut options = maturin::BuildOptions::default();
    options.cargo.manifest_path = Some(manifest);
    options.python.interpreter.push(default_test_python());
    for (condition, expected) in [
        ("<3", maturin::BridgeModel::Cffi),
        (">=3", maturin::BridgeModel::UniFfi),
    ] {
        fs::write(
            package.join("pyproject.toml"),
            format!(
                r#"
            [build-system]
            requires = ["maturin>=1.0,<2.0"]
            build-backend = "maturin"
            [tool.maturin]
            targets = [{{name = "my_library"}}, {{name = "fast", bindings = "bin"}}]
            features = [{{feature = "uniffi", python-version = "{condition}"}}]
        "#
            ),
        )?;
        let context = options.clone().into_build_context().build()?;
        assert_eq!(context.project.bridge(), &expected);
    }
    Ok(())
}

#[test]
fn inactive_pyo3_keeps_ffi_library_but_not_embedding_bin() -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let manifest = package.join("Cargo.toml");
    let cargo = fs::read_to_string(&manifest)?
        .replace("pyo3 = {", "pyo3-ffi = '0.29.0'\npyo3 = { optional = true,");
    fs::write(&manifest, cargo)?;
    let pyproject = package.join("pyproject.toml");
    let config = fs::read_to_string(&pyproject)?
        + "\nfeatures = [{feature = 'pyo3', python-version = '<3'}]\n";
    let mut options = maturin::BuildOptions::default();
    options.cargo.manifest_path = Some(manifest.clone());
    options.cargo.target = Some(maturin::TargetTriple::Regular(if cfg!(windows) {
        "x86_64-unknown-linux-gnu".into()
    } else {
        "x86_64-pc-windows-msvc".into()
    }));
    options.python.interpreter.push("3.11".into());
    let library = config
        .lines()
        .filter(|line| !line.contains("runner"))
        .collect::<Vec<_>>()
        .join("\n");
    fs::write(&pyproject, &library)?;
    let context = options.clone().into_build_context().build()?;
    assert!(
        context
            .project
            .bridge()
            .is_pyo3_crate(maturin::PyO3Crate::PyO3Ffi)
    );
    assert!(!context.project.bridge().has_stable_abi());
    fs::write(&pyproject, config)?;
    let err = options.clone().into_build_context().build().unwrap_err();
    assert!(
        err.to_string()
            .contains("`runner` requires the `pyo3` dependency"),
        "{err:#}"
    );

    // When both are optional, use the crate common to all selected wheels.
    fs::write(
        &manifest,
        fs::read_to_string(&manifest)?.replace(
            "pyo3-ffi = '0.29.0'",
            "pyo3-ffi = { version = '0.29.0', optional = true }",
        ),
    )?;
    let inferred = library.replace(", bindings = \"pyo3\"", "").replace(
        "'pyo3', python-version = '<3'",
        "'pyo3-ffi', python-version = '>=3'}, {feature = 'pyo3', python-version = '>=3.11'",
    );
    fs::write(&pyproject, inferred)?;
    for versions in [["3.10", "3.11"], ["3.11", "3.10"]] {
        options.python.interpreter = versions.into_iter().map(PathBuf::from).collect();
        let context = options.clone().into_build_context().build()?;
        assert!(
            context
                .project
                .bridge()
                .is_pyo3_crate(maturin::PyO3Crate::PyO3Ffi)
        );
    }
    Ok(())
}

#[rstest::rstest]
#[case::explicit(true)]
#[case::autodetect(false)]
fn conditional_extension_dependency(#[case] explicit: bool) -> Result<()> {
    if cpython_tag(false)?.is_none() {
        return Ok(());
    }
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let manifest = package.join("Cargo.toml");
    let cargo = fs::read_to_string(&manifest)?.replace("pyo3 = {", "pyo3 = { optional = true,");
    fs::write(&manifest, cargo)?;
    let pyproject = package.join("pyproject.toml");
    let config = fs::read_to_string(&pyproject)?
        + "\nfeatures = [{ feature = 'pyo3', python-version = '>=3.9' }, { feature = 'pyo3/abi3-py38', python-version = '<3.9' }]\n";
    let mut config: toml::Table = toml::from_str(&config)?;
    let targets = config["tool"]["maturin"]["targets"].as_array_mut().unwrap();
    targets.retain(|target| target["name"].as_str() != Some("runner"));
    if !explicit {
        targets[0].as_table_mut().unwrap().remove("bindings");
    }
    fs::write(&pyproject, toml::to_string(&config)?)?;
    let python = default_test_python();
    let path = build(&package, &python, &[], &tmp.path().join("dist"))?;
    assert!(
        path.file_name()
            .unwrap()
            .to_string_lossy()
            .contains("-cp39-abi3-"),
        "{path:?}"
    );
    let mut wheel = zip::ZipArchive::new(fs::File::open(path)?)?;
    wheel.by_name(if cfg!(windows) {
        "my_library/my_library.pyd"
    } else {
        "my_library/my_library.abi3.so"
    })?;
    // Without PyO3, library autodetection must fall back to the C API.
    config["tool"]["maturin"]["features"]
        .as_array_mut()
        .unwrap()
        .remove(0);
    fs::write(&pyproject, toml::to_string(&config)?)?;
    fs::write(
        package.join("src/lib.rs"),
        "#[no_mangle] pub extern \"C\" fn answer() -> i32 { 42 }",
    )?;
    let mut options = maturin::BuildOptions::default();
    options.cargo.manifest_path = Some(manifest);
    options.python.interpreter = vec![python];
    let resolve = || options.clone().into_build_context().build();
    if !explicit {
        assert_eq!(resolve()?.project.bridge(), &maturin::BridgeModel::Cffi);
        let (_, venv) = create_virtualenv("mixed-targets-fallback", None, VenvPipMode::BareUv)?;
        install_pip_packages(&venv, &["cffi"])?;
        let path = build(&package, &venv, &[], &tmp.path().join("fallback"))?;
        assert!(
            path.file_name()
                .unwrap()
                .to_string_lossy()
                .contains("-py3-none-")
        );
        zip::ZipArchive::new(fs::File::open(path)?)?.by_name("my_library/ffi.py")?;
        let mut multiple = options.clone();
        multiple.python.interpreter = vec!["3.8".into(), "3.10".into()];
        multiple.cargo.target = Some(maturin::TargetTriple::Regular(if cfg!(windows) {
            "x86_64-unknown-linux-gnu".into()
        } else {
            "x86_64-pc-windows-msvc".into()
        }));
        let err = multiple.into_build_context().build().unwrap_err();
        assert!(
            err.to_string()
                .contains("different bindings across interpreters"),
            "{err:#}"
        );
        config["tool"]["maturin"]
            .as_table_mut()
            .unwrap()
            .insert("bindings".into(), "pyo3".into());
        fs::write(&pyproject, toml::to_string(&config)?)?;
    }
    assert!(
        resolve()
            .unwrap_err()
            .to_string()
            .contains("requires the `pyo3` dependency")
    );
    Ok(())
}

#[cfg(unix)]
#[test]
fn default_python_precedes_conditional_inference() -> Result<()> {
    let python = maturin::Target::from_target_triple(None)?.get_python();
    let version = crate::common::get_python_version(&python)?;
    if version >= (3, 15) {
        return Ok(());
    }
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let manifest = package.join("Cargo.toml");
    let cargo = fs::read_to_string(&manifest)?
        .replace("pyo3 = {", "pyo3 = { optional = true,")
        .replace("abi3-py39", "abi3-py315");
    fs::write(&manifest, cargo)?;
    fs::write(
        package.join("pyproject.toml"),
        r#"
        [build-system]
        requires = ["maturin>=1.0,<2.0"]
        build-backend = "maturin"
        [tool.maturin]
        targets = [{name = "my_library"}, {name = "fast", bindings = "bin"}]
        features = [{feature = "pyo3", python-version = ">=3.15"}]
    "#,
    )?;
    let mut options = maturin::BuildOptions::default();
    options.cargo.manifest_path = Some(manifest);
    let context = options.into_build_context().build()?;
    assert_eq!(context.project.bridge(), &maturin::BridgeModel::Cffi);
    let actual = &context.python.interpreter[0];
    assert_eq!((actual.major as u32, actual.minor as u32), version);
    Ok(())
}

#[test]
fn same_name_windows_debug_symbols() -> Result<()> {
    if !cfg!(target_env = "msvc") || cpython_tag(false)?.is_none() {
        return Ok(());
    }
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    fs::rename(
        package.join("src/bin/fast.rs"),
        package.join("src/bin/my_library.rs"),
    )?;
    let pyproject = package.join("pyproject.toml");
    let config = fs::read_to_string(&pyproject)?.replace("\"fast\"", "\"my_library\"");
    fs::write(
        pyproject,
        config
            .lines()
            .filter(|line| !line.contains("runner"))
            .collect::<Vec<_>>()
            .join("\n"),
    )?;
    let path = build(
        &package,
        &default_test_python(),
        &["--include-debuginfo", "--config", "profile.dev.debug=2"],
        tmp.path(),
    )?;
    let mut wheel = zip::ZipArchive::new(fs::File::open(path)?)?;
    for path in [
        "my_library/my_library.pyd",
        "mixed_targets-0.1.0.data/scripts/my_library.exe",
    ] {
        let mut bytes = Vec::new();
        wheel.by_name(path)?.read_to_end(&mut bytes)?;
        let guid = goblin::pe::PE::parse(&bytes)?
            .debug_data
            .unwrap()
            .guid()
            .unwrap();
        let mut symbols = Vec::new();
        let (stem, _) = path.rsplit_once('.').unwrap();
        wheel
            .by_name(&format!("{stem}.pdb"))?
            .read_to_end(&mut symbols)?;
        assert!(
            symbols.windows(guid.len()).any(|w| w == guid),
            "wrong PDB for {path}"
        );
    }
    Ok(())
}

#[cfg(unix)]
#[test]
fn standalone_binary_with_abi3_without_python() -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let pyproject = package.join("pyproject.toml");
    let mut config: toml::Table = toml::from_str(&fs::read_to_string(&pyproject)?)?;
    config["tool"]["maturin"]["targets"]
        .as_array_mut()
        .unwrap()
        .retain(|target| target["name"].as_str() != Some("runner"));
    fs::write(pyproject, toml::to_string(&config)?)?;
    let target = BuildTargetDir::shared(PACKAGE);
    let _lock = target.lock()?;
    let mut command = Command::new(env!("CARGO_BIN_EXE_maturin"));
    command
        .current_dir(package)
        .env("PYO3_NO_PYTHON", "1")
        .args(["build", "--target-dir"])
        .arg(target.path())
        .arg("--out")
        .arg(tmp.path());
    let output = command.output()?;
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(fs::read_dir(tmp.path())?.any(|e| {
        e.unwrap()
            .file_name()
            .to_string_lossy()
            .starts_with("mixed_targets-0.1.0-cp39-abi3-")
    }));
    let output = command.args(["-b", "bin"]).output()?;
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let path = fs::read_dir(tmp.path())?
        .map(|e| e.unwrap().path())
        .find(|p| {
            p.file_name()
                .unwrap()
                .to_string_lossy()
                .starts_with("mixed_targets-0.1.0-py3-none-")
        })
        .expect("standalone binary wheel");
    let wheel = zip::ZipArchive::new(fs::File::open(path)?)?;
    let names = wheel
        .file_names()
        .collect::<zip::result::ZipResult<BTreeSet<_>>>()?;
    assert!(names.contains("mixed_targets-0.1.0.data/scripts/fast"));
    assert!(!names.iter().any(|name| name.starts_with("my_library/")));

    // Dynamic lookup is needed for the companion cdylib on macOS, but a
    // standalone executable must still reject unresolved Python symbols.
    #[cfg(target_os = "macos")]
    {
        let bin = tmp.path().join("project/src/bin");
        fs::write(bin.join("fast.rs"), fs::read(bin.join("runner.rs"))?)?;
        let output = command.args(["--auditwheel", "skip"]).output()?;
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success()
                && stderr.contains("Standalone binary")
                && stderr.contains("_Py"),
            "{stderr}"
        );
        fs::write(
            bin.join("fast.rs"),
            r#"
            extern "C" { fn missing_native_helper(); }
            fn main() { unsafe { missing_native_helper() }; }
        "#,
        )?;
        for dev_only in [false, true] {
            if dev_only {
                let manifest = tmp.path().join("project/Cargo.toml");
                fs::write(
                    &manifest,
                    fs::read_to_string(&manifest)?.replace("[dependencies]", "[dev-dependencies]"),
                )?;
                fs::write(tmp.path().join("project/src/lib.rs"), "")?;
            }
            let output = command.output()?;
            let stderr = String::from_utf8_lossy(&output.stderr);
            assert!(
                !output.status.success() && stderr.contains("missing_native_helper"),
                "{stderr}"
            );
        }
    }
    Ok(())
}

fn build(package: &Path, python: &Path, args: &[&str], out: &Path) -> Result<PathBuf> {
    let target = BuildTargetDir::shared(PACKAGE);
    let lock = target.lock()?;
    let output = Command::new(env!("CARGO_BIN_EXE_maturin"))
        .current_dir(package)
        .arg("build")
        .args(args)
        .arg("--interpreter")
        .arg(python)
        .arg("--target-dir")
        .arg(target.path())
        .arg("--out")
        .arg(out)
        .output()?;
    drop(lock);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );

    if args.contains(&"--sdist") {
        assert!(out.join("mixed_targets-0.1.0.tar.gz").is_file());
    }
    let mut wheels: Vec<_> = fs::read_dir(out)?
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "whl"))
        .collect();
    assert_eq!(wheels.len(), 1, "{wheels:?}");
    Ok(wheels.pop().unwrap())
}

// Neither the extension nor the CLI may rely on the original library at runtime.
#[cfg(all(target_os = "linux", target_env = "gnu"))]
#[test]
fn repair_nested_extension_and_binary() -> Result<()> {
    if cpython_tag(false)?.is_none() || which::which("patchelf").is_err() {
        return Ok(());
    }
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    fs::create_dir_all(package.join("outer/inner"))?;
    fs::write(package.join("outer/__init__.py"), "")?;
    fs::write(package.join("outer/inner/__init__.py"), "")?;
    fs::write(
        package.join("pyproject.toml"),
        indoc::indoc! {r#"
        [build-system]
        requires = ["maturin"]
        build-backend = "maturin"
        [tool.maturin]
        module-name = "outer.inner.my_library"
        targets = [
            { name = "my_library", bindings = "pyo3" },
            { name = "fast", bindings = "bin" },
        ]
    "#},
    )?;
    fs::write(package.join("answer.c"), "int answer(void) { return 73; }")?;
    let lib = package.join("libanswer.so");
    assert!(
        Command::new("cc")
            .current_dir(&package)
            .args(["-shared", "-fPIC", "answer.c", "-o"])
            .arg(&lib)
            .status()?
            .success()
    );
    fs::write(
        package.join("build.rs"),
        r#"
        fn main() {
            println!("cargo:rustc-link-search=native={}", env!("CARGO_MANIFEST_DIR"));
            println!("cargo:rustc-link-lib=dylib=answer");
        }
    "#,
    )?;
    fs::write(
        package.join("src/lib.rs"),
        r#"
        use pyo3::prelude::*;
        extern "C" { fn answer() -> i32; }
        pub fn get_answer() -> i32 { unsafe { answer() } }
        #[pymodule]
        fn my_library(module: &Bound<'_, PyModule>) -> PyResult<()> {
            module.add("answer", get_answer())
        }
    "#,
    )?;
    fs::write(
        package.join("src/bin/fast.rs"),
        r#"fn main() { println!("{}", my_library::get_answer()); }"#,
    )?;
    let (_, python) = create_virtualenv("mixed-targets-repair", None, VenvPipMode::BareUv)?;
    let path = repaired_wheel(tmp.path(), &python)?;
    fs::remove_file(lib)?;
    let wheel = zip::ZipArchive::new(fs::File::open(&path)?)?;
    let files = wheel
        .file_names()
        .collect::<zip::result::ZipResult<BTreeSet<_>>>()?;
    assert_eq!(
        files
            .iter()
            .filter(|name| name.starts_with("mixed_targets.libs/libanswer"))
            .count(),
        1,
        "{files:?}"
    );
    assert!(files.contains("mixed_targets.scripts/fast"));
    install_pip_packages(&python, &[path.to_str().unwrap()])?;
    assert!(
        Command::new(&python)
            .args([
                "-c",
                "from outer.inner import my_library; assert my_library.answer == 73"
            ])
            .status()?
            .success()
    );
    let output = Command::new(python.with_file_name("fast")).output()?;
    assert!(output.status.success(), "{output:?}");
    assert_eq!(output.stdout, b"73\n");
    Ok(())
}

#[cfg(all(target_os = "linux", target_env = "gnu"))]
#[rstest::rstest]
#[case::env(false)]
#[case::cargo_config(true)]
fn repair_preserves_extension_out_dir_when_embedding(#[case] cargo_config: bool) -> Result<()> {
    if cpython_tag(true)?.is_none() || which::which("patchelf").is_err() {
        return Ok(());
    }
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let pyproject = package.join("pyproject.toml");
    let mut config = fs::read_to_string(&pyproject)?;
    if cargo_config {
        config.push_str(&format!(
            "config = [\"build.build-dir='{}'\"]\n",
            tmp.path().join("target/shared build").display()
        ));
    }
    config.push_str(r#"include = [{ path = "mode.txt", from = "out-dir", to = "my_library/" }]"#);
    fs::write(pyproject, config)?;
    // Cargo reruns this script in the same OUT_DIR when only the environment changes.
    fs::write(
        package.join("build.rs"),
        r#"
        fn main() {
            println!("cargo:rerun-if-env-changed=PYO3_BUILD_EXTENSION_MODULE");
            let (mode, answer) = if std::env::var_os("PYO3_BUILD_EXTENSION_MODULE").is_some() {
                ("extension", 73)
            } else {
                ("embedding", 74)
            };
            let out = std::path::PathBuf::from(std::env::var_os("OUT_DIR").unwrap());
            std::fs::write(out.join("mode.txt"), mode).unwrap();
            std::fs::write(out.join("mode.c"), format!("int mode_answer(void) {{ return {answer}; }}")).unwrap();
            assert!(std::process::Command::new("cc").current_dir(&out)
                .args(["-shared", "-fPIC", "mode.c", "-o", "libmode.so"]).status().unwrap().success());
            println!("cargo:rustc-link-search=native={}", out.display());
            println!("cargo:rustc-link-lib=dylib=mode");
        }
    "#,
    )?;
    fs::write(
        package.join("src/lib.rs"),
        r#"
        use pyo3::prelude::*;
        extern "C" { fn mode_answer() -> i32; }
        pub fn answer() -> i32 { unsafe { mode_answer() } }
        #[pymodule]
        fn my_library(module: &Bound<'_, PyModule>) -> PyResult<()> {
            module.add("answer", answer())
        }
    "#,
    )?;
    // Both artifacts link a `libmode.so` with the same name, but each build
    // directory's copy is different, so the wheel needs both.
    fs::write(
        package.join("src/bin/runner.rs"),
        r#"
        use pyo3::prelude::*;
        fn main() -> PyResult<()> {
            println!("{}", my_library::answer());
            Python::attach(|py| {
                println!("{}", py.import("sys")?.getattr("version")?);
                Ok(())
            })
        }
    "#,
    )?;
    let venv = if cargo_config {
        "mixed-targets-out-dir-config"
    } else {
        "mixed-targets-out-dir"
    };
    let (_, python) = create_virtualenv(venv, None, VenvPipMode::BareUv)?;
    let wheel = repaired_wheel(tmp.path(), &python)?;
    fs::remove_dir_all(tmp.path().join("target"))?;
    install_pip_packages(&python, &[wheel.to_str().unwrap()])?;
    let check = indoc::indoc! {r#"
        import os, sys, sysconfig
        from pathlib import Path
        from subprocess import check_output
        import my_library
        assert my_library.answer == 73
        assert Path(my_library.__file__).with_name('mode.txt').read_text() == 'extension'
        # Repair leaves libpython to the selected interpreter's installation.
        paths = [sysconfig.get_config_var('LIBDIR'), os.environ.get('LD_LIBRARY_PATH')]
        os.environ['LD_LIBRARY_PATH'] = os.pathsep.join(filter(None, paths))
        runner = Path(sys.executable).with_name('runner')
        output = check_output([runner], text=True)
        assert output == f'74\n{sys.version}\n', output
    "#};
    assert!(
        Command::new(&python)
            .args(["-c", check])
            .status()?
            .success()
    );
    Ok(())
}

// Build scripts embed temporary paths, so cached outputs from another run are invalid.
#[cfg(all(target_os = "linux", target_env = "gnu"))]
fn repair_command(root: &Path, python: &Path) -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_maturin"));
    command
        .current_dir(root.join("project"))
        .args(["build", "--auditwheel", "repair", "--interpreter"])
        .arg(python)
        .arg("--target-dir")
        .arg(root.join("target"))
        .env("CARGO_BUILD_BUILD_DIR", root.join("target/build"))
        .arg("--out")
        .arg(root.join("dist"));
    command
}

#[cfg(all(target_os = "linux", target_env = "gnu"))]
fn repaired_wheel(root: &Path, python: &Path) -> Result<PathBuf> {
    let output = repair_command(root, python).output()?;
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let mut wheels = fs::read_dir(root.join("dist"))?;
    let wheel = wheels.next().expect("repaired wheel")?.path();
    assert!(wheels.next().is_none());
    Ok(wheel)
}

#[cfg(all(target_os = "linux", target_env = "gnu"))]
#[test]
fn repair_binary_with_transitive_libpython() -> Result<()> {
    let Some(tag) = cpython_tag(true)? else {
        return Ok(());
    };
    let python = default_test_python();
    let probe = Command::new(&python)
        .args([
            "-c",
            "import os, sysconfig as s; print(os.path.join(s.get_config_var('LIBDIR'), s.get_config_var('LDLIBRARY')))",
        ])
        .output()?;
    assert!(probe.status.success());
    let libpython = std::str::from_utf8(&probe.stdout)?.trim();
    if libpython.ends_with(".a") || which::which("patchelf").is_err() {
        return Ok(());
    }
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    // Only the helper, not the executable, has a DT_NEEDED entry for Python.
    fs::write(
        package.join("helper.c"),
        "extern const char *Py_GetVersion(void); const char *version(void) { return Py_GetVersion(); }",
    )?;
    assert!(
        Command::new("cc")
            .current_dir(&package)
            .args(["-shared", "-fPIC", "helper.c", libpython])
            .args(["-o", "libhelper.so"])
            .status()?
            .success()
    );
    fs::write(
        package.join("build.rs"),
        r#"
        fn main() {
            println!("cargo:rustc-link-search=native={}", env!("CARGO_MANIFEST_DIR"));
            println!("cargo:rustc-link-lib=dylib=helper");
        }
    "#,
    )?;
    fs::write(
        package.join("src/bin/fast.rs"),
        r#"
        #[link(name = "helper")]
        extern "C" { fn version() -> *const std::ffi::c_char; }
        fn main() { assert!(!unsafe { version() }.is_null()); }
    "#,
    )?;
    let pyproject = package.join("pyproject.toml");
    let mut config: toml::Table = toml::from_str(&fs::read_to_string(&pyproject)?)?;
    config["tool"]["maturin"]["targets"]
        .as_array_mut()
        .unwrap()
        .retain(|target| target["name"].as_str() != Some("runner"));
    fs::write(&pyproject, toml::to_string(&config)?)?;
    let output = repair_command(tmp.path(), &python).output()?;
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        !output.status.success()
            && stderr.contains("Standalone binary")
            && stderr.contains("fast")
            && stderr.contains("libhelper.so")
            && stderr.contains("libpython")
            && stderr.contains("bindings = \"pyo3\""),
        "{stderr}"
    );

    config["tool"]["maturin"]["targets"][1]["bindings"] = "pyo3".into();
    fs::write(pyproject, toml::to_string(&config)?)?;
    let path = repaired_wheel(tmp.path(), &python)?;
    let name = path.file_name().unwrap().to_str().unwrap();
    assert!(name.contains(&format!("-{tag}-")), "{name}");
    let wheel = zip::ZipArchive::new(fs::File::open(path)?)?;
    let files = wheel
        .file_names()
        .collect::<zip::result::ZipResult<BTreeSet<_>>>()?;
    assert!(
        files
            .iter()
            .any(|f| f.starts_with("mixed_targets.libs/libhelper"))
    );
    assert!(!files.iter().any(|f| f.contains("libpython")));

    // A helper shared by the extension and the embedding binary must not
    // bring libpython into the combined set of grafted libraries.
    let library = package.join("src/lib.rs");
    let source = fs::read_to_string(&library)?.replace(
        "module.add(\"answer\", 42)",
        r#"
            extern "C" { fn version() -> *const std::ffi::c_char; }
            assert!(!unsafe { version() }.is_null());
            module.add("answer", 42)
        "#,
    );
    fs::write(library, source)?;
    let output = repair_command(tmp.path(), &python).output()?;
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        !output.status.success()
            && stderr.contains("library links libpython")
            && stderr.contains("libhelper.so"),
        "{stderr}"
    );
    Ok(())
}

#[rstest::rstest]
#[case::from_sdist(&["--sdist"], Some("pyo3"), true)]
#[case::abi3_with_standalone_binary(&[], Some("pyo3"), false)]
#[case::bin_override(&["-b", "bin"], None, true)]
#[case::cffi_with_embedding(&[], Some("cffi"), true)]
#[case::cffi_with_standalone_binary(&[], Some("cffi"), false)]
#[case::standalone_override(&["-b", "bin"], None, false)]
fn wheel(
    #[case] args: &[&str],
    #[case] library: Option<&str>,
    #[case] embedding: bool,
) -> Result<()> {
    let Some(exact_tag) = cpython_tag(embedding)? else {
        return Ok(());
    };
    let tmp = tempfile::tempdir()?;
    let package = tmp.path().join("project");
    copy_dir_recursive(Path::new(PACKAGE), &package)?;
    let pyproject = package.join("pyproject.toml");
    let mut config = fs::read_to_string(&pyproject)?;
    if !embedding {
        let manifest = package.join("Cargo.toml");
        let cargo = fs::read_to_string(&manifest)?
            + "\n[features]\nfast-cli = []\n[[bin]]\nname = 'fast'\nrequired-features = ['fast-cli']\n";
        fs::write(manifest, cargo)?;
        config.push_str("\nfeatures = [{ feature = 'fast-cli', python-version = '>=3.7' }]\n");
    }
    let mut config: toml::Table = toml::from_str(&config)?;
    let maturin = config["tool"]["maturin"].as_table_mut().unwrap();
    fs::write(package.join("my_library.pyi"), "answer: int\n")?;
    if library.is_none() {
        // Selecting only the binaries must ignore the configured library layout.
        maturin.insert("extension-layout".into(), "wrapped".into());
    }
    let targets = maturin["targets"].as_array_mut().unwrap();
    if !embedding {
        targets.retain(|target| target["name"].as_str() != Some("runner"));
    }
    let mut python = default_test_python();
    if library == Some("cffi") {
        if embedding {
            targets[0]["bindings"] = "cffi".into();
        } else {
            // PyO3 used only by tests must not turn a C library into an abi3 extension.
            targets[0].as_table_mut().unwrap().remove("bindings");
            let manifest = package.join("Cargo.toml");
            fs::write(
                &manifest,
                fs::read_to_string(&manifest)?.replace("[dependencies]", "[dev-dependencies]"),
            )?;
        }
        fs::write(
            package.join("src/lib.rs"),
            "#[no_mangle] pub extern \"C\" fn answer() -> i32 { 42 }",
        )?;
        let venv = if embedding {
            "mixed-targets-cffi-embed"
        } else {
            "mixed-targets-cffi"
        };
        python = create_virtualenv(venv, None, VenvPipMode::BareUv)?.1;
    }
    fs::write(pyproject, toml::to_string(&config)?)?;
    if library == Some("cffi") {
        if crate::common::get_python_version(&python)? < (3, 11) {
            install_pip_packages(&python, &["tomli"])?;
        }
        let output = Command::new(&python)
            .current_dir(&package)
            .env("PYTHONPATH", env!("CARGO_MANIFEST_DIR"))
            .args([
                "-c",
                "import maturin; print(*maturin.get_requires_for_build_wheel())",
            ])
            .output()?;
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        let requirements = std::str::from_utf8(&output.stdout)?
            .split_whitespace()
            .collect::<Vec<_>>();
        // Only the explicit CFFI library needs cffi before the build starts.
        assert_eq!(requirements.contains(&"cffi"), embedding);
        install_pip_packages(&python, &["cffi"])?;
    }

    let path = build(&package, &python, args, &tmp.path().join("dist"))?;
    if !embedding && library.is_none() {
        use clap::Parser;
        // Without -i, conditional features still need one build interpreter.
        let manifest = package.join("Cargo.toml");
        let mut options = maturin::BuildOptions::try_parse_from([
            "build",
            "--manifest-path",
            manifest.to_str().unwrap(),
            "-b",
            "bin",
        ])?;
        for discover in [false, true] {
            options.python.find_interpreter = discover;
            let context = options.clone().into_build_context().build()?;
            assert_eq!(context.python.interpreter.len(), 1);
            let tags = maturin::BuildOrchestrator::new(&context).tags_from_bridge()?;
            assert!(tags[0].to_string().starts_with("py3-none-"));
        }
        let pyproject = package.join("pyproject.toml");
        fs::write(
            &pyproject,
            fs::read_to_string(&pyproject)?.replace(">=3.7", "<3.7"),
        )?;
        let output = Command::new(env!("CARGO_BIN_EXE_maturin"))
            .current_dir(&package)
            .arg("build")
            .args(args)
            .arg("-i")
            .arg(&python)
            .output()?;
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success()
                && stderr.contains("`fast` is missing required features: fast-cli"),
            "{stderr}"
        );
    }
    let tag = if embedding {
        exact_tag
    } else if library != Some("pyo3") {
        "py3-none".to_owned()
    } else {
        "cp39-abi3".to_owned()
    };
    let name = path.file_name().unwrap().to_str().unwrap();
    assert!(
        name.starts_with(&format!("mixed_targets-0.1.0-{tag}-")),
        "{name}"
    );
    let mut wheel = zip::ZipArchive::new(fs::File::open(&path)?)?;
    let mut metadata = String::new();
    wheel
        .by_name("mixed_targets-0.1.0.dist-info/WHEEL")?
        .read_to_string(&mut metadata)?;
    assert!(metadata.contains(&format!("Tag: {tag}-")), "{metadata}");
    let files = wheel
        .file_names()
        .collect::<zip::result::ZipResult<BTreeSet<_>>>()?;
    let script = |name: &str| {
        format!(
            "mixed_targets-0.1.0.data/scripts/{name}{}",
            std::env::consts::EXE_SUFFIX
        )
    };
    assert!(files.contains(script("fast").as_str()), "{files:?}");
    assert_eq!(files.contains(script("runner").as_str()), embedding);
    match library {
        None => assert!(!files.iter().any(|name| name.starts_with("my_library/"))),
        Some("cffi") => {
            assert!(files.contains("my_library/ffi.py"));
            install_pip_packages(&python, &[path.to_str().unwrap()])?;
            assert!(
                Command::new(python)
                    .args([
                        "-c",
                        "import my_library; assert my_library.lib.answer() == 42"
                    ])
                    .status()?
                    .success()
            );
        }
        Some("pyo3") => {
            let extension = if cfg!(windows) {
                "my_library/my_library.pyd"
            } else {
                "my_library/my_library.abi3.so"
            };
            assert!(files.contains(extension), "{files:?}");
            assert!(files.contains("my_library/__init__.pyi"));
            assert!(files.contains("my_library/py.typed"));
            if embedding {
                let (_, python) = create_virtualenv("mixed-targets", None, VenvPipMode::BareUv)?;
                install_pip_packages(&python, &[path.to_str().unwrap()])?;
                check_installed(&package, &python)?;
            }
        }
        Some(other) => panic!("unexpected library bindings {other}"),
    }
    Ok(())
}
