#[cfg(feature = "sbom")]
use crate::common::{handle_result, other};

#[test]
#[cfg(feature = "sbom")]
fn pyo3_pure_sbom_wheel_files() {
    handle_result(other::check_wheel_files_with_sbom(
        "test-crates/pyo3-pure",
        "wheel-files-pyo3-pure-sbom",
    ))
}

#[test]
fn default_wheel_output_preserves_cargo_cache_tag() -> anyhow::Result<()> {
    let temp_dir = tempfile::tempdir()?;
    let target_dir = temp_dir.path().join("target");
    let output = std::process::Command::new(env!("CARGO_BIN_EXE_maturin"))
        .args(["build", "--compatibility", "linux"])
        .current_dir("test-crates/bin-with-python-module")
        .env("CARGO_TARGET_DIR", &target_dir)
        .output()?;
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert!(target_dir.join("CACHEDIR.TAG").is_file());
    Ok(())
}

#[test]
fn wheel_include_glob_skips_its_own_output() -> anyhow::Result<()> {
    use fs_err as fs;

    let project = tempfile::tempdir()?;
    let root = project.path();
    fs::create_dir(root.join("src"))?;
    fs::write(root.join("src/main.rs"), "fn main() {}")?;
    fs::write(
        root.join("Cargo.toml"),
        "[package]\nname = 'self-test'\nversion = '0.1.0'\nedition = '2021'\n",
    )?;
    fs::write(
        root.join("pyproject.toml"),
        indoc::indoc! {r#"
            [build-system]
            requires = ["maturin>=1.0,<2"]
            build-backend = "maturin"

            [tool.maturin]
            include = ["dist/*"]
            exclude = ["*.whl"]
        "#},
    )?;
    let dist = root.join("dist");
    fs::create_dir(&dist)?;
    fs::write(dist.join(".tmp-keep"), "included")?;

    // Force deflate even with `faster-tests`: stored would copy the growing wheel forever.
    let build = || -> anyhow::Result<()> {
        let output = std::process::Command::new(env!("CARGO_BIN_EXE_maturin"))
            .current_dir(root)
            .args(["build", "--auditwheel", "skip", "--out", "dist"])
            .args([
                "--compression-method",
                "deflated",
                "--compression-level",
                "6",
            ])
            .output()?;
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        Ok(())
    };
    build()?;
    let path = fs::read_dir(&dist)?
        .map(|entry| entry.unwrap().path())
        .find(|path| path.extension().is_some_and(|ext| ext == "whl"))
        .expect("expected a wheel");
    fs::hard_link(&path, dist.join("previous"))?;
    build()?;
    let wheel = zip::ZipArchive::new(fs::File::open(path)?)?;
    let names = wheel
        .file_names()
        .collect::<zip::result::ZipResult<Vec<_>>>()?;
    let included: Vec<_> = names
        .iter()
        .filter(|name| name.starts_with("dist/"))
        .collect();
    assert_eq!(included, ["dist/.tmp-keep"]);
    Ok(())
}
