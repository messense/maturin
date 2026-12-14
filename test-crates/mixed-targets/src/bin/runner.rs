use pyo3::prelude::*;

fn main() -> PyResult<()> {
    Python::attach(|py| {
        println!("{}", py.import("sys")?.getattr("version")?);
        Ok(())
    })
}
