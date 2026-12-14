use pyo3::prelude::*;

#[pymodule]
fn my_library(module: &Bound<'_, PyModule>) -> PyResult<()> {
    module.add("answer", 42)
}
