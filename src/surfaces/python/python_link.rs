use crate::{
    ebi_framework::{EbiInput, EbiInputType, EbiInputTypes},
    multiple_reader::MultipleReader,
    surfaces::python::{
        python_handle::{Log, Model},
        python_import::{pm4py_object_not_supported, PyImport, PYTHON_IMPORTERS},
    },
    text::Joiner,
};
use ebi_objects::anyhow::Result;
use polars::prelude::*;
use pyo3::{exceptions::PyValueError, prelude::*, types::PyAny};
use std::io::Cursor;

// helper functions for petri nets

// fn get_collection_as_set<'a>(obj: &'a PyAny, attr: &'a str) -> PyResult<&'a PySet> {
//     Ok(obj.getattr(attr)?.downcast::<PySet>()?)
// }

// fn pyset_as_vec<'a>(set: &'a PySet) -> Vec<&'a PyAny> {
//     // Note: sets in Python are unordered.
//     set.iter().collect()
// }

// ================ Experimentation with passing Logs as DataFrame =================
/// internal function that creates a Polars DataFrame from IPC bytes
fn _extract_dataframe(ipc_bytes: &[u8]) -> Result<DataFrame, PolarsError> {
    let cursor = Cursor::new(ipc_bytes);
    // Use the IPC reader to deserialize the data into a DataFrame.
    polars::io::ipc::IpcReader::new(cursor).finish()
}

// helper: try import via PM4Py importer, else if it's a str, treat as file path
pub fn import_or_load(
    py_obj: &Bound<'_, PyAny>,
    input_types: &[&'static EbiInputType],
    index: usize,
) -> PyResult<EbiInput> {
    // 0) an object that has been parsed before
    if let Ok(model) = py_obj.extract::<PyRef<Model>>() {
        return model.into_input(input_types).map_err(|e| {
            PyValueError::new_err(format!("Could not use argument {}: {}", index, e))
        });
    }
    if let Ok(log) = py_obj.extract::<PyRef<Log>>() {
        return log.into_input(input_types).map_err(|e| {
            PyValueError::new_err(format!("Could not use argument {}: {}", index, e))
        });
    }

    // 1) try all in‑memory importers
    let mut recognised = None;
    for importer in PYTHON_IMPORTERS {
        match importer(py_obj, input_types) {
            PyImport::Input(input) => return Ok(input),
            PyImport::NotSupported(file_handler) => recognised = recognised.or(file_handler),
            PyImport::NotRecognised => {}
        }
    }

    let input = if let Some(file_handler) = recognised {
        return Err(pm4py_object_not_supported(file_handler, input_types));
    } else if let Ok(content) = py_obj.extract::<String>() {
        if input_types.contains(&&EbiInputType::StringList) {
            return Err(PyValueError::new_err(format!(
                "Could not import argument {}. Expected a list or tuple of strings, not a single string.",
                index
            )));
        }

        // parse the content string
        input_types.attempt_parse(MultipleReader::String(content)).map_err(|e| {
            PyValueError::new_err(format!("Failed to parse argument {}, which was given as a string literal. Last attempted parsing gave the error {}. Expected {}.", index, e, input_types.get_possible_inputs().join_with(", ", " or ")))
        })?
    } else {
        //did not manage to parse the input
        return Err(PyValueError::new_err(format!(
            "Could not import argument {}. Expected {}.",
            index,
            input_types.get_possible_inputs().join_with(", ", " or ")
        )));
    };

    Ok(input)
}

#[cfg(test)]
mod tests {
    use crate::surfaces::python::python_export::natural_to_num_biguints;
    use ebi_objects::ebi_arithmetic::malachite::{
        base::num::basic::traits::{One, Zero},
        Natural,
    };

    #[test]
    fn num_bigint_conversion() {
        let n_mal = Natural::ZERO;
        let n_num = natural_to_num_biguints(&n_mal);
        assert_eq!(n_num.to_string(), "0");

        let n_mal = Natural::ONE;
        let n_num = natural_to_num_biguints(&n_mal);
        assert_eq!(n_num.to_string(), "1");

        let n_str = "1234567897987987987";
        let n_mal = n_str.parse::<Natural>().unwrap();
        let n_num = natural_to_num_biguints(&n_mal);
        assert_eq!(n_num.to_string(), n_str);

        let n_str = "4564654564356546736574566574687756894756176468774647617687746947461746796474665474878934424516";
        let n_mal = n_str.parse::<Natural>().unwrap();
        let n_num = natural_to_num_biguints(&n_mal);
        assert_eq!(n_num.to_string(), n_str);
    }

    // The generated module (`#[pymodule] fn _ebi`) is not built for tests (it would define PyInit__ebi twice at link time), so it is tested from Python, in tests/python.
}
