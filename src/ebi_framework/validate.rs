use ebi_objects::{anyhow::Result, Importable};
use std::io::BufRead;

/// Attempt to import a file with default parameter values and returns whether that was successful.
pub trait Validate: Importable {
    /// Attempts to import a file with default parameter values and returns whether that was successful.
    fn validate(reader: &mut dyn BufRead) -> Result<()>
    where
        Self: Sized,
    {
        match Self::import(reader, &Self::default_importer_parameter_values()) {
            Ok(_) => Ok(()),
            Err(x) => Err(x),
        }
    }
}

impl<T> Validate for T where T: Importable {}
