use crate::{
    ebi_framework::{
        ebi_input::FallibleImporterError, extract_parameter_values, EbiFileHandler,
        EBI_FILE_HANDLERS,
    },
    multiple_reader::MultipleReader,
};
use clap::ArgMatches;
use ebi_objects::{
    anyhow::{anyhow, Context, Error, Result},
    EbiObject,
};

/// Ebi objects are defined in their own crate.
///
/// This module adds helper functions, which Rust only allows if they are part of a crate-defined trait.
pub trait EbiObjectTypeHelper {
    fn read_as_object(
        &self,
        reader: &mut MultipleReader,
        cli_matches: Option<&ArgMatches>,
        input_index: usize,
    ) -> Result<(EbiObject, &'static EbiFileHandler)>;

    fn read_as_object_with_file_handler(
        &self,
        reader: &mut MultipleReader,
        cli_matches: Option<&ArgMatches>,
        input_index: usize,
        conversion_error: &mut Option<(Error, &EbiFileHandler)>,
        file_handler: &'static EbiFileHandler,
    ) -> Result<EbiObject>;
}

impl EbiObjectTypeHelper for ebi_objects::EbiObjectType {
    fn read_as_object(
        &self,
        reader: &mut MultipleReader,
        cli_matches: Option<&ArgMatches>,
        input_index: usize,
    ) -> Result<(EbiObject, &'static EbiFileHandler)> {
        let mut conversion_error = None;
        for file_handler in EBI_FILE_HANDLERS {
            if let Ok(object) = self.read_as_object_with_file_handler(
                reader,
                cli_matches,
                input_index,
                &mut conversion_error,
                file_handler,
            ) {
                return Ok((object, file_handler));
            }
        }

        if let Some((error, file_handler)) = conversion_error {
            Err(error).context(anyhow!(
                "File was recognised as {} .{}, but could not be converted to {}.",
                file_handler.article,
                file_handler.file_extension,
                self
            ))
        } else {
            Err(anyhow!(
            "File could not be recognised. If you know the file format, try validating it with `Ebi validate [file type]'."
        ))
        }
    }

    fn read_as_object_with_file_handler(
        &self,
        reader: &mut MultipleReader,
        cli_matches: Option<&ArgMatches>,
        input_index: usize,
        conversion_error: &mut Option<(Error, &EbiFileHandler)>,
        file_handler: &'static EbiFileHandler,
    ) -> Result<EbiObject> {
        for importer in file_handler.object_importers {
            //attempt to import
            if &importer.get_type() == self
                && let Ok(importer_parameter_values) =
                    extract_parameter_values(cli_matches, importer.parameters(), input_index)
                && let Ok(object) = (importer.get_importer())(
                    reader.get().context("Could not obtain reader.")?.as_mut(),
                    &importer_parameter_values,
                )
            {
                //object parsed; return it
                return Ok(object);
            }
        }
        for importer in file_handler.object_importers_fallible {
            if &importer.get_type() == self {
                //attempt to import
                if let Ok(importer_parameter_values) =
                    extract_parameter_values(cli_matches, importer.parameters(), input_index)
                {
                    {
                        match (importer.get_importer())(
                            reader.get().context("Could not obtain reader.")?.as_mut(),
                            &importer_parameter_values,
                        ) {
                            Ok(object) => return Ok(object), //object parsed; return it
                            Err(FallibleImporterError::ConversionError(e)) => {
                                *conversion_error = Some((e, file_handler));
                            }
                            Err(FallibleImporterError::ImporterError(_)) => {}
                        }
                    }
                }
            }
        }
        Err(anyhow!("not parsed"))
    }
}
