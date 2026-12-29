use crate::{
    ebi_framework::{
        ebi_input::FallibleImporterError, extract_parameter_values, EbiCommand, EbiFileHandler,
        EbiInputType, EBI_COMMANDS, EBI_FILE_HANDLERS,
    },
    multiple_reader::MultipleReader,
};
use clap::ArgMatches;
use ebi_objects::{
    anyhow::{anyhow, Context, Error, Result},
    traits::importable::ImporterParameterValues,
    EbiObject,
};
use std::collections::BTreeSet;

/// Helper functions for [ebi_objects::EbiObjectType]s.
///
/// Ebi objects are defined in their own crate.
///
/// This module adds helper functions, which Rust only allows if they are part of a crate-defined trait.
pub trait EbiObjectTypeHelper {
    /// Attempt to read an object from the CLI.
    fn read_as_object(
        &self,
        reader: &mut MultipleReader,
        cli_matches: Option<&ArgMatches>,
        input_index: usize,
    ) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)>;

    /// Attempt to read an object from the CLI using only `file_handler`.
    fn read_as_object_with_file_handler(
        &self,
        reader: &mut MultipleReader,
        cli_matches: Option<&ArgMatches>,
        input_index: usize,
        conversion_error: &mut Option<(Error, &EbiFileHandler)>,
        file_handler: &'static EbiFileHandler,
    ) -> Result<(EbiObject, ImporterParameterValues)>;

    /// Returns the [EbiCommand]s for which this [ebi_objects::EbiObjectType is an input.
    fn get_applicable_commands(&self) -> BTreeSet<Vec<&'static EbiCommand>>;

    /// Returns the file handlers that have a (non-fallible) [crate::ebi_framework::EbiObjectImporter] for this [ebi_objects::EbiObjectType].
    fn get_file_handlers(&self) -> Vec<&'static EbiFileHandler>;

    /// Returns the file handlers that have a fallible [crate::ebi_framework::EbiObjectImporterFallible] for this [ebi_objects::EbiObjectType].
    fn get_file_handlers_fallible(&self) -> Vec<&'static EbiFileHandler>;
}

impl EbiObjectTypeHelper for ebi_objects::EbiObjectType {
    fn read_as_object(
        &self,
        reader: &mut MultipleReader,
        cli_matches: Option<&ArgMatches>,
        input_index: usize,
    ) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)> {
        let mut conversion_error = None;
        for file_handler in EBI_FILE_HANDLERS {
            if let Ok((object, importer_parameter_values)) = self.read_as_object_with_file_handler(
                reader,
                cli_matches,
                input_index,
                &mut conversion_error,
                file_handler,
            ) {
                return Ok((object, file_handler, importer_parameter_values));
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
    ) -> Result<(EbiObject, ImporterParameterValues)> {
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
                return Ok((object, importer_parameter_values));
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
                            Ok(object) => return Ok((object, importer_parameter_values)), //object parsed; return it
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

    fn get_applicable_commands(&self) -> BTreeSet<Vec<&'static EbiCommand>> {
        let mut result = EBI_COMMANDS.all_command_paths();
        result.retain(|path| {
            if let EbiCommand::Command { input_types, .. } = path[path.len() - 1] {
                for input_typess in input_types.iter() {
                    for input_typesss in input_typess.iter() {
                        if input_typesss == &&EbiInputType::AnyObject
                            || input_typesss == &&EbiInputType::Object(self.clone())
                        {
                            return true;
                        }
                    }
                }
            }
            false
        });
        result
    }

    fn get_file_handlers(&self) -> Vec<&'static EbiFileHandler> {
        let mut result = vec![];
        for file_handler in EBI_FILE_HANDLERS.iter() {
            for importer in file_handler.object_importers {
                if &importer.get_type() == self {
                    result.push(file_handler);
                    break;
                }
            }
        }
        result
    }

    fn get_file_handlers_fallible(&self) -> Vec<&'static EbiFileHandler> {
        let mut result = vec![];
        for file_handler in EBI_FILE_HANDLERS.iter() {
            for importer in file_handler.object_importers_fallible {
                if &importer.get_type() == self {
                    result.push(file_handler);
                    break;
                }
            }
        }
        result
    }
}
