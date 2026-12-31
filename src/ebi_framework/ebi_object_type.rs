use crate::{
    ebi_framework::{
        ebi_input::FallibleImporterError, extract_parameter_values, EbiCommand, EbiFileHandler,
        EbiInputType, EbiObjectImporter, EbiObjectImporterFallible, EBI_COMMANDS,
        EBI_FILE_HANDLERS,
    },
    multiple_reader::MultipleReader,
};
use clap::ArgMatches;
use ebi_objects::{
    anyhow::{anyhow, Context, Result},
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
    /// Attempt to read an object.
    fn try_read(
        &self,
        reader: &mut MultipleReader,
        importer_parameter_values: &impl Fn(
            &'static EbiObjectImporter,
        ) -> Result<ImporterParameterValues>,
        fallible_importer_parameter_values: &impl Fn(
            &'static EbiObjectImporterFallible,
        ) -> Result<ImporterParameterValues>,
    ) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)>;

    /// Attempt to read an object from CLI.
    fn try_read_cli(
        &self,
        reader: &mut MultipleReader,
        cli_matches: &ArgMatches,
        input_index: usize,
        number_of_inputs: usize,
    ) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)>;

    /// Attempt to read an object with default importer parameters.
    fn try_read_default(
        &self,
        reader: &mut MultipleReader,
    ) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)>;

    fn try_read_with_file_handler(
        &self,
        reader: &mut MultipleReader,
        file_handler: &'static EbiFileHandler,
        importer_parameter_values: &impl Fn(
            &'static EbiObjectImporter,
        ) -> Result<ImporterParameterValues>,
        fallible_importer_parameter_values: &impl Fn(
            &'static EbiObjectImporterFallible,
        ) -> Result<ImporterParameterValues>,
    ) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)>;

    fn try_read_with_file_handler_default(
        &self,
        reader: &mut MultipleReader,
        file_handler: &'static EbiFileHandler,
    ) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)>;

    /// Returns the [EbiCommand]s for which this [ebi_objects::EbiObjectType is an input.
    fn get_applicable_commands(&self) -> BTreeSet<Vec<&'static EbiCommand>>;

    /// Returns the file handlers that have a (non-fallible) [crate::ebi_framework::EbiObjectImporter] for this [ebi_objects::EbiObjectType].
    fn get_file_handlers(&self) -> Vec<&'static EbiFileHandler>;

    /// Returns the file handlers that have a fallible [crate::ebi_framework::EbiObjectImporterFallible] for this [ebi_objects::EbiObjectType].
    fn get_file_handlers_fallible(&self) -> Vec<&'static EbiFileHandler>;
}

impl EbiObjectTypeHelper for ebi_objects::EbiObjectType {
    fn try_read(
        &self,
        reader: &mut MultipleReader,
        importer_parameter_values: &impl Fn(
            &'static EbiObjectImporter,
        ) -> Result<ImporterParameterValues>,
        fallible_importer_parameter_values: &impl Fn(
            &'static EbiObjectImporterFallible,
        ) -> Result<ImporterParameterValues>,
    ) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)> {
        for file_handler in EBI_FILE_HANDLERS {
            for importer in file_handler.object_importers {
                if &importer.get_type() == self {
                    //attempt to import

                    match importer_parameter_values(importer) {
                        Ok(ipv) => {
                            if let Ok(object) = (importer.get_importer())(
                                reader.get().context("Could not obtain reader.")?.as_mut(),
                                &ipv,
                            ) {
                                //object parsed; return it
                                return Ok((object, file_handler, ipv));
                            }
                        }
                        Err(_) => {}
                    }
                }
            }
        }

        let mut conversion_error = None;
        for file_handler in EBI_FILE_HANDLERS {
            for importer in file_handler.object_importers_fallible {
                if &importer.get_type() == self {
                    //attempt to import
                    match fallible_importer_parameter_values(importer) {
                        Ok(ipv) => match (importer.get_importer())(
                            reader.get().context("Could not obtain reader.")?.as_mut(),
                            &ipv,
                        ) {
                            Ok(object) => return Ok((object, file_handler, ipv)), //object parsed; return it
                            Err(FallibleImporterError::ConversionError(e)) => {
                                conversion_error = Some((e, file_handler));
                            }
                            Err(FallibleImporterError::ImporterError(_)) => {}
                        },
                        Err(_) => {}
                    }
                }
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

    fn try_read_cli(
        &self,
        reader: &mut MultipleReader,
        cli_matches: &ArgMatches,
        input_index: usize,
        number_of_inputs: usize,
    ) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)> {
        self.try_read(
            reader,
            &|importer| {
                extract_parameter_values(
                    cli_matches,
                    importer.parameters(),
                    input_index,
                    number_of_inputs,
                )
            },
            &|importer| {
                extract_parameter_values(
                    cli_matches,
                    importer.parameters(),
                    input_index,
                    number_of_inputs,
                )
            },
        )
    }

    fn try_read_default(
        &self,
        reader: &mut MultipleReader,
    ) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)> {
        self.try_read(
            reader,
            &|importer| Ok(importer.default_parameter_values()),
            &|importer| Ok(importer.default_parameter_values()),
        )
    }

    fn try_read_with_file_handler(
        &self,
        reader: &mut MultipleReader,
        file_handler: &'static EbiFileHandler,
        importer_parameter_values: &impl Fn(
            &'static EbiObjectImporter,
        ) -> Result<ImporterParameterValues>,
        fallible_importer_parameter_values: &impl Fn(
            &'static EbiObjectImporterFallible,
        ) -> Result<ImporterParameterValues>,
    ) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)> {
        let mut conversion_error = None;
        for importer in file_handler.object_importers {
            if &importer.get_type() == self {
                //attempt to import

                match importer_parameter_values(importer) {
                    Ok(ipv) => {
                        if let Ok(object) = (importer.get_importer())(
                            reader.get().context("Could not obtain reader.")?.as_mut(),
                            &ipv,
                        ) {
                            //object parsed; return it
                            return Ok((object, file_handler, ipv));
                        }
                    }
                    Err(_) => {}
                }
            }
        }
        for importer in file_handler.object_importers_fallible {
            if &importer.get_type() == self {
                //attempt to import
                match fallible_importer_parameter_values(importer) {
                    Ok(ipv) => match (importer.get_importer())(
                        reader.get().context("Could not obtain reader.")?.as_mut(),
                        &ipv,
                    ) {
                        Ok(object) => return Ok((object, file_handler, ipv)), //object parsed; return it
                        Err(FallibleImporterError::ConversionError(e)) => {
                            conversion_error = Some((e, file_handler));
                        }
                        Err(FallibleImporterError::ImporterError(_)) => {}
                    },
                    Err(_) => {}
                }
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

    fn try_read_with_file_handler_default(
        &self,
        reader: &mut MultipleReader,
        file_handler: &'static EbiFileHandler,
    ) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)> {
        self.try_read_with_file_handler(
            reader,
            file_handler,
            &|importer| Ok(importer.default_parameter_values()),
            &|importer| Ok(importer.default_parameter_values()),
        )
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
