use super::{
    ebi_file_handler::EBI_FILE_HANDLERS,
    ebi_trait::{EbiTrait, FromEbiTraitObject},
    EbiCommand, EBI_COMMANDS,
};
use crate::{
    ebi_framework::{ebi_file_handler::EbiFileHandler, EbiTraitObject},
    ebi_traits::{
        EbiTraitActivities, EbiTraitBoundedSemantics, EbiTraitEventLog,
        EbiTraitEventLogEventAttributes, EbiTraitEventLogTraceAttributes, EbiTraitFiniteLanguage,
        EbiTraitFiniteStochasticLanguage, EbiTraitGraphable, EbiTraitQueriableStochasticLanguage,
        EbiTraitSemantics, EbiTraitStochasticDeterministicSemantics,
        EbiTraitStochasticPartiallyOrderedSemantics, EbiTraitStochasticSemantics,
    },
    multiple_reader::MultipleReader,
};
use ebi_objects::{
    anyhow::{anyhow, Context, Error, Result},
    ebi_arithmetic::{ConstFraction, Fraction},
    traits::importable::{ImporterParameter, ImporterParameterValues},
    EbiObject, EbiObjectType,
};
use std::{
    collections::BTreeSet,
    fmt::{self, Debug, Display},
    io::BufRead,
    path::PathBuf,
};
use strum_macros::{EnumIs, EnumIter, IntoStaticStr};

/// Keeps a parsed input object.
#[allow(clippy::large_enum_variant)]
pub enum EbiInput {
    /// An object only known to be a trait
    Trait(EbiTraitObject, EbiInputSource),

    /// An object
    Object(EbiObject, EbiInputSource),

    /// A string
    String(String, &'static EbiInputType),

    /// An index number
    Usize(usize, &'static EbiInputType),

    /// A file handler
    FileHandler(EbiFileHandler),

    /// A fractional number
    Fraction(Fraction, &'static EbiInputType),

    /// A string list.
    StringList(Vec<String>, &'static EbiInputType),
}

impl EbiInput {
    /// Transform the [EbiInput] into a particular type.
    pub fn to_type<T: FromEbiTraitObject + ?Sized>(self) -> Result<Box<T>> {
        FromEbiTraitObject::from_trait_object(self)
    }

    /// Return the type of the [EbiInput].
    pub fn get_type(&self) -> EbiInputType {
        match self {
            EbiInput::Trait(t, _) => EbiInputType::Trait(t.get_trait()),
            EbiInput::Object(o, _) => EbiInputType::Object(o.get_type()),
            EbiInput::String(_, input_type) => (*input_type).clone(),
            EbiInput::Usize(_, input_type) => (*input_type).clone(),
            EbiInput::FileHandler(_) => EbiInputType::FileHandler,
            EbiInput::Fraction(_, input_type) => (*input_type).clone(),
            EbiInput::StringList(_, input_type) => (*input_type).clone(),
        }
    }

    /// Returns where the input was obtained from.
    pub fn source(&self) -> &EbiInputSource {
        match self {
            EbiInput::Trait(_, ebi_input_source) => ebi_input_source,
            EbiInput::Object(_, ebi_input_source) => ebi_input_source,
            EbiInput::String(_, _) => &EbiInputSource::Other,
            EbiInput::Usize(_, _) => &EbiInputSource::Other,
            EbiInput::FileHandler(_) => &EbiInputSource::Other,
            EbiInput::Fraction(_, _) => &EbiInputSource::Other,
            EbiInput::StringList(_, _) => &EbiInputSource::Other,
        }
    }
}

/// If an input of a command can be a fixed set of options, this macro creates the input type (without a default).
#[macro_export]
macro_rules! EbiInputTypeEnum {
    ($t:ident) => {
        EbiInputType::String(Some($t::VARIANTS), None)
    };
}

/// If an input of a command can be a fixed set of options, this macro creates the input type (with a default).
#[macro_export]
macro_rules! EbiInputTypeEnumDefault {
    ($t:ident, $d:expr) => {
        EbiInputType::String(Some($t::VARIANTS), Some($d.into_str()))
    };
}

/// The type of an input object.
///
/// If multiple input options apply, then this must be all file-based (`Trait`, `Object` or `AnyObject`) or a single other type.
#[derive(PartialEq, Eq, EnumIter, Clone, Debug, EnumIs)]
pub enum EbiInputType {
    /// A trait.
    Trait(EbiTrait),

    /// An object.
    Object(EbiObjectType),

    /// Any object.
    AnyObject,

    /// A file handler.
    FileHandler,

    ///Fields: allowed values, default value.
    /// If the allowed values are limited, consider using an enum annotated with #[derive([ebi_derive::EbiInputEnum])], and &[&[EbiInputTypeEnum]!(type)] as input type.
    String(Option<&'static [&'static str]>, Option<&'static str>),

    /// Fields: minimum, maximum, default value.
    Usize(Option<usize>, Option<usize>, Option<usize>),

    /// Fields: minimum, maximum, default value.
    Fraction(
        Option<ConstFraction>,
        Option<ConstFraction>,
        Option<ConstFraction>,
    ),

    /// A list of texts, such as the activity labels of a trace.
    /// On the command line it is the last argument and takes all remaining values; a command can have at most one.
    StringList,
}

impl EbiInputType {
    /// Returns a default value for the input type.
    pub fn default_value(&self) -> Option<String> {
        match self {
            EbiInputType::Trait(_) => None,
            EbiInputType::Object(_) => None,
            EbiInputType::AnyObject => None,
            EbiInputType::FileHandler => None,
            EbiInputType::String(_, string) => string.as_ref().map(|string| string.to_string()),
            EbiInputType::Usize(_, _, integer) => {
                integer.as_ref().map(|integer| integer.to_string())
            }
            EbiInputType::Fraction(_, _, default) => {
                default.as_ref().map(|fraction| fraction.to_string())
            }
            EbiInputType::StringList => None,
        }
    }

    /// Returns the article for the input type (a/an).
    pub fn get_article(&self) -> &str {
        match self {
            EbiInputType::Trait(t) => t.get_article(),
            EbiInputType::Object(o) => o.get_article(),
            EbiInputType::AnyObject => "an",
            EbiInputType::String(_, _) => "a",
            EbiInputType::Usize(_, _, _) => "an",
            EbiInputType::FileHandler => "a",
            EbiInputType::Fraction(_, _, _) => "a",
            EbiInputType::StringList => "a",
        }
    }

    /// Returns the commands for which this [EbiInputType] can serve as an input.
    pub fn all_consuming_commands(&self) -> BTreeSet<Vec<&'static EbiCommand>> {
        let mut result = EBI_COMMANDS.all_command_paths();
        result.retain(|path| {
            if let EbiCommand::Command { input_types, .. } = path[path.len() - 1] {
                for input_typess in input_types.iter() {
                    for input_typesss in input_typess.iter() {
                        if input_typesss == &self {
                            return true;
                        }
                    }
                }
            }
            false
        });
        result
    }
}

impl Display for EbiInputType {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            EbiInputType::Trait(t) => Display::fmt(t, f),
            EbiInputType::Object(o) => Display::fmt(o, f),
            EbiInputType::AnyObject => write!(f, "object"),
            EbiInputType::String(Some(allowed_values), _) => {
                write!(f, "either one of `{}`", allowed_values.join("`, `"))
            }
            EbiInputType::String(None, _) => write!(f, "text"),
            EbiInputType::Usize(Some(min), Some(max), _) => {
                write!(
                    f,
                    "integer between {} (inclusive) and {} (inclusive)",
                    min, max
                )
            }
            EbiInputType::Usize(None, Some(max), _) => {
                write!(f, "integer below or equal to {}", max)
            }
            EbiInputType::Usize(Some(min), None, _) => {
                write!(f, "integer equal to or above {}", min)
            }
            EbiInputType::Usize(None, None, _) => {
                write!(f, "integer")
            }
            EbiInputType::FileHandler => write!(f, "file"),
            EbiInputType::Fraction(Some(min), Some(max), _) => {
                write!(
                    f,
                    "fraction between {} (inclusive) and {} (inclusive)",
                    min, max
                )
            }
            EbiInputType::Fraction(None, Some(max), _) => {
                write!(f, "fraction below or equal to {}", max)
            }
            EbiInputType::Fraction(Some(min), None, _) => {
                write!(f, "fraction equal to or above {}", min)
            }
            EbiInputType::Fraction(None, None, _) => {
                write!(f, "fraction")
            }
            EbiInputType::StringList => write!(f, "list of text"),
        }
    }
}

pub mod list_of_types {
    use crate::{
        ebi_framework::{
            ebi_input::try_read_as_any_object, extract_parameter_values, EbiFileHandler,
            EbiFileHandlers, EbiInput, EbiInputType, EbiObjectImporter, EbiObjectImporterFallible,
            EbiObjectTypeHelper, EbiTraitImporter, EBI_FILE_HANDLERS,
        },
        multiple_reader::MultipleReader,
        text::Joiner,
    };
    use clap::{builder::ValueParser, value_parser, ArgMatches};
    use ebi_objects::{
        anyhow::{anyhow, Context, Result},
        ebi_arithmetic::{Fraction, FractionNotParsedYet},
        traits::importable::{ImporterParameter, ImporterParameterValues},
    };
    use std::{
        collections::{BTreeSet, HashSet},
        path::PathBuf,
    };

    /// Provides methods on arrays of [EbiInputType]s.
    pub trait EbiInputTypes {
        /// Returns the default.
        fn default_value(&self) -> Option<String>;

        /// Returns the union of all possible input parameters.
        fn union_importer_parameters(&self) -> BTreeSet<&'static ImporterParameter>;

        /// Attempt to parse an input as any of the given input types. Returns the last error if unsuccessful.
        fn try_read(
            &self,
            reader: &mut MultipleReader,
            trait_importer_parameter_values: &impl Fn(
                &'static EbiTraitImporter,
            ) -> Result<ImporterParameterValues>,
            object_importer_parameter_values: &impl Fn(
                &'static EbiObjectImporter,
            ) -> Result<ImporterParameterValues>,
            fallible_object_importer_parameter_values: &impl Fn(
                &'static EbiObjectImporterFallible,
            )
                -> Result<ImporterParameterValues>,
        ) -> Result<EbiInput>;

        /// Attempt to parse an input as any of the given input types. Returns the last error if unsuccessful.
        fn try_read_cli(
            &self,
            cli_matches: &ArgMatches,
            cli_id: &str,
            input_index: usize,
            number_of_inputs: usize,
        ) -> Result<(EbiInput, Option<MultipleReader>)>;

        /// Attempt to parse an input as any of the given input types with default importer parameters.
        /// Returns the last error if unsuccessful.
        fn try_read_default(&self, reader: &mut MultipleReader) -> Result<EbiInput>;

        /// Returns a CLI parser that can handle the list (it is not possible in Ebi to mix files and non-files).
        fn get_parser_of_list(&self) -> ValueParser;

        /// Returns the list of possible inputs as a human readable string.
        fn get_possible_inputs(&self) -> Vec<String>;

        /// Returns the list of possible inputs as a human readable string in Latex.
        fn get_possible_inputs_with_latex(&self) -> Vec<String>;

        /// Returns the list of possible inputs as a human readable string in HTML.
        fn get_possible_inputs_with_html(&self) -> Vec<String>;

        /// Returns the list of possible inputs as file extensions.
        fn get_possible_input_extensions(&self) -> Vec<String>;

        /// Returns the list of possible inputs as a human readable string in HTML with short names.
        fn get_possible_inputs_with_html_short(&self) -> Vec<String>;

        /// Returns the list of possible inputs as a human readable string with their articles.
        fn possible_inputs_as_strings_with_articles(&self, last_connector: &str) -> String;
    }

    impl EbiInputTypes for &[&'static EbiInputType] {
        fn default_value(&self) -> Option<String> {
            self.iter()
                .filter_map(|input_type| input_type.default_value())
                .next()
        }

        fn union_importer_parameters(&self) -> BTreeSet<&'static ImporterParameter> {
            let mut result = BTreeSet::new();
            for input_type in *self {
                match input_type {
                    EbiInputType::Trait(ebi_trait) => {
                        //look for file handlers that can import this trait
                        for file_handler in EBI_FILE_HANDLERS {
                            for importer in file_handler.trait_importers {
                                if &importer.get_trait() == ebi_trait {
                                    //found an importer for this trait; copy its parameters
                                    for parameter in importer.parameters() {
                                        result.insert(parameter);
                                    }
                                }
                            }
                        }
                    }
                    EbiInputType::Object(ebi_object_type) => {
                        //look for file handlers that cn import this object
                        for file_handler in EBI_FILE_HANDLERS {
                            for importer in file_handler.object_importers {
                                if &importer.get_type() == ebi_object_type {
                                    //found an importer for this trait; copy its parameters
                                    for parameter in importer.parameters() {
                                        result.insert(parameter);
                                    }
                                }
                            }
                            for importer in file_handler.object_importers_fallible {
                                if &importer.get_type() == ebi_object_type {
                                    //found an importer for this trait; copy its parameters
                                    for parameter in importer.parameters() {
                                        result.insert(parameter);
                                    }
                                }
                            }
                        }
                    }
                    EbiInputType::AnyObject => {
                        //look for any object importer
                        for file_handler in EBI_FILE_HANDLERS {
                            for importer in file_handler.object_importers {
                                //found an importer; copy its parameters
                                for parameter in importer.parameters() {
                                    result.insert(parameter);
                                }
                            }
                        }
                    }
                    _ => {}
                }
            }
            result
        }

        /// Attempt to parse an input as any of the given input types. Returns the last error if unsuccessful.
        fn try_read(
            &self,
            reader: &mut MultipleReader,
            trait_importer_parameter_values: &impl Fn(
                &'static EbiTraitImporter,
            ) -> Result<ImporterParameterValues>,
            object_importer_parameter_values: &impl Fn(
                &'static EbiObjectImporter,
            ) -> Result<ImporterParameterValues>,
            fallible_object_importer_parameter_values: &impl Fn(
                &'static EbiObjectImporterFallible,
            )
                -> Result<ImporterParameterValues>,
        ) -> Result<EbiInput> {
            //an input may be of several types; go through each of them
            let mut error = None;
            for input_type in self.iter() {
                //try to parse the input as this type
                match input_type {
                    EbiInputType::Trait(etrait) => {
                        //try to parse a trait
                        match etrait
                            .try_read(reader, trait_importer_parameter_values)
                            .with_context(|| format!("Parsing as the trait `{}`.", etrait))
                        {
                            Ok((object, file_handler, importer_parameter_values)) => {
                                return Ok(EbiInput::Trait(
                                    object,
                                    reader.source(file_handler, importer_parameter_values),
                                ))
                            }
                            Err(e) => error = Some(e),
                        }
                    }
                    EbiInputType::Object(etype) => {
                        //try to parse a specific object
                        match etype
                            .try_read(
                                reader,
                                object_importer_parameter_values,
                                fallible_object_importer_parameter_values,
                            )
                            .with_context(|| format!("Parsing as the object type `{}`.", etype))
                        {
                            Ok((object, file_handler, importer_parameter_values)) => {
                                return Ok(EbiInput::Object(
                                    object,
                                    reader.source(file_handler, importer_parameter_values),
                                ));
                            }
                            Err(e) => error = Some(e),
                        }
                    }
                    EbiInputType::AnyObject => {
                        match try_read_as_any_object(
                            reader,
                            object_importer_parameter_values,
                            fallible_object_importer_parameter_values,
                        )
                        .context("Parsing as any object.")
                        {
                            Ok((object, file_handler, importer_parameter_values)) => {
                                return Ok(EbiInput::Object(
                                    object,
                                    reader.source(file_handler, importer_parameter_values),
                                ));
                            }
                            Err(e) => error = Some(e),
                        }
                    }
                    EbiInputType::FileHandler => {
                        if let MultipleReader::String(string, _) = &reader
                            && let Ok(value) = string.parse::<EbiFileHandler>()
                        {
                            return Ok(EbiInput::FileHandler(value));
                        };
                    }
                    EbiInputType::String(None, _) => {
                        if let MultipleReader::String(string, _) = &reader {
                            return Ok(EbiInput::String(string.clone(), input_type));
                        } else {
                            return Err(anyhow!(
                                "Cannot get a string from a non-string multireader."
                            ));
                        }
                    }
                    EbiInputType::String(Some(allowed_values), _) => {
                        if let MultipleReader::String(string, _) = &reader {
                            if allowed_values.contains(&string.as_str()) {
                                return Ok(EbiInput::String(string.clone(), input_type));
                            } else {
                                error =
                                    Some(anyhow!("value should be one of {:?}", allowed_values));
                            }
                        } else {
                            return Err(anyhow!(
                                "Cannot get a string from a non-string multireader."
                            ));
                        }
                    }
                    EbiInputType::Usize(min, max, _) => {
                        if let MultipleReader::String(string, _) = &reader
                            && let Ok(value) = string.parse::<usize>()
                        {
                            match (min, max) {
                                (None, None) => {
                                    return Ok(EbiInput::Usize(value, input_type));
                                }
                                (None, Some(max)) => {
                                    if max < &value {
                                        error = Some(anyhow!("value should be at most {}", max));
                                    } else {
                                        return Ok(EbiInput::Usize(value, input_type));
                                    }
                                }
                                (Some(min), None) => {
                                    if min > &value {
                                        error = Some(anyhow!("value should be at least {}", min));
                                    } else {
                                        return Ok(EbiInput::Usize(value, input_type));
                                    }
                                }
                                (Some(min), Some(max)) => {
                                    if min > &value || max < &value {
                                        error = Some(anyhow!(
                                            "value should be between {} and {}",
                                            min,
                                            max
                                        ));
                                    } else {
                                        return Ok(EbiInput::Usize(value, input_type));
                                    }
                                }
                            }
                        }
                    }
                    EbiInputType::Fraction(min, max, _) => {
                        if let MultipleReader::String(string, _) = &reader
                            && let Ok(value) = &string.parse::<FractionNotParsedYet>()
                        {
                            let value: Fraction = value.try_into()?;

                            match (min, max) {
                                (None, None) => {
                                    return Ok(EbiInput::Fraction(value.clone(), input_type));
                                }
                                (None, Some(max)) => {
                                    if max < &value {
                                        error = Some(anyhow!("value should be at most {}", max));
                                    } else {
                                        return Ok(EbiInput::Fraction(value.clone(), input_type));
                                    }
                                }
                                (Some(min), None) => {
                                    if min > &value {
                                        error = Some(anyhow!("value should be at least {}", min));
                                    } else {
                                        return Ok(EbiInput::Fraction(value.clone(), input_type));
                                    }
                                }
                                (Some(min), Some(max)) => {
                                    if min > &value || max < &value {
                                        error = Some(anyhow!(
                                            "value should be between {} and {}",
                                            min,
                                            max
                                        ));
                                    } else {
                                        return Ok(EbiInput::Fraction(value.clone(), input_type));
                                    }
                                }
                            }
                        }
                    }
                    EbiInputType::StringList => {
                        //A list has no text form. A surface that cannot carry a list does not offer the command
                        //(see is_in_java and is_in_javascript), and must not guess a convention such as one text per line.
                        error = Some(anyhow!(
                            "A list of texts cannot be given as text; give each text separately."
                        ));
                    }
                }
            }

            match error {
                Some(e) => Err(e),
                None => Err(anyhow!("Argument was not given.")),
            }
        }

        fn try_read_cli(
            &self,
            cli_matches: &ArgMatches,
            cli_id: &str,
            input_index: usize,
            number_of_inputs: usize,
        ) -> Result<(EbiInput, Option<MultipleReader>)> {
            let Some(input_type) = self.iter().next() else {
                return Err(anyhow!("No input type found."));
            };

            match input_type {
                EbiInputType::Trait(_) | EbiInputType::Object(_) | EbiInputType::AnyObject => {
                    // Input must be a file.
                    let mut reader = MultipleReader::try_new_from_cli(cli_matches, cli_id)?;
                    Ok((
                        self.try_read(
                            &mut reader,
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
                            &|importer| {
                                extract_parameter_values(
                                    cli_matches,
                                    importer.parameters(),
                                    input_index,
                                    number_of_inputs,
                                )
                            },
                        )?,
                        Some(reader),
                    ))
                }

                EbiInputType::FileHandler => Ok((
                    cli_matches
                        .get_one::<EbiFileHandler>(cli_id)
                        .map(|value| EbiInput::FileHandler(value.clone()))
                        .ok_or_else(|| anyhow!("Could not parse file handler."))?,
                    None,
                )),

                EbiInputType::String(None, _) => Ok((
                    cli_matches
                        .get_one::<String>(cli_id)
                        .map(|value| EbiInput::String(value.clone(), input_type))
                        .ok_or_else(|| anyhow!("Could not parse string."))?,
                    None,
                )),

                EbiInputType::String(Some(allowed_values), _) => {
                    let value = cli_matches
                        .get_one::<String>(cli_id)
                        .ok_or_else(|| anyhow!("Could not parse string."))?;
                    if allowed_values.contains(&value.as_str()) {
                        Ok((EbiInput::String(value.clone(), input_type), None))
                    } else {
                        Err(anyhow!("Value should be one of {:?}.", allowed_values))
                    }
                }

                EbiInputType::Usize(min, max, _) => {
                    let value = cli_matches
                        .get_one::<usize>(cli_id)
                        .ok_or_else(|| anyhow!("Could not parse integer."))?;
                    match (min, max) {
                        (Some(min), Some(max)) => {
                            if value < min || value > max {
                                Err(anyhow!("Value must be between {} and {}.", min, max))
                            } else {
                                Ok((EbiInput::Usize(*value, input_type), None))
                            }
                        }
                        (Some(min), None) => {
                            if value < min {
                                Err(anyhow!("Value must be below {}.", min))
                            } else {
                                Ok((EbiInput::Usize(*value, input_type), None))
                            }
                        }
                        (None, Some(max)) => {
                            if value > max {
                                Err(anyhow!("Value must be above {}.", max))
                            } else {
                                Ok((EbiInput::Usize(*value, input_type), None))
                            }
                        }
                        (None, None) => Ok((EbiInput::Usize(*value, input_type), None)),
                    }
                }

                EbiInputType::StringList => Ok((
                    cli_matches
                        .get_many::<String>(cli_id)
                        .ok_or_else(|| anyhow!("Could not parse string list."))
                        .map(|values| {
                            EbiInput::StringList(values.cloned().collect(), input_type)
                        })?,
                    None,
                )),

                EbiInputType::Fraction(min, max, _) => {
                    let value = cli_matches
                        .get_one::<FractionNotParsedYet>(cli_id)
                        .ok_or_else(|| anyhow!("Could not parse string list."))?;
                    let value: Fraction = value.try_into()?;

                    match (min, max) {
                        (Some(min), Some(max)) => {
                            if min > &value || max < &value {
                                Err(anyhow!("Value must be between {} and {}.", min, max))
                            } else {
                                Ok((EbiInput::Fraction(value, input_type), None))
                            }
                        }
                        (Some(min), None) => {
                            if min > &value {
                                Err(anyhow!("Value must be below {}.", min))
                            } else {
                                Ok((EbiInput::Fraction(value, input_type), None))
                            }
                        }
                        (None, Some(max)) => {
                            if max > &value {
                                Err(anyhow!("Value must be above {}.", max))
                            } else {
                                Ok((EbiInput::Fraction(value, input_type), None))
                            }
                        }
                        (None, None) => Ok((EbiInput::Fraction(value, input_type), None)),
                    }
                }
            }
        }

        fn try_read_default(&self, reader: &mut MultipleReader) -> Result<EbiInput> {
            self.try_read(
                reader,
                &|importer| Ok(importer.default_parameter_values()),
                &|importer| Ok(importer.default_parameter_values()),
                &|importer| Ok(importer.default_parameter_values()),
            )
        }

        fn get_parser_of_list(&self) -> ValueParser {
            match self[0] {
                EbiInputType::Trait(_) => value_parser!(PathBuf),
                EbiInputType::Object(_) => value_parser!(PathBuf),
                EbiInputType::AnyObject => value_parser!(PathBuf),
                EbiInputType::String(_, _) => value_parser!(String),
                EbiInputType::Usize(_, _, _) => value_parser!(usize).into(),
                EbiInputType::FileHandler => value_parser!(EbiFileHandler).into(),
                EbiInputType::Fraction(_, _, _) => value_parser!(FractionNotParsedYet).into(),
                EbiInputType::StringList => value_parser!(String),
            }
        }

        fn get_possible_inputs(&self) -> Vec<String> {
            let mut result = HashSet::new();

            for input_type in *self {
                match input_type {
                    EbiInputType::Trait(t) => {
                        result.extend(t.get_file_handlers().as_slice().show_file_handlers());
                    }
                    EbiInputType::Object(o) => {
                        result.extend(o.get_file_handlers().as_slice().show_file_handlers());
                        result.extend(
                            o.get_file_handlers_fallible()
                                .as_slice()
                                .show_file_handlers(),
                        );
                    }
                    EbiInputType::AnyObject => {
                        result.extend(
                            EBI_FILE_HANDLERS
                                .iter()
                                .collect::<Vec<_>>()
                                .as_slice()
                                .show_file_handlers(),
                        );
                    }
                    EbiInputType::String(Some(allowed_values), _) => {
                        result.insert(format!("either one of `{}`", allowed_values.join("`, `")));
                    }
                    EbiInputType::String(None, _) => {
                        result.insert("text".to_string());
                    }
                    EbiInputType::Usize(Some(min), Some(max), _) => {
                        result.insert(format!("integer between {} and {}", min, max));
                    }
                    EbiInputType::Usize(None, Some(max), _) => {
                        result.insert(format!("integer below or equal to {}", max));
                    }
                    EbiInputType::Usize(Some(min), _, _) => {
                        result.insert(format!("integer above or equal to {}", min));
                    }
                    EbiInputType::Usize(_, _, _) => {
                        result.insert("integer".to_string());
                    }
                    EbiInputType::FileHandler => {
                        let extensions: Vec<String> = EBI_FILE_HANDLERS
                            .iter()
                            .filter_map(|file_type| {
                                if file_type.validator.is_some() {
                                    Some(file_type.file_extension.to_string())
                                } else {
                                    None
                                }
                            })
                            .collect();
                        result.insert(
                            "the file extension of any file type supported by Ebi (".to_owned()
                                + extensions.join_with(", ", " or ").as_str()
                                + ")",
                        );
                    }
                    EbiInputType::Fraction(Some(min), Some(max), _) => {
                        result.insert(format!("fraction between {} and {}", min, max));
                    }
                    EbiInputType::Fraction(None, Some(max), _) => {
                        result.insert(format!("fraction below {}", max));
                    }
                    EbiInputType::Fraction(Some(min), None, _) => {
                        result.insert(format!("fraction above {}", min));
                    }
                    EbiInputType::Fraction(None, None, _) => {
                        result.insert("fraction".to_string());
                    }
                    EbiInputType::StringList => {
                        result.insert("list of text".to_string());
                    }
                };
            }

            result.into_iter().collect::<Vec<_>>()
        }

        fn get_possible_inputs_with_latex(&self) -> Vec<String> {
            let mut result = HashSet::new();

            for input_type in *self {
                match input_type {
                    EbiInputType::Trait(t) => {
                        result.extend(t.get_file_handlers().as_slice().show_file_handlers_latex());
                    }
                    EbiInputType::Object(o) => {
                        result.extend(o.get_file_handlers().as_slice().show_file_handlers_latex());
                        result.extend(
                            o.get_file_handlers_fallible()
                                .as_slice()
                                .show_file_handlers_latex()
                                .into_iter()
                                .map(|mut s| {
                                    s += "\\textsuperscript{\\textdagger}";
                                    s
                                }),
                        );
                    }
                    EbiInputType::AnyObject => {
                        result.extend(
                            EBI_FILE_HANDLERS
                                .iter()
                                .collect::<Vec<_>>()
                                .as_slice()
                                .show_file_handlers_latex(),
                        );
                    }
                    EbiInputType::String(Some(allowed_values), _) => {
                        result.insert(format!(
                            "either one of `{}`",
                            allowed_values.join_with("`, `", "` or `")
                        ));
                    }
                    EbiInputType::String(None, _) => {
                        result.insert("text".to_string());
                    }
                    EbiInputType::Usize(Some(min), Some(max), _) => {
                        result.insert(format!("integer between {} and {}", min, max));
                    }
                    EbiInputType::Usize(None, Some(max), _) => {
                        result.insert(format!("integer below {}", max));
                    }
                    EbiInputType::Usize(Some(min), _, _) => {
                        result.insert(format!("integer above {}", min));
                    }
                    EbiInputType::Usize(_, _, _) => {
                        result.insert("integer".to_string());
                    }
                    EbiInputType::FileHandler => {
                        let extensions: Vec<String> = EBI_FILE_HANDLERS
                            .iter()
                            .filter_map(|file_type| {
                                if file_type.validator.is_some() {
                                    Some(file_type.file_extension.to_string())
                                } else {
                                    None
                                }
                            })
                            .collect();
                        result.insert(
                            "the file extension of any file type supported by Ebi (".to_owned()
                                + extensions.join_with(", ", " or ").as_str()
                                + ")",
                        );
                    }
                    EbiInputType::Fraction(Some(min), Some(max), _) => {
                        result.insert(format!("fraction between {} and {}", min, max));
                    }
                    EbiInputType::Fraction(None, Some(max), _) => {
                        result.insert(format!("fraction below {}", max));
                    }
                    EbiInputType::Fraction(Some(min), _, _) => {
                        result.insert(format!("fraction above {}", min));
                    }
                    EbiInputType::Fraction(_, _, _) => {
                        result.insert("fraction".to_string());
                    }
                    EbiInputType::StringList => {
                        result.insert("list of text".to_string());
                    }
                };
            }

            result.into_iter().collect::<Vec<_>>()
        }

        fn get_possible_inputs_with_html(&self) -> Vec<String> {
            let mut result = BTreeSet::new();

            for input_type in *self {
                match input_type {
                    EbiInputType::Trait(t) => {
                        result.extend(t.get_file_handlers().as_slice().show_file_handlers_html());
                    }
                    EbiInputType::Object(o) => {
                        result.extend(o.get_file_handlers().as_slice().show_file_handlers_html());
                        result.extend(
                        o.get_file_handlers_fallible().as_slice().show_file_handlers_html()
                            .into_iter()
                            .map(|mut s| {
                                s += "<span title=\"This file type is converted on import, and this conversion may fail.\">*</span>";
                                s
                            }),
                    );
                    }
                    EbiInputType::AnyObject => {
                        result.extend(
                            EBI_FILE_HANDLERS
                                .iter()
                                .collect::<Vec<_>>()
                                .as_slice()
                                .show_file_handlers_html(),
                        );
                    }
                    EbiInputType::String(Some(allowed_values), _) => {
                        result.extend(allowed_values.iter().map(|x| format!("`{}`", x)));
                    }
                    EbiInputType::String(None, _) => {
                        result.insert("text".to_string());
                    }
                    EbiInputType::Usize(Some(min), Some(max), _) => {
                        result.insert(format!("integer between {} and {}", min, max));
                    }
                    EbiInputType::Usize(None, Some(max), _) => {
                        result.insert(format!("integer below {}", max));
                    }
                    EbiInputType::Usize(Some(min), _, _) => {
                        result.insert(format!("integer above {}", min));
                    }
                    EbiInputType::Usize(_, _, _) => {
                        result.insert("integer".to_string());
                    }
                    EbiInputType::FileHandler => {
                        let extensions: Vec<String> = EBI_FILE_HANDLERS
                            .iter()
                            .filter_map(|file_type| {
                                if file_type.validator.is_some() {
                                    Some(file_type.file_extension.to_string())
                                } else {
                                    None
                                }
                            })
                            .collect();
                        result.insert(
                            "the file extension of any file type supported by Ebi (".to_owned()
                                + extensions.join_with(", ", " or ").as_str()
                                + ")",
                        );
                    }
                    EbiInputType::Fraction(Some(min), Some(max), _) => {
                        result.insert(format!("fraction between {} and {}", min, max));
                    }
                    EbiInputType::Fraction(None, Some(max), _) => {
                        result.insert(format!("fraction below {}", max));
                    }
                    EbiInputType::Fraction(Some(min), _, _) => {
                        result.insert(format!("fraction above {}", min));
                    }
                    EbiInputType::Fraction(_, _, _) => {
                        result.insert("fraction".to_string());
                    }
                    EbiInputType::StringList => {
                        result.insert("list of text".to_string());
                    }
                };
            }

            result.into_iter().collect::<Vec<_>>()
        }

        fn get_possible_input_extensions(&self) -> Vec<String> {
            let mut result = BTreeSet::new();

            for input_type in *self {
                match input_type {
                    EbiInputType::Trait(t) => {
                        result.extend(
                            t.get_file_handlers()
                                .iter()
                                .map(|fh| fh.file_extension.to_string()),
                        );
                    }
                    EbiInputType::Object(o) => {
                        result.extend(
                            o.get_file_handlers()
                                .iter()
                                .map(|fh| fh.file_extension.to_string()),
                        );
                        result.extend(
                            o.get_file_handlers_fallible()
                                .iter()
                                .map(|fh| fh.file_extension.to_string()),
                        );
                    }
                    EbiInputType::AnyObject => {
                        result.extend(
                            EBI_FILE_HANDLERS
                                .iter()
                                .map(|fh| fh.file_extension.to_string()),
                        );
                    }
                    _ => {}
                }
            }
            result.into_iter().collect::<Vec<_>>()
        }

        fn get_possible_inputs_with_html_short(&self) -> Vec<String> {
            let mut result = BTreeSet::new();

            for input_type in *self {
                match input_type {
                    EbiInputType::Trait(t) => {
                        result.extend(
                            t.get_file_handlers()
                                .as_slice()
                                .show_file_handlers_html_short(),
                        );
                    }
                    EbiInputType::Object(o) => {
                        result.extend(
                            o.get_file_handlers()
                                .as_slice()
                                .show_file_handlers_html_short(),
                        );
                        result.extend(
                        o.get_file_handlers_fallible().as_slice().show_file_handlers_html_short()
                            .into_iter()
                            .map(|mut s| {
                                s += "<span title=\"This file type is converted on import, and this conversion may fail.\">*</span>";
                                s
                            }),
                    );
                    }
                    EbiInputType::AnyObject => {
                        result.extend(
                            EBI_FILE_HANDLERS
                                .iter()
                                .collect::<Vec<_>>()
                                .as_slice()
                                .show_file_handlers_html_short(),
                        );
                    }
                    EbiInputType::String(Some(allowed_values), _) => {
                        result.extend(allowed_values.iter().map(|x| format!("`{}`", x)));
                    }
                    EbiInputType::String(None, _) => {
                        result.insert("text".to_string());
                    }
                    EbiInputType::Usize(Some(min), Some(max), _) => {
                        result.insert(format!("integer between {} and {}", min, max));
                    }
                    EbiInputType::Usize(None, Some(max), _) => {
                        result.insert(format!("integer below {}", max));
                    }
                    EbiInputType::Usize(Some(min), _, _) => {
                        result.insert(format!("integer above {}", min));
                    }
                    EbiInputType::Usize(_, _, _) => {
                        result.insert("integer".to_string());
                    }
                    EbiInputType::FileHandler => {
                        let extensions: Vec<String> = EBI_FILE_HANDLERS
                            .iter()
                            .filter_map(|file_type| {
                                if file_type.validator.is_some() {
                                    Some(file_type.file_extension.to_string())
                                } else {
                                    None
                                }
                            })
                            .collect();
                        result.insert(
                            "the file extension of any file type supported by Ebi (".to_owned()
                                + extensions.join_with(", ", " or ").as_str()
                                + ")",
                        );
                    }
                    EbiInputType::Fraction(Some(min), Some(max), _) => {
                        result.insert(format!("fraction between {} and {}", min, max));
                    }
                    EbiInputType::Fraction(None, Some(max), _) => {
                        result.insert(format!("fraction below {}", max));
                    }
                    EbiInputType::Fraction(Some(min), _, _) => {
                        result.insert(format!("fraction above {}", min));
                    }
                    EbiInputType::Fraction(_, _, _) => {
                        result.insert("fraction".to_string());
                    }
                    EbiInputType::StringList => {
                        result.insert("list of text".to_string());
                    }
                };
            }

            result.into_iter().collect::<Vec<_>>()
        }

        fn possible_inputs_as_strings_with_articles(&self, last_connector: &str) -> String {
            let list = self.get_possible_inputs();
            list.join_with(", ", last_connector)
        }
    }
}

pub mod list_of_list_of_types {
    use crate::{
        ebi_framework::{
            ebi_importer_parameters, ebi_input::cli_id, EbiInput, EbiInputType, EbiInputTypes,
        },
        MultipleReader,
    };
    use clap::{Arg, ArgAction, ArgMatches, Command};
    use ebi_objects::anyhow::{anyhow, Context, Result};

    /// Functions on lists of lists of [EbiInputType].
    pub trait EbiInputTypess {
        /// Returns whether a command takes a list of [String]s.
        fn takes_a_string_list(&self) -> bool;

        /// Extends a CLI Command with the [EbiInputType]s.
        fn build_cli(
            &self,
            input_names: &'static [&'static str],
            input_helps: &'static [&'static str],
            command: Command,
        ) -> Command;

        /// Extends a CLI command with [crate::ebi_objects::ImporterParameter]s.
        fn build_cli_importer_parameters(&self, command: Command) -> Command;

        // Reads inputs from a parsed command line by opening
        /// the files and selecting the importers.
        fn try_read_cli(
            &self,
            input_names: &[&str],
            cli_matches: &ArgMatches,
        ) -> Result<Vec<(EbiInput, Option<MultipleReader>)>>;
    }

    impl EbiInputTypess for &[&[&'static EbiInputType]] {
        fn takes_a_string_list(&self) -> bool {
            self.iter()
                .any(|alternatives| alternatives.contains(&&EbiInputType::StringList))
        }

        fn build_cli(
            &self,
            input_names: &[&'static str],
            input_helps: &[&'static str],
            mut command: Command,
        ) -> Command {
            for (i, (input_name, (input_type, input_help))) in input_names
                .iter()
                .zip(self.iter().zip(input_helps.iter()))
                .enumerate()
            {
                let mut arg = Arg::new(cli_id(input_name, i, input_names.len()))
                    .action(ArgAction::Set)
                    .value_name(input_name)
                    .help(input_help)
                    .value_parser(input_type.get_parser_of_list())
                    .long_help(input_type.possible_inputs_as_strings_with_articles(" and "));

                if let Some(default) = input_type.default_value() {
                    arg = arg.required(false).default_value(default);
                } else {
                    arg = arg.required(true);
                }

                if input_type.contains(&&EbiInputType::StringList) {
                    //takes all remaining values, so it must be the last argument
                    arg = arg.num_args(0..);
                }

                command = command.arg(arg);
            }
            command
        }

        fn build_cli_importer_parameters(&self, mut command: Command) -> Command {
            for (input_index, inputs) in self.iter().enumerate() {
                let merged_importer_parameters = inputs.union_importer_parameters();
                command = ebi_importer_parameters::build_cli(
                    command,
                    merged_importer_parameters,
                    input_index,
                    self.len(),
                );
            }
            command
        }

        fn try_read_cli(
            &self,
            input_names: &[&str],
            cli_matches: &ArgMatches,
        ) -> Result<Vec<(EbiInput, Option<MultipleReader>)>> {
            self.iter()
                .enumerate()
                .map(|(input_index, input_types)| {
                    log::info!("Reading parameter {}.", input_names[input_index]);
                    let cli_id = cli_id(input_names[input_index], input_index, input_names.len());
                    input_types
                        .try_read_cli(cli_matches, &cli_id, input_index, self.len())
                        .with_context(|| anyhow!("Reading parameter {}.", input_names[input_index]))
                })
                .collect()
        }
    }
}

/// Indicates how the [EbiInput] was obtained.
pub enum EbiInputSource {
    /// Indicates that the [EbiInput] was read from a file.
    File {
        file_handler: &'static EbiFileHandler,
        path: PathBuf,
        importer_parameter_values: ImporterParameterValues,
    },

    /// Indicates that the [EbiInput] was read from STDIN or a pipe.
    STDIN {
        file_handler: &'static EbiFileHandler,
        importer_parameter_values: ImporterParameterValues,
    },

    /// Indicates that the [EbiInput] was obtained from a command-line argument, a library-function-call parameter, or a hard-coded constant.
    Other,
}

impl EbiInputSource {
    /// Returns the file handler with which the object was imported, if any.
    pub fn file_handler(&self) -> Option<&'static EbiFileHandler> {
        match self {
            EbiInputSource::File { file_handler, .. } => Some(file_handler),
            EbiInputSource::STDIN { file_handler, .. } => Some(file_handler),
            EbiInputSource::Other => None,
        }
    }

    /// Returns which importer parameter values were used at import.
    pub fn importer_parameter_values(&self) -> Option<&ImporterParameterValues> {
        match self {
            EbiInputSource::File {
                importer_parameter_values,
                ..
            }
            | EbiInputSource::STDIN {
                importer_parameter_values,
                ..
            } => Some(importer_parameter_values),
            EbiInputSource::Other => None,
        }
    }
}

/// Wrapper enum for importers of traits.
#[derive(Debug, Clone)]
pub enum EbiTraitImporter {
    /// Importer of the [EbiTraitActivities] trait.
    Activities(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<Box<dyn EbiTraitActivities>>,
        &'static [ImporterParameter],
    ),

    /// Importer of the [EbiTraitBoundedSemantics] trait.
    BoundedSemantics(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiTraitBoundedSemantics>,
        &'static [ImporterParameter],
    ),

    /// Importer of the [EbiTraitFiniteLanguage] trait.
    FiniteLanguage(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<Box<dyn EbiTraitFiniteLanguage>>,
        &'static [ImporterParameter],
    ),

    /// Importer of the [EbiTraitFiniteStochasticLanguage] trait.
    FiniteStochasticLanguage(
        fn(
            &mut dyn BufRead,
            &ImporterParameterValues,
        ) -> Result<Box<dyn EbiTraitFiniteStochasticLanguage>>,
        &'static [ImporterParameter],
    ),

    /// Importer of the [EbiTraitQueriableStochasticLanguage] trait.
    QueriableStochasticLanguage(
        fn(
            &mut dyn BufRead,
            &ImporterParameterValues,
        ) -> Result<Box<dyn EbiTraitQueriableStochasticLanguage>>,
        &'static [ImporterParameter],
    ),

    /// Importer of the [EbiTraitEventLog] trait.
    EventLog(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<Box<dyn EbiTraitEventLog>>,
        &'static [ImporterParameter],
    ),

    /// Importer of the [EbiTraitEventLogEventAttributes] trait.
    EventLogEventAttributes(
        fn(
            &mut dyn BufRead,
            &ImporterParameterValues,
        ) -> Result<Box<dyn EbiTraitEventLogEventAttributes>>,
        &'static [ImporterParameter],
    ),

    /// Importer of the [EbiTraitEventLogTraceAttributes] trait.
    EventLogTraceAttributes(
        fn(
            &mut dyn BufRead,
            &ImporterParameterValues,
        ) -> Result<Box<dyn EbiTraitEventLogTraceAttributes>>,
        &'static [ImporterParameter],
    ),

    /// Importer of the [EbiTraitSemantics] trait.
    Semantics(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiTraitSemantics>,
        &'static [ImporterParameter],
    ),

    /// Importer of the [EbiTraitStochasticSemantics] trait.
    StochasticSemantics(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiTraitStochasticSemantics>,
        &'static [ImporterParameter],
    ),

    /// Importer of the [EbiTraitStochasticPartiallyOrderedSemantics] trait.
    StochasticPartiallyOrderedSemantics(
        fn(
            &mut dyn BufRead,
            &ImporterParameterValues,
        ) -> Result<EbiTraitStochasticPartiallyOrderedSemantics>,
        &'static [ImporterParameter],
    ),

    /// Importer of the [EbiTraitStochasticDeterministicSemantics] trait.
    StochasticDeterministicSemantics(
        fn(
            &mut dyn BufRead,
            &ImporterParameterValues,
        ) -> Result<EbiTraitStochasticDeterministicSemantics>,
        &'static [ImporterParameter],
    ),

    /// Importer of the EbiTraitGraphable trait.
    Graphable(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<Box<dyn EbiTraitGraphable>>,
        &'static [ImporterParameter],
    ),
}

impl EbiTraitImporter {
    /// Return the [EbiTrait] that this importer imports.
    pub fn get_trait(&self) -> EbiTrait {
        match self {
            EbiTraitImporter::BoundedSemantics(_, _) => EbiTrait::BoundedSemantics,
            EbiTraitImporter::FiniteLanguage(_, _) => EbiTrait::FiniteLanguage,
            EbiTraitImporter::FiniteStochasticLanguage(_, _) => EbiTrait::FiniteStochasticLanguage,
            EbiTraitImporter::QueriableStochasticLanguage(_, _) => {
                EbiTrait::QueriableStochasticLanguage
            }
            EbiTraitImporter::EventLog(_, _) => EbiTrait::EventLog,
            EbiTraitImporter::EventLogEventAttributes(_, _) => EbiTrait::EventLogEventAttributes,
            EbiTraitImporter::EventLogTraceAttributes(_, _) => EbiTrait::EventLogTraceAttributes,
            EbiTraitImporter::Semantics(_, _) => EbiTrait::Semantics,
            EbiTraitImporter::StochasticSemantics(_, _) => EbiTrait::StochasticSemantics,
            EbiTraitImporter::StochasticPartiallyOrderedSemantics(_, _) => {
                EbiTrait::StochasticPartiallyOrderedSemantics
            }
            EbiTraitImporter::StochasticDeterministicSemantics(_, _) => {
                EbiTrait::StochasticDeterministicSemantics
            }
            EbiTraitImporter::Graphable(_, _) => EbiTrait::Graphable,
            EbiTraitImporter::Activities(_, _) => EbiTrait::Activities,
        }
    }

    /// Return the list of [ImporterParameter]s that this importer may use.
    pub fn parameters(&self) -> &'static [ImporterParameter] {
        match self {
            EbiTraitImporter::BoundedSemantics(_, importer_parameters)
            | EbiTraitImporter::FiniteLanguage(_, importer_parameters)
            | EbiTraitImporter::FiniteStochasticLanguage(_, importer_parameters)
            | EbiTraitImporter::QueriableStochasticLanguage(_, importer_parameters)
            | EbiTraitImporter::EventLog(_, importer_parameters)
            | EbiTraitImporter::EventLogEventAttributes(_, importer_parameters)
            | EbiTraitImporter::EventLogTraceAttributes(_, importer_parameters)
            | EbiTraitImporter::Semantics(_, importer_parameters)
            | EbiTraitImporter::StochasticSemantics(_, importer_parameters)
            | EbiTraitImporter::StochasticPartiallyOrderedSemantics(_, importer_parameters)
            | EbiTraitImporter::StochasticDeterministicSemantics(_, importer_parameters)
            | EbiTraitImporter::Graphable(_, importer_parameters)
            | EbiTraitImporter::Activities(_, importer_parameters) => importer_parameters,
        }
    }

    /// Return the default importer parameters for this importer.
    pub fn default_parameter_values(&self) -> ImporterParameterValues {
        let mut result = ImporterParameterValues::default();
        for parameter in self.parameters() {
            result.insert(*parameter, (parameter.default(), false));
        }
        result
    }

    /// Attempt to perform an import.
    pub fn import(
        &self,
        reader: &mut dyn BufRead,
        parameter_values: &ImporterParameterValues,
    ) -> Result<EbiTraitObject> {
        Ok(match self {
            EbiTraitImporter::BoundedSemantics(f, _) => {
                EbiTraitObject::BoundedSemantics((f)(reader, parameter_values)?)
            }
            EbiTraitImporter::FiniteLanguage(f, _) => {
                EbiTraitObject::FiniteLanguage((f)(reader, parameter_values)?)
            }
            EbiTraitImporter::FiniteStochasticLanguage(f, _) => {
                EbiTraitObject::FiniteStochasticLanguage((f)(reader, parameter_values)?)
            }
            EbiTraitImporter::QueriableStochasticLanguage(f, _) => {
                EbiTraitObject::QueriableStochasticLanguage((f)(reader, parameter_values)?)
            }
            EbiTraitImporter::EventLog(f, _) => {
                EbiTraitObject::EventLog((f)(reader, parameter_values)?)
            }
            EbiTraitImporter::EventLogEventAttributes(f, _) => {
                EbiTraitObject::EventLogEventAttributes((f)(reader, parameter_values)?)
            }
            EbiTraitImporter::EventLogTraceAttributes(f, _) => {
                EbiTraitObject::EventLogTraceAttributes((f)(reader, parameter_values)?)
            }
            EbiTraitImporter::Semantics(f, _) => {
                EbiTraitObject::Semantics((f)(reader, parameter_values)?)
            }
            EbiTraitImporter::StochasticSemantics(f, _) => {
                EbiTraitObject::StochasticSemantics((f)(reader, parameter_values)?)
            }
            EbiTraitImporter::StochasticPartiallyOrderedSemantics(f, _) => {
                EbiTraitObject::StochasticPartiallyOrderedSemantics((f)(reader, parameter_values)?)
            }
            EbiTraitImporter::StochasticDeterministicSemantics(f, _) => {
                EbiTraitObject::StochasticDeterministicSemantics((f)(reader, parameter_values)?)
            }
            EbiTraitImporter::Graphable(f, _) => {
                EbiTraitObject::Graphable((f)(reader, parameter_values)?)
            }
            EbiTraitImporter::Activities(f, _) => {
                EbiTraitObject::Activities((f)(reader, parameter_values)?)
            }
        })
    }
}

impl Display for EbiTraitImporter {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.get_trait())
    }
}

/// Wrapper enum for importers of objects.
#[derive(Clone, IntoStaticStr)]
pub enum EbiObjectImporter {
    /// Importer of an [ebi_objects::BusinessProcessModelAndNotation] object.
    BusinessProcessModelAndNotation(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::EventLog] object.
    EventLog(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::EventLogCsv] object.
    EventLogCsv(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::EventLogEventAttributes] object.
    EventLogEventAttributes(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::EventLogOcel] object.
    EventLogOcel(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::EventLogTraceAttributes] object.
    EventLogTraceAttributes(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::EventLogXes] object.
    EventLogXes(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::DirectlyFollowsGraph] object.
    DirectlyFollowsGraph(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::DirectlyFollowsModel] object.
    DirectlyFollowsModel(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::StochasticBusinessProcessModelAndNotation] object.
    StochasticBusinessProcessModelAndNotation(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::StochasticDirectlyFollowsModel] object.
    StochasticDirectlyFollowsModel(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::FiniteLanguage] object.
    FiniteLanguage(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::FiniteStochasticLanguage] object.
    FiniteStochasticLanguage(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::FiniteStochasticPartiallyOrderedLanguage] object.
    FiniteStochasticPartiallyOrderedLanguage(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::LabelledPetriNet] object.
    LabelledPetriNet(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::StochasticDeterministicFiniteAutomaton] object.
    StochasticDeterministicFiniteAutomaton(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::StochasticNondeterministicFiniteAutomaton] object.
    StochasticNondeterministicFiniteAutomaton(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::StochasticLabelledPetriNet] object.
    StochasticLabelledPetriNet(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::LanguageOfAlignments] object.
    LanguageOfAlignments(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::LogOfAlignments] object.
    LogOfAlignments(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::DeterministicFiniteAutomaton] object.
    DeterministicFiniteAutomaton(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::NondeterministicFiniteAutomaton] object.
    NondeterministicFiniteAutomaton(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::ProcessTree] object.
    ProcessTree(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::Executions] object.
    Executions(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::StochasticLanguageOfAlignments] object.
    StochasticLanguageOfAlignments(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::StochasticProcessTree] object.
    StochasticProcessTree(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),

    /// Importer of an [ebi_objects::PartiallyOrderedWorkflowLanguage] object.
    PartiallyOrderedWorkflowLanguage(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject>,
        &'static [ImporterParameter],
    ),
}

impl EbiObjectImporter {
    /// Returns the [EbiObjectType] that this importer will attempt to return.
    pub fn get_type(&self) -> EbiObjectType {
        match self {
            EbiObjectImporter::BusinessProcessModelAndNotation(_, _) => {
                EbiObjectType::BusinessProcessModelAndNotation
            }
            EbiObjectImporter::EventLog(_, _) => EbiObjectType::EventLog,
            EbiObjectImporter::EventLogCsv(_, _) => EbiObjectType::EventLogCsv,
            EbiObjectImporter::EventLogEventAttributes(_, _) => {
                EbiObjectType::EventLogEventAttributes
            }
            EbiObjectImporter::EventLogOcel(_, _) => EbiObjectType::EventLogOcel,
            EbiObjectImporter::EventLogTraceAttributes(_, _) => {
                EbiObjectType::EventLogTraceAttributes
            }
            EbiObjectImporter::EventLogXes(_, _) => EbiObjectType::EventLogXes,
            EbiObjectImporter::DirectlyFollowsGraph(_, _) => EbiObjectType::DirectlyFollowsGraph,
            EbiObjectImporter::DirectlyFollowsModel(_, _) => EbiObjectType::DirectlyFollowsModel,
            EbiObjectImporter::StochasticDirectlyFollowsModel(_, _) => {
                EbiObjectType::StochasticDirectlyFollowsModel
            }
            EbiObjectImporter::FiniteLanguage(_, _) => EbiObjectType::FiniteLanguage,
            EbiObjectImporter::FiniteStochasticLanguage(_, _) => {
                EbiObjectType::FiniteStochasticLanguage
            }
            EbiObjectImporter::FiniteStochasticPartiallyOrderedLanguage(_, _) => {
                EbiObjectType::FiniteStochasticPartiallyOrderedLanguage
            }
            EbiObjectImporter::LabelledPetriNet(_, _) => EbiObjectType::LabelledPetriNet,
            EbiObjectImporter::StochasticBusinessProcessModelAndNotation(_, _) => {
                EbiObjectType::StochasticBusinessProcessModelAndNotation
            }
            EbiObjectImporter::StochasticDeterministicFiniteAutomaton(_, _) => {
                EbiObjectType::StochasticDeterministicFiniteAutomaton
            }
            EbiObjectImporter::StochasticNondeterministicFiniteAutomaton(_, _) => {
                EbiObjectType::StochasticNondeterministicFiniteAutomaton
            }
            EbiObjectImporter::StochasticLabelledPetriNet(_, _) => {
                EbiObjectType::StochasticLabelledPetriNet
            }
            EbiObjectImporter::LanguageOfAlignments(_, _) => EbiObjectType::LanguageOfAlignments,
            EbiObjectImporter::LogOfAlignments(_, _) => EbiObjectType::LogOfAlignments,
            EbiObjectImporter::StochasticLanguageOfAlignments(_, _) => {
                EbiObjectType::StochasticLanguageOfAlignments
            }
            EbiObjectImporter::DeterministicFiniteAutomaton(_, _) => {
                EbiObjectType::DeterministicFiniteAutomaton
            }
            EbiObjectImporter::NondeterministicFiniteAutomaton(_, _) => {
                EbiObjectType::NondeterministicFiniteAutomaton
            }
            EbiObjectImporter::ProcessTree(_, _) => EbiObjectType::ProcessTree,
            EbiObjectImporter::StochasticProcessTree(_, _) => EbiObjectType::StochasticProcessTree,
            EbiObjectImporter::PartiallyOrderedWorkflowLanguage(_, _) => {
                EbiObjectType::PartiallyOrderedWorkflowLanguage
            }
            EbiObjectImporter::Executions(_, _) => EbiObjectType::Executions,
        }
    }

    /// Returns the parameters that this importer may use.
    pub fn parameters(&self) -> &'static [ImporterParameter] {
        match self {
            EbiObjectImporter::BusinessProcessModelAndNotation(_, parameters) => parameters,
            EbiObjectImporter::EventLog(_, parameters) => parameters,
            EbiObjectImporter::EventLogCsv(_, parameters) => parameters,
            EbiObjectImporter::EventLogEventAttributes(_, parameters) => parameters,
            EbiObjectImporter::EventLogOcel(_, parameters) => parameters,
            EbiObjectImporter::EventLogTraceAttributes(_, parameters) => parameters,
            EbiObjectImporter::EventLogXes(_, parameters) => parameters,
            EbiObjectImporter::DirectlyFollowsGraph(_, parameters) => parameters,
            EbiObjectImporter::DirectlyFollowsModel(_, parameters) => parameters,
            EbiObjectImporter::StochasticBusinessProcessModelAndNotation(_, parameters) => {
                parameters
            }
            EbiObjectImporter::StochasticDirectlyFollowsModel(_, parameters) => parameters,
            EbiObjectImporter::FiniteLanguage(_, parameters) => parameters,
            EbiObjectImporter::FiniteStochasticLanguage(_, parameters) => parameters,
            EbiObjectImporter::FiniteStochasticPartiallyOrderedLanguage(_, parameters) => {
                parameters
            }
            EbiObjectImporter::LabelledPetriNet(_, parameters) => parameters,
            EbiObjectImporter::StochasticDeterministicFiniteAutomaton(_, parameters) => parameters,
            EbiObjectImporter::StochasticNondeterministicFiniteAutomaton(_, parameters) => {
                parameters
            }
            EbiObjectImporter::StochasticLabelledPetriNet(_, parameters) => parameters,
            EbiObjectImporter::LanguageOfAlignments(_, parameters) => parameters,
            EbiObjectImporter::LogOfAlignments(_, parameters) => parameters,
            EbiObjectImporter::DeterministicFiniteAutomaton(_, parameters) => parameters,
            EbiObjectImporter::NondeterministicFiniteAutomaton(_, parameters) => parameters,
            EbiObjectImporter::ProcessTree(_, parameters) => parameters,
            EbiObjectImporter::Executions(_, parameters) => parameters,
            EbiObjectImporter::StochasticLanguageOfAlignments(_, parameters) => parameters,
            EbiObjectImporter::StochasticProcessTree(_, parameters) => parameters,
            EbiObjectImporter::PartiallyOrderedWorkflowLanguage(_, parameters) => parameters,
        }
    }

    /// Returns default parameter values for this importer.
    pub fn default_parameter_values(&self) -> ImporterParameterValues {
        let mut result = ImporterParameterValues::default();
        for parameter in self.parameters() {
            result.insert(*parameter, (parameter.default(), false));
        }
        result
    }

    /// Returns the closure that applies this importer.
    pub fn get_importer(
        &self,
    ) -> fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject> {
        match self {
            EbiObjectImporter::BusinessProcessModelAndNotation(importer, _) => *importer,
            EbiObjectImporter::EventLog(importer, _) => *importer,
            EbiObjectImporter::EventLogCsv(importer, _) => *importer,
            EbiObjectImporter::EventLogEventAttributes(importer, _) => *importer,
            EbiObjectImporter::EventLogOcel(importer, _) => *importer,
            EbiObjectImporter::EventLogTraceAttributes(importer, _) => *importer,
            EbiObjectImporter::EventLogXes(importer, _) => *importer,
            EbiObjectImporter::DirectlyFollowsGraph(importer, _) => *importer,
            EbiObjectImporter::DirectlyFollowsModel(importer, _) => *importer,
            EbiObjectImporter::StochasticDirectlyFollowsModel(importer, _) => *importer,
            EbiObjectImporter::FiniteLanguage(importer, _) => *importer,
            EbiObjectImporter::FiniteStochasticLanguage(importer, _) => *importer,
            EbiObjectImporter::FiniteStochasticPartiallyOrderedLanguage(importer, _) => *importer,
            EbiObjectImporter::LabelledPetriNet(importer, _) => *importer,
            EbiObjectImporter::StochasticBusinessProcessModelAndNotation(importer, _) => *importer,
            EbiObjectImporter::StochasticDeterministicFiniteAutomaton(importer, _) => *importer,
            EbiObjectImporter::StochasticNondeterministicFiniteAutomaton(importer, _) => *importer,
            EbiObjectImporter::StochasticLabelledPetriNet(importer, _) => *importer,
            EbiObjectImporter::LanguageOfAlignments(importer, _) => *importer,
            EbiObjectImporter::LogOfAlignments(importer, _) => *importer,
            EbiObjectImporter::StochasticLanguageOfAlignments(importer, _) => *importer,
            EbiObjectImporter::DeterministicFiniteAutomaton(importer, _) => *importer,
            EbiObjectImporter::NondeterministicFiniteAutomaton(importer, _) => *importer,
            EbiObjectImporter::ProcessTree(importer, _) => *importer,
            EbiObjectImporter::StochasticProcessTree(importer, _) => *importer,
            EbiObjectImporter::PartiallyOrderedWorkflowLanguage(importer, _) => *importer,
            EbiObjectImporter::Executions(importer, _) => *importer,
        }
    }
}

impl Display for EbiObjectImporter {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let right: &'static str = self.into();
        write!(f, "{}", right)
    }
}

impl Debug for EbiObjectImporter {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let right: &'static str = self.into();
        write!(f, "{}", right)
    }
}

/// If a [EbiObjectImporterFallible] fails, it will return an error that indicates whether the error originated from importing or from conversion.
#[derive(Debug)]
pub enum FallibleImporterError {
    /// Indicates that the importer encountered an error.
    ImporterError(Error),

    /// Indicates that the importer finished succesfully, but the conversion encountered an error.
    ConversionError(Error),
}

/// Wrapper enum for importers of objects that involve a conversion that may fail.
///
/// Returns an [FallibleImporterError] that indicates whether the error originated from importing or from conversion.
#[derive(Clone, IntoStaticStr)]
pub enum EbiObjectImporterFallible {
    /// Fallible importer of an [ebi_objects::BusinessProcessModelAndNotation] object.
    BusinessProcessModelAndNotation(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::EventLog] object.
    EventLog(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::EventLogTraceAttributes] object.
    EventLogTraceAttributes(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::EventLogCsv] object.
    EventLogCsv(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::EventLogOcel] object.
    EventLogOcel(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::EventLogXes] object.
    EventLogXes(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::DirectlyFollowsGraph] object.
    DirectlyFollowsGraph(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::DirectlyFollowsModel] object.
    DirectlyFollowsModel(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::StochasticDirectlyFollowsModel] object.
    StochasticDirectlyFollowsModel(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::FiniteLanguage] object.
    FiniteLanguage(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::FiniteStochasticLanguage] object.
    FiniteStochasticLanguage(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::LabelledPetriNet] object.
    LabelledPetriNet(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::StochasticDeterministicFiniteAutomaton] object.
    StochasticDeterministicFiniteAutomaton(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::StochasticNondeterministicFiniteAutomaton] object.
    StochasticNondeterministicFiniteAutomaton(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::StochasticLabelledPetriNet] object.
    StochasticLabelledPetriNet(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::LanguageOfAlignments] object.
    LanguageOfAlignments(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::DeterministicFiniteAutomaton] object.
    DeterministicFiniteAutomaton(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::ProcessTree] object.
    ProcessTree(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::Executions] object.
    Executions(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::StochasticLanguageOfAlignments] object.
    StochasticLanguageOfAlignments(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),

    /// Fallible importer of an [ebi_objects::StochasticProcessTree] object.
    StochasticProcessTree(
        fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>,
        &'static [ImporterParameter],
    ),
}

impl EbiObjectImporterFallible {
    /// Returns the [EbiObjectType] that this importer will attempt to return.
    pub fn get_type(&self) -> EbiObjectType {
        match self {
            EbiObjectImporterFallible::BusinessProcessModelAndNotation(_, _) => {
                EbiObjectType::BusinessProcessModelAndNotation
            }
            EbiObjectImporterFallible::EventLog(_, _) => EbiObjectType::EventLog,
            EbiObjectImporterFallible::EventLogCsv(_, _) => EbiObjectType::EventLogCsv,
            EbiObjectImporterFallible::EventLogOcel(_, _) => EbiObjectType::EventLogOcel,
            EbiObjectImporterFallible::EventLogTraceAttributes(_, _) => {
                EbiObjectType::EventLogTraceAttributes
            }
            EbiObjectImporterFallible::EventLogXes(_, _) => EbiObjectType::EventLogXes,
            EbiObjectImporterFallible::DirectlyFollowsGraph(_, _) => {
                EbiObjectType::DirectlyFollowsGraph
            }
            EbiObjectImporterFallible::DirectlyFollowsModel(_, _) => {
                EbiObjectType::DirectlyFollowsModel
            }
            EbiObjectImporterFallible::StochasticDirectlyFollowsModel(_, _) => {
                EbiObjectType::StochasticDirectlyFollowsModel
            }
            EbiObjectImporterFallible::FiniteLanguage(_, _) => EbiObjectType::FiniteLanguage,
            EbiObjectImporterFallible::FiniteStochasticLanguage(_, _) => {
                EbiObjectType::FiniteStochasticLanguage
            }
            EbiObjectImporterFallible::LabelledPetriNet(_, _) => EbiObjectType::LabelledPetriNet,
            EbiObjectImporterFallible::StochasticDeterministicFiniteAutomaton(_, _) => {
                EbiObjectType::StochasticDeterministicFiniteAutomaton
            }
            EbiObjectImporterFallible::StochasticNondeterministicFiniteAutomaton(_, _) => {
                EbiObjectType::StochasticNondeterministicFiniteAutomaton
            }
            EbiObjectImporterFallible::StochasticLabelledPetriNet(_, _) => {
                EbiObjectType::StochasticLabelledPetriNet
            }
            EbiObjectImporterFallible::LanguageOfAlignments(_, _) => {
                EbiObjectType::LanguageOfAlignments
            }
            EbiObjectImporterFallible::StochasticLanguageOfAlignments(_, _) => {
                EbiObjectType::StochasticLanguageOfAlignments
            }
            EbiObjectImporterFallible::DeterministicFiniteAutomaton(_, _) => {
                EbiObjectType::DeterministicFiniteAutomaton
            }
            EbiObjectImporterFallible::ProcessTree(_, _) => EbiObjectType::ProcessTree,
            EbiObjectImporterFallible::StochasticProcessTree(_, _) => {
                EbiObjectType::StochasticProcessTree
            }
            EbiObjectImporterFallible::Executions(_, _) => EbiObjectType::Executions,
        }
    }

    /// Returns the [ImporterParameter]s that this importer may use.
    pub fn parameters(&self) -> &'static [ImporterParameter] {
        match self {
            EbiObjectImporterFallible::BusinessProcessModelAndNotation(_, parameters) => parameters,
            EbiObjectImporterFallible::EventLog(_, parameters) => parameters,
            EbiObjectImporterFallible::EventLogCsv(_, parameters) => parameters,
            EbiObjectImporterFallible::EventLogOcel(_, parameters) => parameters,
            EbiObjectImporterFallible::EventLogTraceAttributes(_, parameters) => parameters,
            EbiObjectImporterFallible::EventLogXes(_, parameters) => parameters,
            EbiObjectImporterFallible::DirectlyFollowsGraph(_, parameters) => parameters,
            EbiObjectImporterFallible::DirectlyFollowsModel(_, parameters) => parameters,
            EbiObjectImporterFallible::StochasticDirectlyFollowsModel(_, parameters) => parameters,
            EbiObjectImporterFallible::FiniteLanguage(_, parameters) => parameters,
            EbiObjectImporterFallible::FiniteStochasticLanguage(_, parameters) => parameters,
            EbiObjectImporterFallible::LabelledPetriNet(_, parameters) => parameters,
            EbiObjectImporterFallible::StochasticDeterministicFiniteAutomaton(_, parameters) => {
                parameters
            }
            EbiObjectImporterFallible::StochasticNondeterministicFiniteAutomaton(_, parameters) => {
                parameters
            }
            EbiObjectImporterFallible::StochasticLabelledPetriNet(_, parameters) => parameters,
            EbiObjectImporterFallible::LanguageOfAlignments(_, parameters) => parameters,
            EbiObjectImporterFallible::DeterministicFiniteAutomaton(_, parameters) => parameters,
            EbiObjectImporterFallible::ProcessTree(_, parameters) => parameters,
            EbiObjectImporterFallible::Executions(_, parameters) => parameters,
            EbiObjectImporterFallible::StochasticLanguageOfAlignments(_, parameters) => parameters,
            EbiObjectImporterFallible::StochasticProcessTree(_, parameters) => parameters,
        }
    }

    /// Returns a set of default importer parameters values for this importer.
    pub fn default_parameter_values(&self) -> ImporterParameterValues {
        let mut result = ImporterParameterValues::default();
        for parameter in self.parameters() {
            result.insert(*parameter, (parameter.default(), false));
        }
        result
    }

    /// Returns a closure that can perform the import.
    pub fn get_importer(
        &self,
    ) -> fn(&mut dyn BufRead, &ImporterParameterValues) -> Result<EbiObject, FallibleImporterError>
    {
        match self {
            EbiObjectImporterFallible::BusinessProcessModelAndNotation(importer, _) => *importer,
            EbiObjectImporterFallible::EventLog(importer, _) => *importer,
            EbiObjectImporterFallible::EventLogCsv(importer, _) => *importer,
            EbiObjectImporterFallible::EventLogOcel(importer, _) => *importer,
            EbiObjectImporterFallible::EventLogTraceAttributes(importer, _) => *importer,
            EbiObjectImporterFallible::EventLogXes(importer, _) => *importer,
            EbiObjectImporterFallible::DirectlyFollowsGraph(importer, _) => *importer,
            EbiObjectImporterFallible::DirectlyFollowsModel(importer, _) => *importer,
            EbiObjectImporterFallible::StochasticDirectlyFollowsModel(importer, _) => *importer,
            EbiObjectImporterFallible::FiniteLanguage(importer, _) => *importer,
            EbiObjectImporterFallible::FiniteStochasticLanguage(importer, _) => *importer,
            EbiObjectImporterFallible::LabelledPetriNet(importer, _) => *importer,
            EbiObjectImporterFallible::StochasticDeterministicFiniteAutomaton(importer, _) => {
                *importer
            }
            EbiObjectImporterFallible::StochasticNondeterministicFiniteAutomaton(importer, _) => {
                *importer
            }
            EbiObjectImporterFallible::StochasticLabelledPetriNet(importer, _) => *importer,
            EbiObjectImporterFallible::LanguageOfAlignments(importer, _) => *importer,
            EbiObjectImporterFallible::StochasticLanguageOfAlignments(importer, _) => *importer,
            EbiObjectImporterFallible::DeterministicFiniteAutomaton(importer, _) => *importer,
            EbiObjectImporterFallible::ProcessTree(importer, _) => *importer,
            EbiObjectImporterFallible::StochasticProcessTree(importer, _) => *importer,
            EbiObjectImporterFallible::Executions(importer, _) => *importer,
        }
    }
}

impl Debug for EbiObjectImporterFallible {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let right: &'static str = self.into();
        write!(f, "{}", right)
    }
}

impl Display for EbiObjectImporterFallible {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let right: &'static str = self.into();
        write!(f, "{}", right)
    }
}

pub fn cli_id(input_name: &str, input_index: usize, number_of_inputs: usize) -> String {
    if number_of_inputs > 1 {
        format!("{}x{}", input_name, input_index)
    } else {
        input_name.to_string()
    }
}

/// Attempt to read from `reader` using any [EbiFileHandler].
pub fn try_read_as_any_object(
    reader: &mut MultipleReader,
    object_importer_parameter_values: &impl Fn(
        &'static EbiObjectImporter,
    ) -> Result<ImporterParameterValues>,
    fallible_object_importer_parameter_values: &impl Fn(
        &'static EbiObjectImporterFallible,
    ) -> Result<ImporterParameterValues>,
) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)> {
    let mut error = None;
    for file_handler in EBI_FILE_HANDLERS {
        //attempt to import
        for importer in file_handler.object_importers {
            match object_importer_parameter_values(importer) {
                Ok(ipv) => {
                    if let Ok(object) = (importer.get_importer())(
                        reader.get().context("Could not obtain reader.")?.as_mut(),
                        &ipv,
                    ) {
                        //object parsed; return it
                        return Ok((object, file_handler, ipv));
                    }
                }
                Err(err) => error = Some(err),
            }
        }
        for importer in file_handler.object_importers_fallible {
            match fallible_object_importer_parameter_values(importer) {
                Ok(ipv) => {
                    if let Ok(object) = (importer.get_importer())(
                        reader.get().context("Could not obtain reader.")?.as_mut(),
                        &ipv,
                    ) {
                        //object parsed; return it
                        return Ok((object, file_handler, ipv));
                    }
                }
                Err(err) => error = Some(err),
            }
        }
    }

    if let Some(err) = error {
        Err(err.context("The last attempted importer returned:"))
    } else {
        Err(anyhow!(
        "File could not be recognised. If you know the file type, try validating it with `Ebi validate [file type]'."
    ))
    }
}

/// Attempt to read from `reader` using any [EbiFileHandler] using default importer parameters.
pub fn try_read_as_any_object_default(
    reader: &mut MultipleReader,
) -> Result<(EbiObject, &'static EbiFileHandler, ImporterParameterValues)> {
    try_read_as_any_object(
        reader,
        &|importer| Ok(importer.default_parameter_values()),
        &|importer| Ok(importer.default_parameter_values()),
    )
}

#[cfg(test)]
pub const TEST_INPUT_TYPE_FRACTION: EbiInputType = EbiInputType::Fraction(None, None, None);
#[allow(unused)]
#[cfg(test)]
pub const TEST_INPUT_TYPE_STRING_LIST: EbiInputType = EbiInputType::StringList;
#[cfg(test)]
pub const TEST_INPUT_TYPE_USIZE: EbiInputType = EbiInputType::Usize(None, None, None);
#[cfg(test)]
pub const TEST_INPUT_TYPE_STRING: EbiInputType = EbiInputType::String(None, None);

#[cfg(test)]
mod tests {
    use super::EbiInputType;
    use crate::{
        ebi_file_handlers::EBI_COMPRESSED_EVENT_LOG,
        ebi_framework::{
            ebi_file_handler::EBI_FILE_HANDLERS,
            ebi_input::{TEST_INPUT_TYPE_FRACTION, TEST_INPUT_TYPE_USIZE},
            EbiInput, EbiInputTypes,
        },
        multiple_reader::{MultipleReader, MultipleReaderSource},
    };
    use ebi_objects::ebi_arithmetic::{Fraction, Zero};
    use std::fs::{self, File};

    #[test]
    fn input_primitives() {
        EbiInput::FileHandler(EBI_COMPRESSED_EVENT_LOG).get_type();
        EbiInput::Fraction(Fraction::zero(), &TEST_INPUT_TYPE_FRACTION).get_type();
        EbiInput::Usize(0, &TEST_INPUT_TYPE_USIZE).get_type();
    }

    #[test]
    fn a_list_of_texts_cannot_be_given_as_one_text() {
        //A surface that cannot carry a list does not offer the command, and
        //must not guess a convention (such as one text per line) either.
        let wanted: &[&'static EbiInputType] = &[&EbiInputType::StringList];
        let mut text = MultipleReader::String("a\nb".to_string(), MultipleReaderSource::Other);
        assert!(wanted.try_read_default(&mut text).is_err());
    }

    #[test]
    fn validators() {
        for file_handler in EBI_FILE_HANDLERS {
            let files = fs::read_dir("./testfiles").unwrap();
            for path in files {
                let file = path.unwrap();
                println!("file {:?}", file.file_name());

                let mut reader =
                    MultipleReader::from_file(File::open(file.path()).unwrap(), &file.path());

                if file_handler.validator.is_some() {
                    println!("\tfile handler {}", file_handler);
                    if !file.file_name().into_string().unwrap().contains("invalid")
                        && file
                            .file_name()
                            .into_string()
                            .unwrap()
                            .ends_with(&(".".to_string() + file_handler.file_extension))
                    {
                        //file handler should be able to accept this file
                        assert!(file_handler.validate_from_reader(&mut reader).is_ok());
                    } else {
                        //file handler should not accept this file
                        assert!(file_handler.validate_from_reader(&mut reader).is_err());
                    }
                }
            }
        }
    }
}
