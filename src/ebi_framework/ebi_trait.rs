use super::{
    EbiCommand, EbiFileHandler, EBI_COMMANDS, EBI_FILE_HANDLERS, {EbiInput, EbiInputType},
};
use crate::{
    ebi_commands::ebi_command_validate::ebi_validate,
    ebi_framework::{extract_parameter_values, EbiFileHandlers, EbiTraitImporter, EbiTraitObject},
    ebi_traits::{
        EbiTraitActivities, EbiTraitBoundedSemantics, EbiTraitEventLog,
        EbiTraitEventLogEventAttributes, EbiTraitEventLogTraceAttributes, EbiTraitFiniteLanguage,
        EbiTraitFiniteStochasticLanguage, EbiTraitGraphable, EbiTraitQueriableStochasticLanguage,
        EbiTraitSemantics, EbiTraitStochasticDeterministicSemantics,
        EbiTraitStochasticPartiallyOrderedSemantics,
    },
    multiple_reader::MultipleReader,
};
use clap::ArgMatches;
use ebi_objects::{
    anyhow::{anyhow, Context, Result},
    ebi_arithmetic::Fraction,
    traits::importable::ImporterParameterValues,
};
use std::{
    collections::{BTreeSet, HashSet},
    fmt::Debug,
};
use strum_macros::{Display, EnumIter, EnumString};

/// Enum of all traits.
#[derive(Clone, Copy, PartialEq, Eq, EnumIter, Hash, Default, EnumString, Display)]
pub enum EbiTrait {
    /// Allows for access to activities.
    #[strum(serialize = "activities")]
    Activities,

    /// Allows for iteration over traces of events without attributes attached.
    #[default]
    #[strum(serialize = "event log")]
    EventLog,

    /// Allows for iteration over traces of events with attributes attached to events.
    #[strum(serialize = "event log with event attributes")]
    EventLogEventAttributes,

    /// Allows for iteration over traces of events with attributes attached to traces.
    #[strum(serialize = "event log with trace attributes")]
    EventLogTraceAttributes,

    /// Allows for traversal of a state space, which is guaranteed to be finite.
    #[strum(serialize = "bounded semantics")]
    BoundedSemantics,

    /// Allows for iteration over traces (trace variants), without attributes attached.
    #[strum(serialize = "finite language")]
    FiniteLanguage,

    /// Allows for iteration over traces and their probabilities.
    #[strum(serialize = "finite stochastic language")]
    FiniteStochasticLanguage,

    /// Allows for the creation of a graph.
    #[strum(serialize = "graphable")]
    Graphable,

    /// Allows for the querying of an object for the probability of a given trace, automaton or language.
    #[strum(serialize = "queriable stochastic language")]
    QueriableStochasticLanguage,

    /// Allows for traversal of a state space.
    #[strum(serialize = "semantics")]
    Semantics,

    /// Allows for traversal of a state space and its probabilities if the activities determine the state deterministically.
    #[strum(serialize = "stochastic deterministic semantics")]
    StochasticDeterministicSemantics,

    /// Allows for traversal of a state space and its probabilities if that state space is partially ordered.
    #[strum(serialize = "stochastic partially ordered semantics")]
    StochasticPartiallyOrderedSemantics,

    /// Allows for traversal of a state space and its probabilities.
    #[strum(serialize = "stochastic semantics")]
    StochasticSemantics,
}

impl EbiTrait {
    /// Get all file handlers that can import to this trait.
    pub fn get_file_handlers(&self) -> Vec<&'static EbiFileHandler> {
        let mut result = HashSet::new();
        for file_handler in EBI_FILE_HANDLERS {
            for importer in file_handler.trait_importers {
                if &importer.get_trait() == self {
                    result.insert(file_handler);
                }
            }
        }

        let mut result: Vec<&EbiFileHandler> = result.into_iter().collect();
        result.sort();
        result
    }

    /// Return the article (a/an) of the name of the trait.
    pub fn get_article(&self) -> &str {
        match self {
            EbiTrait::EventLog => "an",
            EbiTrait::EventLogEventAttributes => "an",
            EbiTrait::EventLogTraceAttributes => "an",
            EbiTrait::BoundedSemantics => "a",
            EbiTrait::FiniteLanguage => "a",
            EbiTrait::FiniteStochasticLanguage => "a",
            EbiTrait::QueriableStochasticLanguage => "a",
            EbiTrait::StochasticDeterministicSemantics => "a",
            EbiTrait::StochasticPartiallyOrderedSemantics => "a",
            EbiTrait::StochasticSemantics => "a",
            EbiTrait::Semantics => "a",
            EbiTrait::Graphable => "a",
            EbiTrait::Activities => "",
        }
    }

    /// Return all commands that have this trait as an import.
    pub fn get_applicable_commands(&self) -> BTreeSet<Vec<&'static EbiCommand>> {
        let mut result = EBI_COMMANDS.all_command_paths();
        result.retain(|path| {
            if let EbiCommand::Command { input_types, .. } = path[path.len() - 1] {
                for input_typess in input_types.iter() {
                    for input_typesss in input_typess.iter() {
                        if input_typesss == &&EbiInputType::Trait(*self) {
                            return true;
                        }
                    }
                }
            }
            false
        });
        result
    }

    /// Returns an explanation of the trait.
    pub fn get_explanation(&self) -> &str {
        match self {
            EbiTrait::BoundedSemantics => EbiTraitBoundedSemantics::trait_explanation(),
            EbiTrait::EventLog => <ebi_objects::EventLog as EbiTraitEventLog>::trait_explanation(),
            EbiTrait::EventLogEventAttributes => {
                <ebi_objects::EventLogEventAttributes as EbiTraitEventLogEventAttributes>::trait_explanation()
            }
            EbiTrait::EventLogTraceAttributes => {
                <ebi_objects::EventLogTraceAttributes as EbiTraitEventLogTraceAttributes>::trait_explanation()
            }
            EbiTrait::FiniteLanguage => <ebi_objects::FiniteLanguage as EbiTraitFiniteLanguage>::trait_explanation(),
            EbiTrait::FiniteStochasticLanguage => {
                <ebi_objects::FiniteStochasticLanguage as EbiTraitFiniteStochasticLanguage>::trait_explanation()
            }
            EbiTrait::QueriableStochasticLanguage => {
                <ebi_objects::StochasticProcessTree as EbiTraitQueriableStochasticLanguage>::trait_explanation()
            }
            EbiTrait::Semantics => EbiTraitSemantics::trait_explanation(),
            EbiTrait::StochasticPartiallyOrderedSemantics => {
                EbiTraitStochasticPartiallyOrderedSemantics::trait_explanation()
            }
            EbiTrait::StochasticDeterministicSemantics => {
                EbiTraitStochasticDeterministicSemantics::trait_explanation()
            }
            EbiTrait::StochasticSemantics => EbiTraitSemantics::trait_explanation(),
            EbiTrait::Graphable => <ebi_objects::LabelledPetriNet as EbiTraitGraphable>::trait_explanation(),
            EbiTrait::Activities => <ebi_objects::EventLog as EbiTraitActivities>::trait_explanation(),
        }
    }

    /// Attempt to read the trait.
    ///
    /// `importer_parameter_values` is a function that returns the [ImporterParameterValues] for an importer.
    pub fn try_read(
        &self,
        reader: &mut MultipleReader,
        importer_parameter_values: &impl Fn(
            &'static EbiTraitImporter,
        ) -> Result<ImporterParameterValues>,
    ) -> Result<(
        EbiTraitObject,
        &'static EbiFileHandler,
        ImporterParameterValues,
    )> {
        let mut error = None;
        for file_handler in EBI_FILE_HANDLERS {
            for importer in file_handler.trait_importers {
                if &importer.get_trait() == self {
                    match importer_parameter_values(importer) {
                        Ok(ipv) =>
                    //attempt to import
                    match importer.import(reader.get().with_context(|| "Obtaining reader.")?.as_mut(), &ipv)
                            .with_context(|| {format!("The last attempted importer was: {}.", file_handler)})
                            .with_context(|| format!("Attempting to parse file as either {}.\nIf you know the type of your file, use `Ebi {}` to check it.", self.get_file_handlers().as_slice().show_file_handlers().join(", "), ebi_validate!())) {
                            Ok(object) => {return Ok((object, file_handler, ipv));}, //object parsed, return it
                            Err(err) => {error = Some(err);}
                        }
                        Err(err) => error = Some(err),
                    }
                }
            }
        }
        Err(error.unwrap())
    }

    /// Attempt to read the trait from the CLI.
    pub fn try_read_cli(
        &self,
        reader: &mut MultipleReader,
        cli_matches: &ArgMatches,
        input_index: usize,
        number_of_inputs: usize,
    ) -> Result<(
        EbiTraitObject,
        &'static EbiFileHandler,
        ImporterParameterValues,
    )> {
        self.try_read(reader, &|importer| {
            extract_parameter_values(
                cli_matches,
                importer.parameters(),
                input_index,
                number_of_inputs,
            )
        })
    }

    /// Attempt to read the trait from the reader, using default importer parameters.
    pub fn try_read_default(
        &self,
        reader: &mut MultipleReader,
    ) -> Result<(
        EbiTraitObject,
        &'static EbiFileHandler,
        ImporterParameterValues,
    )> {
        self.try_read(reader, &|importer| Ok(importer.default_parameter_values()))
    }
}

impl Ord for EbiTrait {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.to_string()
            .to_lowercase()
            .cmp(&other.to_string().to_lowercase())
    }
}

impl PartialOrd for EbiTrait {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Debug for EbiTrait {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Display::fmt(&self, f)
    }
}

/// Takes an [EbiInput] and unwraps it into a [Box]ed version of itself, if that is possible.
pub trait FromEbiTraitObject {
    /// Takes an [EbiInput] and unwraps it into a [Box]ed version of itself, if that is possible.
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>>;
}

impl FromEbiTraitObject for Fraction {
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::Fraction(e, _) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "Cannot read {} {} as a fraction.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}

impl FromEbiTraitObject for usize {
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::Usize(e, _) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "Cannot read {} {} as an integer.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}

impl FromEbiTraitObject for String {
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::String(e, _) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "Cannot read {} {} as an integer.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}

impl FromEbiTraitObject for Vec<String> {
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::StringList(e, _) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "Cannot read {} {} as a list of text.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{EbiTrait, FromEbiTraitObject};
    use crate::{
        ebi_framework::{
            ebi_input::{TEST_INPUT_TYPE_STRING, TEST_INPUT_TYPE_USIZE},
            EbiInput,
        },
        surfaces::java::java_object_handler::JavaObjectHandlerQueryImport,
    };
    use strum::IntoEnumIterator;

    #[test]
    fn traits() {
        for etrait in EbiTrait::iter() {
            etrait.get_applicable_commands();
            etrait.get_article();
            etrait.get_java_object_handlers_that_can_import();
            etrait.to_string();
            let _ = format!("{:?}", etrait);
        }

        let _ =
            String::from_trait_object(EbiInput::String("xyz".to_string(), &TEST_INPUT_TYPE_STRING));
    }

    #[test]
    #[should_panic]
    fn unreachable_string() {
        String::from_trait_object(EbiInput::Usize(1, &TEST_INPUT_TYPE_USIZE)).unwrap();
    }

    #[test]
    #[should_panic]
    fn unreachable_usize() {
        usize::from_trait_object(EbiInput::String("abc".to_string(), &TEST_INPUT_TYPE_STRING))
            .unwrap();
    }
}
