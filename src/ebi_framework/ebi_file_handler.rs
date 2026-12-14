use super::{
    EbiCommand, FromEbiTraitObject, EBI_COMMANDS, {EbiInput, EbiObjectImporter, EbiTraitImporter},
    {EbiObjectExporter, EbiOutputType},
};
use crate::{
    ebi_commands::ebi_command_validate::EBI_VALIDATE,
    ebi_file_handlers::{
        EBI_BUSINESS_PROCESS_MODEL_AND_NOTATION, EBI_COMPRESSED_EVENT_LOG,
        EBI_DETERMINISTIC_FINITE_AUTOMATON, EBI_DIRECTLY_FOLLOWS_GRAPH, EBI_DIRECTLY_FOLLOWS_MODEL,
        EBI_EVENT_LOG_CSV, EBI_EVENT_LOG_OCEL, EBI_EVENT_LOG_PYTHON, EBI_EVENT_LOG_XES,
        EBI_EXECUTIONS, EBI_FINITE_LANGUAGE, EBI_FINITE_STOCHASTIC_LANGUAGE,
        EBI_FINITE_STOCHASTIC_PARTIALLY_ORDERED_LANGUAGE, EBI_LABELLED_PETRI_NET,
        EBI_LANGUAGE_OF_ALIGNMENTS, EBI_LOLA_NET, EBI_NONDETERMINISTIC_FINITE_AUTOMATON,
        EBI_PARTIALLY_ORDERED_WORKFLOW_LANGUAGE, EBI_PETRI_NET_MARKUP_LANGUAGE,
        EBI_PORTABLE_DOCUMENT_FORMAT, EBI_PORTABLE_NETWORK_GRAPHICS, EBI_PROCESS_TREE,
        EBI_PROCESS_TREE_MARKUP_LANGUAGE, EBI_SCALABLE_VECTOR_GRAPHICS,
        EBI_STOCHASTIC_BUSINESS_PROCESS_MODEL_AND_NOTATION,
        EBI_STOCHASTIC_DETERMINISTIC_FINITE_AUTOMATON, EBI_STOCHASTIC_DIRECTLY_FOLLOWS_MODEL,
        EBI_STOCHASTIC_LABELLED_PETRI_NET, EBI_STOCHASTIC_LANGUAGE_OF_ALIGNMENTS,
        EBI_STOCHASTIC_NONDETERMINISTIC_FINITE_AUTOMATON, EBI_STOCHASTIC_PROCESS_TREE,
    },
    ebi_framework::{EbiObjectImporterFallible, EbiObjectTypeHelper, EbiTrait},
    multiple_reader::MultipleReader,
    surfaces::java::java_object_handler::JavaObjectHandler,
};
use ebi_objects::{
    anyhow::{anyhow, Error, Result},
    traits::importable::ImporterParameter,
    EbiObjectType,
};
use std::{collections::BTreeSet, fmt::Display, hash::Hash, io::BufRead, str::FromStr};

/// The list of file handlers in Ebi.
///
/// The order of this list is important: for the "any object" input type and for trait importers,
/// they are attempted in order. Thus, the more restrictive formats should come first.
pub const EBI_FILE_HANDLERS: &[EbiFileHandler] = &[
    EBI_COMPRESSED_EVENT_LOG,
    EBI_DIRECTLY_FOLLOWS_GRAPH,
    EBI_DETERMINISTIC_FINITE_AUTOMATON,
    EBI_DIRECTLY_FOLLOWS_MODEL,
    EBI_STOCHASTIC_DIRECTLY_FOLLOWS_MODEL,
    EBI_EXECUTIONS,
    EBI_STOCHASTIC_BUSINESS_PROCESS_MODEL_AND_NOTATION,
    EBI_BUSINESS_PROCESS_MODEL_AND_NOTATION,
    EBI_EVENT_LOG_OCEL,
    EBI_EVENT_LOG_XES,
    EBI_FINITE_LANGUAGE,
    EBI_FINITE_STOCHASTIC_LANGUAGE,
    EBI_FINITE_STOCHASTIC_PARTIALLY_ORDERED_LANGUAGE,
    EBI_LABELLED_PETRI_NET,
    EBI_LANGUAGE_OF_ALIGNMENTS,
    EBI_LOLA_NET,
    EBI_PETRI_NET_MARKUP_LANGUAGE,
    EBI_STOCHASTIC_DETERMINISTIC_FINITE_AUTOMATON,
    EBI_STOCHASTIC_LABELLED_PETRI_NET,
    EBI_PROCESS_TREE,
    EBI_STOCHASTIC_LANGUAGE_OF_ALIGNMENTS,
    EBI_STOCHASTIC_PROCESS_TREE,
    EBI_PROCESS_TREE_MARKUP_LANGUAGE,
    EBI_EVENT_LOG_CSV,
    EBI_PORTABLE_DOCUMENT_FORMAT,
    EBI_SCALABLE_VECTOR_GRAPHICS,
    EBI_PORTABLE_DOCUMENT_FORMAT,
    EBI_PORTABLE_NETWORK_GRAPHICS,
    EBI_STOCHASTIC_NONDETERMINISTIC_FINITE_AUTOMATON,
    EBI_PARTIALLY_ORDERED_WORKFLOW_LANGUAGE,
    EBI_NONDETERMINISTIC_FINITE_AUTOMATON,
    EBI_EVENT_LOG_PYTHON,
];

/// A struct with fields that specify how Ebi can import and export a file format.
#[derive(Clone, Debug)]
pub struct EbiFileHandler {
    /// The name of the file type.
    pub name: &'static str,

    /// The article with the name of the file type (`a` or `an`).
    pub article: &'static str,

    /// The file extension of the file format (without period).
    pub file_extension: &'static str,

    /// Indicates whether the file format is to be written as a binary (`true`) or as a [String] (`false`).
    pub is_binary: bool,

    /// A human-readable format specification in Latex format.
    pub format_specification_latex: &'static str,

    /// A function that attempts to parse the format.
    pub validator: Option<fn(&mut dyn BufRead) -> Result<()>>,

    /// This file format can be imported as the given traits.
    /// The order matters: importers are attempted in order.
    pub trait_importers: &'static [EbiTraitImporter],

    /// This file format can be imported as the given objects.
    /// The order matters: importers are attempted in order, fallible importers last.
    /// These importers should only fail if the parser failed or the underlying reader fails. If there is a conversion involved that may fail, list it under `trait_importers_fallible`.
    pub object_importers: &'static [EbiObjectImporter],

    /// This file format can be imported as the given objects.
    /// The order matters: importers are attempted in order, fallible importers last.
    /// These importers perform a conversion that may fail.
    pub object_importers_fallible: &'static [EbiObjectImporterFallible],

    /// This file format can be exported to from the given objects.
    /// The order matters, because if multiple file handlers can export an object, the one that mentions the object earliest is preferred. Should not fail unless the underlying writer yields an error.
    pub object_exporters: &'static [EbiObjectExporter],

    /// This file format can be exported to from the given objects.
    /// The order matters, because if multiple file handlers can export an object, the one that mentions the object earliest is preferred.
    pub object_exporters_fallible: &'static [EbiObjectExporter],

    /// Java importers and exporters.
    pub java_object_handlers: &'static [JavaObjectHandler],
}

impl EbiFileHandler {
    /// Returns commands to which this file type can be an input (fallible importers excluded).
    pub fn get_consuming_commands(&self) -> BTreeSet<Vec<&'static EbiCommand>> {
        let mut result = BTreeSet::new();

        for importer in self.trait_importers {
            result.extend(importer.get_trait().get_applicable_commands());
        }
        for importer in self.object_importers {
            result.extend(importer.get_type().get_applicable_commands());
        }
        if self.validator.is_some() {
            result.insert(vec![&EBI_COMMANDS, &EBI_VALIDATE]);
        }

        result
    }

    /// Returns commands of which this file type can be the output.
    pub fn get_producing_commands(&self) -> BTreeSet<Vec<&'static EbiCommand>> {
        //get objects that can export to this file handler
        let mut objects = vec![];
        for exporter in self.object_exporters {
            objects.push(exporter.get_type());
        }
        for exporter in self.object_exporters_fallible {
            objects.push(exporter.get_type());
        }

        //get commands that can output any of the objects
        let mut result = BTreeSet::new();
        for command_path in EBI_COMMANDS.all_command_paths() {
            if let Some(EbiCommand::Command { output_type, .. }) = command_path.last()
                && let EbiOutputType::ObjectType(x) = output_type
                && objects.contains(x)
            {
                result.insert(command_path);
            }
        }

        result
    }

    /// Returns whether the `object_type` could result from importing this file type.
    pub fn can_import_as_object(&self, object_type: &EbiObjectType) -> Tri {
        for importer in self.object_importers {
            if importer.get_type() == *object_type {
                return Tri::Yes;
            }
        }
        for importer in self.object_importers_fallible {
            if importer.get_type() == *object_type {
                return Tri::Fallible;
            }
        }
        Tri::No
    }

    /// Returns whether the trait could result from importing this file type.
    pub fn can_import_as_trait(&self, trait_type: &EbiTrait) -> bool {
        for importer in self.trait_importers {
            if importer.get_trait() == *trait_type {
                return true;
            }
        }
        false
    }

    /// Returns whether the `object_type` could be exported as this file type.
    pub fn can_export_as_object(&self, object_type: &EbiObjectType) -> Tri {
        for exporter in self.object_exporters {
            if exporter.get_type() == *object_type {
                return Tri::Yes;
            }
        }
        for exporter in self.object_exporters_fallible {
            if exporter.get_type() == *object_type {
                return Tri::Fallible;
            }
        }
        Tri::No
    }

    /// Returns all [ImporterParameter]s that this file type may need.
    pub fn get_importer_parameters(&self) -> BTreeSet<&'static ImporterParameter> {
        let mut result = BTreeSet::new();
        for importer in self.object_importers {
            //found an importer for this trait; copy its parameters
            for parameter in importer.parameters() {
                result.insert(parameter);
            }
        }
        result
    }

    /// Attempts to import from the reader and validate it.
    pub fn validate_from_reader(&self, reader: &mut MultipleReader) -> Result<()> {
        if let Some(validator) = self.validator {
            (validator)(reader.get()?.as_mut())
        } else {
            Err(anyhow!("File hanlder {} does not have a validator.", self))
        }
    }
}

impl FromStr for EbiFileHandler {
    type Err = Error;

    fn from_str(s: &str) -> std::result::Result<Self, Self::Err> {
        for file_handler in EBI_FILE_HANDLERS {
            if file_handler.validator.is_some()
                && (file_handler.name == s || file_handler.file_extension == s)
            {
                return Ok(file_handler.clone());
            }
        }
        Err(anyhow!("{} is not an Ebi file handler.", s))
    }
}

impl FromStr for &'static EbiFileHandler {
    type Err = Error;

    fn from_str(s: &str) -> std::result::Result<Self, Self::Err> {
        for file_handler in EBI_FILE_HANDLERS {
            if file_handler.validator.is_some()
                && (file_handler.name == s || file_handler.file_extension == s)
            {
                return Ok(file_handler);
            }
        }
        Err(anyhow!("{} is not an Ebi file handler.", s))
    }
}

impl FromEbiTraitObject for EbiFileHandler {
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::FileHandler(e) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "Cannot read {} {} as a file handler.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}

impl Eq for EbiFileHandler {}

impl PartialEq for EbiFileHandler {
    fn eq(&self, other: &Self) -> bool {
        self.name == other.name
    }
}

impl PartialOrd for EbiFileHandler {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for EbiFileHandler {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.name.to_lowercase().cmp(&other.name.to_lowercase())
    }
}

impl Hash for EbiFileHandler {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.name.hash(state);
    }
}

impl Display for EbiFileHandler {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{} (.{})", self.name, self.file_extension)
    }
}

pub enum Tri {
    Yes,
    No,
    Fallible,
}

impl Tri {
    pub fn to_latex_circle(&self) -> &str {
        match self {
            Tri::Yes => "\\CIRCLE",
            Tri::Fallible => "\\LEFTcircle",
            Tri::No => "\\Circle",
        }
    }
}

pub mod list_of_file_handlers {
    use crate::{
        ebi_framework::EbiFileHandler, surfaces::website::website_link::FILE_HANDLERS_PAGE,
    };

    /// Methods for lists of file handlers.
    pub trait EbiFileHandlers {
        /// Show the list of [EbiFileHandler] as a string.
        fn show_file_handlers(&self) -> Vec<String>;

        /// Show the list of [EbiFileHandler] as a Latex string.
        fn show_file_handlers_latex(&self) -> Vec<String>;

        /// Show the list of [EbiFileHandler] as a HTML string with short names.
        fn show_file_handlers_html_short(&self) -> Vec<String>;

        /// Show the list of [EbiFileHandler] as a HTML string.
        fn show_file_handlers_html(&self) -> Vec<String>;
    }

    impl EbiFileHandlers for &[&'static EbiFileHandler] {
        fn show_file_handlers(&self) -> Vec<String> {
            self.iter()
                .map(|file_handler| format!("{}", file_handler))
                .collect::<Vec<_>>()
        }

        fn show_file_handlers_latex(&self) -> Vec<String> {
            self.iter()
                .map(|file_handler| {
                    format!(
                        "\\hyperref[filehandler:{}]{{{}}}",
                        file_handler.name, file_handler
                    )
                })
                .collect::<Vec<_>>()
        }

        fn show_file_handlers_html_short(&self) -> Vec<String> {
            self.iter()
                .map(|file_handler| {
                    format!(
                        "<a href=\"{}#{}\">.{}</a>",
                        FILE_HANDLERS_PAGE,
                        file_handler.file_extension,
                        file_handler.file_extension
                    )
                })
                .collect::<Vec<_>>()
        }

        fn show_file_handlers_html(&self) -> Vec<String> {
            self.iter()
                .map(|file_handler| {
                    format!(
                        "{} (<a href=\"{}#{}\">.{}</a>)",
                        file_handler.name,
                        FILE_HANDLERS_PAGE,
                        file_handler.file_extension,
                        file_handler.file_extension
                    )
                })
                .collect::<Vec<_>>()
        }
    }
}

#[cfg(test)]
mod tests {
    use std::str::FromStr;

    use crate::{
        ebi_file_handlers::{
            EBI_EXECUTIONS, EBI_FINITE_STOCHASTIC_LANGUAGE, EBI_PROCESS_TREE,
            EBI_STOCHASTIC_LABELLED_PETRI_NET,
        },
        ebi_framework::{ebi_file_handler::EbiFileHandler, EbiInput, FromEbiTraitObject},
    };

    #[test]
    fn file_handlers() {
        assert_eq!(
            EbiFileHandler::from_str("slang").unwrap(),
            EBI_FINITE_STOCHASTIC_LANGUAGE
        );
        assert!(EbiFileHandler::from_str("blablabla44252435").is_err());

        EbiFileHandler::get_producing_commands(&EBI_PROCESS_TREE);
        EbiFileHandler::get_producing_commands(&EBI_STOCHASTIC_LABELLED_PETRI_NET);

        assert!(EBI_PROCESS_TREE
            .cmp(&EBI_STOCHASTIC_LABELLED_PETRI_NET)
            .is_lt());

        EbiFileHandler::from_trait_object(EbiInput::FileHandler(EBI_EXECUTIONS)).unwrap();
    }
}
