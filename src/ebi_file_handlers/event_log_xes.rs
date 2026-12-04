use crate::{
    ebi_framework::{
        ebi_file_handler::EbiFileHandler,
        ebi_input::{self, EbiInput, EbiObjectImporter, EbiTraitImporter},
        ebi_output::EbiObjectExporter,
        ebi_trait::FromEbiTraitObject,
        object_importers::{
            ImportAsDeterministicFiniteAutomatonObject, ImportAsFiniteLanguageObject,
            ImportAsFiniteStochasticLanguageObject, ImportAsNondeterministicFiniteAutomatonObject,
            ImportAsStochasticDeterministicFiniteAutomatonObject,
            ImportAsStochasticNondeterministicFiniteAutomatonObject,
        },
        trait_importers::{
            ImportAsActivitiesTrait, ImportAsEventLogEventAttributesTrait,
            ImportAsEventLogTraceAttributesTrait, ImportAsEventLogTrait,
            ImportAsFiniteLanguageTrait, ImportAsFiniteStochasticLanguageTrait,
            ImportAsIterableLanguageTrait, ImportAsIterableStochasticLanguageTrait,
            ImportAsQueriableStochasticLanguageTrait, ImportAsSemanticsTrait,
            ImportAsStochasticDeterministicSemanticsTrait, ImportAsStochasticSemanticsTrait,
        },
        validate::Validate,
    },
    surfaces::java::java_object_handler::JavaObjectHandler,
};
use ebi_objects::{
    anyhow::{anyhow, Result},
    ebi_objects::event_log_event_attributes::EventLogEventAttributes,
    EbiObject, EventLog, EventLogCsv, EventLogTraceAttributes, EventLogXes, Exportable, Importable,
};

/// .xes
///
/// For documentation on file handlers, please refer to the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub const EBI_EVENT_LOG_XES: EbiFileHandler = EbiFileHandler {
    name: "extensible event stream",
    article: "an",
    file_extension: "xes",
    is_binary: false,
    format_specification: EventLogXes::FILE_FORMAT_SPECIFICATION_LATEX,
    validator: Some(EventLog::validate),
    trait_importers: &[
        EbiTraitImporter::Activities(
            EventLogXes::import_as_activities_trait,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::IterableLanguage(
            EventLogXes::import_as_iterable_language_trait,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::FiniteLanguage(
            EventLogXes::import_as_finite_language_trait,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::FiniteStochasticLanguage(
            EventLogXes::import_as_finite_stochastic_language_trait,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::QueriableStochasticLanguage(
            EventLogXes::import_as_queriable_stochastic_language_trait,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::IterableStochasticLanguage(
            EventLogXes::import_as_iterable_stochastic_language_trait,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::EventLog(
            EventLogXes::import_as_event_log_trait,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::EventLogEventAttributes(
            EventLogXes::import_as_event_log_event_attributes_trait,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::EventLogTraceAttributes(
            EventLogXes::import_as_event_log_trace_attributes_trait,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::StochasticSemantics(
            EventLogXes::import_as_stochastic_semantics_trait,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::StochasticDeterministicSemantics(
            EventLogXes::import_as_stochastic_deterministic_semantics_trait,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::Semantics(
            EventLogXes::import_as_semantics_trait,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
    ],
    object_importers: &[
        EbiObjectImporter::EventLog(EventLog::import_as_object, EventLog::IMPORTER_PARAMETERS),
        EbiObjectImporter::EventLogEventAttributes(
            EventLogEventAttributes::import_as_object,
            EventLogEventAttributes::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::EventLogTraceAttributes(
            EventLogTraceAttributes::import_as_object,
            EventLogTraceAttributes::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::EventLogXes(
            EventLogXes::import_as_object,
            EventLogXes::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::FiniteLanguage(
            EventLog::import_as_finite_language_object,
            EventLog::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::FiniteStochasticLanguage(
            EventLog::import_as_finite_stochastic_language_object,
            EventLog::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::DeterministicFiniteAutomaton(
            EventLog::import_as_deterministic_finite_automaton_object,
            EventLog::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::NondeterministicFiniteAutomaton(
            EventLog::import_as_nondeterministic_finite_automaton_object,
            EventLog::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::StochasticDeterministicFiniteAutomaton(
            EventLog::import_as_stochastic_deterministic_finite_automaton_object,
            EventLog::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::StochasticNondeterministicFiniteAutomaton(
            EventLog::import_as_stochastic_nondeterministic_finite_automaton_object,
            EventLog::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::StochasticNondeterministicFiniteAutomaton(
            EventLog::import_as_stochastic_nondeterministic_finite_automaton_object,
            EventLog::IMPORTER_PARAMETERS,
        ),
    ],
    object_importers_fallible: &[],
    object_exporters: &[
        EbiObjectExporter::EventLog(EventLog::export_from_object),
        EbiObjectExporter::EventLogTraceAttributes(EventLogTraceAttributes::export_from_object),
        EbiObjectExporter::EventLogEventAttributes(EventLogEventAttributes::export_from_object),
        EbiObjectExporter::EventLogXes(EventLogXes::export_from_object),
        EbiObjectExporter::EventLogCsv(EventLogCsv::export_from_object),
    ],
    object_exporters_fallible: &[],
    java_object_handlers: &[JavaObjectHandler {
        name: "XLog",
        translator_ebi_to_java: Some("org.processmining.ebi.objects.EbiEventLog.EbiStringToXLog"),
        translator_java_to_ebi: Some("org.processmining.ebi.objects.EbiEventLog.XLogToEbiString"),
        java_class: "org.deckfour.xes.model.XLog",
        input_gui: None,
    }],
};

impl FromEbiTraitObject for EventLog {
    fn from_trait_object(object: ebi_input::EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::Object(EbiObject::EventLog(e), _) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "Cannot read {} {} as an event log.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}

impl FromEbiTraitObject for EventLogTraceAttributes {
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::Object(EbiObject::EventLogTraceAttributes(e), _) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "Cannot read {} {} as an event log.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}

impl FromEbiTraitObject for EventLogEventAttributes {
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::Object(EbiObject::EventLogEventAttributes(e), _) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "Cannot read {} {} as an event log.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}

impl FromEbiTraitObject for EventLogXes {
    fn from_trait_object(object: ebi_input::EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::Object(EbiObject::EventLogXes(e), _) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "cannot read {} {} as an event log",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}

#[cfg(test)]
mod tests {
    use std::fs;

    use ebi_objects::{
        ActivityKey, FiniteStochasticLanguage, NumberOfTraces, TranslateActivityKey,
    };

    use crate::{
        ebi_framework::trait_importers::ToSemanticsTrait,
        ebi_traits::{EbiTraitEventLog, EbiTraitSemantics},
    };

    use super::EventLog;

    #[test]
    fn log_to_slang() {
        let fin = fs::read_to_string("testfiles/a-b.xes").unwrap();
        let log = fin.parse::<EventLog>().unwrap();

        let fin1 = fs::read_to_string("testfiles/a-b.slang").unwrap();
        let slang = fin1.parse::<FiniteStochasticLanguage>().unwrap();

        assert_eq!(Into::<FiniteStochasticLanguage>::into(log), slang);
    }

    #[test]
    fn log_activity_key() {
        let fin = fs::read_to_string("testfiles/a-b.xes").unwrap();
        let mut log = fin.parse::<EventLog>().unwrap();

        let mut activity_key = ActivityKey::default();
        log.translate_using_activity_key(&mut activity_key);
    }

    #[test]
    fn log_display() {
        let fin = fs::read_to_string("testfiles/a-b.xes").unwrap();
        let log = fin.parse::<EventLog>().unwrap();

        assert_eq!(format!("{}", log), "event log with 2 traces");
    }

    #[test]
    fn log_empty() {
        let fin = fs::read_to_string("testfiles/empty.xes").unwrap();
        let log = fin.parse::<EventLog>().unwrap();

        if let EbiTraitSemantics::Usize(semantics) = log.to_semantics_trait() {
            assert!(semantics.get_initial_state().is_none());
        }
    }

    #[test]
    fn len_retain() {
        let fin = fs::read_to_string("testfiles/a-b.xes").unwrap();
        let mut log = fin.parse::<EventLog>().unwrap();

        assert_eq!(log.number_of_traces(), 2);

        log.retain_traces(Box::new(|_| false));

        assert_eq!(log.number_of_traces(), 0);
    }

    #[test]
    fn len_retain_mut() {
        let fin = fs::read_to_string("testfiles/a-b.xes").unwrap();
        let mut log = fin.parse::<EventLog>().unwrap();

        assert_eq!(log.number_of_traces(), 2);

        log.retain_traces_mut(&mut |_| false);

        assert_eq!(log.number_of_traces(), 0);
    }
}
