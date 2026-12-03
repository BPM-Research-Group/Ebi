use crate::ebi_framework::{
    ebi_file_handler::EbiFileHandler,
    ebi_input::{EbiObjectImporter, EbiObjectImporterFallible, EbiTraitImporter},
    ebi_output::EbiObjectExporter,
    object_importers::{
        ImportAsLabelledPetriNetObject, ImportAsNondeterministicFiniteAutomatonObject,
        TryToBusinessProcessModelAndNotationObject,
    },
    trait_importers::{
        ImportAsActivitiesTrait, ImportAsBoundedSemanticsTrait, ImportAsGraphableTrait,
        ImportAsSemanticsTrait,
    },
    validate::Validate,
};
use ebi_objects::{DeterministicFiniteAutomaton, Exportable, Importable};

/// .dfa
///
/// For documentation on file handlers, please refer to the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub const EBI_DETERMINISTIC_FINITE_AUTOMATON: EbiFileHandler = EbiFileHandler {
    name: "deterministic finite automaton",
    article: "a",
    file_extension: "dfa",
    is_binary: false,
    format_specification: DeterministicFiniteAutomaton::FILE_FORMAT_SPECIFICATION_LATEX,
    validator: Some(DeterministicFiniteAutomaton::validate),
    trait_importers: &[
        EbiTraitImporter::Activities(
            DeterministicFiniteAutomaton::import_as_activities_trait,
            DeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::BoundedSemantics(
            DeterministicFiniteAutomaton::import_as_bounded_semantics_trait,
            DeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::Semantics(
            DeterministicFiniteAutomaton::import_as_semantics_trait,
            DeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::Graphable(
            DeterministicFiniteAutomaton::import_as_graphable_trait,
            DeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
    ],
    object_importers: &[
        EbiObjectImporter::DeterministicFiniteAutomaton(
            DeterministicFiniteAutomaton::import_as_object,
            DeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::NondeterministicFiniteAutomaton(
            DeterministicFiniteAutomaton::import_as_nondeterministic_finite_automaton_object,
            DeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::LabelledPetriNet(
            DeterministicFiniteAutomaton::import_as_labelled_petri_net_object,
            DeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
    ],
    object_importers_fallible: &[EbiObjectImporterFallible::BusinessProcessModelAndNotation(
        DeterministicFiniteAutomaton::try_import_as_business_process_model_and_notation_object,
        DeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
    )],
    object_exporters: &[
        EbiObjectExporter::DeterministicFiniteAutomaton(
            DeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::FiniteLanguage(DeterministicFiniteAutomaton::export_from_object),
        EbiObjectExporter::StochasticDeterministicFiniteAutomaton(
            DeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::StochasticNondeterministicFiniteAutomaton(
            DeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::EventLog(DeterministicFiniteAutomaton::export_from_object),
        EbiObjectExporter::EventLogTraceAttributes(
            DeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::EventLogCsv(DeterministicFiniteAutomaton::export_from_object),
        EbiObjectExporter::EventLogXes(DeterministicFiniteAutomaton::export_from_object),
        EbiObjectExporter::EventLogOcel(DeterministicFiniteAutomaton::export_from_object),
        EbiObjectExporter::FiniteStochasticLanguage(
            DeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::StochasticProcessTree(DeterministicFiniteAutomaton::export_from_object),
        EbiObjectExporter::DirectlyFollowsModel(DeterministicFiniteAutomaton::export_from_object),
        EbiObjectExporter::StochasticDirectlyFollowsModel(
            DeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::DirectlyFollowsGraph(DeterministicFiniteAutomaton::export_from_object),
    ],
    object_exporters_fallible: &[],
    java_object_handlers: &[],
};

#[cfg(test)]
mod tests {
    use crate::{
        ebi_framework::trait_importers::ToSemanticsTrait, ebi_traits::EbiTraitSemantics,
        semantics::semantics_trait::Semantics,
    };
    use ebi_objects::{DeterministicFiniteAutomaton, HasActivityKey};
    use std::fs;

    #[test]
    fn insert_wrong_edge() {
        let mut dfa = DeterministicFiniteAutomaton::default();
        let state = dfa.get_initial_state().unwrap();
        let activity = dfa.activity_key_mut().label_to_activity("a");

        assert!(dfa.add_transition(state, activity, state).is_ok());
        assert!(dfa.add_transition(state, activity, state).is_err());
    }

    #[test]
    fn dfa_empty() {
        let fin = fs::read_to_string("testfiles/empty.dfa").unwrap();
        let dfa = fin.parse::<DeterministicFiniteAutomaton>().unwrap();

        if let EbiTraitSemantics::AutomatonState(semantics) = dfa.to_semantics_trait() {
            assert!(semantics.get_initial_state().is_none());
        } else {
            assert!(false);
        }
    }
}
