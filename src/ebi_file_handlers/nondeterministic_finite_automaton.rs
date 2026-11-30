use crate::ebi_framework::{
    ebi_file_handler::EbiFileHandler,
    ebi_input::{EbiObjectImporter, EbiObjectImporterFallible, EbiTraitImporter},
    ebi_output::EbiObjectExporter,
    object_importers::{
        ImportAsLabelledPetriNetObject, TryToBusinessProcessModelAndNotationObject,
    },
    trait_importers::{
        ImportAsActivitiesTrait, ImportAsBoundedSemanticsTrait, ImportAsGraphableTrait,
        ImportAsSemanticsTrait,
    },
    validate::Validate,
};
use ebi_objects::{Exportable, Importable, NondeterministicFiniteAutomaton};

/// .dfa
///
/// For documentation on file handlers, please refer to the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub const EBI_NONDETERMINISTIC_FINITE_AUTOMATON: EbiFileHandler = EbiFileHandler {
    name: "non-deterministic finite automaton",
    article: "a",
    file_extension: "nfa",
    is_binary: false,
    format_specification: NondeterministicFiniteAutomaton::FILE_FORMAT_SPECIFICATION_LATEX,
    validator: Some(NondeterministicFiniteAutomaton::validate),
    trait_importers: &[
        EbiTraitImporter::Activities(
            NondeterministicFiniteAutomaton::import_as_activities_trait,
            NondeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::BoundedSemantics(
            NondeterministicFiniteAutomaton::import_as_bounded_semantics_trait,
            NondeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::Semantics(
            NondeterministicFiniteAutomaton::import_as_semantics_trait,
            NondeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::Graphable(
            NondeterministicFiniteAutomaton::import_as_graphable_trait,
            NondeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
    ],
    object_importers: &[
        EbiObjectImporter::NondeterministicFiniteAutomaton(
            NondeterministicFiniteAutomaton::import_as_object,
            NondeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::DeterministicFiniteAutomaton(
            NondeterministicFiniteAutomaton::import_as_object,
            NondeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::LabelledPetriNet(
            NondeterministicFiniteAutomaton::import_as_labelled_petri_net_object,
            NondeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
        ),
    ],
    object_importers_fallible: &[EbiObjectImporterFallible::BusinessProcessModelAndNotation(
        NondeterministicFiniteAutomaton::try_import_as_business_process_model_and_notation_object,
        NondeterministicFiniteAutomaton::IMPORTER_PARAMETERS,
    )],
    object_exporters: &[
        EbiObjectExporter::DeterministicFiniteAutomaton(
            NondeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::NondeterministicFiniteAutomaton(
            NondeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::FiniteLanguage(NondeterministicFiniteAutomaton::export_from_object),
        EbiObjectExporter::StochasticDeterministicFiniteAutomaton(
            NondeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::StochasticNondeterministicFiniteAutomaton(
            NondeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::EventLog(NondeterministicFiniteAutomaton::export_from_object),
        EbiObjectExporter::EventLogTraceAttributes(
            NondeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::EventLogCsv(NondeterministicFiniteAutomaton::export_from_object),
        EbiObjectExporter::EventLogXes(NondeterministicFiniteAutomaton::export_from_object),
        EbiObjectExporter::EventLogOcel(NondeterministicFiniteAutomaton::export_from_object),
        EbiObjectExporter::FiniteStochasticLanguage(
            NondeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::StochasticProcessTree(
            NondeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::DirectlyFollowsModel(
            NondeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::StochasticDirectlyFollowsModel(
            NondeterministicFiniteAutomaton::export_from_object,
        ),
        EbiObjectExporter::DirectlyFollowsGraph(
            NondeterministicFiniteAutomaton::export_from_object,
        ),
    ],
    object_exporters_fallible: &[],
    java_object_handlers: &[],
};
