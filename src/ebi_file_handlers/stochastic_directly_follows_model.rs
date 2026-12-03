use crate::ebi_framework::{
    ebi_file_handler::EbiFileHandler,
    ebi_input::{EbiInput, EbiObjectImporter, EbiObjectImporterFallible, EbiTraitImporter},
    ebi_output::EbiObjectExporter,
    ebi_trait::FromEbiTraitObject,
    object_importers::{
        ImportAsDeterministicFiniteAutomatonObject, ImportAsDirectlyFollowsModelObject,
        ImportAsLabelledPetriNetObject, ImportAsNondeterministicFiniteAutomatonObject,
        ImportAsStochasticLabelledPetriNetObject,
        ImportAsStochasticNondeterministicFiniteAutomatonObject,
        TryToBusinessProcessModelAndNotationObject,
    },
    trait_importers::{
        ImportAsActivitiesTrait, ImportAsBoundedSemanticsTrait, ImportAsGraphableTrait,
        ImportAsQueriableStochasticLanguageTrait, ImportAsSemanticsTrait,
        ImportAsStochasticDeterministicSemanticsTrait, ImportAsStochasticSemanticsTrait,
    },
    validate::Validate,
};
use ebi_objects::{
    anyhow::{anyhow, Result},
    EbiObject, Exportable, Importable, StochasticDirectlyFollowsModel,
};

/// .sdfm
///
/// For documentation on file handlers, please refer to the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub const EBI_STOCHASTIC_DIRECTLY_FOLLOWS_MODEL: EbiFileHandler = EbiFileHandler {
    name: "stochastic directly follows model",
    article: "a",
    file_extension: "sdfm",
    is_binary: false,
    format_specification: StochasticDirectlyFollowsModel::FILE_FORMAT_SPECIFICATION_LATEX,
    validator: Some(StochasticDirectlyFollowsModel::validate),
    trait_importers: &[
        EbiTraitImporter::Activities(
            StochasticDirectlyFollowsModel::import_as_activities_trait,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::BoundedSemantics(
            StochasticDirectlyFollowsModel::import_as_bounded_semantics_trait,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::Graphable(
            StochasticDirectlyFollowsModel::import_as_graphable_trait,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::QueriableStochasticLanguage(
            StochasticDirectlyFollowsModel::import_as_queriable_stochastic_language_trait,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::Semantics(
            StochasticDirectlyFollowsModel::import_as_semantics_trait,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::StochasticSemantics(
            StochasticDirectlyFollowsModel::import_as_stochastic_semantics_trait,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::StochasticDeterministicSemantics(
            StochasticDirectlyFollowsModel::import_as_stochastic_deterministic_semantics_trait,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiTraitImporter::Graphable(
            StochasticDirectlyFollowsModel::import_as_graphable_trait,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
    ],
    object_importers: &[
        EbiObjectImporter::StochasticDirectlyFollowsModel(
            StochasticDirectlyFollowsModel::import_as_object,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::DirectlyFollowsModel(
            StochasticDirectlyFollowsModel::import_as_directly_follows_model_object,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::LabelledPetriNet(
            StochasticDirectlyFollowsModel::import_as_labelled_petri_net_object,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::StochasticLabelledPetriNet(
            StochasticDirectlyFollowsModel::import_as_stochastic_labelled_petri_net_object,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::StochasticNondeterministicFiniteAutomaton(
             StochasticDirectlyFollowsModel::import_as_stochastic_nondeterministic_finite_automaton_object,
             StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::DeterministicFiniteAutomaton(
            StochasticDirectlyFollowsModel::import_as_deterministic_finite_automaton_object,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::NondeterministicFiniteAutomaton(
            StochasticDirectlyFollowsModel::import_as_nondeterministic_finite_automaton_object,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        ),
    ],
    object_importers_fallible: &[EbiObjectImporterFallible::BusinessProcessModelAndNotation(
            StochasticDirectlyFollowsModel::try_import_as_business_process_model_and_notation_object,
            StochasticDirectlyFollowsModel::IMPORTER_PARAMETERS,
        )],
    object_exporters: &[
        EbiObjectExporter::StochasticDirectlyFollowsModel(
            StochasticDirectlyFollowsModel::export_from_object,
        ),
        EbiObjectExporter::DirectlyFollowsGraph(StochasticDirectlyFollowsModel::export_from_object),
    ],
    object_exporters_fallible: &[],
    java_object_handlers: &[],
};

impl FromEbiTraitObject for StochasticDirectlyFollowsModel {
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::Object(EbiObject::StochasticDirectlyFollowsModel(e), _) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "Cannot read {} {} as a stochastic deterministic finite automaton.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}
