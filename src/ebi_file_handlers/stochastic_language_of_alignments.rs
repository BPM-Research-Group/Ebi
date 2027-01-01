use crate::ebi_framework::{
    object_importers::ImportAsLanguageOfAlignmentsObject,
    trait_importers::ImportAsActivitiesTrait,
    EbiFileHandler, EbiObjectExporter, FromEbiTraitObject, Validate,
    {EbiInput, EbiObjectImporter, EbiTraitImporter},
};
use ebi_objects::{
    anyhow::{anyhow, Result},
    EbiObject, Exportable, Importable, StochasticLanguageOfAlignments,
};

/// .sali
///
/// For documentation on file handlers, please refer to the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub const EBI_STOCHASTIC_LANGUAGE_OF_ALIGNMENTS: EbiFileHandler = EbiFileHandler {
    name: "stochastic language of alignments",
    article: "a",
    file_extension: "sali",
    is_binary: false,
    format_specification_latex: StochasticLanguageOfAlignments::FILE_FORMAT_SPECIFICATION_LATEX,
    validator: Some(StochasticLanguageOfAlignments::validate),
    trait_importers: &[EbiTraitImporter::Activities(
        StochasticLanguageOfAlignments::import_as_activities_trait,
        StochasticLanguageOfAlignments::IMPORTER_PARAMETERS,
    )],
    object_importers: &[
        EbiObjectImporter::StochasticLanguageOfAlignments(
            StochasticLanguageOfAlignments::import_as_object,
            StochasticLanguageOfAlignments::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::LanguageOfAlignments(
            StochasticLanguageOfAlignments::import_as_language_of_alignments_object,
            StochasticLanguageOfAlignments::IMPORTER_PARAMETERS,
        ),
    ],
    object_importers_fallible: &[],
    object_exporters: &[
        EbiObjectExporter::StochasticLanguageOfAlignments(
            StochasticLanguageOfAlignments::export_from_object,
        ),
        EbiObjectExporter::LogOfAlignments(StochasticLanguageOfAlignments::export_from_object),
    ],
    object_exporters_fallible: &[],
    java_object_handlers: &[],
};

impl FromEbiTraitObject for StochasticLanguageOfAlignments {
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::Object(EbiObject::StochasticLanguageOfAlignments(e), _) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "Cannot read {} {} as a finite language.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}
