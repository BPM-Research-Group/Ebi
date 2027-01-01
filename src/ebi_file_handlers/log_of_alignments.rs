use crate::ebi_framework::{
    object_importers::{
        ImportAsLanguageOfAlignmentsObject, ImportAsStochasticLanguageOfAlignmentsObject,
    },
    trait_importers::ImportAsActivitiesTrait,
    EbiFileHandler, EbiObjectExporter, EbiObjectImporter, EbiTraitImporter, Validate,
};
use ebi_objects::{Exportable, Importable, LogOfAlignments};

/// .lali
///
/// For documentation on file handlers, please refer to the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub const EBI_LOG_OF_ALIGNMENTS: EbiFileHandler = EbiFileHandler {
    name: "log of alignments",
    article: "a",
    file_extension: "lali",
    is_binary: false,
    format_specification_latex: LogOfAlignments::FILE_FORMAT_SPECIFICATION_LATEX,
    validator: Some(LogOfAlignments::validate),
    trait_importers: &[EbiTraitImporter::Activities(
        LogOfAlignments::import_as_activities_trait,
        LogOfAlignments::IMPORTER_PARAMETERS,
    )],
    object_importers: &[
        EbiObjectImporter::LogOfAlignments(
            LogOfAlignments::import_as_object,
            LogOfAlignments::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::StochasticLanguageOfAlignments(
            LogOfAlignments::import_as_stochastic_language_of_alignments_object,
            LogOfAlignments::IMPORTER_PARAMETERS,
        ),
        EbiObjectImporter::LanguageOfAlignments(
            LogOfAlignments::import_as_language_of_alignments_object,
            LogOfAlignments::IMPORTER_PARAMETERS,
        ),
    ],
    object_importers_fallible: &[],
    object_exporters: &[EbiObjectExporter::LogOfAlignments(
        LogOfAlignments::export_from_object,
    )],
    object_exporters_fallible: &[],
    java_object_handlers: &[],
};
