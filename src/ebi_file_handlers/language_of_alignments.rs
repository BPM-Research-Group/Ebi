use crate::ebi_framework::{
    trait_importers::ImportAsActivitiesTrait,
    EbiFileHandler, EbiObjectExporter, Validate, {EbiObjectImporter, EbiTraitImporter},
};
use ebi_objects::{Exportable, Importable, LanguageOfAlignments};

/// .ali
///
/// For documentation on file handlers, please refer to the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub const EBI_LANGUAGE_OF_ALIGNMENTS: EbiFileHandler = EbiFileHandler {
    name: "language of alignments",
    article: "a",
    file_extension: "ali",
    is_binary: false,
    format_specification_latex: LanguageOfAlignments::FILE_FORMAT_SPECIFICATION_LATEX,
    validator: Some(LanguageOfAlignments::validate),
    trait_importers: &[EbiTraitImporter::Activities(
        LanguageOfAlignments::import_as_activities_trait,
        LanguageOfAlignments::IMPORTER_PARAMETERS,
    )],
    object_importers: &[EbiObjectImporter::LanguageOfAlignments(
        LanguageOfAlignments::import_as_object,
        LanguageOfAlignments::IMPORTER_PARAMETERS,
    )],
    object_importers_fallible: &[],
    object_exporters: &[
        EbiObjectExporter::LanguageOfAlignments(LanguageOfAlignments::export_from_object),
        EbiObjectExporter::StochasticLanguageOfAlignments(LanguageOfAlignments::export_from_object),
        EbiObjectExporter::LogOfAlignments(LanguageOfAlignments::export_from_object),
    ],
    object_exporters_fallible: &[],
    java_object_handlers: &[],
};
