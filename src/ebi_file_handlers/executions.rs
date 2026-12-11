use ebi_objects::{Executions, Exportable, Importable};

use crate::ebi_framework::{
    trait_importers::ImportAsActivitiesTrait, EbiFileHandler, EbiObjectExporter, EbiObjectImporter,
    EbiTraitImporter, Validate,
};

/// .exs
///
/// For documentation on file handlers, please refer to the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub const EBI_EXECUTIONS: EbiFileHandler = EbiFileHandler {
    name: "executions",
    article: "an",
    file_extension: "exs",
    is_binary: false,
    format_specification_latex: Executions::FILE_FORMAT_SPECIFICATION_LATEX,
    validator: Some(Executions::validate),
    trait_importers: &[EbiTraitImporter::Activities(
        Executions::import_as_activities_trait,
        Executions::IMPORTER_PARAMETERS,
    )],
    object_importers: &[EbiObjectImporter::Executions(
        Executions::import_as_object,
        Executions::IMPORTER_PARAMETERS,
    )],
    object_importers_fallible: &[],
    object_exporters: &[EbiObjectExporter::Executions(
        Executions::export_from_object,
    )],
    object_exporters_fallible: &[],
    java_object_handlers: &[],
};
