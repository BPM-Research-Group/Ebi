#[cfg(test)]
use crate::{
    ebi_framework::{
        EbiObjectImporter, {EbiObjectExporter, EbiOutput},
    },
    multiple_reader::MultipleReader,
};
#[cfg(test)]
use ebi_objects::EbiObject;
#[cfg(test)]
use std::{fs::File, io::Cursor, path::PathBuf};

#[cfg(test)]
#[allow(unused)]
pub(super) fn io_test_import(file: &str, importer: &EbiObjectImporter) -> EbiObject {
    let mut reader = MultipleReader::from_file(
        File::open(&format!("testfiles/{}", file)).unwrap(),
        &PathBuf::new(),
    );
    let object = (importer.get_importer())(
        reader.get().unwrap().as_mut(),
        &importer.default_parameter_values(),
    )
    .unwrap();
    assert_eq!(object.get_type(), importer.get_type());
    object
}

#[cfg(test)]
#[allow(unused)]
pub(super) fn io_test_export(object: &EbiObject, exporter: &EbiObjectExporter) {
    let mut c = Cursor::new(Vec::new());
    exporter
        .export(EbiOutput::Object(object.clone()), &mut c)
        .unwrap();
}

#[cfg(feature = "test_generation")]
pub(crate) mod generate {
    use ebi_objects::anyhow::Result;
    use fnv::FnvBuildHasher;
    use std::{collections::HashMap, fmt::Write, fs};

    use crate::{
        ebi_framework::EBI_FILE_HANDLERS,
        tests::{
            find_source::search_file_handler_in_source_files,
            tests::{get_all_importers_for_file, ObjectOrTraitImporter},
        },
    };

    pub(crate) fn generate_io_tests() -> Result<String> {
        Ok(format!(
            "// This file has been automatically generated. Manual changes will be overridden.

use crate::tests::io_tests::{{io_test_import, io_test_export}};
use ntest::timeout;

{io_tests}",
            io_tests = generate_io_tests_do()?
        ))
    }

    fn generate_io_tests_do() -> Result<String> {
        let mut f = String::new();

        let file_paths = fs::read_dir("./testfiles")?
            .into_iter()
            .map(|d| d.unwrap())
            .collect::<Vec<_>>();
        for (file_path_i, file_path) in file_paths.iter().enumerate() {
            writeln!(
                f,
                "// file {}",
                file_path.file_name().into_string().unwrap()
            )?;

            let (importers_yes, importers_no) = get_all_importers_for_file(&file_path);

            //pre-compute search paths for file handlers
            let file_handler_2_path = EBI_FILE_HANDLERS
                .iter()
                .map(|file_handler| {
                    (
                        file_handler,
                        search_file_handler_in_source_files(&file_handler).unwrap(),
                    )
                })
                .collect::<HashMap<_, _, FnvBuildHasher>>();

            for (importer_j, importer) in importers_yes.into_iter().enumerate() {
                match importer {
                    ObjectOrTraitImporter::Object(importer, importer_file_handler, importer_i) => {
                        let importer_file_handler_path =
                            file_handler_2_path.get(&importer_file_handler).unwrap();

                        writeln!(f, "#[test]")?;
                        writeln!(f, "#[timeout(10000)]")?;
                        writeln!(f, "fn file_{file_path_i}_importer_{importer_j}() {{",)?;
                        writeln!(
                        f,
                        "\tlet object = io_test_import(\"{}\", &{importer_file_handler_path}.object_importers[{importer_i}]);",
                        file_path.file_name().to_str().unwrap(),
                    )?;

                        for export_file_handler in EBI_FILE_HANDLERS {
                            let exporter_file_handler_path =
                                file_handler_2_path.get(&export_file_handler).unwrap();
                            if !["pdf", "png", "svg"].contains(&export_file_handler.file_extension)
                            {
                                for (exporter_i, _exporter) in export_file_handler
                                    .object_exporters
                                    .iter()
                                    .enumerate()
                                    .filter(|(_, exporter)| {
                                        exporter.get_type() == importer.get_type()
                                    })
                                {
                                    writeln!(
                                     f,
                                    "\tio_test_export(&object, &{exporter_file_handler_path}.object_exporters[{exporter_i}]);"
                                )?;
                                }
                            }
                        }
                        writeln!(f, "}}")?;
                        writeln!(f)?;
                    }
                    ObjectOrTraitImporter::Trait(_) => {}
                }
            }

            for (importer_j, importer) in importers_no.iter().enumerate() {
                match importer {
                    ObjectOrTraitImporter::Object(_importer, importer_file_handler, importer_i) => {
                        let importer_file_handler_path =
                            file_handler_2_path.get(&importer_file_handler).unwrap();

                        writeln!(f, "#[test]")?;
                        writeln!(f, "#[should_panic]")?;
                        writeln!(f, "fn fail_file_{file_path_i}_importer_{importer_j}() {{",)?;
                        writeln!(
                        f,
                        "\tlet _ = io_test_import(\"{}\", &{importer_file_handler_path}.object_importers[{importer_i}]);",
                        file_path.file_name().to_str().unwrap(),
                    )?;
                        writeln!(f, "}}")?;
                        writeln!(f)?;
                    }
                    ObjectOrTraitImporter::Trait(_) => {}
                }
            }
        }

        Ok(f)
    }
}
