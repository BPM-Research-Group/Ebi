use crate::{
    ebi_framework::ebi_file_handler::EBI_FILE_HANDLERS,
    tests::{
        find_source::search_file_handler_in_source_files,
        tests::{get_all_importers_for_file, ObjectOrTraitImporter},
    },
};
use ebi_objects::anyhow::Result;
use fnv::FnvBuildHasher;
use std::{collections::HashMap, fmt::Write, fs};

pub(crate) fn generate_io_tests() -> Result<String> {
    let mut f = String::new();

    let file_paths = fs::read_dir("./testfiles")?
        .into_iter()
        .map(|d| d.unwrap())
        .collect::<Vec<_>>();
    for (file_path_i, file_path) in file_paths.iter().enumerate() {
        writeln!(
            f,
            "\t// file {}",
            file_path.file_name().into_string().unwrap()
        )?;

        let (importer_yes, importer_no) = get_all_importers_for_file(&file_path);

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

        for (importer_i, importer) in importer_yes.into_iter().enumerate() {
            writeln!(f, "\t#[test]")?;
            writeln!(f, "\tfn file_{file_path_i}_importer_{importer_i}() {{",)?;
            writeln!(
                f,
                "\t\t// file {}",
                file_path.file_name().into_string().unwrap(),
            )?;
            writeln!(f, "\t\tlet mut reader = MultipleReader::from_file(File::open(\"testfiles/{}\").unwrap());", file_path.file_name().to_str().unwrap())?;
            match importer {
                ObjectOrTraitImporter::Object(importer, importer_file_handler, importer_i) => {
                    let importer_file_handler_path =
                        file_handler_2_path.get(&importer_file_handler).unwrap();

                    writeln!(
                        f,
                        "\t\tlet importer = &{importer_file_handler_path}.object_importers[{importer_i}];"
                    )?;
                    writeln!(
                        f,
                        "\t\tlet object = (importer.get_importer())(reader.get().unwrap().as_mut(), &importer.default_parameter_values()).unwrap();"
                    )?;
                    writeln!(
                        f,
                        "\t\tassert_eq!(object.get_type(), importer.get_type());"
                    )?;

                    for export_file_handler in EBI_FILE_HANDLERS {
                        let exporter_file_handler_path =
                            file_handler_2_path.get(&export_file_handler).unwrap();
                        if !["pdf", "png"].contains(&export_file_handler.file_extension) {
                            for (exporter_i, exporter) in export_file_handler
                                .object_exporters
                                .iter()
                                .enumerate()
                                .filter(|(_, exporter)| exporter.get_type() == importer.get_type())
                            {
                                writeln!(
                                     f,
                                    "\t\tlet exporter = &{exporter_file_handler_path}.object_exporters[{importer_i}];"
                                )?;
                                writeln!(f, "\t\tlet exporter_{exporter_i} = 0;")?;

                                // let mut c = Cursor::new(Vec::new());
                                // println!("\tobject type\t\t{}", object.get_type());
                                // exporter
                                //     .export(EbiOutput::Object(object.clone()), &mut c)
                                //     .unwrap();
                            }
                        }
                    }
                }
                ObjectOrTraitImporter::Trait(ebi_trait_importer) => {}
            }
            writeln!(f, "\t}}")?;
            writeln!(f)?;
        }
    }

    Ok(f)
}
