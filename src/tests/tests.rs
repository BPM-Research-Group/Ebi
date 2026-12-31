// #[test] //disabled until we can handle livelocks
// fn sample_sdfa_no_language() {
//     let fin1 = fs::read_to_string("testfiles/a-livelock-zeroweight.sdfa").unwrap();
//     let sdfa = fin1.parse::<StochasticDeterministicFiniteAutomaton>().unwrap();

//     let sample = sdfa.sample(1).unwrap();

//     //the language of this model is empty, so it should not have any traces in the sample
//     println!("{:?}", sample);
//     // assert!(sample.is_err())
// }

// //#[test] //disabled until we can handle livelocks
// fn sample_slpn_no_language() {
//     let fin1 = fs::read_to_string("testfiles/a-livelock-zeroweight.slpn").unwrap();
//     let slpn = fin1.parse::<StochasticLabelledPetriNet>().unwrap();

//     let sample = slpn.sample(1);

//     //the language of this model is empty, so it should not have any traces in the sample
//     assert!(sample.is_err())
// }

// test is working but use of Approx and parallelization causes other tests to fail
// #[test]
// fn test_earth_movers_stochastic_conformance() {
//     Fraction::set_exact_globally(false);
//     let log_file = fs::File::open("testfiles/aa-ab-ba.slang").unwrap();
//     let mut log_reader = BufReader::new(log_file);
//     let log = import::<FiniteStochasticLanguage>(&mut log_reader).unwrap();
//     let model_file = fs::File::open("testfiles/aa-ab-ba_changed_probs.slang").unwrap();
//     let mut model_reader = BufReader::new(model_file);
//     let mut model = import::<FiniteStochasticLanguage>(&mut model_reader).unwrap();

//     let result = log.earth_movers_stochastic_conformance(model.as_mut());

//     assert!(
//         result.is_ok(),
//         "EMSC calculation failed: {:?}",
//         result.err()
//     );
//     let result_value = result.unwrap();

//     assert!(
//         result_value == Fraction::Approx(0.85),
//         "Unexpected EMSC result: {}",
//         result_value
//     );

//     Fraction::set_exact_globally(true);
// }

use crate::{
    ebi_framework::{
        ebi_input::EbiInputSource, EbiFileHandler, EbiInput, EbiObjectImporter, EbiTraitImporter,
        EBI_FILE_HANDLERS,
    },
    multiple_reader::MultipleReader,
};
use std::{
    fs::{self, DirEntry, File},
    path::PathBuf,
};

pub fn get_all_test_files() -> Vec<(
    EbiInput,
    Option<EbiObjectImporter>,
    Option<EbiTraitImporter>,
    String,
)> {
    let mut result = vec![];
    let files = fs::read_dir("./testfiles").unwrap();
    for path in files {
        let file = path.unwrap();
        result.extend(import_all_test_files_for_file(file));
    }
    result
}

#[cfg(feature = "test_generation")]
pub(crate) enum ObjectOrTraitImporter {
    Object(
        EbiObjectImporter,
        EbiFileHandler,
        /// index of importer
        usize,
    ),
    Trait(EbiTraitImporter),
}

#[cfg(feature = "test_generation")]
pub(crate) fn get_all_importers_for_file(
    file: &DirEntry,
) -> (Vec<ObjectOrTraitImporter>, Vec<ObjectOrTraitImporter>) {
    let mut result_yes = vec![];
    let mut result_no = vec![];

    //look for file handlers that should accept this file
    for file_handler in EBI_FILE_HANDLERS {
        if !file.file_name().into_string().unwrap().contains("invalid")
            && file
                .file_name()
                .into_string()
                .unwrap()
                .ends_with(&(".".to_string() + file_handler.file_extension))
        {
            //file handler should be able to accept this file
            for (importer_i, importer) in file_handler.object_importers.iter().enumerate() {
                if should_file_be_tested(&file, importer, file_handler) {
                    result_yes.push(ObjectOrTraitImporter::Object(
                        importer.clone(),
                        file_handler.clone(),
                        importer_i,
                    ));
                }
            }

            for importer in file_handler.trait_importers {
                result_yes.push(ObjectOrTraitImporter::Trait(importer.clone()));
            }
        } else {
            //file handler should reject this file
            for (importer_i, importer) in file_handler.object_importers.iter().enumerate() {
                if should_file_be_tested(&file, importer, file_handler) {
                    result_no.push(ObjectOrTraitImporter::Object(
                        importer.clone(),
                        file_handler.clone(),
                        importer_i,
                    ));
                }
            }

            for importer in file_handler.trait_importers {
                result_no.push(ObjectOrTraitImporter::Trait(importer.clone()));
            }
        }
    }

    (result_yes, result_no)
}

pub fn import_all_test_files_for_file(
    file: DirEntry,
) -> Vec<(
    EbiInput,
    Option<EbiObjectImporter>,
    Option<EbiTraitImporter>,
    std::string::String,
)> {
    let mut result = vec![];
    let mut reader = MultipleReader::from_file(File::open(file.path()).unwrap(), &PathBuf::new());

    //look for file handlers that should accept this file
    for file_handler in EBI_FILE_HANDLERS {
        if !file.file_name().into_string().unwrap().contains("invalid")
            && file
                .file_name()
                .into_string()
                .unwrap()
                .ends_with(&(".".to_string() + file_handler.file_extension))
        {
            //file handler should be able to accept this file
            for importer in file_handler.object_importers {
                if should_file_be_tested(&file, importer, file_handler) {
                    println!(
                        "import {:?}, file handler {}, importer {}",
                        file.file_name(),
                        file_handler,
                        importer
                    );
                    let object = EbiInput::Object(
                        (importer.get_importer())(
                            &mut reader.get().unwrap(),
                            &importer.default_parameter_values(),
                        )
                        .unwrap(),
                        EbiInputSource::File {
                            file_handler,
                            path: file.path(),
                            importer_parameter_values: importer.default_parameter_values(),
                        },
                    );

                    result.push((object, Some(importer.clone()), None, format!("{:?}", file)));
                }
            }

            for importer in file_handler.trait_importers {
                let object = EbiInput::Trait(
                    importer
                        .import(
                            &mut reader.get().unwrap(),
                            &importer.default_parameter_values(),
                        )
                        .unwrap(),
                    EbiInputSource::File {
                        file_handler,
                        path: file.path(),
                        importer_parameter_values: importer.default_parameter_values(),
                    },
                );

                result.push((object, None, Some(importer.clone()), format!("{:?}", file)));
            }
        } else {
            //file handler should not accept this file

            for importer in file_handler.object_importers {
                println!(
                    "import {:?}, file handler {}, importer {} (should fail)",
                    file.file_name(),
                    file_handler,
                    importer
                );
                assert!((importer.get_importer())(
                    &mut reader.get().unwrap(),
                    &importer.default_parameter_values()
                )
                .is_err());
            }

            for importer in file_handler.trait_importers {
                println!(
                    "import {:?}, file handler {}, importer {} (should fail)",
                    file.file_name(),
                    file_handler,
                    importer
                );
                assert!(importer
                    .import(
                        &mut reader.get().unwrap(),
                        &importer.default_parameter_values()
                    )
                    .is_err());
            }
        }
    }

    result
}

pub fn should_file_be_tested(
    file: &DirEntry,
    importer: &EbiObjectImporter,
    file_handler: &EbiFileHandler,
) -> bool {
    //special case: empty.ptree and empty_2.ptree cannot be imported as an LPN, but it is not invalid

    use crate::ebi_file_handlers::EBI_PROCESS_TREE;
    let special = if let EbiObjectImporter::LabelledPetriNet(_, _) = importer {
        true
    } else {
        false
    };
    !(*file_handler == EBI_PROCESS_TREE
        && special
        && (file.file_name().into_string().unwrap() == "empty.ptree"
            || file.file_name().into_string().unwrap() == "empty_2.ptree"))
}

/// At most `count` items, evenly spaced through the given ones, so that the
/// first and later parts of a long list are both represented.
pub(crate) fn evenly_spaced<T>(items: Vec<T>, count: usize) -> Vec<T> {
    if items.len() <= count {
        return items;
    }
    let wanted = (0..count)
        .map(|k| k * items.len() / count)
        .collect::<Vec<_>>();
    items
        .into_iter()
        .enumerate()
        .filter(|(i, _)| wanted.contains(i))
        .map(|(_, item)| item)
        .collect()
}

#[cfg(test)]
pub mod tests {

    use crate::{
        ebi_framework::{
            trait_importers::{ImportAsSemanticsTrait, ToSemanticsTrait},
            EbiInput,
        },
        ebi_traits::{EbiTraitEventLog, EbiTraitSemantics},
        multiple_reader::MultipleReader,
        semantics::UnboundedSemantics,
        tests::tests::evenly_spaced,
    };
    use ebi_objects::{
        ActivityKey, DeterministicFiniteAutomaton, EventLog, FiniteLanguage, Importable, Infoable,
        NumberOfTraces, PetriNetMarkupLanguage, ProcessTreeMarkupLanguage,
        StochasticDeterministicFiniteAutomaton,
    };
    use std::{
        fs::{self, File},
        path::PathBuf,
    };

    #[test]
    fn objects() {
        for (input, _, _, _) in crate::tests::tests::get_all_test_files() {
            if let EbiInput::Object(object, _) = input {
                object.get_type();
                object.to_string();
            } else if let EbiInput::Trait(object, _) = input {
                object.get_trait();
            }
        }
    }

    #[test]
    fn all_infoable() {
        for (input, _, _, _) in crate::tests::tests::get_all_test_files() {
            if let EbiInput::Object(object, _) = input {
                let mut f = vec![];
                object.info(&mut f).unwrap();
            }
        }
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

    #[test]
    fn log_empty() {
        let fin = fs::read_to_string("testfiles/empty.xes").unwrap();
        let log = fin.parse::<EventLog>().unwrap();

        if let EbiTraitSemantics::LangState(semantics) = log.to_semantics_trait() {
            assert!(semantics.get_initial_state().is_none());
        }
    }

    #[test]
    fn lang_empty() {
        let fin = fs::read_to_string("testfiles/empty.lang").unwrap();
        let log = fin.parse::<FiniteLanguage>().unwrap();

        if let EbiTraitSemantics::LangState(semantics) = log.to_semantics_trait() {
            assert!(semantics.get_initial_state().is_none());
        }
    }

    #[test]
    fn pnml_empty() {
        let mut reader =
            MultipleReader::from_file(File::open("testfiles/empty.pnml").unwrap(), &PathBuf::new());
        let semantics = PetriNetMarkupLanguage::import_as_semantics_trait(
            &mut reader.get().unwrap(),
            &PetriNetMarkupLanguage::default_importer_parameter_values(),
        )
        .unwrap();

        if let EbiTraitSemantics::Marking(semantics) = semantics {
            let state = semantics.get_initial_state().unwrap();
            assert_eq!(semantics.get_enabled_transitions(&state).len(), 0);
        } else {
            assert!(false);
        }
    }

    #[test]
    fn nested_ptml() {
        let fin = fs::read_to_string("testfiles/valid nested.ptml").unwrap();
        let ptml = fin.parse::<ProcessTreeMarkupLanguage>().unwrap();

        let sem = ptml.tree;
        let state = sem.get_initial_state().unwrap();
        assert_eq!(sem.get_enabled_transitions(&state).len(), 1);
    }

    #[test]
    fn sdfa_empty() {
        let fin = fs::read_to_string("testfiles/empty.sdfa").unwrap();
        let dfa = fin
            .parse::<StochasticDeterministicFiniteAutomaton>()
            .unwrap();

        if let EbiTraitSemantics::AutomatonState(semantics) = dfa.to_semantics_trait() {
            assert!(semantics.get_initial_state().is_none());
        } else {
            assert!(false);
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
    #[should_panic]
    fn test_activities_test() {
        let mut ak1 = ActivityKey::default();
        let ak2 = ActivityKey::default();

        let a = ak1.label_to_activity("a");
        ak2.activity_to_label(&a);
    }

    #[test]
    fn evenly_spaced_keeps_all_when_few() {
        assert_eq!(evenly_spaced(vec![1, 2], 3), vec![1, 2]);
        assert_eq!(evenly_spaced(vec![1, 2, 3], 3), vec![1, 2, 3]);
    }

    #[test]
    fn evenly_spaced_spreads_across_the_list() {
        assert_eq!(evenly_spaced((0..10).collect(), 3), vec![0, 3, 6]);
        assert_eq!(evenly_spaced((0..100).collect(), 4), vec![0, 25, 50, 75]);
    }

    #[test]
    fn evenly_spaced_gives_requested_count() {
        for len in 4..60 {
            assert_eq!(evenly_spaced((0..len).collect(), 3).len(), 3);
        }
    }
}
