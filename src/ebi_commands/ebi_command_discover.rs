use crate::{
    ebi_framework::{
        EbiCommand, EbiInput, EbiInputType, EbiOutput, EbiOutputType, EbiTrait, EbiTraitObject,
    },
    ebi_traits::{EbiTraitEventLog, EbiTraitFiniteStochasticLanguage},
    helpers::ValidateAlignments,
    semantics::UnboundedSemantics,
    techniques::{
        ConformanceNonStochasticAlign, DiscoverAlergia, DiscoverAlignment, DiscoverCIBDO,
        DiscoverDirectlyFollowsFiltering, DiscoverOccurrence, DiscoverRandom, DiscoverUniform,
    },
};
use ebi_objects::{
    anyhow::{anyhow, Context},
    ebi_arithmetic::{ConstFraction, Fraction, Random},
    BusinessProcessModelAndNotation, DirectlyFollowsGraph, EbiObject, EbiObjectType,
    HasActivityKey, LabelledPetriNet, ProcessTree, StochasticLabelledPetriNet,
    StochasticProcessTree, TranslateActivityKey,
};

/// Discover a stochastic process model.
pub const EBI_DISCOVER: EbiCommand = EbiCommand::Group {
    name_short: "disc",
    name_long: Some("discover"),
    explanation_short: "Discover a stochastic process model.",
    explanation_long: None,
    children: &[
        &EBI_DISCOVER_ALERGIA,
        &EBI_DISCOVER_ALIGNMENTS,
        &EBI_DISCOVER_CIBDO,
        &EBI_DISCOVER_DIRECTLY_FOLLOWS,
        &EBI_DISCOVER_OCCURRENCE,
        &EBI_DISCOVER_RANDOM,
        &EBI_DISCOVER_UNIFORM,
    ],
};

/// Discover an SDFA from an event log using Alergia.
pub const EBI_DISCOVER_ALERGIA: EbiCommand = EbiCommand::Command {
    name_short: "al",
    name_long: Some("alergia"),
    explanation_short: "Discover an SDFA from an event log using Alergia.",
    explanation_long: Some(
        "Learns a Stochastic Deterministic Finite Automaton (SDFA) from an \
                        event log using the Alergia algorithm, which iteratively merges \
                        statistically similar states of the log's frequency prefix tree.",
    ),
    latex_link: Some("~\\cite{DBLP:conf/icgi/CarrascoO94}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::EventLog)],
        &[&EbiInputType::Fraction(
            Some(ConstFraction::zero()),
            Some(ConstFraction::one()),
            Some(ConstFraction::of(1, 20)),
        )],
    ],
    input_names: &["LOG", "ALPHA"],
    input_helps: &[
        "An event log to discover the model from.",
        "Confidence level.",
    ],
    execute: |mut inputs, _| {
        let log = inputs.remove(0).to_type::<dyn EbiTraitEventLog>()?;
        let alpha = *inputs.remove(0).to_type::<Fraction>().unwrap();
        Ok(EbiOutput::Object(
            EbiObject::StochasticDeterministicFiniteAutomaton(log.alergia(alpha)?),
        ))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticDeterministicFiniteAutomaton),
};

/// Give each transition a weight that matches the aligned occurrences of its label.
pub const EBI_DISCOVER_ALIGNMENTS: EbiCommand = EbiCommand::Group {
    name_short: "ali",
    name_long: Some("alignments"),
    explanation_short: "Give each transition a weight that matches the aligned occurrences of its label.",
    explanation_long: Some(
        "Give each transition a weight that matches the aligned occurrences of its label. The model must be livelock-free.",
    ),
    children: &[&EBI_DISCOVER_ALIGNMENTS_BPMN, &EBI_DISCOVER_ALIGNMENTS_DFG, &EBI_DISCOVER_ALIGNMENTS_LPN, &EBI_DISCOVER_ALIGNMENTS_TREE],
};

/// Give each transition a weight that matches the aligned occurrences of its label.
pub const EBI_DISCOVER_ALIGNMENTS_BPMN: EbiCommand = EbiCommand::Command {
    name_short: "bpmn",
    name_long: Some("business-process-model-and-notation"),
    explanation_short: "Give each transition a weight that matches the aligned occurrences of its label.",
    explanation_long: Some(
        "Give each transition a weight that matches the aligned occurrences of its label. The model must be livelock-free.",
    ),
    latex_link: Some("~\\cite{DBLP:conf/icpm/BurkeLW20}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[
            &EbiInputType::Object(EbiObjectType::StochasticLanguageOfAlignments),
            &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage)
        ],
        &[&EbiInputType::Object(
            EbiObjectType::BusinessProcessModelAndNotation,
        )],
    ],
    input_names: &["SALI", "BPMN"],
    input_helps: &[
        "A finite stochastic language (log) or stochastic language of alignments to get the occurrences from.",
        "A business process model and notation with the control flow.",
    ],
    execute: |mut inputs, _| {
        let sali_or_slang = inputs.remove(0);
        let mut bpmn = inputs
            .remove(0)
            .to_type::<BusinessProcessModelAndNotation>()?;

            //obtain alignments
            let sali = match sali_or_slang{
                EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(slang), _) => {
                    bpmn.align_stochastic_language(slang.as_ref()).with_context(|| anyhow!("Computing alignments."))?
                },
                EbiInput::Object(EbiObject::StochasticLanguageOfAlignments(mut sali), _) => {
                    bpmn.translate_using_activity_key(sali.activity_key_mut());
                    bpmn.validate_stochastic_alignments(&sali).with_context(|| anyhow!("Validate that the alignments belong to this model."))?;
                    sali
                },
                _ => return Err(anyhow!("Unrecognised input."))
            };

        Ok(EbiOutput::Object(
            EbiObject::StochasticBusinessProcessModelAndNotation(
                bpmn.discover_alignment(&sali)
                    .with_context(|| anyhow!("Discovering using alignments."))?,
            ),
        ))
    },
    output_type: &EbiOutputType::ObjectType(
        EbiObjectType::StochasticBusinessProcessModelAndNotation,
    ),
};

/// Give each transition a weight that matches the aligned occurrences of its label.
pub const EBI_DISCOVER_ALIGNMENTS_DFG: EbiCommand = EbiCommand::Command {
    name_short: "dfg",
    name_long: Some("directly-follows-graph"),
    explanation_short: "Give each transition a weight that matches the aligned occurrences of its label.",
    explanation_long: Some(
        "Give each transition a weight that matches the aligned occurrences of its label. The model must be livelock-free.",
    ),
    latex_link: Some("~\\cite{DBLP:conf/icpm/BurkeLW20}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[
            &EbiInputType::Object(EbiObjectType::StochasticLanguageOfAlignments),
            &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage)
        ],
        &[&EbiInputType::Object(
            EbiObjectType::DirectlyFollowsGraph,
        )],
    ],
    input_names: &["SALI", "DFG"],
    input_helps: &[
        "A finite stochastic language (log) or stochastic language of alignments to get the occurrences from.",
        "A directly follows graph with the control flow (stochastics will be replaced).",
    ],
    execute: |mut inputs, _| {
        let sali_or_slang = inputs.remove(0);
        let mut dfg = inputs
            .remove(0)
            .to_type::<DirectlyFollowsGraph>()?;

            //obtain alignments
            let sali = match sali_or_slang{
                EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(slang), _) => {
                    dfg.align_stochastic_language(slang.as_ref()).with_context(|| anyhow!("Computing alignments."))?
                },
                EbiInput::Object(EbiObject::StochasticLanguageOfAlignments(mut sali), _) => {
                    dfg.translate_using_activity_key(sali.activity_key_mut());
                    dfg.validate_stochastic_alignments(&sali).with_context(|| anyhow!("Validate that the alignments belong to this model."))?;
                    sali
                },
                _ => return Err(anyhow!("Unrecognised input."))
            };

        Ok(EbiOutput::Object(
            EbiObject::DirectlyFollowsGraph(
                dfg.discover_alignment(&sali)
                    .with_context(|| anyhow!("Discovering using alignments."))?,
            ),
        ))
    },
    output_type: &EbiOutputType::ObjectType(
        EbiObjectType::StochasticBusinessProcessModelAndNotation,
    ),
};

/// Give each transition a weight that matches the aligned occurrences of its label.
pub const EBI_DISCOVER_ALIGNMENTS_LPN: EbiCommand = EbiCommand::Command {
    name_short: "lpn",
    name_long: Some("labelled-Petri-net"),
    explanation_short: "Give each transition a weight that matches the aligned occurrences of its label.",
    explanation_long: Some(
        "Give each transition a weight that matches the aligned occurrences of its label. The model must be livelock-free.",
    ),
    latex_link: Some("~\\cite{DBLP:conf/icpm/BurkeLW20}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[
            &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage),
            &EbiInputType::Object(EbiObjectType::StochasticLanguageOfAlignments)
        ],
        &[&EbiInputType::Object(EbiObjectType::LabelledPetriNet)],
    ],
    input_names: &["SALI", "LPN"],
    input_helps: &[
        "A finite stochastic language (log) or stochastic language of alignments.",
        "A labelled Petri net with the control flow.",
    ],
    execute: |mut inputs, _| {
        let sali_or_slang = inputs.remove(0);
        let mut lpn = inputs.remove(0).to_type::<LabelledPetriNet>()?;

        if lpn.get_initial_marking().is_none() {
            return Ok(EbiOutput::Object(EbiObject::StochasticLabelledPetriNet(StochasticLabelledPetriNet::new_empty_language())));
        }

        //obtain alignments
        let sali = match sali_or_slang{
            EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(slang), _) => {
                lpn.align_stochastic_language(slang.as_ref()).with_context(|| anyhow!("Computing alignments."))?
            },
            EbiInput::Object(EbiObject::StochasticLanguageOfAlignments(mut sali), _) => {
                lpn.translate_using_activity_key(sali.activity_key_mut());
                lpn.validate_stochastic_alignments(&sali).with_context(|| anyhow!("Validate that the alignments belong to this net."))?;
                sali
            },
            _ => return Err(anyhow!("Unrecognised input."))
        };

        Ok(EbiOutput::Object(EbiObject::StochasticLabelledPetriNet(
            lpn.discover_alignment(&sali)?,
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticLabelledPetriNet),
};

/// Give each transition a weight that matches the aligned occurrences of its label.
pub const EBI_DISCOVER_ALIGNMENTS_TREE: EbiCommand = EbiCommand::Command {
    name_short: "tree",
    name_long: Some("process-tree"),
    explanation_short: "Give each transition a weight that matches the aligned occurrences of its label.",
    explanation_long: Some(
        "Give each transition a weight that matches the aligned occurrences of its label. The model must be livelock-free.",
    ),
    latex_link: Some("~\\cite{DBLP:conf/icpm/BurkeLW20}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[
            &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage),
            &EbiInputType::Object(EbiObjectType::StochasticLanguageOfAlignments)
        ],
        &[&EbiInputType::Object(EbiObjectType::ProcessTree)],
    ],
    input_names: &["SALI", "TREE"],
    input_helps: &[
        "A finite stochastic language (log) or stochastic language of alignments to get the occurrences from.",
        "A process tree with the control flow.",
    ],
    execute: |mut inputs, _| {
        let sali_or_slang = inputs.remove(0);
        let mut tree = inputs.remove(0).to_type::<ProcessTree>()?;

        if tree.get_initial_state().is_none() {
            return Ok(EbiOutput::Object(EbiObject::StochasticProcessTree(StochasticProcessTree::new_empty_language())));
        }

        //obtain alignments
        let sali = match sali_or_slang{
            EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(slang), _) => {
                tree.align_stochastic_language(slang.as_ref()).with_context(|| anyhow!("Computing alignments."))?
            },
            EbiInput::Object(EbiObject::StochasticLanguageOfAlignments(mut sali), _) => {
                tree.translate_using_activity_key(sali.activity_key_mut());
                tree.validate_stochastic_alignments(&sali).with_context(|| anyhow!("Validate that the alignments belong to this tree."))?;
                sali
            },
            _ => return Err(anyhow!("Unrecognised input."))
        };

        Ok(EbiOutput::Object(EbiObject::StochasticProcessTree(
            tree.discover_alignment(&sali)?,
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticProcessTree),
};

/// Given an event log and a labelled Petri net, assign weights to the transitions in the net, such that the uEMSC score of the net and the log is optimised.
pub const EBI_DISCOVER_CIBDO: EbiCommand = EbiCommand::Command {
    name_short: "cibdo",
    name_long: Some("can-it-be-done-optimally"),
    explanation_short: "Given an event log and a labelled Petri net, assign weights to the transitions in the net, such that the uEMSC score of the net and the log is optimised.",
    explanation_long: None,
    latex_link: Some("~\\cite{DBLP:conf/caise/LeemansLMP24}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage)],
        &[&EbiInputType::Object(EbiObjectType::LabelledPetriNet)],
    ],
    input_names: &["SLANG", "LPN"],
    input_helps: &[
        "A finite stochastic language (log) to get the occurrences from.",
        "A labelled Petri net with the control flow.",
    ],
    execute: |mut inputs, _| {
        let language = inputs
            .remove(0)
            .to_type::<dyn EbiTraitFiniteStochasticLanguage>()?;
        let lpn = inputs.remove(0).to_type::<LabelledPetriNet>()?;
        Ok(EbiOutput::Object(EbiObject::StochasticLabelledPetriNet(
            lpn.discover_cibdo(language.as_ref())?,
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticLabelledPetriNet),
};

/// Discover a directly follows graph.
pub const EBI_DISCOVER_DIRECTLY_FOLLOWS: EbiCommand = EbiCommand::Command {
    name_short: "dfg",
    name_long: Some("directly-follows-graph"),
    explanation_short: "Discover a directly follows graph.",
    explanation_long: None,
    latex_link: Some("~\\cite{DBLP:conf/icpm/LeemansPW19}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[
            &EbiInputType::Trait(EbiTrait::EventLog),
            &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage),
        ],
        &[&EbiInputType::Fraction(
            Some(ConstFraction::zero()),
            Some(ConstFraction::one()),
            Some(ConstFraction::one()),
        )],
    ],
    input_names: &["SLANG", "MIN_FITNESS"],
    input_helps: &[
        "A finite stochastic language.",
        "The minimum fraction of traces that should fit the resulting model.",
    ],
    execute: |mut inputs, _| {
        let lang = inputs.remove(0);
        let minimum_fitness = inputs
            .remove(0)
            .to_type::<Fraction>()
            .with_context(|| "reading minimum fitness")?;
        match lang {
            EbiInput::Trait(EbiTraitObject::EventLog(mut log), _) => {
                Ok(EbiOutput::Object(EbiObject::DirectlyFollowsGraph(
                    log.discover_directly_follows(&minimum_fitness)?,
                )))
            }
            EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(mut slang), _) => {
                Ok(EbiOutput::Object(EbiObject::DirectlyFollowsGraph(
                    slang.discover_directly_follows(&minimum_fitness)?,
                )))
            }
            _ => Err(anyhow!(
                "can only apply directly follows model miner to event log or finite stochastic language"
            )),
        }
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::DirectlyFollowsGraph),
};

/// Give each transition a weight that matches the occurrences of its label; silent transitions get a weight of 1.
pub const EBI_DISCOVER_OCCURRENCE: EbiCommand = EbiCommand::Group {
    name_short: "occ",
    name_long: Some("occurrence"),
    explanation_short: "Give each transition a weight that matches the occurrences of its label; silent transitions get a weight of 1.",
    explanation_long: None,
    children: &[
        &EBI_DISCOVER_OCCURRENCE_BPMN,
        &EBI_DISCOVER_OCCURRENCE_LPN,
        &EBI_DISCOVER_OCCURRENCE_TREE,
    ],
};

/// Give each sequence flow to a task a weight that matches the occurrences of its label; other sequence flows get a weight of 1.
pub const EBI_DISCOVER_OCCURRENCE_BPMN: EbiCommand = EbiCommand::Command {
    name_short: "bpmn",
    name_long: Some("business-process-model-and-notation"),
    explanation_short: "Give each sequence flow to a task a weight that matches the occurrences of its label; other sequence flows get a weight of 1.",
    explanation_long: None,
    latex_link: Some("~\\cite{DBLP:conf/icpm/BurkeLW20}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage)],
        &[&EbiInputType::Object(
            EbiObjectType::BusinessProcessModelAndNotation,
        )],
    ],
    input_names: &["SLANG", "BPMN"],
    input_helps: &[
        "A finite stochastic language (log) to get the occurrences from.",
        "A business process model and notation model with the control flow.",
    ],
    execute: |mut inputs, _| {
        let language = inputs
            .remove(0)
            .to_type::<dyn EbiTraitFiniteStochasticLanguage>()?;
        let bpmn = inputs
            .remove(0)
            .to_type::<BusinessProcessModelAndNotation>()?;
        Ok(EbiOutput::Object(
            EbiObject::StochasticBusinessProcessModelAndNotation(
                bpmn.discover_occurrence(language.as_ref()),
            ),
        ))
    },
    output_type: &EbiOutputType::ObjectType(
        EbiObjectType::StochasticBusinessProcessModelAndNotation,
    ),
};

/// Give each transition a weight that matches the occurrences of its label; silent transitions get a weight of 1.
pub const EBI_DISCOVER_OCCURRENCE_LPN: EbiCommand = EbiCommand::Command {
    name_short: "lpn",
    name_long: Some("labelled-Petri-net"),
    explanation_short: "Give each transition a weight that matches the occurrences of its label; silent transitions get a weight of 1.",
    explanation_long: None,
    latex_link: Some("~\\cite{DBLP:conf/icpm/BurkeLW20}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage)],
        &[&EbiInputType::Object(EbiObjectType::LabelledPetriNet)],
    ],
    input_names: &["SLANG", "LPN"],
    input_helps: &[
        "A finite stochastic language (log) to get the occurrences from.",
        "A labelled Petri net with the control flow.",
    ],
    execute: |mut inputs, _| {
        let language = inputs
            .remove(0)
            .to_type::<dyn EbiTraitFiniteStochasticLanguage>()?;
        let lpn = inputs.remove(0).to_type::<LabelledPetriNet>()?;
        Ok(EbiOutput::Object(EbiObject::StochasticLabelledPetriNet(
            lpn.discover_occurrence(language.as_ref()),
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticLabelledPetriNet),
};

/// Give each leaf a weight that matches the occurrences of its label; silent leaves get a weight of 1.
pub const EBI_DISCOVER_OCCURRENCE_TREE: EbiCommand = EbiCommand::Command {
    name_short: "tree",
    name_long: Some("process-tree"),
    explanation_short: "Give each leaf a weight that matches the occurrences of its label; silent leaves get a weight of 1.",
    explanation_long: None,
    latex_link: Some("~\\cite{DBLP:conf/icpm/BurkeLW20}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage)],
        &[&EbiInputType::Object(EbiObjectType::ProcessTree)],
    ],
    input_names: &["SLANG", "TREE"],
    input_helps: &[
        "A finite stochastic language (log) to get the occurrences from.",
        "A process tree with the control flow.",
    ],
    execute: |mut inputs, _| {
        let language = inputs
            .remove(0)
            .to_type::<dyn EbiTraitFiniteStochasticLanguage>()?;
        let lpn = inputs.remove(0).to_type::<ProcessTree>()?;
        Ok(EbiOutput::Object(EbiObject::StochasticProcessTree(
            lpn.discover_occurrence(language.as_ref()),
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticProcessTree),
};

/// Give each transition a random weight between 0 (exclusive) and 1 (inclusive).
pub const EBI_DISCOVER_RANDOM: EbiCommand = EbiCommand::Group {
    name_short: "rnd",
    name_long: Some("random"),
    explanation_short:
        "Give each transition a random weight between 0 (exclusive) and 1 (inclusive).",
    explanation_long: None,
    children: &[
        &EBI_DISCOVER_RANDOM_BPMN,
        &EBI_DISCOVER_RANDOM_LPN,
        &EBI_DISCOVER_RANDOM_TREE,
    ],
};

/// Give each sequence flow a random weight between 0 (exclusive) and 1 (inclusive).
pub const EBI_DISCOVER_RANDOM_BPMN: EbiCommand = EbiCommand::Command {
    name_short: "bpmn",
    name_long: Some("business-process-model-and-notation"),
    explanation_short:
        "Give each sequence flow a random weight between 0 (exclusive) and 1 (inclusive).",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Object(
        EbiObjectType::BusinessProcessModelAndNotation,
    )]],
    input_names: &["BPMN"],
    input_helps: &["A business process model and notation model with the control flow."],
    execute: |mut inputs, _| {
        let bpmn = inputs
            .remove(0)
            .to_type::<BusinessProcessModelAndNotation>()?;
        Ok(EbiOutput::Object(
            EbiObject::StochasticBusinessProcessModelAndNotation(
                bpmn.discover_random(Fraction::random_seed()),
            ),
        ))
    },
    output_type: &EbiOutputType::ObjectType(
        EbiObjectType::StochasticBusinessProcessModelAndNotation,
    ),
};

/// Give each transition a random weight between 0 (exclusive) and 1 (inclusive).
pub const EBI_DISCOVER_RANDOM_LPN: EbiCommand = EbiCommand::Command {
    name_short: "lpn",
    name_long: Some("labelled-Petri-net"),
    explanation_short:
        "Give each transition a random weight between 0 (exclusive) and 1 (inclusive).",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Object(EbiObjectType::LabelledPetriNet)]],
    input_names: &["LPN"],
    input_helps: &["A labelled Petri net."],
    execute: |mut inputs, _| {
        let lpn = inputs.remove(0).to_type::<LabelledPetriNet>()?;
        Ok(EbiOutput::Object(EbiObject::StochasticLabelledPetriNet(
            lpn.discover_random(Fraction::random_seed()),
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticLabelledPetriNet),
};

/// Give each leaf a random weight between 0 (exclusive) and 1 (inclusive).
pub const EBI_DISCOVER_RANDOM_TREE: EbiCommand = EbiCommand::Command {
    name_short: "tree",
    name_long: Some("process-tree"),
    explanation_short: "Give each leaf a random weight between 0 (exclusive) and 1 (inclusive).",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Object(EbiObjectType::ProcessTree)]],
    input_names: &["TREE"],
    input_helps: &["A process tree."],
    execute: |mut inputs, _| {
        let tree = inputs.remove(0).to_type::<ProcessTree>()?;
        Ok(EbiOutput::Object(EbiObject::StochasticProcessTree(
            tree.discover_random(Fraction::random_seed()),
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticProcessTree),
};

/// Give each transition a weight of 1.
pub const EBI_DISCOVER_UNIFORM: EbiCommand = EbiCommand::Group {
    name_short: "uni",
    name_long: Some("uniform"),
    explanation_short: "Give each transition a weight of 1.",
    explanation_long: None,
    children: &[
        &EBI_DISCOVER_UNIFORM_BPMN,
        &EBI_DISCOVER_UNIFORM_LPN,
        &EBI_DISCOVER_UNIFORM_TREE,
    ],
};

/// Give each sequence flow a weight of 1.
pub const EBI_DISCOVER_UNIFORM_BPMN: EbiCommand = EbiCommand::Command {
    name_short: "bpmn",
    name_long: Some("business-process-model-and-notation"),
    explanation_short: "Give each sequence flow a weight of 1.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Object(
        EbiObjectType::BusinessProcessModelAndNotation,
    )]],
    input_names: &["BPMN"],
    input_helps: &["A business-process-model-and-notation model."],
    execute: |mut inputs, _| {
        let bpmn = inputs
            .remove(0)
            .to_type::<BusinessProcessModelAndNotation>()?;
        Ok(EbiOutput::Object(
            EbiObject::StochasticBusinessProcessModelAndNotation(bpmn.discover_uniform()),
        ))
    },
    output_type: &EbiOutputType::ObjectType(
        EbiObjectType::StochasticBusinessProcessModelAndNotation,
    ),
};

/// Give each transition a weight of 1.
pub const EBI_DISCOVER_UNIFORM_LPN: EbiCommand = EbiCommand::Command {
    name_short: "lpn",
    name_long: Some("labelled-Petri-net"),
    explanation_short: "Give each transition a weight of 1.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Object(EbiObjectType::LabelledPetriNet)]],
    input_names: &["LPN"],
    input_helps: &["A labelled Petri net."],
    execute: |mut inputs, _| {
        let lpn = inputs.remove(0).to_type::<LabelledPetriNet>()?;
        Ok(EbiOutput::Object(EbiObject::StochasticLabelledPetriNet(
            lpn.discover_uniform(),
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticLabelledPetriNet),
};

/// Give each leaf a weight of 1 in a process tree.
pub const EBI_DISCOVER_UNIFORM_TREE: EbiCommand = EbiCommand::Command {
    name_short: "tree",
    name_long: Some("process-tree"),
    explanation_short: "Give each leaf a weight of 1 in a process tree.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Object(EbiObjectType::ProcessTree)]],
    input_names: &["TREE"],
    input_helps: &["A process tree."],
    execute: |mut inputs, _| {
        let tree = inputs.remove(0).to_type::<ProcessTree>()?;
        Ok(EbiOutput::Object(EbiObject::StochasticProcessTree(
            tree.discover_uniform(),
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticProcessTree),
};
