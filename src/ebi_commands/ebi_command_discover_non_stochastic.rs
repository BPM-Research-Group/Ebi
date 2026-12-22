use crate::{
    ebi_framework::{
        EbiCommand, EbiInput, EbiInputType, EbiOutput,
        EbiOutputType::{self},
        EbiTrait, EbiTraitObject,
    },
    ebi_traits::{EbiTraitFiniteLanguage, EbiTraitFiniteStochasticLanguage},
    techniques::{
        DiscoverNonStochasticFlower, DiscoverNonStochasticInductiveMiner,
        DiscoverNonStochasticInductiveMinerWithFrequencies, DiscoverNonStochasticPalia,
        DiscoverNonStochasticPrefixTree, DiscoverNonStochasticSplitMiner,
        DiscoverNonStochasticTraceModel, PaliaParameters, SplitMinerParameters,
    },
};
use ebi_objects::{
    anyhow::anyhow,
    ebi_arithmetic::{ConstFraction, Fraction},
    EbiObject, EbiObjectType,
};

/// Discover a non-stochastic process model.
pub const EBI_DISCOVER_NON_STOCHASTIC: EbiCommand = EbiCommand::Group {
    name_short: "dins",
    name_long: Some("discover-non-stochastic"),
    explanation_short: "Discover a non-stochastic process model.",
    explanation_long: None,
    children: &[
        &EBI_DISCOVER_NON_STOCHASTIC_FLOWER,
        &EBI_DISCOVER_NON_STOCHASTIC_PREFIX,
        &EBI_DISCOVER_NON_STOCHASTIC_TRACE_MODEL,
        &EBI_DISCOVER_NON_STOCHASTIC_INDUCTIVE_MINER,
        &EBI_DISCOVER_NON_STOCHASTIC_INDUCTIVE_MINER_INFREQUENT,
        &EBI_DISCOVER_NON_STOCHASTIC_IPALIA,
        &EBI_DISCOVER_NON_STOCHASTIC_SPLIT_MINER,
    ],
};

/// Discover a model that supports any trace with the activities of the log or model.
pub const EBI_DISCOVER_NON_STOCHASTIC_FLOWER: EbiCommand = EbiCommand::Group {
    name_short: "flw",
    name_long: Some("flower"),
    explanation_short:
        "Discover a model that supports any trace with the activities of the log or model.",
    explanation_long: None,
    children: &[
        &EBI_DISCOVER_NON_STOCHASTIC_FLOWER_DFA,
        &EBI_DISCOVER_NON_STOCHASTIC_FLOWER_TREE,
    ],
};

/// Discover a DFA that supports any trace with the activities of the log.
pub const EBI_DISCOVER_NON_STOCHASTIC_FLOWER_DFA: EbiCommand = EbiCommand::Command {
    name_short: "dfa",
    name_long: Some("deterministic-finite-automaton"),
    explanation_short: "Discover a DFA that supports any trace with the activities of the log.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Trait(EbiTrait::Activities)]],
    input_names: &["FILE"],
    input_helps: &["A file with activities."],
    execute: |mut inputs, _| {
        Ok(EbiOutput::Object(EbiObject::DeterministicFiniteAutomaton(
            match inputs.remove(0) {
                EbiInput::Trait(EbiTraitObject::Activities(lang), _) => lang.mine_flower_model(),
                object => {
                    return Err(anyhow!(
                        "Unsupported object {:?} provided.",
                        object.get_type()
                    ));
                }
            },
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::DeterministicFiniteAutomaton),
};

/// Discover a process tree that supports any trace with the activities of the log.
pub const EBI_DISCOVER_NON_STOCHASTIC_FLOWER_TREE: EbiCommand = EbiCommand::Command {
    name_short: "ptree",
    name_long: Some("process-tree"),
    explanation_short:
        "Discover a process tree that supports any trace with the activities of the log.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Trait(EbiTrait::Activities)]],
    input_names: &["FILE"],
    input_helps: &["A file with activities."],
    execute: |mut inputs, _| {
        Ok(EbiOutput::Object(EbiObject::ProcessTree(
            match inputs.remove(0) {
                EbiInput::Trait(EbiTraitObject::Activities(lang), _) => lang.mine_flower_model(),
                object => {
                    return Err(anyhow!(
                        "Unsupported object {:?} provided.",
                        object.get_type()
                    ));
                }
            },
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::ProcessTree),
};

/// Discover a prefix tree model of the log.
pub const EBI_DISCOVER_NON_STOCHASTIC_PREFIX: EbiCommand = EbiCommand::Group {
    name_short: "pfxt",
    name_long: Some("prefix-tree"),
    explanation_short: "Discover a prefix tree model of the log.",
    explanation_long: None,
    children: &[
        &EBI_DISCOVER_NON_STOCHASTIC_TREE_DFA,
        &EBI_DISCOVER_NON_STOCHASTIC_TREE_TREE,
    ],
};

/// Discover a DFA that is a prefix tree of the log.
pub const EBI_DISCOVER_NON_STOCHASTIC_TREE_DFA: EbiCommand = EbiCommand::Command {
    name_short: "dfa",
    name_long: Some("deterministic-finite-automaton"),
    explanation_short: "Discover a DFA that is a prefix tree of the log.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Trait(EbiTrait::FiniteLanguage)]],
    input_names: &["LANG"],
    input_helps: &["A finite language."],
    execute: |mut inputs, _| {
        let lpn = inputs.remove(0).to_type::<dyn EbiTraitFiniteLanguage>()?;
        Ok(EbiOutput::Object(EbiObject::DeterministicFiniteAutomaton(
            lpn.to_prefix_tree(),
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::DeterministicFiniteAutomaton),
};

/// Discover a process tree that is a prefix tree of the log.
pub const EBI_DISCOVER_NON_STOCHASTIC_TREE_TREE: EbiCommand = EbiCommand::Command {
    name_short: "ptree",
    name_long: Some("process-tree"),
    explanation_short: "Discover a process tree that is a prefix tree of the log.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Trait(EbiTrait::FiniteLanguage)]],
    input_names: &["LANG"],
    input_helps: &["A finite language."],
    execute: |mut inputs, _| {
        let lpn = inputs.remove(0).to_type::<dyn EbiTraitFiniteLanguage>()?;
        Ok(EbiOutput::Object(EbiObject::ProcessTree(
            lpn.to_prefix_tree(),
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::ProcessTree),
};

/// Discover a model that is a choice between all traces of the model.
pub const EBI_DISCOVER_NON_STOCHASTIC_TRACE_MODEL: EbiCommand = EbiCommand::Command {
    name_short: "tm",
    name_long: Some("trace-model"),
    explanation_short: "Discover a model that is a choice between all traces of the model.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Trait(EbiTrait::FiniteLanguage)]],
    input_names: &["LANG"],
    input_helps: &["A finite language."],
    execute: |mut inputs, _| {
        let lpn = inputs.remove(0).to_type::<dyn EbiTraitFiniteLanguage>()?;
        Ok(EbiOutput::Object(EbiObject::ProcessTree(
            lpn.mine_trace_model(),
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::ProcessTree),
};

/// Discover a process tree using the Inductive Miner algorithm.
pub const EBI_DISCOVER_NON_STOCHASTIC_INDUCTIVE_MINER: EbiCommand = EbiCommand::Command {
    name_short: "im",
    name_long: Some("inductive-miner"),
    explanation_short: "Discover a process tree using the Inductive Miner algorithm.",
    explanation_long: Some("Discover a process tree using the Inductive Miner. 
    This version is mostly for studying purposes, and unlikely to give good results in practice; please use the infrequent version for better practical performance.
    Please note that this implementation closely follows the thesis version; it is not equivalent to the ProM or PM4Py implementation."),
    latex_link: Some("\\cite{DBLP:series/lnbip/Leemans22}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::FiniteLanguage)],
    ],
    input_names: &["LANG"],
    input_helps: &[
        "A finite language."
    ],
    execute: |mut inputs, _| {
        let lang = inputs.remove(0).to_type::<dyn EbiTraitFiniteLanguage>()?;
            Ok(EbiOutput::Object(EbiObject::ProcessTree(
                lang.inductive_miner(),
            )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::ProcessTree),
};

/// Discover a process tree using the Inductive Miner-infrequent algorithm.
pub const EBI_DISCOVER_NON_STOCHASTIC_INDUCTIVE_MINER_INFREQUENT: EbiCommand = EbiCommand::Command {
    name_short: "imf",
    name_long: Some("inductive-miner-infrequent"),
    explanation_short: "Discover a process tree using the Inductive Miner-infrequent algorithm.",
    explanation_long: Some("Discover a process tree using the Inductive Miner-infrequent algorithm. 
    If the given noise parameter is 0, then behaves as the Inductive Miner algorithm.
    Please note that this implementation closely follows the thesis version; it is not equivalent to the ProM implementation."),
    latex_link: Some("\\cite{DBLP:series/lnbip/Leemans22}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage)],
        &[&EbiInputType::Fraction(
            Some(ConstFraction::zero()),
            Some(ConstFraction::one()),
            Some(ConstFraction::of(2, 10)),
        )],
    ],
    input_names: &["SLANG", "NOISE"],
    input_helps: &[
        "A finite stochastic language.",
        "The amount of noise filtering, where 0 means no noise filtering is applied, and 1 means that maximum noise filtering is applied.",
    ],
    execute: |mut inputs, _| {
        let slang = inputs.remove(0).to_type::<dyn EbiTraitFiniteStochasticLanguage>()?;
        let noise = inputs.remove(0).to_type::<Fraction>()?;
            Ok(EbiOutput::Object(EbiObject::ProcessTree(
                slang.inductive_miner_infrequent(&noise),
            )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::ProcessTree),
};

/// Discover a labelled Petri net using the PALIA algorithm.
pub const EBI_DISCOVER_NON_STOCHASTIC_IPALIA: EbiCommand = EbiCommand::Command {
    name_short: "ipa",
    name_long: Some("i-palia"),
    explanation_short: "Discover a BPMN model using the I-PALIA algorithm.",
    explanation_long: Some(
        "Apply the I-PALIA algorithm, which merges the states of a prefix acceptor tree and then detects parallel blocks.",
    ),
    latex_link: Some("\\cite{DBLP:journals/jiis/FernandezLlatasB26}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Trait(EbiTrait::FiniteLanguage)]],
    input_names: &["LANG"],
    input_helps: &["A finite language."],
    execute: |mut inputs, _| {
        let lang = inputs.remove(0).to_type::<dyn EbiTraitFiniteLanguage>()?;
        Ok(EbiOutput::Object(EbiObject::BusinessProcessModelAndNotation(
            lang.palia(&PaliaParameters::default())?,
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::BusinessProcessModelAndNotation),
};

/// Apply a simplified version of the Split Miner algorithm.
pub const EBI_DISCOVER_NON_STOCHASTIC_SPLIT_MINER: EbiCommand = EbiCommand::Command {
    name_short: "sm",
    name_long: Some("split-miner"),
    explanation_short: "Apply a simplified version of the Split Miner algorithm.",
    explanation_long: Some(
        "Apply a simplified version of the Split Miner algorithm.
        In this implementation, it is not necessary to have a unique start and end activity.
        For now, this implementation does not reduce splits or SESE fragments (Algorithms 8 and 9).",
    ),
    latex_link: Some("\\cite{DBLP:journals/kais/AugustoCDRP19}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage)],
        &[&EbiInputType::Fraction(Some(ConstFraction::zero()), Some(ConstFraction::one()), Some(ConstFraction::of(1, 10)))],
        &[&EbiInputType::Fraction(Some(ConstFraction::zero()), Some(ConstFraction::one()), Some(ConstFraction::of(4, 10)))]],
    input_names: &["LOG", "CONC", "FREQ"],
    input_helps: &["The event log.", "Parallelism threshold", "Frequency threshold"],
    execute: |mut inputs, _| {
        let log = inputs
            .remove(0)
            .to_type::<dyn EbiTraitFiniteStochasticLanguage>()?;
        let epsilon_parallelism = inputs.remove(0).to_type::<Fraction>()?;
        let eta_frequency = inputs.remove(0).to_type::<Fraction>()?;

        let parameters = SplitMinerParameters{epsilon_parallelism: *epsilon_parallelism, eta_frequency: *eta_frequency};

        Ok(EbiOutput::Object(
            EbiObject::BusinessProcessModelAndNotation(log.split_miner(&parameters)?),
        ))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::BusinessProcessModelAndNotation),
};
