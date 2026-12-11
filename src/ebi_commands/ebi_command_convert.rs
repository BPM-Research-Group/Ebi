use crate::{
    ebi_framework::{
        EbiCommand, {EbiInput, EbiInputType}, {EbiOutput, EbiOutputType},
    },
    techniques::stochastic_markovian_abstraction::build_embedded_snfa,
};
use ebi_objects::{
    anyhow::anyhow, BusinessProcessModelAndNotation, EbiObject, EbiObjectType, EventLog,
    FiniteLanguage, FiniteStochasticLanguage, LabelledPetriNet,
    StochasticDeterministicFiniteAutomaton, StochasticLabelledPetriNet,
};

/// Convert an object into something else.
pub const EBI_CONVERT: EbiCommand = EbiCommand::Group {
    name_short: "conv",
    name_long: Some("convert"),
    explanation_short: "Convert an object into something else.",
    explanation_long: None,
    children: &[
        &EBI_CONVERT_BPMN,
        &EBI_CONVERT_LANG,
        &EBI_CONVERT_LOG,
        &EBI_CONVERT_LPN,
        &EBI_CONVERT_SLANG,
        &EBI_CONVERT_SDFA,
        &EBI_CONVERT_SDFM,
        &EBI_CONVERT_SLPN,
        &EBI_CONVERT_SNFA,
    ],
};

/// Convert an object to a Business Process Model and Notation.
pub const EBI_CONVERT_BPMN: EbiCommand = EbiCommand::Command {
    name_short: "bpmn",
    name_long: Some("business-process-model-and-notation"),
    explanation_short: "Convert an object to a Business Process Model and Notation.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[
        &EbiInputType::Object(EbiObjectType::BusinessProcessModelAndNotation), //every object that can be imported as an LPN will be supported by the framework
    ]],
    input_names: &["BPMN"],
    input_helps: &["Any file supported by Ebi that can be converted."],
    execute: |mut inputs, _| {
        let lpn = inputs
            .remove(0)
            .to_type::<BusinessProcessModelAndNotation>()?;
        Ok(EbiOutput::Object(
            EbiObject::BusinessProcessModelAndNotation(*lpn),
        ))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::BusinessProcessModelAndNotation),
};

/// Convert an object to an event log, considering only its traces, that is, its sequences of activities. Any other attribute will not be converted.
pub const EBI_CONVERT_LOG: EbiCommand = EbiCommand::Command {
    name_short: "log",
    name_long: None,
    explanation_short: "Convert an object to an event log, considering only its traces, that is, its sequences of activities. Any other attribute will not be converted.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[
        &EbiInputType::Object(EbiObjectType::EventLog), //every object that can be imported as an event log will be supported by the framework
    ]],
    input_names: &["LOG"],
    input_helps: &["Any file supported by Ebi that can be converted."],
    execute: |mut inputs, _| {
        let lpn = inputs.remove(0).to_type::<EventLog>()?;
        Ok(EbiOutput::Object(EbiObject::EventLog(*lpn)))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::EventLog),
};

/// Convert an object to a labelled Petri net.
pub const EBI_CONVERT_LPN: EbiCommand = EbiCommand::Command {
    name_short: "lpn",
    name_long: Some("labelled-petri-net"),
    explanation_short: "Convert an object to a labelled Petri net.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[
        &EbiInputType::Object(EbiObjectType::LabelledPetriNet), //every object that can be imported as an LPN will be supported by the framework
    ]],
    input_names: &["LPN"],
    input_helps: &["Any file supported by Ebi that can be converted."],
    execute: |mut inputs, _| {
        let lpn = inputs.remove(0).to_type::<LabelledPetriNet>()?;
        Ok(EbiOutput::Object(EbiObject::LabelledPetriNet(*lpn)))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::LabelledPetriNet),
};

/// Convert an object to a finite language.
pub const EBI_CONVERT_LANG: EbiCommand = EbiCommand::Command {
    name_short: "lang",
    name_long: Some("finite-language"),
    explanation_short: "Convert an object to a finite language.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[
        &EbiInputType::Object(EbiObjectType::FiniteLanguage), //every object that can be imported will be supported by the framework
    ]],
    input_names: &["LANG"],
    input_helps: &["Any file supported by Ebi that can be converted."],
    execute: |mut inputs, _| {
        let slang = inputs.remove(0).to_type::<FiniteLanguage>()?;
        Ok(EbiOutput::Object(EbiObject::FiniteLanguage(*slang)))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::FiniteLanguage),
};

/// Convert an object to a finite stochastic language.
pub const EBI_CONVERT_SLANG: EbiCommand = EbiCommand::Command {
    name_short: "slang",
    name_long: Some("finite-stochastic-language"),
    explanation_short: "Convert an object to a finite stochastic language.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[
        &EbiInputType::Object(EbiObjectType::FiniteStochasticLanguage), //every object that can be imported as an FSL will be supported by the framework
    ]],
    input_names: &["SLANG"],
    input_helps: &["Any file supported by Ebi that can be converted."],
    execute: |mut inputs, _| {
        let slang = inputs.remove(0).to_type::<FiniteStochasticLanguage>()?;
        Ok(EbiOutput::Object(EbiObject::FiniteStochasticLanguage(
            *slang,
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::FiniteStochasticLanguage),
};

/// Convert an object to a stochastic deterministic finite automaton.
pub const EBI_CONVERT_SDFA: EbiCommand = EbiCommand::Command {
    name_short: "sdfa",
    name_long: Some("stochastic-deterministic-finite-automaton"),
    explanation_short: "Convert an object to a stochastic deterministic finite automaton.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[
        &EbiInputType::Object(EbiObjectType::StochasticDeterministicFiniteAutomaton), //every object that can be imported as an SDFA will be supported by the framework
    ]],
    input_names: &["SDFA"],
    input_helps: &["Any file supported by Ebi that can be converted."],
    execute: |mut inputs, _| {
        let sdfa = inputs
            .remove(0)
            .to_type::<StochasticDeterministicFiniteAutomaton>()?;
        Ok(EbiOutput::Object(
            EbiObject::StochasticDeterministicFiniteAutomaton(*sdfa),
        ))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticDeterministicFiniteAutomaton),
};

/// Convert an object to a stochastic labelled Petri net.
pub const EBI_CONVERT_SLPN: EbiCommand = EbiCommand::Command {
    name_short: "slpn",
    name_long: Some("stochastic-labelled-petri-net"),
    explanation_short: "Convert an object to a stochastic labelled Petri net.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[
        &EbiInputType::Object(EbiObjectType::StochasticLabelledPetriNet), //every object that can be imported will be supported by the framework
    ]],
    input_names: &["SLPN"],
    input_helps: &["Any file supported by Ebi that can be converted."],
    execute: |mut inputs, _| {
        let lpn = inputs.remove(0).to_type::<StochasticLabelledPetriNet>()?;
        Ok(EbiOutput::Object(EbiObject::StochasticLabelledPetriNet(
            *lpn,
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticLabelledPetriNet),
};

/// Convert an object to a stochastic directly follows model.
pub const EBI_CONVERT_SDFM: EbiCommand = EbiCommand::Command {
    name_short: "sdfm",
    name_long: Some("stochastic-directly-follows-model"),
    explanation_short: "Convert an object to a stochastic directly follows model.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[
        &EbiInputType::Object(EbiObjectType::StochasticDirectlyFollowsModel), //every object that can be imported as an SDFM will be supported by the framework
    ]],
    input_names: &["SDFM"],
    input_helps: &[
        "Any file supported by Ebi that can be converted. An SLPN must be livelock-free and bounded.",
    ],
    execute: |mut inputs, _| {
        let snfa = inputs.remove(0).to_type()?;
        Ok(EbiOutput::Object(
            EbiObject::StochasticDirectlyFollowsModel(*snfa),
        ))
    },
    output_type: &EbiOutputType::ObjectType(
        EbiObjectType::StochasticDirectlyFollowsModel,
    ),
};

/// Convert an object to a stochastic nondeterministic finite automaton.
pub const EBI_CONVERT_SNFA: EbiCommand = EbiCommand::Command {
    name_short: "snfa",
    name_long: Some("stochastic-nondeterministic-finite-automaton"),
    explanation_short: "Convert an object to a stochastic nondeterministic finite automaton.",
    explanation_long: None,
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[
        &EbiInputType::Object(EbiObjectType::StochasticNondeterministicFiniteAutomaton), //every object that can be imported as an NDFA will be supported by the framework
        &EbiInputType::Object(EbiObjectType::StochasticLabelledPetriNet),
    ]],
    input_names: &["MODEL"],
    input_helps: &[
        "Any file supported by Ebi that can be converted. An SLPN must be livelock-free and bounded.",
    ],
    execute: |mut inputs, _| {
        let snfa = match inputs.remove(0) {
            EbiInput::Object(EbiObject::StochasticNondeterministicFiniteAutomaton(snfa), _) => snfa,
            EbiInput::Object(EbiObject::StochasticLabelledPetriNet(slpn), _) => {
                build_embedded_snfa(&slpn)?
            }
            object => {
                return Err(anyhow!(
                    "Unsupported object {:?} provided.",
                    object.get_type()
                ));
            }
        };
        Ok(EbiOutput::Object(
            EbiObject::StochasticNondeterministicFiniteAutomaton(snfa),
        ))
    },
    output_type: &EbiOutputType::ObjectType(
        EbiObjectType::StochasticNondeterministicFiniteAutomaton,
    ),
};
