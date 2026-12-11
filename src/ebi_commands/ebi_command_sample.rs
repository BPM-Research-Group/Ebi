use crate::{
    ebi_framework::{
        EbiCommand, EbiTrait, EbiTraitObject, {EbiInput, EbiInputType}, {EbiOutput, EbiOutputType},
    },
    ebi_traits::EbiTraitFiniteStochasticLanguage,
    techniques::{Sample, SamplePartiallyOrdered, SplitFolds},
};
use ebi_objects::{
    anyhow::{anyhow, Context, Result},
    EbiObject, EbiObjectType, EventLog, FiniteStochasticLanguage,
    StochasticBusinessProcessModelAndNotation,
};

/// Shorthand for all objects that can be sampled in Ebi.
pub const SAMPLED_OBJECT_INPUTS: &[&EbiInputType] = &[
    &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage),
    &EbiInputType::Trait(EbiTrait::StochasticSemantics),
];

/// If [SAMPLED_OBJECT_INPUTS] was used, this function will process the [EbiInput] and perform the sampling.
pub fn get_sampled_object(
    object: EbiInput,
    number_of_traces: usize,
) -> Result<FiniteStochasticLanguage> {
    match object {
        EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(slang), _) => slang
            .sample(number_of_traces)
            .context("Sample finite stochastic language."),
        EbiInput::Trait(EbiTraitObject::StochasticSemantics(semantics), _) => semantics
            .sample(number_of_traces)
            .context("Sample semantics."),
        EbiInput::Trait(EbiTraitObject::StochasticPartiallyOrderedSemantics(semantics), _) => {
            semantics
                .sample(number_of_traces)
                .context("Sample semantics.")
        }
        _ => Err(anyhow!(
            "Unsupported object {:?} provided.",
            object.get_type()
        )),
    }
}

/// If [SAMPLED_OBJECT_INPUTS] was used, this function will process the [EbiInput] and perform the sampling.
/// Will skip sampling if the language is already finite.
pub fn get_sampled_object_if_necessary(
    object: EbiInput,
    number_of_traces: usize,
) -> Result<Box<dyn EbiTraitFiniteStochasticLanguage>> {
    Ok(match object {
        EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(slang), _) => slang,
        EbiInput::Trait(EbiTraitObject::StochasticSemantics(semantics), _) => {
            let slang = semantics
                .sample(number_of_traces)
                .context("Sample semantics.")?;
            Box::new(slang)
        }
        _ => {
            return Err(anyhow!(
                "Unsupported object {:?} provided.",
                object.get_type()
            ));
        }
    })
}

/// Draw traces randomly from a model or an event log.
pub const EBI_SAMPLE: EbiCommand = EbiCommand::Group {
    name_short: "sam",
    name_long: Some("sample"),
    explanation_short: "Draw traces randomly from a model or an event log.",
    explanation_long: None,
    children: &[
        &EBI_SAMPLE_FOLDS,
        &EBI_SAMPLE_PARTIALLY_ORDERED_TRACES,
        &EBI_SAMPLE_TRACES,
    ],
};

/// Draw traces randomly from a model.
pub const EBI_SAMPLE_TRACES: EbiCommand = EbiCommand::Command {
    name_short: "tra",
    name_long: Some("traces"),
    explanation_short: "Draw traces randomly from a model.",
    explanation_long: Some(
        "Sample traces randomly.
        If a livelock is hit, restarts the sampling for that trace. Exception: for BPMN models with a livelock, the computation may run forever.",
    ),
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        SAMPLED_OBJECT_INPUTS,
        &[&EbiInputType::Usize(Some(1), None, None)],
    ],
    input_names: &["MODEL", "NUMBER_OF_TRACES"],
    input_helps: &[
        "The stochastic semantics (model).",
        "The number of traces to be sampled.",
    ],
    execute: |mut inputs, _| {
        let object = inputs.remove(0);
        let number_of_traces = inputs.remove(0).to_type::<usize>()?;
        let result: FiniteStochasticLanguage = get_sampled_object(object, *number_of_traces)?;
        Ok(EbiOutput::Object(EbiObject::FiniteStochasticLanguage(
            result,
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::FiniteStochasticLanguage),
};

/// Draw partially ordered traces randomly from a model.
pub const EBI_SAMPLE_PARTIALLY_ORDERED_TRACES: EbiCommand = EbiCommand::Command {
    name_short: "potr",
    name_long: Some("partially-ordered-traces"),
    explanation_short: "Draw partially ordered traces randomly from a model.",
    explanation_long: Some(
        "Sample traces randomly. Please note that this may run forever if the model contains a livelock.",
    ),
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Object(
            EbiObjectType::StochasticBusinessProcessModelAndNotation,
        )],
        &[&EbiInputType::Usize(Some(1), None, None)],
    ],
    input_names: &["MODEL", "NUMBER_OF_TRACES"],
    input_helps: &[
        "The model with partially ordered semantics to sample from.",
        "The number of traces to be sampled.",
    ],
    execute: |mut inputs, _| {
        let sbpmn = inputs
            .remove(0)
            .to_type::<StochasticBusinessProcessModelAndNotation>()?;
        let number_of_traces = inputs.remove(0).to_type::<usize>()?;

        let result = sbpmn.sample_partially_ordered(*number_of_traces)?;

        Ok(EbiOutput::Object(
            EbiObject::FiniteStochasticPartiallyOrderedLanguage(result),
        ))
    },
    output_type: &EbiOutputType::ObjectType(
        EbiObjectType::FiniteStochasticPartiallyOrderedLanguage,
    ),
};

/// Randomly split a log into a given number of sub-logs, and return a specific one of these sub-logs.
pub const EBI_SAMPLE_FOLDS: EbiCommand = EbiCommand::Command {
    name_short: "folds",
    name_long: None,
    explanation_short: "Randomly split a log into a given number of sub-logs, and return a specific one of these sub-logs.",
    explanation_long: Some(
        "Randomly but reproducibly split a log into a given number of sub-logs. Each trace has a likelihood of 1/folds to end up in any of the folds. Giving the same random seed yields the same split, as long as the same build number of Ebi is used. 
        \n\n For instance, one can perform k-fold cross validation: one would repeatedly apply the folds command with the same seed and the same number of folds, but vary the returned sub-logs.",
    ),
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Object(EbiObjectType::EventLog)],
        &[&EbiInputType::Usize(Some(1), None, None)],
        &[&EbiInputType::Usize(Some(0), None, None)],
        &[&EbiInputType::Usize(Some(0), None, None)],
    ],
    input_names: &["LOG", "NUMBER_OF_FOLDS", "SEED", "RETURN_FOLD"],
    input_helps: &[
        "The event log.",
        "The number of folds.",
        "The random seed.",
        "The fold to be returned.",
    ],
    execute: |mut inputs, _| {
        let mut log = inputs.remove(0).to_type::<EventLog>()?;
        let number_of_folds = *inputs.remove(0).to_type::<usize>()?;
        let seed = *inputs.remove(0).to_type::<usize>()?;
        let return_fold = *inputs.remove(0).to_type::<usize>()?;

        if return_fold >= number_of_folds {
            return Err(anyhow!(
                "Fold {} was requested, but there are only {} folds. Please note that folds start counting at zero.",
                return_fold,
                number_of_folds
            ));
        }

        let number_of_folds: u32 = number_of_folds.try_into()?;
        let seed: u64 = seed.try_into()?;
        let return_fold: u32 = return_fold.try_into()?;

        log.split_into_folds(number_of_folds, seed, return_fold);
        Ok(EbiOutput::Object(EbiObject::EventLog(*log)))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::EventLog),
};
