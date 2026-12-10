use crate::{
    ebi_framework::{
        EbiCommand, EbiTrait, EbiTraitObject, {EbiInput, EbiInputType}, {EbiOutput, EbiOutputType},
    },
    ebi_traits::{
        EbiTraitEventLog, EbiTraitEventLogTraceAttributes, EbiTraitFiniteStochasticLanguage,
        EbiTraitStochasticDeterministicSemantics,
    },
    techniques::{
        AnalyseCompleteness, AnalyseDiversity, AnalyseEdgeDifference, AnalyseEntropy,
        AnalyseMedoid, AnalyseProbabilityQuery, CohortAnalysis,
    },
};
use ebi_objects::{
    anyhow::{anyhow, Context},
    ebi_arithmetic::{ConstFraction, Fraction, Zero},
    DirectlyFollowsGraph, EbiObject, EbiObjectType,
};

/// Analyse a stochastic language.
pub const EBI_ANALYSE: EbiCommand = EbiCommand::Group {
    name_short: "ana",
    name_long: Some("analyse"),
    explanation_short: "Analyse a stochastic language.",
    explanation_long: None,
    children: &[
        &EBI_ANALYSE_ALL,
        &EBI_ANALYSE_COHORT_ANALYSIS,
        &EBI_ANALYSE_COMPLETENESS,
        &EBI_ANALYSE_COVERAGE,
        &EBI_ANALYSE_DIRECTLY_FOLLOWS_EDGE_DIFFERENCE,
        &EBI_ANALYSE_DIRECTLY_FOLLOWS_EDGE_DIFFERENCE_NO_FREQUENCIES,
        &EBI_ANALYSE_ENTROPY,
        &EBI_ANALYSE_MEDOID,
        &EBI_ANALYSE_MINPROB,
        &EBI_ANALYSE_MODE,
        &EBI_ANALYSE_MOSTLIKELY,
        &EBI_ANALYSE_VARIETY,
    ],
};

/// Find all traces of a stochastic model.
pub const EBI_ANALYSE_ALL: EbiCommand = EbiCommand::Command {
    name_short: "all",
    name_long: Some("all-traces"),
    explanation_short: "Find all traces of a stochastic model.",
    explanation_long: Some(
        "List all traces of a stohastic model. Models containing loops and unbounded models are not supported and the computation will run forever.",
    ),
    cli_command: None,
    latex_link: None,
    exact_arithmetic: true,
    input_types: &[&[
        &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage),
        &EbiInputType::Trait(EbiTrait::StochasticDeterministicSemantics),
    ]],
    input_names: &["MODEL"],
    input_helps: &["Any object with deterministic stochastic semantics."],
    execute: |mut objects, _| {
        let object = objects.remove(0);
        let result = match object {
            EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(slang), _) => {
                slang.as_ref().to_finite_stochastic_language()
            }
            EbiInput::Trait(EbiTraitObject::StochasticDeterministicSemantics(semantics), _) => {
                semantics
                    .all_traces_with_minimum_probability(&Fraction::zero())
                    .with_context(|| "Could not analyse language.")?
            }
            _ => {
                return Err(anyhow!(
                    "Unsupported object {:?} provided.",
                    object.get_type()
                ));
            }
        };
        Ok(EbiOutput::Object(EbiObject::FiniteStochasticLanguage(
            result,
        )))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::FiniteStochasticLanguage),
};

/// Returns which trace attribute values correspond with the largest behavioural differences.
pub const EBI_ANALYSE_COHORT_ANALYSIS: EbiCommand = EbiCommand::Command {
    name_short: "ca",
    name_long: Some("cohort-analysis"),
    explanation_short: "Returns which trace attribute values correspond with the largest behavioural differences.",
    explanation_long: Some("Returns which trace attribute values correspond with the largest behavioural differences. Only categorical attributes are supported. A lower EMSC value indicates a larger difference."),
    latex_link: Some("\\cite{DBLP:conf/er/LeemansS0KSW20}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::EventLogTraceAttributes)],
        &[&EbiInputType::Usize(Some(0), None, Some(10))],
        &[&EbiInputType::Fraction(
            Some(ConstFraction::zero()),
            Some(ConstFraction::one()),
            Some(ConstFraction::of(1, 20)),
        )],
    ],
    input_names: &["LOG", "RNDSPL", "MINSIZ"],
    input_helps: &[
        "An event log with trace attributes.",
        "The size of cohorts may have an influence on the measured distances. To correct for this, these measures can be scaled by randomly generated cohorts of the same size. This parameter sets the number of such random splits. Set this to 0 to not perform this correction.",
        "The minimum number of traces per cohort, as a fraction of the total number of traces. In case the cohort (or its complement) contains fewer traces, it is left out.",
    ],
    execute: |mut inputs, _| {
        let log = inputs
            .remove(0)
            .to_type::<dyn EbiTraitEventLogTraceAttributes>()?;
        let number_of_random_shuffles = inputs.remove(0).to_type::<usize>()?;
        let minimum_cohort_size_fraction = inputs.remove(0).to_type::<Fraction>()?;
        let result =
            log.cohort_analysis(*number_of_random_shuffles, &minimum_cohort_size_fraction)?;
        Ok(EbiOutput::String(result.to_string()))
    },
    output_type: &EbiOutputType::String,
};

/// Estimate the completeness of an event log using species discovery.
pub const EBI_ANALYSE_COMPLETENESS: EbiCommand = EbiCommand::Command {
    name_short: "comp",
    name_long: Some("completeness"),
    explanation_short: "Estimate the completeness of an event log using species discovery.",
    explanation_long: None,
    cli_command: None,
    latex_link: Some("~\\cite{DBLP:conf/icpm/KabierskiRW23}"),
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Trait(EbiTrait::EventLog)]],
    input_names: &["LOG"],
    input_helps: &["An event log."],
    execute: |mut objects, _| {
        let log = objects.remove(0).to_type::<dyn EbiTraitEventLog>()?;

        let result = log.to_multiset().estimate_completeness();

        Ok(EbiOutput::Fraction(result))
    },
    output_type: &EbiOutputType::Fraction,
};

/// Find the most-likely traces that together cover a minimum probability.
pub const EBI_ANALYSE_COVERAGE: EbiCommand = EbiCommand::Command {
    name_short: "cov", 
    name_long: Some("coverage"), 
    explanation_short: "Find the most-likely traces that together cover a minimum probability.", 
    explanation_long: Some("Find the most-likely traces that together cover the given minimum probability.
Will return a finite stochastic language with the extracted traces.
The computation may not terminate if the model has non-decreasing livelocks, or if the model is unbounded and this unboundedness can be triggered using silent transitions, or if the model has livelocks."),
    cli_command: None,
    latex_link: None,
    exact_arithmetic: true,
    input_types: &[
        &[ &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage), &EbiInputType::Trait(EbiTrait::StochasticDeterministicSemantics) ],
        &[ &EbiInputType::Fraction(Some(ConstFraction::zero()), Some(ConstFraction::one()), None)]
    ],
    input_names: &[ "MODEL", "MINIMUM_COVERAGE"],
    input_helps: &[ "Any object with deterministic stochastic semantics.", "The minimum probability that a trace should have to be included."],
    execute: |mut objects, _| {
        let model = objects.remove(0);
        let coverage = objects.remove(0).to_type::<Fraction>()?;

        let result = match model {
            EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(slang), _) => {
                slang.likeliest_traces_that_cover(&coverage).context("Analysing language.")?
            },
            EbiInput::Trait(EbiTraitObject::StochasticDeterministicSemantics(semantics), _) => {
                semantics.likeliest_traces_that_cover(&coverage).context("Analysing language.")?
            },
            _ => return Err(anyhow!("Unsupported object {:?} provided.", model.get_type()))
        };
        Ok(EbiOutput::Object(EbiObject::FiniteStochasticLanguage(result)))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::FiniteStochasticLanguage)
};

/// The number of edges that differ between two directly follows graphs.
pub const EBI_ANALYSE_DIRECTLY_FOLLOWS_EDGE_DIFFERENCE: EbiCommand = EbiCommand::Command {
    name_short: "dfgedi",
    name_long: Some("directly-follows-edge-difference"),
    explanation_short: "The number of edges that differ between two directly follows graphs.",
    explanation_long: None,
    cli_command: None,
    latex_link: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Object(EbiObjectType::DirectlyFollowsGraph)],
        &[&EbiInputType::Object(EbiObjectType::DirectlyFollowsGraph)],
    ],
    input_names: &["DFG_1", "DFG_2"],
    input_helps: &["A directly follows graph.", "A directly follows graph."],
    execute: |mut objects, _| {
        let mut dfg1 = objects.remove(0).to_type::<DirectlyFollowsGraph>()?;
        let mut dfg2 = objects.remove(0).to_type::<DirectlyFollowsGraph>()?;

        let difference = dfg1.edge_difference(&mut dfg2);

        Ok(EbiOutput::Fraction(difference))
    },
    output_type: &EbiOutputType::Fraction,
};

/// The number of edges that differ between two directly follows graphs, ignoring frequencies.
pub const EBI_ANALYSE_DIRECTLY_FOLLOWS_EDGE_DIFFERENCE_NO_FREQUENCIES: EbiCommand =
    EbiCommand::Command {
        name_short: "dfgedi-nf",
        name_long: Some("directly-follows-edge-difference-no-frequencies"),
        explanation_short: "The number of edges that differ between two directly follows graphs, ignoring frequencies.",
        explanation_long: None,
        cli_command: None,
        latex_link: None,
        exact_arithmetic: true,
        input_types: &[
            &[&EbiInputType::Object(EbiObjectType::DirectlyFollowsGraph)],
            &[&EbiInputType::Object(EbiObjectType::DirectlyFollowsGraph)],
        ],
        input_names: &["DFG_1", "DFG_2"],
        input_helps: &["A directly follows graph.", "A directly follows graph."],
        execute: |mut objects, _| {
            let mut dfg1 = objects.remove(0).to_type::<DirectlyFollowsGraph>()?;
            let mut dfg2 = objects.remove(0).to_type::<DirectlyFollowsGraph>()?;

            let difference = dfg1.edge_difference_no_freq(&mut dfg2);

            Ok(EbiOutput::Fraction(difference))
        },
        output_type: &EbiOutputType::Fraction,
    };

/// Computes the entropy of the object.
pub const EBI_ANALYSE_ENTROPY: EbiCommand = EbiCommand::Command {
    name_short: "en",
    name_long: Some("entropy"),
    explanation_short: "Computes the entropy of the object.",
    explanation_long: Some("Computes the entropy $H$ of the object. That is, the average number of bits that is required to encode a randomly drawn trace, given the object."),
    latex_link: Some("For a finite stochastic language $L$ the entropy is:
    $$ H = - \\sum_{t \\in L} L(t) \\log_2 L(t) $$
    For a stochastic deterministic finite automaton $(S, \\Sigma, \\delta, p, s_0)$ with 
    $S$ a set of states, 
    $\\Sigma$ an alphabet of activities, 
    $\\delta \\colon S \\times \\Sigma \\rightarrow S$ a transition function,
    $p \\colon S \\times \\Sigma \\rightarrow [0, 1]$ a transition probability function, and 
    $s_0 \\in S$ the initial state, the computation is more involved.
    First of all, for each state $s$ a factor $c_s$ is computed that indicates the average number of times the state is visited, or 0 if $s$ is part of a livelock.
    Then, the entropy is:
    $$ H = -\\sum_{\\delta(s, a)} c_s p(s, a) \\log_2 p(s, a) - \\sum_{s \\in \\Sigma} c_s \\lambda_s \\log_2 \\lambda_s $$
    with the convention that $0 \\log_2 0 = 0$, and $\\lambda_s = 1 - \\sum_{\\delta(s, a)} p(s, a)$~\\cite{DBLP:journals/is/LeemansP23}."),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[
            &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage),
            &EbiInputType::Object(EbiObjectType::StochasticDeterministicFiniteAutomaton)
        ]
    ],
    input_names: &["STOCH"],
    input_helps: &["The object"],
    execute: |mut objects, _| {
        let result = match objects.remove(0) {
            EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(slang), _) =>
                slang.entropy()?,
            EbiInput::Object(EbiObject::StochasticDeterministicFiniteAutomaton(sdfa), _) =>
                sdfa.entropy()?,
            object => return Err(anyhow!("Unsupported object {:?} provided.", object.get_type()))
        };
        Ok(EbiOutput::LogPolynomial(result))
    },
    output_type: &EbiOutputType::LogPolynomial,
};

/// Find all traces that have a given minimum probability.
pub const EBI_ANALYSE_MINPROB: EbiCommand = EbiCommand::Command {
    name_short: "minprob", 
    name_long: Some("minimum-probability-traces"), 
    explanation_short: "Find all traces that have a given minimum probability.", 
    explanation_long: Some("Find all traces that have a given minimum probability.
Will return a finite stochastic language with the extracted traces.
Will return an error if there are no such traces.
The computation may not terminate if the model is unbounded and this unboundedness can be triggered using silent transitions."),
    cli_command: None,
    latex_link: None,
    exact_arithmetic: true,
    input_types: &[
        &[ &EbiInputType::Trait(EbiTrait::StochasticDeterministicSemantics) ],
        &[ &EbiInputType::Fraction(Some(ConstFraction::zero()), Some(ConstFraction::one()), None)]
    ],
    input_names: &[ "MODEL", "MINIMUM_PROBABILITY"],
    input_helps: &[ "Any object with deterministic stochastic semantics.", "The minimum probability that a trace should have to be included."],
    execute: |mut objects, _| {
        let semantics = objects.remove(0).to_type::<EbiTraitStochasticDeterministicSemantics>()?;
        let at_least = objects.remove(0).to_type::<Fraction>()?;
        let result = semantics.all_traces_with_minimum_probability(&at_least)?;
        Ok(EbiOutput::Object(EbiObject::FiniteStochasticLanguage(result)))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::FiniteStochasticLanguage)
};

/// Find the traces with the highest probabilities.
pub const EBI_ANALYSE_MOSTLIKELY: EbiCommand = EbiCommand::Command {
    name_short: "mostlikely", 
    name_long: Some("most-likely-traces"), 
    explanation_short: "Find the traces with the highest probabilities.", 
    explanation_long: Some("Find the given number of traces with the highest probabilities.
If there are more than one trace with the same probability, an arbitrary choice is made which one to return.
The computation may run forever if the model is unbounded.
Computation is more efficient for an object with a finite stochastic language."),
    cli_command: None,
    latex_link: None,
    exact_arithmetic: true,
    input_types: &[
        &[ &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage), &EbiInputType::Trait(EbiTrait::StochasticDeterministicSemantics)],
        &[ &EbiInputType::Usize(Some(1), None, None)]
    ],
    input_names: &[ "MODEL", "NUMBER_OF_TRACES"],
    input_helps: &[ "Any object with deterministic stochastic semantics.", "The number of traces that should be extracted."],
    execute: |mut objects, _| {
        let object = objects.remove(0);
        let number_of_traces = objects.remove(0).to_type::<usize>()?;
        let result = match object {
            EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(slang), _) => {
                slang.most_likely_traces(&number_of_traces).context("Analysing language.")?
            },
            EbiInput::Trait(EbiTraitObject::StochasticDeterministicSemantics(semantics), _) => {
                semantics.most_likely_traces(&number_of_traces).context("Analysing language.")?
            },
            _ => return Err(anyhow!("Unsupported object {:?} provided.", object.get_type()))
        };
        Ok(EbiOutput::Object(EbiObject::FiniteStochasticLanguage(result)))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::FiniteStochasticLanguage)
};

/// Find the traces with the least distance to the other traces.
pub const EBI_ANALYSE_MEDOID: EbiCommand = EbiCommand::Command {
    name_short: "med", 
    name_long: Some("medoid"),
    explanation_short: "Find the traces with the least distance to the other traces.", 
    explanation_long: Some("Find the traces with the lowest average normalised Levenshtein distance to the other traces.
If there are more than one such trace, an arbitrary one is returned."), 
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[ &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage)],
        &[ &EbiInputType::Usize(Some(1), None, Some(1))],
    ],
    input_names: &[ "SLANG", "NUMBER_OF_TRACES"],
    input_helps: &[ "Any object with a finite stochastic language.", "The number of traces that should be extracted."],
    execute: |mut objects, _| {
        let slang = objects.remove(0).to_type::<dyn EbiTraitFiniteStochasticLanguage>()?;
        let number_of_traces = objects.remove(0).to_type::<usize>()?;
        let result = slang.medoid(*number_of_traces)?;
        Ok(EbiOutput::Object(EbiObject::FiniteLanguage(result)))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::FiniteLanguage)
};

/// Find a trace with the highest probability in a stochastic model.
pub const EBI_ANALYSE_MODE: EbiCommand = EbiCommand::Command {
    name_short: "mode", 
    name_long: None,
    explanation_short: "Find a trace with the highest probability in a stochastic model.", 
    explanation_long: Some("Find the trace with the highest probability.
If there is more than one trace with the highest probability, an arbitrary choice is made which one to return.
The computation may run forever if the model is unbounded.
Equivalent to `Ebi evaluate mostlikely 1`.
Computation is more efficient for a model with a finite stochastic language."),
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[ &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage), &EbiInputType::Trait(EbiTrait::StochasticDeterministicSemantics)],
    ],
    input_names: &[ "MODEL" ],
    input_helps: &[ "Any object with deterministic stochastic semantics." ],
    execute: |mut objects, _| {
        let number_of_traces = 1;
        let result = match objects.remove(0) {
            EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(slang), _) => {
                slang.most_likely_traces(&number_of_traces).context("Analysing language.")?
            },
            EbiInput::Trait(EbiTraitObject::StochasticDeterministicSemantics(semantics), _) => {
                semantics.most_likely_traces(&number_of_traces).context("Analysing language.")?
            },
            object => return Err(anyhow!("Unsupported object {:?} provided.", object.get_type()))
        };
        Ok(EbiOutput::Object(EbiObject::FiniteStochasticLanguage(result)))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::FiniteStochasticLanguage)
};

/// Compute the diversity of a stochastic language. That is, the average distance between two arbitrary traces in the language.
pub const EBI_ANALYSE_VARIETY: EbiCommand = EbiCommand::Command {
    name_short: "div",
    name_long: Some("diversity"),
    explanation_short: "Compute the diversity of a stochastic language. That is, the average distance between two arbitrary traces in the language.",
    explanation_long: None,
    cli_command: None,
    latex_link: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage)]],
    input_names: &["SLANG"],
    input_helps: &["An event log."],
    execute: |mut objects, _| {
        let log = objects
            .remove(0)
            .to_type::<dyn EbiTraitFiniteStochasticLanguage>()?;

        let result = log.rao_stirling_diversity();

        Ok(EbiOutput::Fraction(result))
    },
    output_type: &EbiOutputType::Fraction,
};
