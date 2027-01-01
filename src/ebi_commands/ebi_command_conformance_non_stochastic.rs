use crate::{
    ebi_framework::{
        EbiCommand, EbiInput, EbiInputType, EbiOutput, EbiOutputType, EbiTrait, EbiTraitObject,
    },
    ebi_traits::{
        EbiTraitEventLogEventAttributes, EbiTraitFiniteLanguage, EbiTraitFiniteStochasticLanguage,
        EbiTraitSemantics,
    },
    helpers::ValidateAlignments,
    techniques::{
        conformance_non_stochastic_align::AlignmentAlgorithm, ConformanceNonStochasticAlign,
        ConformanceNonStochasticEscapingEdgesPrecision, ConformanceNonStochasticFitness,
        ConformanceNonStochasticFittingTraces,
    },
    EbiInputTypeEnumDefault,
};
use ebi_objects::{
    anyhow::{anyhow, Context},
    EbiObject, EbiObjectType, HasActivityKey, StochasticLanguageOfAlignments, TranslateActivityKey,
};
use strum::VariantNames;

/// Analyse a language without considering its stochastic perspective.
pub const EBI_CONFORMANCE_NON_STOCHASTIC: EbiCommand = EbiCommand::Group {
    name_short: "confns",
    name_long: Some("conformance-non-stochastic"),
    explanation_short: "Compute conformance without considering a stochastic perspective.",
    explanation_long: None,
    children: &[
        &EBI_CONFORMANCE_NON_STOCHASTIC_ALIGNMENTS,
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &EBI_CONFORMANCE_NON_STOCHASTIC_FITTING_TRACES,
        &EBI_CONFORMANCE_NON_STOCHASTIC_LOG_ALIGNMENTS,
        &EBI_CONFORMANCE_NON_STOCHASTIC_SET_ALIGNMENTS,
        &EBI_CONFORMANCE_NON_STOCHASTIC_TRACE_FITNESS,
    ],
};

/// Compute alignments.
pub const EBI_CONFORMANCE_NON_STOCHASTIC_ALIGNMENTS: EbiCommand = EbiCommand::Command {
    name_short: "ali",
    name_long: Some("alignments"),
    explanation_short: "Compute alignments.",
    explanation_long: Some(
        "Compute alignments.\nThe model must be able to terminate (that is, reach a deadlock state) and its number of states must be bounded.",
    ),
    latex_link: Some(
        "If the model is a process tree that is free of duplicated activity labels, alignments will be computed using~\\cite{DBLP:conf/icpm/SchwanenPA24}.
        Otherwise, alignments are computed according to the method described by Adriansyah~\\cite{DBLP:conf/edoc/AdriansyahDA11}.
        This choice can be overridden using the ALGO parameter.

        Every deadlock is considered to be an accepting state (or final marking).
        For Petri nets, this may lead to different outcomes compared to other alignment computing tools, where an explicit final marking must be given.
        For sound workflow nets, process trees and automata, Ebi yields however equivalent alignments.

        By default, all traces are computed concurrently on all CPU cores. 
        If this requires too much RAM, please consider applying some speed tricks~\\ref{speedtrick:multithreaded} in Section~\\ref{sec:speedtricks} to reduce the number of CPU cores utilised.",
    ),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage)],
        &[&EbiInputType::Object(EbiObjectType::ProcessTree), &EbiInputType::Trait(EbiTrait::Semantics)],
        &[&EbiInputTypeEnumDefault!(AlignmentAlgorithm, AlignmentAlgorithm::Auto)]
    ],
    input_names: &["SLANG", "MODEL", "ALGO"],
    input_helps: &["The finite stochastic language.", "The model.", "The algorithm to be applied."],
    execute: |mut objects, _| {
        let log = objects
            .remove(0)
            .to_type::<dyn EbiTraitFiniteStochasticLanguage>()?;
        let model = objects.remove(0);
        let algorithm = objects.remove(0).to_type::<AlignmentAlgorithm>()?;

        Ok(EbiOutput::Object(
            EbiObject::StochasticLanguageOfAlignments(algorithm.execute(log.as_ref(), model)?),
        ))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::StochasticLanguageOfAlignments),
};

/// Computes the alignment-based escaping-edges-precision of an alignment and a model.
pub const EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION: EbiCommand =
    EbiCommand::Command {
        name_short: "eep",
        name_long: Some("escaping-edges-precision"),
        explanation_short: "Computes the alignment-based escaping-edges-precision of an alignment and a model.",
        explanation_long: Some(
            "Computes a prefix automaton of the alignments, where the states represent model states that have been visited by the alignments. The states are weighed by the probability of traces visiting them. The precision is then the sum of the number of taken edges out of each state multiplied by the weight of the state, divided by the sum of the number of outgoing edges multiplied by the weight of the states.",
        ),
        latex_link: Some(
            "Compute escaping-edges precision using the method of Adriansyah and Munoz-Gama~\\cite{DBLP:conf/bpm/AdriansyahMCDA12}",
        ),
        cli_command: None,
        exact_arithmetic: true,
        input_types: &[
            &[
                &EbiInputType::Object(EbiObjectType::StochasticLanguageOfAlignments),
                &EbiInputType::Trait(EbiTrait::FiniteStochasticLanguage)
            ],
            &[&EbiInputType::Trait(EbiTrait::Semantics)],
        ],
        input_names: &["SALI", "MODEL"],
        input_helps: &[
            "A finite stochastic language (log) or stochastic language of alignments.",
            "The model from which the alignments were computed.",
        ],
        execute: |mut inputs, _| {
            let sali_or_slang = inputs.remove(0);
            let mut model = inputs.remove(0).to_type::<EbiTraitSemantics>()?;

            //obtain alignments
            let sali = match sali_or_slang{
                EbiInput::Trait(EbiTraitObject::FiniteStochasticLanguage(slang), _) => {
                    model.align_stochastic_language(slang.as_ref()).with_context(|| anyhow!("Computing alignments."))?
                },
                EbiInput::Object(EbiObject::StochasticLanguageOfAlignments(mut sali), _) => {
                    model.translate_using_activity_key(sali.activity_key_mut());
                    model.validate_stochastic_alignments(&sali).with_context(|| anyhow!("Validate that the alignments belong to this net."))?;
                    sali
                },
                _ => return Err(anyhow!("Unrecognised input."))
            };

            Ok(EbiOutput::Fraction(
                model
                    .escaping_edges_precision(sali)
                    .with_context(|| "Computing escaping-edges precision.")?,
            ))
        },
        output_type: &EbiOutputType::Fraction,
    };

/// Compute the fraction of fitting traces in a stochastic language of alignments.
pub const EBI_CONFORMANCE_NON_STOCHASTIC_FITTING_TRACES: EbiCommand = EbiCommand::Command {
    name_short: "fitt",
    name_long: Some("fitting-traces"),
    explanation_short: "Compute the fraction of fitting traces in a stochastic language of alignments.",
    explanation_long: Some(
        "Compute the fraction of fitting traces in a stochastic language of alignments: the fraction of traces that have only synchronous and silent moves.",
    ),
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Object(
        EbiObjectType::StochasticLanguageOfAlignments,
    )]],
    input_names: &["SALI"],
    input_helps: &["The stochastic language of alignments."],
    execute: |mut objects, _| {
        let alignments = objects
            .remove(0)
            .to_type::<StochasticLanguageOfAlignments>()?;

        Ok(EbiOutput::Fraction(alignments.fitting_traces()))
    },
    output_type: &EbiOutputType::Fraction,
};

/// Compute alignments.
pub const EBI_CONFORMANCE_NON_STOCHASTIC_LOG_ALIGNMENTS: EbiCommand = EbiCommand::Command {
    name_short: "lali",
    name_long: Some("log-alignments"),
    explanation_short: "Compute alignments as a log.",
    explanation_long: Some(
        "Compute log-alignments (that is, the output is a log).\nThe model must be able to terminate (that is, reach a deadlock state) and its number of states must be bounded.",
    ),
    latex_link: Some(
        "If the model is a process tree that is free of duplicated activity labels, alignments will be computed using~\\cite{DBLP:conf/icpm/SchwanenPA24}.
        Otherwise, alignments are computed according to the method described by Adriansyah~\\cite{DBLP:conf/edoc/AdriansyahDA11}.

        Every deadlock is considered to be an accepting state (or final marking).
        For Petri nets, this may lead to different outcomes compared to other alignment computing tools, where an explicit final marking must be given.
        For sound workflow nets, process trees and automata, Ebi yields however equivalent alignments.

        By default, all traces are computed concurrently on all CPU cores. 
        If this requires too much RAM, please consider applying some speed tricks~\\ref{speedtrick:multithreaded} in Section~\\ref{sec:speedtricks} to reduce the number of CPU cores utilised.",
    ),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::EventLogEventAttributes)],
        &[&EbiInputType::Trait(EbiTrait::Semantics)],
    ],
    input_names: &["LOG", "MODEL"],
    input_helps: &["The event log.", "The model."],
    execute: |mut objects, _| {
        let mut log = objects.remove(0).to_type::<dyn EbiTraitEventLogEventAttributes>()?;
        let mut model = objects.remove(0).to_type::<EbiTraitSemantics>()?;

        model.translate_using_activity_key(log.activity_key_mut());

        let result = model.align_log_event_attributes(log.as_ref())?;

        Ok(EbiOutput::Object(EbiObject::LogOfAlignments(result)))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::LogOfAlignments),
};

/// Compute alignments as a set.
pub const EBI_CONFORMANCE_NON_STOCHASTIC_SET_ALIGNMENTS: EbiCommand = EbiCommand::Command {
    name_short: "setali",
    name_long: Some("set-alignments"),
    explanation_short: "Compute alignments as a set.",
    explanation_long: Some(
        "Compute a non-weighted set of alignments.\nThe model must be able to terminate and its states must be bounded. The search performed is not optimised. For Petri nets, the ProM implementation may be more efficient.",
    ),
    latex_link: Some(
        "Alignments according to the method described by Adriansyah~\\cite{DBLP:conf/edoc/AdriansyahDA11}. By default, all traces are computed concurrently on all CPU cores. If this requires too much RAM, please see speed trick~\\ref{speedtrick:multithreaded} in Section~\\ref{sec:speedtricks} for how to reduce the number of CPU cores utilised.",
    ),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::FiniteLanguage)],
        &[&EbiInputType::Trait(EbiTrait::Semantics)],
    ],
    input_names: &["LANG", "MODEL"],
    input_helps: &["The finite language.", "The model."],
    execute: |mut objects, _| {
        let mut log = objects.remove(0).to_type::<dyn EbiTraitFiniteLanguage>()?;
        let mut model = objects.remove(0).to_type::<EbiTraitSemantics>()?;

        model.translate_using_activity_key(log.activity_key_mut());

        let result = model.align_language(log.as_ref())?;

        Ok(EbiOutput::Object(EbiObject::LanguageOfAlignments(result)))
    },
    output_type: &EbiOutputType::ObjectType(EbiObjectType::LanguageOfAlignments),
};

/// Compute the trace-fitness of a stochastic language of alignments.
pub const EBI_CONFORMANCE_NON_STOCHASTIC_TRACE_FITNESS: EbiCommand = EbiCommand::Command {
    name_short: "tfit",
    name_long: Some("trace-fitness"),
    explanation_short: "Compute the trace-fitness of a stochastic language of alignments.",
    explanation_long: Some(
        "Compute the trace-fitness of a stochastic language of alignments: the number of synchronous moves divided by the total number of moves, both without silent moves.",
    ),
    latex_link: None,
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::Object(
        EbiObjectType::StochasticLanguageOfAlignments,
    )]],
    input_names: &["SALI"],
    input_helps: &["The stochastic language of alignments."],
    execute: |mut objects, _| {
        let alignments = objects
            .remove(0)
            .to_type::<StochasticLanguageOfAlignments>()?;

        Ok(EbiOutput::Fraction(alignments.trace_fitness()))
    },
    output_type: &EbiOutputType::Fraction,
};
