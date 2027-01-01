#![allow(
    clippy::needless_range_loop,
    clippy::doc_lazy_continuation,
    clippy::doc_overindented_list_items,
    clippy::type_complexity
)]
#![deny(rustdoc::broken_intra_doc_links)]
#![deny(rustdoc::private_intra_doc_links)]
#![deny(rustdoc::invalid_html_tags)]
#![deny(rustdoc::bare_urls)]
// #![warn(missing_docs)]
#![cfg_attr(not(doctest), doc = include_str!("../README.md"))]

//! ## Sister crates
//!
//! Ebi has several sister crates:
//! 1. The crate [Ebi](https://docs.rs/ebi/latest/ebi/) contains the framework, surfaces (CLI and libraries for other languages), traits, documentation and manual.
//! 1. The crate [Ebi_objects](https://docs.rs/ebi_objects/latest/ebi_objects/) contains the logs, models and other object structs, as well as conversions between them.
//! 1. The crate [Ebi_bpmn](https://docs.rs/ebi_bpmn/latest/ebi_bpmn/) takes care of BPMN models.
//! 1. The crate [Ebi_arithmetic](https://docs.rs/ebi_arithmetic/latest/ebi_arithmetic/) contains exact and approximate arithmetic machinery.
//! 1. The crate [Ebi_activity_key](https://docs.rs/ebi_activity_key/latest/ebi_activity_key/) contains a string-deduplication abstraction.
//! 1. The crate [Ebi_optimisation](https://docs.rs/ebi_optimisation/latest/ebi_optimisation/) contains optimisation routines.
//! 1. The crate [Ebi_derive](https://docs.rs/ebi_derive/latest/ebi_derive/) contains derivation macros.
//!
//! # Feature flags
#![doc = document_features::document_features!()]

/// A command makes a technique available to the Ebi framework.
/// This module contains the command hierarchy.
///
/// Implementations of algorithms can be found in the [crate::techniques] module.
///
/// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
pub mod ebi_commands {
    /// Analyse a stochastic language.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_analyse;

    /// Analyse a language without considering its stochastic perspective.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_analyse_non_stochastic;

    /// Compute associations between a process and other aspects.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_association;

    /// Check the conformance of two stochastic languages.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_conformance;

    /// Compute conformance without considering a stochastic perspective.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_conformance_non_stochastic;

    /// Convert an object into something else.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_convert;

    /// Discover a stochastic process model.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_discover;

    /// Discover a non-stochastic process model.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_discover_non_stochastic;

    /// Filter an object.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_filter;

    /// Show information about an object.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_info;

    /// Print things on Ebi.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_itself;

    /// Compute the probability of a trace or specification on the model.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_probability;

    /// Reduce a process model language-equivalently.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_reduce;

    /// Draw traces randomly from a model or an event log.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_sample;

    /// Test a hypothesis.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_test;

    /// Attempt to parse any file supported by Ebi.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_validate;

    /// Visualse an object.
    ///
    /// If you're looking for a way to call algorithms from Rust, check [crate::techniques].
    pub mod ebi_command_visualise;
}

/// A file handler is an importer and exporter for a particular file format.
/// In Ebi, a file handler defines how a file type is to be handled,
/// as which objects and traits it can be imported,
/// and which objects can be exported to it.
///
/// For documentation on file handlers, please refer to the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub mod ebi_file_handlers {
    mod business_process_model_and_notation;
    mod compressed_event_log;
    mod deterministic_finite_automaton;
    mod directly_follows_graph;
    mod directly_follows_model;
    mod event_log_csv;
    mod event_log_ocel;
    mod event_log_python;
    mod event_log_xes;
    mod executions;
    mod finite_language;
    mod finite_stochastic_language;
    mod finite_stochastic_partially_ordered_language;
    mod labelled_petri_net;
    mod language_of_alignments;
    mod log_of_alignments;
    mod lola_net;
    mod nondeterministic_finite_automaton;
    mod partially_ordered_workflow_language;
    mod petri_net_markup_language;
    mod portable_document_format;
    mod portable_network_graphics;
    mod process_tree;
    mod process_tree_markup_language;
    mod scalable_vector_graphics;
    mod stochastic_business_process_model_and_notation;
    mod stochastic_deterministic_finite_automaton;
    mod stochastic_directly_follows_model;
    mod stochastic_labelled_petri_net;
    mod stochastic_language_of_alignments;
    mod stochastic_nondeterministic_finite_automaton;
    mod stochastic_process_tree;

    pub use business_process_model_and_notation::EBI_BUSINESS_PROCESS_MODEL_AND_NOTATION;
    pub use compressed_event_log::EBI_COMPRESSED_EVENT_LOG;
    pub use deterministic_finite_automaton::EBI_DETERMINISTIC_FINITE_AUTOMATON;
    pub use directly_follows_graph::EBI_DIRECTLY_FOLLOWS_GRAPH;
    pub use directly_follows_model::EBI_DIRECTLY_FOLLOWS_MODEL;
    pub use event_log_csv::EBI_EVENT_LOG_CSV;
    pub use event_log_ocel::EBI_EVENT_LOG_OCEL;
    pub use event_log_python::EBI_EVENT_LOG_PYTHON;
    pub use event_log_xes::EBI_EVENT_LOG_XES;
    pub use executions::EBI_EXECUTIONS;
    pub use finite_language::EBI_FINITE_LANGUAGE;
    pub use finite_stochastic_language::EBI_FINITE_STOCHASTIC_LANGUAGE;
    pub use finite_stochastic_partially_ordered_language::EBI_FINITE_STOCHASTIC_PARTIALLY_ORDERED_LANGUAGE;
    pub use labelled_petri_net::EBI_LABELLED_PETRI_NET;
    pub use language_of_alignments::EBI_LANGUAGE_OF_ALIGNMENTS;
    pub use log_of_alignments::EBI_LOG_OF_ALIGNMENTS;
    pub use lola_net::EBI_LOLA_NET;
    pub use nondeterministic_finite_automaton::EBI_NONDETERMINISTIC_FINITE_AUTOMATON;
    pub use partially_ordered_workflow_language::EBI_PARTIALLY_ORDERED_WORKFLOW_LANGUAGE;
    pub use petri_net_markup_language::EBI_PETRI_NET_MARKUP_LANGUAGE;
    pub use portable_document_format::EBI_PORTABLE_DOCUMENT_FORMAT;
    pub use portable_network_graphics::EBI_PORTABLE_NETWORK_GRAPHICS;
    pub use process_tree::EBI_PROCESS_TREE;
    pub use process_tree_markup_language::EBI_PROCESS_TREE_MARKUP_LANGUAGE;
    pub use scalable_vector_graphics::EBI_SCALABLE_VECTOR_GRAPHICS;
    pub use stochastic_business_process_model_and_notation::EBI_STOCHASTIC_BUSINESS_PROCESS_MODEL_AND_NOTATION;
    pub use stochastic_deterministic_finite_automaton::EBI_STOCHASTIC_DETERMINISTIC_FINITE_AUTOMATON;
    pub use stochastic_directly_follows_model::EBI_STOCHASTIC_DIRECTLY_FOLLOWS_MODEL;
    pub use stochastic_labelled_petri_net::EBI_STOCHASTIC_LABELLED_PETRI_NET;
    pub use stochastic_language_of_alignments::EBI_STOCHASTIC_LANGUAGE_OF_ALIGNMENTS;
    pub use stochastic_nondeterministic_finite_automaton::EBI_STOCHASTIC_NONDETERMINISTIC_FINITE_AUTOMATON;
    pub use stochastic_process_tree::EBI_STOCHASTIC_PROCESS_TREE;
}

/// The framework module contains the Ebi framework.
pub mod ebi_framework {
    mod displayable;
    mod ebi_command;
    mod ebi_file_handler;
    pub(crate) mod ebi_importer_parameters;
    pub(crate) mod ebi_input;
    mod ebi_object_type;
    mod ebi_output;
    mod ebi_trait;
    mod ebi_trait_object;
    pub(crate) mod manual;

    /// Importer methods for objects, used in [EbiFileHandler]s.
    pub mod object_importers;

    /// Importer methods for traits, used in [EbiFileHandler]s.
    pub mod trait_importers;
    mod validate;

    pub use displayable::Displayable;
    pub use ebi_command::{EbiCommand, EBI_COMMANDS};
    pub use ebi_file_handler::{
        list_of_file_handlers::EbiFileHandlers, EbiFileHandler, EBI_FILE_HANDLERS,
    };
    pub use ebi_importer_parameters::extract_parameter_values;
    pub use ebi_input::{
        list_of_list_of_types::EbiInputTypess, list_of_types::EbiInputTypes,
        try_read_as_any_object, try_read_as_any_object_default, EbiInput, EbiInputSource,
        EbiInputType, EbiObjectImporter, EbiObjectImporterFallible, EbiTraitImporter,
        FallibleImporterError,
    };
    pub use ebi_object_type::EbiObjectTypeHelper;
    pub use ebi_output::{EbiExporter, EbiObjectExporter, EbiOutput, EbiOutputType};
    pub use ebi_trait::{EbiTrait, FromEbiTraitObject};
    pub use ebi_trait_object::EbiTraitObject;
    pub use validate::Validate;
}

/// An Ebi trait is a contract or interface on objects.
/// A trait allows to call methods on the object without knowing what object it is, thereby providing an abstraction.
/// For documentation on Ebi traits and mathematical definitions, please refer to the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub mod ebi_traits {
    mod ebi_trait_activities;
    mod ebi_trait_bounded_semantics;
    mod ebi_trait_event_log;
    mod ebi_trait_event_log_event_attributes;
    mod ebi_trait_event_log_trace_attributes;
    mod ebi_trait_finite_language;
    mod ebi_trait_finite_stochastic_language;
    mod ebi_trait_graphable;
    mod ebi_trait_queriable_stochastic_language;
    mod ebi_trait_semantics;
    mod ebi_trait_stochastic_deterministic_semantics;
    mod ebi_trait_stochastic_partially_ordered_semantics;
    mod ebi_trait_stochastic_semantics;

    pub use ebi_trait_activities::EbiTraitActivities;
    pub use ebi_trait_bounded_semantics::EbiTraitBoundedSemantics;
    pub use ebi_trait_event_log::EbiTraitEventLog;
    pub use ebi_trait_event_log_event_attributes::EbiTraitEventLogEventAttributes;
    pub use ebi_trait_event_log_trace_attributes::EbiTraitEventLogTraceAttributes;
    pub use ebi_trait_finite_language::EbiTraitFiniteLanguage;
    pub use ebi_trait_finite_stochastic_language::EbiTraitFiniteStochasticLanguage;
    pub use ebi_trait_graphable::EbiTraitGraphable;
    pub use ebi_trait_queriable_stochastic_language::EbiTraitQueriableStochasticLanguage;
    pub use ebi_trait_semantics::EbiTraitSemantics;
    pub use ebi_trait_stochastic_deterministic_semantics::EbiTraitStochasticDeterministicSemantics;
    pub use ebi_trait_stochastic_partially_ordered_semantics::EbiTraitStochasticPartiallyOrderedSemantics;
    pub use ebi_trait_stochastic_semantics::EbiTraitStochasticSemantics;
}

/// Contains algorithms and helper code for operations that are not directly commands.
pub mod helpers {
    mod average;
    mod components;
    mod correlation;
    mod directly_follows_graph_abstractor;
    mod distances;
    mod fixed_denominator_fraction;
    mod fixed_denominator_fraction_enum;
    mod fixed_denominator_fraction_exact;
    mod fixed_denominator_fraction_f64;
    mod levenshtein;
    mod markov_model;
    mod multiply_weights;
    mod partially_ordered_trace_distance;
    mod stochastic_markovian_abstraction;
    mod validate_alignment;
    mod weighted_distances_matrix;
    mod weighted_triangular_distance_matrix;

    pub use average::{Average, MatchedDistances};
    pub use components::Components;
    pub use correlation::Correlation;
    pub use directly_follows_graph_abstractor::DirectlyFollowsAbstractor;
    pub use distances::{TriangularDistanceMatrix, WeightedDistances};
    pub use fixed_denominator_fraction::FixedDenominatorFraction;
    pub use fixed_denominator_fraction_enum::FixedDenominatorFractionEnum;
    pub use fixed_denominator_fraction_exact::FixedDenominatorFractionExact;
    pub use fixed_denominator_fraction_f64::FixedDenominatorFractionF64;
    pub use levenshtein::Levenshtein;
    pub use markov_model::MarkovModel;
    pub use multiply_weights::MultiplyWeights;
    pub use partially_ordered_trace_distance::TraceDistancePartiallyOrdered;
    pub use stochastic_markovian_abstraction::{
        build_embedded_snfa, AbstractStochasticMarkovian, StochasticMarkovianAbstraction,
    };
    pub use validate_alignment::ValidateAlignments;
    pub use weighted_distances_matrix::WeightedDistanceMatrix;
    pub use weighted_triangular_distance_matrix::WeightedTriangularDistanceMatrix;
}

/// Semantics provide meaning and interpretation to behaviour.
/// This module contains code that defines the behaviour of objects, if that is not included in the [ebi_objects] crate.
pub mod semantics {
    mod bounded_semantics;
    mod follower_semantics;
    mod stochastic_deterministic_semantics;
    mod stochastic_partially_ordered_semantics;
    mod stochastic_semantics;
    mod unbounded_semantics;

    pub use bounded_semantics::BoundedSemantics;
    pub use follower_semantics::FollowerSemantics;
    pub use stochastic_deterministic_semantics::{
        pmarking::PMarking, StochasticDeterministicSemantics,
    };
    pub use stochastic_partially_ordered_semantics::StochasticPartiallyOrderedSemantics;
    pub use stochastic_semantics::StochasticSemantics;
    pub use unbounded_semantics::UnboundedSemantics;
}

/// Ebi can be used through a surface, such as as a Python or Javascript library.
/// In this module, these surfaces are provided.
pub(crate) mod surfaces {

    /// Machinery to generate, test and execute Ebi commands from Javascript.
    pub mod javascript {
        #[cfg(feature = "javascript")]
        pub mod javascript_autogen;
        #[cfg(feature = "surface_generation")]
        pub mod javascript_generator_html;
        #[cfg(feature = "surface_generation")]
        pub mod javascript_generator_rust;
        #[cfg(feature = "test_generation")]
        pub mod javascript_generator_tests;
        pub mod javascript_link;
        #[cfg(feature = "javascript")]
        pub mod javascript_runner;
    }

    /// Machinery to generate, test and execute Ebi commands from Java.
    pub mod java {
        #[cfg(feature = "java")]
        pub mod java_autogen;
        #[cfg(feature = "java")]
        pub mod java_export;
        pub mod java_link;
        #[cfg(feature = "surface_generation")]
        pub mod java_module_generator_java;
        #[cfg(feature = "surface_generation")]
        pub mod java_module_generator_rust;
        pub mod java_object_handler;
    }

    pub mod python {
        pub mod python;
        #[cfg(feature = "python")]
        pub mod python_export;
        #[cfg(feature = "python")]
        pub mod python_handle;
        #[cfg(feature = "python")]
        pub mod python_import;
        #[cfg(feature = "python")]
        pub mod python_link;
        // Not built for tests: it exports PyInit__ebi, which would be defined twice in a test binary.
        #[cfg(all(feature = "python", not(test)))]
        pub mod python_module_autogen;
        #[cfg(feature = "surface_generation")]
        pub mod python_module_generator;
    }

    /// Machinery to generate, test and execute Ebi commands from its website.
    pub mod website {
        #[cfg(feature = "surface_generation")]
        pub mod website_generation;
        pub mod website_link;
    }

    /// Machinery to generate, test and execute Ebi commands from ProM.
    pub mod prom {
        pub mod prom_link;
        #[cfg(feature = "surface_generation")]
        pub mod prom_plugin_generator;
    }
}

/// Contains implementations of algorithms.
///
/// Details and, in some cases, formal specifications can be found in the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub mod techniques {
    mod analyse_cohorts;
    mod analyse_completeness;
    mod analyse_diversity;
    mod analyse_edge_difference;
    mod analyse_entropy;
    mod analyse_medoid;
    mod analyse_non_stochastic_any_traces;
    mod analyse_non_stochastic_bounded;
    mod analyse_non_stochastic_empty_trace;
    mod analyse_non_stochastic_executions;
    mod analyse_non_stochastic_infinitely_many_traces;
    mod analyse_non_stochastic_livelock;
    mod analyse_non_stochastic_medoid;
    mod analyse_non_stochastic_non_decreasing_livelock;
    mod analyse_non_stochastic_reachability;
    mod analyse_non_stochastic_timestamps_ordered;
    mod analyse_probability_query;
    mod association;
    mod conformance_chi_square;
    mod conformance_earth_movers;
    #[cfg(any(
        all(
            not(feature = "eexactarithmetic"),
            not(feature = "eapproximatearithmetic")
        ),
        all(feature = "eexactarithmetic", feature = "eapproximatearithmetic")
    ))]
    mod conformance_earth_movers_enum;
    #[cfg(all(feature = "eexactarithmetic", not(feature = "eapproximatearithmetic")))]
    mod conformance_earth_movers_exact;
    #[cfg(all(not(feature = "eexactarithmetic"), feature = "eapproximatearithmetic"))]
    mod conformance_earth_movers_f64;
    mod conformance_entropic_relevance;
    mod conformance_gain;
    mod conformance_hellinger;
    mod conformance_jensen_shannon;
    mod conformance_markovian;
    pub(crate) mod conformance_non_stochastic_align;
    mod conformance_non_stochastic_align_astar;
    mod conformance_non_stochastic_align_process_tree;
    mod conformance_non_stochastic_escaping_edges_precision;
    mod conformance_non_stochastic_fitness;
    mod conformance_non_stochastic_fitting_traces;
    mod conformance_partially_ordered_earth_movers;
    mod conformance_unit_earth_movers;
    mod discover_alergia;
    mod discover_alignment;
    mod discover_cibdo;
    mod discover_directly_follows;
    mod discover_non_stochastic_flower_model;
    mod discover_non_stochastic_inductive_miner;
    mod discover_non_stochastic_ipalia;
    mod discover_non_stochastic_prefix_tree;
    mod discover_non_stochastic_split_miner;
    mod discover_non_stochastic_trace_model;
    mod discover_occurrence;
    mod discover_random;
    mod discover_uniform;
    mod filter_stochastic_trace;
    pub(crate) mod filter_trace;
    mod probability_explain_trace;
    mod probability_trace;
    mod reduce;
    mod reduce_tau;
    mod sample;
    mod sample_folds;
    mod test_bootstrap;
    mod test_permutation;
    mod test_permutation_log_model;

    pub use analyse_cohorts::CohortAnalysis;
    pub use analyse_completeness::AnalyseCompleteness;
    pub use analyse_diversity::AnalyseDiversity;
    pub use analyse_edge_difference::AnalyseEdgeDifference;
    pub use analyse_entropy::AnalyseEntropy;
    pub use analyse_medoid::AnalyseMedoid;
    pub use analyse_non_stochastic_any_traces::HasAnyTraces;
    pub use analyse_non_stochastic_bounded::AnalyseNonStochasticIsBounded;
    pub use analyse_non_stochastic_empty_trace::AnalyseNonStochasticHasEmptyTrace;
    pub use analyse_non_stochastic_executions::AnalyseNonStochasticFindExecutions;
    pub use analyse_non_stochastic_infinitely_many_traces::AnalyseNonStochasticHasInfinitelyManyTraces;
    pub use analyse_non_stochastic_livelock::{
        AnalyseNonStochasticIsPartOfLivelock, LiveLockCache,
    };
    pub use analyse_non_stochastic_medoid::AnalyseNonStochasticMedoidNonStochastic;
    pub use analyse_non_stochastic_non_decreasing_livelock::AnalyseNonStochasticIsNonDecreasingLivelock;
    pub use analyse_non_stochastic_reachability::AnalyseNonStochasticIsReachable;
    pub use analyse_non_stochastic_timestamps_ordered::AnalyseNonStochasticAreTimestampsOrdered;
    pub use analyse_probability_query::AnalyseProbabilityQuery;
    pub use association::Associations;
    pub use conformance_chi_square::ChiSquareStochasticConformance;
    pub use conformance_earth_movers::ConformanceEarthMovers;
    pub use conformance_earth_movers::ConformanceEarthMoversOnDistances;
    pub use conformance_entropic_relevance::ConformanceEntropicRelvance;
    pub use conformance_gain::ConformanceGain;
    pub use conformance_hellinger::ConformanceHellinger;
    pub use conformance_jensen_shannon::ConformanceJensenShannon;
    pub use conformance_markovian::{ConformanceMarkovian, DistanceMeasure};
    pub use conformance_non_stochastic_align::ConformanceNonStochasticAlign;
    pub(crate) use conformance_non_stochastic_align_astar::AlignmentHeuristics;
    pub use conformance_non_stochastic_align_process_tree::ProcessTreeAligner;
    pub use conformance_non_stochastic_escaping_edges_precision::ConformanceNonStochasticEscapingEdgesPrecision;
    pub use conformance_non_stochastic_fitness::ConformanceNonStochasticFitness;
    pub use conformance_non_stochastic_fitting_traces::ConformanceNonStochasticFittingTraces;
    pub use conformance_partially_ordered_earth_movers::ConformancePartiallyOrderedEarthMovers;
    pub use conformance_unit_earth_movers::ConformanceUnitEarthMovers;
    pub use discover_alergia::DiscoverAlergia;
    pub use discover_alignment::DiscoverAlignment;
    pub use discover_cibdo::DiscoverCIBDO;
    pub use discover_directly_follows::DiscoverDirectlyFollowsFiltering;
    pub use discover_non_stochastic_flower_model::DiscoverNonStochasticFlower;
    pub use discover_non_stochastic_inductive_miner::{
        DiscoverNonStochasticInductiveMiner, DiscoverNonStochasticInductiveMinerWithFrequencies,
        InductiveMinerParameters,
    };
    pub use discover_non_stochastic_ipalia::{DiscoverNonStochasticPalia, PaliaParameters};
    pub use discover_non_stochastic_prefix_tree::DiscoverNonStochasticPrefixTree;
    pub use discover_non_stochastic_split_miner::{
        DiscoverNonStochasticSplitMiner, SplitMinerParameters,
    };
    pub use discover_non_stochastic_trace_model::DiscoverNonStochasticTraceModel;
    pub use discover_occurrence::DiscoverOccurrence;
    pub use discover_random::DiscoverRandom;
    pub use discover_uniform::DiscoverUniform;
    pub use filter_stochastic_trace::FilterStochasticTraces;
    pub use filter_trace::FilterTrace;
    pub use probability_explain_trace::ProbabilityExplainTrace;
    pub use reduce::{ReduceLanguageEquivalently, ReduceLanguageEquivalentlyForPetriNets};
    pub use reduce_tau::ReduceTau;
    pub use sample::{Sample, SamplePartiallyOrdered};
    pub use sample_folds::SplitFolds;
    pub use test_bootstrap::{TestBootstrap, TestBootstrapCategoricalAttribute};
    pub use test_permutation::TestPermutation;
    pub use test_permutation_log_model::TestPermutationLogModel;
}

/// Ebi generates some of its own tests, for which generation code is found in this module.
pub(crate) mod tests {
    #[cfg(test)]
    pub mod cli_test_support;
    #[cfg(any(test, feature = "test_generation"))]
    pub mod cli_tests;
    #[cfg(test)]
    pub mod cli_tests_autogen;
    #[cfg(any(test, feature = "test_generation"))]
    pub mod command_tests;
    #[cfg(test)]
    pub mod command_tests_autogen;
    #[cfg(feature = "test_generation")]
    pub mod fallible_test;
    #[cfg(feature = "test_generation")]
    pub mod fallible_test_list;
    pub mod find_source;
    #[cfg(any(test, feature = "test_generation"))]
    pub mod io_tests;
    #[cfg(test)]
    pub mod io_tests_autogen;
    #[cfg(feature = "test_generation")]
    pub mod test_input;
    #[cfg(any(test, doctest, feature = "test_generation"))]
    pub mod tests;
}

mod multiple_reader;

/// Helper functions for text manipulation.
pub(crate) mod text;

pub use ebi_objects;
#[allow(unused)]
pub(crate) use ebi_objects::ebi_activity_key::ActivityKey;
pub use multiple_reader::MultipleReader;
