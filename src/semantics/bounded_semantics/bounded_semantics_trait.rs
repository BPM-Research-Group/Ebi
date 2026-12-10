use crate::{
    semantics::semantics_trait::Semantics,
    techniques::{
        AlignmentHeuristics, AnalyseNonStochasticHasEmptyTrace,
        AnalyseNonStochasticHasInfinitelyManyTraces, AnalyseNonStochasticIsPartOfLivelock,
    },
};
use ebi_objects::{HasActivityKey, NondeterministicFiniteAutomaton};
use std::fmt::Debug;

/// Bounded semantics is a promise on top of [Semantics] that the number of reachable states is bounded.
pub trait BoundedSemantics:
    Semantics
    + Debug
    + Send
    + Sync
    + AlignmentHeuristics<AliState = Self::SemState>
    + HasActivityKey
    + AnalyseNonStochasticHasInfinitelyManyTraces
    + AnalyseNonStochasticHasEmptyTrace
    + AnalyseNonStochasticIsPartOfLivelock<LivState = Self::SemState>
{
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton;
}
