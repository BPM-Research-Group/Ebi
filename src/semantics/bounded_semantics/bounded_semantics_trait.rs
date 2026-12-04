use crate::{
    semantics::semantics_trait::Semantics,
    techniques::{
        align_astar::AlignmentHeuristics, HasEmptyTrace, HasInfinitelyManyTraces, IsPartOfLivelock,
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
    + HasInfinitelyManyTraces
    + HasEmptyTrace
    + IsPartOfLivelock<LivState = Self::SemState>
{
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton;
}
