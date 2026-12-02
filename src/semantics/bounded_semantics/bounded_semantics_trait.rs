use crate::{
    semantics::semantics_trait::Semantics,
    techniques::{align_astar::AlignmentHeuristics, HasInfinitelyManyTraces},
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
    + HasInfinitelyManyTraces<LivState = Self::SemState>
{
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton;

    fn to_nondeterministic_automaton_ref(&self) -> NondeterministicFiniteAutomaton;
}
