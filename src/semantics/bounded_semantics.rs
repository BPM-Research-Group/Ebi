use crate::{
    semantics::UnboundedSemantics,
    techniques::{
        AlignmentHeuristics, AnalyseNonStochasticHasEmptyTrace,
        AnalyseNonStochasticHasInfinitelyManyTraces, AnalyseNonStochasticIsPartOfLivelock,
    },
};
use ebi_objects::{
    DeterministicFiniteAutomaton, DirectlyFollowsGraph, DirectlyFollowsModel,
    FiniteStochasticPartiallyOrderedLanguage, HasActivityKey, NondeterministicFiniteAutomaton,
    PartiallyOrderedWorkflowLanguage, ProcessTree, StochasticDeterministicFiniteAutomaton,
    StochasticDirectlyFollowsModel, StochasticNondeterministicFiniteAutomaton,
    StochasticProcessTree,
};
use std::fmt::Debug;

/// Bounded semantics is a promise on top of [UnboundedSemantics] that the number of reachable states is bounded.
pub trait BoundedSemantics:
    UnboundedSemantics
    + Debug
    + Send
    + Sync
    + AlignmentHeuristics<AliState = Self::SemState>
    + HasActivityKey
    + AnalyseNonStochasticHasInfinitelyManyTraces
    + AnalyseNonStochasticHasEmptyTrace
    + AnalyseNonStochasticIsPartOfLivelock<LivState = Self::SemState>
{
    /// Converts to a [NondeterministicFiniteAutomaton]
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton;
}

impl BoundedSemantics for FiniteStochasticPartiallyOrderedLanguage {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}

impl BoundedSemantics for ProcessTree {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}
impl BoundedSemantics for StochasticProcessTree {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}
impl BoundedSemantics for PartiallyOrderedWorkflowLanguage {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}

impl BoundedSemantics for DeterministicFiniteAutomaton {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}
impl BoundedSemantics for StochasticDeterministicFiniteAutomaton {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}
impl BoundedSemantics for StochasticNondeterministicFiniteAutomaton {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}
impl BoundedSemantics for StochasticDirectlyFollowsModel {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}
impl BoundedSemantics for DirectlyFollowsGraph {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}
impl BoundedSemantics for DirectlyFollowsModel {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}

impl BoundedSemantics for NondeterministicFiniteAutomaton {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self
    }
}
