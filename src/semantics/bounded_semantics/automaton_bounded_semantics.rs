use crate::semantics::bounded_semantics::bounded_semantics_trait::BoundedSemantics;
use ebi_objects::{
    DeterministicFiniteAutomaton, DirectlyFollowsGraph, DirectlyFollowsModel,
    NondeterministicFiniteAutomaton, StochasticDeterministicFiniteAutomaton,
    StochasticDirectlyFollowsModel, StochasticNondeterministicFiniteAutomaton,
};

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
