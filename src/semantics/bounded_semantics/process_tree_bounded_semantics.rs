use crate::semantics::bounded_semantics::bounded_semantics_trait::BoundedSemantics;
use ebi_objects::{
    NondeterministicFiniteAutomaton, PartiallyOrderedWorkflowLanguage, ProcessTree,
    StochasticProcessTree,
};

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
