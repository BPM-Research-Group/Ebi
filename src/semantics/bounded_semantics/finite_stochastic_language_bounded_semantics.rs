use crate::semantics::bounded_semantics::bounded_semantics_trait::BoundedSemantics;
use ebi_objects::{FiniteStochasticPartiallyOrderedLanguage, NondeterministicFiniteAutomaton};

impl BoundedSemantics for FiniteStochasticPartiallyOrderedLanguage {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}
