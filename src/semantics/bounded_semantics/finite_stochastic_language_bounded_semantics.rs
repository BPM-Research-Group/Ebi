use crate::semantics::{
    bounded_semantics::bounded_semantics_trait::BoundedSemantics,
    finite_stochastic_language_semantics::FiniteStochasticLanguageSemantics,
};
use ebi_objects::{FiniteStochasticPartiallyOrderedLanguage, NondeterministicFiniteAutomaton};

impl BoundedSemantics for FiniteStochasticLanguageSemantics {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}
impl BoundedSemantics for FiniteStochasticPartiallyOrderedLanguage {
    fn to_nondeterministic_automaton(self) -> NondeterministicFiniteAutomaton {
        self.into()
    }
}
