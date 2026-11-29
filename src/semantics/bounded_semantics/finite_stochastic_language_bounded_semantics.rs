use ebi_objects::FiniteStochasticPartiallyOrderedLanguage;

use crate::semantics::{
    bounded_semantics::bounded_semantics_trait::BoundedSemantics,
    finite_stochastic_language_semantics::FiniteStochasticLanguageSemantics,
};

impl BoundedSemantics for FiniteStochasticLanguageSemantics {}
impl BoundedSemantics for FiniteStochasticPartiallyOrderedLanguage {}
