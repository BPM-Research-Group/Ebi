use crate::semantics::bounded_semantics::bounded_semantics_trait::BoundedSemantics;
use ebi_objects::{PartiallyOrderedWorkflowLanguage, ProcessTree, StochasticProcessTree};

impl BoundedSemantics for ProcessTree {}
impl BoundedSemantics for StochasticProcessTree {}
impl BoundedSemantics for PartiallyOrderedWorkflowLanguage {}
