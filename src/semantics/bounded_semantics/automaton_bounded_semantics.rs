use crate::semantics::bounded_semantics::bounded_semantics_trait::BoundedSemantics;
use ebi_objects::{
    DeterministicFiniteAutomaton, DirectlyFollowsGraph, DirectlyFollowsModel,
    StochasticDeterministicFiniteAutomaton, StochasticDirectlyFollowsModel,
    StochasticNondeterministicFiniteAutomaton,
};

impl BoundedSemantics for DeterministicFiniteAutomaton {}
impl BoundedSemantics for StochasticDeterministicFiniteAutomaton {}
impl BoundedSemantics for StochasticNondeterministicFiniteAutomaton {}
impl BoundedSemantics for StochasticDirectlyFollowsModel {}
impl BoundedSemantics for DirectlyFollowsGraph {}
impl BoundedSemantics for DirectlyFollowsModel {}
