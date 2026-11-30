use crate::semantics::semantics_trait::Semantics;
use ebi_objects::{
    anyhow::Result, ebi_objects::finite_stochastic_partially_ordered_language,
    ebi_objects::labelled_petri_net::TransitionIndex, Activity,
    FiniteStochasticPartiallyOrderedLanguage, FspolangMarking,
};

impl Semantics for FiniteStochasticPartiallyOrderedLanguage {
    type SemState = FspolangMarking;

    fn get_initial_state(&self) -> Option<<Self as Semantics>::SemState> {
        finite_stochastic_partially_ordered_language::semantics::get_initial_state(self)
    }

    fn execute_transition(
        &self,
        state: &mut <Self as Semantics>::SemState,
        transition: TransitionIndex,
    ) -> Result<()> {
        finite_stochastic_partially_ordered_language::semantics::execute_transition(
            self, state, transition,
        )
    }

    fn is_final_state(&self, state: &<Self as Semantics>::SemState) -> bool {
        finite_stochastic_partially_ordered_language::semantics::is_final_state(state)
    }

    fn is_transition_silent(
        &self,
        transition: TransitionIndex,
        state: &<Self as Semantics>::SemState,
    ) -> bool {
        finite_stochastic_partially_ordered_language::semantics::is_transition_silent(
            self, transition, state,
        )
    }

    fn get_transition_activity(
        &self,
        transition: TransitionIndex,
        state: &<Self as Semantics>::SemState,
    ) -> Option<Activity> {
        finite_stochastic_partially_ordered_language::semantics::get_transition_activity(
            self, transition, state,
        )
    }

    fn get_enabled_transitions(
        &self,
        state: &<Self as Semantics>::SemState,
    ) -> Vec<TransitionIndex> {
        finite_stochastic_partially_ordered_language::semantics::get_enabled_transitions(
            self, state,
        )
    }
}
