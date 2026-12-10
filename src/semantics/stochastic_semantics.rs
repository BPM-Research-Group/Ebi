use crate::{semantics::UnboundedSemantics, techniques::AnalyseNonStochasticIsPartOfLivelock};
use ebi_objects::{anyhow::Result, ebi_arithmetic::Fraction, TransitionIndex};

/// On top of [UnboundedSemantics], stochastic semantics provide the weight of transitions.
pub trait StochasticSemantics:
    UnboundedSemantics<SemState = <Self as StochasticSemantics>::StoSemState>
    + AnalyseNonStochasticIsPartOfLivelock<LivState = <Self as StochasticSemantics>::StoSemState>
{
    type StoSemState;

    /// Returns the weight of the transition. This might depend on the state.
    ///
    /// This can be any number.
    /// May return an `Err` if the state is invalid or the transition is not enabled in the `state`, but this is not guaranteed.
    fn get_transition_weight(
        &self,
        state: &<Self as StochasticSemantics>::StoSemState,
        transition: TransitionIndex,
    ) -> Result<&Fraction>;

    /// Returns the sum of the weight of the enabled transitions. This might depend on the state.
    ///
    /// This can be any number.
    /// May return an `Err` if the state is invalid, but this is not guaranteed.
    fn get_total_weight_of_enabled_transitions(
        &self,
        state: &<Self as StochasticSemantics>::StoSemState,
    ) -> Result<Fraction>;
}

mod slang {
    use crate::semantics::StochasticSemantics;
    use ebi_objects::{
        anyhow::Result,
        ebi_arithmetic::Fraction,
        ebi_objects::finite_stochastic_language::stochastic_semantics::{
            get_total_weight_of_enabled_transitions, get_transition_weight,
        },
        FiniteStochasticLanguage, LangState, TransitionIndex,
    };

    impl StochasticSemantics for FiniteStochasticLanguage {
        type StoSemState = LangState;

        fn get_transition_weight(
            &self,
            state: &<Self as StochasticSemantics>::StoSemState,
            transition: TransitionIndex,
        ) -> Result<&Fraction> {
            get_transition_weight(self, state, transition)
        }

        fn get_total_weight_of_enabled_transitions(
            &self,
            state: &<Self as StochasticSemantics>::StoSemState,
        ) -> Result<Fraction> {
            get_total_weight_of_enabled_transitions(self, state)
        }
    }
}

mod tree {
    use crate::semantics::StochasticSemantics;
    use ebi_objects::{
        anyhow::{anyhow, Result},
        ebi_arithmetic::Fraction,
        ebi_objects::stochastic_process_tree::semantics::{
            get_total_weight_of_enabled_transitions, get_transition_weight,
        },
        StochasticProcessTree, TransitionIndex, TreeMarking,
    };

    impl StochasticSemantics for StochasticProcessTree {
        type StoSemState = TreeMarking;

        fn get_transition_weight(
            &self,
            state: &<Self as StochasticSemantics>::StoSemState,
            transition: TransitionIndex,
        ) -> Result<&Fraction> {
            get_transition_weight(self, state, transition).ok_or_else(|| {
                anyhow!(
                    "Transition {} does not exist or is not enabled.",
                    transition
                )
            })
        }

        fn get_total_weight_of_enabled_transitions(
            &self,
            state: &<Self as StochasticSemantics>::StoSemState,
        ) -> Result<Fraction> {
            Ok(get_total_weight_of_enabled_transitions(self, state))
        }
    }
}

mod lpn {
    use crate::semantics::StochasticSemantics;
    use ebi_objects::{
        anyhow::{anyhow, Result},
        ebi_arithmetic::{Fraction, Zero},
        LPNMarking, StochasticLabelledPetriNet,
    };

    impl StochasticSemantics for StochasticLabelledPetriNet {
        type StoSemState = LPNMarking;

        fn get_transition_weight(
            &self,
            _state: &LPNMarking,
            transition: usize,
        ) -> Result<&Fraction> {
            self.weights
                .get(transition)
                .ok_or_else(|| anyhow!("Transition {} does not exist.", transition))
        }

        fn get_total_weight_of_enabled_transitions(&self, state: &LPNMarking) -> Result<Fraction> {
            let mut sum = Fraction::zero();
            for index in state.enabled_transitions().iter_ones() {
                sum += &self.weights[index];
            }
            if sum.is_zero() {
                return Err(anyhow!("total enabled weight is 0"));
            }
            Ok(sum)
        }
    }
}

mod aut {
    use crate::semantics::StochasticSemantics;
    use ebi_objects::{
        anyhow::{anyhow, Result},
        ebi_arithmetic::Fraction,
        ebi_objects::labelled_petri_net::TransitionIndex,
        AutomatonState, DirectlyFollowsGraph, StochasticAutomatonSemantics,
        StochasticDeterministicFiniteAutomaton, StochasticDirectlyFollowsModel,
        StochasticNondeterministicFiniteAutomaton,
    };

    macro_rules! stochastic_semantics_for_aut {
        ($t:ty) => {
            impl StochasticSemantics for $t {
                type StoSemState = AutomatonState;

                fn get_transition_weight(
                    &self,
                    state: &<Self as StochasticSemantics>::StoSemState,
                    transition: TransitionIndex,
                ) -> Result<&Fraction> {
                    StochasticAutomatonSemantics::transition_2_weight(self, *state, transition)
                        .ok_or_else(|| {
                            anyhow!(
                                "Transition {} does not exist or is not enabled.",
                                transition
                            )
                        })
                }

                fn get_total_weight_of_enabled_transitions(
                    &self,
                    state: &<Self as StochasticSemantics>::StoSemState,
                ) -> Result<Fraction> {
                    Ok(StochasticAutomatonSemantics::outgoing_transitions_weight_sum(self, *state))
                }
            }
        };
    }
    stochastic_semantics_for_aut!(DirectlyFollowsGraph);
    stochastic_semantics_for_aut!(StochasticDeterministicFiniteAutomaton);
    stochastic_semantics_for_aut!(StochasticDirectlyFollowsModel);
    stochastic_semantics_for_aut!(StochasticNondeterministicFiniteAutomaton);
}
