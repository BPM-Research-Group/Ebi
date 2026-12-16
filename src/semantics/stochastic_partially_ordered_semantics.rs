use crate::semantics::UnboundedSemantics;
use ebi_objects::{ebi_arithmetic::Fraction, ebi_objects::labelled_petri_net::TransitionIndex};

/// Partially ordered semantics for models. Extends [UnboundedSemantics] with a probabilistic penalty.
///
/// That is, transitions only incur a stochastic cost if they involve the model making a choice.
/// As such, the probabilistic cost of all transitions enabled in a state may exceed 1.
pub trait StochasticPartiallyOrderedSemantics:
    UnboundedSemantics<SemState = <Self as StochasticPartiallyOrderedSemantics>::StoPOSemState>
{
    /// The state on which the semantics function.
    type StoPOSemState;

    /// Returns the probabilistic penalty of firing the transition when in the state.
    /// Returns a value between 0 (infinitely large penalty) and 1 (no penalty).
    /// Returns None if the transition does not exist.
    fn get_transition_probabilistic_penalty(
        &self,
        state: &<Self as StochasticPartiallyOrderedSemantics>::StoPOSemState,
        transition: TransitionIndex,
    ) -> Option<Fraction>;
}

mod fspolang {
    use crate::semantics::StochasticPartiallyOrderedSemantics;
    use ebi_objects::{
        ebi_arithmetic::Fraction, ebi_bpmn::BPMNMarking,
        ebi_objects::labelled_petri_net::TransitionIndex,
        StochasticBusinessProcessModelAndNotation,
    };

    impl StochasticPartiallyOrderedSemantics for StochasticBusinessProcessModelAndNotation {
        type StoPOSemState = BPMNMarking;

        fn get_transition_probabilistic_penalty(
            &self,
            state: &<Self as StochasticPartiallyOrderedSemantics>::StoPOSemState,
            transition: TransitionIndex,
        ) -> Option<Fraction> {
            self.get_transition_probabilistic_penalty(transition, state)
        }
    }
}
