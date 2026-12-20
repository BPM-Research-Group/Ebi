use crate::{ebi_framework::Displayable, techniques::AnalyseNonStochasticHasInfinitelyManyTraces};
use ebi_objects::{anyhow::Result, ebi_arithmetic::Fraction, Activity, HasActivityKey};

/// Semantics for models, in which the next state is deterministic given an [Activity] and no silent transitions exist.
/// An unbounded number of states may be reachable.
pub trait StochasticDeterministicSemantics:
    HasActivityKey + AnalyseNonStochasticHasInfinitelyManyTraces
{
    /// The state type for a deterministic semantics.
    type DetState: Displayable;

    /// Returns a deterministic initial state, if it exists (`Ok(None)`).
    fn get_deterministic_initial_state(&self) -> Result<Option<Self::DetState>>;

    /// Get the state that results from executing the activity.
    ///
    /// Returns whether the execution was successful.
    fn execute_deterministic_activity(
        &self,
        state: &Self::DetState,
        activity: Activity,
    ) -> Result<Self::DetState>;

    /// Returns the probability of terminating in this state.
    ///
    /// Note that the sum of termination and the probability of all enabled activities may be smaller than 1. The reminder is a silent livelock.
    fn get_deterministic_termination_probability(&self, state: &Self::DetState) -> Fraction;

    /// Returns the probability of executing the activity in the given state.
    ///
    /// Note that the sum of termination and the probability of all enabled activities may be smaller than 1. The remainder is a silent livelock.
    fn get_deterministic_activity_probability(
        &self,
        state: &Self::DetState,
        activity: Activity,
    ) -> Fraction;

    /// Returns the activities that are enabled in `state`.
    fn get_deterministic_enabled_activities(&self, state: &Self::DetState) -> Vec<Activity>;

    /// The probability that from the given state, the model will never leave a livelock of silent activities.
    fn get_deterministic_silent_livelock_probability(&self, state: &Self::DetState) -> Fraction;

    /// The probability that from the given state, the model will never leave a livelock. Note that this is not the probability to -end up- in a livelock, but the probability that the state is -in- a livelock.
    fn get_deterministic_non_decreasing_livelock_probability(
        &self,
        state: &mut Self::DetState,
    ) -> Result<Fraction>;
}

pub(crate) mod pmarking {
    use crate::ebi_framework::Displayable;
    use ebi_objects::{ebi_arithmetic::Fraction, Activity};
    use fnv::FnvBuildHasher;
    use std::{
        collections::HashMap,
        fmt::{Debug, Display, Formatter, Result},
        hash::{DefaultHasher, Hash, Hasher},
    };

    /// A [PMarking] is a distribution over states.
    ///
    /// Idea: as the computation of next p-states is expensive, it is performed once, and stored in this p-marking struct.
    /// That is, this struct also contains the -next- p-markings.
    #[derive(Clone)]
    pub struct PMarking<S>
    where
        S: Displayable,
    {
        pub(crate) hash: u64,
        pub(crate) p_marking: HashMap<S, Fraction, FnvBuildHasher>,
        pub(crate) termination_probability: Fraction,
        pub(crate) silent_livelock_probability: Fraction,
        pub(crate) activity_2_p_markings:
            HashMap<Activity, HashMap<S, Fraction, FnvBuildHasher>, FnvBuildHasher>, //next-activity cache
        pub(crate) activity_2_probability: HashMap<Activity, Fraction, FnvBuildHasher>, //next-activity cache
    }

    impl<S: Displayable> PMarking<S> {
        /// Re-compute the hash.
        pub fn compute_hash(&mut self) {
            let mut pairs: Vec<_> = self.p_marking.iter().collect();
            pairs.sort_by_key(|i| i.1);

            let mut h = DefaultHasher::new();
            for (state, probability) in pairs {
                state.hash(&mut h);
                probability.hash(&mut h);
            }
            self.hash = h.finish();
        }
    }

    impl<S: Displayable> Hash for PMarking<S> {
        fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
            self.hash.hash(state);
        }
    }

    impl<S: Displayable> Eq for PMarking<S> {}

    impl<S: Displayable> PartialEq for PMarking<S> {
        fn eq(&self, other: &Self) -> bool {
            self.hash == other.hash && self.p_marking == other.p_marking
        }
    }

    impl<S: Displayable> Display for PMarking<S> {
        fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            write!(f, "p-marking of size {}", self.p_marking.len())
        }
    }

    impl<S: Displayable> Debug for PMarking<S> {
        fn fmt(&self, f: &mut Formatter<'_>) -> Result {
            for (i, (marking, probability)) in self.p_marking.iter().enumerate() {
                //code for convergence test (not for production)
                // if !marking.debug().is_empty() {
                //     write!(f, "{:.8}", probability)?;
                // }

                write!(f, "{} p={}", marking, probability)?;
                if i < self.p_marking.len() - 1 {
                    write!(f, ", ")?;
                }
            }
            write!(f, "")
        }
    }

    impl<S: Displayable> Displayable for PMarking<S> {}
}

mod sdfa {
    use crate::{
        semantics::StochasticDeterministicSemantics,
        techniques::AnalyseNonStochasticIsNonDecreasingLivelock,
    };
    use ebi_objects::{
        anyhow::{anyhow, Result},
        ebi_arithmetic::{Fraction, One, Zero},
        Activity, AutomatonSemantics, AutomatonState, HasActivityKey,
        StochasticDeterministicFiniteAutomaton,
    };

    impl StochasticDeterministicSemantics for StochasticDeterministicFiniteAutomaton {
        type DetState = AutomatonState;

        fn get_deterministic_initial_state(&self) -> Result<Option<AutomatonState>> {
            Ok(self.initial_state())
        }

        fn execute_deterministic_activity(
            &self,
            state: &AutomatonState,
            activity: Activity,
        ) -> Result<AutomatonState> {
            let (found, i) =
                self.binary_search(*state, self.activity_key().activity_to_id(activity));
            if found {
                Ok(self.targets[i])
            } else {
                Err(anyhow!("activity not enabled"))
            }
        }

        fn get_deterministic_termination_probability(&self, state: &AutomatonState) -> Fraction {
            self.terminating_probabilities[*state].clone()
        }

        fn get_deterministic_activity_probability(
            &self,
            state: &AutomatonState,
            activity: Activity,
        ) -> Fraction {
            let (found, i) =
                self.binary_search(*state, self.activity_key().activity_to_id(activity));
            match found {
                true => self.probabilities[i].clone(),
                false => Fraction::zero(),
            }
        }

        fn get_deterministic_enabled_activities(&self, state: &AutomatonState) -> Vec<Activity> {
            let mut result = vec![];

            let (_, mut i) = self.binary_search(*state, 0);
            while i < self.sources.len() && self.sources[i] == *state {
                result.push(self.activities[i]);
                i += 1;
            }

            result
        }

        fn get_deterministic_silent_livelock_probability(
            &self,
            _state: &Self::DetState,
        ) -> Fraction {
            Fraction::zero()
        }

        fn get_deterministic_non_decreasing_livelock_probability(
            &self,
            state: &mut Self::DetState,
        ) -> Result<Fraction> {
            if self.is_part_of_non_decreasing_livelock(state)? {
                Ok(Fraction::one())
            } else {
                Ok(Fraction::zero())
            }
        }
    }
}

mod impls {
    use crate::{
        ebi_framework::Displayable,
        helpers::MarkovModel,
        semantics::{PMarking, StochasticSemantics, UnboundedSemantics},
        techniques::AnalyseNonStochasticIsNonDecreasingLivelock,
    };
    use ebi_objects::{
        anyhow::Result,
        ebi_arithmetic::{Fraction, One, Signed, Zero},
        Activity, AutomatonState, LPNMarking, StochasticDirectlyFollowsModel,
        StochasticLabelledPetriNet, StochasticNondeterministicFiniteAutomaton,
        StochasticProcessTree, TreeMarking,
    };
    use std::{
        collections::{hash_map::Entry, HashMap},
        fmt::Debug,
        hash::Hash,
    };
    use strum_macros::Display;

    trait Helper<S: Displayable> {
        fn compute_next(&self, q_state: &mut PMarking<S>) -> Result<()>;

        fn get_progress_states<X: Displayable>(
            markov_model: &MarkovModel<MarkovMarking<X>>,
        ) -> Vec<usize>;

        fn create_markov_model(
            &self,
            q_state: &PMarking<S>,
        ) -> Result<MarkovModel<MarkovMarking<S>>>;
    }

    macro_rules! default_stochastic_deterministic_semantics {
    ($t:ident, $s:ident) => {
        impl $crate::semantics::StochasticDeterministicSemantics for $t {
            type DetState = PMarking<$s>;

            fn get_deterministic_initial_state(&self) -> Result<Option<Self::DetState>> {
                let mut result = Self::DetState {
                    hash: 0,
                    p_marking: HashMap::default(),
                    termination_probability: Fraction::zero(),
                    silent_livelock_probability: Fraction::zero(),
                    activity_2_p_markings: HashMap::default(),
                    activity_2_probability: HashMap::default(),
                };
                let initial_state = <Self as UnboundedSemantics>::get_initial_state(self)
                    .unwrap()
                    .clone();
                if <Self as UnboundedSemantics>::is_final_state(self, &initial_state) {
                    result.termination_probability = Fraction::one();
                }
                result.p_marking.insert(initial_state, Fraction::one());

                self.compute_next(&mut result)?;
                return Ok(Some(result));
            }

            fn execute_deterministic_activity(
                &self,
                state: &Self::DetState,
                activity: Activity,
            ) -> Result<Self::DetState> {
                assert!(state.activity_2_p_markings.contains_key(&activity));

                let mut result = Self::DetState {
                    hash: 0,
                    p_marking: state.activity_2_p_markings.get(&activity).unwrap().clone(),
                    termination_probability: Fraction::zero(),
                    silent_livelock_probability: Fraction::zero(),
                    activity_2_p_markings: HashMap::default(),
                    activity_2_probability: HashMap::default(),
                };

                self.compute_next(&mut result)?;
                return Ok(result);
            }

            fn get_deterministic_termination_probability(
                &self,
                state: &Self::DetState,
            ) -> Fraction {
                state.termination_probability.clone()
            }

            fn get_deterministic_activity_probability(
                &self,
                state: &Self::DetState,
                activity: Activity,
            ) -> Fraction {
                state.activity_2_probability.get(&activity).unwrap().clone()
            }

            fn get_deterministic_enabled_activities(
                &self,
                state: &Self::DetState,
            ) -> Vec<Activity> {
                state.activity_2_probability.keys().cloned().collect()
            }

            fn get_deterministic_silent_livelock_probability(
                &self,
                state: &Self::DetState,
            ) -> Fraction {
                state.silent_livelock_probability.clone()
            }

            fn get_deterministic_non_decreasing_livelock_probability(
                &self,
                state: &mut Self::DetState,
            ) -> Result<Fraction> {
                let mut sum = Fraction::zero();
                for (sub_state, probability) in state.p_marking.iter_mut() {
                    if self.is_part_of_non_decreasing_livelock(&mut sub_state.clone())? {
                        sum += probability;
                    }
                }
                Ok(sum)
            }
        }

        impl Helper<$s> for $t {
            // impl StochasticLabelledPetriNet {
            /**
             * Compute the next q-state.
             */
            fn compute_next(&self, q_state: &mut PMarking<$s>) -> Result<()> {
                // log::debug!("\ncompute next q-states for {:?}", q_state);

                //create the extended matrix
                let mut markov_model = self.create_markov_model(&q_state)?;

                // println!("\tT {}", markov_model);
                // println!("T {:?}", markov_model);

                //replace livelock states by absorbing states
                {
                    let progress_states = Self::get_progress_states(&markov_model);
                    // println!("\tprogress states {:?}", progress_states);
                    let silent_livelock_states =
                        markov_model.get_states_that_cannot_reach(progress_states);
                    // println!(
                    //     "\tstates that cannot reach a progress state {:?}",
                    //     silent_livelock_states
                    // );
                    markov_model.make_states_absorbing(&silent_livelock_states);
                    markov_model
                        .set_states(&silent_livelock_states, MarkovMarking::SilentLiveLock());

                    // println!("\tT made absorbing {}", markov_model);
                    // println!("\tT made absorbing {:?}", markov_model);
                }

                //if there are no states at all, we are in a final state (final states were filtered out in the creation of the Markov model)
                if markov_model.get_states().is_empty() {
                    q_state.termination_probability = Fraction::one();
                    return Ok(());
                }

                let new_state_vector = markov_model.pow_infty()?;
                // println!(
                //     "\tnew state vector {}",
                //     crate::math::matrix::Matrix::into(new_state_vector.clone())
                // );

                //create the next q-states
                for (probability, state) in new_state_vector
                    .into_iter()
                    .zip(markov_model.get_states_owned())
                {
                    if probability.is_positive() {
                        match state {
                            MarkovMarking::ReachableWithSilentTransitions(marking) => {
                                /*
                                 * Final state reachable after silent transitions.
                                 */
                                log::debug!(
                                    "bug: state reachable with silent transitions {}, p={}",
                                    marking, probability
                                );
                                q_state.termination_probability += probability;
                                panic!("This is a bug. A state was encountered that should not be assigned a non-zero probability.");
                            }
                            MarkovMarking::AfterExecutingActivity(marking, activity) => {
                                match q_state.activity_2_probability.entry(activity) {
                                    Entry::Occupied(mut x) => *x.get_mut() += &probability,
                                    Entry::Vacant(x) => {
                                        x.insert(probability.clone());
                                    }
                                };
                                match q_state.activity_2_p_markings.entry(activity) {
                                    Entry::Occupied(mut x) => {
                                        x.get_mut().insert(marking, probability);
                                    }
                                    Entry::Vacant(x) => {
                                        let mut map = HashMap::default();
                                        map.insert(marking, probability);
                                        x.insert(map);
                                    }
                                }
                            }
                            MarkovMarking::Final(_) => {
                                log::debug!("final state {}", probability);
                                q_state.termination_probability += probability;
                            }
                            MarkovMarking::SilentLiveLock() => {
                                log::debug!("silent livelock {}", probability);
                                q_state.silent_livelock_probability += probability;
                            }
                        };
                    }
                }

                // log::debug!("markov marking complete");

                //normalise the activities
                q_state
                    .activity_2_p_markings
                    .retain(|activity, distribution| {
                        let sum = distribution
                            .values()
                            .fold(Fraction::zero(), |sum, probability| &sum + probability);
                        let mut s = format!("for activity {}, resulting q-marking [", activity);
                        distribution.retain(|marking, value| {
                            *value /= &sum;
                            s += format!("{}: {}, ", marking, value).as_str();
                            true
                        });
                        // log::debug!("{}]", s.strip_suffix(", ").unwrap());
                        true
                    });

                //update the hash
                q_state.compute_hash();

                Ok(())
            }

            fn get_progress_states<X: Displayable>(
                markov_model: &MarkovModel<MarkovMarking<X>>,
            ) -> Vec<usize> {
                markov_model
                    .get_states()
                    .iter()
                    .enumerate()
                    .filter_map(|(i, state)| match state {
                        MarkovMarking::ReachableWithSilentTransitions(_) => None,
                        MarkovMarking::AfterExecutingActivity(_, _) => Some(i),
                        MarkovMarking::Final(_) => Some(i),
                        MarkovMarking::SilentLiveLock() => None,
                    })
                    .collect()
            }

            fn create_markov_model(
                &self,
                q_state: &PMarking<$s>,
            ) -> Result<MarkovModel<MarkovMarking<$s>>> {
                let mut markov: MarkovModel<MarkovMarking<$s>> = MarkovModel::default();

                let mut queue = vec![];
                {
                    for (marking, probability) in &q_state.p_marking {
                        if self.is_final_state(marking) {
                            markov.add_or_find_state(
                                MarkovMarking::Final(marking.clone()),
                                probability.clone(),
                            );
                        } else {
                            let markov_marking =
                                MarkovMarking::ReachableWithSilentTransitions(marking.clone());
                            let (markov_index, _) =
                                markov.add_or_find_state(markov_marking, probability.clone());
                            queue.push((marking.clone(), markov_index));
                        }
                    }
                }

                //create the states and transitions
                while let Some((marking, markov_index)) = queue.pop() {
                    let total_weight = self.get_total_weight_of_enabled_transitions(&marking)?;

                    for transition in self.get_enabled_transitions(&marking) {
                        let probability =
                            self.get_transition_weight(&marking, transition)? / &total_weight;

                        let mut new_marking = marking.clone();
                        self.execute_transition(&mut new_marking, transition)?;

                        if UnboundedSemantics::is_transition_silent(self, transition, &marking) {
                            //we follow a silent transition

                            if self.is_final_state(&new_marking) {
                                //we end up in a new marking that is final
                                let (new_markov_index, _) = markov.add_or_find_state(
                                    MarkovMarking::Final(new_marking),
                                    Fraction::zero(),
                                );
                                markov.set_flow(markov_index, new_markov_index, &probability);
                            } else {
                                //we end up in a new marking that is not final
                                let new_markov_marking =
                                    MarkovMarking::ReachableWithSilentTransitions(
                                        new_marking.clone(),
                                    );
                                let (new_markov_index, added) =
                                    markov.add_or_find_state(new_markov_marking, Fraction::zero());
                                markov.set_flow(markov_index, new_markov_index, &probability);

                                if added {
                                    queue.push((new_marking, new_markov_index));
                                }
                            }
                        } else {
                            //we follow a labelled transition, and then we end up in an absorbing state
                            let activity = self.get_transition_activity(transition, &marking).unwrap();
                            let (new_markov_index, _) = markov.add_or_find_state(
                                MarkovMarking::AfterExecutingActivity(new_marking, activity),
                                Fraction::zero(),
                            );
                            markov.set_flow(markov_index, new_markov_index, &probability);
                        }
                    }
                }

                Ok(markov)
            }
        }
    };
}

    default_stochastic_deterministic_semantics!(StochasticLabelledPetriNet, LPNMarking);
    default_stochastic_deterministic_semantics!(StochasticProcessTree, TreeMarking);
    default_stochastic_deterministic_semantics!(StochasticDirectlyFollowsModel, AutomatonState);
    default_stochastic_deterministic_semantics!(
        StochasticNondeterministicFiniteAutomaton,
        AutomatonState
    );

    #[derive(Clone, Hash, Eq, PartialEq, Debug, Display)]
    enum MarkovMarking<S: Displayable> {
        ReachableWithSilentTransitions(S),
        AfterExecutingActivity(S, Activity),
        Final(S),
        SilentLiveLock(),
    }

    impl<S: Displayable> Displayable for MarkovMarking<S> {}
}

#[cfg(test)]
mod tests {
    use crate::semantics::StochasticDeterministicSemantics;
    use ebi_objects::{
        ebi_arithmetic::{Fraction, Zero},
        HasActivityKey, StochasticLabelledPetriNet,
    };
    use std::fs;

    #[test]
    fn deterministic_semantics() {
        let fin1 = fs::read_to_string("testfiles/a-loop-c-unbounded.slpn").unwrap();
        let mut slpn: StochasticLabelledPetriNet =
            fin1.parse::<StochasticLabelledPetriNet>().unwrap();

        let a = slpn.activity_key_mut().label_to_activity("a");

        //emtpy prefix
        let mut state = slpn.get_deterministic_initial_state().unwrap().unwrap();
        assert_eq!(state.p_marking.len(), 1);
        assert_eq!(state.termination_probability, Fraction::zero());
        assert_eq!(slpn.get_deterministic_enabled_activities(&state).len(), 1);
        assert!(slpn
            .get_deterministic_enabled_activities(&state)
            .contains(&a));

        //prefix <a>
        state = slpn.execute_deterministic_activity(&state, a).unwrap();
        assert_eq!(state.p_marking.len(), 1);
        assert_eq!(slpn.get_deterministic_enabled_activities(&state).len(), 1);
        assert!(slpn
            .get_deterministic_enabled_activities(&state)
            .contains(&a));
        assert_eq!(state.termination_probability, Fraction::zero());

        //prefix <a, a>
        state = slpn.execute_deterministic_activity(&state, a).unwrap();
        assert_eq!(state.p_marking.len(), 2);
        assert_eq!(slpn.get_deterministic_enabled_activities(&state).len(), 1);
        assert!(slpn
            .get_deterministic_enabled_activities(&state)
            .contains(&a));
        assert_eq!(state.termination_probability, Fraction::from((1, 4)));

        //prefix <a, a, a>
        state = slpn.execute_deterministic_activity(&state, a).unwrap();
        assert_eq!(state.p_marking.len(), 3);
        assert_eq!(slpn.get_deterministic_enabled_activities(&state).len(), 1);
        assert!(slpn
            .get_deterministic_enabled_activities(&state)
            .contains(&a));
        assert_eq!(state.termination_probability, Fraction::zero());

        //prefix <a, a, a, a>
        state = slpn.execute_deterministic_activity(&state, a).unwrap();
        assert_eq!(state.p_marking.len(), 4);
        assert_eq!(slpn.get_deterministic_enabled_activities(&state).len(), 1);
        assert!(slpn
            .get_deterministic_enabled_activities(&state)
            .contains(&a));
        assert_eq!(state.termination_probability, Fraction::zero());

        //prefix <a, a, a, a, a>
        state = slpn.execute_deterministic_activity(&state, a).unwrap();
        assert_eq!(state.p_marking.len(), 6);
        assert_eq!(slpn.get_deterministic_enabled_activities(&state).len(), 1);
        assert!(slpn
            .get_deterministic_enabled_activities(&state)
            .contains(&a));
        assert_eq!(state.termination_probability, Fraction::from((1, 16)));

        //prefix <a, a, a, a, a, a>
        state = slpn.execute_deterministic_activity(&state, a).unwrap();
        assert_eq!(state.p_marking.len(), 7);
        assert_eq!(slpn.get_deterministic_enabled_activities(&state).len(), 1);
        assert!(slpn
            .get_deterministic_enabled_activities(&state)
            .contains(&a));
        assert_eq!(state.termination_probability, Fraction::zero());
    }
}
