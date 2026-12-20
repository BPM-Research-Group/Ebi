use crate::{
    ebi_framework::Displayable,
    helpers::ValidateAlignments,
    techniques::{AlignmentHeuristics, ConformanceNonStochasticAlign},
};
use ebi_objects::{
    anyhow::Result, ebi_objects::labelled_petri_net::TransitionIndex, Activity, HasActivityKey,
};
use std::fmt::Debug;

/// Semantics for models, where there may be infinitely many reachable states.
///
/// Between runs of Ebi, a sequence of [ebi_objects::TransitionIndex]es must remain consistent and not yield a different path through the model.
///
/// Implementations are to be found in the [ebi_objects] crate; this trait is a mere harmonisation layer.
pub trait UnboundedSemantics:
    Debug
    + Send
    + Sync
    + AlignmentHeuristics<AliState = Self::SemState>
    + HasActivityKey
    + ValidateAlignments
    + ConformanceNonStochasticAlign
{
    /// The state type on which analyses are performed.
    type SemState: Displayable;

    /// Returns the initial state, if it exists.
    /// If it does not exist, then the language is empty.
    fn get_initial_state(&self) -> Option<<Self as UnboundedSemantics>::SemState>;

    /// Update the state to reflect execution of `transition`.
    /// May (up to the implementation) return an error when `transition` is not enabled, or when the marking cannot be represented (unbounded).
    /// This alters the state to avoid repeated memory allocations in simple walkthroughs.
    fn execute_transition(
        &self,
        state: &mut <Self as UnboundedSemantics>::SemState,
        transition: TransitionIndex,
    ) -> Result<()>;

    /// Returns whether the current state is a final state. In a final state, no other transitions may be enabled.
    /// That is, if and only if `get_enabled_transitions(state)` returns an empty `Vec`, then `is_final_state(state)` returns `true`.
    /// Depending on the implementation, it may be more efficient ot call `is_final_state` rather than `get_enabled_transitions`.
    fn is_final_state(&self, state: &<Self as UnboundedSemantics>::SemState) -> bool;

    /// Returns whether the transition in `state` is silent.
    fn is_transition_silent(
        &self,
        transition: TransitionIndex,
        state: &<Self as UnboundedSemantics>::SemState,
    ) -> bool;

    /// Returns the activity of the given transition in the state. Returns None if the transition is silent.
    /// May return None or panic if the transition does not exist.
    fn get_transition_activity(
        &self,
        transition: TransitionIndex,
        state: &<Self as UnboundedSemantics>::SemState,
    ) -> Option<Activity>;

    /// Returns the enabled transitions in `state`.
    /// If and only if there are no transitions enabled, then `is_final_state(state)` returns `true`.
    fn get_enabled_transitions(
        &self,
        state: &<Self as UnboundedSemantics>::SemState,
    ) -> Vec<TransitionIndex>;
}

mod lpn {
    use crate::semantics::UnboundedSemantics;
    use ebi_objects::{
        anyhow::Result, Activity, LPNMarking, LabelledPetriNet, StochasticLabelledPetriNet,
        TransitionIndex,
    };

    macro_rules! semantics_for_lpn {
        ($t:ty) => {
            impl UnboundedSemantics for $t {
                type SemState = LPNMarking;

                fn is_final_state(&self, state: &LPNMarking) -> bool {
                    state.is_final()
                }

                fn get_initial_state(&self) -> Option<LPNMarking> {
                    self.get_initial_lpn_marking()
                }

                fn execute_transition(
                    &self,
                    state: &mut LPNMarking,
                    transition: TransitionIndex,
                ) -> Result<()> {
                    self.execute_transition(state, transition)
                }

                fn get_enabled_transitions(&self, state: &LPNMarking) -> Vec<TransitionIndex> {
                    self.get_enabled_transitions(state)
                }

                fn is_transition_silent(
                    &self,
                    transition: TransitionIndex,
                    _state: &<Self as UnboundedSemantics>::SemState,
                ) -> bool {
                    self.is_transition_silent(transition)
                }

                fn get_transition_activity(
                    &self,
                    transition: TransitionIndex,
                    _state: &<Self as UnboundedSemantics>::SemState,
                ) -> Option<Activity> {
                    self.transition_to_activity(transition)
                }
            }
        };
    }
    semantics_for_lpn!(LabelledPetriNet);
    semantics_for_lpn!(StochasticLabelledPetriNet);
}

mod bpmn {
    use crate::semantics::UnboundedSemantics;
    use ebi_objects::{
        anyhow::Result, ebi_bpmn::BPMNMarking, ebi_objects::labelled_petri_net::TransitionIndex,
        Activity, BusinessProcessModelAndNotation, StochasticBusinessProcessModelAndNotation,
    };

    macro_rules! semantics_for_bpmn {
        ($t:ty) => {
            impl UnboundedSemantics for $t {
                type SemState = BPMNMarking;

                fn get_initial_state(&self) -> Option<<Self as UnboundedSemantics>::SemState> {
                    self.get_initial_marking().unwrap()
                }

                fn execute_transition(
                    &self,
                    state: &mut <Self as UnboundedSemantics>::SemState,
                    transition: TransitionIndex,
                ) -> Result<()> {
                    self.execute_transition(state, transition)
                }

                fn is_final_state(&self, state: &<Self as UnboundedSemantics>::SemState) -> bool {
                    self.is_final_marking(state).unwrap()
                }

                fn is_transition_silent(
                    &self,
                    transition: TransitionIndex,
                    state: &<Self as UnboundedSemantics>::SemState,
                ) -> bool {
                    self.is_transition_silent(transition, state)
                }

                fn get_transition_activity(
                    &self,
                    transition: TransitionIndex,
                    state: &<Self as UnboundedSemantics>::SemState,
                ) -> Option<Activity> {
                    self.get_transition_activity(transition, state)
                }

                fn get_enabled_transitions(
                    &self,
                    state: &<Self as UnboundedSemantics>::SemState,
                ) -> Vec<TransitionIndex> {
                    self.get_enabled_transitions(state).unwrap()
                }
            }
        };
    }

    semantics_for_bpmn!(BusinessProcessModelAndNotation);
    semantics_for_bpmn!(StochasticBusinessProcessModelAndNotation);
}

mod tree {
    use crate::semantics::UnboundedSemantics;
    use ebi_objects::{
        anyhow::Result, Activity, ProcessTree, StochasticProcessTree, TransitionIndex, TreeMarking,
    };

    macro_rules! semantics_for_tree {
        ($t:ty, $p:path) => {
            pastey::paste! {
                impl UnboundedSemantics for $t {
                    type SemState = TreeMarking;

                    fn get_initial_state(&self) -> Option<<Self as UnboundedSemantics>::SemState> {
                        ebi_objects::ebi_objects::[< $p >]::semantics::get_initial_state(self)
                    }

                    fn execute_transition(
                        &self,
                        state: &mut <Self as UnboundedSemantics>::SemState,
                        transition: TransitionIndex,
                    ) -> Result<()> {
                        if cfg!(test) {
                            ebi_objects::ebi_objects::[< $p >]::semantics::execute_transition(self, state, transition)
                        } else {
                            ebi_objects::ebi_objects::[< $p >]::semantics::execute_transition_unchecked(self, state, transition);
                            Ok(())
                        }
                    }

                    fn is_final_state(&self, state: &<Self as UnboundedSemantics>::SemState) -> bool {
                        ebi_objects::ebi_objects::[< $p >]::semantics::is_final_state(self, state)
                    }

                    fn is_transition_silent(
                        &self,
                        transition: TransitionIndex,
                        state: &<Self as UnboundedSemantics>::SemState,
                    ) -> bool {
                        self.get_transition_activity(transition, state).is_none()
                    }

                    fn get_transition_activity(
                        &self,
                        transition: TransitionIndex,
                        _state: &<Self as UnboundedSemantics>::SemState,
                    ) -> Option<Activity> {
                        ebi_objects::ebi_objects::[< $p >]::semantics::get_transition_activity(self, transition)
                    }

                    fn get_enabled_transitions(
                        &self,
                        state: &<Self as UnboundedSemantics>::SemState,
                    ) -> Vec<TransitionIndex> {
                        ebi_objects::ebi_objects::[< $p >]::semantics::get_enabled_transitions(self, state)
                    }
                }
            }
        };
    }
    semantics_for_tree!(ProcessTree, process_tree);
    semantics_for_tree!(StochasticProcessTree, stochastic_process_tree);
}

mod automata {
    use crate::semantics::UnboundedSemantics;
    use ebi_objects::{
        anyhow::{anyhow, Result},
        ebi_objects::labelled_petri_net::TransitionIndex,
        Activity, AutomatonSemantics, AutomatonState, DeterministicFiniteAutomaton,
        DirectlyFollowsGraph, DirectlyFollowsModel, NondeterministicFiniteAutomaton,
        StochasticDeterministicFiniteAutomaton, StochasticDirectlyFollowsModel,
        StochasticNondeterministicFiniteAutomaton,
    };

    macro_rules! semantics_for_aut {
        ($t:ty) => {
            impl UnboundedSemantics for $t {
                type SemState = AutomatonState;

                fn get_initial_state(&self) -> Option<<Self as UnboundedSemantics>::SemState> {
                    AutomatonSemantics::initial_state(self)
                }

                fn execute_transition(
                    &self,
                    state: &mut <Self as UnboundedSemantics>::SemState,
                    transition: TransitionIndex,
                ) -> Result<()> {
                    *state = self
                        .transition_2_target(transition)
                        .ok_or_else(|| anyhow!("Non-existing state."))?;
                    Ok(())
                }

                fn is_final_state(&self, state: &<Self as UnboundedSemantics>::SemState) -> bool {
                    AutomatonSemantics::is_state_final(self, *state)
                }

                fn is_transition_silent(
                    &self,
                    transition: TransitionIndex,
                    _state: &<Self as UnboundedSemantics>::SemState,
                ) -> bool {
                    AutomatonSemantics::is_transition_silent(self, transition)
                }

                fn get_transition_activity(
                    &self,
                    transition: TransitionIndex,
                    _state: &<Self as UnboundedSemantics>::SemState,
                ) -> Option<Activity> {
                    AutomatonSemantics::transition_2_activity(self, transition)
                }

                fn get_enabled_transitions(
                    &self,
                    state: &<Self as UnboundedSemantics>::SemState,
                ) -> Vec<TransitionIndex> {
                    AutomatonSemantics::outgoing_transitions(self, *state)
                }
            }
        };
    }

    semantics_for_aut!(DeterministicFiniteAutomaton);
    semantics_for_aut!(DirectlyFollowsGraph);
    semantics_for_aut!(StochasticDeterministicFiniteAutomaton);
    semantics_for_aut!(StochasticNondeterministicFiniteAutomaton);
    semantics_for_aut!(DirectlyFollowsModel);
    semantics_for_aut!(StochasticDirectlyFollowsModel);
    semantics_for_aut!(NondeterministicFiniteAutomaton);
}

mod powl {
    use crate::semantics::UnboundedSemantics;
    use ebi_objects::{
        anyhow::Result,
        ebi_objects::{
            labelled_petri_net::TransitionIndex,
            partially_ordered_workflow_language::PartiallyOrderedWorkflowLanguage,
        },
        Activity, TreeMarking,
    };

    /// In the space of transitions, every node has three transitions:
    /// - one silent that starts the node,
    /// - one that executes the node, and
    /// - one silent that finishes it.
    impl UnboundedSemantics for PartiallyOrderedWorkflowLanguage {
        type SemState = TreeMarking;

        fn get_initial_state(&self) -> Option<<Self as UnboundedSemantics>::SemState> {
            ebi_objects::ebi_objects::partially_ordered_workflow_language::semantics::get_initial_state(
            self,
        )
        }

        /// Strategy: do not perform any checking and just update the current node as requested.
        /// However, do not
        fn execute_transition(
            &self,
            state: &mut <Self as UnboundedSemantics>::SemState,
            transition: TransitionIndex,
        ) -> Result<()> {
            ebi_objects::ebi_objects::partially_ordered_workflow_language::semantics::execute_transition(
            self, state, transition,
        )
        }

        fn is_final_state(&self, state: &<Self as UnboundedSemantics>::SemState) -> bool {
            ebi_objects::ebi_objects::partially_ordered_workflow_language::semantics::is_final_state(
                self, state,
            )
        }

        fn is_transition_silent(
            &self,
            transition: TransitionIndex,
            _state: &<Self as UnboundedSemantics>::SemState,
        ) -> bool {
            ebi_objects::ebi_objects::partially_ordered_workflow_language::semantics::is_transition_silent(self, transition)
        }

        fn get_transition_activity(
            &self,
            transition: TransitionIndex,
            _state: &<Self as UnboundedSemantics>::SemState,
        ) -> Option<Activity> {
            ebi_objects::ebi_objects::partially_ordered_workflow_language::semantics::get_transition_activity(self, transition)
        }

        fn get_enabled_transitions(
            &self,
            state: &<Self as UnboundedSemantics>::SemState,
        ) -> Vec<TransitionIndex> {
            ebi_objects::ebi_objects::partially_ordered_workflow_language::semantics::get_enabled_transitions(self, state)
        }
    }
}

mod fspolang {
    use crate::semantics::UnboundedSemantics;
    use ebi_objects::{
        anyhow::Result, ebi_objects::finite_stochastic_partially_ordered_language,
        ebi_objects::labelled_petri_net::TransitionIndex, Activity,
        FiniteStochasticPartiallyOrderedLanguage, FspolangMarking,
    };

    impl UnboundedSemantics for FiniteStochasticPartiallyOrderedLanguage {
        type SemState = FspolangMarking;

        fn get_initial_state(&self) -> Option<<Self as UnboundedSemantics>::SemState> {
            finite_stochastic_partially_ordered_language::semantics::get_initial_state(self)
        }

        fn execute_transition(
            &self,
            state: &mut <Self as UnboundedSemantics>::SemState,
            transition: TransitionIndex,
        ) -> Result<()> {
            finite_stochastic_partially_ordered_language::semantics::execute_transition(
                self, state, transition,
            )
        }

        fn is_final_state(&self, state: &<Self as UnboundedSemantics>::SemState) -> bool {
            finite_stochastic_partially_ordered_language::semantics::is_final_state(state)
        }

        fn is_transition_silent(
            &self,
            transition: TransitionIndex,
            state: &<Self as UnboundedSemantics>::SemState,
        ) -> bool {
            finite_stochastic_partially_ordered_language::semantics::is_transition_silent(
                self, transition, state,
            )
        }

        fn get_transition_activity(
            &self,
            transition: TransitionIndex,
            state: &<Self as UnboundedSemantics>::SemState,
        ) -> Option<Activity> {
            finite_stochastic_partially_ordered_language::semantics::get_transition_activity(
                self, transition, state,
            )
        }

        fn get_enabled_transitions(
            &self,
            state: &<Self as UnboundedSemantics>::SemState,
        ) -> Vec<TransitionIndex> {
            finite_stochastic_partially_ordered_language::semantics::get_enabled_transitions(
                self, state,
            )
        }
    }
}

mod lang {
    use crate::semantics::UnboundedSemantics;
    use ebi_objects::{FiniteLanguage, FiniteStochasticLanguage, LangState};

    macro_rules! semantics_for_lang {
        ($t:ty, $p:path) => {
            pastey::paste! {
                impl UnboundedSemantics for $t {
                    type SemState = LangState;

                    fn get_initial_state(&self) -> Option<<Self as UnboundedSemantics>::SemState> {
                        ebi_objects::ebi_objects::[< $p >]::semantics::get_initial_state(self)
                    }

                    fn execute_transition(
                        &self,
                        state: &mut <Self as UnboundedSemantics>::SemState,
                        transition: ebi_objects::TransitionIndex,
                    ) -> ebi_objects::anyhow::Result<()> {
                        Ok(ebi_objects::ebi_objects::[< $p >]::semantics::execute_transition(state, transition))
                    }

                    fn is_final_state(&self, state: &<Self as UnboundedSemantics>::SemState) -> bool {
                        ebi_objects::ebi_objects::[< $p >]::semantics::is_final_state(self, state)
                    }

                    fn is_transition_silent(
                        &self,
                        _transition: ebi_objects::TransitionIndex,
                        state: &<Self as UnboundedSemantics>::SemState,
                    ) -> bool {
                        ebi_objects::ebi_objects::[< $p >]::semantics::is_transition_silent(state)
                    }

                    fn get_transition_activity(
                        &self,
                        _transition: ebi_objects::TransitionIndex,
                        state: &<Self as UnboundedSemantics>::SemState,
                    ) -> Option<ebi_objects::Activity> {
                        ebi_objects::ebi_objects::[< $p >]::semantics::get_transition_activity(self, state)
                    }

                    fn get_enabled_transitions(
                        &self,
                        state: &<Self as UnboundedSemantics>::SemState,
                    ) -> Vec<ebi_objects::TransitionIndex> {
                        ebi_objects::ebi_objects::[< $p >]::semantics::get_enabled_transitions(self, state)
                    }
                }
            }
        };
    }
    semantics_for_lang!(FiniteLanguage, finite_language);
    semantics_for_lang!(FiniteStochasticLanguage, finite_stochastic_language);
}

#[cfg(test)]
mod test {
    use crate::semantics::{StochasticSemantics, UnboundedSemantics};
    use ebi_objects::{
        ebi_arithmetic::{Fraction, One},
        DirectlyFollowsGraph, HasActivityKey, LabelledPetriNet, PartiallyOrderedWorkflowLanguage,
        ProcessTree, StochasticLabelledPetriNet, StochasticProcessTree,
    };
    use std::fs;

    #[test]
    fn slpn_empty() {
        let fin = fs::read_to_string("testfiles/empty.slpn").unwrap();
        let lpn = fin.parse::<StochasticLabelledPetriNet>().unwrap();

        let state = lpn.get_initial_state().unwrap();
        assert_eq!(lpn.get_enabled_transitions(&state).len(), 0);
    }

    #[test]
    fn lpn_empty() {
        let fin = fs::read_to_string("testfiles/empty.lpn").unwrap();
        let lpn = fin.parse::<LabelledPetriNet>().unwrap();

        let state = lpn.get_initial_state().unwrap();
        assert_eq!(lpn.get_enabled_transitions(&state).len(), 0);
    }

    // test is too time-consuming
    // #[test]
    // fn hospital_log() {
    //     let fin = fs::read_to_string("SplitMiner0104_hospital_train_fold1.pnml").unwrap();
    //     let pnml = fin.parse::<PetriNetMarkupLanguage>().unwrap();
    //     let lpn = LabelledPetriNet::from(pnml);

    //     println!("{:?}", lpn.activity_key);
    //     let state = lpn.get_initial_state().unwrap();
    //     for transition in lpn.get_enabled_transitions(&state) {
    //         println!("{:?}", lpn.get_transition_label(transition));
    //     }

    //     let fin2 = fs::read_to_string("hospital_train_fold1.slang").unwrap();
    //     let slang: FiniteStochasticLanguage = fin2.parse::<FiniteStochasticLanguage>().unwrap();

    //     let mut lpn = lpn.to_semantics_trait();
    //     println!("{}", lpn.align_stochastic_language(Box::new(slang)).unwrap());
    // }

    #[test]
    fn tree_semantics() {
        let fin = fs::read_to_string("testfiles/aa.ptree").unwrap();
        let tree = fin.parse::<ProcessTree>().unwrap();
        let mut state = tree.get_initial_state().unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), vec![0]);

        tree.execute_transition(&mut state, 0).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), vec![1]);

        tree.execute_transition(&mut state, 1).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), vec![2]);
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 2).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), Vec::<usize>::new());
        assert!(tree.is_final_state(&state));
    }

    #[test]
    fn tree_semantics_2() {
        let fin = fs::read_to_string("testfiles/aa-ab-ba.ptree").unwrap();
        let tree = fin.parse::<ProcessTree>().unwrap();
        let mut state = tree.get_initial_state().unwrap();
        assert_eq!(tree.get_enabled_transitions(&state), vec![0, 2]);
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 2).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), vec![3, 4]);
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 3).unwrap();
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 5).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), Vec::<usize>::new());
        assert!(tree.is_final_state(&state));
    }

    #[test]
    fn tree_semantics_3() {
        let fin = fs::read_to_string("testfiles/all_operators.ptree").unwrap();
        let tree = fin.parse::<ProcessTree>().unwrap();

        let mut state = tree.get_initial_state().unwrap();

        assert_eq!(
            tree.get_enabled_transitions(&state),
            vec![0, 2, 3, 5, 6, 8, 9]
        );
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 2).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), vec![3, 5, 6, 8, 9]);
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 3).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), vec![4, 5, 6, 8, 9]);
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 6).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), vec![4, 7, 8, 9]);
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 8).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), vec![4, 7, 9]);
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 7).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), vec![4, 5, 9]);
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 5).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), vec![4, 9, 10]);
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 4).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), vec![3, 9]);
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 3).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), vec![4, 9, 10]);
        assert!(!tree.is_final_state(&state));

        tree.execute_transition(&mut state, 10).unwrap();

        assert_eq!(tree.get_enabled_transitions(&state), Vec::<usize>::new());
        assert!(tree.is_final_state(&state));
    }

    #[test]
    fn ptree_empty() {
        //without carriage return at first line
        let fin = fs::read_to_string("testfiles/empty.ptree").unwrap();
        let tree = fin.parse::<ProcessTree>().unwrap();
        assert!(tree.get_initial_state().is_none());

        //with carriage return at first line
        let fin = fs::read_to_string("testfiles/empty_2.ptree").unwrap();
        let tree = fin.parse::<ProcessTree>().unwrap();
        assert!(tree.get_initial_state().is_none());

        let _ = Into::<LabelledPetriNet>::into(tree);
    }

    #[test]
    fn stree() {
        let fin = fs::read_to_string("testfiles/seq(a-xor(b-c)).sptree").unwrap();
        let tree = fin.parse::<StochasticProcessTree>().unwrap();

        let mut state = tree.get_initial_state().unwrap();
        assert_eq!(tree.get_enabled_transitions(&state), vec![0]);
        assert!(!tree.is_final_state(&state));

        assert_eq!(
            tree.get_total_weight_of_enabled_transitions(&state)
                .unwrap(),
            Fraction::one()
        );
        assert_eq!(
            tree.get_transition_weight(&state, 0).unwrap(),
            &Fraction::one()
        );

        assert!(tree.execute_transition(&mut state, 0).is_ok());

        assert_eq!(tree.get_enabled_transitions(&state), vec![1, 2]);
        assert!(!tree.is_final_state(&state));
        assert_eq!(
            tree.get_total_weight_of_enabled_transitions(&state)
                .unwrap(),
            Fraction::from(3)
        );

        assert!(tree.execute_transition(&mut state, 1).is_ok());

        assert_eq!(tree.get_enabled_transitions(&state), vec![3]);
        assert!(!tree.is_final_state(&state));
        assert_eq!(
            tree.get_total_weight_of_enabled_transitions(&state)
                .unwrap(),
            Fraction::from(4)
        );
        assert_eq!(
            tree.get_transition_weight(&state, 3).unwrap(),
            &Fraction::from(4)
        );

        assert!(tree.execute_transition(&mut state, 3).is_ok());
        assert!(tree.is_final_state(&state));
        assert!(tree.get_enabled_transitions(&state).is_empty());
    }

    #[cfg(test)]
    macro_rules! assert_execute_expect {
        ($tree:ident, $state:ident, $t:expr, $e:expr) => {
            println!("execute {} {}", ::std::stringify!($t), $t);
            assert!($tree.get_enabled_transitions(&$state).contains(&$t));
            $tree.execute_transition(&mut $state, $t).unwrap();
            println!("state {}\n", $state);
            assert_eq!($tree.get_enabled_transitions(&$state), $e);
        };
    }

    #[test]
    fn dfg_semantics() {
        let fin = fs::read_to_string("testfiles/bpic12-a.xes.gz-dfg.dfg").unwrap();
        let mut dfg = fin.parse::<DirectlyFollowsGraph>().unwrap();

        // let fin2 = fs::read_to_string("testfiles/bpic12-a-sample.slang").unwrap();
        // let mut slang = fin2.parse::<FiniteStochasticLanguage>().unwrap();

        // dfg.translate_using_activity_key(slang.activity_key_mut());

        let a_submitted = dfg.activity_key_mut().label_to_activity("A_SUBMITTED");
        let a_partlysubmitted = dfg
            .activity_key_mut()
            .label_to_activity("A_PARTLYSUBMITTED");

        println!("{:?}", dfg.activity_key);
        println!("node_2_activity  {:?}", dfg.state_2_activity);
        println!(
            "start activities {:?}",
            dfg.start_activities().collect::<Vec<_>>()
        );

        let mut state = dfg.get_initial_state().unwrap();
        println!("state {}\n", state);
        assert_eq!(dfg.get_enabled_transitions(&state), [16]);
        assert_eq!(
            dfg.get_transition_activity(16, &state).unwrap(),
            a_submitted
        );

        assert_execute_expect!(dfg, state, 16, [0]);
        assert_eq!(
            dfg.get_transition_activity(0, &state).unwrap(),
            a_partlysubmitted
        );
    }

    #[test]
    fn powl_sem_a() {
        let fin = fs::read_to_string("testfiles/a.powl").unwrap();
        let powl = fin.parse::<PartiallyOrderedWorkflowLanguage>().unwrap();

        let mut state = powl.get_initial_state().unwrap();
        let a = Some(powl.activity_key().try_label_to_activity("a").unwrap());

        assert_eq!(powl.get_enabled_transitions(&state), vec![0]);
        assert!(powl.is_transition_silent(0, &state));

        powl.execute_transition(&mut state, 0).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![1]);
        assert_eq!(powl.get_transition_activity(1, &state), a);
        assert!(!powl.is_final_state(&state));

        powl.execute_transition(&mut state, 1).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![2]);
        assert!(powl.is_transition_silent(2, &state));
        assert!(!powl.is_final_state(&state));

        powl.execute_transition(&mut state, 2).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), Vec::<usize>::new());
        assert!(powl.is_final_state(&state));
    }

    #[test]
    fn powl_sem_a_skippable() {
        let fin = fs::read_to_string("testfiles/a_skippable.powl").unwrap();
        let powl = fin.parse::<PartiallyOrderedWorkflowLanguage>().unwrap();

        let mut state = powl.get_initial_state().unwrap();
        let a = Some(powl.activity_key().try_label_to_activity("a").unwrap());

        assert_eq!(powl.get_enabled_transitions(&state), vec![0]);
        assert!(powl.is_transition_silent(0, &state));

        powl.execute_transition(&mut state, 0).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![1, 2]);
        assert_eq!(powl.get_transition_activity(1, &state), a);
        assert!(!powl.is_final_state(&state));

        powl.execute_transition(&mut state, 1).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![2]);
        assert!(powl.is_transition_silent(2, &state));
        assert!(!powl.is_final_state(&state));

        powl.execute_transition(&mut state, 2).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), Vec::<usize>::new());
        assert!(powl.is_final_state(&state));
    }

    #[test]
    fn powl_sem_or_a_b() {
        let fin = fs::read_to_string("testfiles/or_a_b.powl").unwrap();
        let powl = fin.parse::<PartiallyOrderedWorkflowLanguage>().unwrap();

        let mut state = powl.get_initial_state().unwrap();
        let b = Some(powl.activity_key().try_label_to_activity("b").unwrap());

        assert_eq!(powl.get_enabled_transitions(&state), vec![0]);
        assert!(powl.is_transition_silent(0, &state));

        //start choice
        powl.execute_transition(&mut state, 0).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![1]);
        assert!(powl.is_transition_silent(1, &state));
        assert!(!powl.is_final_state(&state));

        //execute choice
        powl.execute_transition(&mut state, 1).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![3, 6]);
        assert!(powl.is_transition_silent(3, &state));
        assert!(powl.is_transition_silent(6, &state));
        assert!(!powl.is_final_state(&state));

        //start executing b
        powl.execute_transition(&mut state, 6).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![7]);
        assert_eq!(powl.get_transition_activity(7, &state), b);
        assert!(!powl.is_final_state(&state));

        //execute b
        powl.execute_transition(&mut state, 7).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![8]);
        assert!(powl.is_transition_silent(8, &state));
        assert!(!powl.is_final_state(&state));

        //close b
        powl.execute_transition(&mut state, 8).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![2]);
        assert!(powl.is_transition_silent(2, &state));
        assert!(!powl.is_final_state(&state));

        //close or
        powl.execute_transition(&mut state, 2).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), Vec::<usize>::new());
        assert!(powl.is_final_state(&state));
    }

    #[test]
    fn powl_sem_and_a_b() {
        let fin = fs::read_to_string("testfiles/and_a_b.powl").unwrap();
        let powl = fin.parse::<PartiallyOrderedWorkflowLanguage>().unwrap();

        let mut state = powl.get_initial_state().unwrap();
        let a = Some(powl.activity_key().try_label_to_activity("a").unwrap());
        let b = Some(powl.activity_key().try_label_to_activity("b").unwrap());

        assert_eq!(powl.get_enabled_transitions(&state), vec![0]);
        assert!(powl.is_transition_silent(0, &state));

        //start and
        powl.execute_transition(&mut state, 0).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![1]);
        assert!(powl.is_transition_silent(1, &state));
        assert!(!powl.is_final_state(&state));

        //execute and
        powl.execute_transition(&mut state, 1).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![3]);
        assert!(powl.is_transition_silent(3, &state));
        assert!(!powl.is_final_state(&state));

        //start a
        powl.execute_transition(&mut state, 3).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![4]);
        assert_eq!(powl.get_transition_activity(4, &state), a);
        assert!(!powl.is_final_state(&state));

        //execute a
        powl.execute_transition(&mut state, 4).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![5]);
        assert!(powl.is_transition_silent(5, &state));
        assert!(!powl.is_final_state(&state));

        //close a
        powl.execute_transition(&mut state, 5).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![6]);
        assert!(powl.is_transition_silent(6, &state));
        assert!(!powl.is_final_state(&state));

        //start b
        powl.execute_transition(&mut state, 6).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![7]);
        assert_eq!(powl.get_transition_activity(7, &state), b);
        assert!(!powl.is_final_state(&state));

        //execute b
        powl.execute_transition(&mut state, 7).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![8]);
        assert!(powl.is_transition_silent(8, &state));
        assert!(!powl.is_final_state(&state));

        //close b
        powl.execute_transition(&mut state, 8).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![2]);
        assert!(powl.is_transition_silent(2, &state));
        assert!(!powl.is_final_state(&state));

        //close and
        powl.execute_transition(&mut state, 2).unwrap();

        assert!(powl.is_final_state(&state));
    }

    #[test]
    fn powl_sem_loop_a_b() {
        let fin = fs::read_to_string("testfiles/loop(a,b).powl").unwrap();
        let powl = fin.parse::<PartiallyOrderedWorkflowLanguage>().unwrap();

        let mut state = powl.get_initial_state().unwrap();
        let a = Some(powl.activity_key().try_label_to_activity("a").unwrap());
        let b = Some(powl.activity_key().try_label_to_activity("b").unwrap());

        assert_eq!(powl.get_enabled_transitions(&state), vec![0]);
        assert!(powl.is_transition_silent(0, &state));

        //start or
        powl.execute_transition(&mut state, 0).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![1]);
        assert!(powl.is_transition_silent(1, &state));
        assert!(!powl.is_final_state(&state));

        //execute or
        powl.execute_transition(&mut state, 1).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![3]);
        assert!(powl.is_transition_silent(3, &state));
        assert!(!powl.is_final_state(&state));

        //start a
        powl.execute_transition(&mut state, 3).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![4]);
        assert_eq!(powl.get_transition_activity(4, &state), a);
        assert!(!powl.is_final_state(&state));

        //execute a
        powl.execute_transition(&mut state, 4).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![5]);
        assert!(powl.is_transition_silent(5, &state));
        assert!(!powl.is_final_state(&state));

        //close a
        powl.execute_transition(&mut state, 5).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![2, 6]);
        assert!(!powl.is_final_state(&state));
        assert!(powl.is_transition_silent(6, &state));

        //start b
        powl.execute_transition(&mut state, 6).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![7]);
        assert!(!powl.is_final_state(&state));
        assert_eq!(powl.get_transition_activity(7, &state), b);

        //execute b
        powl.execute_transition(&mut state, 7).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![8]);
        assert!(!powl.is_final_state(&state));
        assert!(powl.is_transition_silent(8, &state));

        //close b
        powl.execute_transition(&mut state, 8).unwrap();

        assert_eq!(powl.get_enabled_transitions(&state), vec![3]);
        assert!(!powl.is_final_state(&state));
        assert!(powl.is_transition_silent(3, &state));

        //execute a
        powl.execute_transition(&mut state, 3).unwrap();
    }
}
