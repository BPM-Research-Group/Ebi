use crate::semantics::semantics_trait::Semantics;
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
impl Semantics for PartiallyOrderedWorkflowLanguage {
    type SemState = TreeMarking;

    fn get_initial_state(&self) -> Option<<Self as Semantics>::SemState> {
        ebi_objects::ebi_objects::partially_ordered_workflow_language::semantics::get_initial_state(
            self,
        )
    }

    /// Strategy: do not perform any checking and just update the current node as requested.
    /// However, do not
    fn execute_transition(
        &self,
        state: &mut <Self as Semantics>::SemState,
        transition: TransitionIndex,
    ) -> Result<()> {
        ebi_objects::ebi_objects::partially_ordered_workflow_language::semantics::execute_transition(
            self, state, transition,
        )
    }

    fn is_final_state(&self, state: &<Self as Semantics>::SemState) -> bool {
        ebi_objects::ebi_objects::partially_ordered_workflow_language::semantics::is_final_state(
            self, state,
        )
    }

    fn is_transition_silent(
        &self,
        transition: TransitionIndex,
        _state: &<Self as Semantics>::SemState,
    ) -> bool {
        ebi_objects::ebi_objects::partially_ordered_workflow_language::semantics::is_transition_silent(self, transition)
    }

    fn get_transition_activity(
        &self,
        transition: TransitionIndex,
        _state: &<Self as Semantics>::SemState,
    ) -> Option<Activity> {
        ebi_objects::ebi_objects::partially_ordered_workflow_language::semantics::get_transition_activity(self, transition)
    }

    fn get_enabled_transitions(
        &self,
        state: &<Self as Semantics>::SemState,
    ) -> Vec<TransitionIndex> {
        ebi_objects::ebi_objects::partially_ordered_workflow_language::semantics::get_enabled_transitions(self, state)
    }
}

#[cfg(test)]

mod tests {
    use crate::semantics::semantics_trait::Semantics;
    use ebi_objects::{
        ebi_objects::partially_ordered_workflow_language::PartiallyOrderedWorkflowLanguage,
        HasActivityKey,
    };
    use std::fs;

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
