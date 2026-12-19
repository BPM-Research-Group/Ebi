use crate::semantics::UnboundedSemantics;
use ebi_objects::{
    tau, DeterministicFiniteAutomaton, HasActivityKey, ProcessTree, TreeNode, TreeOperator,
};

/// Discover a flower model.
///
/// Implementations may rely on the [ebi_objects::ActivityKey] being set properly. That is, a flower model will be returned that contains all -declared- activities, even if they are not used in the model, not reachable, or .. .
pub trait DiscoverNonStochasticFlower<T> {
    /// Returns a flower model.
    fn mine_flower_model(&self) -> T;
}

/// This implementation relies on the [crate::ActivityKey] being set properly. That is, a flower model will be returned that contains all -declared- activities, even if they are not used in the model, not reachable, or .. .
impl<T> DiscoverNonStochasticFlower<DeterministicFiniteAutomaton> for T
where
    T: HasActivityKey + ?Sized,
{
    /// This method relies on the activityKey being set properly. That is, a flower model will be returned that contains all -declared- activities, even if they are not used in the model, not reachable, or .. .
    fn mine_flower_model(&self) -> DeterministicFiniteAutomaton {
        let mut result = DeterministicFiniteAutomaton::default();
        result.set_activity_key(self.activity_key().clone());
        let state = result.get_initial_state().unwrap();
        result.set_final_state(state, true);

        let activities = result
            .activity_key()
            .activities()
            .copied()
            .collect::<Vec<_>>();

        for activity in activities {
            result.add_transition(state, activity, state).unwrap();
        }

        result
    }
}

/// This implementation relies on the [ebi_objects::ActivityKey] being set properly. That is, a flower model will be returned that contains all -declared- activities, even if they are not used in the model, not reachable, or .. .
impl<T> DiscoverNonStochasticFlower<ProcessTree> for T
where
    T: HasActivityKey + ?Sized,
{
    /// This method relies on the activityKey being set properly. That is, a flower model will be returned that contains all -declared- activities, even if they are not used in the model, not reachable, or .. .
    fn mine_flower_model(&self) -> ProcessTree {
        let activity_key = self.activity_key().clone();
        let activities = activity_key.activities().copied().collect::<Vec<_>>();

        if activities.is_empty() {
            return tau!();
        }

        let mut tree = vec![
            TreeNode::Operator(TreeOperator::Loop, activities.len() + 1),
            TreeNode::Tau,
        ];
        tree.append(
            &mut activities
                .iter()
                .map(|a| TreeNode::Activity(*a))
                .collect::<Vec<_>>(),
        );

        ProcessTree::new_unchecked(activity_key, tree)
    }
}
