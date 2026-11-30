use crate::{
    ebi_framework::displayable::Displayable,
    ebi_traits::{
        EbiTraitBoundedSemantics, EbiTraitEventLog, EbiTraitEventLogEventAttributes,
        EbiTraitEventLogTraceAttributes, EbiTraitFiniteLanguage, EbiTraitFiniteStochasticLanguage,
    },
    semantics::bounded_semantics::bounded_semantics_trait::BoundedSemantics,
};
use ebi_objects::{
    EventLog, EventLogCsv, EventLogEventAttributes, EventLogOcel, EventLogTraceAttributes,
    EventLogXes, FiniteLanguage, FiniteStochasticLanguage,
    FiniteStochasticPartiallyOrderedLanguage, IntoRefTraceIterator, IntoTraceIterator, ProcessTree,
    StochasticProcessTree, TreeNode, TreeOperator,
};
use std::collections::{HashSet, VecDeque};

/// Computes whether the struct can express or has the empty trace with state space exploration.
///
/// If [HasEmptyTraces] is available, that is probably quicker.
pub trait HasEmptyTracesInStateSpace {
    /// Returns whether the state space contains the empty trace.
    ///
    /// If [HasEmptyTraces] is available, that is probably quicker.
    fn has_empty_traces_in_state_space(&self) -> bool;
}

/// Computes whether the struct can express or has the empty traces.
///
/// This is preferable over [HasEmptyTracesInStateSpace].
pub trait HasEmptyTraces {
    /// Returns whether the struct can express or has the empty trace.
    fn has_empty_traces(&self) -> bool;
}

macro_rules! tree {
    ($t:ty, $name:expr) => {
        pastey::paste! {
            impl HasEmptyTraces for $t {
                fn has_empty_traces(&self) -> bool {
                    if self.is_empty() {
                        false
                    } else {
                        [<has_empty_traces_node_ $name >](self, 0)
                    }
                }
            }

            pub fn [<has_empty_traces_node_ $name >] (tree: &$t, node: usize) -> bool {
                match tree[node] {
                    TreeNode::Tau => true,
                    TreeNode::Activity(_) => false,
                    TreeNode::Operator(TreeOperator::Xor, _)
                    | TreeNode::Operator(TreeOperator::Or, _) => tree
                        .children(node)
                        .any(|node| [<has_empty_traces_node_ $name >](tree, node)),
                    TreeNode::Operator(TreeOperator::Concurrent, _)
                    | TreeNode::Operator(TreeOperator::Sequence, _)
                    | TreeNode::Operator(TreeOperator::Interleaved, _) => tree
                        .children(node)
                        .all(|node| [<has_empty_traces_node_ $name >](tree, node)),
                    TreeNode::Operator(TreeOperator::Loop, _) => {
                        [<has_empty_traces_node_ $name >](tree, tree.get_child(node, 0))
                    }
                }
            }
        }
    };
}

tree!(ProcessTree, process_tree);
tree!(StochasticProcessTree, stochastic_process_tree);

macro_rules! log {
    ($t:ty) => {
        impl HasEmptyTraces for $t {
            fn has_empty_traces(&self) -> bool {
                self.iter_traces().any(|trace| trace.is_empty())
            }
        }
    };
}

log!(EventLog);
log!(EventLogCsv);
log!(EventLogOcel);
log!(EventLogXes);
log!(EventLogEventAttributes);
log!(EventLogTraceAttributes);
log!(FiniteLanguage);
log!(FiniteStochasticLanguage);
log!(FiniteStochasticPartiallyOrderedLanguage);
log!(dyn EbiTraitEventLog);
log!(dyn EbiTraitFiniteLanguage);
log!(dyn EbiTraitFiniteStochasticLanguage);
log!(dyn EbiTraitEventLogEventAttributes);
log!(dyn EbiTraitEventLogTraceAttributes);

impl HasEmptyTracesInStateSpace for EbiTraitBoundedSemantics {
    fn has_empty_traces_in_state_space(&self) -> bool {
        match self {
            EbiTraitBoundedSemantics::AutomatonState(sem) => sem.has_empty_traces_in_state_space(),
            EbiTraitBoundedSemantics::FspolangMarking(sem) => sem.has_empty_traces_in_state_space(),
            EbiTraitBoundedSemantics::TreeMarking(sem) => sem.has_empty_traces_in_state_space(),
            EbiTraitBoundedSemantics::Usize(sem) => sem.has_empty_traces_in_state_space(),
        }
    }
}

impl<T, State> HasEmptyTracesInStateSpace for T
where
    T: BoundedSemantics<SemState = State> + Send + Sync + ?Sized,
    State: Displayable,
{
    fn has_empty_traces_in_state_space(&self) -> bool {
        // For defensive purposes, we traverse all state spaces (some automata may have explicit and implicit termination).

        if let Some(initial_state) = self.get_initial_state() {
            let mut queue = VecDeque::default();
            let mut visited = HashSet::new();
            queue.push_back(initial_state.clone());
            visited.insert(initial_state);
            while let Some(state) = queue.pop_front() {
                if self.is_final_state(&state) {
                    return true;
                }
                queue.extend(
                    self.get_enabled_transitions(&state)
                        .iter()
                        .filter(|transition| self.is_transition_silent(**transition, &state))
                        .map(|transition| {
                            let mut new_state = state.clone();
                            self.execute_transition(&mut new_state, *transition)
                                .unwrap();
                            new_state
                        })
                        .filter(|state| visited.insert(state.clone())),
                );
            }
            false
        } else {
            false
        }
    }
}
