use crate::{
    ebi_traits::{
        EbiTraitBoundedSemantics, EbiTraitEventLog, EbiTraitEventLogEventAttributes,
        EbiTraitEventLogTraceAttributes,
    },
    semantics::UnboundedSemantics,
};
use ebi_objects::{
    ebi_arithmetic::Signed, DeterministicFiniteAutomaton, DirectlyFollowsGraph,
    DirectlyFollowsModel, EventLog, EventLogCsv, EventLogEventAttributes, EventLogOcel,
    EventLogTraceAttributes, EventLogXes, FiniteLanguage, FiniteStochasticLanguage,
    FiniteStochasticPartiallyOrderedLanguage, IntoRefTraceIterator, IntoTraceIterator,
    NondeterministicFiniteAutomaton, PartiallyOrderedWorkflowLanguage, PowlNode, ProcessTree,
    StochasticDeterministicFiniteAutomaton, StochasticDirectlyFollowsModel,
    StochasticNondeterministicFiniteAutomaton, StochasticProcessTree, TreeNode, TreeOperator,
};
use std::collections::{HashSet, VecDeque};

/// Computes whether the struct can express or has the empty traces.
pub trait AnalyseNonStochasticHasEmptyTrace {
    /// Returns whether the struct can express or has the empty trace.
    fn has_empty_trace(&self) -> bool;
}

macro_rules! tree {
    ($t:ty, $name:expr) => {
        pastey::paste! {
            impl AnalyseNonStochasticHasEmptyTrace for $t {
                fn has_empty_trace(&self) -> bool {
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
    ($t:ty, $u:ident) => {
        impl AnalyseNonStochasticHasEmptyTrace for $t {
            fn has_empty_trace(&self) -> bool {
                $u::iter_traces(self).any(|trace| trace.is_empty())
            }
        }
    };
}

log!(EventLog, IntoRefTraceIterator);
log!(EventLogCsv, IntoTraceIterator);
log!(EventLogOcel, IntoTraceIterator);
log!(EventLogXes, IntoTraceIterator);
log!(EventLogEventAttributes, IntoRefTraceIterator);
log!(EventLogTraceAttributes, IntoRefTraceIterator);
log!(FiniteLanguage, IntoRefTraceIterator);
log!(FiniteStochasticLanguage, IntoRefTraceIterator);
log!(dyn EbiTraitEventLog, IntoRefTraceIterator);
log!(dyn EbiTraitEventLogEventAttributes, IntoRefTraceIterator);
log!(dyn EbiTraitEventLogTraceAttributes, IntoRefTraceIterator);

impl AnalyseNonStochasticHasEmptyTrace for EbiTraitBoundedSemantics {
    fn has_empty_trace(&self) -> bool {
        match self {
            EbiTraitBoundedSemantics::AutomatonState(sem) => sem.has_empty_trace(),
            EbiTraitBoundedSemantics::FspolangMarking(sem) => sem.has_empty_trace(),
            EbiTraitBoundedSemantics::TreeMarking(sem) => sem.has_empty_trace(),
        }
    }
}

macro_rules! aut {
    ($t:ty) => {
        impl AnalyseNonStochasticHasEmptyTrace for $t {
            fn has_empty_trace(&self) -> bool {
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
                                .filter(|transition| {
                                    self.is_transition_silent(**transition, &state)
                                })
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
    };
}
aut!(StochasticNondeterministicFiniteAutomaton);
aut!(NondeterministicFiniteAutomaton);

impl AnalyseNonStochasticHasEmptyTrace for DirectlyFollowsGraph {
    fn has_empty_trace(&self) -> bool {
        self.has_empty_traces()
    }
}

impl AnalyseNonStochasticHasEmptyTrace for DirectlyFollowsModel {
    fn has_empty_trace(&self) -> bool {
        self.empty_traces
    }
}

impl AnalyseNonStochasticHasEmptyTrace for StochasticDirectlyFollowsModel {
    fn has_empty_trace(&self) -> bool {
        self.empty_traces_weight.is_positive()
    }
}

impl AnalyseNonStochasticHasEmptyTrace for DeterministicFiniteAutomaton {
    fn has_empty_trace(&self) -> bool {
        self.initial_state
            .is_some_and(|state| self.final_states[state])
    }
}

impl AnalyseNonStochasticHasEmptyTrace for StochasticDeterministicFiniteAutomaton {
    fn has_empty_trace(&self) -> bool {
        self.initial_state
            .is_some_and(|state| self.terminating_probabilities[state].is_positive())
    }
}

impl AnalyseNonStochasticHasEmptyTrace for PartiallyOrderedWorkflowLanguage {
    fn has_empty_trace(&self) -> bool {
        if self.is_empty() {
            return false;
        }
        powl_has_empty_trace(self, 0)
    }
}

fn powl_has_empty_trace(powl: &PartiallyOrderedWorkflowLanguage, node: usize) -> bool {
    match &powl[node] {
        PowlNode::Activity {
            activity,
            skippable,
            ..
        } => *skippable || activity.is_none(),
        PowlNode::PartialOrder { skippable, .. } => {
            *skippable
                || powl
                    .get_children(node)
                    .all(|child| powl_has_empty_trace(powl, child))
        }
        PowlNode::ChoiceGraph {
            number_of_children,
            edges,
            start_children,
            end_children,
            skippable,
            ..
        } => {
            if *skippable {
                return true;
            }

            let mut reached_non_silent_children = vec![false; *number_of_children];
            let mut reached_and_traversed_silently = vec![false; *number_of_children];
            let mut queue = VecDeque::new();
            for start_child in start_children {
                if powl_has_empty_trace(powl, powl.get_child(node, *start_child)) {
                    reached_and_traversed_silently[*start_child] = true;
                    queue.push_back(start_child);
                } else {
                    reached_non_silent_children[*start_child] = true;
                }
            }

            // invariant: every child on the queue can be reached and traversed silently.

            while let Some(child) = queue.pop_front() {
                // if a child on the queue is an end child, we've found a silent path
                if end_children.binary_search(child).is_ok() {
                    return true;
                }

                // walk over outgoing edges
                let mut i = edges.partition_point(|x| x < &(*child, 0));
                while let Some((source, target)) = edges.get(i)
                    && source == child
                {
                    i += 1;

                    if reached_non_silent_children[*target]
                        || reached_and_traversed_silently[*target]
                    {
                        continue;
                    }

                    if powl_has_empty_trace(powl, powl.get_child(node, *target)) {
                        queue.push_back(target);
                        reached_and_traversed_silently[*target] = true;
                    } else {
                        reached_non_silent_children[*target] = true;
                    }
                }
            }

            false
        }
    }
}

impl AnalyseNonStochasticHasEmptyTrace for FiniteStochasticPartiallyOrderedLanguage {
    fn has_empty_trace(&self) -> bool {
        self.iter_traces().any(|trace| trace.is_empty())
    }
}
