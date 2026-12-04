use ebi_objects::{ebi_arithmetic::Zero, ProcessTree, TreeNode, TreeOperator};

use crate::ebi_traits::EbiTraitFiniteLanguage;

/// Mine a trace model of a language.
pub trait DiscoverNonStochasticTraceModel<T> {
    /// Returns a trace model of a language.
    fn mine_trace_model(&self) -> T;
}

impl<T> DiscoverNonStochasticTraceModel<ProcessTree> for T
where
    T: EbiTraitFiniteLanguage + ?Sized,
{
    fn mine_trace_model(&self) -> ProcessTree {
        if self.number_of_traces().is_zero() {
            //empty language; empty tree
            ProcessTree::default()
        } else {
            let mut tree = vec![TreeNode::Operator(
                TreeOperator::Xor,
                self.number_of_traces(),
            )];

            for trace in self.iter_traces() {
                if trace.len().is_zero() {
                    //empty trace
                    tree.push(TreeNode::Tau);
                } else {
                    //non-empty trace
                    tree.push(TreeNode::Operator(TreeOperator::Sequence, trace.len()));
                    tree.append(
                        &mut trace
                            .iter()
                            .map(|a| TreeNode::Activity(*a))
                            .collect::<Vec<_>>(),
                    );
                }
            }

            ProcessTree::new_unchecked(self.activity_key().clone(), tree)
        }
    }
}
