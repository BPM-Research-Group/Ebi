use crate::ebi_traits::{EbiTraitEventLog, EbiTraitFiniteStochasticLanguage};
use ebi_objects::{
    ebi_arithmetic::{Fraction, One},
    DirectlyFollowsGraph, FiniteStochasticLanguage,
};

/// Computes the directly-follows graph from a struct.
pub trait DirectlyFollowsAbstractor {
    /// Computes the directly-follows graph from a struct.
    fn abstract_to_directly_follows_graph(&self) -> DirectlyFollowsGraph;
}

impl<T> DirectlyFollowsAbstractor for T
where
    T: EbiTraitEventLog + ?Sized,
{
    fn abstract_to_directly_follows_graph(&self) -> DirectlyFollowsGraph {
        let mut result = DirectlyFollowsGraph::new_with_activity_key(self.activity_key().clone());

        //If the language has no traces, then the directly follows graph has no start activities and no empty traces.
        for trace in self.iter_traces() {
            let mut last_activity = None;
            for activity in trace {
                match last_activity {
                    Some(previous) => {
                        //edge
                        result.add_edge_unchecked(previous, *activity, &Fraction::one());
                    }
                    None => {
                        //start activity
                        result.add_start_activity_unchecked(*activity, &Fraction::one());
                    }
                }
                last_activity = Some(*activity);
            }

            match last_activity {
                Some(activity) => result.add_end_activity_unchecked(activity, &Fraction::one()),
                None => result.add_empty_trace_unchecked(&Fraction::one()),
            };
        }
        result
    }
}

impl DirectlyFollowsAbstractor for dyn EbiTraitFiniteStochasticLanguage + '_ {
    fn abstract_to_directly_follows_graph(&self) -> DirectlyFollowsGraph {
        let mut result = DirectlyFollowsGraph::new_with_activity_key(self.activity_key().clone());

        //If the language has no traces, then the directly follows graph has no start activities and no empty traces.

        for (trace, probability) in self.iter_traces_probabilities() {
            let mut last_activity = None;
            for activity in trace {
                match last_activity {
                    Some(previous) => {
                        //edge
                        result.add_edge_unchecked(previous, *activity, probability);
                    }
                    None => {
                        //start activity
                        result.add_start_activity_unchecked(*activity, probability);
                    }
                }
                last_activity = Some(*activity);
            }

            match last_activity {
                Some(activity) => result.add_end_activity_unchecked(activity, probability),
                None => result.add_empty_trace_unchecked(probability),
            };
        }

        result
    }
}

impl DirectlyFollowsAbstractor for FiniteStochasticLanguage {
    fn abstract_to_directly_follows_graph(&self) -> DirectlyFollowsGraph {
        <dyn EbiTraitFiniteStochasticLanguage>::abstract_to_directly_follows_graph(self)
    }
}
