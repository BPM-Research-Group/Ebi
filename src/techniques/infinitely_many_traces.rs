use crate::{
    ebi_framework::displayable::Displayable,
    ebi_traits::{
        EbiTraitEventLog, EbiTraitEventLogEventAttributes, EbiTraitEventLogTraceAttributes,
        EbiTraitFiniteLanguage,
    },
};
use ebi_objects::{anyhow::Result, EventLog, FiniteLanguage, FiniteStochasticLanguage};
use fnv::FnvBuildHasher;
use std::{
    collections::{hash_map::Entry, HashMap},
    fmt::Display,
    hash::Hash,
};

/// Compute whether the struct has infinitely many traces.
///
/// Preferable over [HasInfinitelyManyTracesInStateSpace].
pub trait HasInfinitelyManyTraces {
    /// Returns whether the model has infinitely many traces.
    fn infinitely_many_traces(&self) -> Result<bool>;
}

/// Compute whether the struct has infinitely many traces through its state space.
///
/// If [HasInfinitelyManyTraces] is available, that is probably quicker.
pub trait HasInfinitelyManyTracesInStateSpace {
    type LivState: Displayable;

    /// Returns whether the model has infinitely many traces.
    fn infinitely_many_traces_in_state_space(&self) -> Result<bool>;
}

mod tree {
    use crate::techniques::HasInfinitelyManyTraces;
    use ebi_objects::{
        anyhow::Result, ebi_objects::partially_ordered_workflow_language::PowlNode,
        strongly_connected_components::StronglyConnectedComponents,
        PartiallyOrderedWorkflowLanguage, ProcessTree, ProcessTreeMarkupLanguage,
        StochasticProcessTree,
    };

    macro_rules! tree {
        ($t:ident) => {
            impl HasInfinitelyManyTraces for $t {
                fn infinitely_many_traces(&self) -> Result<bool> {
                    for node in 0..self.len() {
                        if let Some(ebi_objects::TreeNode::Operator(
                            ebi_objects::TreeOperator::Loop,
                            _,
                        )) = self.get(node)
                        {
                            //see whether at least one leaf in the loop is an activity
                            for child in self.get_descendants(node) {
                                if let ebi_objects::TreeNode::Activity(_) = child {
                                    return Ok(true);
                                }
                            }
                        }
                    }
                    return Ok(false);
                }
            }
        };
    }
    tree!(ProcessTree);
    tree!(StochasticProcessTree);

    impl HasInfinitelyManyTraces for PartiallyOrderedWorkflowLanguage {
        fn infinitely_many_traces(&self) -> Result<bool> {
            for (node_index, node) in self.nodes().enumerate() {
                match node {
                    PowlNode::Activity {
                        activity,
                        repeatable,
                        ..
                    } => {
                        if *repeatable && activity.is_some() {
                            return Ok(true);
                        }
                    }
                    PowlNode::PartialOrder { repeatable, .. } => {
                        if *repeatable && !self.only_empty_trace(node_index) {
                            return Ok(true);
                        }
                    }
                    PowlNode::ChoiceGraph {
                        repeatable,
                        edges,
                        number_of_children,
                        ..
                    } => {
                        if *repeatable && !self.only_empty_trace(node_index) {
                            return Ok(true);
                        }

                        //look for strongly connected components in the edges
                        return Ok((edges, number_of_children)
                            .strongly_connected_components()
                            .0
                            .iter()
                            .any(|scc| {
                                scc.len() >= 2
                                    && scc.iter().any(|child_rank| {
                                        //if the SCC can produce an activity, there are infinitely many traces
                                        let child = self.get_child(node_index, *child_rank);
                                        !self.only_empty_trace(child)
                                    })
                            }));
                    }
                }
            }

            Ok(false)
        }
    }
}

mod lpn {
    use crate::{
        semantics::{labelled_petri_net_semantics::LPNMarking, semantics_trait::Semantics},
        techniques::HasInfinitelyManyTracesInStateSpace,
    };
    use ebi_objects::{anyhow::Result, LabelledPetriNet, StochasticLabelledPetriNet};
    use fnv::FnvBuildHasher;
    use std::{
        collections::{hash_map::Entry, HashMap},
        fmt::Display,
    };

    macro_rules! lpn {
        ($t:ident) => {
            //TODO: livelock check
            //TODO: unbounded models
            //TODO: silent loops
            impl HasInfinitelyManyTracesInStateSpace for $t {
                type LivState = LPNMarking;

                fn infinitely_many_traces_in_state_space(&self) -> Result<bool> {
                    let mut graph = CycleGraphLPN::new();
                    let mut queue;
                    if let Some(initial_state) = self.get_initial_state() {
                        graph.add_state(&initial_state);
                        queue = vec![0usize];
                    } else {
                        //a model without an initial marking does not have infinitely many traces.
                        return Ok(false);
                    }

                    while let Some(state_index) = queue.pop() {
                        let state = graph.get_state(state_index).clone();

                        // log::debug!("marking {}, state_index {}", state, state_index);

                        let enabled_transitions = self.get_enabled_transitions(&state);

                        for transition in enabled_transitions {
                            let mut child_state = state.clone();
                            self.execute_transition(&mut child_state, transition)?;

                            let (child_state_index, new) = graph.add_state(&child_state);
                            if new {
                                queue.push(child_state_index);

                                // log::debug!(
                                //     "\tnew child\tmarking {}, state_index {}",
                                //     child_state, child_state_index
                                // );
                            }

                            graph.add_edge(
                                state_index,
                                child_state_index,
                                self.is_transition_silent(transition),
                            );

                            // log::debug!("\tgraph {}", graph);

                            if graph.search_for_non_silent_cycle(child_state_index) {
                                return Ok(true);
                            }
                        }
                    }

                    Ok(false)
                }
            }
        };
    }

    struct CycleGraphLPN {
        //edges are stored reversely to allow easy backward search
        index2state: Vec<LPNMarking>,
        state2index: HashMap<LPNMarking, usize, FnvBuildHasher>,
        edges: Vec<Vec<usize>>,         //target, vec<source>
        is_edge_silent: Vec<Vec<bool>>, //target, vec<source>
    }

    impl CycleGraphLPN {
        fn new() -> Self {
            Self {
                index2state: vec![],
                state2index: HashMap::default(),
                edges: vec![],
                is_edge_silent: vec![],
            }
        }

        /**
         * Attempts to add a state and returns its index and whether it is new.
         */
        fn add_state(&mut self, marking: &LPNMarking) -> (usize, bool) {
            match self.state2index.entry(marking.clone()) {
                Entry::Occupied(occupied_entry) => (*occupied_entry.get(), false),
                Entry::Vacant(vacant_entry) => {
                    let index = self.index2state.len();
                    vacant_entry.insert(self.index2state.len());
                    self.index2state.push(marking.clone());
                    self.edges.push(vec![]);
                    self.is_edge_silent.push(vec![]);
                    (index, true)
                }
            }
        }

        fn get_state(&self, state_index: usize) -> &LPNMarking {
            &self.index2state[state_index]
        }

        /**
         * Adds an edge to the graph.
         */
        fn add_edge(&mut self, source: usize, target: usize, is_silent: bool) {
            self.edges[target].push(source);
            self.is_edge_silent[target].push(is_silent);
        }

        /**
         * Returns whether there exists a predecessor state that:
         * - has a predecessor that is equal-or-larger;
         * - has a non-silent transition on a path from that predecessor;
         * - TODO: is not a livelock
         */
        fn search_for_non_silent_cycle(&self, state: usize) -> bool {
            let mut reached = vec![false; self.index2state.len()]; //all the states we reach at least one step before the given state
            let mut reached_with_non_silent_transition = vec![false; self.index2state.len()];
            let mut queue = vec![];
            queue.push(state);

            // log::debug!("\tsearch for silent cycle state index {}", state);

            while let Some(state) = queue.pop() {
                for (predecessor, edge_silent) in self.edges[state]
                    .iter()
                    .zip(self.is_edge_silent[state].iter())
                {
                    reached_with_non_silent_transition[*predecessor] |= !edge_silent;
                    if !reached[*predecessor] {
                        reached[*predecessor] = true;
                        queue.push(*predecessor);
                    }

                    if self.index2state[*predecessor]
                        .is_larger_than_or_equal_to(&self.index2state[state])
                        && reached_with_non_silent_transition[*predecessor]
                    {
                        return true;
                    }
                }
            }

            // log::debug!("\t\t reached {:?}", reached);
            // log::debug!("\t\tr_silent {:?}", reached_with_non_silent_transition);

            false
        }
    }

    impl Display for CycleGraphLPN {
        fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            writeln!(
                f,
                "nodes: {:?}, rev_edges {:?}, silent {:?}",
                self.index2state, self.edges, self.is_edge_silent
            )
        }
    }

    lpn!(LabelledPetriNet);
    lpn!(StochasticLabelledPetriNet);
}

pub(super) mod automata {
    use super::HasInfinitelyManyTraces;
    use crate::{
        ebi_framework::displayable::Displayable,
        ebi_traits::EbiTraitBoundedSemantics,
        semantics::{
            bounded_semantics::bounded_semantics_trait::BoundedSemantics,
            labelled_petri_net_semantics::LPNMarking, semantics_trait::Semantics,
        },
        techniques::{livelock::IsPartOfLivelock, reachability::IsReachable},
    };
    use ebi_objects::{
        anyhow::Result, strongly_connected_components::StronglyConnectedComponents,
        AutomatonSemantics, AutomatonState, DeterministicFiniteAutomaton, DirectlyFollowsGraph,
        DirectlyFollowsModel, StochasticDeterministicFiniteAutomaton,
        StochasticDirectlyFollowsModel, StochasticNondeterministicFiniteAutomaton,
    };
    use fnv::FnvBuildHasher;
    use std::{
        collections::{hash_map::Entry, HashMap, HashSet},
        fmt::Display,
    };

    macro_rules! aut {
        ($type:ty) => {
            impl HasInfinitelyManyTraces for $type {
                fn infinitely_many_traces(&self) -> Result<bool> {
                    if self.get_initial_state().is_none() {
                        //no initial state -> no traces -> not infinitely many traces
                        return Ok(false);
                    };

                    //Step 1: create strongly connected components of nodes
                    // let (sccs, state_2_node, node_2_state) = create_sccs(self);
                    let (sccs, node_2_scc) = self.strongly_connected_components();

                    //Step 2: remove components that have no visible intra-transition
                    let mut candidate_sccs = HashSet::new();
                    {
                        for (_, source, target, activity) in self.transitions() {
                            if activity.is_some() && node_2_scc[source] == node_2_scc[target] {
                                candidate_sccs.insert(sccs[node_2_scc[source]].clone());
                            }
                        }
                    }

                    // println!("part 2 {:?}", candidate_sccs);

                    //intermediate check: if no sccs are left, there are not infinitely many traces
                    if candidate_sccs.is_empty() {
                        return Ok(false);
                    }

                    //Step 3: remove states that are part of livelocks and unreachable states
                    {
                        let mut livelock_cache = self.get_livelock_cache();
                        let mut reachability_cache = self.get_reachability_cache();
                        // we only need to check one state per scc
                        candidate_sccs.retain(|scc| {
                            let node = scc.iter().next().unwrap();

                            if livelock_cache
                                .is_state_part_of_livelock(&AutomatonState::of(*node))
                                .unwrap()
                            {
                                //one state in the scc is part of a livelock
                                // -> all states in the scc are part of a livelock
                                // -> scc cannot lead to infinitely many traces
                                return false;
                            }

                            if !reachability_cache
                                .is_state_reachable(&AutomatonState::of(*node))
                                .unwrap()
                            {
                                // one state in the scc is not reachable
                                // -> all states in the scc are not reachbable
                                // -> scc cannot lead to infinitely many traces
                                return false;
                            }

                            true
                        });
                    }

                    return Ok(!candidate_sccs.is_empty());
                }
            }
        };
    }

    aut!(DirectlyFollowsModel);
    aut!(StochasticDirectlyFollowsModel);
    aut!(StochasticDeterministicFiniteAutomaton);
    aut!(DeterministicFiniteAutomaton);
    aut!(StochasticNondeterministicFiniteAutomaton);
    aut!(DirectlyFollowsGraph);
}

mod lang {
    use crate::{
        ebi_traits::{
            EbiTraitEventLog, EbiTraitEventLogEventAttributes, EbiTraitEventLogTraceAttributes,
            EbiTraitFiniteLanguage, EbiTraitFiniteStochasticLanguage,
        },
        techniques::HasInfinitelyManyTraces,
    };
    use ebi_objects::{
        anyhow::Result, EventLog, EventLogEventAttributes, EventLogTraceAttributes, FiniteLanguage,
        FiniteStochasticLanguage, FiniteStochasticPartiallyOrderedLanguage,
    };

    macro_rules! lang {
        ($t:ty) => {
            impl HasInfinitelyManyTraces for $t {
                fn infinitely_many_traces(&self) -> Result<bool> {
                    Ok(false)
                }
            }
        };
    }

    lang!(EventLog);
    lang!(EventLogTraceAttributes);
    lang!(EventLogEventAttributes);
    lang!(FiniteLanguage);
    lang!(FiniteStochasticLanguage);
    lang!(FiniteStochasticPartiallyOrderedLanguage);
    lang!(dyn EbiTraitEventLog);
    lang!(dyn EbiTraitEventLogEventAttributes);
    lang!(dyn EbiTraitEventLogTraceAttributes);
    lang!(dyn EbiTraitFiniteLanguage);
    lang!(dyn EbiTraitFiniteStochasticLanguage);
}

mod semantics {
    use std::collections::{HashMap, HashSet};

use crate::{
        ebi_framework::displayable::Displayable, ebi_traits::EbiTraitBoundedSemantics,
        semantics::bounded_semantics::bounded_semantics_trait::BoundedSemantics,
        techniques::HasInfinitelyManyTracesInStateSpace,
    };
    use ebi_objects::{anyhow::Result, strongly_connected_components::StronglyConnectedComponents};
use fnv::FnvBuildHasher;

    impl HasInfinitelyManyTracesInStateSpace for EbiTraitBoundedSemantics {
        type LivState = usize;

        fn infinitely_many_traces_in_state_space(&self) -> Result<bool> {
            match self {
                EbiTraitBoundedSemantics::AutomatonState(sem) => {
                    sem.infinitely_many_traces_in_state_space()
                }
                EbiTraitBoundedSemantics::FspolangMarking(sem) => {
                    sem.infinitely_many_traces_in_state_space()
                }
                EbiTraitBoundedSemantics::TreeMarking(sem) => {
                    sem.infinitely_many_traces_in_state_space()
                }
                EbiTraitBoundedSemantics::Usize(sem) => sem.infinitely_many_traces_in_state_space(),
            }
        }
    }

    impl<T, State> HasInfinitelyManyTracesInStateSpace for T
    where
        T: BoundedSemantics<SemState = State> + Send + Sync + ?Sized,
        State: Displayable,
    {
        type LivState = State;

        fn infinitely_many_traces_in_state_space(&self) -> Result<bool> {
            if self.get_initial_state().is_none() {
                //no initial state -> no traces -> not infinitely many traces
                return Ok(false);
            };

            let nfa = self.to_nondeterministic_automaton();
            nfa.infinitely_many_traces_in_state_space()
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::techniques::infinitely_many_traces::HasInfinitelyManyTraces;
    use ebi_objects::{
        AutomatonSemantics, DeterministicFiniteAutomaton, DirectlyFollowsGraph, LabelledPetriNet,
        ProcessTree, StochasticDeterministicFiniteAutomaton, StochasticLabelledPetriNet,
        StochasticNondeterministicFiniteAutomaton,
    };
    use std::fs;

    #[test]
    fn infinitely_many_traces_lpn() {
        let fin = fs::read_to_string("testfiles/a-loop.lpn").unwrap();
        let lpn = fin.parse::<LabelledPetriNet>().unwrap();

        assert!(lpn.infinitely_many_traces().unwrap());
    }

    #[test]
    fn infinitely_many_traces_slpn() {
        let fin = fs::read_to_string("testfiles/empty_net.slpn").unwrap();
        let slpn = fin.parse::<StochasticLabelledPetriNet>().unwrap();

        assert!(!slpn.infinitely_many_traces().unwrap());
    }

    #[test]
    fn infinitely_many_traces_dfa() {
        let fin = fs::read_to_string("testfiles/a-loop.dfa").unwrap();
        let dfa = fin.parse::<DeterministicFiniteAutomaton>().unwrap();

        println!("states {:?}", dfa.states().collect::<Vec<_>>());
        println!("transitions {:?}", dfa.transitions().collect::<Vec<_>>());

        assert!(dfa.infinitely_many_traces().unwrap());
    }

    #[test]
    fn infinitely_many_traces_sdfa() {
        let fin = fs::read_to_string("testfiles/a-livelock-zeroweight.sdfa").unwrap();
        let sdfa = fin
            .parse::<StochasticDeterministicFiniteAutomaton>()
            .unwrap();

        println!("states {:?}", sdfa.states().collect::<Vec<_>>());
        println!("transitions {:?}", sdfa.transitions().collect::<Vec<_>>());

        assert!(!sdfa.infinitely_many_traces().unwrap());
    }

    #[test]
    fn infinitely_many_traces_tree() {
        let fin = fs::read_to_string("testfiles/all_operators.ptree").unwrap();
        let lpn = fin.parse::<ProcessTree>().unwrap();

        assert!(lpn.infinitely_many_traces().unwrap());
    }

    #[test]
    fn infinitely_many_traces_sdfa_2() {
        let fin =
            fs::read_to_string("./testfiles/acb-abc-ad-aded-adeded-adededed.slang.sdfa").unwrap();
        let sdfa = fin
            .parse::<StochasticDeterministicFiniteAutomaton>()
            .unwrap();

        assert!(!sdfa.infinitely_many_traces().unwrap());
    }

    #[test]
    fn disconnected_and_livelock() {
        let fin = fs::read_to_string("./testfiles/disconnected_and_livelock.sdfa").unwrap();
        let sdfa = fin
            .parse::<StochasticDeterministicFiniteAutomaton>()
            .unwrap();

        assert!(!sdfa.infinitely_many_traces().unwrap());
    }

    #[test]
    fn infinitely_many_traces_dfa_bpic12() {
        let fin = fs::read_to_string("./testfiles/bpic12-a.xes.gz-dfg.dfg").unwrap();
        let dfg = fin.parse::<DirectlyFollowsGraph>().unwrap();

        assert!(!dfg.infinitely_many_traces().unwrap());
    }

    #[test]
    fn infinitely_many_traces_sem_bpic12() {
        let fin = fs::read_to_string("./testfiles/bpic12-a.xes.gz-dfg.dfg").unwrap();
        let dfg = fin.parse::<DirectlyFollowsGraph>().unwrap();

        // let sem = dfg.to_stochastic_deterministic_semantics_trait();
        // let sem: Box<EbiTraitStochasticDeterministicSemantics> = Box::new(sem);

        assert!(!dfg.infinitely_many_traces().unwrap());
    }

    #[test]
    fn infinitely_many_traces_snfa() {
        let fin = fs::read_to_string("./testfiles/infinite_traces.snfa").unwrap();
        let snfa = fin
            .parse::<StochasticNondeterministicFiniteAutomaton>()
            .unwrap();

        assert!(snfa.infinitely_many_traces().unwrap());
    }
}
