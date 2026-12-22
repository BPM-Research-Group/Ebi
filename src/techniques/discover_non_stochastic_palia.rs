//! PALIA, ported from <https://github.com/processintelligence/palia>.
//!
//! This follows the default `mine` pipeline (onward merge v1, SplitMiner-style concurrency test).
//! Where the Java version depends on the random iteration order of hash sets, creation order is used.
//!
//! Differences with the Java version:
//! - Java's output can depend on random hash-set order. The Rust version is deterministic.
//! - Fusing nodes also rewires parallel splits and joins, which Java can leave pointing at removed nodes.
//! - Duplicate transitions are compared on all their sources and targets, not one arbitrary element. Reachability likewise follows all branches of a split.
//! - Already-removed transitions are skipped, and an error stops the rerouting of parallel branches if it doesn't converge.
//! - When rebuilding the joins after a parallel block, the new join is never deleted along with the old edges.
//! - Empty traces are kept (Java ignores them).

use crate::ebi_traits::EbiTraitFiniteLanguage;
use ebi_objects::{
    anyhow::{anyhow, Result},
    ebi_bpmn::{BPMNCreator, EndEventType, GatewayType, StartEventType},
    Activity, ActivityKey, BusinessProcessModelAndNotation,
};
use std::collections::{BTreeMap, BTreeSet, VecDeque};

/// Maximum distance at which a synchronising node of a parallel block is searched.
const MAX_SYNC_DEPTH: usize = 50;

pub trait DiscoverNonStochasticPalia {
    /// Discover a model using the I-PALIA algorithm.
    fn palia(&self, parameters: &PaliaParameters) -> Result<BusinessProcessModelAndNotation>;
}

impl<T> DiscoverNonStochasticPalia for T
where
    T: EbiTraitFiniteLanguage + ?Sized,
{
    fn palia(&self, parameters: &PaliaParameters) -> Result<BusinessProcessModelAndNotation> {
        let mut traces: Vec<&Vec<Activity>> = self.iter_traces().collect();
        traces.sort();
        let has_empty_trace = self.has_empty_trace();

        let mut tpa = Tpa::acceptor_tree(&traces);
        tpa.mine(parameters)?;
        tpa.to_bpmn(self.activity_key().clone(), has_empty_trace)
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum TransitionsMergeMode {
    /// Only merge transitions that share a node (`Extrict` in Java).
    Strict,
    /// Merge transitions between equivalent nodes.
    Equivalent,
    /// Merge with equivalent transitions that lie on a path towards the transition.
    Inline,
}

#[derive(Clone)]
pub struct PaliaParameters {
    pub mode: TransitionsMergeMode,
    /// All nodes of a milestone activity are fused.
    pub milestones: Vec<Activity>,
}

impl Default for PaliaParameters {
    fn default() -> Self {
        Self {
            mode: TransitionsMergeMode::Equivalent,
            milestones: vec!["MM".to_string()],
        }
    }
}

type N = usize;
type T = usize;

struct Node {
    activity: Activity,
    start: bool,
    end: bool,
    alive: bool,
    /// the node this node was fused into, or itself
    merged_into: N,
    input: BTreeSet<T>,
    output: BTreeSet<T>,
}

struct Transition {
    sources: BTreeSet<N>,
    targets: BTreeSet<N>,
    alive: bool,
}

impl Transition {
    fn is_parallel(&self) -> bool {
        self.sources.len() > 1 || self.targets.len() > 1
    }
}

/// Timed parallel automaton (without the time).
#[derive(Default)]
struct Tpa {
    nodes: Vec<Node>,
    transitions: Vec<Transition>,
}

fn first(set: &BTreeSet<usize>) -> Option<usize> {
    set.iter().next().copied()
}

impl Tpa {
    // ---------- basic operations ----------

    fn add_node(&mut self, activity: Activity) -> N {
        let id = self.nodes.len();
        self.nodes.push(Node {
            activity,
            start: false,
            end: false,
            alive: true,
            merged_into: id,
            input: BTreeSet::new(),
            output: BTreeSet::new(),
        });
        id
    }

    fn add_transition(&mut self, sources: &[N], targets: &[N]) -> T {
        let id = self.transitions.len();
        for &n in sources {
            self.nodes[n].output.insert(id);
        }
        for &n in targets {
            self.nodes[n].input.insert(id);
        }
        self.transitions.push(Transition {
            sources: sources.iter().copied().collect(),
            targets: targets.iter().copied().collect(),
            alive: true,
        });
        id
    }

    fn remove_transition(&mut self, t: T) {
        self.transitions[t].alive = false;
        for &n in &self.transitions[t].sources {
            self.nodes[n].output.remove(&t);
        }
        for &n in &self.transitions[t].targets {
            self.nodes[n].input.remove(&t);
        }
    }

    fn live_nodes(&self) -> Vec<N> {
        (0..self.nodes.len())
            .filter(|&n| self.nodes[n].alive)
            .collect()
    }

    fn number_of_nodes(&self) -> usize {
        self.nodes.iter().filter(|n| n.alive).count()
    }

    fn equivalent(&self, a: N, b: N) -> bool {
        self.nodes[a].activity == self.nodes[b].activity
    }

    fn equivalent_to_any(&self, n: N, others: &[N]) -> bool {
        others.iter().any(|&o| self.equivalent(n, o))
    }

    fn resolve(&self, mut n: N) -> N {
        while self.nodes[n].merged_into != n {
            n = self.nodes[n].merged_into;
        }
        n
    }

    /// Outgoing transitions that have this node as their only source.
    fn out_transitions(&self, n: N) -> Vec<T> {
        let ts = &self.transitions;
        self.nodes[n]
            .output
            .iter()
            .copied()
            .filter(|&t| ts[t].sources.len() == 1)
            .collect()
    }

    /// Incoming transitions that have this node as their only target.
    fn in_transitions(&self, n: N) -> Vec<T> {
        let ts = &self.transitions;
        self.nodes[n]
            .input
            .iter()
            .copied()
            .filter(|&t| ts[t].targets.len() == 1)
            .collect()
    }

    fn source(&self, t: T) -> Option<N> {
        first(&self.transitions[t].sources)
    }

    fn target(&self, t: T) -> Option<N> {
        first(&self.transitions[t].targets)
    }

    fn successors(&self, n: N) -> BTreeSet<N> {
        self.out_transitions(n)
            .into_iter()
            .flat_map(|t| self.transitions[t].targets.iter().copied())
            .collect()
    }

    /// Fuse `drop` into `keep`. Unlike Java, parallel transitions are rewired as well,
    /// such that no transition keeps referring to a removed node.
    fn fuse(&mut self, keep: N, drop: N) {
        if keep == drop || !self.nodes[keep].alive || !self.nodes[drop].alive {
            return;
        }
        for t in std::mem::take(&mut self.nodes[drop].input) {
            self.transitions[t].targets.remove(&drop);
            self.transitions[t].targets.insert(keep);
            self.nodes[keep].input.insert(t);
        }
        for t in std::mem::take(&mut self.nodes[drop].output) {
            self.transitions[t].sources.remove(&drop);
            self.transitions[t].sources.insert(keep);
            self.nodes[keep].output.insert(t);
        }
        self.nodes[keep].start |= self.nodes[drop].start;
        self.nodes[keep].end |= self.nodes[drop].end;
        self.nodes[drop].alive = false;
        self.nodes[drop].merged_into = keep;
    }

    // ---------- reachability ----------

    /// Transitions on paths leaving (or, if `backward`, entering) `n`, in breadth-first order.
    fn reachable_transitions(&self, n: N, backward: bool) -> Vec<T> {
        let step = |m: N| {
            if backward {
                self.in_transitions(m)
            } else {
                self.out_transitions(m)
            }
        };
        let mut seen = BTreeSet::new();
        let mut result = vec![];
        let mut queue: VecDeque<T> = step(n).into();
        while let Some(t) = queue.pop_front() {
            if seen.insert(t) {
                result.push(t);
                let tr = &self.transitions[t];
                let next = if backward { &tr.sources } else { &tr.targets };
                for &m in next {
                    queue.extend(step(m));
                }
            }
        }
        result
    }

    fn reachable_nodes(&self, n: N, backward: bool) -> Vec<N> {
        let mut seen = BTreeSet::new();
        let mut result = vec![];
        for t in self.reachable_transitions(n, backward) {
            let tr = &self.transitions[t];
            for &m in if backward { &tr.sources } else { &tr.targets } {
                if seen.insert(m) {
                    result.push(m);
                }
            }
        }
        result
    }

    fn forward_ordered_nodes(&self) -> Vec<N> {
        let mut seen = BTreeSet::new();
        let mut result = vec![];
        for s in self.live_nodes() {
            if self.nodes[s].start {
                for n in std::iter::once(s).chain(self.reachable_nodes(s, false)) {
                    if seen.insert(n) {
                        result.push(n);
                    }
                }
            }
        }
        result
    }

    fn forward_ordered_region(&self, region: &[N]) -> Vec<N> {
        let mut result = self.forward_ordered_nodes();
        result.retain(|n| region.contains(n));
        result
    }

    // ---------- pipeline ----------

    fn acceptor_tree(traces: &[&Vec<Activity>]) -> Self {
        let mut tpa = Self::default();
        let mut starts: BTreeMap<Activity, N> = BTreeMap::new();
        let mut children: BTreeMap<(N, Activity), N> = BTreeMap::new();
        for trace in traces {
            let Some((&head, tail)) = trace.split_first() else {
                continue;
            };
            let mut current = *starts.entry(head).or_insert_with(|| tpa.add_node(head));
            tpa.nodes[current].start = true;
            for &activity in tail {
                current = match children.get(&(current, activity)) {
                    Some(&child) => child,
                    None => {
                        let child = tpa.add_node(activity);
                        tpa.add_transition(&[current], &[child]);
                        children.insert((current, activity), child);
                        child
                    }
                };
            }
            tpa.nodes[current].end = true;
        }
        tpa
    }

    fn mine(&mut self, parameters: &PaliaParameters) -> Result<()> {
        self.consecutive_merge();
        self.remove_repeated_transitions(&self.live_nodes());
        self.fuse_equivalent(|tpa, n| tpa.nodes[n].end);

        let is_milestone: BTreeSet<N> = self
            .live_nodes()
            .into_iter()
            .filter(|&n| {
                let label = &self.nodes[n].activity;
                parameters.milestones.iter().any(|m| m == label)
            })
            .collect();
        self.fuse_equivalent(|_, n| is_milestone.contains(&n));

        let first_mode = if parameters.mode == TransitionsMergeMode::Strict {
            TransitionsMergeMode::Strict
        } else {
            TransitionsMergeMode::Inline
        };
        self.onward_merge(first_mode);
        self.parallel_forward_merge()?;
        self.onward_merge(parameters.mode);
        self.remove_repeated_transitions(&self.live_nodes());
        Ok(())
    }

    /// Fuse consecutive repetitions of an activity into self-loops.
    fn consecutive_merge(&mut self) {
        let mut changed = true;
        while changed {
            changed = false;
            for t in 0..self.transitions.len() {
                if !self.transitions[t].alive {
                    continue;
                }
                if let (Some(a), Some(b)) = (self.source(t), self.target(t))
                    && a != b
                    && self.equivalent(a, b)
                {
                    self.fuse(a, b);
                    changed = true;
                }
            }
        }
    }

    /// Fuse all pairs of equivalent nodes that satisfy the filter.
    fn fuse_equivalent(&mut self, filter: impl Fn(&Self, N) -> bool) {
        let mut representatives: BTreeMap<Activity, N> = BTreeMap::new();
        for n in self.live_nodes() {
            if filter(self, n) {
                let keep = *representatives.entry(self.nodes[n].activity).or_insert(n);
                self.fuse(keep, n);
            }
        }
    }

    /// Remove duplicate transitions. Compares complete source and target sets
    /// (Java compares an arbitrary element of parallel transitions).
    fn remove_repeated_transitions(&mut self, region: &[N]) {
        for &n in region {
            for incoming in [false, true] {
                let mut seen = BTreeSet::new();
                let ts = if incoming {
                    self.in_transitions(n)
                } else {
                    self.out_transitions(n)
                };
                for t in ts {
                    let tr = &self.transitions[t];
                    if !seen.insert((tr.sources.clone(), tr.targets.clone())) {
                        self.remove_transition(t);
                    }
                }
            }
        }
    }

    fn onward_merge(&mut self, mode: TransitionsMergeMode) {
        let mut previous = usize::MAX;
        while previous > self.number_of_nodes() {
            previous = self.number_of_nodes();
            self.merge(TransitionsMergeMode::Strict, true);
            self.merge(TransitionsMergeMode::Strict, false);
            self.merge(mode, true);
            self.merge(mode, false);
        }
    }

    /// `BackwardMerge` and `ForwardMerge`.
    fn merge(&mut self, mode: TransitionsMergeMode, backward: bool) {
        let mut changed = true;
        while changed {
            changed = false;
            for n in self.live_nodes() {
                let region: Vec<N> = if mode == TransitionsMergeMode::Strict {
                    vec![n]
                } else {
                    self.live_nodes()
                        .into_iter()
                        .filter(|&m| self.equivalent(n, m))
                        .collect()
                };

                let transitions: BTreeSet<T> = region
                    .iter()
                    .flat_map(|&m| {
                        if backward {
                            self.in_transitions(m)
                        } else {
                            self.out_transitions(m)
                        }
                    })
                    .filter(|&t| !self.transitions[t].is_parallel())
                    .collect();

                for &t0 in &transitions {
                    if !self.transitions[t0].alive {
                        continue;
                    }
                    let others: Vec<T> = if mode == TransitionsMergeMode::Inline {
                        match self.target(t0) {
                            Some(target) => self.reachable_transitions(target, true),
                            None => vec![],
                        }
                    } else {
                        transitions.iter().copied().collect()
                    };
                    for t1 in others {
                        if !self.transitions[t0].alive {
                            break;
                        }
                        let tr = &self.transitions[t1];
                        if t0 == t1 || !tr.alive || tr.is_parallel() {
                            continue;
                        }
                        changed |= self.try_merge(t0, t1, mode, backward);
                    }
                }
                self.remove_repeated_transitions(&region);
            }
        }
    }

    fn try_merge(&mut self, t0: T, t1: T, mode: TransitionsMergeMode, backward: bool) -> bool {
        let (Some(s0), Some(s1), Some(f0), Some(f1)) = (
            self.source(t0),
            self.source(t1),
            self.target(t0),
            self.target(t1),
        ) else {
            return false;
        };
        //`a` are the nodes to be merged, `b` the nodes on the other side
        let (a0, a1, b0, b1) = if backward {
            (s0, s1, f0, f1)
        } else {
            (f0, f1, s0, s1)
        };
        if a0 == a1 || !self.equivalent(a0, a1) {
            return false;
        }

        if mode == TransitionsMergeMode::Strict {
            if b0 != b1 {
                return false;
            }
            self.fuse(a0, a1);
            self.remove_transition(t1);
        } else {
            if !self.equivalent(b0, b1) {
                return false;
            }
            self.fuse(a0, a1);
            //the first fuse may have changed the other side
            self.fuse(self.resolve(b0), self.resolve(b1));
            self.remove_transition(if backward { t0 } else { t1 });
        }
        true
    }

    // ---------- parallelism ----------

    fn parallel_forward_merge(&mut self) -> Result<()> {
        for n in self.forward_ordered_nodes() {
            if self.nodes[n].alive {
                self.parallel_hypothesis(n)?;
            }
        }
        Ok(())
    }

    fn parallel_hypothesis(&mut self, prev: N) -> Result<()> {
        let successors: Vec<N> = self.successors(prev).into_iter().collect();
        if successors.len() < 2 {
            return Ok(());
        }

        //all nodes reachable from prev, including prev
        let mut region = BTreeSet::from([prev]);
        let mut queue = VecDeque::from([prev]);
        while let Some(n) = queue.pop_front() {
            for m in self.successors(n) {
                if region.insert(m) {
                    queue.push_back(m);
                }
            }
        }
        let region: Vec<N> = region.into_iter().collect();

        for group in self.parallel_groups(&successors, &region) {
            if group.len() < 2 || !group.iter().all(|&n| self.nodes[n].alive) {
                continue;
            }
            if !self.nodes[prev].alive {
                break;
            }
            if let Some((sync, region)) = self.synchronising_node(prev, &group) {
                let mut parallels = group.clone();
                parallels.extend(self.more_parallels(&region, &group));
                self.apply_parallel(prev, &parallels, &region, sync)?;
            }
        }
        Ok(())
    }

    fn parallel_groups(&self, nodes: &[N], region: &[N]) -> Vec<Vec<N>> {
        let mut groups: Vec<Vec<N>> = nodes.iter().map(|&n| vec![n]).collect();
        loop {
            let mut fused = None;
            'search: for i in 0..groups.len() {
                for j in i + 1..groups.len() {
                    let mut union = groups[i].clone();
                    union.extend(&groups[j]);
                    if self.is_parallel(region, &union) {
                        fused = Some((i, j, union));
                        break 'search;
                    }
                }
            }
            let Some((i, j, union)) = fused else {
                return groups;
            };
            groups.remove(j);
            groups[i] = union;
        }
    }

    /// The SplitMiner-style test: every pair must be able to follow one another,
    /// and no activity of the group may follow itself.
    fn is_parallel(&self, region: &[N], group: &[N]) -> bool {
        let equivalents: Vec<Vec<N>> = group
            .iter()
            .map(|&g| {
                region
                    .iter()
                    .copied()
                    .filter(|&r| self.equivalent(g, r))
                    .collect()
            })
            .collect();
        let reach: BTreeMap<N, BTreeSet<N>> = equivalents
            .iter()
            .flatten()
            .map(|&n| (n, self.reachable_nodes(n, false).into_iter().collect()))
            .collect();
        let follows =
            |from: &[N], to: &[N]| from.iter().any(|a| to.iter().any(|b| reach[a].contains(b)));

        (0..group.len()).all(|i| {
            !follows(&equivalents[i], &equivalents[i])
                && (0..group.len()).all(|j| i == j || follows(&equivalents[i], &equivalents[j]))
        })
    }

    /// Returns the nearest node that all branches lead to, with the region in between.
    fn synchronising_node(&self, prev: N, group: &[N]) -> Option<(N, Vec<N>)> {
        let distances: Vec<BTreeMap<N, usize>> = group
            .iter()
            .map(|&g| {
                let mut distance = BTreeMap::new();
                let mut frontier = vec![g];
                for depth in 1..=MAX_SYNC_DEPTH {
                    let mut next = vec![];
                    for n in frontier {
                        for m in self.successors(n) {
                            distance.entry(m).or_insert_with(|| {
                                next.push(m);
                                depth
                            });
                        }
                    }
                    frontier = next;
                }
                distance
            })
            .collect();

        let mut candidates: Vec<(usize, N)> = distances[0]
            .keys()
            .copied()
            .filter(|&n| !self.equivalent_to_any(n, group))
            .filter_map(|n| {
                distances
                    .iter()
                    .map(|d| d.get(&n).copied())
                    .collect::<Option<Vec<_>>>()
                    .and_then(|ds| ds.into_iter().max())
                    .map(|d| (d, n))
            })
            .collect();
        candidates.sort();

        candidates
            .into_iter()
            .find_map(|(_, n)| Some((n, self.isolated_region(prev, group, n)?)))
    }

    fn isolated_region(&self, prev: N, parallels: &[N], post: N) -> Option<Vec<N>> {
        let mut region = BTreeSet::new();
        for &p in parallels {
            let mut seen = BTreeSet::new();
            let mut queue: VecDeque<T> = self.out_transitions(p).into();
            while let Some(t) = queue.pop_front() {
                if seen.insert(t) {
                    for &m in &self.transitions[t].targets {
                        region.insert(m);
                        if m != post {
                            queue.extend(self.out_transitions(m));
                        }
                    }
                }
            }
        }
        region.remove(&post);

        //the region may not contain direct predecessors of prev, nor direct successors of post
        let touches_prev = self
            .in_transitions(prev)
            .into_iter()
            .any(|t| !self.transitions[t].sources.is_disjoint(&region));
        let touches_post = !self.successors(post).is_disjoint(&region);
        (!touches_prev && !touches_post).then(|| region.into_iter().collect())
    }

    /// At most one further node of the region that is parallel to the group.
    fn more_parallels(&self, region: &[N], group: &[N]) -> Option<N> {
        region.iter().copied().find(|&n| {
            if group.contains(&n) || self.equivalent_to_any(n, group) {
                return false;
            }
            let mut extended = group.to_vec();
            extended.push(n);
            self.is_parallel(region, &extended)
        })
    }

    fn apply_parallel(&mut self, prev: N, parallels: &[N], region: &[N], post: N) -> Result<()> {
        let rests: Vec<N> = region
            .iter()
            .copied()
            .filter(|&r| !self.equivalent_to_any(r, parallels))
            .collect();

        if rests.is_empty() {
            //the block consists of the parallel activities only: rebuild it
            for &n in region.iter().chain(parallels) {
                for t in self.in_transitions(n) {
                    self.remove_transition(t);
                }
                for t in self.out_transitions(n) {
                    self.remove_transition(t);
                }
                self.nodes[n].alive = false;
            }
            for &p in parallels {
                self.nodes[p].alive = true;
            }
            self.add_transition(&[prev], parallels);
            self.add_transition(parallels, &[post]);
            return Ok(());
        }

        //assign each remaining node to the first branch it is not parallel with
        let mut sequences: Vec<Vec<N>> = parallels.iter().map(|&p| vec![p]).collect();
        for &r in &rests {
            if let Some(i) = parallels
                .iter()
                .position(|&p| !self.is_parallel(region, &[p, r]))
            {
                sequences[i].push(r);
            }
        }

        self.free_inter_sequences(region, &sequences, parallels, prev, post)?;
        self.remove_repeated_transitions(&self.live_nodes());

        for &p in parallels {
            for &r in region {
                if !parallels.contains(&r) && self.equivalent(r, p) {
                    self.fuse(p, r);
                }
            }
        }
        self.remove_repeated_transitions(&self.live_nodes());
        self.onward_merge(TransitionsMergeMode::Inline);
        self.remove_repeated_transitions(&self.live_nodes());

        //merging may have replaced some of the nodes
        let prev = self.resolve(prev);
        let post = self.resolve(post);
        let parallels: Vec<N> = parallels.iter().map(|&p| self.resolve(p)).collect();

        for &p in &parallels {
            for t in self.out_transitions(p) {
                if self.transitions[t].targets == BTreeSet::from([p]) {
                    self.remove_transition(t);
                }
            }
        }

        for t in self.out_transitions(prev) {
            let targets = &self.transitions[t].targets;
            if targets.len() == 1 && targets.iter().all(|n| parallels.contains(n)) {
                self.remove_transition(t);
            }
        }
        self.add_transition(&[prev], &parallels);

        //one join for every combination of branch ends
        let mut joins: Vec<Vec<N>> = vec![vec![]];
        for sequence in &sequences {
            let ends: BTreeSet<N> = self
                .in_transitions(post)
                .into_iter()
                .filter(|&t| self.transitions[t].sources.len() == 1)
                .filter_map(|t| self.source(t))
                .filter(|&n| sequence.iter().any(|&s| self.resolve(s) == n))
                .collect();
            if ends.is_empty() {
                continue;
            }
            joins = joins
                .iter()
                .flat_map(|row| {
                    ends.iter().map(move |&e| {
                        let mut row = row.clone();
                        row.push(e);
                        row
                    })
                })
                .collect();
        }
        let joined: BTreeSet<N> = joins.iter().flatten().copied().collect();
        for t in self.in_transitions(post) {
            let sources = &self.transitions[t].sources;
            if sources.len() == 1 && sources.iter().all(|n| joined.contains(n)) {
                self.remove_transition(t);
            }
        }
        for join in joins.into_iter().filter(|j| !j.is_empty()) {
            self.add_transition(&join, &[post]);
        }
        Ok(())
    }

    /// Reroute transitions that connect two different branches.
    fn free_inter_sequences(
        &mut self,
        region: &[N],
        sequences: &[Vec<N>],
        parallels: &[N],
        pre: N,
        post: N,
    ) -> Result<()> {
        let ordered: Vec<Vec<N>> = sequences
            .iter()
            .map(|sequence| {
                let mut nodes = sequence.clone();
                nodes.extend(
                    region
                        .iter()
                        .filter(|&&r| self.equivalent_to_any(r, sequence)),
                );
                self.forward_ordered_region(&nodes)
            })
            .collect();
        let mut extended = region.to_vec();
        extended.extend(parallels);
        let nodes = self.forward_ordered_region(&extended);

        //guard against rerouting indefinitely
        let mut budget = 10 * (self.nodes.len() * self.nodes.len() + 1);
        'restart: loop {
            for &n in &nodes {
                let mut ts = self.in_transitions(n);
                ts.extend(self.out_transitions(n));
                let mut changed = false;
                for t in ts {
                    if self.transitions[t].alive && self.is_inter_sequence(t, &ordered) {
                        budget = budget
                            .checked_sub(1)
                            .ok_or_else(|| anyhow!("PALIA: parallel branches do not separate"))?;
                        self.solve_inter_sequence(t, &ordered, parallels, pre, post);
                        changed = true;
                    }
                }
                if changed {
                    continue 'restart;
                }
            }
            return Ok(());
        }
    }

    fn is_inter_sequence(&self, t: T, sequences: &[Vec<N>]) -> bool {
        if self.transitions[t].is_parallel() {
            return false;
        }
        let branch = |n: Option<N>| {
            sequences
                .iter()
                .rposition(|s| n.is_some_and(|n| s.contains(&n)))
        };
        matches!(
            (branch(self.source(t)), branch(self.target(t))),
            (Some(a), Some(b)) if a != b
        )
    }

    fn solve_inter_sequence(
        &mut self,
        t: T,
        sequences: &[Vec<N>],
        parallels: &[N],
        pre: N,
        post: N,
    ) {
        let (Some(n0), Some(n1)) = (self.source(t), self.target(t)) else {
            return;
        };
        let branch = |n: N| sequences.iter().find(|s| s.contains(&n));
        let (Some(s0), Some(s1)) = (branch(n0), branch(n1)) else {
            return;
        };

        //n0 -> (the next node of its own branch after n1, or the end of the block)
        let next = self
            .reachable_nodes(n1, false)
            .into_iter()
            .find(|&x| self.equivalent_to_any(x, s0))
            .unwrap_or(post);
        self.add_transition(&[n0], &[next]);
        self.remove_transition(t);
        self.remove_repeated_transitions(&self.live_nodes());

        //(a predecessor of n0 in the branch of n1) -> n1
        let from = if parallels.contains(&n0) {
            Some(s1[0])
        } else {
            match self
                .reachable_nodes(n0, true)
                .into_iter()
                .find(|&x| self.equivalent_to_any(x, s1))
            {
                Some(x) => (x != n1).then_some(x),
                None if s1[0] == n1 => None,
                None if self.equivalent(s1[0], n1) => Some(pre),
                None => Some(s1[0]),
            }
        };
        if let Some(from) = from {
            self.add_transition(&[from], &[n1]);
            self.remove_repeated_transitions(&self.live_nodes());
        }
    }

    /// Port of the Java `convert(TPA)`: each node becomes a task, choices become
    /// exclusive gateways and parallel transitions become parallel gateways.
    /// Unlike the Java, the start and end flows count towards the choices, as BPMN
    /// would otherwise execute those branches concurrently.
    fn to_bpmn(
        &self,
        activity_key: ActivityKey,
        has_empty_trace: bool,
    ) -> Result<BusinessProcessModelAndNotation> {
        let mut creator = BPMNCreator::new_with_activity_key(activity_key);
        let live = self.live_nodes();
        if live.is_empty() && !has_empty_trace {
            return creator.to_bpmn();
        }

        let process = creator.add_process(None);
        let start_event = creator.add_start_event(process, StartEventType::None)?;
        let end_event = creator.add_end_event(process, EndEventType::None)?;

        let starts =
            live.iter().filter(|&&n| self.nodes[n].start).count() + usize::from(has_empty_trace);
        let start = if starts > 1 {
            let gateway = creator.add_gateway(process, GatewayType::Exclusive)?;
            creator.add_sequence_flow(start_event, gateway)?;
            gateway
        } else {
            start_event
        };

        //where flows enter and leave each node
        let mut entries = BTreeMap::new();
        let mut exits = BTreeMap::new();
        for n in live {
            let node = &self.nodes[n];
            let task = creator.add_task(process, node.activity)?;

            let exit = if node.output.len() + usize::from(node.end) > 1 {
                let gateway = creator.add_gateway(process, GatewayType::Exclusive)?;
                creator.add_sequence_flow(task, gateway)?;
                gateway
            } else {
                task
            };
            let entry = if node.input.len() + usize::from(node.start) > 1 {
                let gateway = creator.add_gateway(process, GatewayType::Exclusive)?;
                creator.add_sequence_flow(gateway, task)?;
                gateway
            } else {
                task
            };

            if node.start {
                creator.add_sequence_flow(start, entry)?;
            }
            if node.end {
                creator.add_sequence_flow(exit, end_event)?;
            }
            entries.insert(n, entry);
            exits.insert(n, exit);
        }

        for t in self.transitions.iter().filter(|t| t.alive) {
            let sources: Vec<_> = t.sources.iter().filter_map(|n| exits.get(n)).collect();
            let targets: Vec<_> = t.targets.iter().filter_map(|n| entries.get(n)).collect();
            if sources.is_empty() || targets.is_empty() {
                continue;
            }

            let from = if sources.len() > 1 {
                let join = creator.add_gateway(process, GatewayType::Parallel)?;
                for &&exit in &sources {
                    creator.add_sequence_flow(exit, join)?;
                }
                join
            } else {
                *sources[0]
            };
            let to = if targets.len() > 1 {
                let split = creator.add_gateway(process, GatewayType::Parallel)?;
                for &&entry in &targets {
                    creator.add_sequence_flow(split, entry)?;
                }
                split
            } else {
                *targets[0]
            };
            creator.add_sequence_flow(from, to)?;
        }

        if has_empty_trace {
            creator.add_sequence_flow(start, end_event)?;
        }
        creator.to_bpmn()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use ebi_objects::FiniteLanguage;
    use std::collections::HashSet;

    fn log(traces: &[&str]) -> FiniteLanguage {
        let text = format!(
            "finite language\n{}\n{}",
            traces.len(),
            traces
                .iter()
                .map(|t| {
                    let events: Vec<String> = t.chars().map(|c| c.to_string()).collect();
                    std::iter::once(events.len().to_string())
                        .chain(events)
                        .collect::<Vec<_>>()
                        .join("\n")
                })
                .collect::<Vec<_>>()
                .join("\n")
        );
        text.parse().unwrap()
    }

    /// Returns all traces of at most `max_length` activities of the model.
    ///
    /// A trace is part of the language if it can end in a final state, following
    /// [UnboundedSemantics::is_final_state]; this includes deadlocks.
    /// The model must be structurally correct, as the semantics panic otherwise.
    ///
    /// Returns an error if more than `max_states` combinations of a state and a trace
    /// are visited, which happens for instance if the model is unbounded.
    pub fn language(
        bpmn: &BusinessProcessModelAndNotation,
        max_length: usize,
    ) -> Result<FiniteLanguage> {
        let mut result = FiniteLanguage::new_with_activity_key(bpmn.activity_key().clone());
        let Some(initial) = UnboundedSemantics::get_initial_state(bpmn) else {
            return Ok(result);
        };

        let initial = (initial, Vec::<Activity>::new());
        let mut visited = HashSet::from([initial.clone()]);
        let mut stack = vec![initial];
        while let Some((state, trace)) = stack.pop() {
            if UnboundedSemantics::is_final_state(bpmn, &state) {
                result.push(trace.clone());
            }

            for transition in UnboundedSemantics::get_enabled_transitions(bpmn, &state) {
                let mut next_trace = trace.clone();
                if let Some(activity) =
                    UnboundedSemantics::get_transition_activity(bpmn, transition, &state)
                {
                    if next_trace.len() == max_length {
                        continue;
                    }
                    next_trace.push(activity);
                }

                let mut next_state = state.clone();
                UnboundedSemantics::execute_transition(bpmn, &mut next_state, transition)?;

                let next = (next_state, next_trace);
                if !visited.contains(&next) {
                    if visited.len() >= max_states {
                        return Err(anyhow!(
                            "the language could not be computed within {max_states} states"
                        ));
                    }
                    visited.insert(next.clone());
                    stack.push(next);
                }
            }
        }
        Ok(result)
    }

    fn check(traces: &[&str]) -> HashSet<String> {
        let lang: Box<dyn EbiTraitFiniteLanguage> = Box::new(log(traces));
        let net = lang.palia(&PaliaParameters::default()).unwrap();
        let result = language(&net, 7).unwrap();
        println!("{:?} -> {:?}", traces, result);
        for trace in traces {
            assert!(result.contains(*trace), "{} does not fit", trace);
        }
        result
    }

    #[test]
    fn sequence_and_choice() {
        assert_eq!(check(&["abd", "acd"]).len(), 2);
    }

    #[test]
    fn self_loop() {
        assert!(check(&["ab", "aab"]).contains("aaab"));
    }

    #[test]
    fn parallel() {
        assert_eq!(check(&["abcd", "acbd"]).len(), 2);
    }

    #[test]
    fn parallel_with_longer_branch() {
        check(&["abcde", "acbde", "abdce"]);
    }

    #[test]
    fn three_parallel() {
        check(&["abcde", "abdce", "acbde", "acdbe", "adbce", "adcbe"]);
    }

    #[test]
    fn loops_and_empty() {
        check(&["", "abab", "ab", "abcab"]);
        check(&[]);
    }
}
