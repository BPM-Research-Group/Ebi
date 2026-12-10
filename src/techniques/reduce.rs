/// Reduce a model language-equivalently, with a focus on struct size, using Murata or tree reduction rules.
pub trait ReduceLanguageEquivalently {
    /// Reduce language-equivalently for small model size, using Murata or tree reduction rules.
    fn reduce_language_equivalently(&mut self);
}

/// Reduce a model language-equivalently, with a focus on a neat Petri net translation.
pub trait ReduceLanguageEquivalentlyForPetriNets {
    /// Reduce a model language-equivalently, with a focus on a neat Petri net translation.
    fn reduce_language_equivalently_for_petri_nets(&mut self);
}

mod tree {
    use crate::techniques::{
        analyse_non_stochastic_empty_trace::has_empty_traces_node_process_tree,
        reduce::{ReduceLanguageEquivalently, ReduceLanguageEquivalentlyForPetriNets},
    };
    use ebi_objects::{ProcessTree, TreeNode, TreeOperator};

    impl ReduceLanguageEquivalentlyForPetriNets for ProcessTree {
        fn reduce_language_equivalently_for_petri_nets(&mut self) {
            let rules: Vec<Box<dyn TreeRule>> = vec![
                Box::new(Singularity),
                Box::new(Associativity),
                Box::new(Tau),
                Box::new(ImplicitConcurrent),
            ];
            let mut changed = true;
            while changed {
                changed = false;
                for node in (0..self.len()).rev() {
                    for rule in &rules {
                        changed |= rule.apply(self, node);
                    }
                }
            }
        }
    }

    impl ReduceLanguageEquivalently for ProcessTree {
        fn reduce_language_equivalently(&mut self) {
            let rules: Vec<Box<dyn TreeRule>> = vec![
                Box::new(Singularity),
                Box::new(Associativity),
                Box::new(Tau),
                Box::new(ImplicitConcurrent),
                Box::new(IntroduceORs),
            ];
            let mut changed = true;
            while changed {
                changed = false;
                for node in (0..self.len()).rev() {
                    for rule in &rules {
                        let effect = rule.apply(self, node);
                        // if effect {
                        //     println!("after {:?}\n{}\n", rule, self.to_canonical_string());
                        // }
                        changed |= effect;
                    }
                }
            }
        }
    }

    trait TreeRule: std::fmt::Debug {
        /// Apply the rule to the node; returns whether the rule changed the tree.
        fn apply(&self, tree: &mut ProcessTree, node: usize) -> bool;
    }

    #[derive(Debug)]
    struct Singularity;

    impl TreeRule for Singularity {
        fn apply(&self, tree: &mut ProcessTree, node: usize) -> bool {
            match tree[node] {
                TreeNode::Tau | TreeNode::Activity(_) => false,
                TreeNode::Operator(TreeOperator::Loop, _) => false,
                TreeNode::Operator(TreeOperator::Concurrent, 1)
                | TreeNode::Operator(TreeOperator::Interleaved, 1)
                | TreeNode::Operator(TreeOperator::Or, 1)
                | TreeNode::Operator(TreeOperator::Sequence, 1)
                | TreeNode::Operator(TreeOperator::Xor, 1) => {
                    let _ = tree.remove(node);
                    true
                }
                TreeNode::Operator(TreeOperator::Concurrent, _)
                | TreeNode::Operator(TreeOperator::Interleaved, _)
                | TreeNode::Operator(TreeOperator::Or, _)
                | TreeNode::Operator(TreeOperator::Sequence, _)
                | TreeNode::Operator(TreeOperator::Xor, _) => false,
            }
        }
    }

    #[derive(Debug)]
    struct Associativity;

    impl TreeRule for Associativity {
        fn apply(&self, tree: &mut ProcessTree, node: usize) -> bool {
            match tree[node] {
                TreeNode::Tau | TreeNode::Activity(_) => false,
                TreeNode::Operator(TreeOperator::Interleaved, _) => false,
                TreeNode::Operator(TreeOperator::Xor, _)
                | TreeNode::Operator(TreeOperator::Sequence, _)
                | TreeNode::Operator(TreeOperator::Concurrent, _)
                | TreeNode::Operator(TreeOperator::Or, _) => {
                    for child in tree.children(node) {
                        if tree[child].is_operator_and_matches(&tree[node]) {
                            _ = tree.remove(child);
                            return true;
                        }
                    }
                    false
                }
                TreeNode::Operator(TreeOperator::Loop, _) => {
                    for (c, child) in tree.children(node).enumerate() {
                        if c == 0 {
                            if tree[child].is_operator_and_matches(&tree[node]) {
                                let _ = tree.remove(child);
                                return true;
                            }
                        } else {
                            if tree[child].is_operator_xor() {
                                let _ = tree.remove(child);
                                return true;
                            }
                        }
                    }
                    false
                }
            }
        }
    }

    #[derive(Debug)]
    struct Tau;

    impl TreeRule for Tau {
        fn apply(&self, tree: &mut ProcessTree, node: usize) -> bool {
            //optimisation: everything is tau
            if !tree[node].is_leaf()
                && !tree[node..tree.traverse(node)]
                    .iter()
                    .any(|child| child.is_activity())
            {
                //subtree has no activities -> replace with tau
                let _ = tree.replace(node, vec![TreeNode::Tau]);
                return true;
            }

            match tree[node] {
                TreeNode::Tau | TreeNode::Activity(_) => false,
                TreeNode::Operator(TreeOperator::Concurrent, number_of_children)
                | TreeNode::Operator(TreeOperator::Sequence, number_of_children)
                | TreeNode::Operator(TreeOperator::Interleaved, number_of_children)
                    if number_of_children > 1 =>
                {
                    for child in tree.children(node) {
                        //remove tau altogether
                        if tree[child].is_tau() {
                            _ = tree.remove(child);
                            return true;
                        }
                    }
                    false
                }
                TreeNode::Operator(TreeOperator::Or, number_of_children)
                    if number_of_children > 1 =>
                {
                    //option 1: direct tau
                    for child in tree.children(node) {
                        if tree[child].is_tau() {
                            //move tau to xor(tau) above or

                            tree.edit_unchecked(|tree| {
                                //remove tau
                                tree.remove(child);
                                _ = tree[node].set_number_of_children(number_of_children - 1);

                                //add xor(tau)
                                tree.insert(node, TreeNode::Tau);
                                tree.insert(node, TreeNode::Operator(TreeOperator::Xor, 2));
                            });

                            return true;
                        }
                    }

                    //option 2: tau-under-xor
                    for child in tree.children(node) {
                        if tree[child].number_of_children() >= 2 && tree[child].is_operator_xor() {
                            //find a grandchild tau
                            if let Some(grandchild_tau) = tree
                                .children(child)
                                .find(|grandchild| tree[*grandchild].is_tau())
                            {
                                //println!("\tgrandchild_tau {grandchild_tau}");
                                let number_of_child_children = tree[child].number_of_children();
                                tree.edit_unchecked(|tree| {
                                    //remove the grandchild
                                    tree.remove(grandchild_tau);
                                    _ = tree[child]
                                        .set_number_of_children(number_of_child_children - 1);

                                    //lift the or(..) to xor(tau, or(..))
                                    tree.insert(node, TreeNode::Tau);
                                    tree.insert(node, TreeNode::Operator(TreeOperator::Xor, 2));
                                });
                                return true;
                            }
                        }
                    }
                    false
                }
                TreeNode::Operator(TreeOperator::Xor, number_of_children)
                    if number_of_children > 1 =>
                {
                    if let Some(tau_child) = tree.children(node).find(|child| tree[*child].is_tau())
                    {
                        //there is a tau child

                        if tree.children(node).any(|child| {
                            child != tau_child && has_empty_traces_node_process_tree(tree, child)
                        }) {
                            //there is another child with the empty trace
                            //remove the tau

                            _ = tree.remove(tau_child);
                            return true;
                        }
                    }
                    false
                }
                TreeNode::Operator(TreeOperator::Loop, number_of_children)
                    if number_of_children > 1 =>
                {
                    if let Some(tau_child) = tree
                        .children(node)
                        .skip(1)
                        .find(|child| tree[*child].is_tau())
                    {
                        //there is a tau child

                        if tree.children(node).skip(1).any(|child| {
                            child != tau_child && has_empty_traces_node_process_tree(tree, child)
                        }) {
                            //there is another child with the empty trace
                            //remove the tau
                            _ = tree.remove(tau_child);
                            return true;
                        }
                    }

                    if tree[tree.get_child(node, 0)].is_tau() {
                        // println!("target");
                        //loop has a body tau; pull it up
                        //remove the body tau
                        let x = tree.get_child(node, 0);
                        tree.edit_unchecked(|tree| {
                            tree.remove(x);
                            //change the loop to an xor
                            tree[node] =
                                TreeNode::Operator(TreeOperator::Xor, number_of_children - 1);
                        });

                        //insert redo-tau
                        let y = tree.traverse(node);
                        tree.edit_unchecked(|tree| {
                            tree.insert(y, TreeNode::Tau);
                            //insert loop
                            tree.insert(node, TreeNode::Operator(TreeOperator::Loop, 2));
                            //insert tau
                            tree.insert(node, TreeNode::Tau);
                            //insert xor
                            tree.insert(node, TreeNode::Operator(TreeOperator::Xor, 2));
                        });

                        return true;
                    }

                    false
                }
                _ => false,
            }
        }
    }

    #[derive(Debug)]
    struct ImplicitConcurrent;

    impl TreeRule for ImplicitConcurrent {
        fn apply(&self, tree: &mut ProcessTree, node: usize) -> bool {
            match tree[node] {
                TreeNode::Tau => false,
                TreeNode::Activity(_) => false,
                TreeNode::Operator(TreeOperator::Sequence, _)
                | TreeNode::Operator(TreeOperator::Loop, _)
                | TreeNode::Operator(TreeOperator::Xor, _)
                | TreeNode::Operator(TreeOperator::Or, _)
                | TreeNode::Operator(TreeOperator::Concurrent, _) => false,
                TreeNode::Operator(TreeOperator::Interleaved, _) => {
                    if tree
                        .children(node)
                        .all(|child| max_trace_length(tree, child) <= 1)
                    {
                        tree.set_operator_unchecked(node, TreeOperator::Concurrent);
                        return true;
                    }
                    false
                }
            }
        }
    }

    #[derive(Debug)]
    struct IntroduceORs;

    impl TreeRule for IntroduceORs {
        fn apply(&self, tree: &mut ProcessTree, node: usize) -> bool {
            match tree[node] {
                TreeNode::Tau => false,
                TreeNode::Activity(_) => false,
                TreeNode::Operator(TreeOperator::Sequence, _)
                | TreeNode::Operator(TreeOperator::Loop, _)
                | TreeNode::Operator(TreeOperator::Xor, _)
                | TreeNode::Operator(TreeOperator::Or, _)
                | TreeNode::Operator(TreeOperator::Interleaved, _) => false,
                TreeNode::Operator(TreeOperator::Concurrent, number_of_children) => {
                    if let Some((i, child1)) = tree
                        .children(node)
                        .enumerate()
                        .find(|(_, child)| has_empty_traces_node_process_tree(tree, *child))
                        && let Some(child2) = tree
                            .children(node)
                            .skip(i + 1)
                            .find(|child| has_empty_traces_node_process_tree(tree, *child))
                    {
                        let end2 = tree.traverse(child2);
                        let end1 = tree.traverse(child1);

                        //remove child2
                        tree.edit_unchecked(|tree| {
                            let tchild2 = tree.drain(child2..end2).collect::<Vec<_>>();
                            //remove child1
                            let tchild1 = tree.drain(child1..end1).collect::<Vec<_>>();

                            //insert child2
                            tree.splice((node + 1)..(node + 1), tchild2);

                            //insert child1
                            tree.splice((node + 1)..(node + 1), tchild1);

                            //insert or
                            tree.insert(node + 1, TreeNode::Operator(TreeOperator::Or, 2));

                            //change number of children
                            _ = tree[node].set_number_of_children(number_of_children - 1);
                        });

                        return true;
                    }

                    false
                }
            }
        }
    }

    /// Return the maximum trace length. Returns a value >= 100 for loops.
    fn max_trace_length(tree: &ProcessTree, node: usize) -> usize {
        match tree[node] {
            TreeNode::Tau => 0,
            TreeNode::Activity(_) => 1,
            TreeNode::Operator(TreeOperator::Xor, _) => tree
                .children(node)
                .map(|child| max_trace_length(tree, child))
                .max()
                .unwrap(),
            TreeNode::Operator(TreeOperator::Sequence, _)
            | TreeNode::Operator(TreeOperator::Concurrent, _)
            | TreeNode::Operator(TreeOperator::Interleaved, _)
            | TreeNode::Operator(TreeOperator::Or, _) => tree
                .children(node)
                .map(|child| max_trace_length(tree, child))
                .sum(),
            TreeNode::Operator(TreeOperator::Loop, _) => {
                if tree
                    .children(node)
                    .map(|child| max_trace_length(tree, child))
                    .sum::<usize>()
                    > 0
                {
                    100
                } else {
                    0
                }
            }
        }
    }
}

mod labelled_petri_net {
    use crate::techniques::reduce::ReduceLanguageEquivalently;
    use ebi_objects::{ebi_objects::labelled_petri_net::TransitionIndex, LabelledPetriNet};

    impl ReduceLanguageEquivalently for LabelledPetriNet {
        fn reduce_language_equivalently(&mut self) {
            let place_rules: Vec<Box<dyn LpnPlaceRule>> = vec![
                Box::new(FusionOfSeriesPlaces),
                Box::new(FusionOfSeriesTransitions),
                Box::new(FusionOfParallelTransitions),
                Box::new(EliminationOfSelfLoopPlaces),
            ];
            let transition_rules: Vec<Box<dyn LpnTransitionRule>> = vec![
                Box::new(EliminationOfSelfLoopTransitions),
                Box::new(FusionOfParallelPlaces),
            ];
            'outer: loop {
                for place in 0..self.get_number_of_places() {
                    for rule in &place_rules {
                        if rule.apply(self, place).is_some() {
                            continue 'outer;
                        }
                    }
                }

                for transition in 0..self.get_number_of_transitions() {
                    for rule in &transition_rules {
                        if rule.apply(self, transition).is_some() {
                            continue 'outer;
                        }
                    }
                }

                return;
            }
        }
    }

    trait LpnPlaceRule {
        /// Apply the rule to the place; returns whether the rule changed the net.
        fn apply(&self, lpn: &mut LabelledPetriNet, place: usize) -> Option<()>;
    }

    trait LpnTransitionRule {
        /// Apply the rule to the transition; returns whether the rule changed the net.
        fn apply(&self, lpn: &mut LabelledPetriNet, transition: TransitionIndex) -> Option<()>;
    }

    struct FusionOfSeriesPlaces;

    impl LpnPlaceRule for FusionOfSeriesPlaces {
        fn apply(&self, lpn: &mut LabelledPetriNet, place: usize) -> Option<()> {
            //the place must have only one outgoing transition
            let transition = single_unit_arc(lpn.get_outgoing_transitions(place))?;

            //that transition must be silent
            if !lpn.is_transition_silent(transition) {
                return None;
            }

            //the transition must have one outgoing place
            let place_2 = single_unit_arc(lpn.get_outgoing_places(transition))?;

            //rule applies
            log::info!("fusion of series places");

            //move intial marking from place to place_2
            if let Some(marking) = &mut lpn.initial_marking {
                marking.increase(place_2, marking.get(place)).unwrap();
            }

            //copy incoming arcs of place to place_2
            let incoming = lpn
                .get_incoming_transitions(place)
                .unwrap()
                .collect::<Vec<_>>();
            for (transition_2, cardinality) in incoming {
                lpn.add_transition_place_arc(transition_2, place_2, cardinality)
                    .unwrap();
            }

            //remove transition (will also remove its arcs)
            lpn.remove_transition(transition).unwrap();

            //remove place (will also remove its arcs)
            lpn.remove_place(place).unwrap();

            Some(())
        }
    }

    struct FusionOfSeriesTransitions;

    impl LpnPlaceRule for FusionOfSeriesTransitions {
        fn apply(&self, lpn: &mut LabelledPetriNet, place: usize) -> Option<()> {
            //the place must have one incoming transition with cardinality 1
            let transition = single_unit_arc(lpn.get_incoming_transitions(place))?;

            //the place must have one outgoing transition with cardinality 1
            let transition_2 = single_unit_arc(lpn.get_outgoing_transitions(place))?;

            //place is not marked
            if let Some(marking) = &lpn.initial_marking
                && marking.get(place) != 0
            {
                return None;
            }

            //transition 2 must be silent
            if !lpn.is_transition_silent(transition_2) {
                return None;
            }

            //transition 2 must not have any other incoming arcs
            if lpn.get_incoming_places(transition_2).unwrap().count() != 1 {
                return None;
            }

            //rule applies
            log::info!("fusion of series transitions");

            //copy outgoing arcs of transition_2 to transition
            let outgoing = lpn
                .get_outgoing_places(transition_2)
                .unwrap()
                .collect::<Vec<_>>();
            for (place_2, cardinality) in outgoing {
                lpn.add_transition_place_arc(transition, place_2, cardinality)
                    .unwrap();
            }

            //remove place
            lpn.remove_place(place).unwrap();

            //remove transition 2
            lpn.remove_transition(transition_2).unwrap();

            Some(())
        }
    }

    struct FusionOfParallelTransitions;

    impl LpnPlaceRule for FusionOfParallelTransitions {
        fn apply(&self, lpn: &mut LabelledPetriNet, place: usize) -> Option<()> {
            for (transition_1, cardinality_1) in lpn
                .get_incoming_transitions(place)
                .unwrap()
                .collect::<Vec<_>>()
            {
                for (transition_2, cardinality_2) in lpn
                    .get_incoming_transitions(place)
                    .unwrap()
                    .collect::<Vec<_>>()
                {
                    if transition_1 != transition_2 && cardinality_1 == cardinality_2 {
                        //transitions need to have the same label
                        if lpn.transition_to_activity(transition_1)
                            != lpn.transition_to_activity(transition_2)
                        {
                            break;
                        }

                        //transitions must have the same input arcs
                        let mut in_1 = lpn
                            .get_incoming_places(transition_1)
                            .unwrap()
                            .collect::<Vec<_>>();
                        in_1.sort();
                        let mut in_2 = lpn
                            .get_incoming_places(transition_2)
                            .unwrap()
                            .collect::<Vec<_>>();
                        in_2.sort();
                        if in_1 != in_2 {
                            break;
                        }

                        //transitions must have the same output arcs
                        let mut out_1 = lpn
                            .get_outgoing_places(transition_1)
                            .unwrap()
                            .collect::<Vec<_>>();
                        out_1.sort();
                        let mut out_2 = lpn
                            .get_outgoing_places(transition_2)
                            .unwrap()
                            .collect::<Vec<_>>();
                        out_2.sort();
                        if out_1 != out_2 {
                            break;
                        }

                        //rule applies
                        lpn.remove_transition(transition_2).unwrap();

                        return Some(());
                    }
                }
            }

            None
        }
    }

    struct EliminationOfSelfLoopPlaces;

    impl LpnPlaceRule for EliminationOfSelfLoopPlaces {
        fn apply(&self, lpn: &mut LabelledPetriNet, place: usize) -> Option<()> {
            //the place is marked
            if let Some(marking) = &lpn.initial_marking {
                if marking.get(place) == 0 {
                    return None;
                }
            } else {
                return None;
            }

            let mut in_ = lpn
                .get_incoming_transitions(place)
                .unwrap()
                .collect::<Vec<_>>();
            in_.sort();

            let mut out_ = lpn
                .get_outgoing_transitions(place)
                .unwrap()
                .collect::<Vec<_>>();
            out_.sort();

            //incoming transitions must be equal to outgoing transitions
            if in_ != out_ {
                return None;
            }

            //rule applies

            lpn.remove_place(place).unwrap();

            Some(())
        }
    }

    struct EliminationOfSelfLoopTransitions;

    impl LpnTransitionRule for EliminationOfSelfLoopTransitions {
        fn apply(&self, lpn: &mut LabelledPetriNet, transition: TransitionIndex) -> Option<()> {
            //the transition is silent
            if !lpn.is_transition_silent(transition) {
                return None;
            }

            let mut in_ = lpn
                .get_incoming_places(transition)
                .unwrap()
                .collect::<Vec<_>>();
            in_.sort();

            let mut out_ = lpn
                .get_outgoing_places(transition)
                .unwrap()
                .collect::<Vec<_>>();
            out_.sort();

            //incoming places must be equal to outgoing places
            if in_ != out_ {
                return None;
            }

            //rule applies

            lpn.remove_transition(transition).unwrap();

            Some(())
        }
    }

    struct FusionOfParallelPlaces;

    impl LpnTransitionRule for FusionOfParallelPlaces {
        fn apply(&self, lpn: &mut LabelledPetriNet, transition: TransitionIndex) -> Option<()> {
            for (place_1, _) in lpn
                .get_outgoing_places(transition)
                .unwrap()
                .collect::<Vec<_>>()
            {
                for (place_2, _) in lpn
                    .get_outgoing_places(transition)
                    .unwrap()
                    .collect::<Vec<_>>()
                {
                    //check pairs only twice
                    if place_1 <= place_2 {
                        continue;
                    }

                    //places have the same marking
                    if let Some(marking) = &lpn.initial_marking
                        && marking.get(place_1) != marking.get(place_2)
                    {
                        continue;
                    }

                    //places have the same incoming arcs
                    let mut in_1 = lpn
                        .get_incoming_transitions(place_1)
                        .unwrap()
                        .collect::<Vec<_>>();
                    in_1.sort();

                    let mut in_2 = lpn
                        .get_incoming_transitions(place_2)
                        .unwrap()
                        .collect::<Vec<_>>();
                    in_2.sort();

                    if in_1 != in_2 {
                        continue;
                    }

                    //places have the same outgoing arcs
                    let mut out_1 = lpn
                        .get_outgoing_transitions(place_1)
                        .unwrap()
                        .collect::<Vec<_>>();
                    out_1.sort();

                    let mut out_2 = lpn
                        .get_outgoing_transitions(place_2)
                        .unwrap()
                        .collect::<Vec<_>>();
                    out_2.sort();

                    if out_1 != out_2 {
                        continue;
                    }

                    //rule applies

                    lpn.remove_place(place_2).unwrap();

                    return Some(());
                }
            }

            None
        }
    }

    fn single_unit_arc(it: Option<impl Iterator<Item = (usize, u64)>>) -> Option<usize> {
        let mut it = it?;
        if let Some((transition, cardinality)) = it.next() {
            if cardinality != 1 {
                None
            } else {
                if it.next().is_some() {
                    return None;
                }

                Some(transition)
            }
        } else {
            None
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::techniques::reduce::ReduceLanguageEquivalently;
    use ebi_objects::{activity, con, int, or, seq, tau, tloop, xor};

    #[test]
    fn singularity_xor() {
        let mut tree = xor!(tau!());
        let target = tau!();

        tree.reduce_language_equivalently();

        assert_eq!(tree.to_canonical_string(), target.to_canonical_string());
    }

    #[test]
    fn singularity_seq() {
        let mut tree = seq!(tau!());
        let target = tau!();

        tree.reduce_language_equivalently();

        assert_eq!(tree.to_canonical_string(), target.to_canonical_string());
    }

    #[test]
    fn associativity_xor() {
        let mut tree = xor!(tau!(), xor!(tau!()));
        let target = tau!();

        tree.reduce_language_equivalently();

        assert_eq!(tree.to_canonical_string(), target.to_canonical_string());
    }

    #[test]
    fn associativity_seq() {
        let mut tree = seq!(tau!(), xor!(tau!()));
        let target = tau!();

        tree.reduce_language_equivalently();

        assert_eq!(tree.to_canonical_string(), target.to_canonical_string());
    }

    #[test]
    fn loop_tau() {
        let mut tree = seq!(tau!(), xor!(tau!(), tloop!(tau!(), tau!())));
        let target = tau!();

        tree.reduce_language_equivalently();

        assert_eq!(tree.to_canonical_string(), target.to_canonical_string());
    }

    #[test]
    fn loop_redo_tau() {
        let a = activity!("a");
        println!("{:?}", a);
        println!("{}", a);

        let b = activity!("b");
        println!("{:?}", b);
        println!("{}", b);

        let xor = xor!(a, b);
        println!("{:?}", xor);
        println!("{}", xor);

        let xortaub = xor!(tau!(), activity!("b"));
        println!("{:?}", xortaub);
        println!("{}", xortaub);

        let mut tree = tloop!(activity!("a"), xor!(tau!(), activity!("b")), tau!());
        let target = tloop!(activity!("a"), activity!("b"), tau!());

        println!("{:?}", tree);

        tree.reduce_language_equivalently();

        assert_eq!(tree.to_canonical_string(), target.to_canonical_string());
    }

    #[test]
    fn pull_loop_body_tau() {
        let mut tree = tloop!(tau!(), activity!("a"), activity!("b"));
        let target = xor!(tau!(), tloop!(xor!(activity!("a"), activity!("b")), tau!()));

        tree.reduce_language_equivalently();

        assert_eq!(tree.to_canonical_string(), target.to_canonical_string());
    }

    #[test]
    fn double_skip_loop() {
        let mut tree = tloop!(
            activity!("a"),
            activity!("a"),
            xor!(tau!(), activity!("b")),
            tau!()
        );
        let target = tloop!(activity!("a"), activity!("a"), tau!(), activity!("b"));

        tree.reduce_language_equivalently();

        assert_eq!(tree.to_canonical_string(), target.to_canonical_string());
    }

    #[test]
    fn pull_up_or() {
        let mut tree = or!(activity!("a"), xor!(activity!("b"), activity!("c"), tau!()));
        let target = xor!(
            tau!(),
            or!(activity!("a"), xor!(activity!("b"), activity!("c")))
        );

        tree.reduce_language_equivalently();

        assert_eq!(tree.to_canonical_string(), target.to_canonical_string());
    }

    #[test]
    fn implicit_and() {
        let mut tree = int!(activity!("a"), xor!(activity!("b"), activity!("c"), tau!()));
        let target = con!(activity!("a"), xor!(activity!("b"), activity!("c"), tau!()));

        tree.reduce_language_equivalently();

        assert_eq!(tree.to_canonical_string(), target.to_canonical_string());
    }

    #[test]
    fn implicit_and_2() {
        let mut tree = con!(
            xor!(tau!(), activity!("a")),
            xor!(activity!("b"), activity!("c"), tau!())
        );
        let target = xor!(
            tau!(),
            or!(activity!("a"), xor!(activity!("b"), activity!("c")))
        );

        tree.reduce_language_equivalently();

        assert_eq!(tree.to_canonical_string(), target.to_canonical_string());
    }
}
