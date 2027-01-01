use ebi_objects::anyhow::Result;

/// Annotate every transition with an alignment-based estimation of how often it was executed (Burke, Leemans, Wynn, 2020).
pub trait DiscoverAlignment<F> {
    /// The return type.
    type T;

    /// Annotate every transition with an alignment-based estimation of how often it was executed (Burke, Leemans, Wynn, 2020).
    ///
    /// It is the responsibility of the caller to ensure that the [ActivityKey](crate::ActivityKey)s match,
    /// and that the `alignments` belong to the model, see [ValidateAlignments](crate::helpers::ValidateAlignments).
    fn discover_alignment(self, alignments: &F) -> Result<Self::T>;
}

mod bpmn {
    use crate::techniques::DiscoverAlignment;
    use ebi_objects::{
        anyhow::{anyhow, Context, Result},
        ebi_arithmetic::{Fraction, Recip, Zero},
        ebi_bpmn::Token,
        ebi_objects::language_of_alignments::Move,
        BusinessProcessModelAndNotation, LogOfAlignments,
        StochasticBusinessProcessModelAndNotation, StochasticLanguageOfAlignments,
    };

    impl DiscoverAlignment<StochasticLanguageOfAlignments> for BusinessProcessModelAndNotation {
        type T = StochasticBusinessProcessModelAndNotation;

        fn discover_alignment(
            mut self,
            alignments: &StochasticLanguageOfAlignments,
        ) -> Result<Self::T> {
            if self.get_initial_marking()?.is_none() {
                //empty language stays empty
                return Ok(StochasticBusinessProcessModelAndNotation { bpmn: self });
            }

            //reset the weights
            {
                let ids = self
                    .sequence_flows()
                    .iter()
                    .map(|sequence_flow| sequence_flow.global_index())
                    .collect::<Vec<_>>();
                for sequence_flow_global_index in ids {
                    self.global_index_2_sequence_flow_mut(sequence_flow_global_index)
                        .ok_or_else(|| anyhow!("sequence flow not found"))?
                        .weight = Some(Fraction::zero());
                }
            }

            for (alignment, probability) in alignments {
                if let Some(mut marking) = self.get_initial_marking()? {
                    for movee in alignment {
                        match movee {
                            Move::LogMove { .. } => {}
                            Move::ModelMove { transition, .. }
                            | Move::SynchronousMove { transition, .. }
                            | Move::SilentMove { transition, .. } => {
                                for token in
                                    self.transition_2_produced_tokens(*transition, &marking)?
                                {
                                    if let Token::SequenceFlow(sequence_flow_index) = token {
                                        let sequence_flow = self
                                        .global_index_2_sequence_flow_mut(sequence_flow_index)
                                        .ok_or_else(|| anyhow!("sequence flow not found. Does the alignment belong to the model?"))?;

                                        *sequence_flow.weight.get_or_insert_with(Fraction::zero) +=
                                            probability;
                                    }
                                }

                                self.execute_transition(&mut marking, *transition)?;
                            }
                        }
                    }
                }
            }

            self.try_into().with_context(|| anyhow!("Creating SBPMN."))
        }
    }

    impl DiscoverAlignment<LogOfAlignments> for BusinessProcessModelAndNotation {
        type T = StochasticBusinessProcessModelAndNotation;

        fn discover_alignment(mut self, alignments: &LogOfAlignments) -> Result<Self::T> {
            if self.get_initial_marking()?.is_none() {
                //empty language stays empty
                return Ok(StochasticBusinessProcessModelAndNotation { bpmn: self });
            }

            //reset the weights
            {
                let ids = self
                    .sequence_flows()
                    .iter()
                    .map(|sequence_flow| sequence_flow.global_index())
                    .collect::<Vec<_>>();
                for sequence_flow_global_index in ids {
                    self.global_index_2_sequence_flow_mut(sequence_flow_global_index)
                        .ok_or_else(|| anyhow!("sequence flow not found"))?
                        .weight = Some(Fraction::zero());
                }
            }

            let probability = Fraction::from(alignments.len()).recip();

            for trace in alignments {
                if let Some(mut marking) = self.get_initial_marking()? {
                    for movee in trace {
                        match movee.amove() {
                            Move::LogMove { .. } => {}
                            Move::ModelMove { transition, .. }
                            | Move::SynchronousMove { transition, .. }
                            | Move::SilentMove { transition, .. } => {
                                for token in
                                    self.transition_2_produced_tokens(transition, &marking)?
                                {
                                    if let Token::SequenceFlow(sequence_flow_index) = token {
                                        let sequence_flow = self
                                        .global_index_2_sequence_flow_mut(sequence_flow_index)
                                        .ok_or_else(|| anyhow!("sequence flow not found. Does the alignment belong to the model?"))?;

                                        *sequence_flow.weight.get_or_insert_with(Fraction::zero) +=
                                            &probability;
                                    }
                                }

                                self.execute_transition(&mut marking, transition)?;
                            }
                        }
                    }
                }
            }

            self.try_into().with_context(|| anyhow!("Creating SBPMN."))
        }
    }
}

mod lpn {
    use crate::techniques::DiscoverAlignment;
    use ebi_objects::{
        anyhow::{anyhow, Result},
        ebi_arithmetic::{Fraction, Recip, Zero},
        ebi_objects::language_of_alignments::Move,
        LabelledPetriNet, LogOfAlignments, StochasticLabelledPetriNet,
        StochasticLanguageOfAlignments,
    };

    impl DiscoverAlignment<StochasticLanguageOfAlignments> for LabelledPetriNet {
        type T = StochasticLabelledPetriNet;

        fn discover_alignment(
            self,
            alignments: &StochasticLanguageOfAlignments,
        ) -> Result<StochasticLabelledPetriNet> {
            if self.initial_marking.is_none() {
                return Ok(StochasticLabelledPetriNet::new_empty_language());
            }

            let mut probabilities: Vec<Fraction> =
                vec![Fraction::zero(); self.get_number_of_transitions()];

            for (alignment, probability) in alignments {
                for movee in alignment {
                    match movee {
                        Move::LogMove { .. } => {}
                        Move::ModelMove { transition, .. }
                        | Move::SynchronousMove { transition, .. }
                        | Move::SilentMove { transition } => {
                            *probabilities
                            .get_mut(*transition)
                            .ok_or_else(|| anyhow!("Transition {transition} does not exist. Does the alignment belong to the model?"))? +=
                            probability;
                        }
                    }
                }
            }

            Ok((self, probabilities).into())
        }
    }

    impl DiscoverAlignment<LogOfAlignments> for LabelledPetriNet {
        type T = StochasticLabelledPetriNet;

        fn discover_alignment(self, alignments: &LogOfAlignments) -> Result<Self::T> {
            if self.initial_marking.is_none() {
                return Ok(StochasticLabelledPetriNet::new_empty_language());
            }

            let mut probabilities: Vec<Fraction> =
                vec![Fraction::zero(); self.get_number_of_transitions()];
            let probability = Fraction::from(alignments.len()).recip();

            for trace in alignments {
                for movee in trace {
                    match movee.amove() {
                        Move::LogMove { .. } => {}
                        Move::ModelMove { transition, .. }
                        | Move::SynchronousMove { transition, .. }
                        | Move::SilentMove { transition } => {
                            *probabilities
                            .get_mut(transition)
                            .ok_or_else(|| anyhow!("Transition {transition} does not exist. Does the alignment belong to the model?"))? +=
                            &probability;
                        }
                    }
                }
            }

            Ok((self, probabilities).into())
        }
    }
}

mod tree {
    use crate::{semantics::UnboundedSemantics, techniques::DiscoverAlignment};
    use ebi_objects::{
        anyhow::{anyhow, Result},
        ebi_arithmetic::{Fraction, Recip, Zero},
        ebi_objects::language_of_alignments::Move,
        LogOfAlignments, ProcessTree, StochasticLanguageOfAlignments, StochasticProcessTree,
    };

    impl DiscoverAlignment<StochasticLanguageOfAlignments> for ProcessTree {
        type T = StochasticProcessTree;

        fn discover_alignment(
            self,
            alignments: &StochasticLanguageOfAlignments,
        ) -> Result<Self::T> {
            if self.get_initial_state().is_none() {
                return Ok(StochasticProcessTree::new_empty_language());
            }

            let mut probabilities: Vec<Fraction> = vec![Fraction::zero(); self.number_of_leaves()];
            let mut termination_probability = Fraction::zero();

            for (alignment, probability) in alignments {
                termination_probability += probability;

                //filter log moves
                let mut it = alignment
                    .iter()
                    .filter(|movee| !matches!(movee, Move::LogMove { .. }))
                    .rev();

                if let Some(movee) = it.next() {
                    //the last step should be termination
                    if let Move::SilentMove { transition } = movee {
                        if *transition != self.number_of_leaves() {
                            return Err(anyhow!("Last non-log move should be a terminating silent move. Does the alignment belong to the model?"));
                        }
                    } else {
                        return Err(anyhow!("Last non-log move should be a silent move. Does the alignment belong to the model?"));
                    }
                }

                for movee in it {
                    match movee {
                    Move::LogMove { .. } => {}
                    Move::ModelMove { transition, .. }
                    | Move::SynchronousMove { transition, .. }
                    | Move::SilentMove { transition }=> *probabilities
                            .get_mut(*transition)
                            .ok_or_else(|| anyhow!("Transition {transition} does not exist. Does the alignment belong to the model?"))? +=
                            probability,
                }
                }
            }

            StochasticProcessTree::try_from((self, probabilities, termination_probability))
        }
    }

    impl DiscoverAlignment<LogOfAlignments> for ProcessTree {
        type T = StochasticProcessTree;

        fn discover_alignment(self, alignments: &LogOfAlignments) -> Result<Self::T> {
            if self.get_initial_state().is_none() {
                return Ok(StochasticProcessTree::new_empty_language());
            }

            let mut probabilities: Vec<Fraction> = vec![Fraction::zero(); self.number_of_leaves()];
            let mut termination_probability = Fraction::zero();
            let probability = Fraction::from(alignments.len()).recip();

            for trace in alignments {
                termination_probability += &probability;

                //filter log moves
                let mut it = trace
                    .iter()
                    .filter(|movee| !matches!(movee.amove(), Move::LogMove { .. }))
                    .rev();

                if let Some(movee) = it.next().map(|x| x.amove()) {
                    //the last step should be termination
                    if let Move::SilentMove { transition } = movee {
                        if transition != self.number_of_leaves() {
                            return Err(anyhow!("Last non-log move should be a terminating silent move. Does the alignment belong to the model?"));
                        }
                    } else {
                        return Err(anyhow!("Last non-log move should be a silent move. Does the alignment belong to the model?"));
                    }
                }

                for movee in it {
                    match movee.amove() {
                        Move::LogMove { .. } => {}
                        Move::ModelMove { transition, .. }
                        | Move::SynchronousMove { transition, .. }
                        | Move::SilentMove { transition }=> *probabilities
                                .get_mut(transition)
                                .ok_or_else(|| anyhow!("Transition {transition} does not exist. Does the alignment belong to the model?"))? +=
                                &probability,
                    }
                }
            }

            StochasticProcessTree::try_from((self, probabilities, termination_probability))
        }
    }
}

mod dfg {
    use crate::techniques::DiscoverAlignment;
    use ebi_objects::{
        anyhow::{anyhow, Result},
        ebi_arithmetic::{Fraction, Recip, Zero},
        ebi_objects::language_of_alignments::Move,
        AutomatonSemantics, DirectlyFollowsGraph, LogOfAlignments, StochasticLanguageOfAlignments,
    };

    impl DiscoverAlignment<StochasticLanguageOfAlignments> for DirectlyFollowsGraph {
        type T = DirectlyFollowsGraph;

        /// Replace the stochastic perspective of the DFG with one obtained from the alignments.
        fn discover_alignment(
            mut self,
            alignments: &StochasticLanguageOfAlignments,
        ) -> Result<Self::T> {
            // set weights to zero
            {
                let (w, x, y, z) = self.weights_mut_unchecked();
                w.for_each(|f| f.set_zero());
                x.for_each(|f| f.set_zero());
                y.for_each(|f| f.set_zero());
                z.set_zero();
            }

            for (alignment, probability) in alignments {
                //filter log moves
                let mut it = alignment
                    .iter()
                    .filter(|movee| !matches!(movee, Move::LogMove { .. }));

                let mut last_activity;

                // first move
                match it.next() {
                    Some(Move::SilentMove { transition })
                        if *transition == self.number_of_edges() =>
                    {
                        //empty trace
                        self.add_empty_trace_unchecked(probability);
                        continue;
                    }
                    Some(Move::SynchronousMove { transition, .. })
                    | Some(Move::ModelMove { transition, .. }) => {
                        //start activity
                        let Some(start_activity) = self.transition_2_activity(*transition) else {
                            return Err(anyhow!("Expected an activity."));
                        };

                        last_activity = start_activity;
                        self.add_start_activity_unchecked(start_activity, probability);
                    }
                    _ => {
                        return Err(anyhow!(
                            "Expected a non-log move. Does the alignment belong to the model?"
                        ))
                    }
                };

                for movee in it {
                    match movee {
                        Move::ModelMove { transition, .. }
                        | Move::SynchronousMove { transition, .. } => {
                            // normal move
                            let Some(activity) = self.transition_2_activity(*transition) else {
                                return Err(anyhow!("Expected an activity."));
                            };

                            *self
                                .edge_weight_mut_unchecked(last_activity, activity)
                                .ok_or_else(|| anyhow!("Expected an edge."))? += probability;

                            last_activity = activity;
                        }
                        Move::LogMove { .. } => {
                            //filtered out before
                            return Err(anyhow!("Unreachable."));
                        }
                        Move::SilentMove { .. } => {
                            // this should be an end transition
                            self.add_end_activity_unchecked(last_activity, probability);
                        }
                    };
                }
            }

            Ok(self)
        }
    }

    impl DiscoverAlignment<LogOfAlignments> for DirectlyFollowsGraph {
        type T = DirectlyFollowsGraph;

        fn discover_alignment(mut self, alignments: &LogOfAlignments) -> Result<Self::T> {
            // set weights to zero
            {
                let (w, x, y, z) = self.weights_mut_unchecked();
                w.for_each(|f| f.set_zero());
                x.for_each(|f| f.set_zero());
                y.for_each(|f| f.set_zero());
                z.set_zero();
            }

            let probability = Fraction::from(alignments.len()).recip();

            for ltrace in alignments {
                //filter log moves
                let mut it = ltrace
                    .iter()
                    .filter(|movee| !matches!(movee.amove(), Move::LogMove { .. }));

                let mut last_activity;

                // first move
                match it.next().map(|x| x.amove()) {
                    Some(Move::SilentMove { transition })
                        if transition == self.number_of_edges() =>
                    {
                        //empty trace
                        self.add_empty_trace_unchecked(&probability);
                        continue;
                    }
                    Some(Move::SynchronousMove { transition, .. })
                    | Some(Move::ModelMove { transition, .. }) => {
                        //start activity
                        let Some(start_activity) = self.transition_2_activity(transition) else {
                            return Err(anyhow!("Expected an activity."));
                        };

                        last_activity = start_activity;
                        self.add_start_activity_unchecked(start_activity, &probability);
                    }
                    _ => {
                        return Err(anyhow!(
                            "Expected a non-log move. Does the alignment belong to the model?"
                        ))
                    }
                };

                for lmove in it {
                    match lmove.amove() {
                        Move::ModelMove { transition, .. }
                        | Move::SynchronousMove { transition, .. } => {
                            // normal move
                            let Some(activity) = self.transition_2_activity(transition) else {
                                return Err(anyhow!("Expected an activity."));
                            };

                            *self
                                .edge_weight_mut_unchecked(last_activity, activity)
                                .ok_or_else(|| anyhow!("Expected an edge."))? += &probability;

                            last_activity = activity;
                        }
                        Move::LogMove { .. } => {
                            //filtered out before
                            return Err(anyhow!("Unreachable."));
                        }
                        Move::SilentMove { .. } => {
                            // this should be an end transition
                            self.add_end_activity_unchecked(last_activity, &probability);
                        }
                    };
                }
            }

            Ok(self)
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::techniques::{discover_alignment::DiscoverAlignment, ConformanceNonStochasticAlign};
    use ebi_objects::{
        ebi_bpmn::{GlobalIndex, Token},
        BusinessProcessModelAndNotation, FiniteStochasticLanguage, HasActivityKey,
        LabelledPetriNet, TranslateActivityKey,
    };
    use std::fs;

    #[test]
    fn lpn_uniform() {
        let fin = fs::read_to_string("testfiles/aa-ab-ba.lpn").unwrap();
        let mut lpn = fin.parse::<LabelledPetriNet>().unwrap();

        let fin2 = fs::read_to_string("testfiles/ba.slang").unwrap();
        let mut slang = fin2.parse::<FiniteStochasticLanguage>().unwrap();

        lpn.translate_using_activity_key(slang.activity_key_mut());

        let sali = lpn.align_stochastic_language(&slang).unwrap();

        let slpn = lpn.discover_alignment(&sali).unwrap();
        let fout = fs::read_to_string("testfiles/aa-ab-ba_ali.slpn").unwrap();

        assert_eq!(fout, slpn.to_string())
    }

    #[test]
    fn bpmn_alignment_estimator() {
        let fin2 = fs::read_to_string("testfiles/aa.slang").unwrap();
        let mut slang = fin2.parse::<FiniteStochasticLanguage>().unwrap();

        let fin1 = fs::read_to_string("testfiles/flower.bpmn").unwrap();
        let mut bpmn = fin1.parse::<BusinessProcessModelAndNotation>().unwrap();
        bpmn.translate_using_activity_key(slang.activity_key_mut());

        {
            let mut marking = bpmn.get_initial_marking().unwrap().unwrap();

            assert!(!bpmn.is_final_marking(&marking).unwrap());
            assert_eq!(bpmn.get_enabled_transitions(&marking).unwrap(), vec![0]);
            assert_eq!(
                bpmn.transition_2_produced_tokens(0, &marking).unwrap(),
                vec![Token::SequenceFlow(GlobalIndex(7))]
            );
            bpmn.execute_transition(&mut marking, 0).unwrap();

            assert!(!bpmn.is_final_marking(&marking).unwrap());
            assert_eq!(bpmn.get_enabled_transitions(&marking).unwrap(), vec![2]);
            assert_eq!(
                bpmn.transition_2_produced_tokens(2, &marking).unwrap(),
                vec![Token::SequenceFlow(GlobalIndex(9))]
            );
            bpmn.execute_transition(&mut marking, 2).unwrap();
        }

        let sali = bpmn.align_stochastic_language(&slang).unwrap();

        let _sbpmn = bpmn.discover_alignment(&sali).unwrap();
        // dbg!(sbpmn);
    }
}
