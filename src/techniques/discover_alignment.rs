use ebi_objects::{
    anyhow::{anyhow, Context, Result},
    ebi_arithmetic::{Fraction, Zero},
    ebi_bpmn::Token,
    ebi_objects::language_of_alignments::Move,
    BusinessProcessModelAndNotation, LabelledPetriNet, ProcessTree,
    StochasticBusinessProcessModelAndNotation, StochasticLabelledPetriNet,
    StochasticLanguageOfAlignments, StochasticProcessTree,
};

use crate::semantics::semantics_trait::Semantics;

/// Annotate every transition with an alignment-based estimation of how often it was executed (Burke, Leemans, Wynn, 2020).
pub trait DiscoverAlignment {
    type T;

    /// Annotate every transition with an alignment-based estimation of how often it was executed (Burke, Leemans, Wynn, 2020).
    fn discover_alignment(self, alignments: &StochasticLanguageOfAlignments) -> Result<Self::T>;
}

impl DiscoverAlignment for BusinessProcessModelAndNotation {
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
                            for token in self.transition_2_produced_tokens(*transition, &marking)? {
                                // println!("\ttoken {:?}", token);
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

impl DiscoverAlignment for LabelledPetriNet {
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

impl DiscoverAlignment for ProcessTree {
    type T = StochasticProcessTree;

    fn discover_alignment(self, alignments: &StochasticLanguageOfAlignments) -> Result<Self::T> {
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

#[cfg(test)]
mod tests {
    use std::fs;

    use ebi_objects::{
        ebi_bpmn::{GlobalIndex, Token},
        BusinessProcessModelAndNotation, FiniteStochasticLanguage, HasActivityKey,
        LabelledPetriNet, TranslateActivityKey,
    };

    use crate::{
        ebi_traits::EbiTraitFiniteStochasticLanguage,
        techniques::{discover_alignment::DiscoverAlignment, ConformanceNonStochasticAlign},
    };

    #[test]
    fn lpn_uniform() {
        let fin = fs::read_to_string("testfiles/aa-ab-ba.lpn").unwrap();
        let mut lpn = Box::new(fin.parse::<LabelledPetriNet>().unwrap());

        let fin2 = fs::read_to_string("testfiles/ba.slang").unwrap();
        let slang: Box<dyn EbiTraitFiniteStochasticLanguage> =
            Box::new(fin2.parse::<FiniteStochasticLanguage>().unwrap());

        let sali = lpn.align_stochastic_language(slang).unwrap();

        let slpn = lpn.discover_alignment(&sali).unwrap();
        let fout = fs::read_to_string("testfiles/aa-ab-ba_ali.slpn").unwrap();

        assert_eq!(fout, slpn.to_string())
    }

    #[test]
    fn bpmn_alignment_estimator() {
        let fin2 = fs::read_to_string("testfiles/aa.slang").unwrap();
        let mut slang = Box::new(fin2.parse::<FiniteStochasticLanguage>().unwrap());

        let fin1 = fs::read_to_string("testfiles/flower.bpmn").unwrap();
        let mut bpmn = fin1.parse::<BusinessProcessModelAndNotation>().unwrap();
        bpmn.translate_using_activity_key(slang.activity_key_mut());

        {
            let mut marking = bpmn.get_initial_marking().unwrap().unwrap();

            println!("marking: {}", marking);

            assert!(!bpmn.is_final_marking(&marking).unwrap());
            assert_eq!(bpmn.get_enabled_transitions(&marking).unwrap(), vec![0]);
            assert_eq!(
                bpmn.transition_2_produced_tokens(0, &marking).unwrap(),
                vec![Token::SequenceFlow(GlobalIndex(7))]
            );
            bpmn.execute_transition(&mut marking, 0).unwrap();

            println!("marking: {}", marking);

            assert!(!bpmn.is_final_marking(&marking).unwrap());
            assert_eq!(bpmn.get_enabled_transitions(&marking).unwrap(), vec![2]);
            assert_eq!(
                bpmn.transition_2_produced_tokens(2, &marking).unwrap(),
                vec![Token::SequenceFlow(GlobalIndex(9))]
            );
            bpmn.execute_transition(&mut marking, 2).unwrap();
        }

        let sali = bpmn.align_stochastic_language(slang).unwrap();

        let _sbpmn = bpmn.discover_alignment(&sali).unwrap();
        // dbg!(sbpmn);
    }
}
