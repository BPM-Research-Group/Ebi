use crate::ebi_traits::EbiTraitFiniteStochasticLanguage;
use ebi_objects::{
    ebi_arithmetic::{Fraction, One, Zero},
    ebi_bpmn::traits::objectable::BPMNObject,
    ActivityKeyTranslator, BusinessProcessModelAndNotation, HasActivityKey, LabelledPetriNet,
    ProcessTree, StochasticBusinessProcessModelAndNotation, StochasticLabelledPetriNet,
    StochasticProcessTree, TreeNode,
};
use fnv::FnvBuildHasher;
use std::collections::HashMap;

/// Annotate a model with stochastic information based on how often activity labels appeared in the stochastic language (Burke, Leemans, Wynn, 2020).
pub trait DiscoverOccurrence {
    /// The return type.
    type T;

    /// Annotate a model with stochastic information based on how often activity labels appeared in the stochastic language (Burke, Leemans, Wynn, 2020).
    fn discover_occurrence(self, language: Box<dyn EbiTraitFiniteStochasticLanguage>) -> Self::T;
}

impl DiscoverOccurrence for BusinessProcessModelAndNotation {
    type T = StochasticBusinessProcessModelAndNotation;

    fn discover_occurrence(
        mut self,
        language: Box<dyn EbiTraitFiniteStochasticLanguage>,
    ) -> StochasticBusinessProcessModelAndNotation {
        let translator =
            ActivityKeyTranslator::new(language.activity_key(), self.activity_key_mut());

        let mut model_activity2frequency = HashMap::<_, _, FnvBuildHasher>::default();
        for activity in self.activity_key().activities() {
            model_activity2frequency.insert(*activity, Fraction::zero());
        }
        for (trace, probability) in language.iter_traces_probabilities() {
            for log_activity in trace {
                let model_activity = translator.translate_activity(*log_activity);
                model_activity2frequency
                    .entry(model_activity)
                    .and_modify(|f: &mut Fraction| *f += probability);
            }
        }

        //find the sequence flows that lead to something with a label
        let flows = self
            .sequence_flows()
            .iter()
            .filter_map(|sequence_flow| {
                let activity = self
                    .global_index_2_element(sequence_flow.target_global_index())?
                    .activity();
                Some((sequence_flow.global_index(), activity))
            })
            .collect::<Vec<_>>();

        //update the weights
        for (sequence_flow_global_index, activity) in flows {
            let sequence_flow = self
                .global_index_2_sequence_flow_mut(sequence_flow_global_index)
                .unwrap();
            if let Some(activity) = activity {
                if let Some(weight) = model_activity2frequency.get(&activity) {
                    sequence_flow.weight = Some(weight.clone());
                } else {
                    sequence_flow.weight = Some(Fraction::one());
                }
            } else {
                sequence_flow.weight = Some(Fraction::one());
            }
        }
        self.try_into().unwrap()
    }
}

impl DiscoverOccurrence for LabelledPetriNet {
    type T = StochasticLabelledPetriNet;

    fn discover_occurrence(
        mut self,
        language: Box<dyn EbiTraitFiniteStochasticLanguage>,
    ) -> StochasticLabelledPetriNet {
        let translator =
            ActivityKeyTranslator::new(language.activity_key(), self.activity_key_mut());

        let mut model_activity2frequency = HashMap::<_, _, FnvBuildHasher>::default();
        for activity in self.activity_key().activities() {
            model_activity2frequency.insert(*activity, Fraction::zero());
        }
        for (trace, probability) in language.iter_traces_probabilities() {
            for log_activity in trace {
                let model_activity = translator.translate_activity(*log_activity);
                model_activity2frequency
                    .entry(model_activity)
                    .and_modify(|f: &mut Fraction| *f += probability);
            }
        }

        let mut weights: Vec<Fraction> = vec![];
        for transition in 0..self.get_number_of_transitions() {
            if let Some(model_activity) = self.transition_to_activity(transition) {
                //labelled transition
                weights.push(
                    model_activity2frequency
                        .get(&model_activity)
                        .unwrap()
                        .clone(),
                );
            } else {
                //silent transition
                weights.push(Fraction::one());
            }
        }

        (self, weights).into()
    }
}

impl DiscoverOccurrence for ProcessTree {
    type T = StochasticProcessTree;

    fn discover_occurrence(
        mut self,
        language: Box<dyn EbiTraitFiniteStochasticLanguage>,
    ) -> StochasticProcessTree {
        let translator =
            ActivityKeyTranslator::new(language.activity_key(), self.activity_key_mut());

        let mut model_activity2frequency = HashMap::<_, _, FnvBuildHasher>::default();
        for activity in self.activity_key().activities() {
            model_activity2frequency.insert(*activity, Fraction::zero());
        }
        for (trace, probability) in language.iter_traces_probabilities() {
            for log_activity in trace {
                let model_activity = translator.translate_activity(*log_activity);
                model_activity2frequency
                    .entry(model_activity)
                    .and_modify(|f: &mut Fraction| *f += probability);
            }
        }

        let mut weights: Vec<Fraction> = vec![];
        for node in &self {
            match node {
                TreeNode::Activity(model_activity) => {
                    //labelled transition
                    weights.push(
                        model_activity2frequency
                            .get(model_activity)
                            .unwrap()
                            .clone(),
                    );
                }
                TreeNode::Tau => {
                    //silent transition
                    weights.push(Fraction::one());
                }
                _ => {}
            }
        }

        (self, weights, Fraction::one()).try_into().unwrap()
    }
}

#[cfg(test)]
mod tests {
    use super::DiscoverOccurrence;
    use ebi_objects::{
        ebi_arithmetic::is_exact_globally, FiniteStochasticLanguage, LabelledPetriNet,
    };
    use std::fs;

    #[test]
    fn lpn_occurrence() {
        let fin1 = fs::read_to_string("testfiles/aa-ab-ba.lpn").unwrap();
        let lpn = fin1.parse::<LabelledPetriNet>().unwrap();
        let fin2 = fs::read_to_string("testfiles/aa-ab-ba.slang").unwrap();
        let slang = fin2.parse::<FiniteStochasticLanguage>().unwrap();
        let slpn = lpn.discover_occurrence(Box::new(slang));
        if is_exact_globally() {
            //with approximate arithmetic, this test is too fragile
            let fout = fs::read_to_string("testfiles/aa-ab-ba_occ.slpn").unwrap();
            assert_eq!(fout, slpn.to_string())
        };
    }
}
