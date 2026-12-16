use ebi_objects::{
    ebi_arithmetic::{Fraction, Random},
    malachite::base::random::Seed,
    BusinessProcessModelAndNotation, LabelledPetriNet, ProcessTree,
    StochasticBusinessProcessModelAndNotation, StochasticLabelledPetriNet, StochasticProcessTree,
};

/// Annotate a model with random stochastic information.
pub trait DiscoverRandom {
    /// The return type.
    type T;

    /// Annotate a model with random stochastic information.
    fn discover_random(self, seed: Seed) -> Self::T;
}

impl DiscoverRandom for BusinessProcessModelAndNotation {
    type T = StochasticBusinessProcessModelAndNotation;

    fn discover_random(mut self, mut seed: Seed) -> StochasticBusinessProcessModelAndNotation {
        let global_indices = self
            .sequence_flows()
            .iter()
            .map(|sequence_flow| sequence_flow.global_index())
            .collect::<Vec<_>>();

        for global_index in global_indices {
            self.global_index_2_sequence_flow_mut(global_index)
                .unwrap()
                .weight = Some(Fraction::random_non_zero_probability(10, seed));
            seed = seed.next();
        }
        self.try_into().unwrap()
    }
}

impl DiscoverRandom for LabelledPetriNet {
    type T = StochasticLabelledPetriNet;

    fn discover_random(self, mut seed: Seed) -> StochasticLabelledPetriNet {
        let len = self.transition2input_places.len();
        let mut weights = Vec::with_capacity(len);
        for _ in 0..len {
            weights.push(Fraction::random_non_zero_probability(10, seed));
            seed = seed.next()
        }
        (self, weights).into()
    }
}

impl DiscoverRandom for ProcessTree {
    type T = StochasticProcessTree;

    fn discover_random(self, mut seed: Seed) -> StochasticProcessTree {
        let termination = Fraction::random_non_zero_probability(10, Fraction::random_seed());

        let len = self.number_of_leaves();
        let mut weights = Vec::with_capacity(len);
        for _ in 0..len {
            weights.push(Fraction::random_non_zero_probability(10, seed));
            seed = seed.next();
        }

        (self, weights, termination).try_into().unwrap()
    }
}
