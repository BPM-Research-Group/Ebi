use ebi_objects::{
    ebi_arithmetic::{Fraction, One},
    BusinessProcessModelAndNotation, LabelledPetriNet, ProcessTree,
    StochasticBusinessProcessModelAndNotation, StochasticLabelledPetriNet, StochasticProcessTree,
};

/// Annotate a model with unit stochastic information.
pub trait DiscoverUniform {
    /// The return type.
    type T;

    /// Annotate a model with unit stochastic information.
    fn discover_uniform(self) -> Self::T;
}

impl DiscoverUniform for BusinessProcessModelAndNotation {
    type T = StochasticBusinessProcessModelAndNotation;

    fn discover_uniform(mut self) -> StochasticBusinessProcessModelAndNotation {
        let global_indices = self
            .sequence_flows()
            .iter()
            .map(|sequence_flow| sequence_flow.global_index())
            .collect::<Vec<_>>();

        for global_index in global_indices {
            self.global_index_2_sequence_flow_mut(global_index)
                .unwrap()
                .weight = Some(Fraction::one());
        }
        self.try_into().unwrap()
    }
}

impl DiscoverUniform for LabelledPetriNet {
    type T = StochasticLabelledPetriNet;

    fn discover_uniform(self) -> Self::T {
        let len = self.transition2input_places.len();
        (self, vec![Fraction::one(); len]).into()
    }
}

impl DiscoverUniform for ProcessTree {
    type T = StochasticProcessTree;

    fn discover_uniform(self) -> StochasticProcessTree {
        let len = self.number_of_leaves();
        (self, vec![Fraction::one(); len], Fraction::one())
            .try_into()
            .unwrap()
    }
}

#[cfg(test)]
mod tests {
    use crate::techniques::DiscoverUniform;
    use ebi_objects::{LabelledPetriNet, ProcessTree};
    use std::fs;

    #[test]
    fn lpn_uniform() {
        let fin = fs::read_to_string("testfiles/aa-ab-ba.lpn").unwrap();
        let lpn = Box::new(fin.parse::<LabelledPetriNet>().unwrap());
        let slpn = lpn.discover_uniform();
        let fout = fs::read_to_string("testfiles/aa-ab-ba_uni.slpn").unwrap();
        assert_eq!(fout, slpn.to_string())
    }

    #[test]
    fn tree_uniform() {
        let fin = fs::read_to_string("testfiles/seq(a-xor(b-c)).ptree").unwrap();
        let lpn = Box::new(fin.parse::<ProcessTree>().unwrap());
        let slpn = lpn.discover_uniform();
        let fout = fs::read_to_string("testfiles/seq(a-xor(b-c))-uniform.sptree").unwrap();
        assert_eq!(fout, slpn.to_string())
    }
}
