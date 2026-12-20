use crate::{
    ebi_framework::{EbiInput, FromEbiTraitObject},
    ebi_traits::{EbiTraitFiniteStochasticLanguage, EbiTraitQueriableStochasticLanguage},
    helpers::StochasticMarkovianAbstraction,
    techniques::{
        ChiSquareStochasticConformance, ConformanceHellinger, ConformanceUnitEarthMovers,
    },
};
use ebi_objects::{
    anyhow::{anyhow, Result},
    ebi_arithmetic::Fraction,
    ebi_derive::EbiInputEnum,
    FiniteStochasticLanguage,
};

/// Supported distance metrics for Markovian abstraction comparison.
#[derive(Clone, Copy, Debug, EbiInputEnum)]
pub enum DistanceMeasure {
    /// Chi-square stochastic conformance.
    CSSC,

    /// Hellinger stochastic conformance.
    HSC,

    /// Unit earth movers' stochastic conformance.
    UEMSC,
}

impl DistanceMeasure {
    /// Applies the distance measure to two finite stochastic languages.
    /// The caller must ensure that the activity keys match.
    pub fn apply(
        &self,
        language1: &mut dyn EbiTraitFiniteStochasticLanguage,
        language2: &mut dyn EbiTraitQueriableStochasticLanguage,
    ) -> Result<Fraction> {
        match self {
            DistanceMeasure::CSSC => language1.chi_square_stochastic_conformance(language2),
            DistanceMeasure::HSC => language1.hellinger_stochastic_conformance(language2),
            DistanceMeasure::UEMSC => language1.unit_earth_movers_stochastic_conformance(language2),
        }
    }
}

/// Conduct a Markovian abstraction, and compute a distance on it.
pub trait ConformanceMarkovian {
    /// Compare `self` with a stochastic labelled Petri net using the selected distance measure over their k-th order Markovian abstractions, and return a conformance score between 0 and 1 (both inclusive) where 1 means a perfect match.
    fn markovian_conformance(
        self,
        other: StochasticMarkovianAbstraction,
        measure: DistanceMeasure,
    ) -> Result<Fraction>;
}

impl ConformanceMarkovian for StochasticMarkovianAbstraction {
    fn markovian_conformance(
        mut self,
        mut other: StochasticMarkovianAbstraction,
        measure: DistanceMeasure,
    ) -> Result<Fraction> {
        // Check that the orders match
        if self.order != other.order {
            return Err(anyhow!("order of to-be compared abstractions must match"));
        }

        // Check the value of k
        if self.order < 1 {
            return Err(anyhow!("order must be at least 1"));
        }

        // Both markovian abstractions have had artificial start and end activities inserted, though these may have different names.
        // Harmonise them.
        self.harmonise_start_end(&mut other);

        //compute stochastic languages
        let mut abslang1 = FiniteStochasticLanguage::from(self);
        let mut abslang2 = FiniteStochasticLanguage::from(other);

        measure.apply(&mut abslang1, &mut abslang2)
    }
}

#[cfg(test)]
mod tests {
    use crate::{
        helpers::AbstractStochasticMarkovian,
        techniques::conformance_markovian::{ConformanceMarkovian, DistanceMeasure},
    };
    use ebi_objects::{
        ebi_arithmetic::Fraction, FiniteStochasticLanguage, StochasticLabelledPetriNet,
    };
    use std::fs;

    #[test]
    fn eduardo_paper_test() {
        let fin3 = fs::read_to_string("testfiles/seq(a,xor(seq(f,and(c,b)),seq(f,loop(d,e))).slpn")
            .unwrap();
        let mut slpn = fin3.parse::<StochasticLabelledPetriNet>().unwrap();

        let slpn_abstraction = slpn.abstract_markovian(2).unwrap();
        println!("{}", slpn_abstraction);

        let fin4 = fs::read_to_string("testfiles/acb-abc-ad-aded-adeded-adededed.slang").unwrap();
        let mut slang = fin4.parse::<FiniteStochasticLanguage>().unwrap();

        let slang_abstraction = slang.abstract_markovian(2).unwrap();
        println!("{}", slang_abstraction);

        let result = slpn_abstraction
            .markovian_conformance(slang_abstraction, DistanceMeasure::UEMSC)
            .unwrap();
        assert_eq!(result, Fraction::from((6383, 10005)));
    }
}
