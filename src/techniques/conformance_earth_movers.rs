use crate::{ebi_traits::EbiTraitFiniteStochasticLanguage, helpers::WeightedDistanceMatrix};
use ebi_objects::{anyhow::Result, ebi_arithmetic::Fraction};

/// Calculate the Earth Movers Stochastic Conformance (EMSC) between two finite stochastic languages, using (Leemans, van der Aalst, Brockhoff, Polyvyanyy, 2021).
pub trait ConformanceEarthMovers {
    /// Calculate the Earth Movers Stochastic Conformance (EMSC) between two finite stochastic languages, using (Leemans, van der Aalst, Brockhoff, Polyvyanyy, 2021).
    ///
    /// Both inputs are mutable, as one is translated into the other.
    fn earth_movers_stochastic_conformance(
        &mut self,
        lang_b: &mut dyn EbiTraitFiniteStochasticLanguage,
    ) -> Result<Fraction>;
}

/// Compute EMSC on a matrix of distances.
pub trait ConformanceEarthMoversOnDistances {
    /// Returns EMSC.
    fn earth_movers_stochastic_conformance(&self) -> Result<Fraction>;
}

impl<T> ConformanceEarthMovers for T
where
    T: EbiTraitFiniteStochasticLanguage + ?Sized,
{
    /// Calculate the Earth Movers Stochastic Conformance (EMSC) between two finite stochastic languages.
    /// Return its value as a Fraction within the range [0, 1].
    ///
    /// # Description
    /// Function is called on the first language, the second language is passed as an argument.
    /// Note that the second language is mutable, as the it is necessary to translate it to match the first language.
    ///
    /// # Example
    /// ```ignore
    /// lang_a.earth_movers_stochastic_conformance(lang_b.as_mut())
    /// ```
    fn earth_movers_stochastic_conformance(
        &mut self,
        lang_b: &mut dyn EbiTraitFiniteStochasticLanguage,
    ) -> Result<Fraction> {
        lang_b.translate_using_activity_key(self.activity_key_mut());
        let distances = WeightedDistanceMatrix::new(self, lang_b);
        distances.earth_movers_stochastic_conformance()
    }
}
