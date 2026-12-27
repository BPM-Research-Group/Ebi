use ebi_objects::{
    anyhow::{anyhow, Result},
    ebi_arithmetic::{Fraction, Signed},
    DirectlyFollowsGraph, StochasticLabelledPetriNet, StochasticProcessTree,
};

/// Multiply all weights with a common factor, which keeps the stochastic behaviour unchanged.
pub trait MultiplyWeights {
    /// Updates the struct by multiplying all weights with `factor`.
    /// Does not change the stochastic behaviour.
    ///
    /// Returns an error if `factor` is not positive, and the struct remains unchanged.
    fn multiply_weights(&mut self, factor: impl Into<Fraction>) -> Result<()> {
        let factor = factor.into();
        if factor.is_not_positive() {
            return Err(anyhow!("Factor is not positive."));
        }
        self.multiply_weights_unchecked(&factor);
        Ok(())
    }

    /// Updates the struct by multiplying all weights with `factor`.
    /// Does not change the stochastic behaviour.
    ///
    /// It is the responsibility of the caller to ensure that `factor` is positive.
    fn multiply_weights_unchecked(&mut self, factor: &Fraction);
}

impl MultiplyWeights for StochasticProcessTree {
    fn multiply_weights_unchecked(&mut self, factor: &Fraction) {
        let (x, y) = self.weights_mut_unchecked();
        *y *= factor;
        x.for_each(|z| *z *= factor);
    }
}

impl MultiplyWeights for StochasticLabelledPetriNet {
    fn multiply_weights_unchecked(&mut self, factor: &Fraction) {
        self.weights_mut_unchecked().for_each(|y| *y *= factor);
    }
}

impl MultiplyWeights for DirectlyFollowsGraph {
    fn multiply_weights_unchecked(&mut self, factor: &Fraction) {
        let (a, b, c, d) = self.weights_mut_unchecked();
        a.for_each(|f| *f *= factor);
        b.for_each(|f| *f *= factor);
        c.for_each(|f| *f *= factor);
        *d *= factor;
    }
}
