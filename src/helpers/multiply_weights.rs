use ebi_objects::{
    anyhow::{anyhow, Result},
    ebi_arithmetic::{Fraction, Signed},
    StochasticProcessTree,
};

pub trait MultiplyWeights {
    /// Updates the struct by multiplying all weights with `factor`.
    /// Does not change the stochastic behaviour.
    ///
    /// Returns an error if `factor` is not positive.
    fn multiply_weights(&mut self, factor: impl Into<Fraction>) -> Result<()>;
}

impl MultiplyWeights for StochasticProcessTree {
    fn multiply_weights(&mut self, factor: impl Into<Fraction>) -> Result<()> {
        let factor = factor.into();
        if factor.is_not_positive() {
            return Err(anyhow!("Factor is not positive."));
        }
        let (x, y) = self.weights_mut_unchecked();
        *y *= &factor;
        x.for_each(|z| *z *= &factor);

        Ok(())
    }
}
