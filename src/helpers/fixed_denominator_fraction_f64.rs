use ebi_objects::{
    anyhow::Result,
    ebi_arithmetic::{fraction::FractionF64, MaybeExact, Zero},
};
use std::{
    borrow::Borrow,
    ops::{AddAssign, Mul},
    sync::Arc,
};

/// A fixed denominator fraction is a fraction on which a limited set of operations is available.
/// In return, the denominator is fixed and operations are much cheaper.
#[derive(Clone)]
pub struct FixedDenominatorFractionF64(f64);

impl FixedDenominatorFractionF64 {
    /// Create a vector of fractions that share the same denominator.
    pub fn create(fractions: &[Arc<FractionF64>]) -> Result<Vec<Arc<Self>>> {
        Ok(fractions
            .iter()
            .map(|f| Arc::new(Self(f.approx().unwrap())))
            .collect())
    }

    /// Convert to a [FractionF64].
    pub fn to_fraction(self) -> FractionF64 {
        FractionF64::from(self.0)
    }
}

impl Zero for FixedDenominatorFractionF64 {
    fn zero() -> Self {
        Self(0.0)
    }

    fn is_zero(&self) -> bool {
        self.0.is_zero()
    }
}

impl<T> AddAssign<T> for FixedDenominatorFractionF64
where
    T: Borrow<FixedDenominatorFractionF64>,
{
    fn add_assign(&mut self, rhs: T) {
        self.0.add_assign(rhs.borrow().0);
    }
}

impl AddAssign<&Arc<FixedDenominatorFractionF64>> for FixedDenominatorFractionF64 {
    fn add_assign(&mut self, rhs: &Arc<FixedDenominatorFractionF64>) {
        self.0.add_assign(rhs.as_ref().0);
    }
}

impl Mul<u64> for FixedDenominatorFractionF64 {
    type Output = FixedDenominatorFractionF64;

    fn mul(self, rhs: u64) -> Self::Output {
        Self(self.0 * rhs as f64)
    }
}
