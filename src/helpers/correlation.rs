use ebi_objects::{
    anyhow::{anyhow, Result},
    ebi_arithmetic::{Fraction, FractionToReal, Real, Sqrt, Zero},
};

/// Computes the Spearman correlation.
pub trait Correlation {
    /// Returns the Spearman correlation.
    fn correlation(pairs: &[(Self, Self)]) -> Result<Real>
    where
        Self: Sized;
}

impl Correlation for Fraction {
    fn correlation(pairs: &[(Self, Self)]) -> Result<Real>
    where
        Self: Sized,
    {
        let mut sum_xy = Fraction::zero();
        let mut sum_x = Fraction::zero();
        let mut sum_y = Fraction::zero();
        let mut sum_x_squared = Fraction::zero();
        let mut sum_y_squared = Fraction::zero();

        let n = Fraction::from(pairs.len());
        for (x, y) in pairs {
            sum_xy += x * y;
            sum_x += x;
            sum_y += y;
            sum_x_squared += x * x;
            sum_y_squared += y * y;
        }

        let num = &(&n * &sum_xy) - &(&sum_x * &sum_y);

        //transform to real
        let num = num.to_real();
        let sum_x_squared = sum_x_squared.to_real();
        let sum_y_squared = sum_y_squared.to_real();
        let sum_x = sum_x.to_real();
        let sum_y = sum_y.to_real();
        let n = n.to_real();

        let den_x = (&(&n * &sum_x_squared) - &(&sum_x * &sum_x)).sqrt()?;
        let den_y = (&(&n * &sum_y_squared) - &(&sum_y * &sum_y)).sqrt()?;

        if den_x.is_zero() || den_y.is_zero() {
            return Err(anyhow!("The standard deviation is zero."));
        }

        let result = num / (den_x * den_y);

        result
    }
}
