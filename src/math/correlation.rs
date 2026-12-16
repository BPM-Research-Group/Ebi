use ebi_objects::{
    anyhow::{Result, anyhow}, ebi_arithmetic::{Fraction, Real, Zero},
};

pub fn correlation(pairs: &[(Fraction, Fraction)]) -> Result<Real> {
    let mut sum_xy = Real::zero();
    let mut sum_x = Real::zero();
    let mut sum_y = Real::zero();
    let mut sum_x_squared = Real::zero();
    let mut sum_y_squared = Real::zero();

    let n = Real::from(pairs.len());
    for (x, y) in pairs {
        sum_xy += x * y;
        sum_x += x;
        sum_y += y;
        sum_x_squared += x * x;
        sum_y_squared += y * y;
    }

    let num = Root::from(&(&n * &sum_xy) - &(&sum_x * &sum_y));
    let den_x = Root::of(&(&n * &sum_x_squared) - &(&sum_x * &sum_x))?;
    let den_y = Root::of(&(&n * &sum_y_squared) - &(&sum_y * &sum_y))?;

    if den_x.is_zero() || den_y.is_zero() {
        return Err(anyhow!("The standard deviation is zero."));
    }

    let result = num / (den_x * den_y);

    Ok(result)
}
