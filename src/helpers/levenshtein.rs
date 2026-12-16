use ebi_objects::{
    ebi_arithmetic::{Fraction, Zero},
    Activity,
};

/// Calculates the minimum number of insertions, deletions, and substitutions
/// required to change one sequence into the other.
pub trait Levenshtein {
    /// Returns the minimum number of insertions, deletions, and substitutions
    /// required to change one sequence into the other.
    fn levensthein(&self, other: &Self) -> usize;

    /// Returns the minimum number of insertions, deletions, and substitutions
    /// required to change one sequence into the other, divided by the maximum length of the traces.
    fn normalised_levenshtein(&self, other: &Self) -> Fraction;
}

impl Levenshtein for Vec<Activity> {
    fn levensthein(&self, other: &Self) -> usize {
        strsim::generic_levenshtein(self, other)
    }

    fn normalised_levenshtein(&self, other: &Self) -> Fraction {
        if !self.is_empty() || !other.is_empty() {
            let dist = strsim::generic_levenshtein(self, other);
            Fraction::from((dist, self.len().max(other.len())))
        } else {
            Fraction::zero()
        }
    }
}
