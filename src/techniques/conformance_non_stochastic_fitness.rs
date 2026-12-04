use ebi_objects::{
    ebi_arithmetic::{Fraction, Zero},
    ebi_objects::language_of_alignments::Move,
    StochasticLanguageOfAlignments,
};

/// Compute the fraction of correct moves over the fraction of all moves in an alignment.
pub trait ConformanceNonStochasticFitness {
    /// Returns the fraction of correct moves over the fraction of all moves in an alignment, taking weights into account.
    fn trace_fitness(self) -> Fraction;
}

impl ConformanceNonStochasticFitness for StochasticLanguageOfAlignments {
    fn trace_fitness(self) -> Fraction {
        let mut sum = Fraction::zero();
        for (alignment, mut probability) in self {
            let mut count_synchronous = 0usize;
            let mut count_moves = 0usize;
            for movee in alignment {
                match movee {
                    Move::LogMove { .. } => count_moves += 1,
                    Move::ModelMove { .. } => count_moves += 1,
                    Move::SynchronousMove { .. } => {
                        count_moves += 1;
                        count_synchronous += 1;
                    }
                    Move::SilentMove { .. } => {}
                }
            }
            probability *= Fraction::from((count_synchronous, count_moves));
            sum += probability;
        }
        sum
    }
}

#[cfg(test)]
mod tests {
    use crate::techniques::conformance_non_stochastic_fitness::ConformanceNonStochasticFitness;
    use ebi_objects::{ebi_arithmetic::Fraction, StochasticLanguageOfAlignments};
    use std::fs;

    #[test]
    fn trace_fitness_test() {
        let fin = fs::read_to_string("testfiles/aa-ab-ba.sali").unwrap();
        let sali = fin.parse::<StochasticLanguageOfAlignments>().unwrap();

        assert_eq!(sali.trace_fitness(), Fraction::from((7, 15)));
    }
}
