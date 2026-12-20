use crate::{ebi_framework::EbiCommand, helpers::Levenshtein};
#[cfg(any(
    all(
        not(feature = "eexactarithmetic"),
        not(feature = "eapproximatearithmetic")
    ),
    all(feature = "eexactarithmetic", feature = "eapproximatearithmetic"),
    all(feature = "eexactarithmetic", not(feature = "eapproximatearithmetic")),
))]
use ebi_objects::anyhow::Result;
#[cfg(any(
    all(
        not(feature = "eexactarithmetic"),
        not(feature = "eapproximatearithmetic")
    ),
    all(feature = "eexactarithmetic", feature = "eapproximatearithmetic"),
    all(feature = "eexactarithmetic", not(feature = "eapproximatearithmetic")),
))]
use ebi_objects::ebi_arithmetic::malachite::Natural;
use ebi_objects::{
    ebi_arithmetic::{Fraction, Zero},
    IntoRefTraceIterator, NumberOfTraces,
};
use rayon::iter::{IntoParallelIterator, ParallelIterator};
use std::fmt::Debug;
use std::{iter::FusedIterator, sync::Arc};

/// Operations and methods on a matrix of distances, where the elements have weights that can be easily changed.
pub trait WeightedDistances: Send + Sync + Debug {
    /// Returns the number of elements in the A direction.
    fn len_a(&self) -> usize;

    /// Returns the number of elements in the B direction.
    fn len_b(&self) -> usize;

    /// Returns a reference to the weight set for the element in the A direction.
    fn weight_a(&self, index_a: usize) -> &Fraction;

    /// Returns a mutable reference to the weight set for the element in the A direction.
    fn weight_a_mut(&mut self, index_a: usize) -> &mut Fraction;

    /// Returns a reference to the weight set for the element in the B direction.
    fn weight_b(&self, index_b: usize) -> &Fraction;

    /// Returns a mutable reference to the weight set for the element in the B direction.
    fn weight_b_mut(&mut self, index_b: usize) -> &mut Fraction;

    /// Returns the distance.
    fn distance(&self, index_a: usize, index_b: usize) -> &Fraction;

    /// Returns an iterator over (index_a, index_b, distance).
    fn iter(&self) -> Box<dyn Iterator<Item = (usize, usize, &Fraction)> + '_>;

    /// Clone the weights of the matrix. Should not clone the distances themselves, only the weights.
    fn clone(&self) -> Box<dyn WeightedDistances>;

    /// Clone the matrix and set all weights to zero.
    fn clone_weights_zero(&self) -> Box<dyn WeightedDistances>;

    #[cfg(any(
        all(
            not(feature = "eexactarithmetic"),
            not(feature = "eapproximatearithmetic")
        ),
        all(feature = "eexactarithmetic", feature = "eapproximatearithmetic"),
        all(feature = "eexactarithmetic", not(feature = "eapproximatearithmetic")),
    ))]
    /// Only call in exact mode.
    fn lowest_common_multiple_denominators_distances(&self) -> Result<Natural>;

    #[cfg(any(
        all(
            not(feature = "eexactarithmetic"),
            not(feature = "eapproximatearithmetic")
        ),
        all(feature = "eexactarithmetic", feature = "eapproximatearithmetic"),
        all(feature = "eexactarithmetic", not(feature = "eapproximatearithmetic")),
    ))]
    /// Only call in exact mode.
    fn lowest_common_multiple_denominators_weights(&self) -> Result<Natural>;
}

/// A matrix of distances between a language and itself.
pub struct TriangularDistanceMatrix {
    len: usize, //length of one side of the matrix
    pub(crate) distances: Vec<Arc<Fraction>>,
    zero: Arc<Fraction>,
}

impl TriangularDistanceMatrix {
    /// Create a new [TriangularDistanceMatrix] from a trace iterator.
    pub fn new<T>(log: &T) -> Self
    where
        T: NumberOfTraces + IntoRefTraceIterator + ?Sized,
    {
        log::info!("Compute distances");
        let progress_bar = EbiCommand::get_progress_bar_ticks(Self::get_number_of_distances(
            log.number_of_traces(),
        ));

        let len = log.number_of_traces();
        let log = Arc::new(log);

        let distances = (0..Self::get_number_of_distances(len))
            .into_par_iter()
            .map(|index| {
                let log = Arc::clone(&log);
                let i = Self::get_i(index);
                let j = Self::get_j(index, i);

                let trace1 = log.iter_traces().nth(i).unwrap();
                let trace2 = log.iter_traces().nth(j).unwrap();

                let result = trace1.normalised_levenshtein(trace2);
                progress_bar.inc(1);
                result
            })
            .collect::<Vec<_>>();
        let distances = distances.into_iter().map(Arc::new).collect();

        progress_bar.finish_and_clear();

        Self {
            len,
            distances,
            zero: Arc::new(Fraction::zero()),
        }
    }

    /// Return the lenghth of one side of the matrix
    pub fn len(&self) -> usize {
        self.len
    }

    /// Returns whether the matrix is empty.
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// Returns a zero value.
    pub fn get_zero(&self) -> Arc<Fraction> {
        self.zero.clone()
    }

    /**
     * Expensive function; avoid
     */
    fn get_i(index: usize) -> usize {
        (1.0 + ((-1.0 + (1.0f64 + index as f64 * 8.0f64).sqrt()) / 2.0)).floor() as usize
    }

    fn get_j(index: usize, i: usize) -> usize {
        index - Self::get_index(i, 0)
    }

    fn get_index(i: usize, j: usize) -> usize {
        (i * (i - 1)) / 2 + j
    }

    fn get_number_of_distances(len: usize) -> usize {
        if len == 0 {
            return 0;
        }
        (len * (len - 1)) / 2
    }

    /// Returns the distance between item `i` and `j`.
    pub fn get(&self, i: usize, j: usize) -> &Arc<Fraction> {
        if i == j {
            &self.zero
        } else if i > j {
            &self.distances[Self::get_index(i, j)]
        } else {
            &self.distances[Self::get_index(j, i)]
        }
    }
}

impl<'a> IntoIterator for &'a TriangularDistanceMatrix {
    type Item = (usize, usize, usize, Arc<Fraction>);

    type IntoIter = TriangularIterator<'a>;

    fn into_iter(self) -> Self::IntoIter {
        TriangularIterator::new(self)
    }
}

impl Debug for TriangularDistanceMatrix {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Distances")
            .field("single_len", &self.len)
            .field("distances", &self.distances)
            .field("zero", &self.zero)
            .finish()
    }
}

pub struct TriangularIterator<'a> {
    i: usize,
    j: usize,
    index: usize,
    distances: &'a TriangularDistanceMatrix,
}

impl<'a> TriangularIterator<'a> {
    pub fn new(distances: &'a TriangularDistanceMatrix) -> Self {
        Self {
            i: 1,
            j: 0,
            index: 0,
            distances,
        }
    }
}

impl<'a> Iterator for TriangularIterator<'a> {
    type Item = (usize, usize, usize, Arc<Fraction>);

    /**
     * (i, j, index)
     */
    fn next(&mut self) -> Option<Self::Item> {
        if self.i >= self.distances.len {
            return None;
        }
        let result = Some((
            self.i,
            self.j,
            self.index,
            self.distances.distances[self.index].clone(),
        ));

        self.index += 1;
        self.j += 1;
        if self.j >= self.i {
            self.i += 1;
            self.j = 0;
        }

        result
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        (
            self.distances.distances.len() - self.index - 1,
            Some(self.distances.distances.len() - self.index - 1),
        )
    }
}

impl<'a> FusedIterator for TriangularIterator<'a> {}

impl<'a> ExactSizeIterator for TriangularIterator<'a> {}
