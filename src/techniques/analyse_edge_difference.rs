use ebi_objects::{
    ebi_arithmetic::{Fraction, One, Signed, Zero},
    DirectlyFollowsGraph, TranslateActivityKey,
};
use itertools::Itertools;

/// Compute the number of edges that differ between two directly follows graphs.
pub trait AnalyseEdgeDifference {
    /// Returns the number of edges that differ between two directly follows graphs.
    fn edge_difference(&mut self, other: &mut Self) -> Fraction;

    /// Returns the number of distinct edges that differ between two directly follows graphs.
    fn edge_difference_no_freq(&mut self, other: &mut Self) -> Fraction;
}

impl AnalyseEdgeDifference for DirectlyFollowsGraph {
    fn edge_difference(&mut self, other: &mut Self) -> Fraction {
        other.translate_using_activity_key(&mut self.activity_key);

        //empty traces
        let mut result = (&self.empty_traces_weight - &other.empty_traces_weight).abs();

        //start activities
        for activity in self.activity_key.activities() {
            let start1 = self.start_activity_weight(*activity);
            let start2 = other.start_activity_weight(*activity);

            if start1 != start2 {
                log::debug!(
                    "start different: {} first {} second {}",
                    self.activity_key.activity_to_label(activity),
                    start1,
                    start2
                );
            }

            result += (start1 - start2).abs();
        }

        //end activities
        for activity in self.activity_key.activities() {
            let end1 = self.end_activity_weight(*activity);
            let end2 = other.end_activity_weight(*activity);

            if end1 != end2 {
                log::debug!(
                    "end different: {} first {} second {}",
                    self.activity_key.activity_to_label(activity),
                    end1,
                    end2
                );
            }

            result += (end1 - end2).abs();
        }

        //edges
        for (a, b) in self.activities().zip(self.activities()) {
            let e1 = self.edge_weight(a, b);

            let e2 = other.edge_weight(a, b);

            if e1 != e2 {
                log::debug!(
                    "edge different: {}->{} first {} second {}",
                    self.activity_key.activity_to_label(&a),
                    self.activity_key.activity_to_label(&b),
                    e1,
                    e2,
                );
            }
            result += (e1 - e2).abs();
        }

        result
    }

    fn edge_difference_no_freq(&mut self, other: &mut Self) -> Fraction {
        // Align activity keys between the two graphs
        other.translate_using_activity_key(&mut self.activity_key);

        let one = Fraction::one();

        let is_present = |w: &Fraction| !w.is_zero();

        let mut result = Fraction::zero();

        //empty traces
        let empty1 = is_present(&self.empty_traces_weight);
        let empty2 = is_present(&other.empty_traces_weight);
        if empty1 != empty2 {
            log::debug!(
                "empty trace presence differs: first={} second={}",
                empty1,
                empty2
            );
            result += &one;
        }

        //start activities
        for activity in self.activity_key.activities() {
            let start1 = &self.start_activity_weight(*activity);
            let start2 = &other.start_activity_weight(*activity);

            let p1 = is_present(start1);
            let p2 = is_present(start2);

            if p1 != p2 {
                log::debug!(
                    "start presence different: {} first={} second={}",
                    self.activity_key.activity_to_label(activity),
                    p1,
                    p2
                );
                result += &one;
            }
        }

        //end activities
        for activity in self.activity_key.activities() {
            let end1 = &self.end_activity_weight(*activity);
            let end2 = &other.end_activity_weight(*activity);

            let p1 = is_present(end1);
            let p2 = is_present(end2);

            if p1 != p2 {
                log::debug!(
                    "end presence different: {} first={} second={}",
                    self.activity_key.activity_to_label(activity),
                    p1,
                    p2
                );
                result += &one;
            }
        }

        //edges
        let activities = self.activity_key.activities().collect_vec();

        for &a in &activities {
            for &b in &activities {
                let e1 = self.edge_weight(*a, *b);
                let e2 = other.edge_weight(*a, *b);

                let p1 = is_present(e1);
                let p2 = is_present(e2);

                if p1 != p2 {
                    log::debug!(
                        "edge presence different: {}->{} first={} second={}",
                        self.activity_key.activity_to_label(a),
                        self.activity_key.activity_to_label(b),
                        p1,
                        p2,
                    );
                    result += &one;
                }
            }
        }

        result
    }
}
