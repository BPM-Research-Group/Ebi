use crate::{
    ebi_traits::{EbiTraitFiniteStochasticLanguage, EbiTraitQueriableStochasticLanguage},
    semantics::FollowerSemantics,
};
use ebi_objects::{
    anyhow::Result,
    ebi_arithmetic::{FractionToReal, LogOf, OneMinus, Real, Signed, Sqrt, Zero},
};

/// Compute the Jensen-Shannon conformance, using (Tian Li, Leemans, Polyvyanyy, 2024).
pub trait ConformanceJensenShannon {
    /// Returns the Jensen-Shannon conformance, when the inputs are two logs.
    ///
    /// See also [Self::jssc_log2model()].
    fn jssc_log2log(
        &mut self,
        event_log2: &mut dyn EbiTraitFiniteStochasticLanguage,
    ) -> Result<Real>;

    /// Returns the Jensen-Shannon conformance, when the inputs are a log and a model.
    ///
    /// See also [Self::jssc_log2log()].
    fn jssc_log2model(
        &mut self,
        logmodel2: &mut dyn EbiTraitQueriableStochasticLanguage,
    ) -> Result<Real>;
}

impl<T> ConformanceJensenShannon for T
where
    T: EbiTraitFiniteStochasticLanguage + ?Sized,
{
    fn jssc_log2log(
        &mut self,
        event_log2: &mut dyn EbiTraitFiniteStochasticLanguage,
    ) -> Result<Real> {
        self.translate_using_activity_key(event_log2.activity_key_mut());

        let mut sum = Real::zero();

        let mut log1_prob_intersection_sum = Real::zero();
        let mut log2_prob_intersection_sum = Real::zero();

        for (trace1, probability1) in self.iter_traces_probabilities() {
            let p1 = probability1.to_real();
            for (trace2, probability2) in event_log2.iter_traces_probabilities() {
                if trace1 == trace2 {
                    let p2 = probability2.to_real();
                    log1_prob_intersection_sum += &p1;
                    log2_prob_intersection_sum += &p2;
                    sum += Real::n_log_n_of(p1.clone())?;
                    sum += Real::n_log_n_of(p2.clone())?;
                    sum -= Real::n_log_n_of(&p1 + &p2)?;
                    sum += &p1;
                    sum += &p2; // move it out of the loop and handle at the end
                }
            }
        }

        log1_prob_intersection_sum = log1_prob_intersection_sum.one_minus();
        log1_prob_intersection_sum += log2_prob_intersection_sum.one_minus();
        sum += log1_prob_intersection_sum;

        sum /= 2usize;

        Ok(sum.sqrt()?.one_minus())
    }

    fn jssc_log2model(
        &mut self,
        language2: &mut dyn EbiTraitQueriableStochasticLanguage,
    ) -> Result<Real> {
        let mut sum = Real::zero();
        let mut sum4model = Real::zero();
        let mut sum4log = Real::zero();
        self.translate_using_activity_key(language2.activity_key_mut());

        for (trace, probability1) in self.iter_traces_probabilities() {
            let p1 = probability1.to_real();
            let probability2 = language2.get_probability(&FollowerSemantics::Trace(trace))?;
            let p2 = probability2.to_real();
            if probability2.is_positive() {
                sum4log += &p1;
                sum4model += &p2;
                sum += Real::n_log_n_of(p1.clone())?;
                sum += Real::n_log_n_of(p2.clone())?;
                sum -= Real::n_log_n_of(&p1 + &p2)?;
                sum += &p1 + &p2;
            }
        }
        sum4log = sum4log.one_minus();
        sum4log += sum4model.one_minus();
        sum += sum4log;
        sum /= 2usize;

        Ok(sum.sqrt()?.one_minus())
    }
}

#[cfg(test)]
mod tests {
    use crate::{
        ebi_traits::EbiTraitFiniteStochasticLanguage,
        techniques::conformance_jensen_shannon::ConformanceJensenShannon,
    };
    use ebi_objects::{
        ebi_arithmetic::{r, r0, OneMinus, Sqrt},
        EventLog, FiniteStochasticLanguage, StochasticLabelledPetriNet,
    };
    use std::fs;

    #[test]
    fn jssc() {
        let fin1 = fs::read_to_string("testfiles/aa-ab-ba_ali.slpn").unwrap();
        let mut slpn = fin1.parse::<StochasticLabelledPetriNet>().unwrap();

        let fin2 = fs::read_to_string("testfiles/a-b.xes").unwrap();
        let log = fin2.parse::<EventLog>().unwrap();

        let mut slang: Box<dyn EbiTraitFiniteStochasticLanguage> =
            Box::new(Into::<FiniteStochasticLanguage>::into(log));

        let mut x = r!(2);
        x /= 2;
        let answer = x.sqrt().unwrap().one_minus();

        assert_eq!(slang.jssc_log2model(&mut slpn).unwrap(), answer);
    }

    #[test]
    fn jssc_activity_key() {
        let fin1 = fs::read_to_string("testfiles/aa.slang").unwrap();
        let slang1 = fin1.parse::<FiniteStochasticLanguage>().unwrap();

        let fin2 = fs::read_to_string("testfiles/aa.slang").unwrap();
        let mut slang2 = fin2.parse::<FiniteStochasticLanguage>().unwrap();

        let mut slang1: Box<dyn EbiTraitFiniteStochasticLanguage> = Box::new(slang1);

        let jssc = slang1.jssc_log2log(&mut slang2).unwrap();

        let right_side = r0!();
        assert_eq!(jssc, right_side.sqrt().unwrap().one_minus())
    }
}
