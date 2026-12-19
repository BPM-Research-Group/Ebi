use ebi::techniques::ConformanceEarthMovers;
use ebi_objects::ebi_arithmetic::{Fraction, One};
use ebi_objects::FiniteStochasticLanguage;
use std::fs;

#[test]
fn earth_movers_test() {
    // Read the first file and box it
    let fin1 = fs::read_to_string("testfiles/empty_trace.slang").unwrap();
    let mut slang1 = fin1.parse::<FiniteStochasticLanguage>().unwrap();
    // Read the second file and box it
    let fin2 = fs::read_to_string("testfiles/empty_trace.slang").unwrap();
    let mut slang2 = fin2.parse::<FiniteStochasticLanguage>().unwrap();
    // Compute EMSC
    let emsc = slang1
        .earth_movers_stochastic_conformance(&mut slang2)
        .unwrap();
    assert_eq!(emsc, Fraction::one());
}
