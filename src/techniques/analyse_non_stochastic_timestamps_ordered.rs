use crate::ebi_traits::EbiTraitEventLogEventAttributes;
use ebi_objects::{anyhow::Result, ebi_objects::executions::Execution, Executions};

/// Compute whether all appearing timestamps are in increasing order.
pub trait AnalyseNonStochasticAreTimestampsOrdered {
    /// Returns whether all appearing timestamps are in increasing order.
    fn are_timestamps_ordered(&self) -> Result<bool>;
}

impl AnalyseNonStochasticAreTimestampsOrdered for Executions {
    fn are_timestamps_ordered(&self) -> Result<bool> {
        self.executions.are_timestamps_ordered()
    }
}

impl AnalyseNonStochasticAreTimestampsOrdered for Vec<Execution> {
    fn are_timestamps_ordered(&self) -> Result<bool> {
        let mut last_timestamp = None;
        for execution in self {
            if let Some(time) = execution.time_of_execution {
                if let Some(lt) = last_timestamp
                    && time < lt
                {
                    log::info!(
                        "A trace contains a timestamp {time} which is before an earlier timestamp {lt}."
                    );
                    return Ok(false);
                }
                last_timestamp = Some(time);
            }
        }
        Ok(true)
    }
}

impl AnalyseNonStochasticAreTimestampsOrdered for dyn EbiTraitEventLogEventAttributes {
    fn are_timestamps_ordered(&self) -> Result<bool> {
        if let Some(it) = self.iter_time_and_events() {
            for trace in it {
                let mut last_timestamp = None;
                for (_, timestamp) in trace {
                    if let Some(time) = timestamp {
                        if let Some(lt) = last_timestamp
                            && time < lt
                        {
                            log::info!(
                                "A trace contains a timestamp {time} which is before an earlier timestamp {lt}."
                            );
                            return Ok(false);
                        }
                        last_timestamp = Some(time);
                    }
                }
            }
            Ok(true)
        } else {
            Ok(true)
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::{
        ebi_framework::trait_importers::ToEventLogEventAttributesTrait,
        techniques::analyse_non_stochastic_timestamps_ordered::AnalyseNonStochasticAreTimestampsOrdered,
    };
    use ebi_objects::ebi_objects::event_log_event_attributes::EventLogEventAttributes;
    use std::fs::{self};

    #[test]
    fn equal_order() {
        let fin = fs::read_to_string("testfiles/a-b.xes").unwrap();
        let log = fin.parse::<EventLogEventAttributes>().unwrap();
        let d = log.to_event_log_event_attributes_trait();

        assert!(d.are_timestamps_ordered().unwrap())
    }
}
