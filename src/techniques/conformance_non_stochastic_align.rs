use crate::{
    ebi_framework::{EbiCommand, EbiInput, EbiTraitObject, FromEbiTraitObject},
    ebi_traits::{
        EbiTraitEventLogEventAttributes, EbiTraitFiniteLanguage, EbiTraitFiniteStochasticLanguage,
    },
    techniques::conformance_non_stochastic_align_process_tree::{
        AstarTreeAligner, PolynomialTreeAligner,
    },
};
use ebi_derive::EbiInputEnum;
use ebi_objects::{
    anyhow::{anyhow, Context, Result},
    ebi_objects::language_of_alignments::Move,
    Activity, ActivityKey, EbiObject, LMove, LTrace, LanguageOfAlignments, LogOfAlignments,
    ProcessTree, StochasticLanguageOfAlignments,
};
use fnv::FnvBuildHasher;
use hashbrown::HashMap;
use intmap::IntMap;
use rayon::iter::{IntoParallelIterator, ParallelIterator};

/// Computes an optimal alignment between a trace or language and a struct, using one of several algorithms.
pub trait ConformanceNonStochasticAlign {
    /// Align a trace to the model, and returns the alignment and the cost.
    ///
    /// It is the responsibility of the caller to ensure that both inputs use the same [ActivityKey](crate::ActivityKey)s.
    fn align_trace(&self, trace: &[Activity]) -> Result<(Vec<Move>, usize)>;

    /// Align a finite language.
    ///
    /// It is the responsibility of the caller to ensure that both inputs use the same [ActivityKey](crate::ActivityKey)s.
    ///
    /// Note that [align_stochastic_language](ConformanceNonStochasticAlign::align_stochastic_language) is to be used to compute fitness and precision.
    fn align_language(&self, log: &dyn EbiTraitFiniteLanguage) -> Result<LanguageOfAlignments>;

    /// Align a finite stochastic language.
    ///
    /// It is the responsibility of the caller to ensure that both inputs use the same [ActivityKey](crate::ActivityKey)s.
    fn align_stochastic_language(
        &self,
        log: &dyn EbiTraitFiniteStochasticLanguage,
    ) -> Result<StochasticLanguageOfAlignments>;

    fn align_log_event_attributes(
        &self,
        log: &dyn EbiTraitEventLogEventAttributes,
    ) -> Result<LogOfAlignments>
    where
        Self: Sync,
    {
        //create a set of traces
        let mut cache = HashMap::<Vec<Activity>, Vec<usize>, FnvBuildHasher>::default();
        log.iter_traces()
            .enumerate()
            .for_each(|(trace_i, trace)| cache.entry_ref(trace).or_insert(vec![]).push(trace_i));
        let progress_bar = EbiCommand::get_progress_bar_ticks(cache.len());

        let traces = cache
            .into_par_iter()
            .map(|(trace, ltrace_indices)| {
                let (atrace, _) = self.align_trace(&trace)?;
                progress_bar.inc(1);
                Ok((atrace, ltrace_indices))
            })
            .collect::<Result<Vec<_>>>()
            .with_context(|| anyhow!("Aligning traces."))?;

        // unpack the set to the full traces
        // NB: it would be nice to parallelise this, but the resource_key does not allow that at the moment.
        let mut resource_key = ActivityKey::default();
        let mut ltraces = vec![];
        for (move_trace, ltrace_indices) in traces {
            for ltrace_index in ltrace_indices {
                let mut lmoves = Vec::with_capacity(move_trace.len());
                let mut event_i = 0;
                for amove in move_trace.iter() {
                    let event_attributes = if amove.is_log_move() || amove.is_synchronous_move() {
                        let ea =
                            log.get_event_attributes(ltrace_index, event_i)
                                .ok_or_else(|| {
                                    anyhow!(
                                        "Event {event_i} in trace {ltrace_index} does not exist."
                                    )
                                })?;
                        event_i += 1;
                        ea
                    } else {
                        IntMap::default()
                    };

                    let resource = log
                        .get_event_resource(ltrace_index, event_i)
                        .map(|s| resource_key.label_to_activity(s));

                    let time = log.get_event_time(ltrace_index, event_i);

                    let lmove = LMove::from((*amove, event_attributes, resource, time));
                    lmoves.push(lmove);
                }
                ltraces.push(LTrace::from((lmoves, IntMap::default())));
            }
        }

        Ok(LogOfAlignments::new(
            log.activity_key().clone(),
            resource_key,
            log.attribute_key().clone(),
            ltraces,
        ))
    }
}

#[derive(EbiInputEnum)]
pub enum AlignmentAlgorithm {
    Auto, //attempt tree, if not applicable apply astar
    Astar,
    Tree,
}

impl AlignmentAlgorithm {
    /// Execute the alignment algorithm. Input must be either a process tree or a semantics trait.
    /// Still, algorithms may be more strict.
    pub fn execute(
        &self,
        log: &dyn EbiTraitFiniteStochasticLanguage,
        model: EbiInput,
    ) -> Result<StochasticLanguageOfAlignments> {
        match self {
            AlignmentAlgorithm::Auto => match model {
                EbiInput::Trait(EbiTraitObject::Semantics(sem), _) => {
                    sem.align_stochastic_language(log)
                }
                EbiInput::Object(EbiObject::ProcessTree(tree), _) => {
                    tree.align_stochastic_language(log)
                }
                _ => Err(anyhow!("Input type not supported.")),
            },
            AlignmentAlgorithm::Astar => match model {
                EbiInput::Trait(EbiTraitObject::Semantics(sem), _) => {
                    sem.align_stochastic_language(log)
                }
                EbiInput::Object(EbiObject::ProcessTree(tree), _) => {
                    tree.astar_align_stochastic_language(log)
                }
                _ => Err(anyhow!("Input type not supported.")),
            },
            AlignmentAlgorithm::Tree => {
                let tree = model.to_type::<ProcessTree>().with_context(|| {
                    anyhow!("The tree alignment algorithm only accepts process trees.")
                })?;
                tree.polynomial_align_stochastic_language(log)
            }
        }
    }
}
