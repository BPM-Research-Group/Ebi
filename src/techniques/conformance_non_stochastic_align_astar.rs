use crate::{
    ebi_framework::{Displayable, EbiCommand},
    ebi_traits::{EbiTraitFiniteLanguage, EbiTraitFiniteStochasticLanguage, EbiTraitSemantics},
    semantics::UnboundedSemantics,
    techniques::conformance_non_stochastic_align::ConformanceNonStochasticAlign,
};
use ebi_objects::{
    anyhow::{anyhow, Context, Result},
    ebi_bpmn::BPMNMarking,
    ebi_objects::{
        labelled_petri_net::TransitionIndex, language_of_alignments::Move,
        partially_ordered_workflow_language::PartiallyOrderedWorkflowLanguage,
    },
    Activity, ActivityKeyTranslator, AutomatonState, BusinessProcessModelAndNotation,
    DeterministicFiniteAutomaton, DirectlyFollowsGraph, DirectlyFollowsModel, FiniteLanguage,
    FiniteStochasticLanguage, FiniteStochasticPartiallyOrderedLanguage, FspolangMarking,
    HasActivityKey, LPNMarking, LabelledPetriNet, LangState, LanguageOfAlignments,
    NondeterministicFiniteAutomaton, ProcessTree, StochasticBusinessProcessModelAndNotation,
    StochasticDeterministicFiniteAutomaton, StochasticDirectlyFollowsModel,
    StochasticLabelledPetriNet, StochasticLanguageOfAlignments,
    StochasticNondeterministicFiniteAutomaton, StochasticProcessTree, TreeMarking,
};
use rayon::iter::ParallelIterator;
use std::{
    fmt::{Debug, Display},
    hash::Hash,
    sync::Arc,
};

impl ConformanceNonStochasticAlign for EbiTraitSemantics {
    fn align_language(&mut self, log: &dyn EbiTraitFiniteLanguage) -> Result<LanguageOfAlignments> {
        match self {
            EbiTraitSemantics::AutomatonState(sem) => sem.align_language(log),
            EbiTraitSemantics::Marking(sem) => sem.align_language(log),
            EbiTraitSemantics::TreeMarking(sem) => sem.align_language(log),
            EbiTraitSemantics::BPMNMarking(sem) => sem.align_language(log),
            EbiTraitSemantics::FspolangMarking(sem) => sem.align_language(log),
            EbiTraitSemantics::LangState(sem) => sem.align_language(log),
        }
    }

    fn align_stochastic_language(
        &mut self,
        log: &dyn EbiTraitFiniteStochasticLanguage,
    ) -> Result<StochasticLanguageOfAlignments> {
        match self {
            EbiTraitSemantics::AutomatonState(sem) => sem.align_stochastic_language(log),
            EbiTraitSemantics::Marking(sem) => sem.align_stochastic_language(log),
            EbiTraitSemantics::TreeMarking(sem) => sem.align_stochastic_language(log),
            EbiTraitSemantics::BPMNMarking(sem) => sem.align_stochastic_language(log),
            EbiTraitSemantics::FspolangMarking(sem) => sem.align_stochastic_language(log),
            EbiTraitSemantics::LangState(sem) => sem.align_stochastic_language(log),
        }
    }

    fn align_trace(&self, trace: &[Activity]) -> Result<(Vec<Move>, usize)> {
        match self {
            EbiTraitSemantics::AutomatonState(sem) => sem.align_trace(trace),
            EbiTraitSemantics::Marking(sem) => sem.align_trace(trace),
            EbiTraitSemantics::TreeMarking(sem) => sem.align_trace(trace),
            EbiTraitSemantics::BPMNMarking(sem) => sem.align_trace(trace),
            EbiTraitSemantics::FspolangMarking(sem) => sem.align_trace(trace),
            EbiTraitSemantics::LangState(sem) => sem.align_trace(trace),
        }
    }
}

macro_rules! align_language {
    ($self:expr, $log:expr) => {{
        if $self.get_initial_state().is_none() {
            return Err(anyhow!(
                "Model has the empty language, and can therefore not be aligned."
            ));
        }

        let mut activity_key = $self.activity_key().clone();
        let translator = Arc::new(ActivityKeyTranslator::new(
            $log.activity_key(),
            &mut activity_key,
        ));
        let error: Arc<std::sync::Mutex<Option<ebi_objects::anyhow::Error>>> =
            Arc::new(std::sync::Mutex::new(None));

        log::info!("Compute alignments");
        let progress_bar = EbiCommand::get_progress_bar_ticks($log.number_of_traces());

        //compute alignments multi-threadedly
        let mut aligned_traces = $log
            .par_iter_traces()
            .filter_map(|trace| {
                let translator = Arc::clone(&translator);
                let self2 = Arc::from(&$self);

                let trace_translated = translator.translate_trace(trace);

                let result = self2
                    .align_trace(&trace_translated)
                    .with_context(|| format!("Aligning trace {:?}", trace));
                progress_bar.inc(1);

                match result {
                    Ok((aligned_trace, _)) => Some(aligned_trace),
                    Err(err) => {
                        let error = Arc::clone(&error);
                        *error.lock().unwrap() = Some(err);
                        None
                    }
                }
            })
            .collect::<Vec<_>>(); // end parallel execution

        if aligned_traces.len() != $log.number_of_traces() {
            //something went wrong
            if let Ok(mutex) = Arc::try_unwrap(error)
                && let Ok(err) = mutex.into_inner()
                && let Some(err) = err
            {
                return Err(err);
            }
            return Err(anyhow!("Something went wrong when computing alignments."));
        }

        progress_bar.finish_and_clear();

        let mut result = LanguageOfAlignments::new(activity_key);
        result.append(&mut aligned_traces);
        Ok(result)
    }};
}
pub(crate) use align_language;

macro_rules! align_stochastic_language {
    ($self:expr, $log:expr) => {{
        if $self.get_initial_state().is_none() {
            return Err(anyhow!(
                "Model has the empty language, and can therefore not be aligned."
            ));
        }

        let mut activity_key = $self.activity_key().clone();
        let translator = Arc::new(ActivityKeyTranslator::new(
            $log.activity_key(),
            &mut activity_key,
        ));
        let error: Arc<std::sync::Mutex<Option<ebi_objects::anyhow::Error>>> =
            Arc::new(std::sync::Mutex::new(None));
        let log_len = $log.number_of_traces();

        log::info!("Compute alignments");
        let progress_bar = EbiCommand::get_progress_bar_ticks($log.number_of_traces());

        //compute alignments multi-threadedly
        let aligned_traces = $log
            .par_iter_traces_probabilities()
            .filter_map(|(trace, probability)| {
                let translator = Arc::clone(&translator);
                let self2 = Arc::from(&$self);

                let trace_translated = translator.translate_trace(trace);

                // log::debug!("align trace {:?}", trace);
                let result = self2
                    .align_trace(&trace_translated)
                    .with_context(|| format!("Aligning trace {:?}", trace));
                progress_bar.inc(1);

                match result {
                    Ok((aligned_trace, _)) => Some((aligned_trace, probability.clone())),
                    Err(err) => {
                        let error = Arc::clone(&error);
                        *error.lock().unwrap() = Some(err);
                        None
                    }
                }
            })
            .collect::<Vec<_>>(); // end parallel execution

        if aligned_traces.len() != log_len {
            //something went wrong
            if let Ok(mutex) = Arc::try_unwrap(error)
                && let Ok(err) = mutex.into_inner()
                && let Some(err) = err
            {
                return Err(err);
            }
            return Err(anyhow!("Something went wrong when computing alignments."));
        }

        progress_bar.finish_and_clear();

        let mut result = StochasticLanguageOfAlignments::new(activity_key);
        result.append(aligned_traces);
        Ok(result)
    }};
}
pub(crate) use align_stochastic_language;

macro_rules! align_trace {
    ($self:expr, $trace:expr) => {
        {
            if let Some((states, cost)) = crate::techniques::conformance_non_stochastic_align_astar::align_astar($self, $trace) {
            Ok((crate::techniques::conformance_non_stochastic_align_astar::transform_alignment($self, $trace, states)?, cost))
        } else {
            Err(anyhow!(
                "The synchronous product has no way to terminate: it is impossible to reach a deadlock."
            ))
        }
        }
    };
}
pub(crate) use align_trace;

macro_rules! align_astar {
    ($t:ty) => {
        impl ConformanceNonStochasticAlign for $t {
            fn align_language(
                &mut self,
                log: &dyn EbiTraitFiniteLanguage,
            ) -> Result<LanguageOfAlignments> {
                align_language!(self, log)
            }

            fn align_stochastic_language(
                &mut self,
                log: &dyn EbiTraitFiniteStochasticLanguage,
            ) -> Result<StochasticLanguageOfAlignments> {
                align_stochastic_language!(self, log)
            }

            fn align_trace(&self, trace: &[Activity]) -> Result<(Vec<Move>, usize)> {
                align_trace!(self, trace)
            }
        }
    };
}
align_astar!(BusinessProcessModelAndNotation);
align_astar!(DeterministicFiniteAutomaton);
align_astar!(DirectlyFollowsGraph);
align_astar!(DirectlyFollowsModel);
align_astar!(FiniteLanguage);
align_astar!(FiniteStochasticLanguage);
align_astar!(FiniteStochasticPartiallyOrderedLanguage);
align_astar!(LabelledPetriNet);
align_astar!(NondeterministicFiniteAutomaton);
align_astar!(PartiallyOrderedWorkflowLanguage);
align_astar!(StochasticBusinessProcessModelAndNotation);
align_astar!(StochasticDeterministicFiniteAutomaton);
align_astar!(StochasticDirectlyFollowsModel);
align_astar!(StochasticNondeterministicFiniteAutomaton);
align_astar!(StochasticLabelledPetriNet);

pub fn align_astar<T, State>(
    semantics: &T,
    trace: &[Activity],
) -> Option<(Vec<(usize, State)>, usize)>
where
    T: UnboundedSemantics<SemState = State> + AlignmentHeuristics<AliState = State> + ?Sized,
    State: Displayable,
{
    // log::debug!("activity key {:?}", semantics.get_activity_key());
    // log::debug!("align trace {:?}", trace);

    let cache = semantics.initialise_alignment_heuristic_cache();

    if let Some(start) = semantics.get_initial_state() {
        let start = (0, start);
        let successors = |(trace_index, state): &(usize, State)| {
            let mut result = vec![];

            // println!("compute successors of ({} -- {})", trace_index, state);

            if trace_index < &trace.len() {
                //we can do a log move
                let new_trace_index = trace_index + 1;
                let new_state = state.clone();
                // println!("\tlog move {} to ({} -- {})", trace[*trace_index], new_trace_index, new_state);
                result.push(((new_trace_index, new_state), 10000));
            }

            // println!("\t\tenabled {:?}", semantics.get_enabled_transitions(&state));

            //walk through the enabled transitions in the model
            for transition in semantics.get_enabled_transitions(state) {
                let mut new_state = state.clone();
                semantics
                    .execute_transition(&mut new_state, transition)
                    .unwrap();

                if let Some(activity) = semantics.get_transition_activity(transition, state) {
                    //non-silent model move
                    result.push(((*trace_index, new_state.clone()), 10000));
                    // println!("\tmodel move on activity {} to ({} -- {})", activity, trace_index, new_state);

                    //which may also be a synchronous move
                    if trace_index < &trace.len() && activity == trace[*trace_index] {
                        //synchronous movelog
                        let new_trace_index = trace_index + 1;
                        // println!("\tsynchronous move t{} {} to {} {}", transition, activity, new_trace_index, new_state);
                        result.push(((new_trace_index, new_state), 0));
                    }
                } else {
                    //silent move
                    // println!("\tsilent move to ({} -- {})", trace_index, new_state);
                    result.push(((*trace_index, new_state), 1));
                }
            }
            result
        };

        //function that returns a heuristic on how far we are still at least from a final state
        let heuristic = |(trace_index, state): &(usize, State)| {
            semantics.underestimate_cost_to_final_synchronous_state(
                trace,
                trace_index,
                state,
                &cache,
            )
        };

        //function that returns whether we are in a final synchronous product state
        let success = |(trace_index, state): &(usize, State)| {
            let result = trace_index == &trace.len() && semantics.is_final_state(state);
            // println!("state {} {} is final: {}", trace_index, state, result);
            result
        };

        pathfinding::prelude::astar(&start, successors, heuristic, success)
    } else {
        None
    }
}

/**
 * The a* function we use returns a sequence of states, while we need a sequence of moves.
 * This function transforms the sequence of states into a sequence of moves.
 *
 * This function assumes equal costs (of 10000) for the log and model moves, and 1 for the silent moves.
 */
pub fn transform_alignment<T, State>(
    semantics: &T,
    trace: &[Activity],
    states: Vec<(usize, State)>,
) -> Result<Vec<Move>>
where
    T: UnboundedSemantics<SemState = State> + ?Sized,
    State: Display + Debug + Clone + Hash + Eq,
{
    let mut alignment = vec![];

    let mut it = states.into_iter();

    let (mut previous_trace_index, mut previous_state) = it.next().unwrap();

    for (trace_index, state) in it {
        // println!(
        //     "transform:
        //     previous_trace_index {}
        //     trace_index          {}
        //     previous_state       {:?}
        //     state                {:?}",
        //     previous_trace_index, trace_index, previous_state, state
        // );
        if trace_index != previous_trace_index {
            //we did a move on the log
            let activity = trace[previous_trace_index];

            //we are in the same model state, check whether we did a self-loop
            if let Ok(transition) =
                find_transition_with_label(semantics, &previous_state, &state, activity)
            {
                //we could have moved on the model => synchronous move (this assumes that a synchronous move is cheaper than a log move)
                alignment.push(Move::SynchronousMove {
                    activity,
                    transition,
                });
            } else {
                //we could not have moved on the model => log move
                alignment.push(Move::LogMove { activity });
            }
        } else {
            //we did not do a move on the log

            if let Some(transition) =
                is_there_a_silent_transition_enabled(semantics, &previous_state, &state)
            {
                //there is a silent transition enabled, which is the cheapest
                alignment.push(Move::SilentMove { transition });
            } else {
                //otherwise, we take an arbitrary labelled model move
                let transition = find_labelled_transition(semantics, &previous_state, &state)?;
                alignment.push(Move::ModelMove {
                    activity: semantics
                        .get_transition_activity(transition, &previous_state)
                        .unwrap(),
                    transition,
                });
            }
        }

        previous_trace_index = trace_index;
        previous_state = state;

        // log::debug!("prefix: {:?}", alignment);
    }

    Ok(alignment)
}

pub fn is_there_a_silent_transition_enabled<T, FS>(
    semantics: &T,
    from: &FS,
    to: &FS,
) -> Option<TransitionIndex>
where
    T: UnboundedSemantics<SemState = FS> + ?Sized,
    FS: Display + Debug + Clone + Hash + Eq,
{
    // log::debug!("is there a silent transition enabled from {} to {}", from, to);
    // log::debug!("enabled transitions {:?}", semantics.get_enabled_transitions(from));
    for transition in semantics.get_enabled_transitions(from) {
        if semantics.is_transition_silent(transition, from) {
            let mut from = from.clone();
            let _ = semantics.execute_transition(&mut from, transition);
            if &from == to {
                // log::debug!("yes");
                return Some(transition);
            }
        }
    }
    // log::debug!("no");
    None
}

pub fn find_transition_with_label<T, FS>(
    semantics: &T,
    from: &FS,
    to: &FS,
    label: Activity,
) -> Result<TransitionIndex>
where
    T: UnboundedSemantics<SemState = FS> + ?Sized,
    FS: Display + Debug + Clone + Hash + Eq,
{
    // log::debug!("find transition with label {}", label);
    for transition in semantics.get_enabled_transitions(from) {
        // log::debug!("transition {} is enabled", transition);
        if semantics.get_transition_activity(transition, from) == Some(label) {
            let mut from = from.clone();
            semantics.execute_transition(&mut from, transition)?;
            if &from == to {
                return Ok(transition);
            }
        }
    }
    Err(anyhow!(
        "There is no transition with activity {} that brings the model from {} to {}",
        label,
        from,
        to
    ))
}

pub fn find_labelled_transition<T, FS>(semantics: &T, from: &FS, to: &FS) -> Result<TransitionIndex>
where
    T: UnboundedSemantics<SemState = FS> + ?Sized,
    FS: Display + Debug + Clone + Hash + Eq,
{
    for transition in semantics.get_enabled_transitions(from) {
        if !semantics.is_transition_silent(transition, from) {
            let mut from = from.clone();
            semantics.execute_transition(&mut from, transition)?;
            if &from == to {
                return Ok(transition);
            }
        }
    }
    Err(anyhow!(
        "There is no transition with any activity enabled that brings the model from {} to {}",
        from,
        to
    ))
}

pub trait AlignmentHeuristics {
    type AliState;

    fn initialise_alignment_heuristic_cache(&self) -> Vec<Vec<usize>>;

    /**
     * Return a lower bound on the cost to reach a final state in the synchronous product.
     * If not sure: 0 is a valid return value, though better bounds will make searches more efficient.
     */
    fn underestimate_cost_to_final_synchronous_state(
        &self,
        trace: &[Activity],
        trace_index: &usize,
        state: &Self::AliState,
        cache: &[Vec<usize>],
    ) -> usize;
}

impl AlignmentHeuristics for BusinessProcessModelAndNotation {
    type AliState = BPMNMarking;

    fn initialise_alignment_heuristic_cache(&self) -> Vec<Vec<usize>> {
        vec![]
    }

    fn underestimate_cost_to_final_synchronous_state(
        &self,
        _: &[Activity],
        _: &usize,
        _: &BPMNMarking,
        _: &[Vec<usize>],
    ) -> usize {
        0
    }
}

impl AlignmentHeuristics for StochasticBusinessProcessModelAndNotation {
    type AliState = BPMNMarking;

    fn initialise_alignment_heuristic_cache(&self) -> Vec<Vec<usize>> {
        vec![]
    }

    fn underestimate_cost_to_final_synchronous_state(
        &self,
        _: &[Activity],
        _: &usize,
        _: &BPMNMarking,
        _: &[Vec<usize>],
    ) -> usize {
        0
    }
}

impl AlignmentHeuristics for DeterministicFiniteAutomaton {
    type AliState = AutomatonState;

    fn initialise_alignment_heuristic_cache(&self) -> Vec<Vec<usize>> {
        vec![]
    }

    fn underestimate_cost_to_final_synchronous_state(
        &self,
        _: &[Activity],
        _: &usize,
        _: &AutomatonState,
        _: &[Vec<usize>],
    ) -> usize {
        0
    }
}

impl AlignmentHeuristics for FiniteStochasticPartiallyOrderedLanguage {
    type AliState = FspolangMarking;

    fn initialise_alignment_heuristic_cache(&self) -> Vec<Vec<usize>> {
        vec![]
    }

    fn underestimate_cost_to_final_synchronous_state(
        &self,
        _trace: &[Activity],
        _trace_index: &usize,
        _state: &Self::AliState,
        _cache: &[Vec<usize>],
    ) -> usize {
        0
    }
}

impl AlignmentHeuristics for LabelledPetriNet {
    type AliState = LPNMarking;

    fn initialise_alignment_heuristic_cache(&self) -> Vec<Vec<usize>> {
        vec![]
    }

    fn underestimate_cost_to_final_synchronous_state(
        &self,
        _trace: &[Activity],
        _trace_index: &usize,
        _state: &LPNMarking,
        _cache: &[Vec<usize>],
    ) -> usize {
        0
    }
}

impl AlignmentHeuristics for StochasticLabelledPetriNet {
    type AliState = LPNMarking;

    fn initialise_alignment_heuristic_cache(&self) -> Vec<Vec<usize>> {
        vec![]
    }

    fn underestimate_cost_to_final_synchronous_state(
        &self,
        _trace: &[Activity],
        _trace_index: &usize,
        _state: &LPNMarking,
        _cache: &[Vec<usize>],
    ) -> usize {
        0
    }
}

macro_rules! aut {
    ($t:ident) => {
        impl AlignmentHeuristics for $t {
            type AliState = AutomatonState;

            fn initialise_alignment_heuristic_cache(&self) -> Vec<Vec<usize>> {
                vec![]
            }

            fn underestimate_cost_to_final_synchronous_state(
                &self,
                _: &[Activity],
                _: &usize,
                _: &AutomatonState,
                _: &[Vec<usize>],
            ) -> usize {
                0
            }
        }
    };
}

macro_rules! treemarking {
    ($t:ident) => {
        impl AlignmentHeuristics for $t {
            type AliState = TreeMarking;

            fn initialise_alignment_heuristic_cache(&self) -> Vec<Vec<usize>> {
                vec![]
            }

            fn underestimate_cost_to_final_synchronous_state(
                &self,
                _: &[Activity],
                _: &usize,
                _: &TreeMarking,
                _: &[Vec<usize>],
            ) -> usize {
                0
            }
        }
    };
}

macro_rules! langstate {
    ($t:ident) => {
        impl AlignmentHeuristics for $t {
            type AliState = LangState;

            fn initialise_alignment_heuristic_cache(&self) -> Vec<Vec<usize>> {
                vec![]
            }

            fn underestimate_cost_to_final_synchronous_state(
                &self,
                _: &[Activity],
                _: &usize,
                _: &LangState,
                _: &[Vec<usize>],
            ) -> usize {
                0
            }
        }
    };
}

aut!(StochasticDeterministicFiniteAutomaton);
aut!(StochasticNondeterministicFiniteAutomaton);
treemarking!(ProcessTree);
treemarking!(StochasticProcessTree);
treemarking!(PartiallyOrderedWorkflowLanguage);
aut!(DirectlyFollowsGraph);
aut!(DirectlyFollowsModel);
aut!(StochasticDirectlyFollowsModel);
aut!(NondeterministicFiniteAutomaton);
langstate!(FiniteLanguage);
langstate!(FiniteStochasticLanguage);

#[cfg(test)]
mod tests {
    use std::fs;

    use ebi_objects::{
        ebi_arithmetic::{Fraction, One},
        ebi_objects::language_of_alignments::Move,
        BusinessProcessModelAndNotation, DeterministicFiniteAutomaton, FiniteLanguage,
        FiniteStochasticLanguage, HasActivityKey, StochasticDeterministicFiniteAutomaton,
        TranslateActivityKey,
    };

    use crate::{
        ebi_framework::trait_importers::ToSemanticsTrait,
        techniques::{
            conformance_non_stochastic_align_astar::ConformanceNonStochasticAlign,
            conformance_non_stochastic_fitness::ConformanceNonStochasticFitness,
        },
    };

    #[test]
    fn align_sdfa_trace() {
        let fin = fs::read_to_string("testfiles/aa-ab-ba.sdfa").unwrap();
        let sdfa = fin
            .parse::<StochasticDeterministicFiniteAutomaton>()
            .unwrap();
        let mut semantics = sdfa.to_semantics_trait();

        let a = semantics.activity_key_mut().label_to_activity("a");
        let b = semantics.activity_key_mut().label_to_activity("b");

        let trace = vec![b, b];

        let (alignment, _) = semantics.align_trace(&trace).unwrap();

        let correct_1 = vec![
            Move::SynchronousMove {
                activity: b,
                transition: 1,
            },
            Move::ModelMove {
                activity: a,
                transition: 4,
            },
            Move::SilentMove { transition: 5 },
            Move::LogMove { activity: b },
        ];
        let correct_2 = vec![
            Move::SynchronousMove {
                activity: b,
                transition: 1,
            },
            Move::LogMove { activity: b },
            Move::ModelMove {
                activity: a,
                transition: 4,
            },
            Move::SilentMove { transition: 5 },
        ];

        assert!(alignment == correct_1 || alignment == correct_2);
    }

    #[test]
    fn align_sdfa_lang() {
        let fin1 = fs::read_to_string("testfiles/aa-ab-ba.sdfa").unwrap();
        let sdfa = fin1
            .parse::<StochasticDeterministicFiniteAutomaton>()
            .unwrap();
        let mut semantics = sdfa.to_semantics_trait();

        let fin2 = fs::read_to_string("testfiles/bb.lang").unwrap();
        let lang = fin2.parse::<FiniteLanguage>().unwrap();

        let a = semantics.activity_key_mut().label_to_activity("a");
        let b = semantics.activity_key_mut().label_to_activity("b");

        let alignment = semantics.align_language(&lang).unwrap();

        let correct_1 = vec![
            Move::SynchronousMove {
                activity: b,
                transition: 1,
            },
            Move::ModelMove {
                activity: a,
                transition: 4,
            },
            Move::SilentMove { transition: 5 },
            Move::LogMove { activity: b },
        ];
        let correct_2 = vec![
            Move::SynchronousMove {
                activity: b,
                transition: 1,
            },
            Move::LogMove { activity: b },
            Move::ModelMove {
                activity: a,
                transition: 4,
            },
            Move::SilentMove { transition: 5 },
        ];

        assert!(alignment.get(0) == Some(&correct_1) || alignment.get(0) == Some(&correct_2));
    }

    #[test]
    fn align_slang_lang() {
        let fin1 = fs::read_to_string("testfiles/aa-ab-ba.slang").unwrap();
        let sdfa = fin1.parse::<FiniteStochasticLanguage>().unwrap();
        let mut semantics = sdfa.to_semantics_trait();

        let fin2 = fs::read_to_string("testfiles/bb.lang").unwrap();
        let lang = fin2.parse::<FiniteLanguage>().unwrap();

        let a = semantics.activity_key_mut().label_to_activity("a");
        let b = semantics.activity_key_mut().label_to_activity("b");

        let alignment = semantics.align_language(&lang).unwrap();

        let correct_1 = vec![
            Move::SilentMove { transition: 2 },
            Move::SynchronousMove {
                activity: b,
                transition: 0,
            },
            Move::ModelMove {
                activity: a,
                transition: 0,
            },
            Move::LogMove { activity: b },
        ]; //other options may be valid, please check semantically when this fails
        let correct_2 = vec![
            Move::SynchronousMove {
                activity: b,
                transition: 2,
            },
            Move::ModelMove {
                activity: a,
                transition: 1,
            },
            Move::SilentMove { transition: 0 },
            Move::LogMove { activity: b },
        ]; //other options may be valid, please check semantically when this fails
        assert!(
            *alignment.get(0).unwrap() == correct_1 || *alignment.get(0).unwrap() == correct_2,
            "{:?}",
            alignment.get(0).unwrap()
        );
    }

    #[test]
    fn align_lang_lang() {
        let fin1 = fs::read_to_string("testfiles/aa-ab-ba.lang").unwrap();
        let lang1 = fin1.parse::<FiniteLanguage>().unwrap();
        let mut semantics = lang1.to_semantics_trait();

        let fin2 = fs::read_to_string("testfiles/bb.lang").unwrap();
        let lang2 = fin2.parse::<FiniteLanguage>().unwrap();

        let a = semantics.activity_key_mut().label_to_activity("a");
        let b = semantics.activity_key_mut().label_to_activity("b");

        let alignment = semantics.align_language(&lang2).unwrap();

        let correct_1 = vec![
            Move::SilentMove { transition: 2 },
            Move::SynchronousMove {
                activity: b,
                transition: 0,
            },
            Move::ModelMove {
                activity: a,
                transition: 0,
            },
            Move::LogMove { activity: b },
        ]; //other options may be valid, please check semantically when this fails

        assert_eq!(*alignment.get(0).unwrap(), correct_1);
        // assert!(*alignment.get(0).unwrap() == correct_1 || *alignment.get(0).unwrap() == correct_2);
    }

    #[test]
    fn align_dfa_lang() {
        let fin1 = fs::read_to_string("testfiles/aa-ab-ba.dfa").unwrap();
        let dfa = fin1.parse::<DeterministicFiniteAutomaton>().unwrap();
        let mut semantics = dfa.to_semantics_trait();

        let fin2 = fs::read_to_string("testfiles/bb.lang").unwrap();
        let lang = fin2.parse::<FiniteLanguage>().unwrap();

        let a = semantics.activity_key_mut().label_to_activity("a");
        let b = semantics.activity_key_mut().label_to_activity("b");

        let alignment = semantics.align_language(&lang).unwrap();

        let correct_1 = vec![
            Move::SynchronousMove {
                activity: b,
                transition: 1,
            },
            Move::ModelMove {
                activity: a,
                transition: 4,
            },
            Move::SilentMove { transition: 5 },
            Move::LogMove { activity: b },
        ]; //other options may be valid, please check semantically when this fails
        assert_eq!(*alignment.get(0).unwrap(), correct_1);
    }

    #[test]
    fn align_dfa_lang_translate() {
        let fin2 = fs::read_to_string("testfiles/bb.lang").unwrap();
        let mut lang = fin2.parse::<FiniteLanguage>().unwrap();

        let fin1 = fs::read_to_string("testfiles/aa-ab-ba.dfa").unwrap();
        let mut dfa = fin1.parse::<DeterministicFiniteAutomaton>().unwrap();
        dfa.translate_using_activity_key(lang.activity_key_mut());
        let mut semantics = dfa.to_semantics_trait();

        let alignment = semantics.align_language(&lang).unwrap();

        let a = semantics.activity_key_mut().label_to_activity("a");
        let b = semantics.activity_key_mut().label_to_activity("b");

        let correct_1 = vec![
            Move::SynchronousMove {
                activity: b,
                transition: 0,
            },
            Move::ModelMove {
                activity: a,
                transition: 4,
            },
            Move::SilentMove { transition: 5 },
            Move::LogMove { activity: b },
        ]; //other options may be valid, please check semantically when this fails
        assert_eq!(*alignment.get(0).unwrap(), correct_1);
    }

    #[test]
    fn align_flower() {
        let fin2 = fs::read_to_string("testfiles/aa.slang").unwrap();
        let mut lang = fin2.parse::<FiniteStochasticLanguage>().unwrap();

        let fin1 = fs::read_to_string("testfiles/flower.bpmn").unwrap();
        let mut bpmn = fin1.parse::<BusinessProcessModelAndNotation>().unwrap();
        bpmn.translate_using_activity_key(lang.activity_key_mut());

        let alignment = bpmn.align_stochastic_language(&lang).unwrap();
        println!("{}", alignment);
        assert_eq!(alignment.trace_fitness(), Fraction::one());
    }
}
