use crate::{
    ebi_framework::Displayable, ebi_traits::EbiTraitFiniteStochasticLanguage,
    semantics::UnboundedSemantics,
};
use ebi_objects::anyhow::{anyhow, ensure, Context, Result};
use ebi_objects::{
    ebi_arithmetic::{ConstFraction, Fraction, One, OneMinus, Round, Signed, Zero},
    Activity, LabelledPetriNet, StochasticLabelledPetriNet, TranslateActivityKey,
};
use fnv::FnvBuildHasher;
use rayon::iter::ParallelIterator;
use rayon::prelude::*;
use std::time::{Duration, Instant};
use std::{
    collections::{HashMap, VecDeque},
    fmt,
};

const WEIGHT_LOWER_BOUND: ConstFraction = ConstFraction::of(1, 1_000_000);
const WEIGHT_UPPER_BOUND: ConstFraction = ConstFraction::of(100, 1);
const WEIGHT_RESOLUTION: usize = 1_000_000;
const OPTIMIZER_TIME_LIMIT: Duration = Duration::from_secs(300);
const MAX_GENERATIONS: usize = 10000;
const STALL_GENERATIONS: usize = 80;
const DIFFERENTIAL_WEIGHT: ConstFraction = ConstFraction::of(4, 5);
const CROSSOVER_PROBABILITY: ConstFraction = ConstFraction::of(9, 10);
const BASIN_HOP_ITERATIONS: usize = 160;
const BASIN_INITIAL_TEMPERATURE: ConstFraction = ConstFraction::of(1, 50);
const BASIN_MINIMUM_TEMPERATURE: ConstFraction = ConstFraction::of(1, 100_000_000);
const BASIN_COOLING_RATE: ConstFraction = ConstFraction::of(197, 200);
const BASIN_ADAPT_INTERVAL: usize = 16;
const BASIN_TARGET_ACCEPTANCE: ConstFraction = ConstFraction::of(1, 2);
const BASIN_STEPWISE_FACTOR: ConstFraction = ConstFraction::of(17, 20);
const BASIN_LOCAL_SWEEPS: usize = 40;
const REFINEMENT_INITIAL_STEP: ConstFraction = ConstFraction::of(25, 2);
const REFINEMENT_MINIMUM_STEP: ConstFraction = ConstFraction::of(1, WEIGHT_RESOLUTION);
const REFINEMENT_MAXIMUM_SWEEPS: usize = 200;
const OBJECTIVE_TOLERANCE: ConstFraction = ConstFraction::of(1, 1_000_000_000);

/// Annotate stochastic information such that it optimises a conformance measure using (Leemans, Li, Montali, Polyvyanyy, 2024).
pub trait DiscoverCIBDO {
    /// The return type.
    type T;

    /// Annotate stochastic information such that it optimises a conformance measure using (Leemans, Li, Montali, Polyvyanyy, 2024).
    fn discover_cibdo(self, language: Box<dyn EbiTraitFiniteStochasticLanguage>)
        -> Result<Self::T>;
}

impl DiscoverCIBDO for LabelledPetriNet {
    type T = StochasticLabelledPetriNet;

    fn discover_cibdo(
        mut self,
        log: Box<dyn EbiTraitFiniteStochasticLanguage>,
    ) -> Result<StochasticLabelledPetriNet> {
        //if there is no initial marking, then the language is empty and we can return an SLPN with the empty language.
        if self.initial_marking.is_none() {
            return Ok(StochasticLabelledPetriNet::new_empty_language());
        }

        // Step 1: translate the LPN once, before entering the parallel trace loop.
        let mut activity_key = log.activity_key().clone();
        self.translate_using_activity_key(&mut activity_key);

        // Step 2: build equation systems and collect probabilities in parallel.
        let trace_data = log
            .par_iter_traces_probabilities()
            .map(|(trace, probability)| -> Result<(LinearSystem, Fraction)> {
                let system = self
                    .create_equation_system(trace)
                    .with_context(|| anyhow!("Building equation system for trace {trace:?}"))?;
                Ok((system, probability.clone()))
            })
            .collect::<Result<Vec<_>>>()?;

        // Step 3: build optimizer inputs.
        let trace_inputs: Vec<TraceInput> = trace_data
            .into_iter()
            .map(|(system, log_probability)| TraceInput {
                log_probability,
                system,
            })
            .collect();

        let num_transitions = self.transition2input_places.len();
        log::info!(
            "Optimising uEMSC: {} unique traces, {} transitions",
            trace_inputs.len(),
            num_transitions
        );

        // Step 4: run the optimisation.
        let solution = maximize_uemsc(&trace_inputs, num_transitions)
            .context("The search could not evaluate the uEMSC discovery model")?;

        log::info!("Best uEMSC = {}", solution.uemsc_value);

        // Step 5: build the SLPN directly from the exact weights.
        Ok((self, solution.weights).into())
    }
}

// Equation System Types
#[derive(Debug, Clone)]
pub struct SymbolicProbability {
    pub numerator: usize,        // the fired transition
    pub denominator: Vec<usize>, // all enabled transitions at the source state
}

impl fmt::Display for SymbolicProbability {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let den_str: Vec<String> = self.denominator.iter().map(|d| d.to_string()).collect();
        write!(f, "(t{} / <{}>)", self.numerator, den_str.join(","))
    }
}

/// coefficient * variable, where coefficient is a symbolic name like "a_0"
#[derive(Debug, Clone)]
pub struct Term {
    pub coefficient: String,
    pub variable: usize,
}

/// x_lhs = sum(terms)          when is_final == false
/// x_lhs = 1                   when is_final == true
/// x_lhs = 0                   when is_final == false and terms is empty (dead end)
#[derive(Debug, Clone)]
pub struct LinearEquation {
    pub lhs: usize,
    pub terms: Vec<Term>,
    pub is_final: bool,
}

#[derive(Debug, Clone)]
pub struct LinearSystem {
    pub variables: Vec<String>,
    pub equations: Vec<LinearEquation>,
    pub initial_variable: usize,
    /// Maps each symbolic coefficient name (e.g. "a_0") to its transition semantics
    pub coeff_to_prob: HashMap<String, SymbolicProbability, FnvBuildHasher>,
}

impl fmt::Display for LinearSystem {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        for (i, eq) in self.equations.iter().enumerate() {
            if i > 0 {
                writeln!(f)?;
            }
            let lhs_name = &self.variables[eq.lhs];

            if eq.is_final {
                write!(f, "{} = 1", lhs_name)?;
            } else if eq.terms.is_empty() {
                write!(f, "{} = 0", lhs_name)?;
            } else {
                write!(f, "{} = ", lhs_name)?;
                for (j, term) in eq.terms.iter().enumerate() {
                    if j > 0 {
                        write!(f, " + ")?;
                    }
                    write!(
                        f,
                        "{} * {}",
                        term.coefficient, self.variables[term.variable]
                    )?;
                }
            }
        }
        Ok(())
    }
}

impl LinearSystem {
    /// Returns true if the initial variable is guaranteed to be 0 regardless of
    /// weight values — i.e. no path from the initial state can reach a final state.
    ///
    /// This is detected via backward reachability: starting from all final states
    /// (x_i = 1), propagate backwards through the equation graph. If the initial
    /// variable is never reached, the trace is structurally impossible.
    ///
    /// Example that returns true:
    ///   x_0 = a_0*x_1 + a_1*x_2,  x_1 = a_3*x_4,  x_2 = 0,  x_4 = 0
    /// All paths from x_0 lead to dead ends only.
    pub fn is_structurally_zero(&self) -> bool {
        let n = self.variables.len();

        // Build reverse adjacency: if x_lhs depends on x_target, then
        // reverse[target] contains lhs.
        let mut reverse: Vec<Vec<usize>> = vec![vec![]; n];
        for eq in &self.equations {
            for term in &eq.terms {
                reverse[term.variable].push(eq.lhs);
            }
        }

        // BFS backward from all final states
        let mut reachable = vec![false; n];
        let mut queue = std::collections::VecDeque::new();
        for eq in &self.equations {
            if eq.is_final {
                reachable[eq.lhs] = true;
                queue.push_back(eq.lhs);
            }
        }
        while let Some(v) = queue.pop_front() {
            for &parent in &reverse[v] {
                if !reachable[parent] {
                    reachable[parent] = true;
                    queue.push_back(parent);
                }
            }
        }

        !reachable[self.initial_variable]
    }
}

pub trait EquationSystemConstructor {
    fn create_equation_system(&self, trace: &[Activity]) -> Result<LinearSystem>;
}

impl EquationSystemConstructor for LabelledPetriNet {
    fn create_equation_system(&self, trace: &[Activity]) -> Result<LinearSystem> {
        if let Some(linear_system) = build_equation_system(self, trace) {
            Ok(linear_system)
        } else {
            Err(anyhow!(
                "The synchronous product has no way to terminate: \
                 it is impossible to reach a deadlock."
            ))
        }
    }
}

pub fn build_equation_system<T, State>(semantics: &T, trace: &[Activity]) -> Option<LinearSystem>
where
    T: UnboundedSemantics<SemState = State> + ?Sized,
    State: Displayable + Eq + std::hash::Hash + Clone,
{
    let initial = semantics.get_initial_state()?;
    let start = (0usize, initial);

    let mut state_to_var: HashMap<(usize, State), usize, FnvBuildHasher> = HashMap::default();
    let mut variables: Vec<String> = Vec::new();
    let mut equations: Vec<LinearEquation> = Vec::new();
    let mut queue: VecDeque<(usize, State)> = VecDeque::new();

    let get_or_create_var = |state: &(usize, State),
                             state_to_var: &mut HashMap<(usize, State), usize, FnvBuildHasher>,
                             variables: &mut Vec<String>,
                             queue: &mut VecDeque<(usize, State)>|
     -> usize {
        if let Some(&idx) = state_to_var.get(state) {
            idx
        } else {
            let idx = variables.len();
            variables.push(format!("x_{}", idx));
            state_to_var.insert(state.clone(), idx);
            queue.push_back(state.clone());
            idx
        }
    };

    let initial_var = get_or_create_var(&start, &mut state_to_var, &mut variables, &mut queue);

    let mut coeff_to_prob = HashMap::<_, _, FnvBuildHasher>::default();
    let mut coeff_counter: usize = 0;

    while let Some(current) = queue.pop_front() {
        let (trace_index, ref state) = current;
        let lhs = state_to_var[&current];

        if trace_index == trace.len() && semantics.is_final_state(state) {
            equations.push(LinearEquation {
                lhs,
                terms: vec![],
                is_final: true,
            });
            continue;
        }

        let mut terms: Vec<Term> = Vec::new();
        let enabled = semantics.get_enabled_transitions(state);

        for transition in &enabled {
            let coeff_name = format!("a_{}", coeff_counter);
            coeff_to_prob.insert(
                coeff_name.clone(),
                SymbolicProbability {
                    numerator: *transition,
                    denominator: enabled.clone(),
                },
            );
            coeff_counter += 1;

            let mut new_state = state.clone();
            let _ = semantics.execute_transition(&mut new_state, *transition);

            if let Some(activity) = semantics.get_transition_activity(*transition, state) {
                if trace_index < trace.len() && activity == trace[trace_index] {
                    let successor = (trace_index + 1, new_state);
                    let target = get_or_create_var(
                        &successor,
                        &mut state_to_var,
                        &mut variables,
                        &mut queue,
                    );
                    terms.push(Term {
                        coefficient: coeff_name,
                        variable: target,
                    });
                }
            } else {
                let successor = (trace_index, new_state);
                let target =
                    get_or_create_var(&successor, &mut state_to_var, &mut variables, &mut queue);
                terms.push(Term {
                    coefficient: coeff_name,
                    variable: target,
                });
            }
        }

        equations.push(LinearEquation {
            lhs,
            terms,
            is_final: false,
        });
    }

    Some(LinearSystem {
        variables,
        equations,
        initial_variable: initial_var,
        coeff_to_prob,
    })
}

// ============================================================================
// Input / Output types
// ============================================================================

/// One trace with its observed log probability and its symbolic equation system.
pub struct TraceInput {
    /// L(σ): the probability of this trace in the event log.
    pub log_probability: Fraction,
    /// The cross-product equation system whose initial variable gives p̃_M(σ).
    pub system: LinearSystem,
}

/// The solution returned by the optimizer.
pub struct UemscSolution {
    /// The best uEMSC value found: 1 - Σ max(L(σ) - p̃_M(σ), 0).
    pub uemsc_value: Fraction,
    /// Optimised weight for each transition, indexed by transition index.
    weights: Vec<Fraction>,
}

// ============================================================================
// Optimizer
// ============================================================================

/// Maximise the unit Earth Mover's Stochastic Conformance:
///
/// `maximise 1 - Σ_{σ ∈ L̄} max(L(σ) - p̃_M(σ), 0)`.
///
/// Decision variables are exact rational transition weights `ε <= w_t <= 100`.
/// The model probability of each trace is evaluated exactly from its
/// [`LinearSystem`]. Differential evolution explores the non-convex weight
/// space, rational basin hopping crosses between local minima, and coordinate
/// search performs each local minimisation. A fixed seed makes the complete
/// search reproducible.
///
/// # Arguments
///
/// * `traces` - one entry per unique trace: its log probability and cross-product
///   equation system.
/// * `num_transitions` - total number of transitions in the Petri net.
///
/// # Returns
///
/// The best candidate weights and uEMSC value found within the search limit.
/// This derivative-free method does not certify global optimality.
pub fn maximize_uemsc(traces: &[TraceInput], num_transitions: usize) -> Result<UemscSolution> {
    let prepared_traces = prepare_traces(traces, num_transitions)?;
    let objective_tolerance = OBJECTIVE_TOLERANCE.to_fraction();

    // If every trace is structurally impossible there is nothing to optimise.
    if prepared_traces.iter().all(|trace| trace.structurally_zero) {
        let constant_penalty = prepared_traces
            .iter()
            .map(|trace| &trace.log_probability)
            .sum::<Fraction>();
        return Ok(UemscSolution {
            uemsc_value: constant_penalty.one_minus(),
            weights: vec![Fraction::one(); num_transitions],
        });
    }

    if num_transitions == 0 {
        let (deficit_sum, _) = evaluate_weights(&prepared_traces, &[])
            .ok_or_else(|| anyhow!("could not evaluate the transition-free model"))?;
        return Ok(UemscSolution {
            uemsc_value: deficit_sum.one_minus(),
            weights: Vec::new(),
        });
    }

    let started = Instant::now();
    let population_size = num_transitions.saturating_mul(8).clamp(24, 192);
    let mut rng = DeterministicRng::new(
        0x6a09_e667_f3bc_c909u64
            ^ (num_transitions as u64).rotate_left(17)
            ^ (traces.len() as u64).rotate_left(41),
    );

    let lower_bound = WEIGHT_LOWER_BOUND.to_fraction();
    let upper_bound = WEIGHT_UPPER_BOUND.to_fraction();
    let weight_span = &upper_bound - &lower_bound;

    // Candidate zero is the deterministic unit-weight warm start. The remaining
    // candidates are exact rational weights sampled on a fixed rational grid.
    let mut positions = Vec::with_capacity(population_size);
    positions.push(vec![Fraction::one(); num_transitions]);
    for _ in 1..population_size {
        let mut position: Vec<Fraction> = (0..num_transitions)
            .map(|_| &lower_bound + &(&rng.next_fraction() * &weight_span))
            .collect();
        canonicalize_position(&mut position);
        positions.push(position);
    }

    let costs = positions
        .par_iter()
        .map(|position| candidate_cost(&prepared_traces, position))
        .collect::<Result<Vec<_>>>()?;
    let mut evaluations = population_size;
    let mut population: Vec<Candidate> = positions
        .into_iter()
        .zip(costs)
        .map(|(position, cost)| Candidate { position, cost })
        .collect();
    let mut best = population
        .iter()
        .min_by(|left, right| left.cost.cmp(&right.cost))
        .cloned()
        .ok_or_else(|| anyhow!("the optimizer population is empty"))?;

    let mut stalled_generations = 0usize;
    for _generation in 0..MAX_GENERATIONS {
        if started.elapsed() >= OPTIMIZER_TIME_LIMIT || best.cost <= objective_tolerance {
            break;
        }

        let mut trials = Vec::with_capacity(population_size);
        for individual in 0..population_size {
            let [a, b, c] = distinct_population_indices(&mut rng, population_size, individual);
            let forced_dimension = rng.index(num_transitions);
            let mut trial = Vec::with_capacity(num_transitions);

            for dimension in 0..num_transitions {
                let use_mutant = dimension == forced_dimension
                    || rng.next_fraction() < CROSSOVER_PROBABILITY.to_fraction();
                let value = if use_mutant {
                    let difference =
                        &population[b].position[dimension] - &population[c].position[dimension];
                    &population[a].position[dimension]
                        + &(&DIFFERENTIAL_WEIGHT.to_fraction() * &difference)
                } else {
                    population[individual].position[dimension].clone()
                };
                trial.push(clamp_fraction(value, &lower_bound, &upper_bound));
            }
            canonicalize_position(&mut trial);
            trials.push(trial);
        }

        let trial_costs = trials
            .par_iter()
            .map(|position| candidate_cost(&prepared_traces, position))
            .collect::<Result<Vec<_>>>()?;
        evaluations += population_size;

        let previous_best = best.cost.clone();
        for ((individual, trial), trial_cost) in population.iter_mut().zip(trials).zip(trial_costs)
        {
            if trial_cost < individual.cost {
                *individual = Candidate {
                    position: trial,
                    cost: trial_cost,
                };
                if individual.cost < best.cost {
                    best = individual.clone();
                }
            }
        }

        if best.cost < &previous_best - &objective_tolerance {
            stalled_generations = 0;
        } else {
            stalled_generations += 1;
        }
        if stalled_generations >= STALL_GENERATIONS {
            break;
        }
    }

    let basin_result = basin_hopping(&prepared_traces, best, &mut rng, started, num_transitions)?;
    evaluations += basin_result.evaluations;

    // A final high-accuracy local search polishes the lowest basin found.
    let (best, refinement_evaluations) = refine_coordinates(
        &prepared_traces,
        basin_result.best,
        started,
        num_transitions,
    )?;
    evaluations += refinement_evaluations;

    let weights = position_to_weights(&best.position);
    let (deficit_sum, _) = evaluate_weights(&prepared_traces, &weights)
        .ok_or_else(|| anyhow!("the best candidate could not be re-evaluated"))?;
    log::info!(
        "uEMSC search: {} evaluations, {} basin hops ({} accepted) in {:?}, deficit {}",
        evaluations,
        basin_result.hops,
        basin_result.accepted,
        started.elapsed(),
        deficit_sum
    );
    if deficit_sum <= objective_tolerance {
        log::info!("Global optimum certified within tolerance: uEMSC reached its upper bound of 1");
    } else {
        log::warn!(
            "Basin hopping found the best observed uEMSC candidate but cannot certify global optimality"
        );
    }
    Ok(UemscSolution {
        uemsc_value: deficit_sum.one_minus(),
        weights,
    })
}

// Helpers
#[derive(Clone)]
struct Candidate {
    position: Vec<Fraction>,
    cost: Fraction,
}

struct BasinHoppingResult {
    best: Candidate,
    evaluations: usize,
    hops: usize,
    accepted: usize,
}

struct PreparedCoefficient {
    numerator: usize,
    denominator: Vec<usize>,
}

#[derive(Clone)]
struct PreparedTerm {
    coefficient: usize,
    variable: usize,
}

#[derive(Clone)]
enum PreparedEquation {
    Final,
    Dead,
    Linear(Vec<PreparedTerm>),
}

struct PreparedTrace {
    log_probability: Fraction,
    structurally_zero: bool,
    initial_variable: usize,
    coefficients: Vec<PreparedCoefficient>,
    equations: Vec<PreparedEquation>,
}

fn prepare_traces(traces: &[TraceInput], num_transitions: usize) -> Result<Vec<PreparedTrace>> {
    traces
        .iter()
        .enumerate()
        .map(|(trace_index, trace)| prepare_trace(trace, trace_index, num_transitions))
        .collect()
}

fn prepare_trace(
    trace: &TraceInput,
    trace_index: usize,
    num_transitions: usize,
) -> Result<PreparedTrace> {
    ensure!(
        trace.log_probability.is_not_negative() && trace.log_probability <= Fraction::one(),
        "trace {trace_index} has invalid log probability {}",
        trace.log_probability
    );

    if trace.system.is_structurally_zero() {
        return Ok(PreparedTrace {
            log_probability: trace.log_probability.clone(),
            structurally_zero: true,
            initial_variable: 0,
            coefficients: Vec::new(),
            equations: Vec::new(),
        });
    }

    let system = &trace.system;
    ensure!(
        system.initial_variable < system.variables.len(),
        "trace {trace_index} has initial variable {} but only {} variables",
        system.initial_variable,
        system.variables.len()
    );

    let mut coefficient_names: Vec<&str> =
        system.coeff_to_prob.keys().map(String::as_str).collect();
    coefficient_names.sort_unstable();
    let coefficient_indices: HashMap<&str, usize> = coefficient_names
        .iter()
        .enumerate()
        .map(|(index, &name)| (name, index))
        .collect();

    let mut coefficients = Vec::with_capacity(coefficient_names.len());
    for coefficient in coefficient_names {
        let symbolic_probability = &system.coeff_to_prob[coefficient];
        ensure!(
            symbolic_probability.numerator < num_transitions,
            "trace {trace_index} coefficient {coefficient} has invalid fired transition {}",
            symbolic_probability.numerator
        );
        ensure!(
            !symbolic_probability.denominator.is_empty(),
            "trace {trace_index} coefficient {coefficient} has an empty enabled set"
        );
        ensure!(
            symbolic_probability
                .denominator
                .contains(&symbolic_probability.numerator),
            "trace {trace_index} coefficient {coefficient} fires a transition that is not enabled"
        );
        ensure!(
            symbolic_probability
                .denominator
                .iter()
                .all(|&transition| transition < num_transitions),
            "trace {trace_index} coefficient {coefficient} contains an invalid enabled transition"
        );
        let mut enabled = symbolic_probability.denominator.clone();
        enabled.sort_unstable();
        enabled.dedup();
        ensure!(
            enabled.len() == symbolic_probability.denominator.len(),
            "trace {trace_index} coefficient {coefficient} contains a duplicate enabled transition"
        );
        coefficients.push(PreparedCoefficient {
            numerator: symbolic_probability.numerator,
            denominator: symbolic_probability.denominator.clone(),
        });
    }

    let mut equations: Vec<Option<PreparedEquation>> = vec![None; system.variables.len()];
    for equation in &system.equations {
        ensure!(
            equation.lhs < system.variables.len(),
            "trace {trace_index} equation has invalid lhs variable {}",
            equation.lhs
        );
        ensure!(
            equations[equation.lhs].is_none(),
            "trace {trace_index} has multiple equations for variable {}",
            equation.lhs
        );

        let prepared_equation = if equation.is_final {
            PreparedEquation::Final
        } else if equation.terms.is_empty() {
            PreparedEquation::Dead
        } else {
            let terms = equation
                .terms
                .iter()
                .map(|term| {
                    ensure!(
                        term.variable < system.variables.len(),
                        "trace {trace_index} equation {} has invalid target variable {}",
                        equation.lhs,
                        term.variable
                    );
                    let coefficient = coefficient_indices.get(term.coefficient.as_str()).copied();
                    ensure!(
                        coefficient.is_some(),
                        "trace {trace_index} equation {} uses unknown coefficient {}",
                        equation.lhs,
                        term.coefficient
                    );
                    Ok(PreparedTerm {
                        coefficient: coefficient.expect("checked above"),
                        variable: term.variable,
                    })
                })
                .collect::<Result<Vec<_>>>()?;
            PreparedEquation::Linear(terms)
        };
        equations[equation.lhs] = Some(prepared_equation);
    }

    ensure!(
        equations.iter().all(Option::is_some),
        "trace {trace_index} does not define exactly one equation for every variable"
    );

    Ok(PreparedTrace {
        log_probability: trace.log_probability.clone(),
        structurally_zero: false,
        initial_variable: system.initial_variable,
        coefficients,
        equations: equations
            .into_iter()
            .map(|equation| equation.expect("checked above"))
            .collect(),
    })
}

fn candidate_cost(traces: &[PreparedTrace], position: &[Fraction]) -> Result<Fraction> {
    let weights = position_to_weights(position);
    evaluate_weights(traces, &weights)
        .map(|(deficit, _)| deficit)
        .ok_or_else(|| anyhow!("could not evaluate a candidate weight vector"))
}

fn position_to_weights(position: &[Fraction]) -> Vec<Fraction> {
    position.to_vec()
}

fn evaluate_weights(
    traces: &[PreparedTrace],
    weights: &[Fraction],
) -> Option<(Fraction, Vec<Fraction>)> {
    if weights.iter().any(|weight| !weight.is_positive()) {
        return None;
    }

    let mut deficit_sum = Fraction::zero();
    let mut probabilities = Vec::with_capacity(traces.len());
    for trace in traces {
        let probability = if trace.structurally_zero {
            Fraction::zero()
        } else {
            solve_trace_probability(trace, weights)?
        };
        let deficit = &trace.log_probability - &probability;
        if deficit.is_positive() {
            deficit_sum += &deficit;
        }
        probabilities.push(probability);
    }

    Some((deficit_sum, probabilities))
}

fn solve_trace_probability(trace: &PreparedTrace, weights: &[Fraction]) -> Option<Fraction> {
    let firing_probabilities: Vec<Fraction> = trace
        .coefficients
        .iter()
        .map(|coefficient| {
            let denominator = coefficient
                .denominator
                .iter()
                .map(|&transition| weights[transition].clone())
                .sum::<Fraction>();
            if denominator.is_zero() {
                None
            } else {
                Some(&weights[coefficient.numerator] / &denominator)
            }
        })
        .collect::<Option<_>>()?;

    let variable_count = trace.equations.len();
    let mut matrix = vec![vec![Fraction::zero(); variable_count]; variable_count];
    let mut rhs = vec![Fraction::zero(); variable_count];
    for (lhs, equation) in trace.equations.iter().enumerate() {
        matrix[lhs][lhs] = Fraction::one();
        match equation {
            PreparedEquation::Final => rhs[lhs] = Fraction::one(),
            PreparedEquation::Dead => {}
            PreparedEquation::Linear(terms) => {
                for term in terms {
                    matrix[lhs][term.variable] -= &firing_probabilities[term.coefficient];
                }
            }
        }
    }

    let solution = solve_linear_system(matrix, rhs)?;
    let probability = solution[trace.initial_variable].clone();
    (probability.is_not_negative() && probability <= Fraction::one()).then_some(probability)
}

/// Solve an exact rational linear system. Singular systems are handled by
/// assigning zero to free variables, yielding the least non-negative solution
/// for the reachability equations used here.
fn solve_linear_system(
    mut matrix: Vec<Vec<Fraction>>,
    mut rhs: Vec<Fraction>,
) -> Option<Vec<Fraction>> {
    let dimension = rhs.len();
    let mut pivot_row = 0usize;
    let mut pivot_columns = Vec::new();

    for column in 0..dimension {
        let pivot = (pivot_row..dimension).find(|&row| !matrix[row][column].is_zero());
        let Some(pivot) = pivot else {
            continue;
        };

        matrix.swap(pivot_row, pivot);
        rhs.swap(pivot_row, pivot);

        let pivot_value = matrix[pivot_row][column].clone();
        for entry in &mut matrix[pivot_row][column..] {
            *entry = &*entry / &pivot_value;
        }
        rhs[pivot_row] = &rhs[pivot_row] / &pivot_value;
        let pivot_rhs = rhs[pivot_row].clone();

        for row in 0..dimension {
            if row == pivot_row {
                continue;
            }
            let factor = matrix[row][column].clone();
            if factor.is_zero() {
                continue;
            }
            let pivot_entries = matrix[pivot_row][column..].to_vec();
            for (entry, pivot_entry) in matrix[row][column..].iter_mut().zip(pivot_entries) {
                *entry -= &factor * &pivot_entry;
            }
            rhs[row] -= &factor * &pivot_rhs;
        }

        pivot_columns.push(column);
        pivot_row += 1;
        if pivot_row == dimension {
            break;
        }
    }

    for row in pivot_row..dimension {
        if matrix[row].iter().all(Zero::is_zero) && !rhs[row].is_zero() {
            return None;
        }
    }

    let mut solution = vec![Fraction::zero(); dimension];
    for (row, column) in pivot_columns.into_iter().enumerate() {
        solution[column] = rhs[row].clone();
    }
    Some(solution)
}

fn refine_coordinates(
    traces: &[PreparedTrace],
    best: Candidate,
    started: Instant,
    dimensions: usize,
) -> Result<(Candidate, usize)> {
    local_minimize(
        traces,
        best,
        started,
        dimensions,
        REFINEMENT_INITIAL_STEP.to_fraction(),
        REFINEMENT_MINIMUM_STEP.to_fraction(),
        REFINEMENT_MAXIMUM_SWEEPS,
    )
}

fn basin_hopping(
    traces: &[PreparedTrace],
    initial: Candidate,
    rng: &mut DeterministicRng,
    started: Instant,
    dimensions: usize,
) -> Result<BasinHoppingResult> {
    let (mut current, initial_evaluations) = local_minimize(
        traces,
        initial,
        started,
        dimensions,
        ConstFraction::of(25, 4).to_fraction(),
        ConstFraction::of(1, 100_000).to_fraction(),
        80,
    )?;
    let mut best = current.clone();
    let mut evaluations = initial_evaluations;
    let mut accepted = 0usize;
    let mut accepted_in_window = 0usize;
    let mut hops = 0usize;
    let mut step_size = ConstFraction::of(25, 1).to_fraction();
    let mut temperature = BASIN_INITIAL_TEMPERATURE.to_fraction();

    for hop in 0..BASIN_HOP_ITERATIONS {
        if started.elapsed() >= OPTIMIZER_TIME_LIMIT
            || best.cost <= OBJECTIVE_TOLERANCE.to_fraction()
        {
            break;
        }
        hops = hop + 1;

        let forced_dimension = rng.index(dimensions);
        let mut position = current.position.clone();
        for (dimension, coordinate) in position.iter_mut().enumerate() {
            if dimension == forced_dimension
                || rng.next_fraction() < ConstFraction::of(13, 20).to_fraction()
            {
                let signed_random = &(&rng.next_fraction() * 2) - 1;
                let displacement = &signed_random * &step_size;
                *coordinate = clamp_fraction(
                    &*coordinate + &displacement,
                    &WEIGHT_LOWER_BOUND.to_fraction(),
                    &WEIGHT_UPPER_BOUND.to_fraction(),
                );
            }
        }
        canonicalize_position(&mut position);

        let trial = Candidate {
            cost: candidate_cost(traces, &position)?,
            position,
        };
        evaluations += 1;
        let (trial, local_evaluations) = local_minimize(
            traces,
            trial,
            started,
            dimensions,
            max_fraction(&step_size / 4, ConstFraction::of(25, 128).to_fraction()),
            ConstFraction::of(1, 100_000).to_fraction(),
            BASIN_LOCAL_SWEEPS,
        )?;
        evaluations += local_evaluations;

        if trial.cost < best.cost {
            best = trial.clone();
        }

        let increase = &trial.cost - &current.cost;
        let accept = !increase.is_positive() || {
            // This rational alternative to the exponential Metropolis rule
            // preserves exact arithmetic and decreases monotonically with cost.
            let acceptance_probability = &temperature / &(&temperature + &increase);
            rng.next_fraction() < acceptance_probability
        };
        if accept {
            current = trial;
            accepted += 1;
            accepted_in_window += 1;
        }

        if (hop + 1) % BASIN_ADAPT_INTERVAL == 0 {
            let acceptance_rate = Fraction::from((accepted_in_window, BASIN_ADAPT_INTERVAL));
            if acceptance_rate > BASIN_TARGET_ACCEPTANCE.to_fraction() {
                step_size /= BASIN_STEPWISE_FACTOR.to_fraction();
            } else {
                step_size *= BASIN_STEPWISE_FACTOR.to_fraction();
            }
            step_size = clamp_fraction(
                step_size,
                &ConstFraction::of(25, 64).to_fraction(),
                &ConstFraction::of(50, 1).to_fraction(),
            );
            accepted_in_window = 0;
        }
        temperature = max_fraction(
            &temperature * &BASIN_COOLING_RATE.to_fraction(),
            BASIN_MINIMUM_TEMPERATURE.to_fraction(),
        );
    }

    Ok(BasinHoppingResult {
        best,
        evaluations,
        hops,
        accepted,
    })
}

fn local_minimize(
    traces: &[PreparedTrace],
    mut best: Candidate,
    started: Instant,
    dimensions: usize,
    initial_step: Fraction,
    minimum_step: Fraction,
    maximum_sweeps: usize,
) -> Result<(Candidate, usize)> {
    let mut evaluations = 0usize;
    let mut step = initial_step;
    let mut sweeps = 0usize;

    while step > minimum_step && sweeps < maximum_sweeps && started.elapsed() < OPTIMIZER_TIME_LIMIT
    {
        sweeps += 1;
        let mut improved = false;
        for dimension in 0..dimensions {
            for direction in [-1i8, 1i8] {
                let mut position = best.position.clone();
                let value = &position[dimension] + &(&step * direction);
                position[dimension] = clamp_fraction(
                    value,
                    &WEIGHT_LOWER_BOUND.to_fraction(),
                    &WEIGHT_UPPER_BOUND.to_fraction(),
                );
                canonicalize_position(&mut position);
                if position == best.position {
                    continue;
                }
                let cost = candidate_cost(traces, &position)?;
                evaluations += 1;
                if cost < best.cost {
                    best = Candidate { position, cost };
                    improved = true;
                }
                if started.elapsed() >= OPTIMIZER_TIME_LIMIT
                    || best.cost <= OBJECTIVE_TOLERANCE.to_fraction()
                {
                    return Ok((best, evaluations));
                }
            }
        }
        if !improved {
            step /= 2;
        }
    }
    Ok((best, evaluations))
}

/// Normalise the scale-invariant weight vector and project it onto the exact
/// search grid.
fn canonicalize_position(position: &mut [Fraction]) {
    if position.is_empty() {
        return;
    }

    let minimum = position.iter().min().cloned().unwrap_or_else(Fraction::one);
    if minimum.is_zero() {
        return;
    }
    for coordinate in position.iter_mut() {
        *coordinate = &*coordinate / &minimum;
    }

    let maximum = position.iter().max().cloned().unwrap_or_else(Fraction::one);
    let upper_bound = WEIGHT_UPPER_BOUND.to_fraction();
    if maximum > upper_bound {
        let scale = &upper_bound / &maximum;
        for coordinate in position.iter_mut() {
            *coordinate *= &scale;
        }
    }

    let lower_bound = WEIGHT_LOWER_BOUND.to_fraction();
    for coordinate in position {
        *coordinate = clamp_fraction(coordinate.clone(), &lower_bound, &upper_bound);
    }
}

fn clamp_fraction(value: Fraction, minimum: &Fraction, maximum: &Fraction) -> Fraction {
    let bounded = if value < *minimum {
        minimum.clone()
    } else if value > *maximum {
        maximum.clone()
    } else {
        value
    };
    quantize_weight(bounded)
}

/// Keep search coordinates on a bounded exact grid so repeated mutations do
/// not cause unbounded rational-denominator growth.
fn quantize_weight(value: Fraction) -> Fraction {
    let scaled = &value * WEIGHT_RESOLUTION;
    let rounded = (&scaled + &ConstFraction::of(1, 2).to_fraction()).floor();
    &rounded / WEIGHT_RESOLUTION
}

fn max_fraction(left: Fraction, right: Fraction) -> Fraction {
    if left >= right {
        left
    } else {
        right
    }
}

fn distinct_population_indices(
    rng: &mut DeterministicRng,
    population_size: usize,
    excluded: usize,
) -> [usize; 3] {
    let mut result = [0usize; 3];
    for index in 0..3 {
        loop {
            let candidate = rng.index(population_size);
            if candidate != excluded && !result[..index].contains(&candidate) {
                result[index] = candidate;
                break;
            }
        }
    }
    result
}

struct DeterministicRng {
    state: u64,
}

impl DeterministicRng {
    fn new(seed: u64) -> Self {
        Self { state: seed }
    }

    fn next_u64(&mut self) -> u64 {
        self.state = self.state.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let mut value = self.state;
        value = (value ^ (value >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        value = (value ^ (value >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        value ^ (value >> 31)
    }

    /// Return an exact rational in [0, 1] on a fixed one-million-point grid.
    fn next_fraction(&mut self) -> Fraction {
        Fraction::from((self.next_u64() % 1_000_001, 1_000_000u64))
    }

    fn index(&mut self, upper: usize) -> usize {
        (self.next_u64() % upper as u64) as usize
    }
}

#[cfg(test)]
mod tests {
    use std::fs;

    use ebi_objects::{FiniteStochasticLanguage, LabelledPetriNet};

    use crate::techniques::discover_cibdo::DiscoverCIBDO;

    #[test]
    fn lpn_uniform() {
        let fin = fs::read_to_string("testfiles/caise24_concurrency.lpn").unwrap();
        let lpn = Box::new(fin.parse::<LabelledPetriNet>().unwrap());

        let fin2 = fs::read_to_string("testfiles/caise24_concurrency.slang").unwrap();
        let slang: Box<FiniteStochasticLanguage> =
            Box::new(fin2.parse::<FiniteStochasticLanguage>().unwrap());

        let slpn: ebi_objects::StochasticLabelledPetriNet = lpn.discover_cibdo(slang).unwrap();
        let fout = fs::read_to_string("testfiles/caise24_concurrency.slpn").unwrap();

        assert_eq!(fout, slpn.to_string())
    }
}
