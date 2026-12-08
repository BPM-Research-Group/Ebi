use crate::{
    ebi_framework::{
        ebi_input::EbiInput, ebi_trait::FromEbiTraitObject, ebi_trait_object::EbiTraitObject,
    },
    ebi_traits::{EbiTraitFiniteLanguage, EbiTraitFiniteStochasticLanguage},
    techniques::conformance_non_stochastic_align_process_tree::ProcessTreeAligner,
};
use ebi_derive::EbiInputEnum;
use ebi_objects::{
    anyhow::{anyhow, Context, Result},
    ebi_objects::language_of_alignments::Move,
    Activity, EbiObject, LanguageOfAlignments, ProcessTree, StochasticLanguageOfAlignments,
};

/// Computes an optimal alignment between a trace or language and a struct, using one of several algorithms.
pub trait ConformanceNonStochasticAlign {
    fn align_language(
        &mut self,
        log: Box<dyn EbiTraitFiniteLanguage>,
    ) -> Result<LanguageOfAlignments>;

    fn align_stochastic_language(
        &mut self,
        log: Box<dyn EbiTraitFiniteStochasticLanguage>,
    ) -> Result<StochasticLanguageOfAlignments>;

    /// Please note to ensure the trace and the semantics use the same [crate::ActivityKey], or they have been translated.
    fn align_trace(&self, trace: &[Activity]) -> Result<(Vec<Move>, usize)>;
}

/// Make a best-effort validation on whether an alignment and a model may belong together.
pub trait ValidateAlignment<T> {
    /// Returns whether the alignment is valid for `object`.
    ///
    /// If this returns `false`, the alignment is invalid for `object`.
    /// If this returns `true`, the alignment may be valid or invalid.
    ///
    /// It is the responsibility of the caller to ensure that the alignment and `object` use the same [crate::ActivityKey].
    /// Otherwise, may `panic` in test mode and behave undefined in non-test mode.
    fn validate(&self, object: &T) -> Result<()>;
}

#[derive(EbiInputEnum)]
pub enum AlignmentAlgorithm {
    Auto, //attempt tree, if not applicable apply astar
    Astar,
    Tree,
}

impl AlignmentAlgorithm {
    /**
     * Execute the alignment algorithm. Input must be either a process tree or a semantics trait.
     * Still, algorithms may be more strict.
     */
    pub fn execute(
        &self,
        log: Box<dyn EbiTraitFiniteStochasticLanguage>,
        model: EbiInput,
    ) -> Result<StochasticLanguageOfAlignments> {
        match self {
            AlignmentAlgorithm::Auto => {
                // Attempt to create a ProcessTreeAligner. If that succeeds, we can align using it.
                if let EbiInput::Object(EbiObject::ProcessTree(tree), _) = &model
                    && let Ok(mut tree_aligner) = ProcessTreeAligner::new(tree)
                {
                    log::info!("Align a process tree without duplicated activity labels");
                    return tree_aligner.align_stochastic_language(log);
                }

                AlignmentAlgorithm::Astar.execute(log, model)
            }
            AlignmentAlgorithm::Astar => match model {
                EbiInput::Trait(EbiTraitObject::Semantics(mut sem), _) => {
                    sem.align_stochastic_language(log)
                }
                EbiInput::Object(EbiObject::ProcessTree(mut tree), _) => {
                    tree.align_stochastic_language(log)
                }
                _ => Err(anyhow!("Input type not supported.")),
            },
            AlignmentAlgorithm::Tree => {
                let tree = model.to_type::<ProcessTree>().with_context(|| {
                    anyhow!("The tree alignment algorithm only accepts process trees.")
                })?;
                let mut tree_aligner = ProcessTreeAligner::new(&tree).with_context(|| anyhow!("The tree alignment algorithm can only be applied to trees without duplicated activities. Try the `auto` algorithm."))?;
                tree_aligner.align_stochastic_language(log)
            }
        }
    }
}

pub mod validation {
    use crate::{
        semantics::semantics_trait::Semantics,
        techniques::conformance_non_stochastic_align::ValidateAlignment,
    };
    use ebi_objects::{
        anyhow::{anyhow, Result},
        BusinessProcessModelAndNotation, HasActivityKey, LabelledPetriNet, LanguageOfAlignments,
        Move, ProcessTree, StochasticBusinessProcessModelAndNotation, StochasticLabelledPetriNet,
        StochasticLanguageOfAlignments, StochasticProcessTree,
    };

    macro_rules! via_semantics {
        ($ali:ty, $model:ty) => {
            impl ValidateAlignment<$model> for $ali {
                fn validate(&self, model: &$model) -> Result<()> {
                    for (alignment_i, alignment) in self.iter_alignments().enumerate() {
                        let mut state = model.get_initial_state().ok_or_else(|| {
                            anyhow!("Tree has no initial marking (tree is empty), therefore no alignment would be valid.")
                        })?;
                        for (move_i, movee) in alignment.iter().enumerate() {
                            match movee {
                                Move::LogMove { .. } => {}
                                Move::ModelMove { transition, .. } | Move::SilentMove { transition } => {
                                    if !Semantics::get_enabled_transitions(model, &state).contains(transition) {
                                        return Err(anyhow!("Transition {transition} is not enabled in move {move_i} of aligment {alignment_i}."));
                                    }
                                    model.execute_transition(&mut state, *transition)?;
                                }
                                Move::SynchronousMove {
                                    transition,
                                    activity,
                                    ..
                                } => {
                                    if !Semantics::get_enabled_transitions(model, &state).contains(transition) {
                                        return Err(anyhow!("Transition {transition} is not enabled in move {move_i} of aligment {alignment_i}."));
                                    }
                                    model.execute_transition(&mut state, *transition)?;

                                    if let Some(tree_activity) =
                                        model.get_transition_activity(*transition, &state).as_ref()
                                    {
                                        if tree_activity != activity {
                                            return Err(anyhow!("Synchronous move {move_i} in alignment {alignment_i} on transition {transition} mentions activity `{}`, while the model assigns it `{}`.", self.activity_key().activity_to_label(activity), model.activity_key().activity_to_label(tree_activity)));
                                        }
                                    } else {
                                        return Err(anyhow!(
                                            "Synchronous move on a silent transition {transition} in move {move_i} of aligment {alignment_i}."
                                        ));
                                    }
                                }
                            }
                        }

                        if !model.is_final_state(&state) {
                            return Err(anyhow!("Model cannot terminate at end of alignment {alignment_i}."));
                        }
                    }
                    Ok(())
                }
            }
        };
    }

    via_semantics!(LanguageOfAlignments, ProcessTree);
    via_semantics!(LanguageOfAlignments, StochasticProcessTree);
    via_semantics!(LanguageOfAlignments, LabelledPetriNet);
    via_semantics!(LanguageOfAlignments, StochasticLabelledPetriNet);
    via_semantics!(LanguageOfAlignments, BusinessProcessModelAndNotation);
    via_semantics!(
        LanguageOfAlignments,
        StochasticBusinessProcessModelAndNotation
    );

    via_semantics!(StochasticLanguageOfAlignments, ProcessTree);
    via_semantics!(StochasticLanguageOfAlignments, StochasticProcessTree);
    via_semantics!(StochasticLanguageOfAlignments, LabelledPetriNet);
    via_semantics!(StochasticLanguageOfAlignments, StochasticLabelledPetriNet);
    via_semantics!(
        StochasticLanguageOfAlignments,
        BusinessProcessModelAndNotation
    );
    via_semantics!(
        StochasticLanguageOfAlignments,
        StochasticBusinessProcessModelAndNotation
    );
}
