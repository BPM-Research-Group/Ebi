use crate::{
    ebi_framework::{EbiInput, EbiTraitObject, FromEbiTraitObject},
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
pub trait ValidateAlignments {
    /// Returns whether the alignment is valid for `object`.
    ///
    /// If this returns `false`, the alignment is invalid for `object`.
    /// If this returns `true`, the alignment may be valid or invalid.
    ///
    /// It is the responsibility of the caller to ensure that the alignment and `object` use the same [crate::ActivityKey].
    /// Otherwise, may `panic` in test mode and behave undefined in non-test mode.
    fn validate_alignments(&self, alignments: &LanguageOfAlignments) -> Result<()>;

    /// Returns whether the alignment is valid for `object`.
    ///
    /// If this returns `false`, the alignment is invalid for `object`.
    /// If this returns `true`, the alignment may be valid or invalid.
    ///
    /// It is the responsibility of the caller to ensure that the alignment and `object` use the same [crate::ActivityKey].
    /// Otherwise, may `panic` in test mode and behave undefined in non-test mode.
    fn validate_stochastic_alignments(
        &self,
        alignments: &StochasticLanguageOfAlignments,
    ) -> Result<()>;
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
        ebi_traits::EbiTraitSemantics, semantics::UnboundedSemantics,
        techniques::ValidateAlignments,
    };
    use ebi_objects::{
        anyhow::{anyhow, Result},
        HasActivityKey, LanguageOfAlignments, Move, StochasticLanguageOfAlignments,
    };

    impl ValidateAlignments for EbiTraitSemantics {
        fn validate_alignments(&self, alignments: &LanguageOfAlignments) -> Result<()> {
            match self {
                EbiTraitSemantics::Usize(unbounded_semantics) => {
                    unbounded_semantics.validate_alignments(alignments)
                }
                EbiTraitSemantics::AutomatonState(unbounded_semantics) => {
                    unbounded_semantics.validate_alignments(alignments)
                }
                EbiTraitSemantics::Marking(unbounded_semantics) => {
                    unbounded_semantics.validate_alignments(alignments)
                }
                EbiTraitSemantics::TreeMarking(unbounded_semantics) => {
                    unbounded_semantics.validate_alignments(alignments)
                }
                EbiTraitSemantics::BPMNMarking(unbounded_semantics) => {
                    unbounded_semantics.validate_alignments(alignments)
                }
                EbiTraitSemantics::FspolangMarking(unbounded_semantics) => {
                    unbounded_semantics.validate_alignments(alignments)
                }
                EbiTraitSemantics::LangState(unbounded_semantics) => {
                    unbounded_semantics.validate_alignments(alignments)
                }
            }
        }

        fn validate_stochastic_alignments(
            &self,
            alignments: &StochasticLanguageOfAlignments,
        ) -> Result<()> {
            match self {
                EbiTraitSemantics::Usize(unbounded_semantics) => {
                    unbounded_semantics.validate_stochastic_alignments(alignments)
                }
                EbiTraitSemantics::AutomatonState(unbounded_semantics) => {
                    unbounded_semantics.validate_stochastic_alignments(alignments)
                }
                EbiTraitSemantics::Marking(unbounded_semantics) => {
                    unbounded_semantics.validate_stochastic_alignments(alignments)
                }
                EbiTraitSemantics::TreeMarking(unbounded_semantics) => {
                    unbounded_semantics.validate_stochastic_alignments(alignments)
                }
                EbiTraitSemantics::BPMNMarking(unbounded_semantics) => {
                    unbounded_semantics.validate_stochastic_alignments(alignments)
                }
                EbiTraitSemantics::FspolangMarking(unbounded_semantics) => {
                    unbounded_semantics.validate_stochastic_alignments(alignments)
                }
                EbiTraitSemantics::LangState(unbounded_semantics) => {
                    unbounded_semantics.validate_stochastic_alignments(alignments)
                }
            }
        }
    }

    macro_rules! inner {
        ($self:ident, $alignments:ident) => {
            {
            for (alignment_i, alignment) in $alignments.iter_alignments().enumerate() {
                let mut state = $self.get_initial_state().ok_or_else(|| {
                            anyhow!("Tree has no initial marking (tree is empty), therefore no alignment would be valid.")
                        })?;
                for (move_i, movee) in alignment.iter().enumerate() {
                    match movee {
                        Move::LogMove { .. } => {}
                        Move::ModelMove { transition, .. } | Move::SilentMove { transition } => {
                            if !UnboundedSemantics::get_enabled_transitions($self, &state)
                                .contains(transition)
                            {
                                return Err(anyhow!("Transition {transition} is not enabled in move {move_i} of aligment {alignment_i}."));
                            }
                            $self.execute_transition(&mut state, *transition)?;
                        }
                        Move::SynchronousMove {
                            transition,
                            activity,
                            ..
                        } => {
                            if !UnboundedSemantics::get_enabled_transitions($self, &state)
                                .contains(transition)
                            {
                                return Err(anyhow!("Transition {transition} is not enabled in move {move_i} of aligment {alignment_i}."));
                            }
                            $self.execute_transition(&mut state, *transition)?;

                            if let Some(tree_activity) =
                                $self.get_transition_activity(*transition, &state).as_ref()
                            {
                                if tree_activity != activity {
                                    return Err(anyhow!("Synchronous move {move_i} in alignment {alignment_i} on transition {transition} mentions activity `{}`, while the model assigns it `{}`.", $alignments.activity_key().activity_to_label(activity), $self.activity_key().activity_to_label(tree_activity)));
                                }
                            } else {
                                return Err(anyhow!(
                                            "Synchronous move on a silent transition {transition} in move {move_i} of aligment {alignment_i}."
                                        ));
                            }
                        }
                    }
                }

                if !$self.is_final_state(&state) {
                    return Err(anyhow!(
                        "Model cannot terminate at end of alignment {alignment_i}."
                    ));
                }
            }
            Ok(())
        }
        };
    }

    /// As it is unlikely that a struct-specific implementation would be faster than semantics, we use a blanket implementation.
    impl<T> ValidateAlignments for T
    where
        T: UnboundedSemantics,
    {
        fn validate_alignments(&self, alignments: &LanguageOfAlignments) -> Result<()> {
            inner!(self, alignments)
        }

        fn validate_stochastic_alignments(
            &self,
            alignments: &StochasticLanguageOfAlignments,
        ) -> Result<()> {
            inner!(self, alignments)
        }
    }
}
