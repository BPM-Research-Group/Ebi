use crate::{ebi_traits::EbiTraitSemantics, semantics::UnboundedSemantics};
use ebi_objects::{
    anyhow::{anyhow, Result},
    HasActivityKey, LanguageOfAlignments, LogOfAlignments, Move, StochasticLanguageOfAlignments,
};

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

    /// Returns whether the alignment is valid for `object`.
    ///
    /// If this returns `false`, the alignment is invalid for `object`.
    /// If this returns `true`, the alignment may be valid or invalid.
    ///
    /// It is the responsibility of the caller to ensure that the alignment and `object` use the same [crate::ActivityKey].
    /// Otherwise, may `panic` in test mode and behave undefined in non-test mode.
    fn validate_log_of_alignments(&self, alignments: &LogOfAlignments) -> Result<()>;
}

impl ValidateAlignments for EbiTraitSemantics {
    fn validate_alignments(&self, alignments: &LanguageOfAlignments) -> Result<()> {
        match self {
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

    fn validate_log_of_alignments(&self, alignments: &LogOfAlignments) -> Result<()> {
        match self {
            EbiTraitSemantics::AutomatonState(unbounded_semantics) => {
                unbounded_semantics.validate_log_of_alignments(alignments)
            }
            EbiTraitSemantics::Marking(unbounded_semantics) => {
                unbounded_semantics.validate_log_of_alignments(alignments)
            }
            EbiTraitSemantics::TreeMarking(unbounded_semantics) => {
                unbounded_semantics.validate_log_of_alignments(alignments)
            }
            EbiTraitSemantics::BPMNMarking(unbounded_semantics) => {
                unbounded_semantics.validate_log_of_alignments(alignments)
            }
            EbiTraitSemantics::FspolangMarking(unbounded_semantics) => {
                unbounded_semantics.validate_log_of_alignments(alignments)
            }
            EbiTraitSemantics::LangState(unbounded_semantics) => {
                unbounded_semantics.validate_log_of_alignments(alignments)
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

    fn validate_log_of_alignments(&self, alignments: &LogOfAlignments) -> Result<()> {
        for (alignment_i, alignment) in alignments.iter().enumerate() {
            let mut state = self.get_initial_state().ok_or_else(|| {
                            anyhow!("Tree has no initial marking (tree is empty), therefore no alignment would be valid.")
                        })?;
            for (move_i, movee) in alignment.iter().enumerate() {
                match movee.amove() {
                    Move::LogMove { .. } => {}
                    Move::ModelMove { transition, .. } | Move::SilentMove { transition } => {
                        if !UnboundedSemantics::get_enabled_transitions(self, &state)
                            .contains(&transition)
                        {
                            return Err(anyhow!("Transition {transition} is not enabled in move {move_i} of aligment {alignment_i}."));
                        }
                        self.execute_transition(&mut state, transition)?;
                    }
                    Move::SynchronousMove {
                        transition,
                        activity,
                        ..
                    } => {
                        if !UnboundedSemantics::get_enabled_transitions(self, &state)
                            .contains(&transition)
                        {
                            return Err(anyhow!("Transition {transition} is not enabled in move {move_i} of aligment {alignment_i}."));
                        }
                        self.execute_transition(&mut state, transition)?;

                        if let Some(tree_activity) =
                            self.get_transition_activity(transition, &state).as_ref()
                        {
                            if *tree_activity != activity {
                                return Err(
                                    anyhow!("Synchronous move {move_i} in alignment {alignment_i} on transition {transition} mentions activity `{}`, while the model assigns it `{}`.", alignments.activity_key().activity_to_label(&activity), self.activity_key().activity_to_label(tree_activity)),
                                );
                            }
                        } else {
                            return Err(anyhow!(
                                            "Synchronous move on a silent transition {transition} in move {move_i} of aligment {alignment_i}."
                                        ));
                        }
                    }
                }
            }

            if !self.is_final_state(&state) {
                return Err(anyhow!(
                    "Model cannot terminate at end of alignment {alignment_i}."
                ));
            }
        }
        Ok(())
    }
}
