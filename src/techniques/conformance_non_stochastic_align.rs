use crate::{
    ebi_framework::{EbiInput, EbiTraitObject, FromEbiTraitObject},
    ebi_traits::{EbiTraitFiniteLanguage, EbiTraitFiniteStochasticLanguage},
    techniques::conformance_non_stochastic_align_process_tree::{
        AstarTreeAligner, PolynomialTreeAligner,
    },
};
use ebi_derive::EbiInputEnum;
use ebi_objects::{
    anyhow::{anyhow, Context, Result},
    ebi_objects::language_of_alignments::Move,
    Activity, EbiObject, LanguageOfAlignments, ProcessTree, StochasticLanguageOfAlignments,
};

/// Computes an optimal alignment between a trace or language and a struct, using one of several algorithms.
pub trait ConformanceNonStochasticAlign {
    /// Align a finite language.
    /// 
    /// It is the responsibility of the caller to ensure that both inputs use the same [ActivityKey](crate::ActivityKey)s.
    ///
    /// Note that [align_stochastic_language](ConformanceNonStochasticAlign::align_stochastic_language) is to be used to compute fitness and precision.
    fn align_language(&self, log: &dyn EbiTraitFiniteLanguage) -> Result<LanguageOfAlignments>;

    /// Align a finite stochastic language.
    fn align_stochastic_language(
        &self,
        log: &dyn EbiTraitFiniteStochasticLanguage,
    ) -> Result<StochasticLanguageOfAlignments>;

    /// Align a trace to the model.
    ///
    /// Please note to ensure the trace and the semantics use the same [crate::ActivityKey], or they have been translated.
    fn align_trace(&self, trace: &[Activity]) -> Result<(Vec<Move>, usize)>;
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
