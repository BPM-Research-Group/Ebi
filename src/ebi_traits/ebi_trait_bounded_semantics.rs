use crate::{
    ebi_framework::{
        trait_importers::ToBoundedSemanticsTrait, EbiInput, EbiTraitObject, FromEbiTraitObject,
    },
    ebi_traits::ebi_trait_semantics::trait_definition_finalisation,
    semantics::BoundedSemantics,
};
use ebi_objects::{
    anyhow::{anyhow, Result},
    AutomatonState, DeterministicFiniteAutomaton, DirectlyFollowsGraph, DirectlyFollowsModel,
    FiniteLanguage, FiniteStochasticLanguage, FiniteStochasticPartiallyOrderedLanguage,
    FspolangMarking, NondeterministicFiniteAutomaton, PartiallyOrderedWorkflowLanguage,
    ProcessTree, ProcessTreeMarkupLanguage, StochasticDeterministicFiniteAutomaton,
    StochasticDirectlyFollowsModel, StochasticNondeterministicFiniteAutomaton,
    StochasticProcessTree, TreeMarking,
};

/// Allows for traversal of a state space, which is guaranteed to be finite.
pub enum EbiTraitBoundedSemantics {
    /// Bounded semantics on [AutomatonState]s.
    AutomatonState(
        Box<
            dyn BoundedSemantics<
                SemState = AutomatonState,
                AliState = AutomatonState,
                LivState = AutomatonState,
            >,
        >,
    ),
    /// Bounded semantics on a finite stochastic partially ordered language.
    FspolangMarking(
        Box<
            dyn BoundedSemantics<
                SemState = FspolangMarking,
                AliState = FspolangMarking,
                LivState = FspolangMarking,
            >,
        >,
    ),
    /// Bounded semantics on a process tree.
    TreeMarking(
        Box<
            dyn BoundedSemantics<
                SemState = TreeMarking,
                AliState = TreeMarking,
                LivState = TreeMarking,
            >,
        >,
    ),
}

impl EbiTraitBoundedSemantics {
    /// Returns an explanation of the trait.
    pub fn trait_explanation() -> &'static str
    where
        Self: Sized,
    {
        concat!(
            "The trait ``bounded semantics'' allows a bounded state space to be traversed. ",
            trait_definition_finalisation!()
        )
    }
}

impl FromEbiTraitObject for EbiTraitBoundedSemantics {
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::Trait(EbiTraitObject::BoundedSemantics(e), _) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "Cannot read {} {} as a bounded semantics.",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}

macro_rules! automaton {
    ($t:ty) => {
        impl ToBoundedSemanticsTrait for $t {
            fn to_bounded_semantics_trait(self) -> EbiTraitBoundedSemantics {
                EbiTraitBoundedSemantics::AutomatonState(Box::new(self))
            }
        }
    };
}
automaton!(DeterministicFiniteAutomaton);
automaton!(StochasticNondeterministicFiniteAutomaton);
automaton!(StochasticDeterministicFiniteAutomaton);
automaton!(StochasticDirectlyFollowsModel);
automaton!(DirectlyFollowsGraph);
automaton!(DirectlyFollowsModel);
automaton!(NondeterministicFiniteAutomaton);

macro_rules! tree {
    ($t:ty) => {
        impl ToBoundedSemanticsTrait for $t {
            fn to_bounded_semantics_trait(self) -> EbiTraitBoundedSemantics {
                EbiTraitBoundedSemantics::TreeMarking(Box::new(self))
            }
        }
    };
}

tree!(ProcessTree);
tree!(StochasticProcessTree);
tree!(PartiallyOrderedWorkflowLanguage);

impl ToBoundedSemanticsTrait for ProcessTreeMarkupLanguage {
    fn to_bounded_semantics_trait(self) -> EbiTraitBoundedSemantics {
        EbiTraitBoundedSemantics::TreeMarking(Box::new(self.tree))
    }
}

impl ToBoundedSemanticsTrait for FiniteLanguage {
    fn to_bounded_semantics_trait(self) -> EbiTraitBoundedSemantics {
        Into::<DeterministicFiniteAutomaton>::into(self).to_bounded_semantics_trait()
    }
}

impl ToBoundedSemanticsTrait for FiniteStochasticLanguage {
    fn to_bounded_semantics_trait(self) -> EbiTraitBoundedSemantics {
        DeterministicFiniteAutomaton::from(self).to_bounded_semantics_trait()
    }
}

impl ToBoundedSemanticsTrait for FiniteStochasticPartiallyOrderedLanguage {
    fn to_bounded_semantics_trait(self) -> EbiTraitBoundedSemantics {
        EbiTraitBoundedSemantics::FspolangMarking(Box::new(self))
    }
}
