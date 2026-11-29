use crate::{
    ebi_framework::{
        ebi_input::EbiInput, ebi_trait::FromEbiTraitObject, ebi_trait_object::EbiTraitObject,
        trait_importers::ToBoundedSemanticsTrait,
    },
    ebi_traits::ebi_trait_semantics::trait_definition_finalisation,
    semantics::{
        bounded_semantics::bounded_semantics_trait::BoundedSemantics,
        finite_stochastic_language_semantics::FiniteStochasticLanguageSemantics,
        finite_stochastic_partially_ordered_language_semantics::FspolangMarking,
    },
};
use ebi_objects::{
    anyhow::{anyhow, Result},
    AutomatonState, DeterministicFiniteAutomaton, DirectlyFollowsGraph, DirectlyFollowsModel,
    FiniteLanguage, FiniteStochasticLanguage, FiniteStochasticPartiallyOrderedLanguage,
    PartiallyOrderedWorkflowLanguage, ProcessTree, ProcessTreeMarkupLanguage,
    StochasticDeterministicFiniteAutomaton, StochasticDirectlyFollowsModel,
    StochasticNondeterministicFiniteAutomaton, StochasticProcessTree, TreeMarking,
};

pub enum EbiTraitBoundedSemantics {
    AutomatonState(Box<dyn BoundedSemantics<SemState = AutomatonState, AliState = AutomatonState>>),
    FspolangMarking(
        Box<dyn BoundedSemantics<SemState = FspolangMarking, AliState = FspolangMarking>>,
    ),
    TreeMarking(Box<dyn BoundedSemantics<SemState = TreeMarking, AliState = TreeMarking>>),
    Usize(Box<dyn BoundedSemantics<SemState = usize, AliState = usize>>),
}

impl EbiTraitBoundedSemantics {
    pub fn trait_explanation() -> &'static str
    where
        Self: Sized,
    {
        concat!(
            "The trait ``bounded semantics'' allows a bounded state space to be traversed.",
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
        EbiTraitBoundedSemantics::Usize(Box::new(FiniteStochasticLanguageSemantics::from_language(
            &self,
        )))
    }
}

impl ToBoundedSemanticsTrait for FiniteStochasticPartiallyOrderedLanguage {
    fn to_bounded_semantics_trait(self) -> EbiTraitBoundedSemantics {
        EbiTraitBoundedSemantics::FspolangMarking(Box::new(self))
    }
}
