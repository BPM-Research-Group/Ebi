use crate::{
    ebi_framework::{
        trait_importers::ToStochasticSemanticsTrait, EbiInput, EbiTraitObject, FromEbiTraitObject,
    },
    ebi_traits::ebi_trait_semantics::trait_definition_finalisation,
    semantics::StochasticSemantics,
};
#[cfg(any(test, doctest, feature = "testactivities"))]
use ebi_objects::ebi_activity_key::TestActivityKey;
use ebi_objects::{
    anyhow::{anyhow, Result},
    ebi_objects::{
        compressed_event_log::CompressedEventLog,
        compressed_event_log_trace_attributes::CompressedEventLogTraceAttributes,
        event_log_csv::EventLogCsv, event_log_ocel::EventLogOcel,
    },
    ActivityKey, AutomatonState, DirectlyFollowsGraph, EventLog, EventLogPython,
    EventLogTraceAttributes, EventLogXes, FiniteStochasticLanguage, HasActivityKey, LPNMarking,
    LangState, StochasticDeterministicFiniteAutomaton, StochasticDirectlyFollowsModel,
    StochasticLabelledPetriNet, StochasticNondeterministicFiniteAutomaton, StochasticProcessTree,
    TranslateActivityKey, TreeMarking,
};

/// Allows for traversal of a state space and its probabilities.
///
/// This is a wrapper enum in order to be able to implement algorithms that are agnostic of the marking/state type, amongst other things.
/// This enum does not allow access to the underlying StochasticSemantics trait methods directly, but through a match the generics work out.
/// See the implementation of [`crate::techniques::Sample`] for an example.
///
/// For documentation on Ebi traits and mathematical definitions, please refer to the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub enum EbiTraitStochasticSemantics {
    Usize(
        Box<
            dyn StochasticSemantics<
                StoSemState = usize,
                SemState = usize,
                AliState = usize,
                LivState = usize,
            >,
        >,
    ),
    AutomatonState(
        Box<
            dyn StochasticSemantics<
                StoSemState = AutomatonState,
                SemState = AutomatonState,
                AliState = AutomatonState,
                LivState = AutomatonState,
            >,
        >,
    ),
    Marking(
        Box<
            dyn StochasticSemantics<
                StoSemState = LPNMarking,
                SemState = LPNMarking,
                AliState = LPNMarking,
                LivState = LPNMarking,
            >,
        >,
    ),
    TreeMarking(
        Box<
            dyn StochasticSemantics<
                StoSemState = TreeMarking,
                SemState = TreeMarking,
                AliState = TreeMarking,
                LivState = TreeMarking,
            >,
        >,
    ),
    LangState(
        Box<
            dyn StochasticSemantics<
                StoSemState = LangState,
                SemState = LangState,
                AliState = LangState,
                LivState = LangState,
            >,
        >,
    ),
}

impl EbiTraitStochasticSemantics {
    pub fn trait_explanation() -> &'static str
    where
        Self: Sized,
    {
        concat!(
            "The trait ``stochastic semantics`` allows for traversal of the state space, with probabilities.",
            trait_definition_finalisation!()
        )
    }
}

impl FromEbiTraitObject for EbiTraitStochasticSemantics {
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::Trait(EbiTraitObject::StochasticSemantics(e), _) => Ok(Box::new(e)),
            _ => Err(anyhow!(
                "cannot read {} {} as a stochastic semantics",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}

impl HasActivityKey for EbiTraitStochasticSemantics {
    fn activity_key(&self) -> &ActivityKey {
        match self {
            EbiTraitStochasticSemantics::Marking(semantics) => semantics.activity_key(),
            EbiTraitStochasticSemantics::Usize(semantics) => semantics.activity_key(),
            EbiTraitStochasticSemantics::AutomatonState(semantics) => semantics.activity_key(),
            EbiTraitStochasticSemantics::TreeMarking(semantics) => semantics.activity_key(),
            EbiTraitStochasticSemantics::LangState(semantics) => semantics.activity_key(),
        }
    }

    fn activity_key_mut(&mut self) -> &mut ActivityKey {
        match self {
            EbiTraitStochasticSemantics::Marking(semantics) => semantics.activity_key_mut(),
            EbiTraitStochasticSemantics::Usize(semantics) => semantics.activity_key_mut(),
            EbiTraitStochasticSemantics::AutomatonState(semantics) => semantics.activity_key_mut(),
            EbiTraitStochasticSemantics::TreeMarking(semantics) => semantics.activity_key_mut(),
            EbiTraitStochasticSemantics::LangState(semantics) => semantics.activity_key_mut(),
        }
    }
}

impl TranslateActivityKey for EbiTraitStochasticSemantics {
    fn translate_using_activity_key(&mut self, to_activity_key: &mut ActivityKey) {
        match self {
            EbiTraitStochasticSemantics::Marking(semantics) => {
                semantics.translate_using_activity_key(to_activity_key)
            }
            EbiTraitStochasticSemantics::Usize(semantics) => {
                semantics.translate_using_activity_key(to_activity_key)
            }
            EbiTraitStochasticSemantics::AutomatonState(semantics) => {
                semantics.translate_using_activity_key(to_activity_key)
            }
            EbiTraitStochasticSemantics::TreeMarking(semantics) => {
                semantics.translate_using_activity_key(to_activity_key)
            }
            EbiTraitStochasticSemantics::LangState(semantics) => {
                semantics.translate_using_activity_key(to_activity_key)
            }
        }
    }
}

#[cfg(any(test, doctest, feature = "testactivities"))]
impl TestActivityKey for EbiTraitStochasticSemantics {
    fn test_activity_key(&self) {
        match self {
            EbiTraitStochasticSemantics::Usize(sem) => sem.test_activity_key(),
            EbiTraitStochasticSemantics::AutomatonState(sem) => sem.test_activity_key(),
            EbiTraitStochasticSemantics::Marking(sem) => sem.test_activity_key(),
            EbiTraitStochasticSemantics::TreeMarking(sem) => sem.test_activity_key(),
            EbiTraitStochasticSemantics::LangState(sem) => sem.test_activity_key(),
        }
    }
}

macro_rules! via_fslang {
    ($t:ident) => {
        impl ToStochasticSemanticsTrait for $t {
            fn to_stochastic_semantics_trait(self) -> EbiTraitStochasticSemantics {
                Into::<FiniteStochasticLanguage>::into(self).to_stochastic_semantics_trait()
            }
        }
    };
}
via_fslang!(CompressedEventLog);
via_fslang!(CompressedEventLogTraceAttributes);
via_fslang!(EventLog);
via_fslang!(EventLogTraceAttributes);
via_fslang!(EventLogXes);
via_fslang!(EventLogCsv);
via_fslang!(EventLogOcel);
via_fslang!(EventLogPython);

impl ToStochasticSemanticsTrait for StochasticProcessTree {
    fn to_stochastic_semantics_trait(self) -> EbiTraitStochasticSemantics {
        EbiTraitStochasticSemantics::TreeMarking(Box::new(self))
    }
}

impl ToStochasticSemanticsTrait for StochasticLabelledPetriNet {
    fn to_stochastic_semantics_trait(self) -> EbiTraitStochasticSemantics {
        EbiTraitStochasticSemantics::Marking(Box::new(self))
    }
}

impl ToStochasticSemanticsTrait for DirectlyFollowsGraph {
    fn to_stochastic_semantics_trait(self) -> EbiTraitStochasticSemantics {
        EbiTraitStochasticSemantics::AutomatonState(Box::new(self))
    }
}

impl ToStochasticSemanticsTrait for StochasticDirectlyFollowsModel {
    fn to_stochastic_semantics_trait(self) -> EbiTraitStochasticSemantics {
        EbiTraitStochasticSemantics::AutomatonState(Box::new(self))
    }
}

impl ToStochasticSemanticsTrait for StochasticDeterministicFiniteAutomaton {
    fn to_stochastic_semantics_trait(self) -> EbiTraitStochasticSemantics {
        EbiTraitStochasticSemantics::AutomatonState(Box::new(self))
    }
}

impl ToStochasticSemanticsTrait for StochasticNondeterministicFiniteAutomaton {
    fn to_stochastic_semantics_trait(self) -> EbiTraitStochasticSemantics {
        EbiTraitStochasticSemantics::AutomatonState(Box::new(self))
    }
}

impl ToStochasticSemanticsTrait for FiniteStochasticLanguage {
    fn to_stochastic_semantics_trait(self) -> EbiTraitStochasticSemantics {
        EbiTraitStochasticSemantics::LangState(Box::new(self))
    }
}
