use crate::{
    ebi_framework::EbiTrait,
    ebi_traits::{
        EbiTraitActivities, EbiTraitBoundedSemantics, EbiTraitEventLog,
        EbiTraitEventLogEventAttributes, EbiTraitEventLogTraceAttributes, EbiTraitFiniteLanguage,
        EbiTraitFiniteStochasticLanguage, EbiTraitGraphable, EbiTraitQueriableStochasticLanguage,
        EbiTraitSemantics, EbiTraitStochasticDeterministicSemantics,
        EbiTraitStochasticPartiallyOrderedSemantics, EbiTraitStochasticSemantics,
    },
};

/// Wrapper enum for an object of which we only know its trait.
pub enum EbiTraitObject {
    /// Activities trait.
    Activities(Box<dyn EbiTraitActivities>),

    /// Bounded semantics trait.
    BoundedSemantics(EbiTraitBoundedSemantics),

    /// Event log trait.
    EventLog(Box<dyn EbiTraitEventLog>),

    /// Event log with event attributes trait.
    EventLogEventAttributes(Box<dyn EbiTraitEventLogEventAttributes>),

    /// Event log with trace attributes trait.
    EventLogTraceAttributes(Box<dyn EbiTraitEventLogTraceAttributes>),

    /// Finite language trait.
    FiniteLanguage(Box<dyn EbiTraitFiniteLanguage>),

    /// Finite stochastic language trait.
    FiniteStochasticLanguage(Box<dyn EbiTraitFiniteStochasticLanguage>),

    /// Queriable stochastic language trait.
    QueriableStochasticLanguage(Box<dyn EbiTraitQueriableStochasticLanguage>),

    /// Stochastic deterministic semantics trait.
    StochasticDeterministicSemantics(EbiTraitStochasticDeterministicSemantics),

    /// Stochastic partially ordered semantics trait.
    StochasticPartiallyOrderedSemantics(EbiTraitStochasticPartiallyOrderedSemantics),

    /// Stochastic semantics trait.
    StochasticSemantics(EbiTraitStochasticSemantics),

    /// Semantics trait.
    Semantics(EbiTraitSemantics),

    /// Graphable trait.
    Graphable(Box<dyn EbiTraitGraphable>),
}

impl EbiTraitObject {
    /// Returns the trait of the trait object.
    pub fn get_trait(&self) -> EbiTrait {
        match self {
            EbiTraitObject::BoundedSemantics(_) => EbiTrait::BoundedSemantics,
            EbiTraitObject::EventLog(_) => EbiTrait::EventLog,
            EbiTraitObject::EventLogEventAttributes(_) => EbiTrait::EventLogEventAttributes,
            EbiTraitObject::EventLogTraceAttributes(_) => EbiTrait::EventLogTraceAttributes,
            EbiTraitObject::FiniteLanguage(_) => EbiTrait::FiniteLanguage,
            EbiTraitObject::FiniteStochasticLanguage(_) => EbiTrait::FiniteStochasticLanguage,
            EbiTraitObject::QueriableStochasticLanguage(_) => EbiTrait::QueriableStochasticLanguage,
            EbiTraitObject::StochasticDeterministicSemantics(_) => {
                EbiTrait::StochasticDeterministicSemantics
            }
            EbiTraitObject::StochasticPartiallyOrderedSemantics(_) => {
                EbiTrait::StochasticPartiallyOrderedSemantics
            }
            EbiTraitObject::StochasticSemantics(_) => EbiTrait::StochasticSemantics,
            EbiTraitObject::Semantics(_) => EbiTrait::Semantics,
            EbiTraitObject::Graphable(_) => EbiTrait::Graphable,
            EbiTraitObject::Activities(_) => EbiTrait::Activities,
        }
    }
}

#[cfg(test)]
mod tests {

    use ebi_objects::EbiObjectType;
    use strum::IntoEnumIterator;

    use crate::{
        ebi_framework::{
            ebi_input::TEST_INPUT_TYPE_STRING, EbiInput, EbiObjectTypeHelper, FromEbiTraitObject,
        },
        surfaces::java::java_object_handler::{
            JavaObjectHandlerQueryExport, JavaObjectHandlerQueryImport,
        },
    };

    #[test]
    fn object_types() {
        for object_type in EbiObjectType::iter() {
            object_type.get_article();
            object_type.get_file_handlers();
            object_type.get_java_object_handlers_that_can_export();
            object_type.get_java_object_handlers_that_can_import();
        }

        let _ =
            String::from_trait_object(EbiInput::String("xyz".to_string(), &TEST_INPUT_TYPE_STRING));
    }

    #[test]
    fn objects() {
        for (input, _, _, _) in crate::tests::tests::get_all_test_files() {
            if let EbiInput::Object(object, _) = input {
                object.get_type();
                object.to_string();
            } else if let EbiInput::Trait(object, _) = input {
                object.get_trait();
            }
        }
    }
}
