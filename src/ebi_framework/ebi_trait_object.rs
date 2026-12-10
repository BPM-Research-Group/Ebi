use crate::{
    ebi_framework::EbiTrait,
    ebi_traits::{
        EbiTraitActivities, EbiTraitBoundedSemantics, EbiTraitEventLog,
        EbiTraitEventLogEventAttributes, EbiTraitEventLogTraceAttributes, EbiTraitFiniteLanguage,
        EbiTraitFiniteStochasticLanguage, EbiTraitGraphable, EbiTraitIterableLanguage,
        EbiTraitIterableStochasticLanguage, EbiTraitQueriableStochasticLanguage, EbiTraitSemantics,
        EbiTraitStochasticDeterministicSemantics, EbiTraitStochasticPartiallyOrderedSemantics,
        EbiTraitStochasticSemantics,
    },
};

/// Wrapper enum for an object of which we only know its trait.
pub enum EbiTraitObject {
    Activities(Box<dyn EbiTraitActivities>),
    BoundedSemantics(EbiTraitBoundedSemantics),
    EventLog(Box<dyn EbiTraitEventLog>),
    EventLogEventAttributes(Box<dyn EbiTraitEventLogEventAttributes>),
    EventLogTraceAttributes(Box<dyn EbiTraitEventLogTraceAttributes>),
    IterableLanguage(Box<dyn EbiTraitIterableLanguage>),
    FiniteLanguage(Box<dyn EbiTraitFiniteLanguage>),
    FiniteStochasticLanguage(Box<dyn EbiTraitFiniteStochasticLanguage>),
    IterableStochasticLanguage(Box<dyn EbiTraitIterableStochasticLanguage>),
    QueriableStochasticLanguage(Box<dyn EbiTraitQueriableStochasticLanguage>),
    StochasticDeterministicSemantics(EbiTraitStochasticDeterministicSemantics),
    StochasticPartiallyOrderedSemantics(EbiTraitStochasticPartiallyOrderedSemantics),
    StochasticSemantics(EbiTraitStochasticSemantics),
    Semantics(EbiTraitSemantics),
    Graphable(Box<dyn EbiTraitGraphable>),
}

impl EbiTraitObject {
    pub fn get_trait(&self) -> EbiTrait {
        match self {
            EbiTraitObject::BoundedSemantics(_) => EbiTrait::BoundedSemantics,
            EbiTraitObject::EventLog(_) => EbiTrait::EventLog,
            EbiTraitObject::EventLogEventAttributes(_) => EbiTrait::EventLogEventAttributes,
            EbiTraitObject::EventLogTraceAttributes(_) => EbiTrait::EventLogTraceAttributes,
            EbiTraitObject::IterableLanguage(_) => EbiTrait::IterableLanguage,
            EbiTraitObject::FiniteLanguage(_) => EbiTrait::FiniteLanguage,
            EbiTraitObject::FiniteStochasticLanguage(_) => EbiTrait::FiniteStochasticLanguage,
            EbiTraitObject::IterableStochasticLanguage(_) => EbiTrait::IterableStochasticLanguage,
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
