use crate::{
    ebi_framework::EbiTraitObject,
    ebi_traits::{
        EbiTraitActivities, EbiTraitBoundedSemantics, EbiTraitEventLog,
        EbiTraitEventLogEventAttributes, EbiTraitEventLogTraceAttributes, EbiTraitFiniteLanguage,
        EbiTraitFiniteStochasticLanguage, EbiTraitGraphable, EbiTraitQueriableStochasticLanguage,
        EbiTraitSemantics, EbiTraitStochasticDeterministicSemantics,
        EbiTraitStochasticPartiallyOrderedSemantics, EbiTraitStochasticSemantics,
    },
};
use ebi_objects::{anyhow::Result, traits::importable::ImporterParameterValues, Importable};
use pastey::paste;
use std::io::BufRead;

macro_rules! import_as_trait_dyn {
    ($t:ident, $u:expr) => {
        paste! {
            /// Import as a dyn trait object.
            pub trait [<ImportAs $t Trait>]: Importable + [<To $t Trait>] {

                /// Import as a $t trait object.
                fn [<import_as_ $u _trait>] (
                    reader: &mut dyn BufRead,
                    parameter_values: &ImporterParameterValues,
                ) -> Result<Box<dyn [<EbiTrait $t>]>>
                where
                    Self: Sized,
                {
                    Ok(Self::import(reader, parameter_values)?.[<to_ $u _trait>]())
                }
            }

            impl <T> [<ImportAs $t Trait>] for T where T: Importable + [<To $t Trait>] {}

            /// Convert to a dyn trait.
            pub trait [<To $t Trait>] {

                /// Returns a dyn trait.
                fn [<to_ $u _trait>](self) -> Box<dyn [<EbiTrait $t >]>;

                /// Returns an [EbiTraitObject].
                fn [<to_ $u _ebi_trait_object>](self) -> EbiTraitObject
                where
                    Self: Sized,
                {
                    EbiTraitObject::[< $t >](self.[<to_ $u _trait>]())
                }
            }
        }
    };
}

macro_rules! import_as_trait {
    ($t:ident, $u:expr) => {
        paste! {
            /// Import as a trait enum.
            pub trait [<ImportAs $t Trait>]: Importable + [<To $t Trait>] {

                /// Returns a trait enum.
                fn [<import_as_ $u _trait>] (
                    reader: &mut dyn BufRead,
                    parameter_values: &ImporterParameterValues,
                ) -> Result<[<EbiTrait $t>]>
                where
                    Self: Sized,
                {
                    Ok(Self::import(reader, parameter_values)?.[<to_ $u _trait>]())
                }
            }

            impl <T> [<ImportAs $t Trait>] for T where T: Importable + [<To $t Trait>] {}

            /// Converts to enum trait.
            pub trait [<To $t Trait>] {

                /// Converts to an enum trait.
                fn [<to_ $u _trait>](self) -> [<EbiTrait $t >];

                /// Converts to an [EbiTraitObject].
                fn [<to_ $u _ebi_trait_object>](self) -> EbiTraitObject
                where
                    Self: Sized,
                {
                    EbiTraitObject::[< $t >](self.[<to_ $u _trait>]())
                }
            }
        }
    };
}

import_as_trait_dyn!(Activities, activities);
import_as_trait_dyn!(QueriableStochasticLanguage, queriable_stochastic_language);
import_as_trait_dyn!(Graphable, graphable);
import_as_trait_dyn!(FiniteLanguage, finite_language);
import_as_trait_dyn!(FiniteStochasticLanguage, finite_stochastic_language);
import_as_trait_dyn!(EventLog, event_log);
import_as_trait_dyn!(EventLogEventAttributes, event_log_event_attributes);
import_as_trait_dyn!(EventLogTraceAttributes, event_log_trace_attributes);
import_as_trait!(BoundedSemantics, bounded_semantics);
import_as_trait!(Semantics, semantics);
import_as_trait!(StochasticSemantics, stochastic_semantics);
import_as_trait!(
    StochasticDeterministicSemantics,
    stochastic_deterministic_semantics
);
import_as_trait!(
    StochasticPartiallyOrderedSemantics,
    stochastic_partially_ordered_semantics
);
