use crate::{
    ebi_framework::{
        trait_importers::ToFiniteLanguageTrait, EbiInput, EbiTraitObject, FromEbiTraitObject,
    },
    techniques::AnalyseNonStochasticHasEmptyTrace,
};
use ebi_objects::{
    anyhow::{anyhow, Result},
    Activity, FiniteLanguage, FiniteStochasticLanguage, HasActivityKey, Importable,
    IntoRefTraceIterator, NumberOfTraces,
};
use std::fmt::Display;

/// Allows for iteration over traces (trace variants), without attributes attached.
///
/// For documentation on Ebi traits and mathematical definitions, please refer to the [manual](https://github.com/BPM-Research-Group/Ebi/releases/latest/download/manual.pdf).
pub trait EbiTraitFiniteLanguage:
    IntoRefTraceIterator
    + HasActivityKey
    + Display
    + NumberOfTraces
    + Send
    + Sync
    + AnalyseNonStochasticHasEmptyTrace
{
    /// Converts to a [FiniteLanguage].
    fn to_finite_language(&self) -> FiniteLanguage;

    /// Remove traces for which the function returns false.
    ///
    /// Note to callers: please put the closure definition inside the Box::new in the call of retain_traces.
    /// Otherwise, Rust may give weird compile errors.
    fn retain_traces<'a>(&'a mut self, f: Box<dyn Fn(&Vec<Activity>) -> bool + 'static>);

    /// Returns an explanation of the trait.
    fn trait_explanation() -> &'static str
    where
        Self: Sized,
    {
        "Iterating over a finite language will yield each trace variant once.
            \\\\
            Definition: let $\\Sigma$ be an alphabet of activities.
            Then, a \\emph{trace} $\\sigma \\in \\Sigma^*$ is a finite sequence of activities, and 
            a \\emph{finite language} $F \\subseteq \\Sigma^*$ is a finite set of traces."
    }
}

impl FromEbiTraitObject for dyn EbiTraitFiniteLanguage {
    fn from_trait_object(object: EbiInput) -> Result<Box<Self>> {
        match object {
            EbiInput::Trait(EbiTraitObject::FiniteLanguage(e), _) => Ok(e),
            _ => Err(anyhow!(
                "cannot read {} {} as a finite language",
                object.get_type().get_article(),
                object.get_type()
            )),
        }
    }
}

impl EbiTraitFiniteLanguage for FiniteLanguage {
    fn to_finite_language(&self) -> FiniteLanguage {
        self.clone()
    }

    fn retain_traces<'a>(&'a mut self, mut f: Box<dyn Fn(&Vec<Activity>) -> bool + 'static>) {
        self.retain_traces_mut(&mut f);
    }
}

impl EbiTraitFiniteLanguage for FiniteStochasticLanguage {
    fn to_finite_language(&self) -> FiniteLanguage {
        self.clone().into()
    }

    fn retain_traces<'a>(&'a mut self, mut f: Box<dyn Fn(&Vec<Activity>) -> bool + 'static>) {
        self.retain_traces_mut(&mut f);
    }
}

impl<T> ToFiniteLanguageTrait for T
where
    T: Into<FiniteLanguage> + Importable,
{
    fn to_finite_language_trait(self) -> Box<dyn EbiTraitFiniteLanguage> {
        let x = Into::<FiniteLanguage>::into(self);
        Box::new(x)
    }
}
