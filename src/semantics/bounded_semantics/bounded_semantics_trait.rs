use crate::{semantics::semantics_trait::Semantics, techniques::align_astar::AlignmentHeuristics};
use ebi_objects::HasActivityKey;
use std::fmt::Debug;

pub trait BoundedSemantics:
    Semantics + Debug + Send + Sync + AlignmentHeuristics<AliState = Self::SemState> + HasActivityKey
{
}
