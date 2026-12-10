use ebi_objects::{
    AutomatonState, FspolangMarking, LPNMarking, LangState, TreeMarking, ebi_bpmn::BPMNMarking,
};
use std::{
    fmt::{Debug, Display},
    hash::Hash,
};

/// Summarising type that encompasses a.o.t. cloning, hashing and displaying.
pub trait Displayable: Hash + Clone + Eq + Display + Debug + Send + Sync {}

impl Displayable for usize {}

impl Displayable for TreeMarking {}

impl Displayable for BPMNMarking {}

impl Displayable for LPNMarking {}

impl Displayable for AutomatonState {}

impl Displayable for FspolangMarking {}

impl Displayable for LangState {}
