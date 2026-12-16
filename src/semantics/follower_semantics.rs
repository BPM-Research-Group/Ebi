use ebi_objects::Activity;

/// Expresses a limited, passive semantics, that can be followed.
#[derive(Clone, Debug)]
pub enum FollowerSemantics<'a> {
    /// Follow a trace.
    Trace(&'a Vec<Activity>),
}

impl FollowerSemantics<'_> {
    /// Returns the initial state.
    pub fn get_initial_state(&self) -> usize {
        0
    }

    /// The new state, or None if the step cannot be taken.
    pub fn take_step(&self, state: &usize, label: &Activity) -> Option<usize> {
        match self {
            FollowerSemantics::Trace(trace) => {
                if &trace[*state] == label {
                    return Some(state + 1);
                }
                None
            }
        }
    }

    /// Returns whether the state is a final state.
    pub fn is_final_state(&self, state: &usize) -> bool {
        match self {
            FollowerSemantics::Trace(trace) => *state == trace.len(),
        }
    }
}
