use crate::{
    ebi_commands::ebi_command_info::ebi_info,
    ebi_framework::{
        EbiCommand, EbiInputType, EbiTrait, {EbiOutput, EbiOutputType},
    },
    ebi_traits::EbiTraitEventLogTraceAttributes,
    techniques::Associations,
};
use ebi_objects::{
    anyhow::{anyhow, Context},
    ebi_arithmetic::Approximate,
};
use std::io::Write;

/// The default number of samples.
pub const DEFAULT_NUMBER_OF_SAMPLES: usize = 500;

/// Compute associations between a process and other aspects.
pub const EBI_ASSOCIATION: EbiCommand = EbiCommand::Group {
    name_short: "asso",
    name_long: Some("association"),
    explanation_short: "Compute associations between a process and other aspects.",
    explanation_long: None,
    children: &[&EBI_ASSOCIATION_ATTRIBUTE, &EBI_ASSOCIATION_ATTRIBUTES],
};

/// Compute the association between the process and a trace attribute.
pub const EBI_ASSOCIATION_ATTRIBUTE: EbiCommand = EbiCommand::Command {
    name_short: "att",
    name_long: Some("trace-attribute"),
    explanation_short: "Compute the association between the process and a trace attribute.",
    explanation_long: None,
    latex_link: Some("\\cite{DBLP:journals/tkde/LeemansMPH23}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::EventLogTraceAttributes)],
        &[&EbiInputType::String(None, None)],
        &[&EbiInputType::Usize(
            Some(1),
            None,
            Some(DEFAULT_NUMBER_OF_SAMPLES),
        )],
    ],
    input_names: &["LOG", "ATTRIBUTE", "SAMPLES"],
    input_helps: &[
        "The event log for which association is to be computed.",
        concat!(
            concat!(
                "The trace attribute for which association is to be computed. The trace attributes of a log can be found using `Ebi ",
                ebi_info!()
            ),
            "`."
        ),
        "The number of samples.",
    ],
    execute: |mut inputs, _| {
        let event_log = inputs
            .remove(0)
            .to_type::<dyn EbiTraitEventLogTraceAttributes>()?;
        let attribute_label = inputs.remove(0).to_type::<String>()?;
        let number_of_samples = inputs.remove(0).to_type::<usize>()?;

        let attribute = event_log
            .attribute_key()
            .label_to_attribute(&attribute_label)
            .ok_or_else(|| anyhow!("The log does not contain the attribute `{}`.", attribute_label))?;

        let ass = event_log
            .association(*number_of_samples, attribute)
            .with_context(|| format!("attribute {}", attribute))?;

        Ok(EbiOutput::Real(ass))
    },
    output_type: &EbiOutputType::Real,
};

/// Compute the association between the process and trace attributes.
pub const EBI_ASSOCIATION_ATTRIBUTES: EbiCommand = EbiCommand::Command {
    name_short: "atts",
    name_long: Some("all-trace-attributes"),
    explanation_short: "Compute the association between the process and trace attributes.",
    explanation_long: None,
    latex_link: Some("\\cite{DBLP:journals/tkde/LeemansMPH23}"),
    cli_command: None,
    exact_arithmetic: true,
    input_types: &[
        &[&EbiInputType::Trait(EbiTrait::EventLogTraceAttributes)],
        &[&EbiInputType::Usize(
            Some(1),
            None,
            Some(DEFAULT_NUMBER_OF_SAMPLES),
        )],
    ],
    input_names: &["LOG", "SAMPLES"],
    input_helps: &[
        "The event log for which association is to be computed.",
        "The number of samples taken.",
    ],
    execute: |mut inputs, _| {
        let event_log = inputs
            .remove(0)
            .to_type::<dyn EbiTraitEventLogTraceAttributes>()?;
        let number_of_samples = inputs.remove(0).to_type::<usize>()?;

        let result = event_log.associations(*number_of_samples);

        let mut f = vec![];
        for (attribute, y) in result {
            match y {
                Ok(y) => writeln!(
                    f,
                    "Trace atribute `{}` has an association of approximately {}. Exact value: {:?}",
                    attribute,
                    y.clone().approximate()?,
                    y
                )?,
                Err(e) => writeln!(
                    f,
                    "Trace atribute `{}` has no association, as {:?}.",
                    attribute, e
                )?,
            }
        }
        Ok(EbiOutput::String(String::from_utf8(f).unwrap()))
    },
    output_type: &EbiOutputType::String,
};
