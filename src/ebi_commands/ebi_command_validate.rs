use crate::{
    ebi_commands::ebi_command_info::ebi_info,
    ebi_framework::{
        ebi_output::{EbiOutput, EbiOutputType},
        EbiCommand, EbiFileHandler, EbiInputType,
    },
    multiple_reader::MultipleReader,
};
use clap::{value_parser, Arg, ArgAction};
use ebi_objects::anyhow::{anyhow, Context, Ok};
use std::path::PathBuf;

macro_rules! ebi_validate {
    () => {
        "validate"
    };
}
pub(crate) use ebi_validate;

/// Attempt to parse any file supported by Ebi.
pub const EBI_VALIDATE: EbiCommand = EbiCommand::Command {
    name_short: "vali",
    name_long: Some(ebi_validate!()),
    explanation_short: concat!(concat!(
        "Attempt to parse any file supported by Ebi, and return a parsing error if necessary.
        If you do not know the type the file should have, try `Ebi ",
        ebi_info!(),
        "`."
    )),
    explanation_long: None,
    latex_link: None,
    cli_command: Some(|command| {
        command.arg(
            Arg::new("file")
                .action(ArgAction::Set)
                .value_name("FILE")
                .help("The file to be parsed.")
                .required(true)
                .value_parser(value_parser!(PathBuf)),
        )
    }),
    exact_arithmetic: true,
    input_types: &[&[&EbiInputType::FileHandler]],
    input_names: &["TYPE"],
    input_helps: &["The type for which parsing should be attempted."],
    execute: |mut inputs, cli_matches| {
        let file_handler = inputs.remove(0).to_type::<EbiFileHandler>()?;

        if let Some(file) = cli_matches.unwrap().get_one::<PathBuf>("file") {
            let mut reader =
                MultipleReader::try_new(file).context("Could not get reader for file.")?;
            file_handler
                .validate_from_reader(&mut reader)
                .with_context(|| "validating the file")?;
            Ok(EbiOutput::String(format!(
                "Object is a valid {}.",
                file_handler.name
            )))
        } else {
            Err(anyhow!("no input file given"))
        }
    },
    output_type: &EbiOutputType::String,
};
