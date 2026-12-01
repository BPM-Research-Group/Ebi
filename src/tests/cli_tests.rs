#[cfg(feature = "test_generation")]
pub(crate) mod generate {
    use crate::{
        ebi_framework::ebi_command::{EbiCommand, EBI_COMMANDS},
        tests::{test_input::TestInput, tests::evenly_spaced},
    };
    use ebi_objects::anyhow::{anyhow, Result};
    use itertools::Itertools;

    /// The number of command lines tried per command. Each is a different
    /// combination of inputs, spread across all the combinations found.
    pub const NUMBER_OF_CLI_TESTS_PER_COMMAND: usize = 3;

    pub(crate) fn generate_cli_tests() -> Result<String> {
        Ok(format!(
            "// This file has been automatically generated. Manual changes will be overridden.

use crate::tests::cli_test_support::assert_cli_reads_inputs;
use ntest::timeout;

{cli_tests}",
            cli_tests = generate_cli_tests_for_command(&EBI_COMMANDS, &vec![&EBI_COMMANDS])?,
        ))
    }

    /// Generates tests that read the inputs of a command through the command line
    /// interface, without running the command.
    ///
    /// Commands with a `cli_command` are skipped: they need further arguments that
    /// are not known here. So are commands without inputs.
    pub(crate) fn generate_cli_tests_for_command(
        command: &EbiCommand,
        path: &Vec<&EbiCommand>,
    ) -> Result<String> {
        match command {
            EbiCommand::Group { children, .. } => {
                let mut result = String::new();
                for child in children.iter() {
                    let mut child_path = path.clone();
                    child_path.push(child);
                    result += &generate_cli_tests_for_command(child, &child_path)?;
                }
                Ok(result)
            }
            EbiCommand::Command {
                input_types,
                cli_command: None,
                ..
            } if !input_types.is_empty() => {
                let mut inputss = TestInput::find_inputs(input_types);
                inputss.sort();
                //a command line cannot name some inputs; leave those combinations out
                inputss.retain(|inputs| inputs.iter().all(|i| i.to_cli_argument().is_some()));
                if inputss.is_empty() {
                    return Err(anyhow!(
                        "Could not find input to call command {}.",
                        EbiCommand::path_to_short_string(path)
                    ));
                }

                //the root has no name on the command line
                let names = path.iter().skip(1).map(|c| c.short_name()).collect_vec();
                let function_name = names.join("_").replace("-", "_").to_ascii_lowercase();

                let mut result = format!("\t// ==== command {} ====\n", names.join(" "));
                let chosen = evenly_spaced(inputss, NUMBER_OF_CLI_TESTS_PER_COMMAND);
                for (input_i, inputs) in chosen.into_iter().enumerate() {
                    let arguments = inputs
                        .iter()
                        .map(|i| format!("{:?}", i.to_cli_argument().unwrap()))
                        .join(", ");
                    result += &format!(
                        "\t#[test]
\t#[timeout(30000)]
\tpub fn {function_name}_cli_{input_i}() {{
\t\tassert_cli_reads_inputs(&{names:?}, &[{arguments}]);
\t}}\n\n"
                    );
                }
                Ok(result)
            }
            _ => Ok(String::new()),
        }
    }
}
