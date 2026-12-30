//! What `cargo xtask test` runs, as data: the generated files, the stages and
//! their steps. The help text and the runner read these tables, and so
//! does CI: its jobs in `.github/workflows/test.yml` call `cargo xtask test`
//! with a stage or step name from here.

use clap::ValueEnum;

/// A set of generated source files, checked in as a single newline and
/// generated before the stages that need them, as CI does.
#[derive(Debug, PartialEq, Eq, Clone, Copy, Hash, ValueEnum)]
pub enum Group {
    /// The generated Rust tests, src/tests/*_tests_autogen.rs
    Tests,
    /// The Python module, src/surfaces/python/python_module_autogen.rs
    Python,
}

pub const GROUPS: [Group; 2] = [Group::Tests, Group::Python];

/// One generated file and the command that writes it.
pub struct Generated {
    pub group: Group,
    pub label: &'static str,
    pub path: &'static str,
    pub command: &'static [&'static str],
}

/// What a generated file holds when it is checked in.
pub const CLEARED: &str = "\n";

pub const GENERATED: [Generated; 4] = [
    Generated {
        group: Group::Tests,
        label: "generate-cli-tests",
        path: "src/tests/cli_tests_autogen.rs",
        command: &[
            "cargo",
            "run",
            "--locked",
            "--features",
            "test_generation",
            "--",
            "itself",
            "tests",
            "cli",
            "-o",
            "src/tests/cli_tests_autogen.rs",
        ],
    },
    Generated {
        group: Group::Tests,
        label: "generate-command-tests",
        path: "src/tests/command_tests_autogen.rs",
        command: &[
            "cargo",
            "run",
            "--locked",
            "--features",
            "test_generation",
            "--",
            "itself",
            "tests",
            "commands",
            "-o",
            "src/tests/command_tests_autogen.rs",
        ],
    },
    Generated {
        group: Group::Tests,
        label: "generate-io-tests",
        path: "src/tests/io_tests_autogen.rs",
        command: &[
            "cargo",
            "run",
            "--locked",
            "--features",
            "test_generation",
            "--",
            "itself",
            "tests",
            "io",
            "-o",
            "src/tests/io_tests_autogen.rs",
        ],
    },
    Generated {
        group: Group::Python,
        label: "generate-python",
        path: "src/surfaces/python/python_module_autogen.rs",
        command: &[
            "cargo",
            "run",
            "--locked",
            "--features",
            "surface_generation",
            "--",
            "itself",
            "surface",
            "python",
            "-o",
            "src/surfaces/python/python_module_autogen.rs",
        ],
    },
];

/// The generated files of a group.
pub fn generated_in(group: Group) -> impl Iterator<Item = &'static Generated> {
    GENERATED.iter().filter(move |file| file.group == group)
}

/// One command of a stage. Its output goes to `var/test-<label>.log`.
pub struct StepSpec {
    pub label: &'static str,
    pub command: &'static [&'static str],
}

/// How a stage runs: commands (nearly all cargo's), or a command of
/// `xtask/src/surfaces/python/ebi_python.py`.
pub enum Run {
    Cargo(&'static [StepSpec]),
    Python(&'static str),
}

pub struct Stage {
    pub name: &'static str,
    pub description: &'static str,
    /// The generated files that must be in place; all others are cleared.
    pub needs: &'static [Group],
    pub run: Run,
}

/// `cargo test` with the flags every test step shares, then the given words.
macro_rules! cargo_test {
    ($($word:expr),* $(,)?) => {
        &["cargo", "test", "--locked", "--no-fail-fast", $($word),*]
    };
}

pub const STAGES: [Stage; 10] = [
    Stage {
        name: "lint",
        description: "clippy and the rustfmt check, as CI runs them, and on xtask",
        needs: &[],
        run: Run::Cargo(&[
            StepSpec {
                label: "lint-clippy",
                command: &["cargo", "clippy", "--locked", "--", "--A", "warnings"],
            },
            StepSpec {
                label: "lint-fmt",
                command: &["cargo", "fmt", "--check"],
            },
            // xtask is a package of its own, so CI's commands do not see it.
            StepSpec {
                label: "lint-xtask-clippy",
                command: &[
                    "cargo",
                    "clippy",
                    "--locked",
                    "--manifest-path",
                    "xtask/Cargo.toml",
                    "--all-targets",
                    "--",
                    "--A",
                    "warnings",
                ],
            },
            StepSpec {
                label: "lint-xtask-fmt",
                command: &[
                    "cargo",
                    "fmt",
                    "--check",
                    "--manifest-path",
                    "xtask/Cargo.toml",
                ],
            },
        ]),
    },
    // Tests that `cargo test` on the crate does not reach, with any of the
    // arithmetic features: xtask is a package of its own, and the test
    // generators are only compiled with their feature.
    Stage {
        name: "tooling",
        description: "the tests of xtask and of the code generators",
        needs: &[],
        run: Run::Cargo(&[
            StepSpec {
                label: "tooling-xtask",
                command: cargo_test!("--manifest-path", "xtask/Cargo.toml"),
            },
            StepSpec {
                label: "tooling-python",
                command: &[
                    "python",
                    "-m",
                    "unittest",
                    "discover",
                    "-s",
                    "xtask/src/surfaces/python",
                ],
            },
            StepSpec {
                label: "tooling-generators",
                command: cargo_test!(
                    "--lib",
                    "--features",
                    "test_generation,surface_generation",
                    "--",
                    "--skip",
                    "tests_autogen",
                ),
            },
        ]),
    },
    Stage {
        name: "unit",
        description: "the hand-written tests in the library (the dev loop)",
        needs: &[],
        run: Run::Cargo(&[StepSpec {
            label: "unit",
            command: cargo_test!("--lib", "--", "--skip", "tests_autogen"),
        }]),
    },
    Stage {
        name: "functional",
        description: "the hand-written tests in tests/",
        needs: &[],
        run: Run::Cargo(&[StepSpec {
            label: "functional",
            command: cargo_test!("--test", "*"),
        }]),
    },
    Stage {
        name: "generated",
        description: "generate the tests, then run only those (slow)",
        needs: &[Group::Tests],
        run: Run::Cargo(&[StepSpec {
            label: "generated",
            command: cargo_test!("--lib", "--", "tests_autogen"),
        }]),
    },
    Stage {
        name: "rust",
        description: "everything, for the four arithmetic feature sets (CI)",
        needs: &[Group::Tests],
        run: Run::Cargo(&[
            StepSpec {
                label: "rust-default",
                command: cargo_test!(),
            },
            StepSpec {
                label: "rust-exact",
                command: cargo_test!("--features", "exactarithmetic"),
            },
            StepSpec {
                label: "rust-approximate",
                command: cargo_test!("--features", "approximatearithmetic"),
            },
            StepSpec {
                label: "rust-both",
                command: cargo_test!("--features", "exactarithmetic,approximatearithmetic"),
            },
        ]),
    },
    Stage {
        name: "bindings",
        description: "generate the Python module, cargo test with python",
        needs: &[Group::Python],
        run: Run::Cargo(&[StepSpec {
            label: "bindings",
            command: cargo_test!("--features", "python"),
        }]),
    },
    Stage {
        name: "python",
        description: "maturin develop into ebi-pm, then the Python tests",
        needs: &[Group::Python],
        run: Run::Python("test"),
    },
    Stage {
        name: "wheel",
        description: "build a wheel, install it fresh and test it there",
        needs: &[Group::Python],
        run: Run::Python("wheel"),
    },
    Stage {
        name: "wheel-release",
        description: "the same with a release build",
        needs: &[Group::Python],
        run: Run::Python("wheel-release"),
    },
];

/// What a bare `cargo xtask test` runs.
pub const DEFAULT_STAGES: [&str; 5] = ["lint", "tooling", "rust", "bindings", "python"];

pub fn stage_named(name: &str) -> Option<&'static Stage> {
    STAGES.iter().find(|stage| stage.name == name)
}

/// The cargo steps of a stage; none for a Python stage.
pub fn cargo_steps(stage: &'static Stage) -> &'static [StepSpec] {
    match stage.run {
        Run::Cargo(steps) => steps,
        Run::Python(_) => &[],
    }
}

/// A single cargo step by its label, such as `rust-exact`, with its stage.
pub fn step_named(label: &str) -> Option<(&'static Stage, &'static StepSpec)> {
    STAGES.iter().find_map(|stage| {
        cargo_steps(stage)
            .iter()
            .find(|step| step.label == label)
            .map(|step| (stage, step))
    })
}

/// Whether a step runs tests, so that running none of them is a failure:
/// an empty run is how generated tests and test lists go missing quietly.
pub fn runs_tests(command: &[&str]) -> bool {
    command.get(1) == Some(&"test")
}

#[cfg(test)]
mod tests {
    use super::{
        cargo_steps, generated_in, stage_named, step_named, Group, Run, DEFAULT_STAGES, GENERATED,
        STAGES,
    };
    use std::collections::HashSet;

    fn command(label: &str) -> String {
        step_named(label).unwrap().1.command.join(" ")
    }

    #[test]
    fn the_lint_stage_checks_the_crate_and_xtask() {
        let stage = stage_named("lint").unwrap();
        let labels: Vec<&str> = cargo_steps(stage).iter().map(|step| step.label).collect();
        assert_eq!(
            labels,
            [
                "lint-clippy",
                "lint-fmt",
                "lint-xtask-clippy",
                "lint-xtask-fmt"
            ]
        );
        assert_eq!(
            command("lint-xtask-fmt"),
            "cargo fmt --check --manifest-path xtask/Cargo.toml"
        );
        assert!(stage.needs.is_empty());
    }

    #[test]
    fn the_default_run_includes_the_tests_of_the_tooling() {
        assert!(DEFAULT_STAGES.contains(&"tooling"));
        assert_eq!(
            command("tooling-xtask"),
            "cargo test --locked --no-fail-fast --manifest-path xtask/Cargo.toml"
        );
        assert_eq!(
            command("tooling-python"),
            "python -m unittest discover -s xtask/src/surfaces/python"
        );
        assert_eq!(
            command("tooling-generators"),
            "cargo test --locked --no-fail-fast --lib \
             --features test_generation,surface_generation -- --skip tests_autogen"
        );
    }

    #[test]
    fn the_unit_stage_skips_the_generated_tests_and_needs_nothing() {
        assert_eq!(
            command("unit"),
            "cargo test --locked --no-fail-fast --lib -- --skip tests_autogen"
        );
        assert!(stage_named("unit").unwrap().needs.is_empty());
    }

    #[test]
    fn the_functional_stage_lets_cargo_find_the_tests_in_tests() {
        assert_eq!(
            command("functional"),
            "cargo test --locked --no-fail-fast --test *"
        );
    }

    #[test]
    fn the_generated_stage_generates_then_runs_only_those_tests() {
        assert_eq!(
            command("generated"),
            "cargo test --locked --no-fail-fast --lib -- tests_autogen"
        );
        assert_eq!(stage_named("generated").unwrap().needs, &[Group::Tests]);
    }

    #[test]
    fn the_rust_stage_runs_everything_for_four_feature_sets() {
        let stage = stage_named("rust").unwrap();
        let labels: Vec<&str> = cargo_steps(stage).iter().map(|step| step.label).collect();
        assert_eq!(
            labels,
            [
                "rust-default",
                "rust-exact",
                "rust-approximate",
                "rust-both"
            ]
        );
        assert_eq!(
            command("rust-both"),
            "cargo test --locked --no-fail-fast \
             --features exactarithmetic,approximatearithmetic"
        );
        assert_eq!(stage.needs, &[Group::Tests]);
    }

    #[test]
    fn the_python_stages_need_the_generated_module() {
        for name in ["bindings", "python", "wheel", "wheel-release"] {
            assert_eq!(stage_named(name).unwrap().needs, &[Group::Python]);
        }
    }

    #[test]
    fn the_python_module_is_generated_as_the_release_workflow_does() {
        let python: Vec<_> = generated_in(Group::Python).collect();
        assert_eq!(python.len(), 1);
        assert_eq!(
            python[0].command.join(" "),
            "cargo run --locked --features surface_generation -- \
             itself surface python \
             -o src/surfaces/python/python_module_autogen.rs"
        );
    }

    #[test]
    fn every_generated_file_is_written_where_it_says() {
        for file in &GENERATED {
            let output = file.command.iter().skip_while(|w| **w != "-o");
            assert_eq!(output.skip(1).next(), Some(&file.path), "{}", file.label);
        }
    }

    #[test]
    fn names_and_labels_are_unique() {
        let mut seen = HashSet::new();
        for stage in &STAGES {
            assert!(seen.insert(stage.name), "{}", stage.name);
            for step in cargo_steps(stage) {
                let same_as_stage = cargo_steps(stage).len() == 1 && step.label == stage.name;
                assert!(same_as_stage || seen.insert(step.label), "{}", step.label);
            }
        }
    }

    #[test]
    fn the_default_stages_exist() {
        for name in DEFAULT_STAGES {
            assert!(stage_named(name).is_some(), "{name}");
        }
    }

    #[test]
    fn the_python_stages_name_commands_of_the_python_script() {
        let script = include_str!("surfaces/python/ebi_python.py");
        for stage in &STAGES {
            if let Run::Python(command) = stage.run {
                let parser = format!("add_parser(\"{command}\"");
                assert!(script.contains(&parser), "{command}");
            }
        }
    }

    #[test]
    fn an_unknown_name_is_neither_stage_nor_step() {
        assert!(stage_named("nonsense").is_none());
        assert!(step_named("nonsense").is_none());
    }
}
