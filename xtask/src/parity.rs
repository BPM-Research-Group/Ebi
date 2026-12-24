//! Parity with CI: every command in `.github/workflows/test.yml` must have a
//! local counterpart in the default stages, with the same files generated
//! first, unless its job is exempt below. This keeps xtask a mirror of CI
//! until CI can call xtask itself.
//!
//! The workflow is read line by line: xtask has no dependencies, and only
//! jobs and their `run:` lines matter here.

use crate::stages::{cargo_steps, stage_named, Group, Stage, DEFAULT_STAGES, GENERATED};
use std::{collections::HashSet, fs, path::Path};

/// CI jobs with no local counterpart yet, and why.
const EXEMPT_JOBS: [(&str, &str); 2] = [
    ("test_surface_java", "Java is out of scope for now"),
    (
        "test_surface_javascript",
        "JavaScript is out of scope for now",
    ),
];

#[derive(Debug, PartialEq, Eq)]
struct Job {
    name: String,
    commands: Vec<String>,
}

fn indent(line: &str) -> usize {
    line.len() - line.trim_start_matches(' ').len()
}

/// The jobs of a workflow with the shell lines of their `run:` steps, both
/// `run: command` and `run: |` blocks.
fn jobs(workflow: &str) -> Vec<Job> {
    let mut jobs: Vec<Job> = vec![];
    let mut in_jobs = false;
    let mut block: Option<usize> = None;
    for line in workflow.lines() {
        let text = line.trim();
        if let Some(run_indent) = block {
            if text.is_empty() {
                continue;
            }
            if indent(line) > run_indent {
                if let Some(job) = jobs.last_mut() {
                    job.commands.push(text.to_string());
                }
                continue;
            }
            block = None;
        }
        if indent(line) == 0 && !text.is_empty() {
            in_jobs = text == "jobs:";
            continue;
        }
        if !in_jobs || text.is_empty() || text.starts_with('#') {
            continue;
        }
        if indent(line) == 2 && text.ends_with(':') {
            let name = text.trim_end_matches(':').to_string();
            jobs.push(Job {
                name,
                commands: vec![],
            });
            continue;
        }
        let key = text.strip_prefix("- ").unwrap_or(text);
        if let Some(command) = key.strip_prefix("run:") {
            let command = command.trim();
            if command == "|" || command == ">" {
                block = Some(indent(line));
            } else if let Some(job) = jobs.last_mut() {
                job.commands.push(command.to_string());
            }
        }
    }
    jobs
}

/// A command's words, without the flags that change only how it reports or
/// whether the lock file may change, and without `--` separators.
fn normalise(command: &[&str]) -> Vec<String> {
    const IGNORED: [&str; 5] = ["--locked", "--verbose", "--no-fail-fast", "--quiet", "--"];
    command
        .iter()
        .map(|word| word.trim_matches('"').trim_matches('\''))
        .filter(|word| !IGNORED.contains(word))
        .map(str::to_string)
        .collect()
}

fn words(command: &str) -> Vec<&str> {
    command.split_whitespace().collect()
}

fn default_stages() -> Vec<&'static Stage> {
    DEFAULT_STAGES
        .iter()
        .map(|name| stage_named(name).expect("a default stage exists"))
        .collect()
}

/// Every way CI's jobs differ from the default stages; empty when in step.
fn differences(jobs: &[Job]) -> Vec<String> {
    let exempt: HashSet<&str> = EXEMPT_JOBS.iter().map(|(job, _)| *job).collect();
    let mut found = vec![];
    for job in jobs
        .iter()
        .filter(|job| !exempt.contains(job.name.as_str()))
    {
        let mut generated: HashSet<Group> = HashSet::new();
        for command in &job.commands {
            // `> file` empties a generated file before generating it.
            if command.starts_with('>') {
                continue;
            }
            let ci = normalise(&words(command));
            if let Some(file) = GENERATED.iter().find(|file| normalise(file.command) == ci) {
                generated.insert(file.group);
                continue;
            }
            let local = default_stages().into_iter().find_map(|stage| {
                cargo_steps(stage)
                    .iter()
                    .find(|step| normalise(step.command) == ci)
                    .map(|step| (stage, step))
            });
            match local {
                None => found.push(format!(
                    "{}: `{command}` has no local step in the default stages",
                    job.name
                )),
                Some((stage, step)) => {
                    for group in &generated {
                        if !stage.needs.contains(group) {
                            found.push(format!(
                                "{}: `{command}` runs after generating \
                                 {group:?}, but step {} does not need it",
                                job.name, step.label
                            ));
                        }
                    }
                }
            }
        }
    }
    let names: HashSet<&str> = jobs.iter().map(|job| job.name.as_str()).collect();
    for (job, _) in EXEMPT_JOBS {
        if !names.contains(job) {
            found.push(format!("exempt job {job} is not in the workflow"));
        }
    }
    found
}

#[test]
fn the_default_stages_mirror_the_ci_test_workflow() {
    let workflow = Path::new(env!("CARGO_MANIFEST_DIR")).join("../.github/workflows/test.yml");
    let workflow = fs::read_to_string(workflow).unwrap();
    let jobs = jobs(&workflow);
    assert!(!jobs.is_empty(), "no jobs found in test.yml");
    for job in &jobs {
        assert!(
            !job.commands.is_empty(),
            "no run lines found in {}",
            job.name
        );
    }
    let found = differences(&jobs);
    assert!(found.is_empty(), "\n{}", found.join("\n"));
}

const SAMPLE: &str = "\
name: Test

on:
  push:
    branches: [ \"main\" ]

jobs:
  lint:
    runs-on: ubuntu-latest
    steps:
      - uses: actions/checkout@v4
      - name: Run fmt
        run: cargo fmt --check

  tests:
      runs-on: ubuntu-latest
      steps:
        - name: generate
          run: |
                > src/tests/io_tests_autogen.rs
                cargo run --features test_generation itself tests io -o src/tests/io_tests_autogen.rs

        - run: cargo test --verbose
";

#[test]
fn jobs_and_their_run_lines_are_found() {
    assert_eq!(
        jobs(SAMPLE),
        vec![
            Job {
                name: "lint".to_string(),
                commands: vec!["cargo fmt --check".to_string()],
            },
            Job {
                name: "tests".to_string(),
                commands: vec![
                    "> src/tests/io_tests_autogen.rs".to_string(),
                    "cargo run --features test_generation itself tests io \
                     -o src/tests/io_tests_autogen.rs"
                        .to_string(),
                    "cargo test --verbose".to_string(),
                ],
            },
        ]
    );
}

#[test]
fn reporting_flags_and_separators_do_not_count() {
    assert_eq!(
        normalise(&words("cargo test --verbose --features \"a b\"")),
        ["cargo", "test", "--features", "a", "b"]
    );
    assert_eq!(
        normalise(&words("cargo run --features x itself")),
        normalise(&[
            "cargo",
            "run",
            "--locked",
            "--features",
            "x",
            "--",
            "itself"
        ])
    );
}

#[test]
fn a_ci_command_with_no_local_step_is_reported() {
    let jobs = vec![Job {
        name: "test_new".to_string(),
        commands: vec!["cargo test --features javascript".to_string()],
    }];
    let found = differences(&jobs);
    assert!(
        found.iter().any(|line| line.starts_with("test_new:")),
        "{found:?}"
    );
}

#[test]
fn a_ci_test_after_generation_needs_a_local_step_that_generates() {
    let jobs = vec![Job {
        name: "test_lint_after_generating".to_string(),
        commands: vec![
            "cargo run --features test_generation itself tests io \
             -o src/tests/io_tests_autogen.rs"
                .to_string(),
            "cargo fmt --check".to_string(),
        ],
    }];
    let found = differences(&jobs);
    assert!(
        found.iter().any(|line| line.contains("does not need")),
        "{found:?}"
    );
}
