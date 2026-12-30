//! Developer tasks for Ebi, run as `cargo xtask`. The stages are data in
//! `stages.rs`; the Python tooling (the environment, the wheel, the Python
//! tests) is in `xtask/src/surfaces/python`.

mod stages;
mod summary;

use clap::{
    builder::{PossibleValue, PossibleValuesParser, TypedValueParser},
    Parser, Subcommand,
};
use stages::{
    cargo_steps, generated_in, runs_tests, stage_named, step_named, Group, Run, Stage, StepSpec,
    CLEARED, DEFAULT_STAGES, GROUPS, STAGES,
};
use std::{
    collections::HashSet,
    env,
    ffi::{OsStr, OsString},
    fs::{self, File},
    path::{Path, PathBuf},
    process::{Command, ExitCode, ExitStatus, Stdio},
    time::Instant,
};

/// Developer tasks for Ebi. Run from the repository root.
#[derive(Parser)]
#[command(name = "xtask", bin_name = "cargo xtask")]
struct Cli {
    #[command(subcommand)]
    task: Task,
}

#[derive(Subcommand)]
enum Task {
    /// Run test stages, logging each step to var/test-<step>.log
    ///
    /// Each stage generates the files it needs first.
    Test {
        /// Leave the generated files in place, rather than clear them at the end
        #[arg(long)]
        keep: bool,
        /// The stages to run; a step of a stage, such as rust-exact, also runs on its own
        #[arg(value_name = "STAGE", value_parser = selectable(), default_values = DEFAULT_STAGES)]
        selected: Vec<Selected>,
    },
    /// Generate files and leave them in place
    Generate { group: Group },
    /// Put every generated file back as checked in
    Clear,
    /// Run the Python tooling script, for example `python env rebuild`
    #[command(disable_help_flag = true)]
    Python {
        /// Passed on to the script as they are; `python --help` lists them
        #[arg(trailing_var_arg = true, allow_hyphen_values = true)]
        arguments: Vec<String>,
    },
}

/// The names `cargo xtask test` takes. The help lists the stages; the steps
/// are accepted, but not listed.
fn selectable() -> impl TypedValueParser<Value = Selected> {
    let stages = STAGES
        .iter()
        .map(|stage| PossibleValue::new(stage.name).help(stage.description));
    let steps = STAGES
        .iter()
        .flat_map(|stage| cargo_steps(stage))
        .filter(|step| stage_named(step.label).is_none())
        .map(|step| PossibleValue::new(step.label).hide(true));
    PossibleValuesParser::new(stages.chain(steps))
        .map(|name| Selected::named(&name).expect("the names come from the stages"))
}

fn root() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .expect("xtask lives in the repository")
        .to_path_buf()
}

fn venv_python(root: &Path) -> PathBuf {
    let venv = root.join("ebi-pm");
    if cfg!(windows) {
        venv.join("Scripts").join("python.exe")
    } else {
        venv.join("bin").join("python")
    }
}

/// The variables that put the ebi-pm environment first, or nothing if it
/// does not exist.
fn tool_environment(root: &Path) -> Vec<(OsString, OsString)> {
    let python = venv_python(root);
    if !python.exists() {
        return vec![];
    }
    let directory = python.parent().expect("python is in a directory");
    let old = env::var_os("PATH").unwrap_or_default();
    let directories = std::iter::once(directory.to_path_buf()).chain(env::split_paths(&old));
    let path = env::join_paths(directories).expect("the directories join");
    vec![
        ("VIRTUAL_ENV".into(), root.join("ebi-pm").into_os_string()),
        ("PATH".into(), path),
        ("PYO3_PYTHON".into(), python.into_os_string()),
    ]
}

/// Run one command with its output in `log`, and print how it went. A test
/// command that runs no tests at all fails.
fn run_step(
    label: &str,
    command: &[&str],
    log: &str,
    root: &Path,
    environment: &[(OsString, OsString)],
) -> bool {
    let log_path = root.join(log);
    let files = fs::create_dir_all(root.join("var"))
        .and_then(|_| File::create(&log_path))
        .and_then(|file| file.try_clone().map(|copy| (file, copy)));
    let Ok((out, err)) = files else {
        println!("{label}: FAILED, cannot write {log}");
        return false;
    };
    println!("{label}: running {}", command.join(" "));
    let started = Instant::now();
    let status = Command::new(command[0])
        .args(&command[1..])
        .current_dir(root)
        .envs(environment.iter().map(|(name, value)| (name, value)))
        .stdout(Stdio::from(out))
        .stderr(Stdio::from(err))
        .status();
    let seconds = started.elapsed().as_secs();
    let status = match status {
        Ok(status) => status,
        Err(error) => {
            println!("{label}: FAILED, {}: {error}", command[0]);
            return false;
        }
    };
    let text = fs::read(&log_path)
        .map(|bytes| String::from_utf8_lossy(&bytes).into_owned())
        .unwrap_or_default();
    let summary = summary::summarise(&text);
    let empty = status.success() && runs_tests(command) && summary.ran == 0;
    let ok = status.success() && !empty;
    let outcome = if ok { "ok" } else { "FAILED" };
    let note = if empty { ", but no tests ran" } else { "" };
    println!(
        "{label}: {outcome} after {seconds}s, {}{note} ({log})",
        summary.text
    );
    for name in &summary.failed_tests {
        println!("      FAILED {name}");
    }
    // A CI run keeps no var/ directory to look in, so a failure shows its log.
    if !ok && env::var_os("CI").is_some() {
        println!("---- {label}: log ----\n{text}\n---- end of {label} log ----");
    }
    ok
}

/// The interpreter that runs the Python script, found on PATH by name.
const PYTHON: &str = "python";

/// Run the Python script with `program`. A program that cannot be started is
/// an error that names it: the script never runs, so it cannot say so itself.
fn python_status(
    program: &str,
    root: &Path,
    arguments: &[impl AsRef<OsStr>],
) -> Result<ExitStatus, String> {
    let script = root.join("xtask/src/surfaces/python/ebi_python.py");
    Command::new(program)
        .arg(script)
        .args(arguments)
        .current_dir(root)
        .status()
        .map_err(|error| format!("cannot run `{program}`: {error}. Is it installed and on PATH?"))
}

/// Run the Python script that owns the Python-only stages.
fn run_python(root: &Path, arguments: &[impl AsRef<OsStr>]) -> bool {
    match python_status(PYTHON, root, arguments) {
        Ok(status) => status.success(),
        Err(message) => {
            eprintln!("{message}");
            false
        }
    }
}

/// Put a group's files back as checked in. Files that already are stay
/// untouched, so cargo does not rebuild for nothing.
fn clear(root: &Path, group: Group) -> bool {
    generated_in(group).all(|file| {
        let path = root.join(file.path);
        if fs::read_to_string(&path).is_ok_and(|text| text == CLEARED) {
            return true;
        }
        let written = fs::write(&path, CLEARED);
        if let Err(error) = &written {
            println!("clear: FAILED, cannot write {}: {error}", file.path);
        }
        written.is_ok()
    })
}

fn clear_all(root: &Path) -> bool {
    GROUPS.iter().all(|&group| clear(root, group))
}

/// Clear a group's files, then generate them, as CI does.
fn generate_group(root: &Path, group: Group, environment: &[(OsString, OsString)]) -> bool {
    clear(root, group)
        && generated_in(group).all(|file| {
            let log = format!("var/{}.log", file.label);
            run_step(file.label, file.command, &log, root, environment)
        })
}

/// The generated files during a run: each group is generated at most once,
/// and cleared for the stages that do not need it.
struct Generation<'a> {
    root: &'a Path,
    environment: &'a [(OsString, OsString)],
    fresh: HashSet<Group>,
}

impl Generation<'_> {
    fn prepare(&mut self, needs: &[Group]) -> bool {
        GROUPS.iter().all(|&group| {
            if !needs.contains(&group) {
                self.fresh.remove(&group);
                clear(self.root, group)
            } else if self.fresh.contains(&group) {
                true
            } else {
                let ok = generate_group(self.root, group, self.environment);
                if ok {
                    self.fresh.insert(group);
                }
                ok
            }
        })
    }
}

/// A stage, or a single step of one.
#[derive(Clone, Copy)]
enum Selected {
    Stage(&'static Stage),
    Step(&'static Stage, &'static StepSpec),
}

impl Selected {
    fn named(name: &str) -> Option<Selected> {
        stage_named(name)
            .map(Selected::Stage)
            .or_else(|| step_named(name).map(|(s, step)| Selected::Step(s, step)))
    }

    fn stage(&self) -> &'static Stage {
        match self {
            Selected::Stage(stage) | Selected::Step(stage, _) => stage,
        }
    }
}

fn run_selected(selected: &Selected, root: &Path, environment: &[(OsString, OsString)]) -> bool {
    let steps: Vec<&StepSpec> = match selected {
        Selected::Step(_, step) => vec![*step],
        Selected::Stage(stage) => {
            if let Run::Python(command) = stage.run {
                return run_python(root, &[command]);
            }
            cargo_steps(stage).iter().collect()
        }
    };
    // Every step runs, so one failure does not hide the others.
    steps
        .iter()
        .map(|step| {
            let log = format!("var/test-{}.log", step.label);
            run_step(step.label, step.command, &log, root, environment)
        })
        .fold(true, |all, ok| all && ok)
}

fn test(root: &Path, selected: &[Selected], keep: bool) -> bool {
    let environment = tool_environment(root);
    let needs_environment = selected
        .iter()
        .any(|choice| choice.stage().needs.contains(&Group::Python));
    if needs_environment && environment.is_empty() {
        eprintln!(
            "The ebi-pm environment is missing; \
             run `cargo xtask python env rebuild` first."
        );
        return false;
    }
    let mut generation = Generation {
        root,
        environment: &environment,
        fresh: HashSet::new(),
    };
    let mut outcomes = vec![];
    for choice in selected {
        let ok =
            generation.prepare(choice.stage().needs) && run_selected(choice, root, &environment);
        outcomes.push(ok);
    }
    if !keep {
        outcomes.push(clear_all(root));
    }
    outcomes.iter().all(|ok| *ok)
}

fn generate(root: &Path, group: Group) -> bool {
    let ok = generate_group(root, group, &tool_environment(root));
    if ok {
        println!("generated; `cargo xtask clear` puts them back");
    }
    ok
}

fn main() -> ExitCode {
    let root = root();
    let ok = match Cli::parse().task {
        Task::Test { keep, selected } => test(&root, &selected, keep),
        Task::Generate { group } => generate(&root, group),
        Task::Clear => clear_all(&root),
        Task::Python { arguments } => run_python(&root, &arguments),
    };
    if ok {
        ExitCode::SUCCESS
    } else {
        ExitCode::FAILURE
    }
}

#[cfg(test)]
mod tests {
    use super::{python_status, Cli, Selected, Task};
    use crate::stages::{cargo_steps, Group, DEFAULT_STAGES, STAGES};
    use clap::{error::ErrorKind, CommandFactory, Parser};

    fn parse(line: &str) -> Result<Task, ErrorKind> {
        Cli::try_parse_from(line.split_whitespace())
            .map(|cli| cli.task)
            .map_err(|error| error.kind())
    }

    /// The names of the stages and steps that a `test` line selects, and `keep`.
    fn selection(line: &str) -> (Vec<&'static str>, bool) {
        let Ok(Task::Test { keep, selected }) = parse(line) else {
            panic!("`{line}` is not accepted as a test run");
        };
        let names = selected.iter().map(|choice| match choice {
            Selected::Stage(stage) => stage.name,
            Selected::Step(_, step) => step.label,
        });
        (names.collect(), keep)
    }

    /// Without a launchable `python`, `env rebuild` used to exit 1 and say
    /// nothing, so the next test run only reported a missing environment.
    #[test]
    fn a_python_that_cannot_be_started_is_named_in_the_error() {
        let root = std::env::current_dir().unwrap();
        let error = python_status("no-such-python-for-xtask", &root, &["test"])
            .expect_err("no such program can start");
        assert!(error.contains("no-such-python-for-xtask"), "{error}");
        assert!(error.contains("PATH"), "{error}");
    }

    #[test]
    fn the_command_line_is_well_formed() {
        Cli::command().debug_assert();
    }

    #[test]
    fn a_bare_test_runs_the_default_stages() {
        assert_eq!(selection("xtask test"), (DEFAULT_STAGES.to_vec(), false));
        let kept = selection("xtask test --keep");
        assert_eq!(kept, (DEFAULT_STAGES.to_vec(), true));
    }

    #[test]
    fn every_stage_and_step_can_be_named() {
        for stage in &STAGES {
            let steps = cargo_steps(stage).iter().map(|step| step.label);
            for name in steps.chain([stage.name]) {
                assert_eq!(selection(&format!("xtask test {name}")).0, [name]);
            }
        }
    }

    #[test]
    fn stages_run_in_the_order_given_with_keep_anywhere() {
        let expected = (vec!["python", "rust-exact"], true);
        assert_eq!(selection("xtask test python rust-exact --keep"), expected);
        assert_eq!(selection("xtask test --keep python rust-exact"), expected);
    }

    #[test]
    fn the_help_lists_every_stage() {
        let mut command = Cli::command();
        let test = command.find_subcommand_mut("test").unwrap();
        let help = test.render_long_help().to_string();
        for stage in &STAGES {
            assert!(help.contains(stage.description), "{}", stage.name);
        }
    }

    #[test]
    fn an_unknown_name_is_refused() {
        for line in ["xtask test nonsense", "xtask generate nonsense"] {
            assert_eq!(parse(line).err(), Some(ErrorKind::InvalidValue), "{line}");
        }
        let unknown = parse("xtask nonsense").err();
        assert_eq!(unknown, Some(ErrorKind::InvalidSubcommand));
    }

    #[test]
    fn each_group_can_be_generated() {
        for (name, expected) in [("tests", Group::Tests), ("python", Group::Python)] {
            let task = parse(&format!("xtask generate {name}"));
            assert!(matches!(task, Ok(Task::Generate { group }) if group == expected));
        }
    }

    #[test]
    fn everything_after_python_goes_to_the_script() {
        for rest in ["env rebuild", "--help", "env --help"] {
            let Ok(Task::Python { arguments }) = parse(&format!("xtask python {rest}")) else {
                panic!("`python {rest}` is not passed on");
            };
            assert_eq!(arguments.join(" "), rest);
        }
    }
}
