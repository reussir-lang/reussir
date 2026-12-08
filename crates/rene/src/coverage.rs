//! Source-based code coverage reports of executable targets (`rene
//! coverage`).
//!
//! The coverage build of the target runs with the arguments of the command.
//! A fuzz target also gets `-runs=0`, so it runs each input of its corpus
//! once. At exit, the LLVM profile runtime writes a raw profile.
//! `llvm-profdata` merges the raw profiles, and `llvm-cov` writes the report
//! from the merged profile and the coverage mapping of the executable.
//! Reussir symbols use the Rust v0 mangling, so `llvm-cxxfilt` demangles
//! the function names in the report.

use std::ffi::OsString;
use std::path::{Path, PathBuf};

use compio::process::Command;

use crate::Error;

/// The `llvm-cov` command that writes the report.
#[derive(Debug, Clone, Copy, PartialEq, Eq, palc::ValueEnum)]
pub enum LlvmCov {
    /// A coverage summary for each source file. The default.
    Report,
    /// Each source line with its execution count.
    Show,
    /// The coverage data as JSON.
    Export,
}

impl LlvmCov {
    fn as_str(self) -> &'static str {
        match self {
            LlvmCov::Report => "report",
            LlvmCov::Show => "show",
            LlvmCov::Export => "export",
        }
    }
}

/// The LLVM tools of a report.
pub struct Tools {
    pub profdata: PathBuf,
    pub cov: PathBuf,
    pub demangler: PathBuf,
}

impl Tools {
    /// Find each tool as rene finds `rrc`: the path in its `REUSSIR_`
    /// variable, else the tool name on `PATH`.
    pub fn find() -> Result<Self, Error> {
        Ok(Self {
            profdata: find("REUSSIR_LLVM_PROFDATA", "llvm-profdata")?,
            cov: find("REUSSIR_LLVM_COV", "llvm-cov")?,
            demangler: find("REUSSIR_LLVM_CXXFILT", "llvm-cxxfilt")?,
        })
    }
}

fn find(variable: &'static str, name: &str) -> Result<PathBuf, Error> {
    let program = std::env::var_os(variable).map_or_else(|| PathBuf::from(name), PathBuf::from);
    which::which(&program).map_err(|source| Error::ToolLookup {
        program,
        variable,
        source,
    })
}

/// The profile files of one report, beside the executable as its
/// token-reuse report is: `demo` has `demo.profraw/` and `demo.profdata`.
pub struct Profiles {
    /// The directory of the raw profiles of the last run.
    pub raw: PathBuf,
    /// The merged profile that `llvm-cov` reads.
    pub merged: PathBuf,
}

impl Profiles {
    pub fn new(executable: &Path) -> Self {
        let beside = |suffix: &str| {
            let mut name = executable.file_name().unwrap_or_default().to_os_string();
            name.push(suffix);
            executable.with_file_name(name)
        };
        Self {
            raw: beside(".profraw"),
            merged: beside(".profdata"),
        }
    }
}

/// The run of the executable that gives the profile.
pub struct Run<'a> {
    pub executable: &'a Path,
    /// The executable is a libFuzzer harness. It runs each input one time.
    pub fuzzer: bool,
    /// The arguments of the executable: the corpus of a fuzz target.
    pub args: &'a [OsString],
}

/// Run the executable, merge its raw profiles, and let `llvm-cov` write the
/// report to stdout. `llvm_cov_args` go to `llvm-cov` last.
pub async fn report(
    tools: &Tools,
    run: &Run<'_>,
    profiles: &Profiles,
    llvm_cov: LlvmCov,
    llvm_cov_args: &[OsString],
) -> Result<(), Error> {
    // Remove the raw profiles of an earlier run, so that the report shows
    // this run only.
    match std::fs::remove_dir_all(&profiles.raw) {
        Err(error) if error.kind() != std::io::ErrorKind::NotFound => {
            return Err(Error::file("remove", &profiles.raw, error));
        }
        _ => {}
    }
    std::fs::create_dir_all(&profiles.raw)
        .map_err(|source| Error::file("create", &profiles.raw, source))?;
    tracing::info!(executable = %run.executable.display(), "running the target");
    status(&mut run_command(run, profiles)).await?;
    status(&mut merge_command(tools, profiles)).await?;
    status(&mut report_command(
        tools,
        llvm_cov,
        run.executable,
        profiles,
        llvm_cov_args,
    ))
    .await
}

async fn status(command: &mut Command) -> Result<(), Error> {
    let program = Path::new(command.get_program()).to_owned();
    let status = command
        .status()
        .await
        .map_err(|source| Error::spawn(&program, source))?;
    if !status.success() {
        return Err(Error::ToolFailed { program, status });
    }
    Ok(())
}

fn run_command(run: &Run<'_>, profiles: &Profiles) -> Command {
    let mut command = Command::new(run.executable);
    // `%m` names the binary and `%p` the process, so each process writes
    // its own file.
    command.env("LLVM_PROFILE_FILE", profiles.raw.join("%m-%p.profraw"));
    if run.fuzzer {
        command.arg("-runs=0");
    }
    command.args(run.args);
    // Only the report goes to the stdout of rene.
    command
        .stdout(std::io::stderr())
        .expect("redirect stdout to stderr");
    command
}

fn merge_command(tools: &Tools, profiles: &Profiles) -> Command {
    let mut command = Command::new(&tools.profdata);
    command
        .args(["merge", "-sparse"])
        .arg(&profiles.raw)
        .arg("-o")
        .arg(&profiles.merged);
    command
}

fn report_command(
    tools: &Tools,
    llvm_cov: LlvmCov,
    executable: &Path,
    profiles: &Profiles,
    llvm_cov_args: &[OsString],
) -> Command {
    let mut command = Command::new(&tools.cov);
    command
        .arg(llvm_cov.as_str())
        .arg(executable)
        .arg("-instr-profile")
        .arg(&profiles.merged)
        .arg("-Xdemangler")
        .arg(&tools.demangler)
        .args(llvm_cov_args);
    command
}

#[cfg(test)]
mod tests {
    use super::*;

    fn tools() -> Tools {
        Tools {
            profdata: "/llvm/llvm-profdata".into(),
            cov: "/llvm/llvm-cov".into(),
            demangler: "/llvm/llvm-cxxfilt".into(),
        }
    }

    fn argv(command: &Command) -> Vec<&std::ffi::OsStr> {
        std::iter::once(command.get_program())
            .chain(command.get_args())
            .collect()
    }

    #[test]
    fn the_run_of_a_fuzz_target_executes_each_corpus_input_once() {
        let profiles = Profiles::new(Path::new("/b/fuzz/coverage/list"));
        let command = run_command(
            &Run {
                executable: Path::new("/b/fuzz/coverage/list"),
                fuzzer: true,
                args: &["seeds".into(), "crashes".into()],
            },
            &profiles,
        );
        assert_eq!(
            argv(&command),
            ["/b/fuzz/coverage/list", "-runs=0", "seeds", "crashes"]
        );
        let profile_file = profiles.raw.join("%m-%p.profraw");
        assert_eq!(
            command.get_envs().collect::<Vec<_>>(),
            [(
                std::ffi::OsStr::new("LLVM_PROFILE_FILE"),
                Some(profile_file.as_os_str())
            )]
        );
    }

    #[test]
    fn the_run_of_a_program_gets_only_its_arguments() {
        let profiles = Profiles::new(Path::new("/b/dev/coverage/tests"));
        let command = run_command(
            &Run {
                executable: Path::new("/b/dev/coverage/tests"),
                fuzzer: false,
                args: &["--match".into(), "list/len".into()],
            },
            &profiles,
        );
        assert_eq!(
            argv(&command),
            ["/b/dev/coverage/tests", "--match", "list/len"]
        );
    }

    #[test]
    fn the_merge_reads_the_raw_profiles_of_the_run() {
        let profiles = Profiles::new(Path::new("/b/fuzz/coverage/list"));
        let raw = Path::new("/b/fuzz/coverage").join("list.profraw");
        let merged = Path::new("/b/fuzz/coverage").join("list.profdata");
        assert_eq!(
            argv(&merge_command(&tools(), &profiles)),
            [
                std::ffi::OsStr::new("/llvm/llvm-profdata"),
                std::ffi::OsStr::new("merge"),
                std::ffi::OsStr::new("-sparse"),
                raw.as_os_str(),
                std::ffi::OsStr::new("-o"),
                merged.as_os_str(),
            ]
        );
    }

    #[test]
    fn the_report_demangles_and_ends_with_the_extra_arguments() {
        let profiles = Profiles::new(Path::new("/b/fuzz/coverage/list"));
        let merged = Path::new("/b/fuzz/coverage").join("list.profdata");
        for (llvm_cov, name) in [
            (LlvmCov::Report, "report"),
            (LlvmCov::Show, "show"),
            (LlvmCov::Export, "export"),
        ] {
            let command = report_command(
                &tools(),
                llvm_cov,
                Path::new("/b/fuzz/coverage/list"),
                &profiles,
                &["-format=lcov".into()],
            );
            assert_eq!(
                argv(&command),
                [
                    std::ffi::OsStr::new("/llvm/llvm-cov"),
                    std::ffi::OsStr::new(name),
                    std::ffi::OsStr::new("/b/fuzz/coverage/list"),
                    std::ffi::OsStr::new("-instr-profile"),
                    merged.as_os_str(),
                    std::ffi::OsStr::new("-Xdemangler"),
                    std::ffi::OsStr::new("/llvm/llvm-cxxfilt"),
                    std::ffi::OsStr::new("-format=lcov"),
                ]
            );
        }
    }
}
