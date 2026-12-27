//! End-to-end tests of the `rene` binary: build-directory locking, the clean
//! protocol, the source-graph table (`inspect`, and the three conditions that
//! rebuild it), and the runtime bake — driven through fake `rrc`/`cargo`/
//! `rustc` by default, with the real toolchain under `--ignored`.

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use rene::db::BuildDir;
use rene::tables;

fn demo_manifest() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join("demo-pkg")
        .join("rene.ncl")
}

/// A scratch package the test may mutate: a manifest plus a two-file source
/// graph (`src/lib.rr` declaring `mod math;`). Returns the manifest path.
/// (Unix-gated with its callers, the fake-toolchain tests; on Windows it
/// would be dead code under `-D warnings`.)
#[cfg(unix)]
fn package(dir: &Path, name: &str) -> PathBuf {
    let src = dir.join("src");
    std::fs::create_dir_all(&src).unwrap();
    std::fs::write(
        src.join("lib.rr"),
        "mod math;\npub fn entry(n: u64) -> u64 { math::add(n, 10) }\n",
    )
    .unwrap();
    std::fs::write(
        src.join("math.rr"),
        "pub fn add(a: u64, b: u64) -> u64 { a + b }\n",
    )
    .unwrap();
    write_manifest(dir, name, "0.1.0")
}

/// (Re)write the scratch package's manifest.
#[cfg(unix)]
fn write_manifest(dir: &Path, name: &str, version: &str) -> PathBuf {
    let path = dir.join("rene.ncl");
    std::fs::write(
        &path,
        format!("{{ package = {{ name = \"{name}\", version = \"{version}\" }} }}\n"),
    )
    .unwrap();
    path
}

fn rene(args: &[&str]) -> Command {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_rene"));
    cmd.args(args);
    cmd
}

fn run(cmd: &mut Command) -> Output {
    cmd.output().expect("failed to spawn rene")
}

fn stderr(out: &Output) -> String {
    String::from_utf8_lossy(&out.stderr).into_owned()
}

#[test]
fn build_fails_cleanly_without_a_manifest() {
    let tmp = tempfile::tempdir().unwrap();
    let out = run(rene(&["build"]).current_dir(tmp.path()));
    assert_eq!(out.status.code(), Some(1));
    assert!(
        stderr(&out).contains("rene.ncl"),
        "stderr: {}",
        stderr(&out)
    );
}

#[test]
fn build_help_distinguishes_products_from_the_machine_target() {
    let out = run(&mut rene(&["build", "--help"]));
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    let help = String::from_utf8(out.stdout).unwrap();
    assert!(help.contains("--bin <NAME>"), "{help}");
    assert!(help.contains("--lib <NAME>"), "{help}");
    assert!(help.contains("--target <TRIPLE>"), "{help}");
    assert!(help.contains("--token-reuse-remarks"), "{help}");
}

#[test]
fn build_waits_for_a_build_dir_held_by_another_instance() {
    use std::process::Stdio;

    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path().join("reussir-build");
    let held = BuildDir::open(&root).unwrap();
    // Once the waiter acquires the lock it will stop at this marker, before
    // touching the real toolchain. That makes the test about queueing alone.
    held.set_status(&[(tables::CLEANING_KEY, "true")]).unwrap();

    let mut child = rene(&["build", "--manifest-path"])
        .arg(demo_manifest())
        .arg("--build-dir")
        .arg(&root)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    std::thread::sleep(std::time::Duration::from_millis(100));
    assert!(child.try_wait().unwrap().is_none(), "build did not wait");

    drop(held);
    let out = child.wait_with_output().unwrap();
    assert_eq!(out.status.code(), Some(1));
    assert!(
        stderr(&out).contains("rene clean") && !stderr(&out).contains("in use"),
        "stderr: {}",
        stderr(&out)
    );
}

#[test]
fn build_refuses_a_build_dir_with_a_pending_clean() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path().join("reussir-build");
    // An interrupted clean: marker stamped, directory still there.
    let dir = BuildDir::open(&root).unwrap();
    dir.set_status(&[(tables::CLEANING_KEY, "true")]).unwrap();
    drop(dir);

    let out = run(rene(&["build", "--manifest-path"])
        .arg(demo_manifest())
        .arg("--build-dir")
        .arg(&root));
    assert_eq!(out.status.code(), Some(1));
    assert!(
        stderr(&out).contains("rene clean"),
        "stderr: {}",
        stderr(&out)
    );
}

#[test]
fn clean_is_a_noop_without_a_build_dir_and_removes_one_when_free() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path().join("reussir-build");

    let out = run(rene(&["clean", "--build-dir"]).arg(&root));
    assert!(out.status.success(), "stderr: {}", stderr(&out));

    let dir = BuildDir::open(&root).unwrap();
    dir.set_status(&[("some", "state")]).unwrap();
    drop(dir);
    std::fs::write(root.join("artifact"), b"x").unwrap();

    let out = run(rene(&["clean", "--build-dir"]).arg(&root));
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    assert!(!root.exists());
}

#[test]
fn clean_errors_out_when_the_db_is_in_use() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path().join("reussir-build");
    let _held = BuildDir::open(&root).unwrap();

    let out = run(rene(&["clean", "--build-dir"]).arg(&root));
    assert_eq!(out.status.code(), Some(1));
    assert!(stderr(&out).contains("in use"), "stderr: {}", stderr(&out));
    assert!(root.exists());
}

/// A fake toolchain: stand-in `rrc`, `cargo`, and `rustc` scripts that record
/// every invocation, so a test can assert exactly what a build re-ran.
#[cfg(unix)]
struct Fakes {
    /// The directory holding the scripts and their run logs.
    dir: PathBuf,
    rrc: PathBuf,
    cargo: PathBuf,
    rustc: PathBuf,
}

#[cfg(unix)]
impl Fakes {
    fn new(dir: &Path) -> Self {
        use std::os::unix::fs::PermissionsExt;

        let libdir = dir.join("fake-rust-libdir");
        std::fs::create_dir_all(&libdir).unwrap();

        let script = |name: &str, body: String| -> PathBuf {
            let path = dir.join(name);
            std::fs::write(&path, format!("#!/bin/sh\n{body}")).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            path
        };

        let rustc = script(
            "fake-rustc",
            format!(
                "case \"$1\" in\n\
                 --version) echo 'rustc 9.9.9 (fake)';;\n\
                 -vV) printf 'rustc 9.9.9 (fake)\\nhost: x86_64-unknown-fake\\n';;\n\
                 --print) echo '{}';;\n\
                 esac\n",
                libdir.display()
            ),
        );
        // Counts invocations, records the linker rene pinned through cargo's
        // target-specific environment (keyed by the fake host triple above),
        // fabricates the artifacts, and reports them the way
        // `--message-format=json` does. Runs with cwd = the unpacked source
        // dir.
        let cargo = script(
            "fake-cargo",
            "echo run >> \"$(dirname \"$0\")/cargo-runs\"\n\
             echo \"$*\" >> \"$(dirname \"$0\")/cargo-args\"\n\
             echo \"linker=$CARGO_TARGET_X86_64_UNKNOWN_FAKE_LINKER\" >> \"$(dirname \"$0\")/cargo-env\"\n\
             target=\"\"; prev=\"\"\n\
             for arg in \"$@\"; do\n\
               [ \"$prev\" = \"--target\" ] && target=\"$arg\"\n\
               prev=\"$arg\"\n\
             done\n\
             [ -n \"$target\" ] || exit 2\n\
             mkdir -p \"target/$target/release/deps\" target/release/deps\n\
             proc_macro=\"$PWD/target/release/deps/libnum_enum_derive-fake.so\"\n\
             rlib=\"$PWD/target/$target/release/deps/libreussir_rt-0000.rlib\"\n\
             staticlib=\"$PWD/target/$target/release/libreussir_rt.a\"\n\
             touch \"$proc_macro\" \"$rlib\" \"$staticlib\"\n\
             printf '{\"reason\":\"compiler-artifact\",\"target\":{\"name\":\"num_enum_derive\"},\"filenames\":[\"%s\"]}\\n' \"$proc_macro\"\n\
             printf '{\"reason\":\"compiler-artifact\",\"target\":{\"name\":\"reussir-rt\"},\"filenames\":[\"%s\",\"%s\"]}\\n' \"$rlib\" \"$staticlib\"\n"
                .to_owned(),
        );
        // Stands in for `rrc`. A `--scan-deps` invocation counts itself and
        // reports the package root's `.rr` files as the source graph, crate
        // root first — the same JSON shape rrc emits, so a file added to the
        // package shows up in the next scan. Anything else is a compile:
        // it logs the full argv (plus the REUSSIR_RUSTC rene handed it) and
        // fabricates the `-o` artifact. An executable is a copy of
        // `$FAKE_RRC_EXECUTABLE` when the test sets it.
        let rrc = script(
            "fake-rrc",
            r#"root=""; input=""; out=""; report=""; package=""; color=auto; prev=""; scan=no; emit=""
for arg in "$@"; do
  [ "$prev" = "--package-root" ] && root="$arg"
  [ "$prev" = "--emit" ] && emit="$arg"
  [ "$prev" = "--package-name" ] && package="$arg"
  [ "$prev" = "-o" ] && out="$arg"
  [ "$prev" = "--token-reuse-remarks" ] && report="$arg"
  [ "$prev" = "--color" ] && color="$arg"
  [ "$arg" = "--scan-deps" ] && scan=yes
  case "$arg" in *.rr) input="$arg";; esac
  prev="$arg"
done
if [ "$scan" = no ]; then
  # Concurrent compiles append to one log; the shell may emit a line in
  # more than one write(2), which interleaves under contention (seen on
  # macOS). mkdir is the portable atomic lock.
  log="$(dirname "$0")/rrc-compiles"
  until mkdir "$log.lock" 2>/dev/null; do sleep 0.001; done
  echo "$* rustc=$REUSSIR_RUSTC" >> "$log"
  rmdir "$log.lock"
  if [ "$FAKE_RRC_FRAGMENTED_DIAGNOSTIC" = yes ] && [ "$package" != core ]; then
    if [ "$color" = always ]; then
      sync="$(dirname "$0")/diagnostic-sync"
      id=$(basename "$out")
      mkdir -p "$sync"
      touch "$sync/ready.$id"
      while :; do
        set -- "$sync"/ready.*
        [ -e "$1" ] && [ "$#" -ge 2 ] && break
        sleep 0.01
      done
      printf '\033[' >&2
      touch "$sync/escape.$id"
      while :; do
        set -- "$sync"/escape.*
        [ -e "$1" ] && [ "$#" -ge 2 ] && break
        sleep 0.01
      done
      printf '31mDIAGNOSTIC\033[0m\n' >&2
    else
      printf 'DIAGNOSTIC\n' >&2
    fi
    exit 1
  fi
  if [ "$emit" = executable ] && [ -n "$FAKE_RRC_EXECUTABLE" ]; then
    cp "$FAKE_RRC_EXECUTABLE" "$out"
  else
    echo compiled > "$out"
  fi
  if [ -n "$report" ]; then
    mkdir -p "$(dirname "$report")"
    printf '{"schema":"reussir.token-reuse.v1","locations":[],"decisions":[]}\n' > "$report"
  fi
  exit 0
fi
log="$(dirname "$0")/rrc-runs"
until mkdir "$log.lock" 2>/dev/null; do sleep 0.001; done
echo run >> "$log"
rmdir "$log.lock"
if [ -n "$input" ]; then
  printf '{"package":"pkg","files":[{"path":"%s","module":["pkg"]}]}\n' "$input"
  exit 0
fi
printf '{"package":"pkg","files":[{"path":"%s","module":["pkg"]}' "$root/lib.rr"
for f in "$root"/*.rr; do
  case "$f" in */lib.rr) continue;; esac
  [ -f "$f" ] || continue
  base=$(basename "$f" .rr)
  printf ',{"path":"%s","module":["pkg","%s"]}' "$f" "$base"
done
printf ']}\n'
"#
            .to_owned(),
        );

        Fakes {
            dir: dir.to_owned(),
            rrc,
            cargo,
            rustc,
        }
    }

    /// How many times the named fake ran (`rrc`, `cargo`).
    fn runs(&self, tool: &str) -> usize {
        match std::fs::read_to_string(self.dir.join(format!("{tool}-runs"))) {
            Ok(log) => log.lines().count(),
            Err(_) => 0,
        }
    }

    /// The compile invocations the fake `rrc` served, one argv line each.
    fn compiles(&self) -> Vec<String> {
        match std::fs::read_to_string(self.dir.join("rrc-compiles")) {
            Ok(log) => log.lines().map(str::to_owned).collect(),
            Err(_) => Vec::new(),
        }
    }

    /// [`compiles`](Self::compiles) without the implicit `core` package's
    /// invocations — most expectations are about the packages a test
    /// declares, with core's two compiles (interface + archive) asserted
    /// where the injection itself is the subject.
    fn package_compiles(&self) -> Vec<String> {
        self.compiles()
            .into_iter()
            .filter(|l| !l.contains("--package-name core"))
            .collect()
    }

    /// The cargo bake invocations, one argv line each.
    fn cargo_invocations(&self) -> Vec<String> {
        match std::fs::read_to_string(self.dir.join("cargo-args")) {
            Ok(log) => log.lines().map(str::to_owned).collect(),
            Err(_) => Vec::new(),
        }
    }

    /// A `rene` invocation wired to the fake toolchain.
    fn rene(&self, args: &[&str], manifest: &Path, build_dir: &Path) -> Output {
        run(rene(args)
            .arg("--manifest-path")
            .arg(manifest)
            .arg("--build-dir")
            .arg(build_dir)
            .env("REUSSIR_RRC", &self.rrc)
            .env("RENE_CACHE_DIR", self.dir.join("cache"))
            .env("REUSSIR_CARGO", &self.cargo)
            .env("REUSSIR_RUSTC", &self.rustc))
    }
}

#[cfg(unix)]
#[test]
fn cache_config_overrides_application_defaults() {
    let tmp = tempfile::tempdir().unwrap();
    let manifest = package(&tmp.path().join("pkg"), "pkg");
    let fakes = Fakes::new(tmp.path());
    let config_dir = tmp.path().join("config");
    std::fs::create_dir(&config_dir).unwrap();
    let config = config_dir.join("config.ncl");
    let build = |directory: &str| {
        run(rene(&["build", "--manifest-path"])
            .arg(&manifest)
            .arg("--build-dir")
            .arg(tmp.path().join(directory))
            .env("REUSSIR_RRC", &fakes.rrc)
            .env("REUSSIR_CARGO", &fakes.cargo)
            .env("REUSSIR_RUSTC", &fakes.rustc)
            .env("RENE_CACHE_DIR", tmp.path().join("cache"))
            .env("RENE_CONFIG_DIR", &config_dir))
    };

    // A partial file inherits the other application defaults.
    std::fs::write(&config, "{ disk = { sqlite_cache_kib = 128 } }").unwrap();
    let out = build("valid");
    assert!(out.status.success(), "{}", stderr(&out));

    // Invalid settings must be reported rather than silently ignored.
    std::fs::write(&config, "{ disk = { sqlite_cache_kib = 0 } }").unwrap();
    let out = build("invalid");
    assert!(!out.status.success());
    assert!(
        stderr(&out).contains("disk.sqlite_cache_kib"),
        "{}",
        stderr(&out)
    );
}

/// `rene inspect --frozen`'s report, parsed.
#[cfg(unix)]
fn frozen_report(fakes: &Fakes, manifest: &Path, build_dir: &Path) -> serde_json::Value {
    let out = fakes.rene(&["inspect", "--frozen"], manifest, build_dir);
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    serde_json::from_slice(&out.stdout).expect("inspect --frozen prints JSON")
}

/// The full bake driven through the fake toolchain: cheap, and it pins the
/// toolchain-facing contract (JSON artifact messages in, libdir listing out,
/// status recorded, second build reuses the bake).
#[cfg(unix)]
#[test]
fn build_bakes_the_runtime_and_prints_the_libdirs() {
    let tmp_dir = tempfile::tempdir().unwrap();
    // Canonicalized: macOS tempdirs sit behind the `/var -> /private/var`
    // symlink, and the deps line rene prints comes from cargo's artifact
    // report, whose paths the fake cargo roots at the resolved `$PWD`.
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    let manifest = package(&tmp, "demo");
    let fakes = Fakes::new(&tmp);

    let out = fakes.rene(&["build"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));

    // Stdout is exactly the `--polyffi-libdir` directories: the detected
    // Rust lib, Cargo's host proc-macro deps, then its target deps.
    let stdout = String::from_utf8(out.stdout).unwrap();
    let lines: Vec<&str> = stdout.lines().collect();
    let target = "x86_64-unknown-fake";
    let artifacts = runtime_record(&root, target);
    let expected: Vec<String> = artifacts
        .libdirs()
        .map(|p| p.display().to_string())
        .collect();
    assert_eq!(lines, expected);
    assert!(artifacts.rlib.starts_with(tmp.join("cache/objects")));
    assert!(
        artifacts
            .rlib
            .ancestors()
            .find(|p| p.file_name().is_some_and(|n| n == "reussir-rt"))
            .unwrap()
            .join("Cargo.toml")
            .is_file()
    );
    assert!(!root.join(target).join("reussir-rt").exists());
    let dir = BuildDir::open(&root).unwrap();
    assert!(
        dir.status(&tables::rt_source_hash_key(target))
            .unwrap()
            .is_some()
    );
    assert!(
        dir.status(&tables::rt_artifacts_key(target, false))
            .unwrap()
            .is_some()
    );
    drop(dir);

    // A second build must reuse the bake: same output, no new cargo run.
    let out = fakes.rene(&["build"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    assert_eq!(String::from_utf8(out.stdout).unwrap(), stdout);
    assert_eq!(fakes.runs("cargo"), 1, "the second build re-ran cargo");
    assert!(fakes.cargo_invocations()[0].contains("--target x86_64-unknown-fake"));
    // Another project/build directory with the same target uses exactly the
    // same runtime without a second Cargo invocation.
    let other = tmp.join("other-build");
    let out = fakes.rene(&["build"], &manifest, &other);
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(String::from_utf8(out.stdout).unwrap(), stdout);
    assert_eq!(fakes.runs("cargo"), 1);
    assert_eq!(runtime_record(&other, target).rlib, artifacts.rlib);

    // A compiler at a different explicit path is a different toolchain
    // selection even when it reports the same version. Do not restore the
    // old cached path and hand that stale value to rrc.
    let alternate_rustc = tmp.join("alternate-rustc");
    std::fs::copy(&fakes.rustc, &alternate_rustc).unwrap();
    let with_alternate = || {
        run(rene(&["build", "--manifest-path"])
            .arg(&manifest)
            .arg("--build-dir")
            .arg(&root)
            .env("REUSSIR_RRC", &fakes.rrc)
            .env("REUSSIR_CARGO", &fakes.cargo)
            .env("RENE_CACHE_DIR", fakes.dir.join("cache"))
            .env("REUSSIR_RUSTC", &alternate_rustc))
    };
    let out = with_alternate();
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    assert_eq!(fakes.runs("cargo"), 2, "the rustc path did not rebake");
    let out = with_alternate();
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    assert_eq!(fakes.runs("cargo"), 2, "the new rustc path was not cached");
}

#[cfg(unix)]
fn runtime_record(build_dir: &Path, target: &str) -> rene::rt::RtArtifacts {
    let dir = BuildDir::open(build_dir).unwrap();
    serde_json::from_str(
        &dir.status(&tables::rt_artifacts_key(target, false))
            .unwrap()
            .unwrap(),
    )
    .unwrap()
}

/// The profile supplies a default target, the CLI overrides it, and the two
/// target-prefixed runtime bakes remain independently reusable.
#[cfg(unix)]
#[test]
fn build_resolves_the_target_and_keeps_each_runtime_bake() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    let manifest = package(&tmp, "demo");
    std::fs::write(
        &manifest,
        r#"
        {
          package = { name = "demo", version = "0.1.0" },
          targets.demo.kind = 'executable,
          profiles.dev.default_target_triple = "wasm32-unknown-unknown",
        }
        "#,
    )
    .unwrap();
    let fakes = Fakes::new(&tmp);

    let default = fakes.rene(&["build"], &manifest, &root);
    assert!(default.status.success(), "stderr: {}", stderr(&default));
    assert_eq!(
        String::from_utf8(default.stdout).unwrap().trim(),
        root.join("dev/demo.wasm").display().to_string()
    );

    let override_target = "aarch64-unknown-linux-gnu";
    let overridden = fakes.rene(&["build", "--target", override_target], &manifest, &root);
    assert!(
        overridden.status.success(),
        "stderr: {}",
        stderr(&overridden)
    );
    assert_eq!(
        String::from_utf8(overridden.stdout).unwrap().trim(),
        root.join("dev/demo").display().to_string()
    );

    for target in ["wasm32-unknown-unknown", override_target] {
        let artifacts = runtime_record(&root, target);
        assert!(artifacts.rlib.is_file());
        assert!(artifacts.rlib.starts_with(tmp.join("cache/objects")));
        let dir = BuildDir::open(&root).unwrap();
        assert!(
            dir.status(&tables::rt_artifacts_key(target, false))
                .unwrap()
                .is_some()
        );
    }
    assert_eq!(
        fakes.cargo_invocations(),
        [
            "build --release --locked --offline --target wasm32-unknown-unknown --no-default-features --message-format=json-render-diagnostics",
            "build --release --locked --offline --target aarch64-unknown-linux-gnu --message-format=json-render-diagnostics",
        ]
    );
    let compiles = fakes.package_compiles();
    assert_eq!(compiles.len(), 2, "{compiles:#?}");
    assert!(
        compiles[0].contains("--target-triple wasm32-unknown-unknown"),
        "{compiles:#?}"
    );
    assert!(
        compiles[1].contains("--target-triple aarch64-unknown-linux-gnu"),
        "{compiles:#?}"
    );

    let inspected = fakes.rene(
        &[
            "inspect",
            "--frozen",
            "--commands",
            "--target",
            override_target,
        ],
        &manifest,
        &root,
    );
    assert!(inspected.status.success(), "stderr: {}", stderr(&inspected));
    let report: serde_json::Value = serde_json::from_slice(&inspected.stdout).unwrap();
    assert_eq!(report["plan"]["target"], override_target);
    assert!(
        report["plan"]["env"]["REUSSIR_RUSTC"]
            .as_str()
            .unwrap()
            .contains("fake-rustc")
    );

    let default_again = fakes.rene(&["build"], &manifest, &root);
    assert!(
        default_again.status.success(),
        "stderr: {}",
        stderr(&default_again)
    );
    assert_eq!(fakes.runs("cargo"), 2, "the default target was rebaked");
    let compiles = fakes.package_compiles();
    assert_eq!(compiles.len(), 3, "{compiles:#?}");
    assert!(
        compiles[2].contains("--target-triple wasm32-unknown-unknown"),
        "{compiles:#?}"
    );
}

#[cfg(unix)]
#[test]
fn build_rejects_a_target_that_is_not_one_safe_triple_component() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    let manifest = package(&tmp, "demo");
    let fakes = Fakes::new(&tmp);

    let out = fakes.rene(&["build", "--target", "../escape"], &manifest, &root);
    assert_eq!(out.status.code(), Some(1));
    assert!(
        stderr(&out).contains("invalid target triple `../escape`"),
        "stderr: {}",
        stderr(&out)
    );
    assert_eq!(fakes.runs("cargo"), 0);
    assert!(!tmp.join("escape").exists());
}

/// The first build records the graph; a build that finds every recorded file
/// untouched must not invoke `rrc` at all.
#[cfg(unix)]
#[test]
fn build_is_a_no_op_when_no_source_changed() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    let manifest = package(&tmp, "demo");
    let fakes = Fakes::new(&tmp);

    let out = fakes.rene(&["build"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    assert_eq!(fakes.runs("rrc"), 1, "the first build must scan");

    for _ in 0..2 {
        // `-v`: the freshness narration lives at DEBUG now.
        let out = fakes.rene(&["-v", "build"], &manifest, &root);
        assert!(out.status.success(), "stderr: {}", stderr(&out));
        assert!(
            stderr(&out).contains("up to date"),
            "stderr: {}",
            stderr(&out)
        );
    }
    assert_eq!(
        fakes.runs("rrc"),
        1,
        "an unchanged package must not be re-scanned"
    );
    assert_eq!(
        frozen_report(&fakes, &manifest, &root)["state"],
        "up-to-date"
    );
}

/// Trigger 3: a modified file. The rebuild re-scans the *whole* graph rather
/// than refreshing that file's entry — the edit may have changed the graph.
#[cfg(unix)]
#[test]
fn build_rescans_the_whole_graph_when_a_source_changes() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    let manifest = package(&tmp, "demo");
    let fakes = Fakes::new(&tmp);

    assert!(
        fakes.rene(&["build"], &manifest, &root).status.success(),
        "the first build failed"
    );

    // Edit a file *and* declare a new module: exactly the case a per-file
    // mtime refresh would miss, because the graph itself grew.
    std::fs::write(
        tmp.join("src/lib.rr"),
        "mod math;\nmod extra;\npub fn entry(n: u64) -> u64 { math::add(n, 10) }\n",
    )
    .unwrap();
    std::fs::write(tmp.join("src/extra.rr"), "pub fn x() -> u64 { 7 }\n").unwrap();

    assert_eq!(
        frozen_report(&fakes, &manifest, &root)["state"],
        "file-changed"
    );

    let out = fakes.rene(&["build"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    assert_eq!(
        fakes.runs("rrc"),
        2,
        "the changed package must be re-scanned"
    );

    // The refreshed table is the new graph, `extra.rr` included (the record
    // is a set of files, reported in path order).
    let report = frozen_report(&fakes, &manifest, &root);
    assert_eq!(report["state"], "up-to-date");
    let files: Vec<&str> = report["files"]
        .as_array()
        .unwrap()
        .iter()
        .map(|f| f["path"].as_str().unwrap())
        .collect();
    assert_eq!(
        files,
        [
            tmp.join("src/extra.rr").display().to_string(),
            tmp.join("src/lib.rr").display().to_string(),
            tmp.join("src/math.rr").display().to_string(),
        ]
    );
    // …and the next build is a no-op again.
    assert!(fakes.rene(&["build"], &manifest, &root).status.success());
    assert_eq!(fakes.runs("rrc"), 2);
}

/// Trigger 3, the other half: a file that vanished from the graph must not
/// linger in the table and keep invalidating later builds.
#[cfg(unix)]
#[test]
fn a_removed_file_drops_out_of_the_refreshed_graph() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    let manifest = package(&tmp, "demo");
    let fakes = Fakes::new(&tmp);

    assert!(fakes.rene(&["build"], &manifest, &root).status.success());

    std::fs::remove_file(tmp.join("src/math.rr")).unwrap();
    std::fs::write(tmp.join("src/lib.rr"), "pub fn entry() -> u64 { 0 }\n").unwrap();
    assert_eq!(
        frozen_report(&fakes, &manifest, &root)["state"],
        "file-changed"
    );

    assert!(fakes.rene(&["build"], &manifest, &root).status.success());
    let report = frozen_report(&fakes, &manifest, &root);
    assert_eq!(report["state"], "up-to-date");
    assert_eq!(report["files"].as_array().unwrap().len(), 1);

    // The stale row is gone, so the build stays a no-op.
    assert!(fakes.rene(&["build"], &manifest, &root).status.success());
    assert_eq!(fakes.runs("rrc"), 2);
}

/// Trigger 2: the evaluated manifest changed. Nothing on disk moved, but the
/// configuration the graph was taken under did.
#[cfg(unix)]
#[test]
fn build_rescans_when_the_config_checksum_changes() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    let manifest = package(&tmp, "demo");
    let fakes = Fakes::new(&tmp);

    assert!(fakes.rene(&["build"], &manifest, &root).status.success());
    let before = frozen_report(&fakes, &manifest, &root);
    assert_eq!(before["state"], "up-to-date");

    write_manifest(&tmp, "demo", "0.2.0");
    let after = frozen_report(&fakes, &manifest, &root);
    assert_eq!(after["state"], "config-changed");
    assert_ne!(before["config_hash"], after["config_hash"]);

    assert!(fakes.rene(&["build"], &manifest, &root).status.success());
    assert_eq!(
        fakes.runs("rrc"),
        2,
        "a changed config must force a re-scan"
    );
    assert_eq!(
        frozen_report(&fakes, &manifest, &root)["state"],
        "up-to-date"
    );
}

/// `inspect` reports the graph as JSON: module paths, sizes, and the Blake3
/// digest of every file. Without `--frozen` it refreshes a stale record.
#[cfg(unix)]
#[test]
fn inspect_reports_the_recorded_graph() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    let manifest = package(&tmp, "demo");
    let fakes = Fakes::new(&tmp);

    // A plain `inspect` on an unrecorded package scans it — no runtime bake.
    let out = fakes.rene(&["inspect"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    assert_eq!(fakes.runs("rrc"), 1);
    assert_eq!(fakes.runs("cargo"), 0, "inspect must not bake the runtime");

    let report: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(report["package"], "demo");
    assert_eq!(report["state"], "up-to-date");
    assert_eq!(report["config_hash"].as_str().unwrap().len(), 64);

    let files = report["files"].as_array().unwrap();
    assert_eq!(files.len(), 2);
    assert_eq!(files[0]["module"], serde_json::json!(["pkg"]));
    assert_eq!(files[1]["module"], serde_json::json!(["pkg", "math"]));
    for file in files {
        let path = file["path"].as_str().unwrap();
        let contents = std::fs::read(path).unwrap();
        assert_eq!(file["size"].as_u64().unwrap(), contents.len() as u64);
        assert_eq!(
            file["hash"].as_str().unwrap(),
            blake3::hash(&contents).to_hex().to_string(),
            "recorded digest must be Blake3 of the contents of {path}"
        );
    }

    // A second `inspect` finds nothing to do.
    assert!(fakes.rene(&["inspect"], &manifest, &root).status.success());
    assert_eq!(fakes.runs("rrc"), 1);
}

/// `--frozen` is a pure query: it reports an unrecorded package as
/// uninitialized without running `rrc` or creating a build directory.
#[cfg(unix)]
#[test]
fn inspect_frozen_neither_scans_nor_creates_a_build_directory() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    let manifest = package(&tmp, "demo");
    let fakes = Fakes::new(&tmp);

    let report = frozen_report(&fakes, &manifest, &root);
    assert_eq!(report["state"], "uninitialized");
    assert_eq!(report["files"].as_array().unwrap().len(), 0);
    assert_eq!(fakes.runs("rrc"), 0);
    assert!(!root.exists(), "--frozen created `{}`", root.display());
}

/// (Re)write the scratch package's manifest with targets of every kind and a
/// `release` profile refining the built-in.
#[cfg(unix)]
fn write_targets_manifest(dir: &Path) -> PathBuf {
    let path = dir.join("rene.ncl");
    std::fs::write(
        &path,
        r#"
        {
          package = { name = "demo", version = "0.1.0" },
          targets = {
            demo = { kind = 'executable },
            shared = { kind = 'dynlib },
            archive = { kind = 'staticlib },
          },
          profiles = {
            release = { lto = "thin", codegen_units = 2, link_args = ["-lm"] },
          },
        }
        "#,
    )
    .unwrap();
    path
}

/// The whole flag surface, through the fakes: every declared target compiles
/// with the profile's knobs spelled as rrc flags, the link-only knobs go to
/// the linked kinds alone, artifacts land under `<build-dir>/<profile>/`,
/// and stdout lists them in declaration order.
#[cfg(unix)]
#[test]
fn build_compiles_the_declared_targets_with_the_profile_knobs() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    package(&tmp, "demo");
    let manifest = write_targets_manifest(&tmp);
    let fakes = Fakes::new(&tmp);

    let out = fakes.rene(&["build", "--profile", "release"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));

    // Stdout lists the artifacts in BTreeMap (declaration-name) order. The
    // fake rustc reports `x86_64-unknown-fake`, an ELF-like target regardless
    // of the platform running this test.
    let stdout = String::from_utf8(out.stdout).unwrap();
    let release = root.join("release");
    assert_eq!(
        stdout.lines().collect::<Vec<_>>(),
        [
            release.join("libarchive.a").display().to_string(),
            release.join("demo").display().to_string(),
            release.join("libshared.so").display().to_string(),
        ]
    );
    for line in stdout.lines() {
        assert!(Path::new(line).is_file(), "no artifact at {line}");
    }

    // The implicit core built once, ahead of everything: its interface and
    // archive, each with the reserved name lifted.
    let core: Vec<String> = fakes
        .compiles()
        .into_iter()
        .filter(|l| l.contains("--package-name core"))
        .collect();
    assert_eq!(core.len(), 2, "{core:#?}");
    assert!(core.iter().all(|l| l.contains("--builtin")), "{core:#?}");

    let compiles = fakes.package_compiles();
    assert_eq!(compiles.len(), 3, "{compiles:#?}");
    for line in &compiles {
        // The package, the profile's codegen knobs (the built-in's opt
        // refined by the manifest's lto/units), the PIC default, the baked
        // libdirs, and the toolchain rene pinned for the child.
        assert!(line.contains("--package-name demo"), "{line}");
        assert!(line.contains("-O aggressive"), "{line}");
        assert!(line.contains("--lto thin"), "{line}");
        assert!(line.contains("--codegen-units 2"), "{line}");
        assert!(line.contains("--relocation-mode pic"), "{line}");
        assert!(
            line.contains("--target-triple x86_64-unknown-fake"),
            "{line}"
        );
        assert!(line.contains("--polyffi-libdir"), "{line}");
        assert!(
            line.contains(&format!("rustc={}", fakes.rustc.display())),
            "{line}"
        );
    }
    let of_kind = |kind: &str| {
        compiles
            .iter()
            .find(|l| l.contains(&format!("--emit {kind}")))
            .unwrap_or_else(|| panic!("no {kind} compile in {compiles:#?}"))
    };
    // Link-only knobs reach the linked kinds and never the archive.
    assert!(of_kind("executable").contains("--link-arg=-lm"));
    assert!(of_kind("dynlib").contains("--link-arg=-lm"));
    assert!(!of_kind("staticlib").contains("--link-arg"));

    // A second build finds every product current: no new compiles, same
    // listing.
    let again = fakes.rene(&["build", "--profile", "release"], &manifest, &root);
    assert!(again.status.success(), "stderr: {}", stderr(&again));
    assert_eq!(String::from_utf8(again.stdout).unwrap(), stdout);
    assert_eq!(
        fakes.package_compiles().len(),
        3,
        "a fresh build re-compiled"
    );

    // A source edit re-fingerprints every product of the profile.
    std::fs::write(
        tmp.join("src/math.rr"),
        "pub fn add(a: u64, b: u64) -> u64 { b + a }\n",
    )
    .unwrap();
    let rebuilt = fakes.rene(&["build", "--profile", "release"], &manifest, &root);
    assert!(rebuilt.status.success(), "stderr: {}", stderr(&rebuilt));
    assert_eq!(fakes.package_compiles().len(), 6, "the edit must rebuild");
}

/// A coverage build compiles every archive and target with
/// `--instrument-coverage` into its own directory, and the normal build of
/// the same profile stays current.
#[cfg(unix)]
#[test]
fn build_keeps_coverage_products_apart_from_the_normal_build() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    package(&tmp, "demo");
    let manifest = write_targets_manifest(&tmp);
    let fakes = Fakes::new(&tmp);

    let normal = fakes.rene(&["build"], &manifest, &root);
    assert!(normal.status.success(), "stderr: {}", stderr(&normal));
    let normal_compiles = fakes.compiles().len();
    assert!(
        fakes
            .compiles()
            .iter()
            .all(|l| !l.contains("--instrument-coverage"))
    );

    let coverage = fakes.rene(&["build", "--instrument-coverage"], &manifest, &root);
    assert!(coverage.status.success(), "stderr: {}", stderr(&coverage));
    let dir = root.join("dev").join("coverage");
    assert_eq!(
        String::from_utf8(coverage.stdout)
            .unwrap()
            .lines()
            .collect::<Vec<_>>(),
        ["libarchive.a", "demo", "libshared.so"].map(|f| dir.join(f).display().to_string())
    );
    // The implicit core and the three targets compile again. An interface
    // has no code, so it does not get the flag.
    let compiles = fakes.compiles().split_off(normal_compiles);
    assert_eq!(compiles.len(), 5, "{compiles:#?}");
    for line in compiles.iter().filter(|l| !l.contains("--emit rri")) {
        assert!(line.contains("--instrument-coverage"), "{line}");
    }
    assert_eq!(fakes.runs("cargo"), 1, "coverage does not change the bake");

    let again = fakes.rene(&["build"], &manifest, &root);
    assert!(again.status.success(), "stderr: {}", stderr(&again));
    assert_eq!(again.stdout, normal.stdout);
    assert_eq!(fakes.compiles().len(), normal_compiles + 5);
}

/// A coverage build has the package of the manifest as its scope. The profile
/// fields give a different scope, and a build with no coverage gets none.
#[cfg(unix)]
#[test]
fn a_coverage_build_gives_the_scope_to_rrc() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    package(&tmp, "demo");
    let manifest = tmp.join("rene.ncl");
    std::fs::write(
        &manifest,
        r#"{
          package = { name = "demo", version = "0.1.0" },
          targets.demo = { kind = 'executable },
          profiles.scoped = {
            coverage_include = ["demo::math", "std"],
            coverage_exclude = ["demo::math::add"],
          },
        }"#,
    )
    .unwrap();
    let fakes = Fakes::new(&tmp);
    // The compiles of one build that have code.
    let compiles = |args: &[&str]| -> Vec<String> {
        let before = fakes.compiles().len();
        let out = fakes.rene(args, &manifest, &root);
        assert!(out.status.success(), "stderr: {}", stderr(&out));
        let compiles: Vec<_> = fakes
            .compiles()
            .split_off(before)
            .into_iter()
            .filter(|l| !l.contains("--emit rri"))
            .collect();
        assert!(!compiles.is_empty());
        compiles
    };

    for line in compiles(&["build", "--instrument-coverage"]) {
        assert!(line.contains("--coverage-include demo "), "{line}");
        assert!(!line.contains("--coverage-exclude"), "{line}");
    }
    let scoped = "--coverage-include demo::math --coverage-include std \
                  --coverage-exclude demo::math::add ";
    for line in compiles(&["build", "--profile", "scoped", "--instrument-coverage"]) {
        assert!(line.contains(scoped), "{line}");
        assert!(!line.contains("--coverage-include demo "), "{line}");
    }
    for line in compiles(&["build", "--profile", "scoped"]) {
        assert!(!line.contains("--coverage-"), "{line}");
    }
}

/// A `rene coverage` run of the target `demo`, with fakes for the executable
/// and the LLVM tools. Each fake logs its arguments.
#[cfg(unix)]
struct CoverageRun {
    tmp: tempfile::TempDir,
    out: std::process::Output,
    compiles: Vec<String>,
}

#[cfg(unix)]
impl CoverageRun {
    /// Runs `rene coverage demo <args>` in a package whose target `demo` has
    /// the fields `target`.
    fn new(target: &str, args: &[&str]) -> Self {
        use std::os::unix::fs::PermissionsExt;

        let tmp_dir = tempfile::tempdir().unwrap();
        let tmp = tmp_dir.path().canonicalize().unwrap();
        package(&tmp, "demo");
        let manifest = tmp.join("rene.ncl");
        std::fs::write(
            &manifest,
            format!(
                r#"{{
                  package = {{ name = "demo", version = "0.1.0" }},
                  targets.demo = {{ {target} }},
                }}"#
            ),
        )
        .unwrap();
        let fakes = Fakes::new(&tmp);
        let fake = |name: &str, body: &str| -> PathBuf {
            let path = tmp.join(name);
            let log = tmp.join(format!("{name}.log"));
            let script = format!("#!/bin/sh\necho \"$*\" > '{}'\n{body}", log.display());
            std::fs::write(&path, script).unwrap();
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
            path
        };
        let executable = fake(
            "target",
            "echo \"$LLVM_PROFILE_FILE\" > \"$LLVM_PROFILE_FILE\"\necho TARGET OUTPUT",
        );
        let out = run(rene(&["coverage", "--manifest-path"])
            .arg(&manifest)
            .arg("--build-dir")
            .arg(tmp.join("reussir-build"))
            .arg("demo")
            .args(args)
            .env("REUSSIR_RRC", &fakes.rrc)
            .env("RENE_CACHE_DIR", tmp.join("cache"))
            .env("REUSSIR_CARGO", &fakes.cargo)
            .env("REUSSIR_RUSTC", &fakes.rustc)
            .env("FAKE_RRC_EXECUTABLE", &executable)
            .env("REUSSIR_LLVM_PROFDATA", fake("llvm-profdata", ""))
            .env("REUSSIR_LLVM_COV", fake("llvm-cov", "echo REPORT"))
            .env("REUSSIR_LLVM_CXXFILT", fake("llvm-cxxfilt", "")));
        assert!(out.status.success(), "stderr: {}", stderr(&out));
        Self {
            compiles: fakes.package_compiles(),
            tmp: tmp_dir,
            out,
        }
    }

    fn path(&self, name: &str) -> PathBuf {
        self.tmp.path().canonicalize().unwrap().join(name)
    }

    /// The arguments that the fake `name` got.
    fn log(&self, name: &str) -> String {
        std::fs::read_to_string(self.path(&format!("{name}.log"))).unwrap()
    }
}

/// `rene coverage` builds the fuzz target with coverage, runs it over the
/// corpus, merges the raw profiles, and prints only the `llvm-cov` report on
/// stdout.
#[cfg(unix)]
#[test]
fn coverage_runs_the_coverage_build_and_reports_with_llvm_cov() {
    let run = CoverageRun::new(
        "kind = 'executable, fuzzer = true",
        &["corpus", "--llvm-cov", "show", "--", "-format=text"],
    );
    assert_eq!(String::from_utf8_lossy(&run.out.stdout), "REPORT\n");
    assert!(
        stderr(&run.out).contains("TARGET OUTPUT"),
        "{}",
        stderr(&run.out)
    );
    // Only the selected target compiles, and it compiles with coverage.
    assert_eq!(run.compiles.len(), 1, "{:#?}", run.compiles);
    assert!(
        run.compiles[0].contains("--emit executable")
            && run.compiles[0].contains("--instrument-coverage"),
        "{:#?}",
        run.compiles
    );

    let dir = run.path("reussir-build").join("dev").join("coverage");
    let raw = dir.join("demo.profraw");
    let profile_file = raw.join("%m-%p.profraw");
    assert_eq!(
        std::fs::read_to_string(&profile_file).unwrap(),
        format!("{}\n", profile_file.display())
    );
    assert_eq!(run.log("target"), "-runs=0 corpus\n");
    let merged = dir.join("demo.profdata");
    assert_eq!(
        run.log("llvm-profdata"),
        format!("merge -sparse {} -o {}\n", raw.display(), merged.display())
    );
    assert_eq!(
        run.log("llvm-cov"),
        format!(
            "show {} -instr-profile {} -Xdemangler {} -format=text\n",
            dir.join("demo").display(),
            merged.display(),
            run.path("llvm-cxxfilt").display()
        )
    );
}

/// A target that is not a fuzz target runs with its own arguments only.
#[cfg(unix)]
#[test]
fn coverage_runs_a_program_with_its_arguments() {
    let run = CoverageRun::new(
        "kind = 'executable",
        &["--run-arg=--match", "list/len", "--run-arg", "--list"],
    );
    assert_eq!(String::from_utf8_lossy(&run.out.stdout), "REPORT\n");
    assert_eq!(run.log("target"), "--match --list list/len\n");
}

/// Target paths give independent executables in one package their own crate
/// roots; both the source scan and the compile plan use those files directly.
#[cfg(unix)]
#[test]
fn build_compiles_explicit_target_paths() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    std::fs::create_dir_all(tmp.join("src")).unwrap();
    for name in ["one", "two"] {
        std::fs::write(
            tmp.join("src").join(format!("{name}.rr")),
            "#[main]\npub fn entry() {}\n",
        )
        .unwrap();
    }
    let manifest = tmp.join("rene.ncl");
    std::fs::write(
        &manifest,
        r#"{
          package = { name = "multi", version = "0.1.0" },
          targets = {
            one = { kind = 'executable, path = "src/one.rr" },
            two = { kind = 'executable, path = "src/two.rr" },
          },
        }
        "#,
    )
    .unwrap();
    let fakes = Fakes::new(&tmp);

    let out = fakes.rene(&["build"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));

    let compiles = fakes.package_compiles();
    assert_eq!(compiles.len(), 2, "{compiles:#?}");
    for name in ["one", "two"] {
        let path = tmp.join("src").join(format!("{name}.rr"));
        assert!(
            compiles
                .iter()
                .any(|line| line.contains(&path.display().to_string())),
            "no compile rooted at {}: {compiles:#?}",
            path.display()
        );
    }
    assert!(
        compiles.iter().all(|line| !line.contains("--package-root")),
        "{compiles:#?}"
    );

    let dir = BuildDir::open(&root).unwrap();
    let sources = dir.sources().unwrap();
    assert_eq!(sources.len(), 2, "{sources:#?}");
    drop(dir);

    let again = fakes.rene(&["build"], &manifest, &root);
    assert!(again.status.success(), "stderr: {}", stderr(&again));
    assert_eq!(fakes.package_compiles().len(), 2, "fresh targets rebuilt");
}

/// `--linker` pins one linker end to end: cargo's target-specific
/// environment for the runtime bake, and `rrc --linker` for the driver-level
/// links — the Windows story, where rustc's own discovery under a vcvars
/// shell resolves coreutils' `link` instead of MSVC's.
#[cfg(unix)]
#[test]
fn build_pins_the_linker_through_the_bake_and_the_compiles() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    package(&tmp, "demo");
    let manifest = write_targets_manifest(&tmp);
    let fakes = Fakes::new(&tmp);
    // Any existing file serves as "the linker" — nothing executes it here.
    let linker = fakes.rustc.display().to_string();

    let out = fakes.rene(&["build", "--linker", &linker], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));

    // The bake saw it through CARGO_TARGET_<TARGET>_LINKER…
    let cargo_env = std::fs::read_to_string(tmp.join("cargo-env")).unwrap();
    assert_eq!(cargo_env.trim(), format!("linker={linker}"));

    // …and every linked compile got `--linker`; the archive did not.
    let compiles = fakes.package_compiles();
    assert_eq!(compiles.len(), 3, "{compiles:#?}");
    for line in &compiles {
        let linked = !line.contains("--emit staticlib");
        assert_eq!(
            line.contains(&format!("--linker {linker}")),
            linked,
            "{line}"
        );
    }
}

/// `--bin` and `--lib` narrow the build by target kind; unknown names,
/// kind mismatches, and unknown profiles are refused with their names.
#[cfg(unix)]
#[test]
fn build_selects_bins_and_libs_and_refuses_invalid_names() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    package(&tmp, "demo");
    let manifest = write_targets_manifest(&tmp);
    let fakes = Fakes::new(&tmp);

    let out = fakes.rene(&["build", "--bin", "demo"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    let stdout = String::from_utf8(out.stdout).unwrap();
    assert_eq!(
        stdout.lines().collect::<Vec<_>>(),
        [root.join("dev").join("demo").display().to_string()]
    );
    let compiles = fakes.package_compiles();
    assert_eq!(compiles.len(), 1, "{compiles:#?}");
    // The dev built-in: unoptimized, debug info on.
    assert!(compiles[0].contains("-O none"), "{}", compiles[0]);
    assert!(compiles[0].contains("-g"), "{}", compiles[0]);

    let out = fakes.rene(
        &["build", "--lib", "shared", "--lib", "archive"],
        &manifest,
        &root,
    );
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    let stdout = String::from_utf8(out.stdout).unwrap();
    assert_eq!(
        stdout.lines().collect::<Vec<_>>(),
        [
            root.join("dev/libshared.so").display().to_string(),
            root.join("dev").join("libarchive.a").display().to_string(),
        ]
    );
    assert_eq!(fakes.package_compiles().len(), 3);

    let out = fakes.rene(&["build", "--bin", "bogus"], &manifest, &root);
    assert_eq!(out.status.code(), Some(1));
    assert!(
        stderr(&out).contains("no binary target named `bogus`"),
        "stderr: {}",
        stderr(&out)
    );

    let out = fakes.rene(&["build", "--lib", "bogus"], &manifest, &root);
    assert_eq!(out.status.code(), Some(1));
    assert!(
        stderr(&out).contains("no library target named `bogus`"),
        "stderr: {}",
        stderr(&out)
    );

    let out = fakes.rene(&["build", "--bin", "shared"], &manifest, &root);
    assert_eq!(out.status.code(), Some(1));
    assert!(
        stderr(&out).contains("select it with `--lib shared`"),
        "stderr: {}",
        stderr(&out)
    );

    let out = fakes.rene(&["build", "--lib", "demo"], &manifest, &root);
    assert_eq!(out.status.code(), Some(1));
    assert!(
        stderr(&out).contains("select it with `--bin demo`"),
        "stderr: {}",
        stderr(&out)
    );

    let out = fakes.rene(&["build", "--profile", "bogus"], &manifest, &root);
    assert_eq!(out.status.code(), Some(1));
    assert!(
        stderr(&out).contains("no profile named `bogus`"),
        "stderr: {}",
        stderr(&out)
    );
}

/// A package without a source root is a configuration error, named as such.
#[cfg(unix)]
#[test]
fn build_reports_a_package_without_sources() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    let manifest = write_manifest(&tmp, "empty", "0.1.0");
    let fakes = Fakes::new(&tmp);

    let out = fakes.rene(&["build"], &manifest, &root);
    assert_eq!(out.status.code(), Some(1));
    assert!(
        stderr(&out).contains("src") && stderr(&out).contains("lib.rr"),
        "stderr: {}",
        stderr(&out)
    );
}

/// `-j`/`--jobs` caps the compile-process pool. `-j 1` serializes the pool
/// entirely; the build must still produce every artifact.
#[cfg(unix)]
#[test]
fn build_honors_a_single_job_cap() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    package(&tmp, "demo");
    let manifest = write_targets_manifest(&tmp);
    let fakes = Fakes::new(&tmp);

    let out = fakes.rene(&["build", "--jobs", "1"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));

    let stdout = String::from_utf8(out.stdout).unwrap();
    assert_eq!(stdout.lines().count(), 3, "stdout: {stdout}");
    for line in stdout.lines() {
        assert!(Path::new(line).is_file(), "no artifact at {line}");
    }
    assert_eq!(fakes.package_compiles().len(), 3);
}

/// Parallel rrc jobs write into private pipes. Even deliberately fragmented
/// ANSI sequences are replayed as whole diagnostic blocks, with rene's color
/// policy forwarded through the pipe.
#[cfg(unix)]
#[test]
fn build_keeps_parallel_colored_diagnostics_intact() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");
    package(&tmp, "demo");
    let manifest = tmp.join("rene.ncl");
    std::fs::write(
        &manifest,
        "{ package = { name = \"demo\", version = \"0.1.0\" },\n\
         \x20 targets.shared = { kind = 'dynlib },\n\
         \x20 targets.archive = { kind = 'staticlib } }\n",
    )
    .unwrap();
    let fakes = Fakes::new(&tmp);

    let out = run(rene(&["--color", "always", "build", "--jobs", "2"])
        .arg("--manifest-path")
        .arg(&manifest)
        .arg("--build-dir")
        .arg(&root)
        .env("REUSSIR_RRC", &fakes.rrc)
        .env("REUSSIR_CARGO", &fakes.cargo)
        .env("RENE_CACHE_DIR", fakes.dir.join("cache"))
        .env("REUSSIR_RUSTC", &fakes.rustc)
        .env("FAKE_RRC_FRAGMENTED_DIAGNOSTIC", "yes"));
    assert_eq!(out.status.code(), Some(1), "stderr: {}", stderr(&out));

    let colored_stderr = stderr(&out);
    let block = "\x1b[31mDIAGNOSTIC\x1b[0m\n";
    assert_eq!(
        colored_stderr.match_indices(block).count(),
        2,
        "parallel diagnostics were corrupted:\n{colored_stderr:?}"
    );
    assert!(
        !colored_stderr.contains("\x1b[\x1b["),
        "ANSI prefixes interleaved:\n{colored_stderr:?}"
    );

    // The default resolves against rene's stderr, not the child's pipe. The
    // test harness captures stderr, so the same failed build must be plain.
    let plain = run(rene(&["build", "--jobs", "2"])
        .arg("--manifest-path")
        .arg(&manifest)
        .arg("--build-dir")
        .arg(&root)
        .env("REUSSIR_RRC", &fakes.rrc)
        .env("REUSSIR_CARGO", &fakes.cargo)
        .env("RENE_CACHE_DIR", fakes.dir.join("cache"))
        .env("REUSSIR_RUSTC", &fakes.rustc)
        .env("FAKE_RRC_FRAGMENTED_DIAGNOSTIC", "yes"));
    assert_eq!(plain.status.code(), Some(1), "stderr: {}", stderr(&plain));
    assert!(
        !plain.stderr.contains(&b'\x1b'),
        "auto color polluted redirected stderr: {:?}",
        plain.stderr
    );
    assert_eq!(stderr(&plain).match_indices("DIAGNOSTIC\n").count(), 2);
}

/// The pool needs at least one process: `-j 0` is a usage error (exit 2),
/// reported by the parser before any build state is touched.
#[test]
fn build_rejects_a_zero_jobs_cap() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");

    let out = run(rene(&["build", "-j", "0"])
        .arg("--manifest-path")
        .arg(tmp.join("rene.ncl"))
        .arg("--build-dir")
        .arg(&root));
    assert_eq!(out.status.code(), Some(2), "stderr: {}", stderr(&out));
    assert!(stderr(&out).contains("--jobs"), "stderr: {}", stderr(&out));
    assert!(!root.exists(), "usage error must not create the build dir");
}

/// The real thing: bake `reussir-rt` with the host toolchain. Slow (a full
/// release build of the runtime), hence ignored by default. A clean Cargo home
/// and compiler cache ensure the vendored bundle supplies the offline bake:
/// `cargo test -p rene -- --ignored`.
///
/// The source scan still runs through the fake `rrc`: this test is about the
/// runtime bake, and a real `rrc` needs the whole LLVM/MLIR build.
#[cfg(unix)]
#[test]
#[ignore = "builds reussir-rt with the host cargo (slow, needs a C toolchain)"]
fn build_bakes_the_runtime_with_the_host_toolchain() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path().join("reussir-build");
    let fakes = Fakes::new(tmp.path());

    let out = run(rene(&["build", "--manifest-path"])
        .arg(demo_manifest())
        .arg("--build-dir")
        .arg(&root)
        .env("CARGO_HOME", tmp.path().join("empty-cargo-home"))
        .env("CARGO_NET_OFFLINE", "true")
        .env("RENE_CACHE_DIR", tmp.path().join("cache"))
        .env("REUSSIR_RRC", &fakes.rrc));
    assert!(out.status.success(), "stderr: {}", stderr(&out));

    let stdout = String::from_utf8(out.stdout).unwrap();
    let libdirs: Vec<PathBuf> = stdout.lines().map(PathBuf::from).collect();
    assert_eq!(libdirs.len(), 3, "stdout: {stdout}");
    // The detected rust libdir holds the standard library…
    assert!(libdirs[0].is_dir());
    // …while explicit `--target` keeps host proc macros and target libraries
    // in separate Cargo deps directories. One holds the runtime rlib polyffi
    // links against; ordering varies with the target triple's spelling.
    assert!(libdirs[1..].iter().all(|dir| dir.is_dir()));
    assert!(
        libdirs[1..].iter().any(|dir| {
            std::fs::read_dir(dir)
                .unwrap()
                .filter_map(Result::ok)
                .any(|entry| {
                    entry
                        .file_name()
                        .to_string_lossy()
                        .starts_with("libreussir_rt")
                })
        }),
        "no libreussir_rt in {:#?}",
        &libdirs[1..]
    );
}

/// The cross-package pipeline under the fake toolchain: the dependency's
/// interface and archive compile before the root's targets, the root sees
/// the cone (`--extern`/`--extern-src`) and links the archive
/// (`--link-lib`), records make the second build a no-op, and a touched
/// dependency source rebuilds it.
#[cfg(unix)]
#[test]
fn build_runs_the_dependency_pipeline() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    let root = tmp.join("reussir-build");

    // The root package, depending on `util` by path.
    std::fs::create_dir_all(tmp.join("src")).unwrap();
    std::fs::write(
        tmp.join("src/lib.rr"),
        "pub fn entry(n: u64) -> u64 { n }\n",
    )
    .unwrap();
    let manifest = tmp.join("rene.ncl");
    std::fs::write(
        &manifest,
        "{ package = { name = \"app\", version = \"0.1.0\" },\n\
         \x20 dependencies.util = { path = \"vendor/util\", version = \"^1.0\" },\n\
         \x20 targets.demo = { kind = 'executable } }\n",
    )
    .unwrap();
    let util = tmp.join("vendor/util");
    std::fs::create_dir_all(util.join("src")).unwrap();
    std::fs::write(
        util.join("src/lib.rr"),
        "pub fn twice(n: u64) -> u64 { n + n }\n",
    )
    .unwrap();
    std::fs::write(
        util.join("rene.ncl"),
        "{ package = { name = \"util\", version = \"1.2.0\" } }\n",
    )
    .unwrap();

    let fakes = Fakes::new(&tmp);
    let out = fakes.rene(&["build"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));

    let compiles = fakes.package_compiles();
    // Dependency interface, dependency archive, root target — in order.
    assert_eq!(compiles.len(), 3, "{compiles:#?}");
    assert!(compiles[0].contains("--package-name util"), "{compiles:#?}");
    assert!(compiles[0].contains("--emit rri"), "{compiles:#?}");
    assert!(compiles[1].contains("--package-name util"), "{compiles:#?}");
    assert!(compiles[1].contains("--emit staticlib"), "{compiles:#?}");
    assert!(compiles[2].contains("--package-name app"), "{compiles:#?}");
    assert!(compiles[2].contains("--emit executable"), "{compiles:#?}");
    // The root sees the dependency's interface and sources, and links its
    // archive.
    let deps_dir = root.join("dev").join("deps");
    assert!(
        compiles[2].contains(&format!(
            "--extern util={}",
            deps_dir.join("util.rri").display()
        )),
        "{compiles:#?}"
    );
    assert!(
        compiles[2].contains(&format!("--extern-src util={}", util.join("src").display())),
        "{compiles:#?}"
    );
    assert!(
        compiles[2].contains(&format!(
            "--link-lib {}",
            deps_dir.join("libutil.a").display()
        )),
        "{compiles:#?}"
    );
    // The dependency's compiles never see link flags or their own extern
    // (the implicit `core` is the one interface every compile gets).
    assert!(!compiles[0].contains("--link-lib"), "{compiles:#?}");
    assert!(!compiles[1].contains("--extern util"), "{compiles:#?}");

    // Everything is recorded: the second build compiles nothing.
    let out = fakes.rene(&["build"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    assert_eq!(
        fakes.package_compiles().len(),
        3,
        "stderr: {}\n{:#?}",
        stderr(&out),
        fakes.package_compiles()
    );

    // A touched dependency source re-runs its two compiles. The root's
    // target does NOT re-run: the fake fabricates byte-identical artifacts,
    // and the root's fingerprint hashes upstream *content* — the early
    // cutoff, demonstrated. (With a real compiler the archive's bytes would
    // change and the root would relink.)
    std::fs::write(
        util.join("src/lib.rr"),
        "pub fn twice(n: u64) -> u64 { n * 2 }\n",
    )
    .unwrap();
    let out = fakes.rene(&["build"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    let after = fakes.package_compiles();
    assert_eq!(after.len(), 5, "{after:#?}");
    assert!(after[3].contains("--emit rri"), "{after:#?}");
    assert!(after[4].contains("--emit staticlib"), "{after:#?}");
    assert!(
        after[3..]
            .iter()
            .all(|line| !line.contains("--package-name app")),
        "the root re-ran despite identical upstream bytes: {after:#?}"
    );

    // Reports are side outputs of artifact-producing compiles, never the interface
    // compile. Enabling them after a normal build refreshes each affected
    // record exactly once and uses collision-free paths beside the products.
    let out = fakes.rene(&["build", "--token-reuse-remarks"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    let with_remarks = fakes.package_compiles();
    assert_eq!(with_remarks.len(), 8, "{with_remarks:#?}");
    assert!(
        !with_remarks[5].contains("--token-reuse-remarks"),
        "interface unexpectedly requested remarks: {with_remarks:#?}"
    );
    let dep_report = deps_dir.join("libutil.a.token-reuse.json");
    let root_report = root.join("dev/demo.token-reuse.json");
    assert!(
        with_remarks[6].contains(&format!("--token-reuse-remarks {}", dep_report.display())),
        "{with_remarks:#?}"
    );
    assert!(
        with_remarks[7].contains(&format!("--token-reuse-remarks {}", root_report.display())),
        "{with_remarks:#?}"
    );
    assert!(dep_report.is_file() && root_report.is_file());

    let out = fakes.rene(&["build", "--token-reuse-remarks"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    assert_eq!(fakes.package_compiles().len(), 8, "fresh reports rebuilt");

    // Deleting one tracked sidecar recompiles only its own product.
    std::fs::remove_file(&root_report).unwrap();
    let out = fakes.rene(&["build", "--token-reuse-remarks"], &manifest, &root);
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    let repaired = fakes.package_compiles();
    assert_eq!(repaired.len(), 9, "{repaired:#?}");
    assert!(repaired[8].contains("--package-name app"), "{repaired:#?}");

    // Another `rrc` compiles the dependency and the root again, one time. The
    // sources and the artifacts of the dependency are the same as before.
    let mut script = std::fs::read(&fakes.rrc).unwrap();
    script.extend_from_slice(b"# another build\n");
    std::fs::write(&fakes.rrc, script).unwrap();
    for _ in 0..2 {
        let out = fakes.rene(&["build"], &manifest, &root);
        assert!(out.status.success(), "stderr: {}", stderr(&out));
        let recompiled = fakes.package_compiles();
        assert_eq!(recompiled.len(), 12, "{recompiled:#?}");
        assert!(recompiled[9].contains("--emit rri"), "{recompiled:#?}");
        assert!(
            recompiled[10].contains("--emit staticlib"),
            "{recompiled:#?}"
        );
        assert!(
            recompiled[11].contains("--package-name app"),
            "{recompiled:#?}"
        );
    }
}

/// `rene new` end to end: the flags land in the scaffold, the manifest the
/// binary writes really evaluates, and stdout stays silent (it is reserved
/// for machine-readable listings).
#[test]
fn new_scaffolds_a_package_the_loader_accepts() {
    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path().join("hello");
    let out = run(rene(&["new", "--vcs", "none", "--lib"]).arg(&dir));
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    assert!(out.stdout.is_empty(), "stdout is for machine output");

    let loaded = rene::manifest::load(&dir.join("rene.ncl")).unwrap();
    assert_eq!(loaded.manifest.package.name, "hello");
    assert_eq!(
        loaded.manifest.targets["hello"].kind,
        rene::manifest::TargetKind::Dynlib
    );
    assert!(!dir.join(".gitignore").exists(), "--vcs none writes none");

    // Occupied now: a rerun must refuse rather than overwrite.
    let out = run(rene(&["new", "--vcs", "none"]).arg(&dir));
    assert_eq!(out.status.code(), Some(1));
    assert!(
        stderr(&out).contains("not empty"),
        "stderr: {}",
        stderr(&out)
    );
}

/// Interactive mode reads the answers from stdin; typed answers override
/// the flag-provided defaults, and empty ones keep them.
#[test]
fn new_interactive_answers_override_the_flag_defaults() {
    use std::io::Write as _;
    use std::process::Stdio;

    let tmp = tempfile::tempdir().unwrap();
    let dir = tmp.path().join("scaffold");
    // name: typed; version: kept; executable: declined (flag default was
    // yes); dynlib: accepted; staticlib: kept (no); triple: typed; git:
    // declined.
    let answers = "calc\n\nn\ny\n\nwasm32-wasip1\nn\n";
    let mut child = rene(&["new", "-i"])
        .arg(&dir)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(answers.as_bytes())
        .unwrap();
    let out = child.wait_with_output().unwrap();
    assert!(out.status.success(), "stderr: {}", stderr(&out));

    let manifest = rene::manifest::load(&dir.join("rene.ncl"))
        .unwrap()
        .manifest;
    assert_eq!(manifest.package.name, "calc");
    assert_eq!(manifest.package.version.as_deref(), Some("0.1.0"));
    assert_eq!(manifest.targets.len(), 1, "{:?}", manifest.targets);
    assert_eq!(
        manifest.targets["calc"].kind,
        rene::manifest::TargetKind::Dynlib
    );
    let dev = rene::manifest::resolve_profile(&manifest, "dev").unwrap();
    assert_eq!(dev.default_target_triple.as_deref(), Some("wasm32-wasip1"));
    assert!(!dir.join(".git").exists(), "git was declined");
}

/// The git default: a repository outside any work tree gets its own, a
/// scaffold nested inside one only gets the ignore file.
#[test]
fn new_inits_git_once_and_never_nested() {
    if !std::process::Command::new("git")
        .arg("--version")
        .output()
        .is_ok_and(|out| out.status.success())
    {
        eprintln!("skipping: no git on PATH");
        return;
    }
    let tmp = tempfile::tempdir().unwrap();
    let outer = tmp.path().join("outer");
    let out = run(rene(&["new"]).arg(&outer));
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    assert!(outer.join(".git").exists());
    let ignore = std::fs::read_to_string(outer.join(".gitignore")).unwrap();
    assert!(ignore.contains("/reussir-build/"), "{ignore}");

    let nested = outer.join("vendor").join("inner");
    let out = run(rene(&["new"]).arg(&nested));
    assert!(out.status.success(), "stderr: {}", stderr(&out));
    assert!(
        !nested.join(".git").exists(),
        "must not nest a repository inside `outer`'s"
    );
    assert!(nested.join(".gitignore").exists());
}

/// Independent projects pass the same leased library paths to their compiler;
/// no interface, archive, or report is copied into either build directory.
#[cfg(unix)]
#[test]
fn bundled_core_is_baked_once_across_build_directories() {
    let tmp = tempfile::tempdir().unwrap();
    package(tmp.path(), "demo");
    let manifest = write_targets_manifest(tmp.path());
    let fakes = Fakes::new(tmp.path());
    let first = tmp.path().join("first");
    let second = tmp.path().join("second");
    let mut selected = Vec::new();
    for root in [&first, &second] {
        let out = if root == &second {
            // A distinct runtime bake and allocator choice do not change the
            // library's codegen settings or reuse ABI.
            run(rene(&["build", "--token-reuse-remarks", "--manifest-path"])
                .arg(&manifest)
                .arg("--build-dir")
                .arg(root)
                .env("REUSSIR_RRC", &fakes.rrc)
                .env("REUSSIR_CARGO", &fakes.cargo)
                .env("RENE_CACHE_DIR", fakes.dir.join("cache"))
                .env("REUSSIR_RUSTC", &fakes.rustc)
                .env("RENE_CACHE_DIR", tmp.path().join("cache"))
                .env("RENE_RT_PLATFORM_ALLOCATOR", "1"))
        } else {
            fakes.rene(&["build", "--token-reuse-remarks"], &manifest, root)
        };
        assert!(out.status.success(), "{}", stderr(&out));
        let record = dependency_record(root, "core");
        assert!(record.rri.starts_with(tmp.path().join("cache/objects")));
        for path in [
            &record.rri,
            &record.archive,
            record.token_reuse_report.as_ref().unwrap(),
        ] {
            assert!(path.is_file(), "missing {}", path.display());
            assert!(
                !root
                    .join("dev/deps")
                    .join(path.file_name().unwrap())
                    .exists()
            );
        }
        let inspected = fakes.rene(&["inspect", "--frozen", "--commands"], &manifest, root);
        assert!(inspected.status.success(), "{}", stderr(&inspected));
        let report: serde_json::Value = serde_json::from_slice(&inspected.stdout).unwrap();
        let core = report["plan"]["nodes"]
            .as_array()
            .unwrap()
            .iter()
            .find(|node| node["package"] == "core")
            .unwrap();
        assert_eq!(core["artifacts"]["rri"], record.rri.display().to_string());
        assert!(core["commands"].as_array().unwrap().is_empty());
        selected.push(record.rri);
    }
    assert_eq!(selected[0], selected[1]);
    assert_eq!(
        fakes
            .compiles()
            .iter()
            .filter(|s| s.contains("--package-name core"))
            .count(),
        2
    );
    for command in fakes.package_compiles() {
        assert!(
            command.contains(&format!("--extern core={}", selected[0].display())),
            "{command}"
        );
    }
}

/// A coverage mapping names the source files by path, and each build
/// directory has its own copy of the `core` sources. Thus each build
/// directory compiles its own coverage build of `core`, and the normal build
/// stays shared.
#[cfg(unix)]
#[test]
fn bundled_core_coverage_builds_use_their_own_sources() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let tmp = tmp_dir.path().canonicalize().unwrap();
    package(&tmp, "demo");
    let manifest = write_targets_manifest(&tmp);
    let fakes = Fakes::new(&tmp);
    let roots = ["first", "second"].map(|name| tmp.join(name));
    for root in &roots {
        for args in [&["build"][..], &["build", "--instrument-coverage"]] {
            let out = fakes.rene(args, &manifest, root);
            assert!(out.status.success(), "{}", stderr(&out));
        }
    }
    let core_archives = |coverage: bool| -> Vec<String> {
        fakes
            .compiles()
            .into_iter()
            .filter(|l| l.contains("--package-name core") && l.contains("--emit staticlib"))
            .filter(|l| l.contains("--instrument-coverage") == coverage)
            .collect()
    };
    assert_eq!(core_archives(false).len(), 1);
    let coverage = core_archives(true);
    assert_eq!(coverage.len(), 2, "{coverage:#?}");
    for (line, root) in coverage.iter().zip(&roots) {
        let sources = format!("--package-root {}", root.join("core-src").display());
        assert!(line.contains(&sources), "{line}");
    }
}

#[cfg(unix)]
fn dependency_record(build_dir: &Path, name: &str) -> rene::fresh::DepRecord {
    let dir = BuildDir::open(build_dir).unwrap();
    serde_json::from_str(
        &dir.status(&tables::dep_product_key("dev", name))
            .unwrap()
            .unwrap(),
    )
    .unwrap()
}

#[cfg(unix)]
#[test]
fn bundled_core_cache_separates_profile_target_and_compiler() {
    use std::io::Write;
    let tmp = tempfile::tempdir().unwrap();
    package(tmp.path(), "demo");
    let manifest = write_targets_manifest(tmp.path());
    let fakes = Fakes::new(tmp.path());
    for (index, args) in [
        vec!["build"],
        vec!["build", "--profile", "release"],
        vec!["build", "--target", "other-unknown-fake"],
    ]
    .iter()
    .enumerate()
    {
        let out = fakes.rene(args, &manifest, &tmp.path().join(format!("build-{index}")));
        assert!(out.status.success(), "{}", stderr(&out));
    }
    std::fs::OpenOptions::new()
        .append(true)
        .open(&fakes.rrc)
        .unwrap()
        .write_all(b"\n# a different compiler build\n")
        .unwrap();
    let out = fakes.rene(&["build"], &manifest, &tmp.path().join("changed-compiler"));
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(
        fakes
            .compiles()
            .iter()
            .filter(|s| s.contains("--package-name core"))
            .count(),
        8
    );
}

#[cfg(unix)]
#[test]
fn failed_core_production_does_not_publish_partial_outputs() {
    let tmp = tempfile::tempdir().unwrap();
    package(tmp.path(), "demo");
    let manifest = write_targets_manifest(tmp.path());
    let fakes = Fakes::new(tmp.path());
    let source = std::fs::read_to_string(&fakes.rrc).unwrap();
    std::fs::write(&fakes.rrc, source.replace("echo compiled >", &format!(
        "if [ \"$package\" = core ] && [ -f '{}' ]; then echo 'core compiler failure' >&2; exit 1; fi\necho compiled >",
        tmp.path().join("fail").display()))).unwrap();
    std::fs::write(tmp.path().join("fail"), []).unwrap();
    let out = fakes.rene(&["build"], &manifest, &tmp.path().join("failed"));
    assert!(!out.status.success());
    assert!(
        stderr(&out).contains("core compiler failure"),
        "{}",
        stderr(&out)
    );
    std::fs::remove_file(tmp.path().join("fail")).unwrap();
    let out = fakes.rene(&["build"], &manifest, &tmp.path().join("recovered"));
    assert!(out.status.success(), "{}", stderr(&out));
    assert!(
        dependency_record(&tmp.path().join("recovered"), "core")
            .archive
            .is_file()
    );
    assert_eq!(
        fakes
            .compiles()
            .iter()
            .filter(|s| s.contains("--package-name core"))
            .count(),
        3
    );
}

#[cfg(unix)]
#[test]
fn bundled_std_is_baked_once_after_core_and_reused_across_projects() {
    let tmp = tempfile::tempdir().unwrap();
    package(tmp.path(), "demo");
    let manifest = write_targets_manifest(tmp.path());
    let source = std::fs::read_to_string(&manifest).unwrap();
    std::fs::write(
        &manifest,
        source.replacen('{', "{ dependencies.std = { version = \"^0.1\" },", 1),
    )
    .unwrap();
    let fakes = Fakes::new(tmp.path());
    let mut selected = Vec::new();
    for build in ["first", "second"] {
        let root = tmp.path().join(build);
        let out = fakes.rene(&["build"], &manifest, &root);
        assert!(out.status.success(), "{}", stderr(&out));
        let mut paths = Vec::new();
        for name in ["core", "std"] {
            let record = dependency_record(&root, name);
            for path in [&record.rri, &record.archive] {
                assert!(path.starts_with(tmp.path().join("cache/objects")));
                assert!(path.is_file());
                assert!(
                    !root
                        .join("dev/deps")
                        .join(path.file_name().unwrap())
                        .exists()
                );
                paths.push(path.clone());
            }
        }
        selected.push(paths);
    }
    assert_eq!(selected[0], selected[1]);
    assert_eq!(fakes.runs("cargo"), 1);
    let commands: Vec<_> = fakes
        .compiles()
        .into_iter()
        .filter(|s| s.contains("--package-name core") || s.contains("--package-name std"))
        .collect();
    assert_eq!(commands.len(), 4, "{commands:#?}");
    assert!(
        commands[..2]
            .iter()
            .all(|s| s.contains("--package-name core"))
    );
    assert!(
        commands[2..]
            .iter()
            .all(|s| s.contains("--package-name std")
                && s.contains(&format!("--extern core={}", selected[0][0].display())))
    );
}

#[cfg(unix)]
#[test]
fn edits_to_materialized_core_sources_do_not_reuse_an_old_bake() {
    use std::io::Write;
    let tmp = tempfile::tempdir().unwrap();
    package(tmp.path(), "demo");
    let manifest = write_targets_manifest(tmp.path());
    let fakes = Fakes::new(tmp.path());
    let root = tmp.path().join("build");
    let out = fakes.rene(&["build"], &manifest, &root);
    assert!(out.status.success(), "{}", stderr(&out));
    let source = rene::core_src::dir(&root).join("src/lib.rr");
    std::fs::OpenOptions::new()
        .append(true)
        .open(source)
        .unwrap()
        .write_all(b"\n// modified materialized source\n")
        .unwrap();
    let out = fakes.rene(&["build"], &manifest, &root);
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(
        fakes
            .compiles()
            .iter()
            .filter(|s| s.contains("--package-name core"))
            .count(),
        4
    );
}

#[cfg(unix)]
#[test]
fn bundled_core_cache_accepts_a_relative_build_directory() {
    let tmp = tempfile::tempdir().unwrap();
    package(tmp.path(), "demo");
    let manifest = write_targets_manifest(tmp.path());
    let fakes = Fakes::new(tmp.path());
    let out = run(
        rene(&["build", "--build-dir", "relative", "--manifest-path"])
            .arg(&manifest)
            .current_dir(tmp.path())
            .env("REUSSIR_RRC", &fakes.rrc)
            .env("REUSSIR_CARGO", &fakes.cargo)
            .env("RENE_CACHE_DIR", fakes.dir.join("cache"))
            .env("REUSSIR_RUSTC", &fakes.rustc)
            .env("RENE_CACHE_DIR", tmp.path().join("cache")),
    );
    assert!(out.status.success(), "{}", stderr(&out));
    let out = fakes.rene(&["build"], &manifest, &tmp.path().join("absolute"));
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(
        fakes
            .compiles()
            .iter()
            .filter(|s| s.contains("--package-name core"))
            .count(),
        2
    );
}

/// Pruning must see the reader lease while a project linker is using the
/// library, and may remove it once the whole build has finished.
#[cfg(unix)]
#[test]
fn cached_core_stays_leased_through_project_linking() {
    use std::process::Stdio;
    let tmp = tempfile::tempdir().unwrap();
    package(tmp.path(), "demo");
    let manifest = write_targets_manifest(tmp.path());
    let fakes = Fakes::new(tmp.path());
    let source = std::fs::read_to_string(&fakes.rrc).unwrap();
    let wait = format!(
        r#"
if [ "$package" = demo ] && [ -f '{base}/block-link' ]; then
  touch '{base}/link-started'
  while [ ! -f '{base}/release-link' ]; do sleep 0.01; done
fi
"#,
        base = tmp.path().display()
    );
    std::fs::write(
        &fakes.rrc,
        source.replace("  echo compiled >", &(wait + "  echo compiled >")),
    )
    .unwrap();
    // This checks leases held by a cache consumer, not how fast a cold runtime
    // (including vendored sources) can unpack under parallel CI load. Prepare
    // the same cache with the same compiler before timing the blocked link.
    let warm = fakes.rene(&["build"], &manifest, &tmp.path().join("warmup"));
    assert!(warm.status.success(), "{}", stderr(&warm));
    std::fs::write(tmp.path().join("block-link"), []).unwrap();
    let mut child = rene(&["build", "--manifest-path"])
        .arg(&manifest)
        .arg("--build-dir")
        .arg(tmp.path().join("build"))
        .env("REUSSIR_RRC", &fakes.rrc)
        .env("REUSSIR_CARGO", &fakes.cargo)
        .env("RENE_CACHE_DIR", fakes.dir.join("cache"))
        .env("REUSSIR_RUSTC", &fakes.rustc)
        .env("RENE_CACHE_DIR", tmp.path().join("cache"))
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    for _ in 0..1000 {
        if tmp.path().join("link-started").is_file() {
            break;
        }
        if child.try_wait().unwrap().is_some() {
            break;
        }
        std::thread::sleep(std::time::Duration::from_millis(10));
    }
    if !tmp.path().join("link-started").is_file() {
        let _ = child.kill();
        let out = child.wait_with_output().unwrap();
        panic!("linker did not start: {}", stderr(&out));
    }
    let mut config = compcache::Config::default();
    config.memory.enabled = false;
    let store = compcache::StoreBuilder::<compcache::Bypass, compcache::ManagedDirectory>::new()
        .path(tmp.path().join("cache"))
        .config(config)
        .open()
        .unwrap();
    std::thread::sleep(std::time::Duration::from_millis(1100));
    let deadline = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .unwrap()
        .as_secs() as i64;
    let pruning = store.prune_before(deadline).unwrap();
    std::fs::write(tmp.path().join("release-link"), []).unwrap();
    let out = child.wait_with_output().unwrap();
    assert!(out.status.success(), "{}", stderr(&out));
    assert_eq!(pruning.removed, 0);
    assert_eq!(pruning.skipped_busy, 2, "runtime and core share the store");
    assert_eq!(store.prune_before(deadline).unwrap().removed, 2);
}

#[cfg(unix)]
#[test]
fn drop_order_reaches_core_std_and_app_and_separates_cache_entries() {
    let tmp = tempfile::tempdir().unwrap();
    package(tmp.path(), "demo");
    let manifest = write_targets_manifest(tmp.path());
    let original = std::fs::read_to_string(&manifest).unwrap();
    let fakes = Fakes::new(tmp.path());
    let mut selected = Vec::new();
    for (index, order) in ["forward", "forward", "backward", "backward"]
        .iter()
        .enumerate()
    {
        std::fs::write(&manifest, original.replacen('{', &format!(
            "{{ dependencies.std = {{ version = \"^0.1\" }}, profiles.dev.drop_order = \"{order}\","
        ), 1)).unwrap();
        let root = tmp.path().join(format!("build-{index}"));
        let before = fakes.compiles().len();
        let output = fakes.rene(&["build"], &manifest, &root);
        assert!(output.status.success(), "{}", stderr(&output));
        let commands = fakes.compiles();
        for command in &commands[before..] {
            assert!(
                command.contains(&format!("--drop-order {order}")),
                "{command}"
            );
        }
        let paths: Vec<_> = ["core", "std"]
            .into_iter()
            .map(|name| dependency_record(&root, name).archive)
            .collect();
        selected.push(paths);
    }
    assert_eq!(selected[0], selected[1]);
    assert_eq!(selected[2], selected[3]);
    for index in 0..2 {
        assert_ne!(selected[0][index], selected[2][index]);
    }
    for name in ["core", "std"] {
        let commands: Vec<_> = fakes
            .compiles()
            .into_iter()
            .filter(|line| line.contains(&format!("--package-name {name}")))
            .collect();
        assert_eq!(commands.len(), 4, "{commands:#?}");
        assert_eq!(
            commands
                .iter()
                .filter(|line| line.contains("--drop-order forward"))
                .count(),
            2
        );
        assert_eq!(
            commands
                .iter()
                .filter(|line| line.contains("--drop-order backward"))
                .count(),
            2
        );
    }
}

#[cfg(unix)]
#[test]
fn mixed_fuzz_targets_use_separate_dependency_variants() {
    let tmp = tempfile::tempdir().unwrap();
    let manifest = package(&tmp.path().join("app"), "app");
    let dep = tmp.path().join("dep");
    package(&dep, "dep");
    std::fs::write(
        dep.join("rene.ncl"),
        r#"{ package = { name = "dep", version = "0.1.0", no_core = true } }"#,
    )
    .unwrap();
    std::fs::write(
        &manifest,
        r#"{
        package = { name = "app", version = "0.1.0", no_core = true },
        dependencies.dep = { path = "../dep", version = "^0.1" },
        targets = {
            app = { kind = 'executable },
            fuzz = { kind = 'executable, fuzzer = true },
        },
    }"#,
    )
    .unwrap();
    let fakes = Fakes::new(tmp.path());
    let root = tmp.path().join("build");
    let out = fakes.rene(&["build"], &manifest, &root);
    assert!(out.status.success(), "{}", stderr(&out));
    let commands = fakes.compiles();
    let archives: Vec<_> = commands
        .iter()
        .filter(|cmd| cmd.contains("--package-name dep") && cmd.contains("--emit staticlib"))
        .collect();
    assert_eq!(archives.len(), 2);
    assert!(
        archives
            .iter()
            .any(|cmd| cmd.contains("--fuzzer") && cmd.contains("dev/deps/fuzzer/libdep.a"))
    );
    assert!(
        archives
            .iter()
            .any(|cmd| !cmd.contains("--fuzzer") && cmd.contains("dev/deps/libdep.a"))
    );
    for (target, instrumented) in [("app", false), ("fuzz", true)] {
        let output = root.join("dev").join(target);
        let command = commands
            .iter()
            .find(|cmd| {
                cmd.contains("--package-name app")
                    && cmd.contains(&format!("-o {} ", output.display()))
            })
            .unwrap();
        assert_eq!(command.contains("--fuzzer"), instrumented, "{command}");
        let deps = if instrumented {
            "dev/deps/fuzzer"
        } else {
            "dev/deps"
        };
        assert!(command.contains(&format!(
            "--extern dep={}",
            root.join(deps).join("dep.rri").display()
        )));
    }
    let count = commands.len();
    // The plain and fuzzer runtimes are separate bakes.
    assert_eq!(fakes.runs("cargo"), 2);
    for selection in [
        &["build"][..],
        &["build", "--bin", "fuzz"],
        &["build", "--bin", "app"],
        &["build"],
    ] {
        let out = fakes.rene(selection, &manifest, &root);
        assert!(out.status.success(), "{}", stderr(&out));
        assert_eq!(
            fakes.compiles().len(),
            count,
            "cached variants should be reused"
        );
        assert_eq!(fakes.runs("cargo"), 2, "runtime bakes should be reused");
    }
    let out = fakes.rene(&["inspect", "--frozen", "--commands"], &manifest, &root);
    assert!(out.status.success(), "{}", stderr(&out));
    let report: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    let nodes = report["plan"]["nodes"].as_array().unwrap();
    assert_eq!(nodes.len(), 4);
    assert!(
        nodes.iter().all(|node| node["state"] == "current"),
        "{report}"
    );

    // Warm a second profile before changing the common dependency.
    let release = ["build", "--profile", "release", "--bin", "app"];
    let out = fakes.rene(&release, &manifest, &root);
    assert!(out.status.success(), "{}", stderr(&out));
    std::fs::write(dep.join("src/lib.rr"), "pub fn added() -> u64 { 42 }\n").unwrap();

    for (args, variant) in [
        (&["build", "--bin", "app"][..], "dev/deps"),
        (&["build", "--bin", "fuzz"][..], "dev/deps/fuzzer"),
        (&release[..], "release/deps"),
    ] {
        let before = fakes.compiles().len();
        let out = fakes.rene(args, &manifest, &root);
        assert!(out.status.success(), "{}", stderr(&out));
        let commands = fakes.compiles();
        for artifact in ["dep.rri", "libdep.a"] {
            let output = root.join(variant).join(artifact);
            assert!(
                commands[before..]
                    .iter()
                    .any(|cmd| cmd.contains(&format!("-o {} ", output.display()))),
                "expected {} to rebuild: {:?}",
                output.display(),
                &commands[before..]
            );
        }
    }
}
