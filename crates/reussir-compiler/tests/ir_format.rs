//! The binary form of `hir`, `rri` and `mir` files: it changes to the text and
//! back without a difference, and a build from it gives the same result.

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

use reussir_core::full::mir;
use reussir_core::ir_binary::{self, Form};
use tempfile::TempDir;

const DEPENDENCY: &str = r#"
    pub enum Tree<T> { Leaf, Node(Tree<T>, T, Tree<T>) }
    pub trait Measure { fn measure(self: Self) -> i64; }
    impl Measure for i64 { fn measure(self: Self) -> i64 { self } }
    fn helper(x: i64) -> i64 { x * -3 }
    pub fn size<T : Measure>(tree: Tree<T>) -> i64 {
        match tree {
            Tree::Leaf => helper(1),
            Tree::Node(left, x, right) => size(left) + x.measure() + size(right)
        }
    }
    pub fn label(n: i64) -> str { match n { 0 => "zero", -1 => "less", _ => "more" } }
"#;

const PROGRAM: &str = r#"
    pub struct Point { x: f64, y: f64 }
    pub fn scale(p: Point) -> Point { Point { x: p.x * 1.5, y: p.y * -2.25e10 } }
    pub fn name(c: char) -> str { match c { 'a' => "first", _ => "other" } }
    pub fn twice(f: i64 -> i64, n: i64) -> i64 { f(f(n)) }
    pub fn limit() -> u64 { 18446744073709551615 }
    pub fn run(n: i64) -> i64 { twice(|x: i64| if x > 100 { 0 } else { x + n }, 7) }
    extern "C" trampoline "run_ffi" = run;
"#;

fn rrc(args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_rrc"))
        .args(args)
        .output()
        .expect("spawn rrc")
}

/// A directory with source files, in which each test writes its outputs.
struct Scratch(TempDir);

impl Scratch {
    fn new() -> Self {
        let dir = tempfile::tempdir().expect("create scratch dir");
        for (name, source) in [("dep.rr", DEPENDENCY), ("prog.rr", PROGRAM)] {
            std::fs::write(dir.path().join(name), source).expect("write source");
        }
        Scratch(dir)
    }

    fn path(&self, name: &str) -> PathBuf {
        self.0.path().join(name)
    }

    /// Run `rrc` from `input` to `output` and return the contents of `output`.
    fn emit(&self, input: &str, output: &str, args: &[&str]) -> Vec<u8> {
        let (input, output) = (self.path(input), self.path(output));
        let mut all = vec![path_str(&input), "-o", path_str(&output)];
        all.extend(args);
        let result = rrc(&all);
        assert!(
            result.status.success(),
            "rrc {all:?} failed:\n{}",
            String::from_utf8_lossy(&result.stderr)
        );
        std::fs::read(&output).expect("read output")
    }

    /// The error message of a run that must fail with a usage or input error.
    fn error(&self, input: &str, args: &[&str]) -> String {
        let input = self.path(input);
        let mut all = vec![path_str(&input), "-o", "-"];
        all.extend(args);
        let result = rrc(&all);
        assert_eq!(result.status.code(), Some(2), "rrc {all:?}");
        String::from_utf8(result.stderr).expect("a message in UTF-8")
    }
}

fn path_str(path: &Path) -> &str {
    path.to_str().expect("a path in UTF-8")
}

const BINARY: [&str; 2] = ["--ir-format", "binary"];

/// A build of the same version with different sources.
const OTHER_PRODUCER: &str = concat!("rrc ", env!("CARGO_PKG_VERSION"), " (0123456789abcdef)");

#[test]
fn programs_change_form_without_a_difference() {
    let dir = Scratch::new();
    for stage in ["hir", "mir"] {
        let [text, binary, back, again] =
            ["text", "binary", "back", "again"].map(|name| format!("{name}.{stage}"));
        let from_source = dir.emit("prog.rr", &text, &[]);
        let direct = dir.emit("prog.rr", &binary, &BINARY);
        assert!(direct.len() < from_source.len());
        assert_eq!(dir.emit(&binary, &back, &[]), from_source);
        assert_eq!(dir.emit(&text, &again, &BINARY), direct);

        let mlir = dir.emit(&text, "text.mlir", &[]);
        assert_eq!(dir.emit(&binary, "binary.mlir", &[]), mlir);
    }
}

#[test]
fn an_interface_loads_from_both_forms() {
    let dir = Scratch::new();
    let package = ["--package-name", "dep"];
    let text = dir.emit("dep.rr", "text.rri", &package);
    let binary = dir.emit("dep.rr", "binary.rri", &[&package[..], &BINARY].concat());
    assert_eq!(dir.emit("binary.rri", "back.rri", &[]), text);
    assert_eq!(dir.emit("text.rri", "again.rri", &BINARY), binary);

    std::fs::write(
        dir.path("app.rr"),
        "import dep::Tree;\n\
         pub fn go(x: i64) -> i64 { dep::size(Tree::Node(Tree::Leaf, x, Tree::Leaf)) }\n",
    )
    .expect("write consumer");
    let [from_text, from_binary] = ["text", "binary"].map(|form| {
        let dep = format!("dep={}", path_str(&dir.path(&format!("{form}.rri"))));
        let args = ["--package-name", "app", "--extern", &dep];
        dir.emit("app.rr", &format!("{form}.mir"), &args)
    });
    assert_eq!(from_binary, from_text);
}

#[test]
fn only_an_interface_must_come_from_the_same_compiler() {
    let dir = Scratch::new();
    let file = dir.emit("prog.rr", "prog.mir", &BINARY);
    let (mut header, program): (_, mir::raw::Program) = ir_binary::decode(&file).expect("decode");
    header.producer = OTHER_PRODUCER.to_owned();
    std::fs::write(dir.path("old.mir"), ir_binary::encode(&header, &program)).expect("write file");
    let mlir = dir.emit("prog.mir", "prog.mlir", &[]);
    assert_eq!(dir.emit("old.mir", "old.mlir", &[]), mlir);

    header.form = Form::Interface;
    std::fs::write(dir.path("old.rri"), ir_binary::encode(&header, &())).expect("write file");
    let message = dir.error("old.rri", &["--emit", "rri"]);
    let expected = format!("the binary interface is from {OTHER_PRODUCER}");
    assert!(message.contains(&expected), "{message}");
}

#[test]
fn wrong_binary_files_are_errors() {
    let dir = Scratch::new();
    let mir = dir.emit("prog.rr", "prog.mir", &BINARY);

    std::fs::write(dir.path("mir.hir"), &mir).expect("write file");
    let message = dir.error("mir.hir", &["--emit", "hir"]);
    assert!(message.contains("contains MIR, not HIR"), "{message}");

    std::fs::write(dir.path("mir.rr"), &mir).expect("write file");
    let message = dir.error("mir.rr", &["--emit", "hir"]);
    assert!(message.contains("cannot be read as `rr`"), "{message}");

    let mut damaged = mir.clone();
    let middle = damaged.len() / 2;
    damaged[middle] ^= 1;
    std::fs::write(dir.path("damaged.mir"), &damaged).expect("write file");
    let message = dir.error("damaged.mir", &["--emit", "mir"]);
    assert!(message.contains("checksum"), "{message}");

    let message = dir.error("prog.rr", &["--emit", "mlir", "--ir-format", "binary"]);
    assert!(message.contains("--ir-format applies to"), "{message}");
}
