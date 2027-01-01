//! The binary form of `hir`, `rri` and `mir` files: it changes to the text and
//! back without a difference, and a build from it gives the same result.

use std::path::{Path, PathBuf};
use std::process::{Command, Output};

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

const TEXT: [&str; 2] = ["--ir-format", "text"];

/// A build of the same version with different sources.
const OTHER_PRODUCER: &str = concat!("rrc ", env!("CARGO_PKG_VERSION"), " (0123456789abcdef)");

#[test]
fn programs_change_form_without_a_difference() {
    let dir = Scratch::new();
    for stage in ["hir", "mir"] {
        let [text, binary, back, again] =
            ["text", "binary", "back", "again"].map(|name| format!("{name}.{stage}"));
        let from_source = dir.emit("prog.rr", &text, &TEXT);
        let direct = dir.emit("prog.rr", &binary, &[]);
        assert!(ir_binary::is_binary(&direct) && direct.len() < from_source.len());
        assert_eq!(dir.emit(&binary, &back, &TEXT), from_source);
        assert_eq!(dir.emit(&text, &again, &[]), direct);

        let source = dir.path("prog.rr");
        let printed = rrc(&[path_str(&source), "--emit", stage, "-o", "-"]);
        assert_eq!(printed.stdout, direct);

        let mlir = dir.emit(&text, "text.mlir", &[]);
        assert_eq!(dir.emit(&binary, "binary.mlir", &[]), mlir);
    }
}

#[test]
fn an_interface_loads_from_both_forms() {
    let dir = Scratch::new();
    let package = ["--package-name", "dep"];
    let text = dir.emit("dep.rr", "text.rri", &[&package[..], &TEXT].concat());
    let binary = dir.emit("dep.rr", "binary.rri", &package);
    assert_eq!(dir.emit("binary.rri", "back.rri", &TEXT), text);
    assert_eq!(dir.emit("text.rri", "again.rri", &[]), binary);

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
    let file = dir.emit("prog.rr", "prog.mir", &[]);
    let (mut header, body) = ir_binary::decode(&file).expect("decode");
    header.producer = OTHER_PRODUCER.to_owned();
    std::fs::write(dir.path("old.mir"), ir_binary::encode(&header, body)).expect("write file");
    let mlir = dir.emit("prog.mir", "prog.mlir", &[]);
    assert_eq!(dir.emit("old.mir", "old.mlir", &[]), mlir);

    header.form = Form::Interface;
    std::fs::write(dir.path("old.rri"), ir_binary::encode(&header, &[])).expect("write file");
    let message = dir.error("old.rri", &["--emit", "rri"]);
    let expected = format!("the binary interface is from {OTHER_PRODUCER}");
    assert!(message.contains(&expected), "{message}");
}

#[test]
fn the_extern_list_does_not_change_an_interface() {
    let dir = Scratch::new();
    let shapes = "pub struct Pair<T> { pub a: T, pub b: T }\n\
                  pub fn first<T>(p: Pair<T>) -> T { p.a }\n";
    let app = "import dep::Tree;\n\
               pub fn leaf<T>(p: shapes::Pair<T>) -> Tree<T> {\n    \
                   Tree::Node(Tree::Leaf, shapes::first(p), Tree::Leaf)\n\
               }\n\
               pub fn go<T : dep::Measure>(p: shapes::Pair<T>) -> i64 { dep::size(leaf(p)) }\n";
    for (name, source) in [("shapes.rr", shapes), ("app.rr", app)] {
        std::fs::write(dir.path(name), source).expect("write source");
    }
    // The package `unused` has the same items as `dep`.
    let packages = [
        ("dep", "dep.rr"),
        ("shapes", "shapes.rr"),
        ("unused", "dep.rr"),
    ];
    for format in ["text", "binary"] {
        let format = ["--ir-format", format];
        for (name, source) in packages {
            let args = [&["--package-name", name][..], &format].concat();
            dir.emit(source, &format!("{name}.rri"), &args);
        }
        let interface = |names: &[&str]| {
            let path = |name| dir.path(&format!("{name}.rri"));
            let externs = names
                .iter()
                .map(|name| format!("{name}={}", path_str(&path(name))));
            let externs: Vec<String> = externs.collect();
            let mut args = [&["--package-name", "app"][..], &format].concat();
            for value in &externs {
                args.extend(["--extern", value]);
            }
            dir.emit("app.rr", "app.rri", &args)
        };
        let expected = interface(&["dep", "shapes"]);
        for names in [
            &["shapes", "dep"][..],
            &["unused", "dep", "shapes"],
            &["shapes", "unused", "dep"],
        ] {
            assert!(interface(names) == expected, "{format:?}, {names:?}");
        }
    }
}

/// The source files of a dependency are not in the file table of a dump.
#[test]
fn a_dump_has_the_traits_of_a_dependency_without_their_locations() {
    let dir = Scratch::new();
    let app = "pub fn go<T : dep::Measure>(x: T) -> i64 { x.measure() }";
    std::fs::write(dir.path("app.rr"), app).expect("write source");
    let dep = format!("dep={}", path_str(&dir.path("dep.rri")));
    for format in ["text", "binary"] {
        for locations in [&[][..], &["--no-source-locations"]] {
            let args = [&["--package-name", "dep", "--ir-format", format], locations].concat();
            dir.emit("dep.rr", "dep.rri", &args);
            let args = [
                "--package-name",
                "app",
                "--extern",
                &dep,
                "--ir-format",
                "text",
            ];
            let dump = String::from_utf8(dir.emit("app.rr", "app.hir", &args)).expect("a text");
            let head = |start: &str| {
                let line = dump.lines().find(|line| line.starts_with(start));
                line.unwrap_or_else(|| panic!("no `{start}` in\n{dump}"))
            };
            for start in ["pub trait #dep::Measure", "impl #dep::Measure::<i64>"] {
                assert!(!head(start).contains(" in "), "{format}:\n{dump}");
            }
            assert!(head("pub fn #app::go").contains(" in 0 "), "{dump}");
        }
    }
}

#[test]
fn wrong_binary_files_are_errors() {
    let dir = Scratch::new();
    let mir = dir.emit("prog.rr", "prog.mir", &[]);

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

    for format in ["text", "binary"] {
        let message = dir.error("prog.rr", &["--emit", "mlir", "--ir-format", format]);
        assert!(message.contains("--ir-format applies to"), "{message}");
    }
}
