//! The binary form of `hir`, `rri` and `mir` files: it changes to the text and
//! back without a difference, and a build from it gives the same result.

use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Output, Stdio};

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

/// Run `rrc` with an input on stdin and return its output.
fn rrc_with_stdin(args: &[&str], input: &[u8]) -> Vec<u8> {
    let mut child = Command::new(env!("CARGO_BIN_EXE_rrc"))
        .args(args)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .expect("spawn rrc");
    let mut stdin = child.stdin.take().expect("a pipe");
    stdin.write_all(input).expect("write to rrc");
    drop(stdin);
    let output = child.wait_with_output().expect("run rrc");
    assert!(output.status.success(), "rrc {args:?} failed");
    output.stdout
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
    let dependency = format!(
        "{DEPENDENCY}
        trait Bound {{}}
        impl Bound for i64 {{}}
        pub struct Holder<T: Bound> {{ pub value: T }}
        pub struct Alone {{ pub x: i64 }}
    "
    );
    std::fs::write(dir.path("dep.rr"), dependency).expect("write dependency");
    let package = ["--package-name", "dep"];
    let text = dir.emit("dep.rr", "text.rri", &[&package[..], &TEXT].concat());
    let binary = dir.emit("dep.rr", "binary.rri", &package);
    assert_eq!(dir.emit("binary.rri", "back.rri", &TEXT), text);
    assert_eq!(dir.emit("text.rri", "again.rri", &[]), binary);

    std::fs::write(
        dir.path("app.rr"),
        "import dep::Tree;\n\
         pub fn read(h: dep::Holder<i64>, a: dep::Alone) -> i64 { h.value + a.x }\n\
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

/// An instance of a function of a dependency has locations in its source file.
#[test]
fn debug_info_is_the_same_from_each_form() {
    let dir = Scratch::new();
    let app = "pub fn go(x: i64) -> i64 { dep::size(dep::Tree::Leaf::<i64>) + x }";
    std::fs::write(dir.path("app.rr"), app).expect("write source");
    let sources = format!("dep={}", path_str(dir.0.path()));
    let debug = ["-g", "--instrument-coverage"];
    let forms = [("text", ""), ("binary", ""), ("binary", ".zst")];
    let [text, binary, packed] = forms.map(|(format, end)| {
        let [rri, mir] = ["dep.rri", "app.mir"].map(|name| format!("{name}{end}"));
        let format = ["--ir-format", format];
        dir.emit(
            "dep.rr",
            &rri,
            &[&["--package-name", "dep"], &format[..]].concat(),
        );
        let dep = format!("dep={}", path_str(&dir.path(&rri)));
        let package = [
            "--package-name",
            "app",
            "--extern",
            &dep,
            "--extern-src",
            &sources,
        ];
        let mlir = dir.emit("app.rr", "app.mlir", &[&package[..], &debug].concat());
        dir.emit("app.rr", &mir, &[&package[..], &format].concat());
        [mlir, dir.emit(&mir, "app.mlir", &debug)]
    });
    let mlir = String::from_utf8_lossy(&text[0]);
    assert!(mlir.contains("dep.rr\""), "{mlir}");
    assert!(text[1] == text[0] && binary == text && packed == text);
}

#[test]
fn compressed_files_have_the_same_content() {
    let dir = Scratch::new();
    let package = ["--package-name", "dep"];
    std::fs::write(
        dir.path("app.rr"),
        "pub fn go(x: i64) -> i64 { dep::size(dep::Tree::Node(dep::Tree::Leaf, x, dep::Tree::Leaf)) }\n",
    )
    .expect("write consumer");
    for format in ["text", "binary"] {
        let format = ["--ir-format", format];
        let mlir = |input: &str| dir.emit(input, "out.mlir", &[]);
        let mir = dir.emit("prog.rr", "plain.mir", &format);
        let packed = dir.emit("prog.rr", "packed.mir.zst", &format);
        assert!(packed.len() < mir.len());
        assert_eq!(zstd::decode_all(&packed[..]).expect("a frame"), mir);
        assert_eq!(dir.emit("prog.rr", "again.mir.zst", &format), packed);
        assert_eq!(mlir("packed.mir.zst"), mlir("plain.mir"));

        // The content shows the form, not the name. The tool does not know the
        // size of a stream.
        let stream = zstd::encode_all(&mir[..], 19).expect("compress");
        std::fs::write(dir.path("stream.mir"), &stream).expect("write file");
        assert_eq!(mlir("stream.mir"), mlir("plain.mir"));
        let from_stdin = rrc_with_stdin(
            &["-", "--from", "mir", "--emit", "mlir", "-o", "-"],
            &stream,
        );
        assert_eq!(from_stdin, mlir("plain.mir"));

        let args = [&package[..], &format].concat();
        dir.emit("dep.rr", "plain.rri", &args);
        dir.emit("dep.rr", "packed.rri.zst", &args);
        let [from_plain, from_packed] = ["plain.rri", "packed.rri.zst"].map(|file| {
            let dep = format!("dep={}", path_str(&dir.path(file)));
            let args = ["--package-name", "app", "--extern", &dep];
            dir.emit("app.rr", "app.mir", &args)
        });
        assert_eq!(from_packed, from_plain);
    }
}

#[test]
fn wrong_compressed_files_are_errors() {
    let dir = Scratch::new();
    let packed = dir.emit("prog.rr", "prog.mir.zst", &[]);
    std::fs::write(dir.path("short.mir"), &packed[..packed.len() / 2]).expect("write file");
    let message = dir.error("short.mir", &["--emit", "mir"]);
    assert!(
        message.contains("short.mir: the compressed file is not complete"),
        "{message}"
    );

    let dep = format!("dep={}", path_str(&dir.path("short.mir")));
    let args = ["--package-name", "app", "--extern", &dep, "--emit", "mir"];
    let message = dir.error("prog.rr", &args);
    assert!(
        message.contains("short.mir`: the compressed file is not complete"),
        "{message}"
    );

    std::fs::write(dir.path("packed.rr"), &packed).expect("write file");
    let message = dir.error("packed.rr", &["--emit", "mir"]);
    assert!(
        message.contains("a compressed file cannot be read as `rr`"),
        "{message}"
    );

    let output = dir.path("prog.o.zst");
    let result = rrc(&[path_str(&dir.path("prog.rr")), "-o", path_str(&output)]);
    let message = String::from_utf8(result.stderr).expect("a message in UTF-8");
    assert!(message.contains("a `.zst` output applies to"), "{message}");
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
