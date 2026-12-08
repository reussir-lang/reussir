#import "/book.typ": book-page

#show: book-page.with(title: "Source-Based Code Coverage")

= Source-Based Code Coverage

Source-based code coverage shows which parts of your `.rr` source files a
program executes, and how many times. Reussir writes the coverage data in the
LLVM format that clang (`-fprofile-instr-generate -fcoverage-mapping`) and
rustc (`-C instrument-coverage`) also use. Thus you read the data with the
LLVM tools `llvm-profdata` and `llvm-cov`.

This chapter has two parts. The first part is a tutorial. It starts from one
question and makes three reports: one for a program, one for a test suite,
and one for a fuzz corpus. The second part, from "The `rene coverage`
Command", is a reference for the commands and the options.

== The Question

This function gives a grade for a score:

```rust
fn grade(score: u64) -> u64 {
    if score >= 90 {
        4
    } else {
        if score >= 80 {
            3
        } else {
            0
        }
    }
}
```

A program calls `grade(95)`, `grade(85)` and `grade(82)`. The program
completes with no error. The question is: which lines of `grade` did the
program not execute?

The output of the program does not answer this question. A count for each
part of the source is necessary. Source-based code coverage gives these
counts.

== Terms and Steps

Four terms are enough for this chapter:

/ Region: A continuous part of the source that executes as one unit. The body
  of a function is a region. Each branch of an `if` is a region.
/ Counter: A number in the executable. It increases each time its region
  executes.
/ Coverage mapping: A table in the executable. It gives the source region of
  each counter: the file, the lines and the columns.
/ Profile: A file that contains the values of the counters after one or more
  executions.

A report joins a profile with the coverage mapping. Thus each report needs
these four steps:

#table(
  columns: (auto, 1fr, auto),
  table.header([*Step*], [*What occurs*], [*Result*]),
  [1. Compile],
  [The compiler adds a counter at each function entry and at each branch. It
    writes the coverage mapping into the object file.],
  [An executable],

  [2. Execute],
  [At exit, the program writes its counters to a file.],
  [A raw profile (a `.profraw` file)],

  [3. Merge],
  [`llvm-profdata merge` merges one or more raw profiles.],
  [An indexed profile (a `.profdata` file)],

  [4. Report],
  [`llvm-cov` reads the indexed profile and the coverage mapping of the
    executable.],
  [The report],
)

== Before You Start

Make sure that these commands are on `PATH`:

- `rrc` and `rene`
- `llvm-profdata`, `llvm-cov` and `llvm-cxxfilt`

Use the LLVM tools from the LLVM version that Reussir uses. In a checkout of
the Reussir repository, the shell of `nix develop` has these tools.

== Coverage of a Program

Make a package:

```sh
rene new grades
cd grades
```

Replace the contents of `src/lib.rr` with this program:

```rust
fn grade(score: u64) -> u64 {
    if score >= 90 {
        4
    } else {
        if score >= 80 {
            3
        } else {
            0
        }
    }
}

fn bonus(score: u64) -> u64 {
    score + 5
}

#[main]
pub fn entry() {
    let a = grade(95);
    let b = grade(85);
    let c = grade(82);
}
```

*Step 1: compile.* The option `--instrument-coverage` adds the counters and
the coverage mapping.

```sh
rene build --instrument-coverage
```

`rene` prints the path of the executable. In the package, the path is
`reussir-build/dev/coverage/grades`. The directory `coverage/` keeps this
executable apart from the usual executable of the profile.

*Step 2: execute.* The variable `LLVM_PROFILE_FILE` sets the path of the raw
profile.

```sh
LLVM_PROFILE_FILE=grades.profraw ./reussir-build/dev/coverage/grades
```

If you do not set the variable, the program writes `default.profraw` in the
current directory.

*Step 3: merge.*

```sh
llvm-profdata merge -sparse grades.profraw -o grades.profdata
```

*Step 4: report.* Give the executable and the indexed profile to `llvm-cov`.

```sh
llvm-cov show ./reussir-build/dev/coverage/grades -instr-profile=grades.profdata
```

```
    1|      3|fn grade(score: u64) -> u64 {
    2|      3|    if score >= 90 {
    3|      1|        4
    4|      2|    } else {
    5|      2|        if score >= 80 {
    6|      2|            3
    7|      0|        } else {
    8|      0|            0
    9|      0|        }
   10|      2|    }
   11|      3|}
   12|       |
   13|      0|fn bonus(score: u64) -> u64 {
   14|      0|    score + 5
   15|      0|}
   16|       |
   17|      1|#[main]
   18|      1|pub fn entry() {
   19|      1|    let a = grade(95);
   20|      1|    let b = grade(85);
   21|      1|    let c = grade(82);
   22|      1|}
```

`llvm-cov show` writes each source line with its execution count. The first
column is the line number. The second column is the execution count.

- Line 2 has the count 3, because the program calls `grade` three times.
- Line 3 has the count 1: one score is 90 or more.
- Line 6 has the count 2: two scores are from 80 to 89.
- Lines 7 to 9 have the count 0. A value of `0` shows a line that did not
  execute. This is the answer to the question: the program does not call
  `grade` with a score less than 80.
- Lines 13 to 15 have the count 0, because the program does not call
  `bonus`.
- Line 1 and line 11 have the count 3. The `fn` line and the last line of a
  function have the count of the function entry.
- An empty value shows a line with no counter. Lines 12 and 16 are empty
  lines.

`llvm-cov report` writes a summary. It writes a table with one row for each
source file and a `TOTAL` row. For regions, functions, lines and branches,
the table gives the number, the number that did not execute (the `Missed`
column), and the percentage that executed (the `Cover` column, or `Executed`
for functions).

With `-show-functions` and a source file, the table has one row for each
function:

```sh
llvm-cov report ./reussir-build/dev/coverage/grades -instr-profile=grades.profdata \
    -show-functions -Xdemangler=llvm-cxxfilt src/lib.rr
```

```
Name                        Regions    Miss   Cover     Lines    Miss   Cover  Branches    Miss   Cover
-------------------------------------------------------------------------------------------------------
grades::bonus                     1       1   0.00%         3       3   0.00%         0       0   0.00%
grades::entry                     1       0 100.00%         6       0 100.00%         0       0   0.00%
grades::grade                     5       1  80.00%        11       3  72.73%         4       1  75.00%
-------------------------------------------------------------------------------------------------------
TOTAL                             7       2  71.43%        20       6  70.00%         4       1  75.00%
```

Reussir symbols use the v0 symbol format of Rust. `-Xdemangler=llvm-cxxfilt`
shows the function names in the report as Reussir paths.

`grade` has two `if` conditions. Each condition has two branches: `true` and
`false`. Thus `grade` has four branches. The `false` branch of `score >= 80`
did not execute. Thus the report shows one missed branch.

An indexed profile is correct only for the executable that wrote the raw
profiles. After you change the source, do the four steps again.

== Coverage of a Test Suite

A test suite is a program. Thus the same four steps apply. Two things are
different: one report can use many executions, and the executable contains
library code.

This example uses the `test` library. `rene` does not include this library.
It is in the directory `library/test` of the Reussir repository. In
`rene.ncl`, give the paths of `library/std` and `library/test` in your
checkout, and add a target for the tests:

```
dependencies = {
  std = { path = "/path/to/reussir/library/std", version = "^0.1" },
  test = { path = "/path/to/reussir/library/test", version = "^0.1" },
},
targets = {
  grades = { kind = 'executable },
  tests = { kind = 'executable, path = "tests.rr" },
},
```

The `test` library uses the `std` library of the repository. Thus `std` must
have a path into the same checkout. If you use the `std` that `rene` includes
(`std = { version = "^0.1" }`), `rene` stops with this error and the paths of
the two packages:

```
error: two packages claim the name `std`: ...
```

A target with a `path` is a different program with its own source file. Thus
`tests.rr` contains `grade` and its tests:

```rust
import test::expect::should_be;
import test::tree::TestTree;

fn grade(score: u64) -> u64 {
    if score >= 90 {
        4
    } else {
        if score >= 80 {
            3
        } else {
            0
        }
    }
}

#[main]
pub fn main() {
    test::runner::run_main(TestTree::group("grade")
        .with_case("top", || should_be(grade(95), 4))
        .with_case("good", || should_be(grade(85), 3)))
}
```

The command `rene coverage` does the four steps for you:

```sh
rene coverage tests --llvm-cov show -- tests.rr
```

The option `--run-arg` gives an argument to the suite, for example
`--run-arg=--match grade/top`. The two sections below do the steps one by
one, because a report of many executions needs its own merge.

=== Many Executions, One Report

Step 3 can merge many raw profiles. The counts in the report are the sums of
the counts of the executions. In `LLVM_PROFILE_FILE`, `%p` is the process
identifier. Thus each execution writes its own file:

```sh
rene build --instrument-coverage --bin tests
LLVM_PROFILE_FILE=profiles/%p.profraw ./reussir-build/dev/coverage/tests --match grade/top
LLVM_PROFILE_FILE=profiles/%p.profraw ./reussir-build/dev/coverage/tests --match grade/good
llvm-profdata merge -sparse profiles -o tests.profdata
```

=== The Files in the Report

The executable contains the code of `std` and `test`. These libraries get no
counters, because the default scope of a coverage build is the package of the
manifest. Thus the table has a row for each file of your package:

```sh
llvm-cov report ./reussir-build/dev/coverage/tests -instr-profile=tests.profdata
```

In this example, the table has one file row. It shows that 87.50% of the
regions of `tests.rr` executed. The section "Coverage Scope" tells how to put
a library in the scope.

To read the counts of one file, give the file after the executable:

```sh
llvm-cov show ./reussir-build/dev/coverage/tests -instr-profile=tests.profdata tests.rr
```

This is the part of the output for `grade`:

```
    4|      2|fn grade(score: u64) -> u64 {
    5|      2|    if score >= 90 {
    6|      1|        4
    7|      1|    } else {
    8|      1|        if score >= 80 {
    9|      1|            3
   10|      0|        } else {
   11|      0|            0
   12|      0|        }
   13|      1|    }
   14|      2|}
```

The tests do not have a score less than 80. Add a test for this branch.

== Coverage of a Fuzz Corpus

With `--fuzzer`, SanitizerCoverage guides `libFuzzer`. `libFuzzer` keeps the
inputs that execute new code in a corpus directory. SanitizerCoverage does
not show which source lines a corpus executes. Source-based code coverage
shows these lines. The new question is: which lines does the corpus not
execute?

The four steps do not change. The execution in step 2 is a replay: the fuzz
target executes each corpus input one time. The command `rene coverage` does
the four steps.

Add a fuzz target to the targets in `rene.ncl`:

```
suite = { kind = 'executable, path = "suite.rr", fuzzer = true },
```

Write `suite.rr`. A fuzz target has no `#[main]` function. The fuzzer harness
calls the entry point `reussir_fuzz_init`. The case `bounded` gets its score
from the fuzzer:

```rust
import test::domain::u8_domain;
import test::expect::expect;
import test::expect::should_be;
import test::fuzz::fuzz_init;
import test::tree::TestTree;

fn grade(score: u8) -> u64 {
    if score >= 90 {
        4
    } else {
        if score >= 80 {
            3
        } else {
            0
        }
    }
}

pub fn fuzz_entry() {
    fuzz_init(TestTree::group("grade")
        .with_case("top", || should_be(grade(95), 4))
        .with_fuzz("bounded", u8_domain(), |score: u8| expect(grade(score) <= 4, "grade too large")));
}

extern "C" trampoline "reussir_fuzz_init" = fuzz_entry;
```

Make a corpus. Compile the fuzz target without source-based code coverage,
and let it operate for five seconds:

```sh
rene build --bin suite
mkdir corpus
./reussir-build/dev/suite corpus -max_total_time=5
```

Make the report of the corpus. The arguments after `--` go to `llvm-cov`.
Here they select the file:

```sh
rene coverage suite corpus --llvm-cov show -- suite.rr
```

This is the part of the report for `grade`:

```
    7|      3|fn grade(score: u8) -> u64 {
    8|      3|    if score >= 90 {
    9|      2|        4
   10|      1|    } else {
   11|      1|        if score >= 80 {
   12|      0|            3
   13|      1|        } else {
   14|      1|            0
   15|      1|        }
   16|      1|    }
   17|      3|}
```

In this example, the corpus has two inputs. Your corpus can be different.
Line 8 has the count 3: the case `top` executes one time, and each corpus
input executes one time. Line 12 has the count 0. Thus the corpus has no
score from 80 to 89. The output of `libFuzzer` does not show this.

== The `rene coverage` Command

The command `rene coverage` compiles an executable target with coverage,
executes it, and writes the report to `stdout`:

```
rene coverage [OPTIONS] <TARGET> [ARGS]... -- [LLVM_COV_ARGS]...
```

The argument `TARGET` identifies an executable target in the manifest. The
arguments `ARGS` go to the executable. The command does these steps:

+ It compiles the target as `rene build --instrument-coverage --bin <TARGET>`
  does.
+ It executes the target with `ARGS`. The output of the target goes to
  `stderr`.
+ It merges the raw profiles with `llvm-profdata merge -sparse`.
+ It writes the report with `llvm-cov`.

A fuzz target is an executable target with `fuzzer = true` in the target or
profile. For a fuzz target, `ARGS` gives corpus directories or input files.
`rene coverage` executes a fuzz target one time on each corpus input
(`-runs=0`).

An argument for the executable that starts with `-` needs the option
`--run-arg`. You can give this option more than one time. These arguments go
before `ARGS`. For example, this command gives `--match list/len` to a test
suite:

```sh
rene coverage tests --run-arg=--match list/len
```

The options `--profile`, `--linker`, `-j`, `--manifest-path` and `--build-dir`
have the same function as in `rene build`. The option `--llvm-cov` selects the
`llvm-cov` command:

/ `report`: A summary for each source file. This is the default.
/ `show`: Each source line with its execution count.
/ `export`: The coverage data as JSON.

The arguments after `--` go to `llvm-cov`. For example:

```sh
rene coverage suite corpus
rene coverage suite corpus --llvm-cov show -- -format=html -output-dir=coverage-html
rene coverage suite corpus --llvm-cov export -- -format=lcov > suite.lcov
```

`rene coverage` writes the merged profile adjacent to the executable, as
`<executable>.profdata` (for example `reussir-build/dev/coverage/suite.profdata`).
You can give it to `llvm-cov` again with other options. Each execution removes
the raw profiles from the previous execution. Thus the report shows only the
last execution.

`rene` finds `llvm-profdata`, `llvm-cov` and `llvm-cxxfilt` on `PATH`. To use
other tools, set `REUSSIR_LLVM_PROFDATA`, `REUSSIR_LLVM_COV` and
`REUSSIR_LLVM_CXXFILT` to their paths. `rene` gives `llvm-cxxfilt` to
`llvm-cov` as the demangler of the function names. If a tool is missing,
`rene` stops before it compiles the target.

== Coverage with `rene build`

The command `rene build --instrument-coverage` compiles each package with
`rrc --instrument-coverage`. The profile field `instrument_coverage = true` in
`rene.ncl` has the same effect for that profile. With `--instrument-coverage`,
`rene` puts the output files in `<build-dir>/<profile>/coverage/`. Thus it
does not replace the usual output files of the same profile.

== Coverage with `rrc`

`rene` gives `--instrument-coverage` to `rrc`. You can also use `rrc`
directly on one source file.

To link an executable, `rrc` must find the libraries of the Reussir runtime.
`rene` gives their directories to `rrc`. When you use `rrc` directly, give
each directory with `--polyffi-libdir`, or set `REUSSIR_RUSTC_DEPS` to the
list of the directories. If `rrc` does not have the directories, it stops
with this error:

```
error: cannot locate the Reussir runtime for the link step: pass --polyffi-libdir or set REUSSIR_RUSTC_DEPS
```

For a package with no targets, `rene build` compiles the runtime and prints
the directories, one on each line. These commands make such a package and
set the variable on Linux:

```sh
mkdir -p runtime/src
touch runtime/src/lib.rr
echo '{ package = { name = "runtime", version = "0.1.0" } }' > runtime/rene.ncl
export REUSSIR_RUSTC_DEPS=$(cd runtime && rene build | paste -sd:)
```

Then the four steps are the same as with `rene`:

```sh
rrc main.rr --emit executable --relocation-mode pic --instrument-coverage -o main
LLVM_PROFILE_FILE=main.profraw ./main
llvm-profdata merge -sparse main.profraw -o main.profdata
llvm-cov report ./main -instr-profile=main.profdata -Xdemangler=llvm-cxxfilt
```

`--emit executable` is necessary. Without it, `rrc` writes an object file.

The driver `rrc` links the profile runtime of the Rust toolchain,
`profiler_builtins`, into the executable. The profile runtime writes the raw
profile. Without this runtime, `rrc` stops with an error.

== Coverage Scope

The coverage scope selects the functions that get counters. The scope applies
to SanitizerCoverage and to source-based code coverage. A function that is not
in the scope gets no counters, and the report does not show it. Each scope is
a prefix of demangled paths: a package, a module or a function.

With `rene`, the default scope of a coverage build is the package of the
manifest. Thus the report shows your source files, and it does not show the
files of the dependencies. The profile fields `coverage_include` and
`coverage_exclude` in `rene.ncl` give a different scope:

```
profiles.dev = {
  coverage_include = ["my_package", "std::collections"],
  coverage_exclude = ["my_package::generated"],
},
```

A `coverage_include` field replaces the default scope. Thus include your
package also when you add a dependency. The fields apply to each compile of
the profile that has coverage: a fuzz build (`fuzzer = true`), a
SanitizerCoverage build (`sancov`) and a coverage build.

`rene` gives the fields to `rrc` as the options `--coverage-include` and
`--coverage-exclude`. The names `--sancov-include` and `--sancov-exclude`
select the same options. `rrc` has no default scope for source-based code
coverage. With `--fuzzer`, `rrc` excludes the `test` package by default. An
explicit `--coverage-include` replaces this default. If a compile has no
coverage, the scope options have no effect.

== Limits

- A function with no source location gets no counters.
- The counters make a coverage executable slower and larger than a usual
  executable.
- Use `llvm-profdata` and `llvm-cov` from the LLVM version that Reussir uses.
  Tools from a different version cannot read the raw profile or the coverage
  mapping.
- If the target stops with a failure status, `rene coverage` stops before it
  merges the profiles, and writes no report. A fuzz target that crashes on a
  corpus input is an example.
