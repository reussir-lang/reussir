#import "/book.typ": book-page

#show: book-page.with(title: "Source-Based Code Coverage")

= Source-Based Code Coverage

Source-based code coverage shows which parts of your `.rr` source files a
program executes, and how many times. Reussir writes the coverage data in the
LLVM format that clang (`-fprofile-instr-generate -fcoverage-mapping`) and
rustc (`-C instrument-coverage`) also use. Thus you read the data with the
LLVM tools `llvm-profdata` and `llvm-cov`.

With `--fuzzer`, SanitizerCoverage guides `libFuzzer`. SanitizerCoverage does
not show which source lines a corpus executes. Source-based code coverage
shows these lines.

== How It Works

Source-based code coverage has these steps:

+ The compiler adds a counter at each function entry and at each branch.
+ The compiler writes a coverage mapping into the object file. The mapping
  gives the source region of each counter.
+ At exit, the program writes its counters to a raw profile (a `.profraw`
  file).
+ `llvm-profdata merge` merges the raw profiles into an indexed profile (a
  `.profdata` file).
+ `llvm-cov` reads the indexed profile and the coverage mapping of the
  executable. Then it writes the report.

== Coverage with `rrc`

Give `--instrument-coverage` to `rrc`. These commands compile a program,
execute it, and write a summary:

```sh
rrc main.rr --emit executable --relocation-mode pic --instrument-coverage -o main
LLVM_PROFILE_FILE=main.profraw ./main
llvm-profdata merge -sparse main.profraw -o main.profdata
llvm-cov report ./main -instr-profile=main.profdata -Xdemangler=llvm-cxxfilt
```

`LLVM_PROFILE_FILE` sets the path of the raw profile. If you do not set it,
the program writes `default.profraw` in the current directory.

The driver `rrc` links the profile runtime of the Rust toolchain,
`profiler_builtins`, into the executable. The profile runtime writes the raw
profile. Without this runtime, `rrc` stops with an error.

Reussir symbols use the v0 symbol format of Rust. `-Xdemangler=llvm-cxxfilt`
shows the function names in the report as Reussir paths.

== Coverage with `rene`

The command `rene build --instrument-coverage` compiles each package with
`rrc --instrument-coverage`. The profile field `instrument_coverage = true` in
`rene.ncl` has the same effect for that profile. With `--instrument-coverage`,
`rene` puts the output files in `<build-dir>/<profile>/coverage/`. Thus it
does not replace the usual output files of the same profile.

== Coverage Report of an Executable Target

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

== Read the Report

`llvm-cov report` writes a table with one row for each source file and a
`TOTAL` row. For regions, functions, lines and branches, the table gives the
number, the number that did not execute (the `Missed` column), and the
percentage that executed (the `Cover` column, or `Executed` for functions).

`llvm-cov show` writes each source line with its execution count. In this
part of a `show` report, the corpus executes `small_label` three times, and it
does not execute `large_label`:

```
   11|      3|fn small_label(byte: u8) -> u64 {
   12|      3|    (byte as u64) + 1
   13|      3|}
   14|       |
   15|      0|fn large_label(byte: u8) -> u64 {
   16|      0|    (byte as u64) * 2
   17|      0|}
```

The first column is the line number. The second column is the execution
count. A value of `0` shows a line that did not execute. An empty value shows
a line with no code, for example an empty line or a comment.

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
