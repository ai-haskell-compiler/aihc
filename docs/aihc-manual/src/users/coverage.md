# Program coverage

Program coverage shows the parts of a program that a run used.
Use it to find the parts of a library that the tests do not use.

The compiler puts a tick box on each part that it can count.
When a run evaluates the part, the counter of its box increases by one.
When the program stops, it writes the counters to a `.tix` file.
The build writes the boxes of each module to a `.mix` file.

The two files have the formats of the `hpc` package of GHC.
Thus, the `hpc` tool of GHC and the tools that read its files can also read them.
`aihc coverage` reads them without a tool of GHC.

## Measure the coverage of a test suite

Add `--coverage` to `aihc test`:

```bash
aihc test ./my-package --coverage
```

The command builds the test suites with tick boxes and runs them.
Then, it shows the coverage of each test suite.
This example is the test suite of `aihc-parser`:

```text
Coverage of test suite spec:
 79% expressions used (51642/64603)
 65% boolean coverage (440/675)
      65% guards (306/464), 85 always True, 48 always False, 25 unevaluated
      63% 'if' conditions (134/211), 21 always True, 44 always False, 12 unevaluated
     100% qualifiers (0/0)
100% alternatives used (0/0)
100% local declarations used (0/0)
 93% top-level declarations used (2225/2380)
```

Each test suite writes its counters to a `.tix` file beside its executable.
Before each run, the command removes the old file.
Thus, the counts are the counts of the last run only.

## The counted parts

| Line | Part | A part is used when |
| --- | --- | --- |
| expressions used | Each expression with a place in the source | The run evaluated the expression one or more times. |
| boolean coverage | Each test of a guard and each condition of an `if` expression | The test gave `True` one or more times, and it gave `False` one or more times. |
| top-level declarations used | Each top-level value | The run evaluated the value, or called the function, one or more times. |

The guards and the conditions have more detail:

- "always True" is a test that gave only `True`.
  The code after a `False` result did not run.
- "always False" is a test that gave only `False`.
  The code of the guard did not run.
- "unevaluated" is a test that the run did not evaluate.

A guard that is `otherwise` or `True` cannot give `False`.
Thus, the compiler does not count it as a test.

A part is used when the run evaluated it.
Haskell evaluates an expression only when a different part needs its value.
Thus, an expression that the code mentions but never needs is not used.
For example, in `const 1 (f x)`, the run does not evaluate `f x`.

The compiler does not count these parts at this time:

- The local declarations and the alternatives of a `case` expression.
  Their lines show `(0/0)`.
  The expressions in them have their own boxes.
- The qualifiers of a list comprehension.
- The code that the compiler makes, for example the derived instances and the entry module of an executable.
- The two sides of a `RULES` pragma.

## Show the coverage of each module

Use `aihc coverage report` with the `.tix` file:

```bash
aihc coverage report --per-module path/to/spec.tix
```

`aihc test --coverage` shows the full command for each test suite.
The command finds the `.mix` files in each directory `hpc` below the current directory.
To give the directories, use `--hpcdir`.

| Option | Meaning |
| --- | --- |
| `--per-module` | Also show one line for each module. |
| `--hpcdir DIR` | Read the `.mix` files in `DIR`. Give the option again to add a directory. |
| `--module PREFIX` | Show only the modules whose names start with `PREFIX`. Give the option again to add a prefix. |

The numbers of a test suite include the modules of the test suite.
To show only the modules of a library, use `--module`:

```bash
aihc coverage report --per-module --module Aihc.Parser path/to/spec.tix
```

```text
 88% expressions used (33438/37985)
 70% boolean coverage (390/551)
      70% guards (285/405), 69 always True, 38 always False, 13 unevaluated
      71% 'if' conditions (105/146), 8 always True, 31 always False, 2 unevaluated
     100% qualifiers (0/0)
100% alternatives used (0/0)
100% local declarations used (0/0)
 96% top-level declarations used (1271/1318)

module                                                  expressions        top-level         booleans
Aihc.Parser                                         87%   329/376   100%    18/18     25%     1/4
Aihc.Parser.Internal.CheckPattern                   76%   427/555    88%     8/9      61%     8/13
...
```

## Show the coverage in HTML

`aihc coverage lcov` writes the coverage in the LCOV format.
The `genhtml` tool of LCOV makes HTML pages from it.
Many editors can also show an LCOV file in the source.

```bash
aihc coverage lcov --srcdir ./my-package --output coverage.info path/to/spec.tix
genhtml coverage.info --output-directory coverage-html
```

The LCOV file has these parts:

| LCOV record | Content |
| --- | --- |
| Function | Each top-level value, with its count. |
| Line | Each line where a box starts. The count of the line is the largest count of these boxes. Thus, a line with one used expression and one unused expression shows as covered. Use the branch records and `aihc coverage report` to find the unused parts of a line. |
| Branch | Each test of a guard or an `if` condition, with a count for `True` and a count for `False`. |

The paths in the `.mix` files are relative to the root of the package of the module.
If the program has modules of more than one local package, use `--module` to select the modules of one package.
Give the root with `--srcdir`.
The default is the current directory.

## Build a program with tick boxes

`aihc build` and `aihc run` also accept `--coverage`:

```bash
aihc build ./my-package --coverage -O1
./prog
aihc coverage report prog.tix
```

When the program stops, it writes the counters to a `.tix` file.
The default file is the name of the program with `.tix` added, in the current directory.
To write the counters to a different file, set `HPCTIXFILE`:

```bash
HPCTIXFILE=run1.tix ./prog
```

If the file exists when the program starts, the program adds its counts to the counts of the file.
Thus, more runs of the same build give the sum of the runs.
This is the same as in GHC.
A module that is in the file but that the run did not use stays in the file.
A module of a different build starts again at zero.

## Use the tools of GHC

The `hpc` tool of GHC reads the files of AIHC.
Give it the directories of the `.mix` files and the root of the package:

```bash
hpc report --hpcdir=.aihc-target/arm64-macos-apple/test/my-package/spec/hpc spec.tix
hpc markup --hpcdir=.aihc-target/arm64-macos-apple/test/my-package/spec/hpc --srcdir=. spec.tix
```

The name of each module in the `.tix` file is the name of the module, without the name of its package.

The `Trace.Hpc.Reflect` module of the `hpc` package reads the counters of the running program.
It gives the modules that the run used up to that time.

## Cost and limits

- Only the programs that you build and the local packages get tick boxes.
  A local package is a directory with a `.cabal` file or a package of `cabal.project`.
  Thus, the library of the package of an executable or a test suite also gets them.
  The packages from Hackage and the core libraries do not.
- The packages with tick boxes get no System FC optimization passes.
  Thus, no pass copies a box into a different module, or removes a box.
  The dependencies keep the passes of the optimization level.
- `--coverage` does not accept `-O2`, `-Os`, or `--lto`.
  These levels optimize the program as one unit.
  Use `-O0` or `-O1`.
- A program with tick boxes runs more slowly, because each box adds a test and an increment.
- The counters are not atomic, as in GHC.
  Two capabilities that increase one counter at the same time can lose a count.
  A counter that is not zero stays not zero.
- Only the POSIX targets support `--coverage`.
  The `wasm32-wasip3` target does not.
- The store keeps a package with tick boxes apart from the same package without them.
