# Command line

The `aihc` executable has these commands.

| Command | Purpose |
| --- | --- |
| `aihc build INPUT` | Build one executable from a main module, or every executable of a Cabal package. |
| `aihc coverage report TIX` | Show the program coverage of a run. See [Program coverage](coverage.md). |
| `aihc fuzz INPUT` | Find inputs that make an executable fail. See [Fuzz a program](fuzz.md). |
| `aihc install PACKAGE` | Build and install one Cabal library into the store. |
| `aihc link-exe BUNDLE` | Link one executable from a bundle that `build --no-link` wrote. |
| `aihc plan INPUT` | Solve the dependency plan of a Cabal package and print it. |
| `aihc repl` | Read Haskell inputs and evaluate each of them in one session. |
| `aihc test INPUT` | Build the test suites of a Cabal package and run each of them. |
| `aihc upgrade` | Install the latest release and keep the older versions. |

Use `aihc COMMAND --help` to get the full option list of each command.

## Inputs

`INPUT` and `PACKAGE` accept these forms:

| Form | Example | Meaning |
| --- | --- | --- |
| Main module | `Main.hs` | One Haskell file with a `main` function. Only `aihc build` accepts this form. |
| Local package | `./my-package` | A directory with a `.cabal` file. |
| Hackage package | `text` or `text-2.1.4` | A package from Hackage, with an optional version. |
| Project target | `exe:aihc`, `aihc:test:spec`, or `aihc` | A package of `cabal.project`, or one of its executables or test suites. |
| All packages | `all` | Every package of `cabal.project`. Only `aihc test` accepts this form. |

The root directory of a project is not a package if it has no `.cabal` file.
Then use a project target, and not `.`.

## Build

```bash
aihc build INPUT [OPTIONS]
```

| Option | Meaning |
| --- | --- |
| `--output PATH` | Write the executable to `PATH`. For a package, write the executables under the directory `PATH`. |
| `--source-dir DIR` | Add a source directory for a main module. The default directory is `.`. |
| `--package CONSTRAINT`, `-p` | Add an installed package constraint for a main module. |
| `--executable NAME` | Build only the named executable of a package. |
| `--target TARGET` | Select the target. See [Select a target](getting-started.md#select-a-target). |
| `-O LEVEL` | Select the optimization level. See [Optimization levels](#optimization-levels). |
| `--lto` | Compile each module to System FC only, and compile the merged program once. |
| `--object-model MODEL` | Select the object model of a program at `-O2` or `-Os`: `enumerated` (the default) or `indirect`. See [Object model](#object-model). |
| `-WFLAG`, `-w` | Select the warnings of the local packages. See [Warnings](warnings.md). |
| `--profile` | Give each function a cost centre. The program writes a time and allocation profile when it stops. See [Profiling](profiling.md). |
| `--info-table-map` | Give each info table of the local packages its source: the binding, the module, the file, and the span. `GHC.InfoProv.whereFrom`, the eventlog, and the `-hi` heap profile use it. See [Info table map](profiling.md#info-table-map). The `wasm32-wasip3` target does not have this option. |
| `--no-link` | Compile only. Write the objects and a `link.args` response file to a bundle directory. |
| `--ticky` | Count the entries of each function. See [Ticky counters](ticky-counters.md). |
| `--coverage` | Count the evaluations of each part of the local packages. See [Program coverage](coverage.md). |
| `--verbose` | Print each build step. |
| `--print-timings` | Print the time of each compiler stage, and the time of each FC pass of each module. For a `--lto` link, also print the time of each FC pass, of GRIN, of the points-to analysis, of the object, and of the native link. See [Pass timings](#pass-timings). |
| `--timing-report FILE` | Write the time and the throughput of each compiler stage for each module group to `FILE`. See [Stage report](#stage-report). |

## Test

```bash
aihc test INPUT [OPTIONS]
```

The command builds each `exitcode-stdio-1.0` test suite of the package as an executable.
Then, it runs each test suite in the directory of its package.
The command writes `Test suite NAME: PASS` or `Test suite NAME: FAIL` for each test suite, and then the count of the test suites that passed.
If a test suite fails, the command fails.
With `all`, the command tests each package of the project that has a test suite.
The command compiles the test suites and their dependencies at `-O1` by default, as `aihc run` does.

| Option | Meaning |
| --- | --- |
| `--test-suite NAME` | Build and run only the named test suite of a package. |
| `--test-option ARG` | Give `ARG` to each test suite. Give the option again to add an argument. |
| `--target TARGET` | Select the target. See [Select a target](getting-started.md#select-a-target). |
| `-O LEVEL` | Select the optimization level. See [Optimization levels](#optimization-levels). |
| `--lto` | Compile each module to System FC only, and compile the merged program once. |
| `--object-model MODEL` | Select the object model of a program at `-O2` or `-Os`: `enumerated` (the default) or `indirect`. See [Object model](#object-model). |
| `-WFLAG`, `-w` | Select the warnings of the local packages. See [Warnings](warnings.md). |
| `--coverage` | Count the evaluations of each part of the local packages, and show the coverage of each test suite. See [Program coverage](coverage.md). |
| `--verbose` | Print each build step. |

## Upgrade

```bash
aihc upgrade [OPTIONS]
```

The command downloads the latest release of `aihc` for the host from GitHub.
It checks the SHA-256 digest and starts the new executable one time.
The command writes to the directory of the executable that you started.
Each version has its own file, and the symbolic link `aihc` selects a version:

```text
aihc -> aihc-1.5.0
aihc-1.4.0
aihc-1.5.0
```

If `aihc` is a plain file, the first upgrade keeps it as the file of its version.
If a step fails, `aihc` does not change.

To change to a version, use `--version`.
If the file of that version is in the directory, the command does not download the executable again.
Releases up to 1.3.0 do not have the command `upgrade`.
If `aihc` is one of these releases, start a newer version by its name, for example `aihc-1.5.0 upgrade`.

The command does not delete old versions.
It shows their names, and you can delete the files that you do not need.

If you cannot write to the directory of the executable, the command stops.
Then, it shows the command to run with `sudo`.
If the executable is from Nix, Homebrew, or a system package, the command stops.
Then, use that package manager to upgrade `aihc`.

| Option | Meaning |
| --- | --- |
| `--check` | Only tell if a newer release is available. |
| `--version VERSION` | Install or select the release `VERSION`. It can be older than the current `aihc`. |

## Repl

```bash
aihc repl [OPTIONS]
```

The command reads one input from each line and evaluates it.
The command runs each input in one engine.
The engine stays alive, thus a later input can use the names of the earlier inputs.
The command has two engines:

- The native engine is the default on ARM64 macOS and on AMD64 Linux.
  The command builds one native program with the packages of the session.
  Then it compiles each input to native code and loads the code into the memory of the program.
  The command does not link an executable or a library for an input.
- The `wasm` engine compiles each input to WebAssembly and runs it in one instance in Node.js.
  This engine needs the `wasm32-wasip3` toolchain and Node.js.

| Input | Example | Result |
| --- | --- | --- |
| Declarations | `f x = x + 1` or `let y = 2` | The names are available to the subsequent inputs. |
| Bind statement | `text <- readFile "notes.txt"` | The command runs the action one time. The names get the result. |
| Expression | `f 2` | The command shows the value. If the expression is an action, the command runs it and shows its result. The name `it` gets the value or the result. |
| Import | `import Data.List (sort)` | The subsequent inputs can use the names of the module. |
| `:{` | | Start an input of more than one line. The line `:}` is its end. |
| `:set -XNAME` | `:set -XLambdaCase` | Set a language extension for the subsequent inputs. |
| `:doc NAME` | `:doc otherwise` | Show the documentation comment of a name. The name can be from an input or from a package. |
| `:help` | | Show the commands. |
| `:quit` | | Stop the session. |

A new definition of a name hides the earlier definition.
An exception in an input is a message, and the session continues.
The code can write to the standard output and to the standard error.
The code cannot read the standard input.

The `wasm` engine has a sandbox.
The code can read the files of the current directory.
The code cannot write files or use the network.

> **Warning:** The native engine has no sandbox.
> The code of an input has all the access of the user.

| Option | Meaning |
| --- | --- |
| `--engine native\|wasm` | Select the engine. The default is `native` on a host that aihc supports. |
| `--package CONSTRAINT`, `-p` | Add a package that an input can import. The package `base` is always available. |
| `--build-root DIR` | Keep the files of the session under `DIR`. The default is a temporary directory. |

The command has these limits:

- In the `wasm` engine, a pattern match that fails stops the session, because the compiled code traps.
- In the native engine, a fatal error of the code stops the session.
- The location in a compiler message refers to the module that the command generates for the input.
- An expression that has no `Show` instance and is not an action compiles four times before the command shows the message.
- An import with an import list and a later definition of the same name give an ambiguous name.

## Install

```bash
aihc install PACKAGE [OPTIONS]
```

| Option | Meaning |
| --- | --- |
| `--immutable` | Install a local package into the store as if it were a Hackage release. |
| `--reinstall` | Build the package again when it exists. |
| `--no-code` | Check the package but do not generate code. |
| `--verbose` | Print each installation step. |
| `--print-timings` | Print the time of each compiler stage, and the time of each FC pass of each module. See [Pass timings](#pass-timings). |
| `--timing-report FILE` | Write the time and the throughput of each compiler stage for each module group to `FILE`. See [Stage report](#stage-report). |

## Stage report

`--timing-report FILE` writes a report of the compile to `FILE`.
Use it to find a source that is much slower to compile than the other sources.

The report has one row for each unit and stage.
A unit is a strongly connected group of modules.
The stages are parse, splice, resolve, type-check, desugar, optimize, grin, native, and backend-other.
The throughput of a row is the size of the sources of the unit divided by the time of the stage.
The size of a module is the size of its file or of its text after CPP, whichever is larger.

The report starts with a summary of each stage.
Then it has one table for each stage, and a last table with the sum of the stages of each unit.
Each table starts at the unit with the lowest throughput.
The `slowdown` column divides the median throughput of the stage by the throughput of the unit.
The `excess_ms` column gives the time that the unit uses more than a unit with the median throughput.
A small module can have a low throughput only because each unit has a fixed cost.
Thus, also look at `excess_ms`.

A stage that reused its artifacts from an earlier build is not in the report.
For a full report, build into an empty build root with `--build-root`.

The times are wall times.
In a parallel build, a task also waits for locks and for the garbage collector.
For times with less noise, use one capability:

```bash
aihc install PACKAGE --timing-report report.txt +RTS -N1 -RTS
```

The command writes the report also when the build fails or when you stop it.

When the build optimizes each module, the report ends with an `FC passes` table.
The table has one row for each System FC pass.
A row gives the time of the pass, summed over all the units, and its percent of the optimize stage.
It also gives the unit where the pass used the most time.
The table starts at the pass with the most time.
The optimize stage also has the graft and the strip of the interfaces.
Without `--print-timings`, the graft is lazy, and the first pass of each module has its time.

## Pass timings

With `--print-timings`, a build that optimizes each module prints the FC steps of each module.
Each line starts with the package and the module, because the units of a parallel build print in any order.
A module has these lines:

- `graft FC interfaces`: the copy of the imported bodies into the module.
- `FC pass NAME`: one line for each pass, in the order of the plan.
- `FC passes total`: the sum of the passes.
- `strip FC interfaces`: the end of the passes and the removal of the imported bodies.

With one capability (`+RTS -N1 -RTS`), each line, but the total, also gives the live heap after the step, for example `(live heap 412.3 MiB)`.
A full collection after each step gives this value.
With more capabilities, the build does no such collection, and the lines give no live heap.
A full collection stops all the capabilities, thus it makes the steps of the other modules slower.

The compiler forces the FC program after each step, so the time of a step does not include work of another step.
The full collections are not part of the step times or of the optimize stage time.
A build without `--print-timings` does not force the graft and does no full collection.

A `--lto` build does not optimize each module.
Its link prints the FC passes of the whole program instead.

## Progress output

`aihc build`, `aihc install`, and `aihc test` write their progress to the standard error stream.
The result goes to the standard output stream: the store entry of an install, the path of each executable, or the result of each test suite.

When the standard error stream is a terminal, the commands show a live view.
The view starts with the plan: the number of packages and executables, and their names.
Below the plan, a small frame redraws in place.
Its first line has a bar of all the modules of the plan, and counts the packages that are complete, the busy threads, and the time.
The next lines name the packages that received work last, several to a line, each with its compiled module count.
The last line counts the packages that the store holds, the running tasks of each kind, the other packages that compile, and the packages that wait.
A package that is complete stays on the screen above the frame, with its module count and its time.

When the standard error stream is not a terminal, the commands write one line for each step.
The lines name the plan, each package that the store holds, each package that builds, each executable that links, and each item that is complete.
Set `NO_COLOR` to remove the colors from the live view.
Set `TERM=dumb` to get the plain lines on a terminal.

## Dependency plans

`aihc build`, `aihc install`, `aihc plan`, and `aihc test` solve the dependency plan of a package.
The commands write the plan to `aihc.lock` in the package directory.

| Option | Meaning |
| --- | --- |
| `--constraint CONSTRAINT` | Restrict the plan. `NAME RANGE` fixes the versions of a package. `NAME +flag` and `NAME -flag` fix one of its Cabal flags. |
| `--workspace DIR` | Take the sources of a dependency from `DIR/NAME` before Hackage. |
| `--locked` | Take the plan from `aihc.lock`. Fail if the lock is absent or stale. |
| `--update` | Ignore `aihc.lock`, solve the plan again, and rewrite the lock. |
| `--update-package NAME` | Ignore what the lock says about `NAME` and the packages that depend on it. |

## hsc2hs

A package can have `.hsc` files.
`aihc build`, `aihc install`, `aihc run`, and `aihc test` give each `.hsc` file to `hsc2hs`.

| Option | Meaning |
| --- | --- |
| `--hsc2hs=builtin` | Use the hsc2hs of AIHC. This is the default. |
| `--hsc2hs=system` | Use the hsc2hs on the `PATH`. |
| `--hsc2hs=PATH` | Use the hsc2hs at `PATH`. |

The hsc2hs of AIHC comes from a release of [aihc-bootstrap](https://github.com/ai-haskell-compiler/aihc-bootstrap).
AIHC downloads it when a package first needs it.
AIHC checks the SHA-256 digest of the download.
Then AIHC keeps it in `$XDG_CACHE_HOME/aihc/tools/`.
Thus, you do not have to install hsc2hs.

With `--offline`, AIHC does not download hsc2hs.
If the cache does not have it, the build stops.
On a host that does not have a release, AIHC uses the hsc2hs on the `PATH`.
The `linux-amd64-portable` executable of AIHC does the same, because the released hsc2hs needs a recent processor.

If you do not give `--hsc2hs`, you can set `AIHC_HSC2HS` to the path of an hsc2hs.
The option `--hsc2hs` overrides this variable.

## Literate Haskell

AIHC reads the program in a `.lhs` file and ignores the other text.
A file can use one of these styles:

| Style | Program text |
| --- | --- |
| Bird tracks | Each line that starts with `>` |
| LaTeX | The lines between `\begin{code}` and `\end{code}` |
| Markdown | The fenced code blocks with the class `haskell` and without the class `ignore` |

One file can use bird tracks and LaTeX blocks together.
AIHC reads the Markdown blocks only if the file has no bird tracks and no LaTeX blocks.

Put a blank line between a line with a bird track and a line of text.
If there is no blank line, AIHC reports an error, as GHC does.
To ignore such errors, put `-optL -q` in the `ghc-options` of the component.

To use a different program for the markup, put `-pgmL PROGRAM` in the `ghc-options`.

## Optimization levels

| Level | Meaning |
| --- | --- |
| `-O0` | Run one short inliner pass. |
| `-Os` | Run the shrinking inliner. Compile the whole program at once. |
| `-O1` | Run the shrinking inliner and the growing inliner. |
| `-O2` | Run the standard optimization passes. Compile the whole program at once. |

Clang receives the same level for C sources.

### Modules without optimization

At `-O1`, a module with the GHC option `-O0` gets the passes of `-O0`, as in GHC.
Use this option for a module with a large quantity of code that runs one time, for example a test module.
Such a module compiles faster, and its code is slower.

Give the option in the `ghc-options` field of a component, or in an `OPTIONS_GHC` pragma of a module:

```haskell
{-# OPTIONS_GHC -O0 #-}
```

The pragma of a module replaces the option of its component.
If one place has more than one level, the last level has the effect.

The option can only turn the optimization off.
The options `-O1` and `-O2` of a module do not give it more passes than the level of the build.
At `-O2` and `-Os`, the compiler optimizes the whole program at once, so the option has no effect on the passes.

### The level of the dependencies

The dependencies are the Hackage packages, the core libraries, and the build tools.
At `-O0`, the dependencies have the level 1, and the local packages and the executables have the level 0.
At the other levels, and with `--lto`, all packages have the level of `-O`.

The dependencies compile one time for each store.
Thus only the first build takes more time.
The program is faster, because programs often use most of their time in the dependencies.
A build at `-O1` uses the same packages of the store.

The option `--dependency-optimization LEVEL` gives a different level to the dependencies.
This command compiles all packages at `-O0`, and the first build is as fast as possible:

```sh
aihc build my-program -O0 --dependency-optimization 0
```

If the two levels are different, use only the levels 0 and 1, and do not use `--lto`.
The levels 2 and s optimize the program and its dependencies together, thus such a build has one level.
The commands `build`, `install`, `run`, and `test` accept the option.
`aihc install` always compiles the named package at the level of `-O`.
To put a package into the store for the builds with the default levels, use `aihc install NAME -O1`.

### Object model

The object model tells a program how to evaluate a thunk and how to apply a closure.
The option `--object-model MODEL` selects it for a program at `-O2` or `-Os`.

| Model | Meaning |
| --- | --- |
| `enumerated` | The default. Each object has a tag, and the program selects a direct call with it. The program is smaller. |
| `indirect` | Each object has the address of its info table. The program jumps to the code that the table names. |

At `-O2`, a function of an `enumerated` program can also return a constructor in registers.
An `indirect` program always returns the pointer of an object.

The option has no effect on these programs, which always use `indirect`:

- A program at `-O0` or `-O1`, also with `--lto`.
- A program for the `wasm32-wasip3` target.

The two models use the same packages of the store.
Thus a change of the option compiles only the program again.

### Assertions

At `-Os`, `-O1`, and `-O2`, the compiler removes each use of `assert`, as GHC does with `-O`.
A use `assert condition value` then gives `value`, and the program does not examine `condition`.
At `-O0`, the compiler keeps each assertion of the local packages.
By default, the dependencies have the level 1, thus they have no assertions.
With `--lto` or `--dependency-optimization 0`, the dependencies have the level 0, and they keep their assertions.

These GHC options change this choice:

| Option | Effect |
| --- | --- |
| `-fignore-asserts` | Remove each assertion at each level. |
| `-fno-ignore-asserts` | Keep each assertion at each level. |
| `-O`, `-O1`, `-O2` | The same effect on assertions as `-fignore-asserts`. |
| `-O0` | The same effect on assertions as `-fno-ignore-asserts`. |

Give these options in the `ghc-options` field of a component, or in an `OPTIONS_GHC` pragma of a module.
The pragma of a module replaces the option of its component.
If one place has more than one of these options, the last option has the effect.

### Strict fields

A constructor can store the contents of a strict field in place of a pointer to its value.
Then the field is unpacked.
AIHC can unpack a field if its type has only one constructor and is not recursive.
AIHC cannot unpack a type if its constructor has a context or an existential type.

The pragma of the field and the options of the module select the strict fields that AIHC unpacks:

| Pragma | Default | With `-funbox-strict-fields` |
| --- | --- | --- |
| `UNPACK` | Unpack the field. | Unpack the field. |
| No pragma | Unpack the field if the result is one word. | Unpack the field. |
| `NOUNPACK` | Do not unpack the field. | Do not unpack the field. |

The option `-fno-unbox-strict-fields` selects the default again.
The options have the same effect at each optimization level.
They apply to the constructors that the module declares.
A module that imports a constructor uses the layout of the module that declares it.
A `.hs-boot` file uses the options of its module.

Give these options in the same places as the options for assertions.
The same rules select the option that has the effect.

## Linker

AIHC links an executable through `clang`.

On Linux, AIHC uses LLD if `ld.lld` is on the path.
With the `clang` wrapper of Nix, the `ld.lld` must be a wrapper for the same C library.
`llvmPackages.bintools` has this wrapper, and the `lld` package does not.
If there is no applicable `ld.lld`, `clang` selects its default linker, which is usually GNU ld.
GNU ld takes approximately five times longer for a large program.
The two linkers give executables with different bytes, thus the linker is a part of the link stamp.
The linker does not change the objects or the store.

To select a linker, add `-fuse-ld` to the `ld-options` of the executable or of a library below it.
For example, `ld-options: -fuse-ld=ld` selects the default linker of `clang`.
AIHC then does not select LLD.

On macOS and for WebAssembly, AIHC does not select a linker.

## Store and build root

AIHC keeps installed libraries in a store.
It keeps the module artifacts of a build under `.aihc-target`.

| Option | Meaning |
| --- | --- |
| `--store DIR` | Override the store root. |
| `--build-root DIR` | Write the module artifacts under `DIR` instead of `.aihc-target`. |

The build root also keeps two stamps.
A stamp records SHA-256 digests and no time.

- The link stamp records the digests of the inputs of a link.
  If no input changed and the executable exists, AIHC does not link the executable again.
- `aihc run` writes a run stamp for a local package that has a lock file.
  The run stamp records the digests of the lock file, the project files, and each file of each local package.
  In a development build of AIHC, it also records the digests of the core libraries and of the patches for Hackage releases.
  If no digest changed, `aihc run` starts the executable immediately.
  It does not make a plan, compile modules, or link.
  In this case, AIHC does not show the warnings of the earlier build again.
  If `AIHC_CORE_LIBS_ROOT` or `AIHC_PRIM_SRC` is set, AIHC does not use a run stamp.

## Debug options

These options keep intermediate files or add run-time checks.

| Option | Meaning |
| --- | --- |
| `--keep-core` | Keep the System FC files. They are binary. Use `aihc-dev fc-print` to show one. |
| `--keep-grin` | Keep the GRIN files. |
| `--keep-lir` | Keep the Lir files. |
| `--keep-native` | Keep the native output files. |
| `--remarks` | Write the optimization remarks of the System FC passes to `remarks.jsonl` files. Refer to [Optimization remarks](../developers/optimization-remarks.md). |
| `--lint` | Run the lint checks of each intermediate language. |
| `--check-prim-bounds` | Check the index of each array primitive and abort on an out-of-bounds access. |
