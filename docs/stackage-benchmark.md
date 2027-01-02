# Stackage benchmark

`aihc-dev stackage` measures the phases of the compiler over a Stackage snapshot, from the parser to the objects.
It uses one core.

All platforms use one corpus: the text for AMD64 Linux.
The front end does not depend on the platform, thus a run on macOS can use this text.
`codegen` makes the objects of AMD64 Linux on each platform, and no command links or runs them.

## Download the corpus

```sh
just stackage-corpus download
```

This command downloads the published corpus of `lts-25`, thus you do not need the preparation.
To get a different snapshot, put its name after `download`.
The command needs no credentials.

The corpus contains the core libraries of the checkout that made it.
If the core libraries changed much after that, run `just stackage prepare` on AMD64 Linux.
The preparation uses the splices of the downloaded corpus, thus it does not flatten these packages again.

## Publish the corpus

```sh
just stackage-corpus publish
```

Run this command on AMD64 Linux.
It compresses the corpus of a complete preparation, and it uploads the archive to the R2 bucket.
Set `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`, and `AWS_ENDPOINT_URL` first.
The bucket is public.
The command does not change an earlier archive, but the next downloads use the new archive.

## Prepare the corpus

```sh
just stackage prepare
```

This command builds `aihc-dev`, and it runs `aihc-dev stackage prepare` in the `stackage` shell.
This shell has the preprocessors and the C libraries that the packages need.
Put the options of `aihc-dev` after `prepare`.

Run it on AMD64 Linux.
A package with C code, such as `clock`, needs the C headers of Linux.
On a different host, the command stops, thus it does not change a downloaded corpus.
To prepare the text of a different target, give the option `--target`.
This text then has a directory of its own, and a measured run uses it only with the same option.

The command does these steps for the library of each package:

1. It downloads the package, and it runs the configure script.
2. It runs the preprocessors and CPP.
3. It writes the text of each module to the state directory.
4. It runs `aihc flatten` for each package with a Template Haskell splice or a quasi-quote.

The corpus does not contain these packages, because their libraries do not compile without something that is not there:

- A package that needs a package that the snapshot does not have.
  Examples are the library `ghc`, and `Win32` on Linux.
- A package that compiles only on Windows.
  The table `needsWindows` in `Aihc.Dev.Stackage.Snapshot` names the packages whose dependencies do not show this.
- A package that uses a GHC plugin.
  The preparation finds the plugin in the `ghc-options` of the library or in the pragmas of a module.
- A package that needs the output of its custom `Setup.hs`.
  The preparation finds the packages with an exposed module in `autogen-modules` that has no source file.
  The table `needsCustomSetup` in `Aihc.Dev.Stackage.Snapshot` names the packages that need CPP macros.
  Most packages with a custom `Setup.hs` do not need its output, thus they stay in the corpus.
- Each package above such a package.

The preparation prints the names of the packages that it leaves out.

A splice runs compiled code.
Thus step 4 compiles the dependencies of the package.
The corpus then has the text with no splices, and a measured run does not run compiled code.

A splice can use a name that its module does not export, as `deriveJSON` does.
`aihc flatten --allow-hidden-names` lists such names in the flat module.
The preparation then exports these names in the corpus.
It also adds the packages of these names to the dependencies.
Thus the corpus has some exports that the package on Hackage does not have.
A module with an open import of a new export can have the same name.
The preparation then hides the new export in that import.

The compiler of step 4 is a part of `aihc-dev`.
Thus it is always the compiler of the checkout, and never a released `aihc`.
`just stackage prepare` builds `aihc-dev` again after a change of the compiler.
A change of the compiler starts step 4 again for each package that failed.

Step 4 can take hours, but it runs only one time for each package.
It flattens many packages at once.
The option `--flatten-jobs` sets the number, and the default is one half of the cores.
Each package can use 8 GB of memory, thus use a lower number on a machine with little memory.
A package waits if a different package can compile one of its dependencies.
If the patches that aihc has for a package change, step 4 runs again for that package.
A change to the patches of a dependency does not start step 4 again.
Step 4 deletes the build output of a package when the package is complete.
The preparation then changes only the modules that the flat text or its hidden names change.
The preprocessors do not run again for these modules.
To flatten a package again, delete its directory in `flat` in the state directory.
If you stop the command, the next run continues.
If you stop it while it writes the text of the corpus, a measured run needs a new preparation first.
The option `--no-flatten` leaves out step 4, and the corpus then uses no flat text of an earlier preparation.
Then each command after `parse` leaves out each module with a splice, and each module above it.
The option `--hidden-names DIR` also exports the hidden names that the flat modules of the corpus in `DIR` use.
`just stackage-releases` uses it, because it prepares only the core libraries.

## Measure

```sh
just stackage parse
just stackage resolve
just stackage typecheck
just stackage desugar
just stackage optimize
just stackage codegen
```

These commands do not prepare the corpus.
If the snapshot is not prepared, they stop with an error.
Only one `aihc-dev stackage` command can use the state of a snapshot at the same time.
A second command stops with an error.

The name of the command is the last phase of the run.
Each command also runs the phases before that phase, and the report has the time of each of them.
Thus one run of `codegen` measures all the phases, and no phase runs two times.
To stop after name resolution, use `resolve`.
The packages run in dependency order.
Each run makes all interfaces again, thus it uses no result of an earlier run.

After each module group, the run writes the interfaces to the disk.
A package keeps the interfaces that it reads in memory until the package is complete.
The next package starts with an empty memory cache.

The last three commands do the steps of `aihc install -O1`:

- `desugar` makes the System FC of each module, and it writes the optimizer interface of the module.
- `optimize` reads the optimizer interfaces of the imports, and it runs the System FC passes.
- `codegen` makes GRIN, Lir, and the object of each module.
  It deletes the object immediately, because no later step reads it.

`-O1` compiles each module alone.
`-O2` optimizes a whole program, and the corpus has only libraries.
No command compiles C code.

The option `--timeout` sets the time limit of the run.
The default is 10 minutes.
This is not sufficient for the full corpus after `resolve`, thus use `--timeout` or `--package`.
At the limit, the command prints the results for the completed part.

If the output is a terminal, the command shows a live status.
The status has the number of complete modules, the time and the speed of each phase until now, and the current work.
The status changes when a module group is complete.
A pipe or a file gets only the report.

## Failures

A module group can fail, stop the process, or use more than the time of `--unit-timeout`.
The command then adds a line to `failures.tsv` in the state directory.
The next runs leave out these module groups and the modules above them.
To try them again, use `--retry-failures`.

## Read the report

- MB/s and toks/s use the size of the text after CPP and after the splices.
  One MB is 1,000,000 bytes.
- The time is the CPU time of the phase.
- The size contains only the module groups that passed all phases of the run.
  The time contains these module groups and the work for each package.
- The row of a phase contains all the work of the phase.
  An indented row is a part of the row of the phase above it.
- `read interfaces` and `write interfaces` are the times to decode and to encode the interface files, with the disk access.
- `read source` is the time to read the text of the modules from the disk, and to make sure that it is valid UTF-8.
- `parse imports` is the time to parse only the header and the imports of each module of a package.
  The run needs the imports to find the module groups and their order.
- `prepare package` is the time to find the module groups and the packages below, and to write the record of the interfaces.
- `desugar` contains the time to write the optimizer interfaces.
- The `read interfaces` row below `optimize` is the time to read the optimizer interfaces.
- `GRIN` is the time from System FC to the last GRIN program.
- `native code` is the time from GRIN to the object, with Lir.
- `all` is the sum of the rows of the phases.

A run does not parse all the modules first.
It parses one module group, resolves it, and writes its interfaces.
Then it does the same for the next module group, thus the syntax trees do not stay in memory.

## Compare the releases

```sh
just stackage-releases
```

This command compares released versions of AIHC from 1.0.0 with the checkout.
It needs the corpus of `just stackage-corpus download`.
Give the names of releases to measure only these, for example `just stackage-releases 1.0.0 checkout`.
`checkout` is the name of the current source tree.

The releases do not have this benchmark, or they have an early form of it.
Thus the command does these steps for each release:

1. It makes a worktree of the release in `.aihc-target/stackage-releases`.
2. It copies the files of the benchmark from one fixed commit of `main`.
3. It applies the patches in `scripts/stackage-releases`, thus the benchmark uses the front end of the release.
4. It builds `aihc-dev` with the `aihc` of the development shell.
5. It preprocesses the core libraries of the release, because a release cannot read the core libraries of `main`.
   These libraries also export the hidden names that the corpus uses.
6. It measures the packages of `--package` and the packages below them.

The first build of a release takes many minutes.
The command measures one release at a time, thus do not use the machine for other work.
The option `--rounds` sets the number of runs of each release, and the report uses the best time of each phase.

Read the report with these facts in mind:

- One compiler builds all the releases with the same options.
  Thus a difference comes from the source code of the front end, and not from the code that a release generates.
- The report uses only the module groups that passed in all the releases.
- The core libraries are different in each release, thus their times are not in the report.
  A different core library can still change the time of the modules above it.
- `read` and `write` are the parts of `typecheck` that decode and encode the interface files.
- `failed` and `left out` are numbers of modules, with the core libraries.

To add a release, add its patches to the table in `scripts/stackage-releases.py`.
