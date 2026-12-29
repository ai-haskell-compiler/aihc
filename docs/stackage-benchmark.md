# Stackage front-end benchmark

`aihc-dev stackage` measures the parser, name resolution, and the type checker over a Stackage snapshot.
It uses one core.

## Download the corpus

```sh
just stackage-corpus download
```

This command downloads a published corpus of `lts-25` for this platform, thus you do not need the preparation.
To get a different snapshot, put its name after `download`.
The command needs no credentials.

The corpus contains the core libraries of the checkout that made it.
If the core libraries changed much after that, run `just stackage prepare`.
The preparation uses the splices of the downloaded corpus, thus it does not flatten these packages again.

## Publish the corpus

```sh
just stackage-corpus publish
```

This command compresses the corpus of a complete preparation, and it uploads the archive to the R2 bucket.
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

The command does these steps for the library of each package:

1. It downloads the package, and it runs the configure script.
2. It runs the preprocessors and CPP.
3. It writes the text of each module to the state directory.
4. It runs `aihc flatten` for each package with a Template Haskell splice or a quasi-quote.

A splice runs compiled code.
Thus step 4 compiles the dependencies of the package.
The corpus then has the text with no splices, and a measured run needs no code generation.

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
Then a run of `resolve` or `typecheck` leaves out each module with a splice, and each module above it.

## Measure

```sh
just stackage parse
just stackage resolve
just stackage typecheck
```

These commands do not prepare the corpus.
If the snapshot is not prepared, they stop with an error.
Only one `aihc-dev stackage` command can use the state of a snapshot at the same time.
A second command stops with an error.

Each command also runs the phases before its phase.
The packages run in dependency order.
Each run makes all interfaces again, thus it uses no result of an earlier run.

After each module group, the run writes the interfaces to the disk.
A package keeps the interfaces that it reads in memory until the package is complete.
The next package starts with an empty memory cache.

The option `--timeout` sets the time limit of the run.
The default is 10 minutes.
At the limit, the command prints the results for the completed part.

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
- `all` is the sum of the rows of the phases.

A run does not parse all the modules first.
It parses one module group, resolves it, and writes its interfaces.
Then it does the same for the next module group, thus the syntax trees do not stay in memory.
