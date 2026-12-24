# Changelog for aihc

## Unreleased

- Use `aihc-parser` 11.0.0.0 and only its flat parser.
- Give the warning `operator-whitespace-ext-conflict` again.
- Add the warning `required-boot-file`.
  It shows where a program needs a `.hs-boot` file because the boot file and its module are different.

## 1.1.0

New features:

- Add the command `aihc fuzz`, a coverage-guided fuzzer for Haskell programs.
  The Cabal flag `fuzz` controls the command. If you set the flag to false, the executable does not contain it.
- Add the prototype command `aihc flatten`.
  It writes the library of a package as plain Haskell, after its preprocessors and its Template Haskell splices.
  The result is correct only for the target, the dependency versions, and the flags of the build.
- Apply patches of AIHC to Hackage releases that do not compile without a change.
  The first patches are for `ghc-lib-parser`, `cairo`, and `termbox-bindings-c`.
  The option `--no-package-patches` uses each release with no change.
- Link with LLD on Linux when it is available.
- Read each style of literate Haskell.
- Support `getPackageRoot`, `addForeignSource`, and `addTopDecls` in a Template Haskell splice.
- Run a splice again when its code or a file of `addDependentFile` changes.
- Let two `aihc` processes unpack the same release at the same time.
- Give c2hs the header of the `x-c2hs-header` field of a package.
- Add more items to the base library, for example `FUN`, the `PrintfArg` instance of `Natural`, and the `Bifunctor` instance of `K1`.

Compile time:

- Decrease the time and the memory allocation of all compiler stages.
- Compile fewer modules again after an edit.
  An importer compiles again only when an interface part that it uses changes.
- Decrease the time of a build with no change.
- Parse modules with the flat parser of `aihc-parser` 10.0.0.0.
  This parser gives no warnings.
  Thus, `aihc` does not give the warning `operator-whitespace-ext-conflict` at this time.
- Decrease the size of the machine code at `-O1`.

Corrections:

- Keep the order of memory reads and writes in the optimizer.
  Before, `Data.Text.Foreign.fromPtr0` of `text` could read memory before the program wrote it.
- Keep the reads of a nested STM transaction that stops.
  Before, a thread could wait for a change that was already there.
- Give the correct result to each thread that waits for the same lazy value.
  Before, an asynchronous exception, for example from `timeout`, could give the other threads a wrong value.
- Raise the exception of a lazy value in each thread that evaluates it.
  Before, a program with several capabilities could stop with a crash.
- Do the work of a partial application of an imported function one time.
- Do not run the failure of an unlifted match before the match.
- Keep the store entries of a `--profile` build apart from the other entries.
- Build the C archive of a package again when a header of the package changes.
- Give the C options of `ghc-options` to the C compiler.
- Use `aihc-resolve` 0.4.0 and `aihc-tc` 0.5.0.

## 1.0.2

- Do not increment the heap era when the eras are off.
  This corrects a crash of a GHC build of `aihc` without profiling.
- Shift an integer in the other direction for a negative amount.
- Remove the assertions at `-Os`, `-O1`, and `-O2`, as GHC does with `-O`.
- Read the assertion pragmas before CPP and give them to the splices.
- Store the documentation comments of each module.
  The repl command `:doc` and the Template Haskell function `getDoc` read them.
- Read an S3 build cache through a public URL without credentials.
- Give a splice package the library of its own package.
- Find the modules that a sub-library reexports with a different name.
- Keep an unsafe unlifted value out of a lazy position.
- Give fresh names to the lets that float out of a constructor.
- Give call-pattern copies to local functions that do not call themselves.
- Decrease the compile time of the FC passes and of the Template Haskell quote search.
- Use `aihc-resolve` 0.3.9 and `aihc-tc` 0.4.1.

## 1.0.1

- Give the local packages of the plan to the splice builds.
- Make the constructors that a derived `Lift` names public.
- Give dead heap memory back to the host before the link.
- Give the safepoints of a continuation frame entry their top frame.
- Decrease the fixed cost of a build with no change.
- Include the README in the package.
- Print the FC pass times of each module.
- Add program coverage with hpc files.
- Use `aihc-resolve` 0.3.8 and `aihc-tc` 0.4.0. Both are the same as in 1.0.0.

## 1.0.0

- First stable release of `aihc`.
- Use `aihc-resolve` 0.3.8 and `aihc-tc` 0.4.0.
