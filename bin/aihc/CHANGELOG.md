# Changelog for aihc

## 1.5.0

This release removes the LLVM backend.
The option `--target llvm` now gives an error.
Use a native target or `wasm32-wasip3`.

New features:

- Add the target `linux-arm64`, and release `aihc` for it.
  Its programs run on ARMv8.0 and later processors.
- Add the target `linux-amd64-portable`, and release `aihc` for it.
  Its programs run on each AMD64 processor.
  The programs of `linux-amd64` need LZCNT, BMI1, BMI2, FMA3, and POPCNT.
- Compile the dependencies at `-O1` in a build at `-O0`.
  The first build takes more time, and the program is much faster.
  The dependencies then have no assertions.
  The new option `--dependency-optimization LEVEL` selects a different level, and `--dependency-optimization 0` gives the earlier behavior.
- Support the Cabal field `mixins`.
  Before, `aihc` ignored the field.

Corrections of the compiler:

- Give an error for instances of an open type family that conflict.
- Do not use an instance for a constraint when a given constraint can match it later.
  Before, `exon` did not compile.
- Solve a `Coercible` constraint for a newtype with kind variables in more programs.
  Before, `backprop`, `kind-apply`, and the users of `barbies` did not compile.
- Find the phantom role of a parameter that a field uses only below a function type.
- Accept more recursive instances with `UndecidableInstances`.
  Before, the type checker could also need very much time for such instances.
- Export the data family that the head of a data instance names, and not a class with the same name.
  Before, `thyme` did not compile.
- Keep each field of two imports that share an export alias.
- Limit the growth of a function with many nested cases.
  Before, `sbv` used all the memory.
- Give the correct answer of `isInstance` for a boxed tuple with one element.
- Keep the structure of a nested infix pattern in a Template Haskell splice.
- Run Template Haskell splices when the linker makes a static executable.
- Compile a WebAssembly program that declares `fma` with a different type.
- Read an item of `ld-options` that has quotation marks.

Corrections of the libraries and the runtime:

- Give the error of the last write when `writeFile`, `appendFile`, or `withFile` closes the file.
  Before, a program could lose the end of a file without a message, for example on a full disk.

Compile time and program speed:

- Skip the modules of a local package that did not change without a check of each module.
- Decrease the time of name resolution and of the type checker.
- Read fewer files at the start of the build of a package.
- Evaluate `&&` and `||` without a heap object for the second operand at `-O0`.
- Decrease the time of a build at `-O1`, and make its programs faster.
- Compile a module that has `{-# OPTIONS_GHC -O0 #-}` with only the passes of `-O0`, as GHC does.
- Search a `Foldable` structure without a heap object for each element, for example with `any`, `elem`, and `maximum`.
- Decrease the time that the threads of a program with more than one capability wait for the runtime.

Libraries:

- Use `aihc-resolve` 0.7.2, `aihc-tc` 0.10.0, `aihc-parser` 12.0.0.2, and `aihc-cpp` 2.0.0.5.

## 1.4.1

This release corrects a serious defect of the runtime of 1.4.0.
Build each program again that you built with 1.4.0 and that uses more than one capability.

Corrections of the libraries and the runtime:

- Keep the value of a top-level constant that only the code of a young object uses.
  Before, a program with more than one capability could stop with an error of the collector or a segmentation fault.
  It could also give an incorrect result without a message.
- Do not evaluate the pair in `first` and `second` of functions before its use, as in GHC.
  Before, `tagsoup` could use all the memory.
- Export `unicodeVersion` from `GHC.Unicode`.

Corrections of the compiler:

- Stop the search for a `Coercible` constraint when a recursive newtype grows.
  Before, the type checker did not stop.
- Do not export a term that has the name of an associated type when an export item names its class, as in `C (..)`.
- Import and hide a class method that has the same name as an associated type of its class, as in `import M (C (..))`.
- Keep a surrogate character in a string literal.
  Before, it became the character U+FFFD.
- Accept a typed quote in a splice when the quote uses a name of its own module.
- Correct `unsafeCoerce#` between lifted types, unlifted types, addresses, and numbers.
  Before, some of these programs did not compile.
- Compile a function with a very long list literal on arm64.
  Before, `BNFC-meta` did not compile.
- Correct the kinds in the specialized copies of functions with type variables of different kinds.
- Use `{-# OPTIONS_GHC -O0 #-}` to keep the assertions of a module.

New features:

- Describe the heap objects of a program with `getClosureData` of `aihc-heap`.
- Supply the header `ghc-gmp.h` to the C code of a package.
- Give an error before the build when the newest plan needs the `ghc` library, and show which package needs it.
  Before, the solver selected a very old release that did not compile.
  A constraint can still select an older release.
- Add patches for the Hackage releases `hsignal-0.2.7.5`, which did not compile on arm64, and `hgmp-0.1.2.1`.

Compile time and program speed:

- Decrease the time of name resolution and of the type checker.
- Return from a function with fewer instructions on `linux-amd64` and `apple-arm64`.
- Copy an `INLINE` function when it gets a function such as `const` or `id`.
  Thus, `union` of `unordered-containers` does not keep the values that it discards.

Libraries:

- Use `aihc-resolve` 0.7.1 and `aihc-tc` 0.9.0.

## 1.4.0

New features:

- Add the command `aihc upgrade`.
  It installs the latest release and keeps the older versions.
  The option `--version` selects a version, and the option `--check` only tells if a newer release is available.
- Accept a required type argument (`forall a ->`) of a data constructor and of a class method, and after a value argument.
- Accept a function type and a kind signature as a required type argument, for example `f (Int -> Bool)`.
- Bind type variables in a lambda that has a type of higher rank, for example `\ @t x -> (x :: t)`.
- Accept an invisible binder in the head of a `data`, `newtype`, or `class` declaration, for example `data D @k a`.
- Add a soft memory limit to the runtime. The option `-Ms<size>` sets the limit.
  On Linux, the default is nine tenths of the memory limit of the control group.
  Near the limit, the collector uses more time and less memory.
- Add a profile of the collector to the runtime statistics.

Corrections of the compiler:

- Select the correct instance when a given equality changes the type of a class constraint.
  Before, a program with overlapping instances could use the incorrect instance without a message.
- Correct type checks that did not stop with a cyclic given equality.
  Before, `massiv-io` did not compile.
- Accept a local function that uses a type equality of an enclosing GADT match in more programs.
- Do not apply the monomorphism restriction to the context of a nested `forall`.
  Before, `fourmolu` did not compile.
- Accept a case alternative with a type signature and a guard, for example `y :: Int | y > 0 -> y`.
- Do not give an exported operator or constructor the fixity or the fields of a different imported name.
- Apply an `INLINE` pragma that has no space before its phase, for example `{-# INLINE[1] f #-}`.
- Do not evaluate an argument before an earlier `IO` effect at `-O1` and `-O2`.
- Stop the questions to Hackage when the search for a plan ends.
  Before, their text could mix with the error message.
- Give a clear error for `aihc build .` in the root directory of a project that has no `.cabal` file.

Corrections of the libraries and the runtime:

- Do not write into a value when a collection replaced its thunk.
  Before, a program could stop with a segmentation fault.
- Close the handle at the end of a lazy read, as GHC does.
  Before, a program that used `readFile` many times could stop with "Too many open files".
- Evaluate the string of `hPutStr` without the lock of the handle.
  Before, `hledger --help` stopped with the error `BlockedIndefinitelyOnMVar`.
- Limit the garbage and the free space in the old generation.
  Before, a program could use many times the memory of its live data.

Compile time and program speed:

- Decrease the time of a cold build of a large program at `-O0`.
- Compile fewer modules again after a small edit at `-O1`.
- Decrease the time of Template Haskell splices in a module with many names, for example in `ShellCheck`.
- Decrease the time of the type checker for modules with many given equalities, for example in `recover-rtti`.
- Return a `Maybe` and similar results without a heap object at `-O2`.
- Remove function parameters that no code uses at `-O2` and `-Os`.
- Divide by a constant without a division instruction in the native backends.
- Read a text file without a memory allocation for each character.

Libraries:

- Move the `GHC.Internal` modules from `aihc-base` to `aihc-internal`.
- Embed the core libraries with `file-embed`.
  Thus, `cabal install` can build `aihc` from the source archive of GitHub.
- Use `aihc-parser` 12.0.0.0, `aihc-resolve` 0.7.0, and `aihc-tc` 0.8.0.

## 1.3.0

New features:

- Accept a required type argument at a call, also when the function comes from a different module.
- Accept a type abstraction in the equations of a function, for example `poly @t x = x :: t`.
- Add the warning `required-boot-file`.
  It shows where a program needs a `.hs-boot` file because the boot file and its module are different.
- Add the option `--allow-hidden-names` to the prototype command `aihc flatten`.
- Add patches for the Hackage releases `thread-utils-context-0.4.1.1` and `text-show-instances-3.9.11`.

Corrections of the compiler:

- Accept a record update that needs the type equality of a GADT match.
  Before, `parun` did not compile.
- Reduce the type-level arithmetic of `GHC.TypeLits` and `GHC.TypeNats` in the field of a `newtype`.
  Before, `lsp-types` did not compile. Release 1.0.2 did not have this defect.
- Correct many defects of kinds, type families, and local types.
  Most of them come from packages on Hackage, for example `eq`, `eliminators`, `beam-postgres`, `lapack`, and `pg-schema`.
- Export the fields of a record pattern synonym.
  Before, `hlint` did not compile.
- Reject some incorrect programs that the type checker accepted before.
  An example is a constructor pattern at the top level that gives a variable an existential type.
- Correct defects of the variables in Template Haskell quotes.
- Compile a package again when the interfaces of its dependency change with a Cabal flag.
  Before, a build could link old code of the dependency.
- Link a splice when two packages define the same C symbol.
- Find a `.hs-boot` file beside a source file that has a preprocessor.
- Write a correct ELF object when the object has no relocations.
- Do not show old status lines above the live progress of a build.
  Before, the warnings and the output of Template Haskell splices went directly to the terminal.
  The warnings of the remote build cache, of `ssh`, and of the builds of build tools did the same.
  Now, these lines stay above the progress, and you can read them.
  This includes lines that end with CRLF.

Corrections of the libraries and the runtime:

- Make `casIntArray#` and the `fetch*IntArray#` operations atomic.
  Before, a program with more than one capability could lose a write.
- Do not lose a unit of `QSem` or `QSemN` when a thread gets two asynchronous exceptions.
- Wait for the action in `runInBoundThread` and `runInUnboundThread` when the caller gets an asynchronous exception.
- Release a thread that ended on an idle capability.
  Before, its finalizers did not run.
- Give the correct result of `reallyUnsafePtrEquality#` for a value from `unsafeCoerce#`.
- Give the output of `pprint` the same layout as GHC.
- Give the relative path `.` as the result of `getPackageRoot`.
  Before, the result was an absolute path of the build machine.
- Add the missing functions of `Control.Exception.Backtrace` and the C function `debugBelch2`.

Compile time and program speed:

- Use pointer tags on macOS, as on Linux AMD64.
- Decrease the compile time of modules with long `do` blocks or many type family equations.
- Make fewer requests to a remote build cache in an S3 bucket.
  The cache has a new layout. Thus, the first build with this release does not find the old entries.

Libraries:

- Use `aihc-resolve` 0.6.0 and `aihc-tc` 0.7.0.

## 1.2.0

Security:

- Do not show credentials in a message about a URL.
  Before, a warning of the remote build cache could show a password that is part of the cache URL.
  It could also show the first characters of `AWS_SESSION_TOKEN`.
  This defect is in the releases 0.3.6 to 1.1.0.
  If you used such a URL and published your build logs, change the password.

New features:

- Add the warning `incomplete-patterns` to the group `all`.
- Give the warning `operator-whitespace-ext-conflict` again.
- Make a request to a remote build cache one more time after a short fault.
- Limit the time to make a network connection to 15 seconds.
- Accept a class parameter that has a `forall` kind.
- Stop with an error when a package lists a module that has no source file.

Compile time and program speed:

- Decrease the time and the memory allocation of the optimizer and the native stage.
- Write the machine code of one large module on several cores.
- Compile fewer modules again after an edit of a private value.
- Make evaluation, heap checks, and garbage collection faster in the programs that `aihc` compiles.

Corrections of the compiler:

- Do not keep a large structure in memory when no later code uses it.
  Before, a function call could keep the unused fields of a data value alive.
- Correct many defects of kinds, type families, and Template Haskell quotes.
  Most of them come from `singletons-base` and `free-foil`.
- Run the tools of a package when its directory or `--build-root` is a relative path.
- Correct the error "Text file busy" in the first install that uses `hsc2hs`.
- Show the command `fuzz` in the help text when the Cabal flag `fuzz` is off.

Corrections of the libraries and the runtime:

- Make the exception of `System.Timeout.timeout` asynchronous, as in GHC.
  Thus, a library that catches only synchronous exceptions no longer stops the timeout.
- Run the finalizers of a `ForeignPtr` when the pointer dies.
  Before, a program that uses `finalizerFree` did not give the memory back.
- Stop a program that computes and does not block when you push Ctrl-C.
- Wake each thread that waits for a lazy value that two other threads evaluate.
  Before, such a thread could wait without an end.
- Publish the elements of a copied array in the correct order on AArch64.
- Give the correct result of `reallyUnsafePtrEquality#` for an evaluated top-level value.
- Split a string at each Unicode space in `words`.

Libraries:

- Use `aihc-parser` 11.0.0.0 and only its flat parser.
  The message of a parse error can have different words.
- Use `aihc-resolve` 0.5.0 and `aihc-tc` 0.6.0.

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
