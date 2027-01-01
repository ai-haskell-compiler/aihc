# Installed runtimes and libraries

`aihc compile` consumes installed library artifacts. It does not compile a
dependency from source while building an application.

The runtime system is a package like any other: `aihc-rts` under `core-libs`,
the standin for the `rts` boot library of GHC. It holds the C sources and
the Lir units of the runtime and no Haskell module. `aihc-prim` depends on
it, so the first install into a store builds the runtime for the target
before anything else, and every program links it through the ordinary
package dependencies.

Install the packages needed by the applications. Package dependencies are
installed recursively, and Cabal metadata selects the library modules. The
frontend is compiled once even when several targets are requested:

```console
aihc install core-libs/aihc-base \
  --offline \
  --store "$AIHC_STORE" \
  --target linux-amd64 \
  --target wasm32-wasip3
```

The package argument is a local Cabal package directory. When no such directory
exists, it is read as a Hackage package name with an optional version and the
sources are fetched from Hackage; without a version the preferred version on
Hackage is used:

```console
aihc install nats --store "$AIHC_STORE" --target linux-amd64
aihc install nats-1.1.1 --store "$AIHC_STORE" --target linux-amd64
```

Application compilation only selects the installed store and target:

```console
aihc compile Main.hs \
  --store "$AIHC_STORE" \
  --target linux-amd64 \
  --output program
```

There is no special core-library installation mechanism: `aihc-base`,
`aihc-prim` and `aihc-rts` are ordinary packages, each installed through the
package dependency of the one above it. The store contains installed library
interfaces, whole-program bodies, and library archives for each target.
Each target has one installed entry per package name and version.
A change to a runtime source is a change to the `aihc-rts` package, so the
store fingerprints and invalidates the runtime the way it does every other
package. An incomplete store is an error; application compilation never
fills in missing artifacts by rebuilding source dependencies.

## The runtime package

The C sources of `aihc-rts` are its `c-sources`, compiled with the C
compiler of the target and the `cc-options` of the package, which hold
`-O2` so the runtime is optimized whatever level a program names. The Lir
units are named by the aihc-specific field `x-aihc-lir-sources` and
compiled with the Lir backend of the target; see the "Runtime units"
section of `docs/lir.md`. Both kinds of object land in the `cbits`
directory of the store entry, and a link takes every object there as it
is, so no unit of the runtime is left to an archive member search.

The `wasm32-wasip3` host layer takes the WASI 0.3 C bindings under
`wasm/generated`, which `wit-bindgen` writes from the component world in
`core-libs/aihc-data/wasm/wit`. The bindings are committed, so a
compiler needs no `wit-bindgen` to build a wasm program; the link gives the
same world to `wasm-component-ld`, which merges it with the component type of
the libc and encodes the component. `scripts/update-wit-bindings.sh --update`
rewrites the
bindings after a change to the world or to the pinned `wit-bindgen`, and
the `wit-bindings` Nix check fails when they drift.

The entry unit of an executable, which starts the runtime and enters the
program, is the same for every executable. `aihc build` generates it as Lir
and compiles it to `entry.o` beside the module objects of the executable.

## Preprocessed sources

A module that a package ships as a `.hsc` file goes through `hsc2hs` before
aihc reads it, as it does under Cabal. The suffix selects the tool; the cabal
file does not have to name it.

hsc2hs needs hsc2hs to build: `unix` has `.hsc` files, and hsc2hs needs
`unix` through `process`. Thus, aihc does not build hsc2hs. It uses the
hsc2hs that aihc-bootstrap builds with aihc and releases for each supported
host (`Aihc.Cli.BuiltinTool` pins the release and the SHA-256 digest of
each archive). aihc downloads the archive when a package first needs hsc2hs,
checks its digest, and unpacks it to `$XDG_CACHE_HOME/aihc/tools/`. With
`--offline`, aihc does not download it.

`--hsc2hs=system` uses the hsc2hs on the `PATH` instead, and
`--hsc2hs=PATH` uses the hsc2hs at `PATH`. A host without a release also
uses the `PATH`. Without the option, `AIHC_HSC2HS` can name an hsc2hs. The
Nix shells and checks set it to the hsc2hs of nixpkgs, as the sandbox has
no network. A command makes one locator for hsc2hs and gives it to each of
its builds in `ModuleCompileConfig`, so that hsc2hs is found and downloaded
one time. The standalone Hackage `hsc2hs` is preferred
over the wrapper that ships with GHC, which adds GHC's own C flags and
include directory.

hsc2hs always runs in its cross-compilation mode, with the C compiler and
flags of the target, so the constants it reads are the target's and no
program is run. It runs without the `GHCRTS` variable of aihc, because it is
a GHC program that is not threaded, and an RTS option such as `-N` would
stop it at start-up. The generated module lands under the package's output path
for that target, in `preprocess/`, next to the `configure/` directory of a
`build-type: Configure` package, whose headers it can include.

A module that a package ships as a `.x` file goes through `alex`.
The tool is found on the `PATH`, or named with `AIHC_ALEX`. aihc gives it
the `-g` flag that Cabal gives it for GHC, so the generated lexer is the
same as under GHC.

A module that a package ships as a `.y` or `.ly` file goes through `happy`.
The tool is found on the `PATH`, or named with `AIHC_HAPPY`. aihc gives it
the `-agc` flags that Cabal gives it for GHC, so the generated parser is the
same as under GHC.

A module that a package ships as a `.chs` file goes through `c2hs`.
The tool is found on the `PATH`, or named with `AIHC_C2HS`.
c2hs reads the C headers through the C compiler of the target with `-E`.
The C compiler gets the same flags, include directories, and `cabal_macros.h` that hsc2hs gets.
A `.chs` file can use an `{# import #}` hook for a different `.chs` file of the package.
c2hs then reads the `.chi` file of that module.
Thus aihc runs c2hs on the imported module first, as Cabal does.
An import of a `.chs` module from a different package is not supported.
c2hs computes the sizes of C types for the machine that it runs on, as under Cabal.

## Compiler headers

C code of a package expects the headers that a GHC installation gives:
`HsFFI.h`, `MachDeps.h`, and the two that GHC writes for its own host,
`ghcplatform.h` and `ghcautoconf.h`. aihc holds the text of each header once,
in `Aihc.Hackage.Headers`, and answers both readers from it. The CPP pass over
the Haskell sources takes the text directly. A C compile needs a file, so aihc
writes the headers into `include/` under the build root of the target and
gives that directory to the `c-sources` of the package, to the C wrappers of
its `capi` imports and to `hsc2hs`.

Every answer comes from the target, and none from the host that runs aihc.
The pointer size and the Haskell word are separate, because they differ: a
`wasm32` pointer is four bytes, while an `Int#` and a heap slot are eight
bytes on every target. `ghcplatform.h` gives the pointer, the byte order and
the `*_HOST_OS` and `*_HOST_ARCH` macros. `MachDeps.h` gives the Haskell
sizes. `ghcautoconf.h` has no feature macros, because aihc runs no configure
script.

No GHC platform pairs an eight-byte `Int#` with four-byte pointers, so
`wasm32` is the one target where a package may convert an `Int` to a
pointer-width C type, such as `CSize` or `CPtrdiff`, and lose the high half.
A package that relies on the conversion being exact needs a target override;
`text` is the one that does, and `Aihc.Hackage.Cabal.targetFlagOverrides`
gives it the Haskell routines there instead of the C ones.

Two more headers stand in for the runtime's own. `Stg.h` spells the Haskell
types the way the RTS does, `StgInt` and `StgWord` and their sized siblings,
each an alias of the `HsFFI.h` type of the same width. `Rts.h` includes it
and declares the entry points that package C code calls: `stopTimer` and
`startTimer`, which `unix` and `process` call around `fork`,
`blockUserSignals` and `unblockUserSignals`, and `rtsSupportsBoundThreads`.
The runtime defines each of them, as a no-op where aihc has nothing to do:
it runs no interval timer, and its signal handler only records a delivery. Neither header
describes a closure or a capability, so C code that reads GHC's heap fails to
compile instead of linking against a heap with another layout.

`HsBase.h` stands in for the header of the C code in GHC's `base`. It includes
the C headers and the POSIX headers that the target has. It declares only the
functions that `aihc-base` defines, which are the `__hscore_o_*` open flags and
`debugBelch2`.

`ghc-gmp.h` includes the `gmp.h` header of the system. aihc does not use GMP,
thus a package that calls GMP functions must also name the `gmp` library in
its Cabal file.

## Linking on another host

`aihc build --no-link` stops before the link and writes a bundle directory
instead of an executable. The bundle holds a copy of every link
input, so it is complete on its own: the module objects and the entry
object of the executable, and the C, Lir and module objects and the archives
of the installed packages, the runtime among them. A `link.args` response file
lists the Clang arguments in link order with paths relative to the bundle.
The `link.target` text file names the target.
Each response file argument has double quotes.
The response file escapes quotes and backslashes.
WASM does not support link bundles.

```console
aihc build Main.hs \
  --store "$AIHC_STORE" \
  --target apple-arm64 \
  --no-link \
  --output program-bundle
```

On Linux, compiling for `apple-arm64` needs the macOS SDK headers for the C
runtime and for package C sources. `AIHC_APPLE_SDK` names the SDK root, which
the compiler passes as `-isysroot`, and `AIHC_APPLE_CLANG` selects the Clang
executable, which under Nix should be the unwrapped one because the wrapper
adds Linux-only arguments. The Nix package `cross-examples-apple-arm64` sets
both, fetching the SDK the way nixpkgs does for its Darwin toolchain.
On each host, the compiler gives Clang macOS 12.0 as the oldest macOS for
the objects. macOS 12 is the first macOS on which the linker writes chained
fixups, which are smaller than the older rebase opcodes.

On a host that is not ARM64 Linux, `linux-arm64` needs a Clang that has the C
library and the linker of that target. `AIHC_LINUX_ARM64_CLANG` selects this
Clang. For example, it can name the `aarch64-unknown-linux-gnu-clang` wrapper
of the Nix package set `pkgsCross.aarch64-multiplatform`. Without the
variable, the compiler uses `clang`. The variable has no effect on the other
targets.

`aihc link-exe` finishes the bundle on a host that has the linker for the
target, such as a Mac for `apple-arm64` objects compiled on Linux:

```console
aihc link-exe program-bundle --output program
```

The response file uses text. A host without the compiler can run the
link through the C driver of the target directly. The weekly cross-compilation
workflow does this: `nix build .#cross-examples-apple-arm64` compiles every
example to a bundle on Linux, and `scripts/link-and-run-example-bundles.sh`
links and runs the bundles on macOS.

## Configure packages

A package with `build-type: Configure`, such as `time` or `unix`, has a
configure script that writes the headers its sources include, such as
`HsTimeConfig.h`. `aihc install` runs the script before it preprocesses
anything. The script runs out of tree, from `<package>/configure` under the
package's own output path, because the unpacked source tree in the cache is
shared by every target while the answers configure finds are per target.
Autoconf writes the outputs of `AC_CONFIG_HEADERS` and `AC_CONFIG_FILES`
relative to the working directory, so the source tree stays untouched. Every
`include-dirs` entry of the package gets a counterpart under that directory
that is searched first, for the CPP pass over the Haskell sources and the C
sources alike, and a `<package>.buildinfo` the script writes is merged the
way Cabal merges it.

The script sees the C compiler of the target: `CC` and `CFLAGS` are the
driver and arguments the C sources are later compiled with, including the
`--target`, the macOS SDK from `AIHC_APPLE_SDK`, and the WASI sysroot. A
target other than the host is named with `--host`, which tells the script it
cannot run the programs it compiles. The script itself, the compiler, and
those arguments are hashed into `configure.hash`, so a local package only
reconfigures when one of them changes.

## Kept intermediate output

`aihc build` and `aihc install` take `--keep-core`, `--keep-grin` and `--keep-native`, and `aihc build` also takes `--keep-lir`.
Each keeps the output of one compiler phase beside the object of the module it belongs to, as a debugging aid.
A `--lto` build also reads the `core.fc` files back, because it merges them into one program.

| Flag | Files |
| --- | --- |
| `--keep-core` | `core.fc`, the System FC of the module in the binary format (see below) |
| `--keep-grin` | `plain.grin`, `cps.grin` and `gc.grin` |
| `--keep-lir` | `<Module>.o.lir`, the Lir of the module |
| `--keep-native` | the source the C driver of the target compiles: `<Module>.o.s` for `wasm32-wasip3` |

A `core.fc` file is in the binary System FC format of `Aihc.Fc.Binary`.
To show a `core.fc` file in the System FC text format, use `aihc-dev fc-print FILE`.

`apple-arm64`, `linux-amd64`, and `linux-arm64` have no such source, because their backends write the object themselves.
`--keep-native` keeps the Lir text there, which is the same file `--keep-lir` keeps.

A `--lto` build compiles the merged program rather than the modules, so `--keep-grin`, `--keep-lir` and `--keep-native` keep the output of that program under `lto/program`, and `--keep-core` keeps the merged System FC there as well as the System FC of each module.

`aihc build` keeps the output of the modules of the executable alone.
Its installed packages are built the way `aihc install` builds them, so a dependency already in the store is never rejected for lacking those outputs.
Use `aihc install --keep-core` on the package itself to keep the output of a library.

## Optimization level

`aihc build` and `aihc install` take `-O LEVEL`.
The level is 0, 1, 2 or s, and the default is 0.
`-O0`, `-O1`, `-O2` and `-Os` are also accepted.

The level names what the build is for, and `Aihc.Cli.OptimizationPlan` expands it once into a plan: the scope of the build and the System FC passes to run.
No pass reads the level.
See `docs/optimization.md` for the design.
The level is also the level Clang receives.
Clang gets it for the C sources of a package and for the `CFLAGS` of a configure script.
The GRIN passes, the Lir lowering, and the object backends of `apple-arm64`, `linux-amd64`, and `linux-arm64` do not read the level.
`-O2` and `-Os` also compile the whole program at once, as `--lto` does.
`-O0` and `-O1` compile each module to its own object.
See "Whole-program compilation" below.

### The System FC passes

`-O0` runs one short inliner pass.
`-Os` eta expands the program, runs the inliner under the shrinking policy, eta expands again, and simplifies once.
`-O1` and `-O2` run the inliner under the growing policy after the shrinking one, so `-Os` is a prefix of `-O2`.
`-O1` runs the passes on each module alone, so the inliner sees only the values of that module.
`-O2` and `-Os` run them on the merged program, after the values that the entry does not reach are dropped.
`--verbose` prints one line per pass with the size of the program before and after it.

The inliner walks the values from the leaves of the call graph to its roots.
At a call that gives every parameter of a non-recursive value, it puts a copy of the body in place and reduces the copy.
A copy of a constructor application is never made: a case on a known constructor selects the field instead.
Every decision is local to the callee, the site and the value the site sits in; there is no budget for the program as a whole.
The shrinking policy keeps a copy only when the program does not get larger.
The growing policy keeps a copy that makes the program larger while the callee is under its size limit, the site is under its growth limit, and the value the site sits in has not grown past its own multiple.
A value that nothing uses after the walk is dropped, unless it is a root.
A public value of a module is a root at `-O1`, and the entry of the program is the root at `-O2` and `-Os`.

Before the walk, each method body of a dictionary becomes a top-level helper.
A dictionary is then a small constructor application, and a method of a known dictionary becomes a direct call of the helper.
The size the inliner measures follows the code that the CPS conversion of GRIN makes, which copies the continuation of a case in bind position into each alternative.
The runtime is compiled at `-O2` whatever level a program names, because the `cc-options` of `aihc-rts` say so; the entry unit is Lir and takes no level.

The level is part of the identity of an installed package.
`aihc install -O2` writes a store entry next to the entry of the default level, and its manifest records the flag `O2`; `-O1` and `-Os` record `O1` and `Os`.
`aihc build -O2` builds its modules and its packages at level 2, so the first optimized build of a store also builds `aihc-base` at level 2.

At `-O0` without `--lto`, the packages that are not local and the build tools have the level 1.
In all other cases, they have the level of `-O`.
`--dependency-optimization LEVEL` gives them a different level.
The WebAssembly engine of the splices and of the repl has the level 0 for all its packages.
Each package has its own level in its store key, so a store package at level 1 is the same entry in a build at `-O0` and in a build at `-O1`.
The option accepts two different levels only if each module compiles alone.
A Hackage release can be above a local package.
A package at `-O0` writes no optimizer interfaces, and it removes the interfaces of an earlier build. Then the packages above it do not copy an old body, also at `-O1`.

## Whole-program compilation

`aihc build --lto` and `aihc install --lto` stop each module at System FC.
`-O2` and `-Os` imply the flag.
The flag selects the same build at `-O0` and `-O1`, which is the default.
An install with the flag writes the System FC of each module to its `core.fc` file.
It writes no GRIN, no Lir, and no object below it.
The library archive then holds only the C objects of the package and the C wrappers of its `capi` imports.
The manifest records the flag `lto`.
It also lists every module the package compiled, exposed or hidden, under `compiledModules`.

`aihc build --lto` installs its packages with the flag and compiles its own modules to System FC in the same way.
It then reads the System FC of every module of the program, from the packages and the executable alike.
It merges them into one program and drops each declaration that the entry of the executable does not reach.
A type keeps its header where a type the program keeps mentions it, because the kind in that header decides the runtime representation, and keeps only the constructors that an expression builds or a case alternative matches.
A type family keeps every equation of the family, because an equation is found by the head of its left side and never by name.
The program is pruned again after it is inlined, so that a constructor whose last use inlining removed emits no info table.
It then lowers the program through GRIN and Lir to one object, `lto/program/program.o` under the build root.
`--keep-core` writes the merged program, as it stands after inlining and the second prune, to `lto/program/core.fc`, beside the `core.fc` file of each module it was merged from.
The link takes this object, the entry object, and the C, Lir and module objects and archives of the packages.
A `--no-link` bundle carries the program object in place of the module objects.

A package build gives each of its executables a program object of its own, under `exe/<name>/lto`.

The program object follows the System FC files and the backend options.
A build whose inputs are unchanged reuses it.
The whole-program build is part of the identity of an installed package, like the optimization level.
Its store entries sit next to the entries of a per-module build.
`--keep-grin` and `--keep-native` have no effect on an install with the flag, because nothing below System FC is generated.

## Primitive bounds checks

The array primitives are unchecked, as in GHC: `indexArray#`, `readWordArray#`, `writeWord8Array#`, and their relatives compile to a load or store at the indexed address.
`--check-prim-bounds` makes every one of them compare the index against the length first and abort with a runtime message on an out-of-bounds access, as GHC does under `-fcheck-prim-bounds`.
The checks are part of the generated code, so the flag is part of the identity of an installed package, like the optimization level, and the manifest records it.

## Artifact reuse

A package is either immutable or local, and the two never mix.

A Hackage release and a core library are immutable for a given compiler.
`aihc install` puts them into the store under `<store>/<target>/<name>-<version>-<fingerprint>`.
The fingerprint is a function of the plan alone: the package name and version, the compiler identity, the target, and the identities of the dependencies.
It reads no sources, so a consumer computes it without them, and nothing ever lists the store.
An existing directory is used as it is.
A store package builds in a staging directory of the install, under the name of its store entry, and moves into the store when the install ends.
The logs of a configure script, `config.log` and `config.status`, record the time, the host, and absolute paths, so they go to `$XDG_CACHE_HOME/aihc/logs/configure/` and not into the store.
`--reinstall` builds the named package again and replaces its directory.
The manifest records the flags the entry was built with, and an install that asks for an output the entry lacks, such as `--keep-core`, must pass `--reinstall`.

A package installed from a local directory is mutable.
It builds in place under `<directory>/.aihc-target/<target>/<name>-<version>`, or under `--build-root`.
`--immutable` installs a local package into the store instead, as a core library is published.

In a build directory every unit keeps a stamp beside its artifacts: the digests of the inputs it was built from, the digests of the interfaces it wrote, and the size and content digest of each artifact file.
The stamp of a unit records no modification time and no path of the build directory, the store, or the package source: each path is relative to one of these roots.
Thus two builds of one plan give the same store, in each directory and at each time.
The build root also keeps `file-digests.cbor`, one table with the size, the modification time, and the digest of each file that the stamps of its packages name.
A later build reads a file again only when its size or its modification time is not the one in the table.
The table prevents work only: without it, the next build reads each file that it must compare with the stamp of a unit.
The store has no such table, because no build checks the stamps of a store package.
Each local package also keeps `package-stamp.cbor`.
It has the digest of all that the units have in common: the options, the names of the units, and the state of each package that they can import.
For each unit, it has the digests of the sources, and the size and the modification time of each artifact.
A unit whose sources and artifacts are the same, and whose units below are all the same, gets no task.
The changed units and the units above them have tasks.
A changed unit can give the same scopes and the same digests of all visible facts as before.
Then a unit above it, with the same sources and artifacts, also takes its result from the package stamp.
This is not possible for a unit whose objects used optimizer interfaces, because those interfaces can be different.
Otherwise, the unit above compares its own stamps.
A unit with a splice is not in the package stamp.
Like the table, the package stamp prevents work only.
The inputs of a unit are its sources, the scope interfaces of the modules it imports, and the type interfaces of all units below it, in its package and in the packages it imports from.
A later build parses the sources, walks the units in dependency order, and reuses a unit whose recorded inputs equal the current digests and whose artifacts are the recorded files.
Everything else is rebuilt in place.
At a level that optimizes, the stamp of a unit also names the optimizer interfaces that its objects were compiled with.
When a unit below compiles in the same build, the desugar task of the unit checks these interfaces, because the unit below writes them only in its own desugar task.
If one of them changed, the unit compiles again.
No interface is encoded to learn its digest: source digests come from parsing, and artifact digests are taken from the bytes as they are written.
Each package writes `digests.cbor` next to its manifest, from which consumers take the digests of its interfaces.
Each package also writes `imports.cbor`, which has the module groups of the package, the facts artifact of each group, and the modules that each group imports.
It leaves out an import that a lower group of the same package already gives, so a consumer visits fewer modules.
The instance providers of each group are in `instances.cbor`, which a consumer reads only when it needs them.
Thus a consumer opens a facts artifact only for a module whose facts it uses.
With this file, a consumer finds the modules below an import and opens a type artifact only when it uses a fact of that module.

`aihc build` takes a main module, a local Cabal package directory, or a Hackage package name with an optional version, as `aihc install` takes it.
An existing file is a main module; anything else is a package.

For a main module, `--package` constraints resolve through the same plan.
The plan reads the Cabal files of the packages, from the Hackage download cache or from `--workspace DIR`, which holds a package source under `DIR/NAME`.
A package that is absent from the store is built.
The modules of the executable build under `.aihc-target` in the working directory, or under `--build-root`, with the same stamps as a local package.

For a package, every executable whose `buildable` flag is set is built, each from the `main-is`, `other-modules`, `default-extensions`, and `build-depends` of its own stanza.
The `build-depends` resolve through the same plan, with the package itself and its siblings found before `--workspace` and Hackage, so an executable that depends on the library of its package builds that library first.
A local package and its executables build under `<directory>/.aihc-target/<target>`; the executables of a Hackage release build under `.aihc-target` in the working directory, since its source tree is the shared download cache.
The executables are written to `bin` under that directory, or under `--output DIR`, and `--no-link` writes a link bundle directory named after each executable there instead.

The compiler identity is the hash of the running compiler executable.
The compiler reads its own file and hashes every byte, so two compilers that differ in any byte get different identities.
Thus the identity does not depend on Git, on the compiler that built this one, or on a build tool.
Two executables that are byte-identical share an identity, and an executable that one uncommitted change made different has its own.

The hash of the whole executable takes a fraction of a second.
A cache file under the user cache directory keeps the identity for each path, size, and modification time of the executable.

A build system can set `AIHC_COMPILER_IDENTITY` to give one identity to each executable that it builds from one source.
An example is the compiler together with a test suite that links the same library.
The identity is then the hash of that value.

Host compiler and archiver identities use hashes of their resolved paths.
After a tool update at the same path, users must remove obsolete store entries.
