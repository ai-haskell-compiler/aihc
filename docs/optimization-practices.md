# Optimizing AIHC: Practices and Tools

## Purpose

We measure each AIHC optimization with one benchmark: AIHC compiles AIHC.
This document gives the rules for that work and the tools that we must make.

The most important result: stage 1 does not need a full build in each
iteration. The compiler output does not depend on the compiler that compiled
the compiler. Thus, a fixed AIHC stage 0 with a warm store can build stage 1
incrementally, and stage 1 already makes the final stage 2 binary. The
section "Lower the iteration time" gives the details.

The result that counts is the wall time of the stage 2 binary when it compiles
AIHC at -O1. All stages use -O1 and the native backend.

You can compile AIHC with GHC to find the cause of a performance problem, or
to make a comparison. A binary from GHC does not give the result of a change.
The result always comes from an AIHC that AIHC compiled. The section "Use of
GHC" gives the rules.

All numbers in this document come from an Apple M4 Pro (8 performance cores
and 4 efficiency cores), at -O1, for apple-arm64, in November and December
2026.

## Three kinds of improvement

A faster self-compile can come from three sources. Each source has a different
iteration time and a different measurement.

| Kind | Example | What changes | Steps before a measurement | Rule |
| --- | --- | --- | --- | --- |
| Faster algorithm | A faster register allocator. Family axioms sorted once per family (PR #3765, -5.6% allocation). | The work that the compiler does | One incremental build of the compiler by stage 0 | Do it. Prove that the output does not change: the store archives must be byte-identical. |
| Better optimization | Interface strictness facts (PR #3771, -25% allocation). Local dictionary specialisation (PR #3760, -17%). | The speed of each program that AIHC compiles, and also of AIHC | One incremental build by stage 0 and one self-compile by stage 1 | Do it. Measure the stage 2 binary. Also measure the cost of the new pass. |
| Runtime system tuning | A larger allocation area (-A64m) | Only the RTS defaults | None | Do it only with an argument for all programs. Refer to "Default RTS options". |

Some changes are in two rows. A new optimization pass makes generated code
faster, but the pass also adds compile work. Measure the net result on the
self-compile.

A fourth source is the runtime system code, for example the garbage collector
or the heap lock. A change to that code is a correct improvement.

### Rule for an optimization in -O1

An -O1 pass costs compile time, and it makes the AIHC binary faster.
Put an optimization in -O1 if, and only if, it decreases the wall time of the
stage 2 self-compile. This rule also applies to the passes that -O1 has now.

| Cost of the pass | Decrease from the faster binary | Decision |
| ---: | ---: | --- |
| 5 s | 10 s | Keep the pass in -O1 |
| 5 s | 1 s | Remove the pass from -O1 |

To test a pass, remove it from the -O1 plan in stage 1. Then build stage 2 and
measure the stage 2 self-compile. This number contains the cost and the
benefit.

[optimization-levels.md](optimization-levels.md) gives the rule for the plan
of each level, with all programs of the `benchmarks` submodule. If the two
rules disagree, use the rule of that document.

### Default RTS options

Do not give special RTS options to AIHC. A measurement also uses the default
options.

You can propose a new default for all programs, for example a nursery of 8 MiB
in place of 4 MiB. The PR must give an argument for the new default:

- Give the advantages and the disadvantages.
- Give the effect on the self-compile and on the programs of the `benchmarks`
  submodule.
- Give the effect on the peak memory and on the longest pause.
- Give the effect on a machine with few cores and on a machine with many cores.
- Correct the code that allocates too much first. A new default must not hide
  such a defect.

## Measurement

Use instruction counts and allocated bytes as the main numbers. Use wall time
only as a final check. The machine often has load from other sessions, and
wall time then has large noise.

| Number | How to get it | Noise | Use it for |
| --- | --- | --- | --- |
| Instructions | `/usr/bin/time -l` | Low, below 1% | The main result of each change |
| Instructions on Linux | cachegrind without the ticker, see "Instruction counts with cachegrind" | Nearly zero | The main result of each change |
| Allocated bytes | `AIHC_RTS_STATS=<file>` (JSON) | Nearly zero | Allocation work, and the GC cost that follows from it |
| GC time and GC count | The same RTS statistics file | Medium | The GC part of the time |
| GC work of each collection kind | The same RTS statistics file: `gc_copied_gen1_bytes`, `gc_copied_gen2_bytes`, `gc_minor_time_ns`, `gc_gen1_time_ns`, `gc_full_time_ns`, `gc_mark_time_ns`, `gc_sweep_time_ns`, `gc_marked_bytes`, `gc_swept_free_bytes` | Low for bytes, medium for time | The cause of a high GC part: the copy into gen1, the copy into gen2, or the gen2 cycles |
| Wall time at -N12 | `/usr/bin/time` | High under load | A final check on an idle machine |
| Executable size | `ls -l` | Zero | Code size changes from an optimization |

Obey these rules for each measurement:

- Measure the local-package step on a warm store. Set
  `AIHC_COMPILER_IDENTITY` to a fixed value, so that all variants use the same
  dependency store.
- Set `AIHC_CACHE=off` for each measured build. The build cache can use a
  remote store, for example R2. A build that reads artifacts from a cache does
  not measure the compiler.
- Also set `AIHC_CACHE=off` for each build with a fixed
  `AIHC_COMPILER_IDENTITY`. The cache keys contain this identity. Two variants
  with one identity use the same keys, and one variant then reads the
  artifacts of the other variant from the shared cache.
- Before you measure, delete all local package directories and the
  executable. If you delete only one directory, the build uses old objects and
  the result is wrong.
- Do not edit the source tree while a stage build reads it. Use a separate
  worktree for each variant.
- For an exact change (a faster algorithm), compare the archives:
  `find store -name '*.a' | sort | xargs cat | shasum`. The two values must be
  the same.
- Do not trust the GRIN and native split of `--print-timings` without care.
  The GRIN program is lazy, and the native timer forces a part of it. The FC
  passes are forced: see the lines of each FC pass.
- Do not trust a profile of all functions for small hot functions such as
  `compare`. Confirm with `sample` and with instruction counts.
- Do not give a number from a GHC-built compiler as the result of a change.

### Instruction counts with cachegrind

Two cachegrind runs of one binary can differ by 1% to 3%. The cause is the
ticker of the runtime system. The ticker is an OS thread that starts when the
program forks its second Haskell thread. Every 20 ms of real time, it asks
for a context switch, and each switch costs instructions. Refer to "Context
switches" in [multi-threaded-rts-design.md](multi-threaded-rts-design.md).

A program under cachegrind is approximately 50 times slower. Thus, it gets
many more ticks than a usual run. More load on the machine makes the run
slower and gives more ticks again.

The table gives the instruction counts of one binary for one input. The
input is the frontend on `aihc-rts` and `aihc-prim` at `-N1`.

| Ticker | Run 1 | Run 2 | Run 3 |
| --- | ---: | ---: | ---: |
| On | 41,598,520,729 | 42,812,782,344 | 42,449,104,274 |
| Stopped | 41,069,769,722 | 41,068,817,149 | 41,068,789,526 |

The four processes of runs 1 and 2 ran at the same time. The processes of
run 3 ran one after the other. With the ticker stopped, the largest
difference is below 0.003%.

The runtime system has no option that stops the ticker. On Linux, use this
library to stop it. Write the code to `notick.c`:

```c
#define _GNU_SOURCE
#include <dlfcn.h>
#include <time.h>
#include <unistd.h>

static int (*real)(const struct timespec *, struct timespec *);

/* The ticker sleeps for exactly 20 ms. Its thread stops here. */
int nanosleep(const struct timespec *time, struct timespec *rest) {
  if (time->tv_sec == 0 && time->tv_nsec == 20000000) {
    for (;;) {
      pause();
    }
  }
  if (real == NULL) {
    real = dlsym(RTLD_NEXT, "nanosleep");
  }
  return real(time, rest);
}
```

Then build the library and count the instructions:

```sh
gcc -shared -fPIC -O1 notick.c -o notick.so -ldl
LD_PRELOAD=$PWD/notick.so valgrind --tool=cachegrind \
  --cachegrind-out-file=/dev/null PROGRAM ARGS +RTS -N1 -RTS
```

Obey these rules for the library:

- Use it only to count instructions. Do not use it to measure time.
- Use it only at `-N1`. This option is an exception to "Default RTS options".
- Do not use it for a program that must have ticks. Without ticks, a long
  computation can keep other Haskell threads from their work.
- Do not use it for a program that sleeps for exactly 20 ms. The thread that
  sleeps then stops.
- If `AIHC_TICK_NS` changes in the runtime system, change the value in the
  library.
- If a count has the ticker, do not use a difference below 3% as a result.

Allocated bytes do not have this problem. Their difference between two runs
is approximately 0.001%, with the ticker or without it.

### Use of GHC

At this time, GHC optimizes better than AIHC. Thus, a GHC-built AIHC is a
useful reference. Use GHC only for these tasks:

- Find the cause of a performance problem, for example with a cost-centre
  profile.
- Compare the two binaries on the same input. If a stage is much slower in the
  AIHC-built binary, the cause is in the optimizer or in the runtime system.
  If the stage is slow in both binaries, the cause is in the algorithm.

Confirm each result with an AIHC-built binary. The two compilers optimize
different code, so a hot function in one binary can be cold in the other.

### The -O2 link benchmark

An -O2 self-compile takes more than one hour. The `microhs-self-compile`
benchmark of the `benchmarks` submodule takes some minutes at -O2. Its LTO
link has the same hot steps as the link of the self-compile: the object, the
inliner, and the points-to analysis.

Use `just bench-o2` to build the aihc of the checkout and measure this
benchmark with it. Use `just bench-o2 COMPILER` to measure with a different
aihc executable. The benchmark is the `mhs` executable of the MicroHs package.
The script `scripts/bench-o2.sh` gets the sources from the `microhs-package`
output of the flake of the submodule. It copies them to `.aihc-target/bench/`
and builds `mhs` there at -O2 with `--print-timings`. It does not use the
freeze file of the benchmark. It prints the time of each FC pass,
the GRIN lowering, the points-to analysis and its rewrites, the object, the
native link, and the total link time.

With `--print-timings`, the compiler forces the FC program after each pass
of the LTO link. Thus, the time of each FC pass is correct. The GRIN program
is not forced, so a part of the GRIN work shows in the object time.

A per-module build with `--print-timings` prints the same FC pass lines for
each module, with the package and the module in front. It also prints the
graft and the strip of the interfaces. `--timing-report` adds the sum of
each pass for each unit. Thus, you do not need the timestamps of the `-v`
lines for the pass times.

## Where the iteration time goes

The current optimization loop does two full self-compiles before the
measurement. Each full self-compile builds all Hackage dependencies again.

1. A released AIHC (stage 0) builds the branch (stage 1). Stage 1 has the new
   optimizer, but the old optimizer compiled its code.
2. Stage 1 builds the branch again (stage 2). Now the new optimizer compiled
   the code.
3. Stage 2 builds AIHC. This build is the measurement.

The store key of each package includes the compiler identity. A new compiler
thus gets an empty store, and it compiles all dependencies again. The
dependencies are the larger part of the work:

| Part of the stage 2 build (Dec 2, by stage 1) | Instructions | Allocated |
| --- | ---: | ---: |
| Hackage dependencies and core libraries | 21.45 T | 4,291 GB |
| Local packages and the executable | 13.17 T | 2,697 GB |

Thus, about 62% of each full build is dependency work. The local step alone
takes about 112 s wall time at -N12 on an idle machine.

## Lower the iteration time

The loop now costs two full builds (F) and one local step (L). By
instructions, L is about 0.38 F. The steps below cut the loop to one full
build for the number in a PR, and to two local steps for most experiments. Do
them in this order.

```mermaid
flowchart LR
    subgraph now["Now: 2 F + L"]
        direction LR
        n0["Fixed stage 0"] -- F --> n1["Stage 1"] -- F --> n2["Stage 2"] -- L --> n3["Measurement"]
    end
    subgraph full["Step 1, full tier: minutes + F + L"]
        direction LR
        f0["Fixed stage 0"] -- minutes --> f1["Stage 1"] -- F --> f2["Stage 2"] -- L --> f3["Measurement"]
    end
    subgraph fast["Step 3, fast tier: minutes + 2 L"]
        direction LR
        s0["Fixed stage 0"] -- minutes --> s1["Stage 1"] -- L --> s2["Hybrid stage 2"] -- L --> s3["Measurement"]
    end
```

Each arrow is one build. F is a full build with all dependencies. L is the
local step only. The full tier removes one full build. The fast tier removes
both full builds.

### 1. Keep stage 0 fixed and build stage 1 incrementally

The compiler output does not depend on the compiler that compiled the
compiler. The release workflow proves this property: stage 1 and stage 2 must
be byte-identical, or the job fails. Thus, stage 1 makes the same output as
stage 2, although an old optimizer compiled stage 1. Only its speed is lower.

Use a fixed AIHC as stage 0, for example the latest release. Keep its store
and its build root between iterations. Use this loop:

1. Stage 0 builds the branch (stage 1). The dependencies are already in the
   stage 0 store, and the build root recompiles only the changed modules. This
   build takes minutes.
2. Stage 1 builds AIHC. The result is the stage 2 binary.
3. The stage 2 binary builds AIHC. This build is the measurement.

This removes one full build, and it needs no new tool. Change stage 0 only at
a release. From time to time, let stage 2 build a stage 3 and compare the two
binaries. A nondeterminism defect makes this method wrong, and the comparison
finds it.

### 2. Measure on a frozen workload store

The measured run must compile only the local packages. Install the
dependencies of the workload one time, with a fixed `AIHC_COMPILER_IDENTITY`.
Each variant then compiles the same input on the same store. This is the
current manual practice. Make it a tool (see "Tools to make").

Update the frozen store only when the artifact format changes. Record the
store version with each result.

### 3. Use two tiers: a fast local tier and a full tier

In the fast tier, the new compiler rebuilds only the local packages of the
binary under test. The binary reuses the dependency objects of the frozen
store. The loop is then one local step to build and one local step to
measure: about 2 L in place of 2 F + L.

The fast tier does not see the effect of the optimization on `containers`,
`text`, and `base`. These packages hold much hot code: Map and Set nodes are
about 300 GB of the local-step allocation. Thus, use the fast tier to select
ideas. Use the full tier (step 1) for the number in the PR.

### 4. Get a static signal before a timed run

An optimization changes the generated code before it changes the time.
Compare the two compilers on the same modules: FC size, GRIN allocation sites,
thunks, closures, and object size per module. This comparison takes seconds on
the hot modules (`Aihc.Fc.Simplify`, `Aihc.Fc.Name`, `RegAlloc`,
`Data.Map.Internal`). If nothing changes in the hot modules, do not do a timed
run.

### 5. Replay one phase for algorithm work

For a faster algorithm, a full local step is too much. Write the input of a
phase to a file one time, then run only that phase. `aihc-dev fc-passes`
already does this for the FC passes. Make the same tool for GRIN, Lir,
register allocation, and the type checker. The iteration time then is the
incremental stage 1 build plus some seconds.

### 6. Run the variants in parallel on equal machines

Run the baseline and the variant at the same time on two equal Linux build
servers, or one after the other on one idle machine. Keep the binary of each
main commit in a local cache, keyed by the commit hash. Then a comparison
needs only the variant build. This is a local cache, not a CI workflow.

### 7. Cache the output of each phase (long term)

The store key now includes the full compiler identity. A change in the
register allocator thus compiles all packages again from the parser. Key each
phase output by its input and by the source hash of the code of that phase and
of each earlier phase. Then a backend change reuses the parse, resolve,
type-check, and FC results. The component boundaries (`aihc-resolve`,
`aihc-tc`, FC, GRIN) already give the natural cut points. First, measure the
share of each phase in the full build. If the backend share is small, this
cache is not worth its complexity.

### Summary

| Loop | Steps | Cost | When to use it |
| --- | --- | --- | --- |
| Now | Stage 0 builds stage 1, stage 1 builds stage 2, measurement | 2 F + L | Do not use |
| Step 1 | Incremental stage 1, stage 2, measurement | Minutes + F + L | The number in the PR |
| Step 3 | Incremental stage 1, local rebuild, measurement | Minutes + 2 L | Select optimization ideas |
| Step 4 | Incremental stage 1, code comparison of hot modules | Minutes + seconds | Filter ideas before a timed run |
| Step 5 | Incremental stage 1, phase replay | Minutes + seconds | Algorithm work |

## Tools to make

Each session now writes its own scratch scripts (`stage1.sh`, `stage2.sh`,
`local.sh`) and finds the same traps again. One shared tool set removes this
cost. Priority 1 tools give the largest gain for the smallest work.

| Priority | Tool | What it does | Removes this problem |
| --- | --- | --- | --- |
| 1 | `just bench-compiler <ref>` | Builds the stage 2 binary from an incremental stage 1 of `<ref>` (step 1). Runs the local step on the frozen store. Writes instructions, allocation, GC, wall time, and size as JSON. | Each session writes its own scripts. Old objects make a wrong result. |
| 1 | `just bench-compare <a> <b>` | Runs `bench-compiler` for two refs and prints the differences in percent. Uses the cached binary of a main commit. | Manual comparison of two runs |
| 1 | Frozen workload store | Installs the dependencies one time with a fixed compiler identity. Records the artifact format version. | A different store for each variant |
| 1 | Load check | Stops a timed run if the load is above a limit or the benchmark watcher runs | Wrong wall times under load |
| 2 | `--bench-local-only` mode | The fast tier: rebuilds only the local packages of the binary under test (step 3) | Two full builds for a first result |
| 2 | Code comparison report | Compares FC size, GRIN allocation sites, thunks, closures, and object size per module for two compilers (step 4) | Timed runs for ideas that change nothing |
| 2 | Strict phase timers | Forces the output of each phase before its timer stops, in a benchmark mode | The lazy FC time shows in the native timer |
| 2 | Symbolized build flag | Keeps the private function names in the object, so that `sample` and `perf` can name them | A local patch to `Aihc.Native.Object` for each profile |
| 3 | Phase replay | Writes the input of a phase to a file and runs only that phase (GRIN, Lir, register allocation, type checker) (step 5) | A full local step for an algorithm change |
| 3 | Allocation profile per site at -N12 | Counts allocation per constructor and function with counters per capability | The profiled compiler is too slow at -N12 |
| 3 | Result history | Keeps each result with its commit, machine, and store version. The `benchmarks` repository can hold it. | No record of earlier numbers |
| 4 | Phase output cache | Reuses the parse, resolve, type-check, and FC results for a backend change (step 7) | A backend change compiles all packages again |

## Observability to port from GHC

Earlier sessions used GHC-built compilers for caller attribution and
per-closure counts, because AIHC did not have these tools. A GHC-built
compiler does not show the cost of the code that AIHC makes. Thus, AIHC must
get each GHC feature below that we need. Priority 1 features
block optimization work now.

| Priority | GHC feature | What it shows | AIHC now | Port |
| --- | --- | --- | --- | --- |
| 1 | Cost-centre profile with late cost centres (`-fprof-late`, `+RTS -p`) | Time and allocation per top-level function, with inherited costs and callers | `--profile` gives late cost centres on GRIN functions and a tree for each OS thread | Late cost centres on top-level functions, an inherited-cost tree, counters per capability |
| 1 | Ticky-ticky counters (`-ticky`) | Entries and allocation per closure, unknown calls, thunk updates | `--profile-allocations` counts per constructor only. The count per site is a local patch. | Allocation per site, entries per function, unknown and over-saturated calls. Design: `docs/design/ticky-counters.md` |
| Done | Eventlog (`+RTS -l`) and `traceMarker` | GC events, capability activity, and user markers on a time line | `+RTS -l` writes a GHC eventlog with GC, thread, and user events | Phase markers in the compiler |
| Done | Heap profile by type and by info table (`-hT`, `-hi`) | Live heap over time, by closure type or by source location | `+RTS -hT` and `+RTS -hi` write a GHC `.hp` file. A census runs at a full collection after each interval (`-i`). | Nothing |
| 2 | Info table provenance (IPE) | The source location of each info table | `--info-table-map` gives each info table of the local packages its binding, module, file, and the span of its top-level binding. `whereFrom`, the eventlog, and `-hi` use it. | The span of each `let` binding and lambda. Design: `docs/aihc-manual/src/developers/info-table-provenance.md` |
| 2 | Dumps of each pass (`-ddump-simpl`, `-ddump-stg-final`) | The program after each pass, for one module | `--keep-core` and `--keep-grin` for some modules, `aihc-dev fc-passes` | One flag that writes the FC, GRIN, and Lir of each pass for any module in any package |
| 3 | Retainer profile (`-hr`) | The objects that keep memory alive | No | After the heap profile |
| Done | RTS summary (`+RTS -s`) | Allocation, GC count, GC time, peak memory | `AIHC_RTS_STATS` | Nothing |

Put each feature in AIHC, not in a separate tool, so that each stage binary
has it. A profile must work at -N12 on the full local step. Before this, the
AIHC profilers failed on that workload.

## Checklist for an optimization PR

- [ ] Give the kind of improvement: algorithm, optimization, or runtime
  system code.
- [ ] Give the instructions and the allocation of the local step, before and
  after, from the full tier.
- [ ] Give the commit, the machine, and the store version of the measurement.
- [ ] For an algorithm change, show that the store archives are
  byte-identical.
- [ ] For an optimization, give the cost of the new pass and the net result.
- [ ] Give the change in executable size.
- [ ] For a new -O1 pass, show that the stage 2 self-compile is faster.
- [ ] For a new RTS default, give the argument that "Default RTS options"
  asks for.
- [ ] Correct the optimizer, not the library code that is slow. A change in
  the caller only hides the defect.
- [ ] Write each idea that you measured and rejected in the PR, with its
  number. This stops other sessions from trying it again.

## Open questions

- What share of the full build does each phase take (parse, resolve, type
  check, FC, GRIN, Lir, native)? The answer decides if the phase output cache
  (step 7) is worth its complexity.
- How well does the fast tier predict the full tier? Measure 5 to 10 past
  optimization PRs in both tiers.
- Which machine is the reference: the M4 Pro or a Linux build server? The
  efficiency cores of the M4 Pro add noise to wall time.
