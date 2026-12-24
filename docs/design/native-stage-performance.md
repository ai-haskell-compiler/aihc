# Native stage performance

## 1. Purpose

The native stage changes a GC-GRIN module into an object file. In an `-O0`
build of parun (4,870 units), the native stage used 788 s of 1,993 s of task
time. That is 40% of the build, and it is the largest stage.

This note gives:

- The steps of the native stage and the cost of each step.
- The two corrections in this change, and their results.
- The next steps toward a streaming backend with a small live heap.

## 2. The steps of the native stage

The stage report (`--timing-report`) now has a table `# native steps`. A
build with `--timing-report` measures these steps for each module:

| Step | Code | Work |
| --- | --- | --- |
| `lower` | `Aihc.Lir.Lower.lowerModuleTo` | GC-GRIN to Lir, and the Lir simplifier for each function |
| `select` | `Aihc.Native.Lir.selectNativeItem` | Register allocation (`Aihc.Lir.RegAlloc`), the stack layout, and instruction selection |
| `encode` | `Aihc.Native.Emit.emitItem` | The reload filter and the machine code of each instruction |
| `seal` | `Aihc.Native.Object.sealFunction` | Branch relaxation of one function |
| `finish` | `Aihc.Native.Object` | The layout of the sections and the write of the object |

The lowering gives one function at a time to the consumer. Thus, the `lower`
time is the time of the lowering without the time of the consumer.

### 2.1 Cost of each step before the corrections

The data is from a build of `aihc-prim`, `aihc-base`, and a copy of
`GHC.Stats`, at `-O0`, with one capability (`+RTS -N1`):

| Step | Time (s) | Percent of the native stage |
| --- | ---: | ---: |
| `lower` | 11.0 | 30.7 |
| `select` | 15.5 | 43.3 |
| `encode` | 7.1 | 19.9 |
| `seal` | 0.7 | 1.9 |
| `finish` | 1.4 | 4.0 |

The cost is in `lower`, `select`, and `encode`. The cost of `seal` and
`finish` is small. No step is worse than linear on the synthetic module of
section 4: the time for each Lir function is almost constant.

A sample profile with `perf` (a compiler with `--debug-symbols`) gives this
data, as percent of all samples of the build:

| Code | Percent |
| --- | ---: |
| `Aihc.Lir.RegAlloc` (allocation, `encodeFunction`, liveness) | 11 |
| `Aihc.Native.Lir` (instruction selection) | 4.6 |
| `Aihc.Lir.Lower` | 2.1 |
| `Aihc.Lir.Simplify` | 1.6 |
| `Aihc.Native.Object` | 1.4 |
| Collector of the runtime | about 10 |
| `Data.Map` and `Data.Set` | about 3.5 |

The profile has no single hot function. The cost is proportional to the
number of Lir instructions.

### 2.2 The size of the Lir code

The Lir code of a polymorphic `do` block with 250 statements has 24,181
instruction lines. The inline evaluation sequences at each force site are
59% of these lines. The work of the program (`gc_reserved` blocks) is only
19%. Each force site has a copy of the fast paths of the evaluation helper:
the walk through indirections, the test of a claimed thunk, and the direct
entry of a thunk. The native stage pays for each of these instructions in
each step.

## 3. Corrections

### 3.1 No copies of the evaluation fast paths at `-O0`

The new option `lowerInlineForce` (`moduleInlineForce`) controls the copies.
At `-O0`, it is off. Then a force site has only the test for a value. Each
other object goes to the force helper of the shape of the fields. The helper
pushes the frame and calls `aihc_lir_eval`, which does the same work as
the fast paths. At `-O2` and `-Os`, the option is on, and the code is the same as
before. A later change also set the option to off at `-O1`. Another change
gave the helper its own copy of the usual fast paths. See `docs/lir.md`.

The code of an `-O0` build is a little slower when it forces a thunk. The
`-O0` build is for a fast compile, so this is the correct balance.

### 3.2 One liveness analysis for each function

The stack layout (`shareSlots`) used `functionIntervals` to get the live
range of each spilled value. That function encoded the function and ran the
liveness analysis a second time. Now the register allocator gives the
intervals of the spilled values in `allocationSpillIntervals`. The intervals
are the same, so the objects are the same: a build of `aihc-prim`,
`aihc-base`, and the `GHC.Stats` copy at `-O1` gives 346 objects with the
same bytes as before.

## 4. Results

The times are CPU times with one capability. The table gives the lowest time
of eight runs.

| Input | Before (ms) | After (ms) | Change |
| --- | ---: | ---: | ---: |
| Synthetic `do` block, 250 statements | 421 | 290 | -31% |
| Synthetic `do` block, 500 statements | 827 | 562 | -32% |
| `aihc-prim`, `aihc-base`, `GHC.Stats` copy (one run) | 35,936 | 26,476 | -26% |

A full `-O0` build of parun with four capabilities gives these numbers. The
stage times are sums of the wall times of the tasks.

| Measure | Before | After | Change |
| --- | ---: | ---: | ---: |
| Wall time of the build | 9 min 27 s | 8 min 14 s | -13% |
| CPU time (user) | 31 min 30 s | 27 min 58 s | -11% |
| `native` stage | 788 s | 626 s | -21% |
| All stages | 1,993 s | 1,758 s | -12% |
| Allocation | 1.80 TB | 1.63 TB | -9% |
| Time of the collector | 289 s | 253 s | -12% |
| Peak heap | 3.46 GB | 3.44 GB | -1% |

After the corrections, the steps of the native stage in this build are:

| Step | Time (s) | Percent of the native stage |
| --- | ---: | ---: |
| `lower` | 199 | 31.8 |
| `select` | 258 | 41.3 |
| `encode` | 125 | 19.9 |
| `seal` | 11 | 1.7 |
| `finish` | 31 | 5.0 |

## 5. Steps toward a streaming backend

The native stage already streams at the level of the function: the lowering
gives each function to the consumer, and the consumer writes its machine
code into the section buffers. The module tables that stay are the symbol
table of the object, the signatures of the module, and the relocations. The
next steps make each function cheaper and make the live heap smaller.

1. Make less Lir. Each Lir instruction costs time in each step. Look for
   other sequences that the lowering copies into each site, for example the
   entry of a function and the GC check. Move the cold paths of these
   sequences into shared helpers at `-O0`.
2. Use integer names in Lir. `Var`, `Label`, and `Symbol` are `Text`. The
   register allocator (`encodeFunction`), the use counts of the simplifier
   (`readCounts`), and the symbol table of the object (`internSymbol`) compare
   `Text` keys in `Data.Map`. Give each name a dense integer when the lowering
   makes it. Then use arrays in place of the maps.
3. Do the liveness analysis one time for each function. The allocator and
   the reload filter (`releaseStatements`) each find the uses of the values.
   Give the result of the allocator to the reload filter.
4. Run fewer simplifier passes at `-O0`. `simplifyFunction` runs more than
   seven passes on each function, and each pass counts the uses again. This
   is done: a build at `-O0` does not run the Lir simplifier. The Lir
   `moduleSimplify` setting controls it.
5. Keep a small live heap. Release the Lir of each function after its
   encoding. Do not keep a list of all items of a module. In a parallel
   build, the collector used 289 s, and the peak heap was 3.5 GB.

## 6. Other findings

The optimizer (`optimize` stage) is quadratic on the synthetic module. At
1,000 statements, the native stage takes 2 s, but the optimizer takes 51 s.
The cost is in `Aihc.Fc.Views` (`castedSpine` and `functionArity`) and in
`Data.Set`. This note does not correct it.
