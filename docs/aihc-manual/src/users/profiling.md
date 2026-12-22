# Profiling

Use `--profile` to find the functions that use the most time and memory in a program.
The profile is similar to a GHC profile from `-fprof-late` and `+RTS -p`.

## Build a profiled program

Add `--profile` to the `aihc build` command:

```bash
aihc build Main.hs -O1 --profile -o count
```

The compiler gives a cost centre to each top-level function after optimization.
Thus, the profiled program has the same optimized code as a program without `--profile`.
Only two stores at the start of each function are added.

The compiler also compiles all dependencies with cost centres.
The store keeps these packages apart from the packages without cost centres.
Thus, the first profiled build compiles all dependencies again.

`--profile` is available only on POSIX targets.
The `wasm32-wasip3` target refuses it.

## Run the program

Run the program as usual:

```bash
./count
```

When the program stops, it writes the profile files in the current directory:

| File | Content |
| --- | --- |
| `count.prof` | The report: the time and the allocation of each cost centre and each cost-centre stack. |
| `count.folded` | The same stacks as folded stacks, for a flame graph. |
| `count.instructions.folded` | On Apple silicon with a hardware counter, the same stacks with instruction weights. |

The name of each file comes from the name of the program.

## Change the settings

Set these environment variables when you run the program:

| Variable | Default | Meaning |
| --- | --- | --- |
| `AIHC_PROFILE` | `PROGRAM.prof` | The path of the report. The folded stacks go to the same path with `.folded` in place of `.prof`. |
| `AIHC_PROFILE_INTERVAL_US` | `1000` | The CPU time of a thread between two time samples, in microseconds. |
| `AIHC_PROFILE_ALLOCATION_BYTES` | `262144` | The bytes that a capability allocates between two allocation samples. |
| `AIHC_PROFILE_STACKS` | `1048576` | The maximum number of cost-centre stacks of each OS thread. |

For example, this command writes the report to `/tmp/run.prof` and the folded stacks to `/tmp/run.folded`:

```bash
AIHC_PROFILE=/tmp/run.prof ./count
```

A smaller interval gives more samples and a larger report.

A large program can have more cost-centre stacks than the maximum.
Then a sample with a new stack gives its costs to the deepest stack of its path that the profiler has.
The `incomplete` line of the report header gives the number of these samples, and their ticks and bytes.
The total time, the inherited costs, and the table of cost centres stay correct.
To get more stacks, set a larger `AIHC_PROFILE_STACKS`.

## Measure retired instructions on Apple silicon

On Apple silicon, `--profile` also records retired instructions when macOS supplies a hardware counter.
Run the program as usual.

The `instructions` header gives the hardware count for all registered worker threads during the profile.
It includes runtime work and sample collection on those threads.
It excludes the sampler thread and the report writer.
At each CPU-time sample, the profiler assigns the increase in the instruction count to the sampled Haskell stack.
The counter measures the instructions, but the cost for each stack is an estimate.

The `unassigned instructions` header includes final intervals and samples without a recorded stack.
A short run can have a positive instruction count without a stack sample.
The `%instructions` columns give the individual and inherited shares of the full worker count.
The cost-centre table also includes centres with at least 1% of the instructions.

The additional file `count.instructions.folded` gives the instruction count for each sampled stack.
The original file `count.folded` continues to use ticks.
If macOS cannot supply thread instruction counts on Apple silicon, the report shows `instruction counter unavailable`.
Time and allocation remain available.

## Read the report

The report has three parts: a header, a table of the cost centres, and a tree of the cost-centre stacks.

### Header

```text
total time  =         0.10 secs   (99 ticks @ 1000 us, 1 capabilities)
total alloc =       198883928 bytes  (a sample at each 262144 bytes)
dropped     = 112 samples
```

- `total time` is the sum of the CPU time of all threads.
  A program that runs on 12 capabilities can have a total time that is 12 times its wall time.
- `total alloc` is the sum of the allocation of all capabilities.
- `dropped` is the number of samples that the profiler did not record.
  A sample is dropped when the tree of its thread is full, or when its thread does not run a capability.
  Usually the value is zero, and the profiler does not write the line.

### Table of cost centres

The table shows each cost centre with 1% or more of the time or the allocation.
It adds the costs of each cost centre in all its stacks.

```text
COST CENTRE        MODULE     PACKAGE             %time %alloc

[collection]       <runtime>  <built-in>           38.4    0.0
compareList        Prelude    aihc-base-4.21.2.0   32.3    4.1
countWords_loop_2  Main       exe                  19.2   65.0
showsUnsignedInt   GHC.Show   aihc-base-4.21.2.0    2.0    8.1
```

The package `exe` is the main program.

### Tree of cost-centre stacks

The tree shows each cost-centre stack that has a sample.
The indent of a line shows its depth: the callers of a cost centre are the lines above it with less indent.

```text
                                                                          individual     inherited
COST CENTRE          MODULE     PACKAGE      no.  ticks      bytes  %time %alloc  %time %alloc

MAIN                 MAIN       <built-in>     0      0          0    0.0    0.0  100.0  100.0
 [truncated]         <runtime>  <built-in>    12      0          0    0.0    0.0   81.8   78.4
  countWords_loop    Main       exe           13      1    5484512    1.0    2.8   81.8   78.4
   countWords_loop_2 Main       exe           24     17  101199448   17.2   50.9   49.5   56.2
    compareList      Prelude    aihc-base-4.  26     25    6163440   25.3    3.1   25.3    3.1
```

| Column | Meaning |
| --- | --- |
| `no.` | The number of the stack in the report. |
| `ticks` | The intervals of CPU time of this stack only. |
| `bytes` | The allocation of this stack only. |
| `individual` | The costs of this stack only, as a percentage of the total. |
| `inherited` | The costs of this stack and of all stacks below it, as a percentage of the total. |

## Names of the cost centres

A cost centre has the name of a function after optimization.
Thus, some names are not in the source code:

| Name | Meaning |
| --- | --- |
| `$wf` | The worker of `f` after the worker/wrapper transformation. |
| `f_loop`, `f_closure_3` | A local function of `f`. |
| `f_thunk`, `f_argument_thunk` | A thunk that `f` makes. |
| `f$float$8` | An expression that the compiler moved out of `f`. |

Other suffixes, for example `$p_p`, also name a function that the compiler made from `f`.

The time of a thunk goes to the function that made the thunk.
The stack of a thunk starts at the place that forces it, not at the place that made it.

The runtime has these cost centres:

| Cost centre | Meaning |
| --- | --- |
| `MAIN` | The root of all stacks. |
| `[collection]` | The garbage collector. |
| `[runtime]` | Runtime code that does not belong to a function. |
| `[truncated]` | The stack had more than 65536 frames. The profiler records only the top frames, below this cost centre. |

A deep recursion, for example a `foldr` on a long list, can give a `[truncated]` stack.

## Example: the compiler builds `text`

This report comes from a profiled AIHC compiler.
The compiler was built with `aihc build exe:aihc -O1 --profile`.
Then it compiled the `text` package and the `binary` package with 12 capabilities:

```bash
aihc install text -O1 --reinstall +RTS -N12 -RTS
```

The header and the table of cost centres:

```text
total time  =        34.70 secs   (34695 ticks @ 1000 us, 12 capabilities)
total alloc =     54154938648 bytes  (a sample at each 262144 bytes)

COST CENTRE               MODULE             PACKAGE             %time %alloc

[collection]              <runtime>          <built-in>           15.3    0.0
$w$fOrdName$ccompare      Aihc.Fc.Name       aihc-0.3.4            8.6    0.0
$fOrdName$ccompare$p_p$p  Aihc.Fc.Name       aihc-0.3.4            1.9    0.0
transaction_closure_2     GHC.Conc.Sync      aihc-base-4.21.2.0    1.7    0.0
atomically_closure_5      GHC.Conc.Sync      aihc-base-4.21.2.0    1.5    0.0
balance$p_p_p_p$p         Data.Map.Internal  containers-0.7        1.1    4.5
balanceL$p_p_p_p$p        Data.Map.Internal  containers-0.7        0.9    2.7
balanceL$p_p_p$p          Data.Set.Internal  containers-0.7        0.7    1.5
balanceR$p_p_p$p          Data.Set.Internal  containers-0.7        0.7    1.9
map$p_p$p                 GHC.Internal.Base  aihc-base-4.21.2.0    0.7    2.9
zip$p_p$p                 Prelude            aihc-base-4.21.2.0    0.4    2.0
++$p_p$p                  GHC.Internal.Base  aihc-base-4.21.2.0    0.4    1.4
simplifyExpr$p_p$p        Aihc.Fc.Simplify   aihc-0.3.4            0.2    1.1
```

The run used 34.06 s of user CPU time and 2.52 s of system CPU time.
The total time of the report is 95% of the sum.
The profiler does not sample threads that do not run a capability, or child processes such as the C compiler.

The tree has 281,000 lines.
This part shows only the stacks with 15% or more of the inherited time.
The columns are narrower than in the file.

```text
                                                                                                                              individual     inherited
COST CENTRE                                     MODULE                            PACKAGE              no. ticks    bytes  %time %alloc  %time %alloc

MAIN                                            MAIN                              <built-in>             0     0        0    0.0    0.0  100.0  100.0
 asyncUsing_closure_7                           Control.Concurrent.Async.Internal async-2.2.6            1     0        0    0.0    0.0   99.4   99.7
  concurrently'_closure_2                       Control.Concurrent.Async.Internal async-2.2.6            2     0        0    0.0    0.0   99.4   99.7
   runTaskGraphWith_closure_3                   Aihc.Cli.TaskGraph                aihc-0.3.4             3     0        0    0.0    0.0   99.4   99.7
    runWorker                                   Aihc.Cli.TaskGraph                aihc-0.3.4             4     0   278128    0.0    0.0   99.4   99.7
     runWorker_closure_7                        Aihc.Cli.TaskGraph                aihc-0.3.4             5     0        0    0.0    0.0   98.7   99.7
      runWorker_closure_4                       Aihc.Cli.TaskGraph                aihc-0.3.4             6     0   275736    0.0    0.0   98.7   99.7
       addModuleBuild_closure_73                Aihc.Cli.Install                  aihc-0.3.4             7     0        0    0.0    0.0   82.9   86.3
        tryWithContext                          Control.Exception                 aihc-base-4.21.2.0     8     0        0    0.0    0.0   82.9   86.3
         addModuleBuild_closure_74              Aihc.Cli.Install                  aihc-0.3.4          1122     0        0    0.0    0.0   81.4   84.6
          addModuleBuild_loop_121               Aihc.Cli.Install                  aihc-0.3.4          1198     0        0    0.0    0.0   54.7   48.7
           stripInterfaces$p_p_p$p              Aihc.Fc.Interface                 aihc-0.3.4          1199     0        0    0.0    0.0   54.0   48.1
            optimizeFcProgram_argument_thunk    Aihc.Cli.Install                  aihc-0.3.4          1200     0        0    0.0    0.0   54.0   48.1
             pruneImports$p$p                   Aihc.Fc.Imports                   aihc-0.3.4          1201     0        0    0.0    0.0   54.0   48.1
              planSlot_packageDirectory_thunk_2 Aihc.Cli.Install                  aihc-0.3.4          1202     0        0    0.0    0.0   47.5   48.1
               $wrunPass_rewritten_thunk        Aihc.Fc.Pass                      aihc-0.3.4          1205     0        0    0.0    0.0   47.5   48.1
                inlineProgram_result_thunk      Aihc.Fc.Inline                    aihc-0.3.4          1219     0        0    0.0    0.0   29.0   25.4
                 addTupleImports$p$p            Aihc.Fc.Imports                   aihc-0.3.4          1220     0        0    0.0    0.0   28.4   24.5
                  addTupleImports_loop          Aihc.Fc.Imports                   aihc-0.3.4          6808     0        0    0.0    0.0   18.0   15.0
                   mapMaybe$p_p$p               Data.Maybe                        aihc-base-4.21.2.0 11204    16 30780952    0.0    0.1   17.8   14.9
                    inlineProgram_closure_31    Aihc.Fc.Inline                    aihc-0.3.4         11205     0        0    0.0    0.0   17.1   14.0
                     inlineProgram_final_thunk  Aihc.Fc.Inline                    aihc-0.3.4         11206     0        0    0.0    0.0   17.1   14.0
                      $wrunRounds               Aihc.Fc.Inline                    aihc-0.3.4         11488     0        0    0.0    0.0   15.4   12.5
          compileFcModules_closure_2            Aihc.Cli.Install                  aihc-0.3.4          1304     0        0    0.0    0.0   21.7   31.5
           compileGrinToFor                     Aihc.Cli.Backend                  aihc-0.3.4          1323     0        0    0.0    0.0   19.9   29.9
            withObjectWriter                    Aihc.Native.ObjectWriter          aihc-0.3.4          1324     0        0    0.0    0.0   19.9   29.9
             writeGrinObjectWith_closure_4      Aihc.Native.Emit                  aihc-0.3.4          1325     0        0    0.0    0.0   19.0   28.6
              $fApplicativeIO$c*>               GHC.Prim.Base                     aihc-prim-0.13.0    1365     6        0    0.0    0.0   17.0   26.1
```

The report shows these facts:

- The garbage collector has 15.3% of the time.
- The comparisons of `Name` values in `Aihc.Fc.Name` have 10.5% of the time, in all stacks.
- The FC optimization passes below `$wrunPass_rewritten_thunk` have 47.5% of the time and 48.1% of the allocation.
  The inliner (`$wrunRounds`) has 15.4% of the time.
- The object emission below `writeGrinObjectWith_closure_4` has 19.0% of the time and 28.6% of the allocation.
- `planSlot_packageDirectory_thunk_2` is a thunk above the FC passes.
  The FC passes run when the build forces this thunk.

## Make a flame graph

The `.folded` file has one stack on each line, followed by its number of ticks.
Tools that read the folded format can show it as a flame graph.
Examples are `flamegraph.pl` and the web application speedscope:

```bash
flamegraph.pl count.folded > count.svg
```

## Costs of the profile

On the compiler itself, at `-N12`, a profiled build had these costs compared with a build without `--profile`:

| Measurement | Change |
| --- | ---: |
| Allocation | 0% |
| Instructions | +22% |
| Wall time | +22% |

The time includes the write of the report.
A long run can give a large report.

## Heap profile

Use a heap profile to find the objects that use the most memory over time.
The heap profile is similar to a GHC heap profile from `+RTS -hT` or `+RTS -hi`.

Each program can write a heap profile.
You do not need `--profile` for `-hT`.
Give the RTS options when you run the program:

```bash
./count +RTS -hT -RTS
```

The program writes the file `count.hp` in the current directory.
The file has the format of a GHC `.hp` file.
Use hp2ps or eventlog2html to show it as a graph:

```bash
nix shell nixpkgs#haskellPackages.eventlog2html -c eventlog2html count.hp
```

### Select the bands

A profile has a sample at each census.
A sample gives the live bytes of each band.

| Option | Band |
| --- | --- |
| `-hT` | The kind of the object: `CONSTR`, `FUN`, `THUNK`, `MUT_ARR_PTRS`, `ARR_WORDS`, and others. |
| `-hi` | The info table of the object: one band for each constructor, function, or thunk. |
| `-he` | The era of the object: one band for each era. Refer to "Eras" below. |

With `-hi`, build the program with `--profile` to get the names of the bands.
A name has the kind, the package, the module, and the name of the constructor or the function:

```text
CONSTR:containers-0.7:Data.Map.Internal:Bin    1843200
THUNK:exe:Main:countWords_thunk                  96000
```

Without `--profile`, a band has the kind and the address of the info table, for example `CONSTR@0x104f2c3a8`.
The names of functions and thunks are the same as the names of the cost centres.
Refer to "Names of the cost centres" above.

With `--info-table-map` and without `--profile`, a band also has a name.
If the compiler knows the source of the table, the name ends with the file and the span:

```text
CONSTR:exe:Main:Pair@Main.hs:5:13-25    1843200
```

### Eras

An era is a number that the program sets.
Each heap object keeps the era of its allocation.
With `-he`, the profile has one band for each era.
Use eras to find old data that the program does not release.

Import `GHC.Profiling.Eras` to set the era, as in GHC 9.10:

| Function | Effect |
| --- | --- |
| `setUserEra :: Word -> IO ()` | Sets the era of the next allocations. |
| `getUserEra :: IO Word` | Gives the era of the next allocations. |
| `incrementUserEra :: Word -> IO Word` | Adds the value to the era and gives the new era. |

The era starts at 1.
A static object has no era and is not in a band.

Build the program with `--profile` for `-he`.
Each heap object of such a build has one more word that keeps its era.
Without `--profile`, `-he` stops the program with this message:

```text
aihc runtime: the RTS option -he needs a program built with aihc build --profile
```

The compiler itself increments the era before each System FC pass and before each backend step.
Thus, an `aihc` from `aihc build --profile` shows which pass made each live object:

```bash
aihc build exe:main -O2 +RTS -he -i5 -po/tmp/eras -RTS
```

### Info table map

Build with `--info-table-map` to give each info table its source.
The source is the binding, the module, the package, the file, and the span.
The file is the path of the module below its source directory.
A thunk or a closure of a local binding has the span of that binding.
A closure of a lambda has the span of the lambda.
Another thunk or closure has the span of its top-level binding.

The option applies to the programs that you build and to the local packages.
A local package is a directory with a `.cabal` file or a package of `cabal.project`.
The option does not apply to the packages from Hackage or to the core libraries.
Thus, an object of these packages has no source.

These parts of the program use the sources:

| Part | Use |
| --- | --- |
| `GHC.InfoProv.whereFrom` | Gives the source of a value. `ipTyDesc` is always empty. |
| The eventlog | Has one `IPE` event for each info table. eventlog2html uses these events. |
| The `-hi` heap profile | Gives a name to each band. |

### Change the settings

| Option | Default | Meaning |
| --- | --- | --- |
| `-i<seconds>` | `0.1` | The time between two censuses. With `-i0`, each full collection makes a census. |
| `-po<stem>` | The program name | The file of the profile: the stem with `.hp` added. |

For example, this command writes a census each 0.5 seconds to `/tmp/run.hp`:

```bash
./count +RTS -hi -i0.5 -po/tmp/run -RTS
```

### How the census works

The collector makes a census at the end of a full collection.
When the time between two censuses ends, the next collection is a full collection.
Thus, a program with a heap profile makes more full collections, and it runs more slowly.
A smaller interval gives more samples and more full collections.

A census counts the live objects of the heap.
It does not count the thread stacks or the static objects.
The bytes of an object are the words of the object.

The heap profile is available only on POSIX targets.
The `wasm32-wasip3` target stops a program that gives `-h`, `-i`, or `-po`.
