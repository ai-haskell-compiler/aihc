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

When the program stops, it writes two files in the current directory:

| File | Content |
| --- | --- |
| `count.prof` | The report: the time and the allocation of each cost centre and each cost-centre stack. |
| `count.folded` | The same stacks as folded stacks, for a flame graph. |

The name of each file comes from the name of the program.

## Change the settings

Set these environment variables when you run the program:

| Variable | Default | Meaning |
| --- | --- | --- |
| `AIHC_PROFILE` | `PROGRAM.prof` | The path of the report. The folded stacks go to the same path with `.folded` in place of `.prof`. |
| `AIHC_PROFILE_INTERVAL_US` | `1000` | The CPU time of a thread between two time samples, in microseconds. |
| `AIHC_PROFILE_ALLOCATION_BYTES` | `262144` | The bytes that a capability allocates between two allocation samples. |

For example, this command writes the report to `/tmp/run.prof` and the folded stacks to `/tmp/run.folded`:

```bash
AIHC_PROFILE=/tmp/run.prof ./count
```

A smaller interval gives more samples and a larger report.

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
total time  =        24.86 secs   (24862 ticks @ 1000 us, 12 capabilities)
total alloc =     66493235160 bytes  (a sample at each 262144 bytes)
dropped     = 680 samples

COST CENTRE               MODULE             PACKAGE             %time %alloc

[collection]              <runtime>          <built-in>           16.0    0.0
$w$fOrdName$ccompare      Aihc.Fc.Name       aihc-0.3.4            9.2    0.0
$fOrdName$ccompare$p_p$p  Aihc.Fc.Name       aihc-0.3.4            2.1    0.0
transaction_closure_2     GHC.Conc.Sync      aihc-base-4.21.2.0    1.7    0.0
balance$p_p_p_p$p         Data.Map.Internal  containers-0.7        0.7    4.6
map$p_p$p                 GHC.Internal.Base  aihc-base-4.21.2.0    0.7    2.9
balanceL$p_p_p_p$p        Data.Map.Internal  containers-0.7        0.6    2.8
balanceR$p_p_p$p          Data.Set.Internal  containers-0.7        0.6    2.0
balanceL$p_p_p$p          Data.Set.Internal  containers-0.7        0.4    1.7
zip$p_p$p                 Prelude            aihc-base-4.21.2.0    0.4    1.9
++$p_p$p                  GHC.Internal.Base  aihc-base-4.21.2.0    0.4    1.5
simplifyExpr$p_p$p        Aihc.Fc.Simplify   aihc-0.3.4            0.2    1.0
```

The tree has 338,000 lines.
This part shows only the stacks with 15% or more of the inherited time.
The columns are narrower than in the file.

```text
                                                                                                                               individual     inherited
COST CENTRE                                      MODULE                             PACKAGE               no. ticks       bytes  %time %alloc  %time %alloc

MAIN                                             MAIN                               <built-in>              0     0           0    0.0    0.0  100.0  100.0
 asyncUsing_closure_7                            Control.Concurrent.Async.Internal  async-2.2.6             1     0           0    0.0    0.0   99.2   99.8
  concurrently'_closure_2                        Control.Concurrent.Async.Internal  async-2.2.6             2     0           0    0.0    0.0   99.0   99.8
   runTaskGraphWith_closure_3                    Aihc.Cli.TaskGraph                 aihc-0.3.4              3     0           0    0.0    0.0   99.0   99.8
    runWorker                                    Aihc.Cli.TaskGraph                 aihc-0.3.4              4     0           0    0.0    0.0   99.0   99.8
     runWorker_closure_7                         Aihc.Cli.TaskGraph                 aihc-0.3.4              5     0           0    0.0    0.0   98.6   99.8
      runWorker_closure_4                        Aihc.Cli.TaskGraph                 aihc-0.3.4              6     1           0    0.0    0.0   98.6   99.8
       addModuleBuild_closure_73                 Aihc.Cli.Install                   aihc-0.3.4              7     0           0    0.0    0.0   81.6   87.4
        tryWithContext                           Control.Exception                  aihc-base-4.21.2.0      8     0           0    0.0    0.0   81.6   87.4
         addModuleBuild_closure_74               Aihc.Cli.Install                   aihc-0.3.4           1289     0           0    0.0    0.0   80.1   86.0
          addModuleBuild_loop_121                Aihc.Cli.Install                   aihc-0.3.4           1401     0           0    0.0    0.0   52.6   49.3
           stripInterfaces$p_p_p$p               Aihc.Fc.Interface                  aihc-0.3.4           1402     0           0    0.0    0.0   51.9   48.7
            optimizeFcProgram_argument_thunk     Aihc.Cli.Install                   aihc-0.3.4           1403     0           0    0.0    0.0   51.9   48.7
             pruneImports$p$p                    Aihc.Fc.Imports                    aihc-0.3.4           1404     0           0    0.0    0.0   51.9   48.7
              planSlot_packageDirectory_thunk_2  Aihc.Cli.Install                   aihc-0.3.4           1405     0           0    0.0    0.0   45.6   48.7
               $wrunPass_rewritten_thunk         Aihc.Fc.Pass                       aihc-0.3.4           1408     1           0    0.0    0.0   45.6   48.7
                inlineProgram_result_thunk       Aihc.Fc.Inline                     aihc-0.3.4           1422     0           0    0.0    0.0   28.9   25.9
                 addTupleImports$p$p             Aihc.Fc.Imports                    aihc-0.3.4           1423     0           0    0.0    0.0   28.4   24.9
                  addTupleImports_loop           Aihc.Fc.Imports                    aihc-0.3.4           3723     0           0    0.0    0.0   19.3   16.6
                   mapMaybe$p_p$p                Data.Maybe                         aihc-base-4.21.2.0   3724    13    40284464    0.1    0.1   19.1   16.5
                    inlineProgram_closure_31     Aihc.Fc.Inline                     aihc-0.3.4           3725     0      290816    0.0    0.0   18.3   15.5
                     inlineProgram_final_thunk   Aihc.Fc.Inline                     aihc-0.3.4           3726     1           0    0.0    0.0   18.3   15.5
                      $wrunRounds                Aihc.Fc.Inline                     aihc-0.3.4           3930     1           0    0.0    0.0   16.5   13.8
                       $wrunRounds_loop_23       Aihc.Fc.Inline                     aihc-0.3.4           3940     1           0    0.0    0.0   15.9   12.8
          compileFcModules_closure_2             Aihc.Cli.Install                   aihc-0.3.4           1680     1           0    0.0    0.0   22.0   32.4
           compileGrinToFor                      Aihc.Cli.Backend                   aihc-0.3.4           1704     0           0    0.0    0.0   20.2   30.7
            withObjectWriter                     Aihc.Native.ObjectWriter           aihc-0.3.4           1705     1           0    0.0    0.0   20.2   30.7
             writeGrinObjectWith_closure_4       Aihc.Native.Emit                   aihc-0.3.4           1707     0           0    0.0    0.0   19.3   29.3
              $fApplicativeIO$c*>                GHC.Prim.Base                      aihc-prim-0.13.0     1725     4           0    0.0    0.0   17.4   26.6
```

The report shows these facts:

- The garbage collector has 16.0% of the time.
- The comparisons of `Name` values in `Aihc.Fc.Name` have 11.3% of the time, in all stacks.
- The FC optimization passes below `$wrunPass_rewritten_thunk` have 45.6% of the time and 48.7% of the allocation.
  The inliner (`$wrunRounds`) has 16.5% of the time.
- The object emission below `writeGrinObjectWith_closure_4` has 19.3% of the time and 29.3% of the allocation.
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
