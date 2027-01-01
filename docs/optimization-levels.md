# Optimization levels

## Purpose

This document gives the rule that puts a pass in the plan of an optimization
level. The rule is one number from one command. You do not make a judgment.

[optimization.md](optimization.md) is the design of the passes and of the
plans. [optimization-practices.md](optimization-practices.md) gives the
measurement tools for the speed of the compiler.

## Fixed rules of each level

These rules do not depend on a measurement.

| Level | Scope | Fixed rule |
| ----- | ----- | ---------- |
| `-O0` | Each module alone | The plan reads no optimizer interfaces. |
| `-O1` | Each module, with the interfaces of its imports | The plan has no whole-program pass. |
| `-O2` | The whole program | None. |
| `-Os` | The whole program | None. |

The scopes are those of a build without `--lto`. With `--lto`, `-O0` and
`-O1` merge the program, and they run the same passes.

The rule for `-O0` keeps incremental builds fast. An interface contains the
bodies of small values. If `-O0` reads interfaces, a change to one body
compiles each importer again. The benchmarks measure full builds only, thus
the score cannot show this cost.

## The score

The score of a level uses three numbers for each benchmark:

- `compile` is the cost of the compile of the benchmark and its dependencies.
  All packages have the level of the score. Thus the score of `-O0` uses
  `--dependency-optimization 0`, because the default level of the
  dependencies is then 1. Many benchmarks have only a few lines, and most of
  their code is in the dependencies.
- `run` is the cost of one run of the compiled program.
- `size` is the size of the stripped executable.

A cost is an instruction count: the median of the samples. On a machine
without counters, a cost is the CPU time: the minimum of the samples. Other
work on the machine can only add CPU time, thus the minimum is the best
estimate.

For one benchmark, the score is:

```text
score = compile^c * run^r * size^s
```

The score of a level is the geometric mean of the scores of all benchmarks.
A lower score is better.

Each level has its own exponents:

| Level | `c` | `r` | `s` | Meaning |
| ----- | --: | --: | --: | ------- |
| `-O0` | 1 | 0.25 | 0 | A run cost that is 4% lower pays for a compile cost that is 1% higher. |
| `-O1` | 1 | 1 | 0.25 | A run cost that is 1% lower pays for a compile cost that is 1% higher. A size that is 4% smaller pays for the same. |
| `-O2` | 0 | 1 | 0 | Only the run cost counts. |
| `-Os` | 0 | 0 | 1 | Only the size counts. |

The exponents are a decision of the project and not a result of a
measurement. The values in the table are a first proposal. The project owner
has not confirmed them. They are in `LEVEL_WEIGHTS` in
`benchmarks/aihc_bench/score.py`. If you change an exponent, change this
table in the same PR.

The score is a product. Thus the change between two compilers needs no
compiler without an optimizer as a reference. The change of two steps is the
product of the changes of each step.

## The command

`just opt-score LEVEL` measures one level. It compares the work tree with the
commit where the branch left `origin/main`.

```sh
just opt-score O1
just opt-score O1 --bench fgl-queries-v1
just opt-score O1 HEAD~1
just opt-score all --markdown
```

`LEVEL` is `O0`, `O1`, `O2`, `Os`, or `all`. A change to the optimizer has
one level as its target. Measure only that level during the work. Use `all`
one time at the end. It shows if a different level became worse.

The argument after `LEVEL` can be a different reference commit. All other
arguments go to `aihc-bench score` of the `benchmarks` submodule. Use
`--help` after `score` to see them.

The command does these steps:

1. It builds the compiler of the work tree (side B) with the `aihc` of the
   development shell. This build is incremental.
2. It gets the numbers of the reference commit (side A). If a stored
   baseline has them, it does not build or measure side A.
3. It compiles each benchmark one time at the level. Each compile also builds
   the dependencies. Several compiles go at the same time, but each compiler
   has one thread. Refer to
   [The compile on one thread](#the-compile-on-one-thread).
4. It runs each program two times. Only the second run counts.
5. It prints the change of the score of the level and a verdict. With
   `--rounds 2` or more, it also prints a 95% interval.
6. It prints the change of the bytes that the runs allocate. This number is
   not a part of the score. If the `run` cost changes and the allocated bytes
   do not, the cause is not the allocation.

One sample has no spread. Thus the report gives no interval, and only the limit
of 0.5% separates a change from the noise. `--compile-rounds` and `--rounds`
give more samples.

On a machine without instruction counters, the command cannot use a stored
baseline. It then measures the two sides in turn, with three compiles and
five runs for each side.

The verdict is for side B:

| Verdict | Condition |
| ------- | --------- |
| `better` | The score decreases by 0.5% or more. If there is an interval, it is fully below zero. |
| `worse` | The score increases by 0.5% or more. If there is an interval, it is fully above zero. |
| `worse` | Side B fails a benchmark that side A passes. |
| `no difference` | All other results. |

On macOS, a verdict against a stored baseline needs a change of 2%, because
the load of the machine changes the counts. For a smaller change, give
`--fresh-baseline`. The command then measures the two sides together.

The command also prints the change of each benchmark. Read these lines. A
geometric mean can hide one benchmark that becomes much worse.

## A fast iteration

Most of the time of a measurement is compile time. Do these steps to keep an
iteration short:

- Measure only the level that is the target of the change.
- While you look for a good change, give `--quick`. It measures 4 benchmarks
  with low noise. If they do not show the effect, give `--bench` for two or
  three benchmarks that show it.
- Do not change the reference commit during the work. The default reference
  stays the same until you merge `origin/main` into the branch.
- Let the first run store the baseline. Each later run measures side B only.
- Before you open the PR, run the target level one time with all benchmarks.
  On macOS, also give `--fresh-baseline`. Only this result decides.
- Then run `just opt-score all` one time.

The stored baseline is for one machine, one commit, and one version of each
benchmark. `--fresh-baseline` measures side A again.

`--nix-build` builds the compiler of the work tree with Nix from the tracked
files, as the command does for side A. Use it if you think that the
incremental build is the cause of a difference.

## The rule

The verdict of the target level decides the change:

| Verdict of the target level | Action |
| --------------------------- | ------ |
| `better` | Make the change in the plan of this level. |
| `worse` | Do not make the change. |
| `no difference` | Do not make the change. |

The last check with `all` protects the other levels:

| Verdict of a different level | Action |
| ---------------------------- | ------ |
| `better` or `no difference` | No action. |
| `worse` | Keep the change out of the plan of that level. Then run the check again. |

Obey these instructions:

- To add a pass to a level, add it to the plan in the work tree. Then run the
  command.
- To examine a pass that a level has, remove it from the plan in the work
  tree. Then run the command. Remove the pass only if the verdict is
  `better`.
- If a change is in the code of a pass, make it a parameter of the pass. Then
  each plan can select it. No pass reads the level.
- Put the Markdown output of the last check in the PR description.
- Do not use this rule for a change that keeps the compiler output the same.
  For that change, refer to
  [optimization-practices.md](optimization-practices.md).

`Aihc.Cli.OptimizationPlan` contains the plans. A comment at a pass in a plan
gives the reason for the pass. Give the change of the score in that comment.

## The noise

The spread is (maximum - minimum) / median of the instruction counts of the
same compiler. These are the causes of the spread, and what the command does:

| Cause | Action |
| ----- | ------ |
| The threads of the compiler share the work in a different order each time. | The compiler runs with `+RTS -N1`. |
| A compile uses the dependencies that an earlier compile built. | Each compile starts from the same prepared store. |
| The first compile on a machine downloads the packages. | A compile that counts runs with `--offline`. |
| Linux puts a program at different addresses in each run. | Each program runs at fixed addresses. |
| macOS puts the compiler at different addresses in each compile. | Each compile that counts runs at fixed addresses. |
| macOS removes the files of a compile from its file cache. | The command reads these files before each compile that counts. |
| macOS removes the files of a program from its file cache. | The run that does not count goes directly before the run that counts. |
| A program does more work for a longer path. | The two sides have copies of the compiler and of the checkout at paths of the same length. If a length differs, the command stops. |
| On macOS, the counts include the kernel. | The score on macOS leaves out `aihc-cpp-stackage` and `aihc-parser-stackage`. |
| `aihc` had 16 threads for the remote build cache, also without such a cache. They changed the order of the tasks. | `aihc` starts them only if it has a remote build cache. |

The table gives the spread at `-O1`. The first number is the median of the
benchmarks, and the second number is the maximum.

| Counts | Machine | Before | After |
| ------ | ------- | -----: | ----: |
| Compile | macOS, M4 Pro | 274% / 3,893% | 0.18% / 0.39% |
| Compile | Linux, i7-8705G | 191% / 3,512% | 0.20% / 1.15% |
| Run | macOS, M4 Pro | 0.13% / 5.6% | No change |
| Run | Linux, i7-8705G | 0.0009% / 0.25% | 0.0000% / 0.0001% |

The numbers "before" are from all 17 benchmarks. The compile numbers "after"
are from 8 benchmarks on macOS and 10 benchmarks on Linux.

The next table gives the change of the score between two builds of the same
source. Each command did one compile and one run on the M4 Pro.

| Level | All benchmarks | `--quick` |
| ----- | -------------: | --------: |
| `-O0` | +0.12% | -0.06% |
| `-O1` | +0.23%, -0.19% | +0.06%, +0.09% |
| `-O2` | -0.04% | -0.02% |

The first cause and the second cause also have a cost. Each compile now builds
all dependencies on one thread. Thus a compile round takes more time than
before.

Some noise stays:

- The compiler has more than one Haskell thread, also with `-N1`. The order
  of these threads can move a full collection. The collection then marks more
  or less data. Without the threads for the remote build cache, the spread of
  `rsa-verify` at `-O0` on Linux decreased from 2.43% to 0.08%. The spread of
  `pubgrub-solve` did not decrease. It is 0.3% to 0.6%.
- On macOS, the counts include the kernel. macOS has no counter for user mode
  only.
- On macOS, a busy machine has higher counts. At load averages of 60 and 25,
  the compile counts of one compiler at `-O1` differed by 0.9% to 1.4%.

`aihc-cpp-stackage` and `aihc-parser-stackage` read thousands of files. On
macOS, the kernel work for these files causes their spread. If the files are
not in the cache, `aihc-cpp-stackage` costs 3% more and `aihc-parser-stackage`
costs 4% more. We also measured a program that only reads the files. For the
files of `aihc-cpp-stackage`, it used 4.4 G to 5.9 G instructions with a warm
cache. The benchmark uses 8.0 G. Thus these benchmarks have a score on Linux
only.

The 20 ms ticker of the runtime system has an effect on some compiles only.
Without it, the spread of `pubgrub-solve` decreased from 1.10% to 0.55%, and
the spread of `sha-digest` did not change. The runtime system has no option
that stops the ticker. The effect is different under cachegrind, where a
program is much slower. Refer to [optimization-practices.md](optimization-practices.md).

A stored baseline has the number of the measurement method. After a change of
the method, the command measures side A again.

## The compile on one thread

The command measures the compile with `+RTS -N1`. Developers use `-N`, thus
the compile cost is the total work and not the wait of a developer. The score
does not show these effects:

- **Less parallel work:** a change can move work from many threads to one
  thread. The compile with `-N` then takes longer, but the score is the same.
- **More parallel work:** a change that only lets more threads work at the
  same time gets no better score.
- **The cost of threads:** with `-N`, threads can wait for a lock, do the same
  work two times, or look for work. With one thread, this cost is almost zero.
- **The collector with many threads:** the collections occur at different
  times and stop all threads.

If a change can have such an effect, also measure the wall time of a compile
with `-N`. Give this time in the PR. The published benchmarks use `-N` for
the compile.

On macOS, the compile cost also does not include the C compiler and the
linker that `aihc` starts.

## A correct measurement

- Use a machine with instruction counters. Linux needs
  `perf_event_paranoid` at 2 or lower. macOS has counters.
- If the report says that the cost is CPU time, a small change gets no
  verdict. The cloud containers have no counters.
- Do not run other work on the machine during the measurement.
- Use all benchmarks for the result in a PR.
- Do not change the exponents, the minimum change, or the benchmark set to
  get a verdict.

The first run on a machine builds the toolchains and the compiler of the
reference commit. This takes a long time. A later run uses the Nix store and
the stored baseline.

## Limits

- The result depends on the benchmark set. A set of small programs gives the
  compile cost too much weight.
- Passes interact. The command measures a change against the plans of the
  reference commit. Thus the order of changes has an effect.
- Instruction counts do not show cache effects or the wait between threads.
- The score does not measure an incremental build. The fixed rule of `-O0`
  covers this.
- No task examines the passes of each level again at regular intervals. A
  pass can become wrong for a level after other changes.
