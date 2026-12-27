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

The rule for `-O0` keeps incremental builds fast. An interface contains the
bodies of small values. If `-O0` reads interfaces, a change to one body
compiles each importer again. The benchmarks measure full builds only, thus
the score cannot show this cost.

## The score

The score of a level uses three numbers for each benchmark:

- `compile` is the cost of the compile of the benchmark and its dependencies.
- `run` is the cost of one run of the compiled program.
- `size` is the size of the stripped executable.

A cost is an instruction count. On a machine without counters, a cost is the
CPU time.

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
measurement. They are in `LEVEL_WEIGHTS` in `benchmarks/aihc_bench/score.py`.
If you change an exponent, change this table in the same PR.

The score is a product. Thus the change between two compilers needs no
compiler without an optimizer as a reference. The change of two steps is the
product of the changes of each step.

## The command

`just opt-score` compares the work tree with `origin/main`.

```sh
just opt-score
just opt-score --level O0 --level O1 --markdown
just opt-score HEAD~1 --bench fgl-queries-v1
```

The first argument can be a different reference commit. All other arguments
go to `aihc-bench score` of the `benchmarks` submodule. Use `--help` after
`score` to see them.

The command does these steps:

1. It builds the compiler of the reference commit (side A) and the compiler
   of the work tree (side B). The work tree includes changes that are not
   committed. It does not include files that Git does not track.
2. It compiles each benchmark with the two compilers, one after the other.
   It does this three times for each level where `c` is not zero.
3. It runs each program with the two compilers in turn.
4. It prints the change of the score of each level, a 95% interval, and a
   verdict.

The verdict is for side B:

| Verdict | Condition |
| ------- | --------- |
| `better` | The score decreases by 0.5% or more, and the interval is fully below zero. |
| `worse` | The score increases by 0.5% or more, and the interval is fully above zero. |
| `worse` | Side B fails a benchmark that side A passes. |
| `no difference` | All other results. |

The command also prints the change of each benchmark. Read these lines. A
geometric mean can hide one benchmark that becomes much worse.

## The rule

Apply the rule to each level separately.

| Verdict of the level | Action |
| -------------------- | ------ |
| `better` | Make the change in the plan of this level. |
| `worse` | Do not make the change in the plan of this level. |
| `no difference` | Do not change the plan of this level. |

Obey these instructions:

- To add a pass to a level, add it to the plan in the work tree. Then run the
  command.
- To examine a pass that a level has, remove it from the plan in the work
  tree. Then run the command. Remove the pass only if the verdict is
  `better`.
- If the verdicts of two levels are different, change only the plans of the
  levels with `better`.
- If a change is in the code of a pass, make it a parameter of the pass. Then
  each plan can select it. No pass reads the level.
- Put the Markdown output of the command in the PR description.
- Do not use this rule for a change that keeps the compiler output the same.
  For that change, refer to
  [optimization-practices.md](optimization-practices.md).

`Aihc.Cli.OptimizationPlan` contains the plans. A comment at a pass in a plan
gives the reason for the pass. Give the change of the score in that comment.

## A correct measurement

- Use a machine with instruction counters. Linux needs
  `perf_event_paranoid` at 2 or lower. macOS has counters.
- If the report says that the cost is CPU time, a small change gets no
  verdict. The cloud containers have no counters.
- Do not run other work on the machine during the measurement.
- Use all benchmarks for a result in a PR. Use `--bench` and `--level` only
  to find a cause.
- Do not change the exponents, the minimum change, or the benchmark set to
  get a verdict.

The first run on a machine builds the toolchains and two compilers. This
takes a long time. A later run uses the Nix store again.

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
