# Optimization profiles

This page tells which optimizations each profile runs.
The profiles are `-O0`, `-O1`, `-O2`, and `-Os`.
The design document [docs/optimization.md](https://github.com/ai-haskell-compiler/aihc/blob/main/docs/optimization.md) gives the details of each pass.

## The purpose of each profile

| Profile | Purpose | Scope |
| --- | --- | --- |
| `-O0` | Finish the compile as quickly as possible. | Each module. |
| `-O1` | Make fast code without a whole-program compile. | Each module, with the optimizer interfaces of its imports. |
| `-O2` | Make the fastest code. | The whole program, merged into one System FC program. |
| `-Os` | Make a small executable. | The whole program, merged into one System FC program. |

`--lto` gives the whole-program scope to `-O0` and `-O1`.
It does not add passes.

## One plan for each profile

The function `optimizationPlan` in `Aihc.Cli.OptimizationPlan` changes a profile into an `OptimizationPlan`.
The command line makes the plan one time.
The plan contains these items:

- The scope: each module or the whole program.
- The list of System FC passes, in their order.
- A flag for the heap points-to analysis of GRIN.
- A flag for the optimizer interfaces of the modules.

No pass reads the profile.
Each pass reads the plan only.
To add an optimization to a profile, put its pass in the plan of that profile.
Do not add a condition on the profile in a pass.

Some steps after GRIN still read the profile.
The section [Steps that read the profile](#steps-that-read-the-profile) gives them.

## System FC passes

This table gives the System FC passes of each profile.
A number in brackets is the phase.
The phases count down from 2 to 0, as in GHC.
The phase controls which rewrite rules fire and which `INLINE` pragmas are active.

| Pass | Module | `-O0` | `-O1` | `-O2` | `-Os` |
| --- | --- | --- | --- | --- | --- |
| Float root lets | `Aihc.Fc.FullLaziness` | No | Yes | Yes | Yes |
| List producers | `Aihc.Fc.ListFusion` | No | Yes | Yes | Yes |
| Eta expansion | `Aihc.Fc.Arity` | No | Yes | Yes | Yes |
| Local specialization | `Aihc.Fc.Specialise` | No | Yes | Yes | Yes |
| Super-specialization | `Aihc.Fc.SuperSpecialise` | No | No | Yes | No |
| Top-level specialization | `Aihc.Fc.Specialise` | No | Yes | Yes | Yes |
| Shrinking inliner | `Aihc.Fc.Inline` | One round of the quick policy, [0] | [2] | [2] | [2], [1], [0] |
| Growing inliner | `Aihc.Fc.Inline` | No | [2], [1], [0] | [2], [1], [0] | No |
| Demand analysis | `Aihc.Fc.Demand` | No | Yes | Yes | Loop arguments only |
| Worker/wrapper | `Aihc.Fc.WorkerWrapper` | No | Yes | Yes | No |
| Simplifier walk | `Aihc.Fc.Simplify` | No | [1], [0] | [1], [0] | [0] |
| Unroll | `Aihc.Fc.Unroll` | No | Yes | Yes | No |
| Call patterns | `Aihc.Fc.CallPattern` | No | [0] | [0] | No |
| Recursive patterns | `Aihc.Fc.RecursivePattern` | No | No | Yes | No |
| State tokens | `Aihc.Fc.StateToken` | No | Yes | Yes | Yes |
| Common subexpressions | `Aihc.Fc.Cse` | No | Yes | Yes | Yes |
| Full laziness | `Aihc.Fc.FullLaziness` | No | Yes | Yes | Yes |
| Constant lifting | `Aihc.Fc.ConstantLift` | No | Yes | Yes | Yes |

The simplifier is also part of each inliner round.
Thus, each profile with an inliner also does these rewrites:

- Beta reduction.
- The case of a known constructor.
- Constant folding of primitive calls with literal arguments (`Aihc.Fc.Fold`).
- Rewrite rules of the active phase.
- Case of case, with join points.

`-O0` runs one round of the inliner with the quick policy (`quickPolicy`).
This policy is the shrinking policy, but it does not walk the copies of the values of other modules.
The round copies only a site that does not make the program larger.
The round is in phase 0, thus each rewrite rule can fire.
`-O0` has no other pass.

The source of truth is `optimizationPlan`.
If this table and the code disagree, the code is correct.
Then, correct this table.

## Optimizer interfaces

At `-O0` and `-O1`, each module writes an optimizer interface.
The interface gives small function bodies, dictionary facts, and rewrite rules.
The inliner of an importing module uses them.
`-O2` and `-Os` do not use interfaces, because they see the whole program.
A plan without passes does not use interfaces, because it copies nothing.

## Steps after System FC

These steps run in each profile, `-O0` also.

| Step | Module | What it does |
| --- | --- | --- |
| GRIN normalization | `Aihc.Grin.Anf` | Flatten bind sequences and remove copy binds. |
| GRIN simplification | `Aihc.Grin.Simplify` | Remove an `eval` of a value in weak head normal form. Change an `apply` of a known closure into a direct call. Inline a function whose body is one store, one constant, one primitive call, or one tail call. Select the alternative of a case on a known constructor. |
| Allocation placement | `Aihc.Grin.Allocation` | Move a store into the case alternatives that use it. |
| Dead code removal | `Aihc.Grin.Dce` | Remove the definitions that no public value reaches. |
| Heap reservations | `Aihc.Grin.Heap` | Merge the heap reservations between two safe points. |
| Identical functions | `Aihc.Grin.Merge` | Merge the functions that are the same after a change of variable names. |
| Tail callees | `Aihc.Lir.Lower` | Merge a function with the tail callees that only it reaches. Change a self tail call into a loop. |
| Lir preparation | `Aihc.Lir.Inline` | Resolve constants and inline the Lir `inline` functions. Then remove common subexpressions and thread constant branches. |
| Copy forwarding | `Aihc.Native.Lir` | Remove copies of pointers and integers. Native back end only. |

## Steps that read the profile

These steps read the profile or a flag of the plan.

| Step | `-O0` | `-O1` | `-O2` | `-Os` | Control |
| --- | --- | --- | --- | --- | --- |
| Heap points-to analysis and its rewrites | No | No | Yes | Yes | `planGrinPointsTo` |
| Constructors in registers | No | No | Yes | No | `planGrinNodeResults` |
| Array loop rewrites and argument bundles | No | No | Yes | Yes | Run after the points-to analysis only |
| Copy of small continuations into callers | No | No | Yes | No | The Lir `moduleCopyContinuations` setting |
| Copy of the evaluation fast paths into each force site | No | No | Yes | Yes | The Lir `moduleInlineForce` setting |
| Lir simplification (`Aihc.Lir.Simplify`): simplify Boolean switches, rotations, and widths, and remove repeated calculations | No | Yes | Yes | Yes | The Lir `moduleSimplify` setting |
| LLVM code goal | Fast | Fast | Fast | Small (`optsize`) | `Llvm.SmallCode` |
| Clang level | `-O0` | `-O1` | `-O2` | `-Os` | The profile, for C sources and LLVM output |

The run-time system is always compiled at `-O2`.
The profile of the program does not change it.

## Rules for `-O0`

`-O0` must stay fast.
A pass can go into the `-O0` plan only if it obeys these rules:

- The pass does one linear walk over each body, or a fixed small number of walks.
- The pass does not make the program larger.
- The pass can use the optimizer interfaces of other modules.
  But it must not walk the copies that it gets from them.
- The pass does not need a whole-program analysis.
- The benchmarks show that the pass decreases the run time or the allocation.
- The benchmarks show a small increase of the compile time only.

Use the [benchmarks](https://github.com/ai-haskell-compiler/benchmarks) submodule to get the numbers.

The inliner round of `-O0` needs the interfaces.
Without them, the round did not decrease the run time of the benchmarks.
With them, the geometric mean of the run time decreased by about 40%.
The compile time of the core libraries increased by about 20%.
The walk of the copies from the interfaces took a quarter of the time of the round.
The round does not walk them, and the run time did not change.
Give the numbers in the PR that adds the pass.
