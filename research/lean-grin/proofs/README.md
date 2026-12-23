# The proofs

| File | Contents |
| --- | --- |
| `Grin/Semantics.lean` | Determinism, and the evaluation of a `GrinBind` as two evaluations. |
| `Grin/Heap.lean` | How a cell can change. |
| `Grin/Library.lean` | Membership in sets and lookup in maps. |
| `Grin/Equality.lean` | The meaning of the generated `==` functions. |
| `Grin/Executable.lean` | The executable machine agrees with the relation. |
| `Grin/Invariant.lean` | `EnvOK`: the facts of the simplifier are true for a heap. |
| `Grin/EvalRule.lean` | The rule for `eval`, without the simplifier around it. |
| `Grin/BindResults.lean` | The generated `bindResults` adds true facts only. |
| `Grin/Refinement.lean` | The correctness property, and its composition. |
| `Grin/WholeProgram.lean` | From function bodies to whole programs. |
| `Grin/Simplify.lean` | The theorems about the generated `simplifyExpr`. |

## The correctness property

`Refines P ρ H e e'` compares a source `e` with a target `e'`. The two start in
the same environment and the same heap. When the source is safe, then

1. the target is safe,
2. each result of the source is a result of the target, with the same heap,
3. each result of the target is a result of the source, with the same heap.

### Why this property

We compared three properties.

- **Equal results.** Parts 2 and 3. This alone says nothing when the source has
  no result. A target with a runtime error would then be correct.
- **Equal traces.** The model has no input and no output, so a trace would only
  have internal steps. The target has fewer steps, so the traces are not equal.
- **Simulation.** A forward simulation says: when the source takes a step, the
  target takes zero or more steps to a related state. This is not sufficient
  here. The rule makes the target shorter, so many source steps have zero
  target steps. Without a measure that decreases, a target could stop while the
  source runs. The converse is also necessary: a target must not have a
  behavior that the source does not have.

`Refines` compares complete evaluations, so it does not need a relation between
intermediate states. It includes part 1, so it also excludes new runtime
errors. A safe evaluation ends or runs for ever, and `Refines.diverges` proves
that the source runs for ever if and only if the target does. The machine is
deterministic, so an expression has one behavior. The three parts thus say that
the source and the target have the same behavior.

The property has a premise: the source is safe. A target can have a result when
the source has a runtime error. The simplifier removes an unused constant, and
the constant could name an unbound variable. A program from the compiler has no
such errors, but this spike does not prove that.

### The heap

The property says that the final heaps are equal. This is stronger than
necessary, and it is only possible because the subset has no `GrinStore`. The
simplifier removes unused stores and shares equal nodes. Then the addresses of
the other cells change. A property for these rules needs a relation between
heaps, such as the memory injections of CompCert.

## The theorems

| Theorem | Statement |
| --- | --- |
| `eval_rule_correct` | When the rule applies and the facts are true, the source and the result of the generated `simplifyExpr` go to the same value and the same heap. It holds for both evaluation modes and for each stack. |
| `simplifyExpr_correct` | For straight-line code, the generated `simplifyExpr` has a result. The result refines the source. |
| `simplifyProgram_correct` | The simplification of all straight-line functions at the same time keeps the behavior of each expression. |

Straight-line code (`Straight`) has constants, `eval` with an update, fetches,
calls, primitive operations, and binds of these.

The preconditions are:

1. `EnvOK`: the facts in the `Env` are true. `bindResults_ok` proves that each
   bind keeps this. At the start, only facts about globals are necessary.
2. `Fresh`: each binder is a new name. This is part of `Straight`.
3. `Direct`: the called functions have no unfolding and no box worker, so the
   simplifier does not inline them.
4. `PrimsKeepNodes`: a primitive operation does not change a node.
5. `Safe`: the source has no runtime error.

`simplifyProgram_correct` uses the definition `simplifyBody`, which is written
by hand. It applies the generated `simplifyExpr` to each function body. The
Haskell function `simplifyGrinProgram` also builds the `Env` and runs
`Aihc.Grin.Anf`. These parts are not in the theorem.

## How the proofs stay independent of the code form

A proof that opens a generated definition breaks when the form of the Haskell
code changes. Thus each generated function has one lemma that gives its
meaning, for example `isEvaluated_reason` and `bindResults_added`. The other
proofs use only this lemma.

## Trusted parts

The theorems do not use `sorry` or a new axiom. `tests/Axioms.lean` checks the
axioms of each main theorem. `FINDINGS.md` has the list of trusted parts
outside of Lean.
