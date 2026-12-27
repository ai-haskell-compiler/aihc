# The proofs

| File | Contents |
| --- | --- |
| `Grin/Semantics.lean` | Determinism of the machine. |
| `Grin/Evaluator.lean` | An evaluator with a limit on the depth of calls. It agrees with the machine. |
| `Grin/Executable.lean` | The executable machine agrees with the relation. |
| `Grin/Heap.lean` | How a cell can change. |
| `Grin/Relation.lean` | `HRel`: the relation between two heaps. Two evaluations that go on together. |
| `Grin/Library.lean` | The meaning of the translated list functions. |
| `Grin/Scope.lean` | The scope of an expression, and the facts of the simplifier about it. |
| `Grin/Equality.lean` | The meaning of the generated `==` functions. |
| `Grin/Invariant.lean` | `EnvOK`: the facts of the simplifier are true for a heap. |
| `Grin/EqualCode.lean` | One expression in two related states. |
| `Grin/Operations.lean` | The generated functions that change the facts: `forget`, `know`, and `evaluated`. |
| `Grin/BindResults.lean` | The generated `bindResults` adds true facts only. |
| `Grin/Fragment.lean` | `inFragment`: the test for the code that the theorem includes. |
| `Grin/FreeVariables.lean` | The generated functions that find the free variables. |
| `Grin/Correct.lean` | What a correct result is. The rules without parts: constants, stores, fetches, evaluations, and calls. |
| `Grin/BindRules.lean` | The rules for a bind that do not apply to the included code. |
| `Grin/SimplifyBind.lean` | The generated `bindSimplified`. |
| `Grin/SimplifyCase.lean` | The selection of an alternative, and the facts in an alternative. |
| `Grin/Simplify.lean` | The theorem about the generated `simplifyExpr`. |
| `Grin/EvalRule.lean` | The rule for `eval`, without the simplifier around it. |
| `Grin/Refinement.lean` | The correctness property. |
| `Grin/Containers/Sorted.lean` | Sorted lists: the meaning of the operations on sets and maps. |
| `Grin/Containers/Order.lean` | The generated `Ord` instances have a transitive order. |
| `Grin/Containers/Tree.lean` | The generated functions that join and balance trees of `Data.Set`. |
| `Grin/Containers/Stack.lean` | The stack of `fromList`. |
| `Grin/Containers/Set.lean` | The elements of the result of each operation on sets. |
| `Grin/Containers/MapTree.lean` | The trees of `Data.Map` are the trees of `Data.Set` with pairs. |
| `Grin/Containers/Map.lean` | The pairs of the result of each operation on maps. |
| `Grin/Containers/Facts.lean` | What `member` and `lookup` give after each operation. Proofs about passes use this file. |
| `Grin/WholeProgram.lean` | From function bodies to whole programs. This file has the last theorems. |

## The correctness property

`Refines P ρ e H P' ρ' e' H'` compares a source `e` with a target `e'`. Each one
has its program, its environment, and its heap. When the source is safe, then

1. the target is safe,
2. for each result of the source, the target has the same result,
3. for each result of the target, the source has the same result.

Two results are the same when a relation between the addresses connects them.
"The relation between the heaps" describes this relation.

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

`Refines` compares complete evaluations, so it does not say anything about the
intermediate states. It includes part 1, so it also excludes new runtime
errors. A safe evaluation ends or runs for ever, and `Refines.diverges` proves
that the source runs for ever if and only if the target does. The machine is
deterministic, so an expression has one behavior. The three parts thus say that
the source and the target have the same behavior.

The property has a premise: the source is safe. A target can have a result when
the source has a runtime error. The simplifier removes an unused constant, and
the constant could name an unbound variable. A program from the compiler has no
such errors, but this spike does not prove that.

### The relation between the heaps

The simplifier removes a store that the code does not use. It also shares nodes:
a second store of the same constructor with the same variables becomes a copy of
the first pointer. The target thus has fewer cells, and other addresses.

`HRel R H H'` says that the relation `R` connects the cells of the two heaps:

- Related cells have the same form, the same tag, and related fields.
- Two source nodes can have the same partner. This permits the shared nodes.
- A thunk has only one partner, in each direction. The same is true for a
  blackhole, an entered thunk, and an indirection. An update of one
  cell is thus an update of one other cell.
- A source cell without a partner is garbage for the target.

The final theorem says that such a relation exists between the final heaps, and
that it connects the result values. An observer cannot see the difference if it
does not compare addresses. This is the reason for the assumption
`PrimsRespect` below. `tests/Examples.lean` has an operation that compares two
pointers, and the simplifier changes its result.

## The theorems

| Theorem | Statement |
| --- | --- |
| `eval_rule_correct` | When the rule applies and the facts are true, the source and the result of the generated `simplifyExpr` go to the same value and the same heap. It holds for both evaluation modes and for each stack. |
| `bindResults_ok` | The facts that the generated `bindResults` adds are true. |
| `simplifyExpr_correct` | For code that passes `inFragment`, the generated `simplifyExpr` has a result. Its evaluation is related to the evaluation of the source. |
| `simplifyExpr_refines` | The same fact with `Refines`, for one expression in a program. |
| `simplifyProgram_correct` | The simplification of all function bodies that pass `bodyInFragment` at the same time keeps the behavior of each expression. |

### The code that the theorem includes

`inFragment` is a function to `Bool`. `tests/Coverage.lean` uses it to count the
functions of the fixtures. The class has these forms:

- constants, stores, fetches, primitive operations, and binds,
- `eval` with an update,
- calls of functions without an unfolding and without a box worker,
- `case`, with data alternatives, literal alternatives, and a default.

These forms are not in the class:

| Form | Reason |
| --- | --- |
| A call of a function with an unfolding | The simplifier puts the body of the function there. The proof needs a theorem about substitution, and a relation for a different number of calls. |
| `apply` | The machine does not have it. The rule for a known function changes it to a call. |
| A box worker, and a field of a box from a `case` | These rules change what a function returns, or where a call is. |
| A single-entry evaluation | When the thunk is known, the target calls its function directly. This is correct only if no other code evaluated the thunk before. Another pass proves this fact, and the machine does not know it. |
| A recursive store, `throw`, and the other forms | The machine does not have them. |

### Preconditions

1. `inFragment`, which includes these conditions:
   - Each binder is a new name.
   - A default alternative is the last one.
   - Each variable has a value.
   - The comparison of a literal with an alternative has a result (`comparable`).
     The comparison of two address literals reads the memory, and the model does
     not have this memory.
2. A limit for the size. The number of variables in scope and the weight of the
   expression are together less than 2^58. The generated sets and maps have size
   fields with 64 bits. A set with more than 2^60 elements can have an incorrect
   size field. `bodyInFragment` has this test.
3. `Tables`: the maps for unfoldings, box workers, and constructors are correct
   search trees. `GoodMap.fromList` proves this for each map that `Map.fromList`
   makes.
4. `EnvOK`: the facts in the `Env` are true. At the start of a program, only the
   facts about globals are necessary (`Initial` and `StaticsOK`).
5. `PrimsKeepNodes`: a primitive operation does not change a node.
6. `PrimsRespect`: the result of a primitive operation does not depend on an
   address.
7. `Closed`: no pointer leaves the heap at the start.
8. `Safe`: the source has no runtime error. This is a premise in `Refines`.

`tests/Examples.lean` proves 5 and 6 for the operations on integers. Thus the
assumptions do not make the theorem empty.

The interpreter takes the first alternative that matches. The simplifier looks
for a data alternative first, and then for a default. The two agree only if the
default is the last one. This is true for all fixtures, but the lint does not
check it.

`simplifyProgram_correct` uses the definition `simplifyBody`, which is written
by hand. It applies the generated `simplifyExpr` to each function body in the
class, and it does not change the other bodies. The Haskell function
`simplifyGrinProgram` also builds the `Env` and runs `Aihc.Grin.Anf`. These parts
are not in the theorem.

## The method

The proof does not compare steps of the machine. The evaluator `exec` has a
limit on the depth of calls and thunks. In this class, the source and the target
enter the same functions and the same thunks. Thus the same limit is sufficient
for both. `runs_iff` and `safe_iff` connect the evaluator with the machine, so
the theorems do not mention the evaluator.

The simplifier has facts about the source variables. All facts are about the
source heap. One more property, `Learns`, connects the simplified form of an
expression with its result. For example, a store that becomes a constant gives a
pointer at an equal node.

## How the proofs stay independent of the code form

A proof that opens a generated definition breaks when the form of the Haskell
code changes. Thus each generated function has one lemma that gives its
meaning, for example `isEvaluated_reason` and `selectAlternative_correct`. The other
proofs use only this lemma.

The library functions have the same method. For example, `foldr_eq` says that the
translated `foldr` is equal to `List.foldr` of Lean.

A generated function can fail, so its result has the type `Option`. A lemma thus
says also that the function has a result. A proof about a function first proves
each part, and then connects the parts with `bind_eq`.

## Trusted parts

The theorems do not use `sorry` or a new axiom. `tests/Axioms.lean` checks the
axioms of each main theorem. `FINDINGS.md` has the list of trusted parts
outside of Lean.
