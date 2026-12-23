# The selected optimization

## Location

AIHC has no pass with the name "peephole". The pass that does this work is the
GRIN simplifier:

- `bin/aihc/compiler/grin/src/Aihc/Grin/Simplify.hs`
- Function: `simplifyExpr`, with `bindResults` and `isEvaluated`
- Input: `Env` and `GrinExpr`
- Output: a new `GrinExpr` and the set of its free variables

The simplifier walks an expression from top to bottom. The `Env` has the facts
that the binds before this point gave. Each rule looks at one expression and at
the facts about its operands. This is the behavior of a peephole optimization.

## The rule

This spike starts with one rule, the evaluation of a known value:

```haskell
GrinEval _ runtimeRep value
  | isEvaluated env value,
    isLiftedRuntimeRep runtimeRep ->
      (GrinConstant [value], freeValueVars value)
```

`GrinEval` evaluates a pointer until the pointer points at a node in weak-head
normal form (WHNF). If the pointer already points at such a node, then the
result is the pointer. The rule thus replaces the evaluation with the value.

### Example

The fixture `grin-simplify/eval-known-value.yaml` has this code:

```text
before                                          after

e :: BoxedRep Lifted <-                         e :: BoxedRep Lifted <-
  eval @(BoxedRep Lifted) t                       eval @(BoxedRep Lifted) t
again :: BoxedRep Lifted <-                     store (CTriple first l e)
  eval @(BoxedRep Lifted) e
store (CTriple first l again)
```

The first `eval` gives a value in WHNF. `bindResults` adds `e` to
`envEvaluated`. The rule then changes the second `eval` to `constant e`. A
later pass, `Aihc.Grin.Anf`, removes the copy.

## GRIN constructs and heap operations

| Construct | Its part in the rule |
| --- | --- |
| `GrinEval` | The source expression. It reads cells, and it can enter a thunk and update it. |
| `GrinConstant` | The target expression. It does not use the heap. |
| `GrinStore` | It makes a cell with a known node. |
| `GrinBind` | It connects a result with a variable. `bindResults` adds the facts. |
| `GrinFetch` | It shows the tag of a node, so it also adds a fact. |
| `GrinCase` | It adds a fact about the scrutinee in each alternative. |

## Conditions

The rule needs one of these facts:

1. `envKnown` has the node of the variable, and the node is not a thunk.
2. `envStatics` has the node of the global, and the node is not a thunk.
3. `envEvaluated` has the variable. An earlier `eval` or a case gave it.

The runtime representation must be lifted. The comment in the source gives the
reason: an evaluation for an unlifted result also changes the layout of the
pointer.

## Why the rule keeps the semantics

- A cell with a constructor or a closure never changes. Only a thunk gets an
  update.
- The evaluation of a pointer at such a cell gives the same pointer. It does
  not change the heap.
- The code generator and the interpreter use the same heap protocol, so the
  fact stays true until the scope of the variable ends.

## Corner cases

| Case | Behavior |
| --- | --- |
| The variable points at an indirection. | The rule would be wrong. `eval` gives the target of the indirection, and `constant` gives the pointer at the indirection. The facts must exclude this case. |
| The variable points at a thunk. | The rule does not apply. `isValueNode` is false. |
| The value is a literal. | The rule does not apply, although `eval` of a literal gives the literal. |
| The runtime representation is not lifted. | The rule does not apply. |
| A bind uses the name of a variable that a known node has in a field. | `forget` removes the facts about the variable, but not the nodes with the variable in a field. The facts are then wrong, and the result is a different program. GRIN must thus have a new name for each binder. See `FINDINGS.md`. |
| An evaluation updates a thunk with a known node. | `envKnown` keeps the thunk node, but the cell now has an indirection. The rule for `eval` ignores thunk nodes, so it stays correct. |

`tests/Examples.lean` has a test for each of the first five cases.

## The connected functions

The translation includes all functions that `simplifyExpr` uses, and not only
the rule. The pass has these other rules: known calls, known applications,
known cases, box workers, store groups, shared nodes, and the removal of unused
stores and constants. The proofs include the known cases, the shared nodes, and
the removals. `proofs/README.md` gives the full class.
