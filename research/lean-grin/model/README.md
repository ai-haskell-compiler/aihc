# The GRIN machine

`Grin/Machine.lean` defines a small-step semantics for a part of GRIN. The
syntax comes from the generated file `whole/Fc/Aihc/Grin/Syntax.lean`, so the
model and the optimizer use the same types. `Grin/Run.lean` has an executable form.

`Grin/View.lean` connects the generated types with the types of Lean. The
function `items` gives the elements of a Haskell list. The function `nameOf`
gives the bytes of a `Text`, because two equal texts can have different arrays.

## State

A state is `⟨control, stack, heap⟩`.

| Part | Contents |
| --- | --- |
| Control | `run ρ e` evaluates an expression. `force a` evaluates a cell. `ret ws` gives values to the top frame. |
| Stack | `bind xs body ρ`, `update a`, and `single`. |
| Heap | A list of cells. An allocation adds a cell at the end, so addresses are deterministic. |

A cell is a node, a suspended thunk, an indirection, a blackhole, or an
entered thunk.

## Rules

The relation is `Step P s t`. `Steps` is its reflexive and transitive closure.
The reference is the Haskell interpreter `Aihc.Grin.Interpret`. The comments in
the file connect each group of rules with a function of the interpreter.

An evaluation of a thunk has these steps:

1. `force a` finds `susp f ws`. The cell becomes a blackhole, and the stack
   gets the frame `update a`.
2. The body of `f` runs and gives a pointer `b`.
3. The frame writes `ind b` into the cell.
4. `force a` follows the indirection to `b`, and gives `b`.

## Results of the investigation

- **Determinism.** `Step.deterministic` proves it. The proof is short, because
  addresses and primitive operations are functions.
- **Runtime errors.** A stuck state is a state with an error of the
  interpreter: an unbound variable, a wrong tag, a blackhole that is entered
  again, a wrong number of results, or a construct that the model does not
  have. `Safe` says that no such state comes.
- **Heap invariants.** `Heap.Later` in `proofs/Grin/Heap.lean` is the only
  invariant that the rule for `eval` needs. A node never changes. A thunk can
  change, but a cell never becomes a thunk again.
- **Observable behavior.** The model observes the result values and the final
  heap, and also if an evaluation ends. Steps, stack frames, addresses, and the
  order of reads are internal.

## Differences from the interpreter

| Interpreter | Model | Effect |
| --- | --- | --- |
| GRIN has 29 forms of expressions. The interpreter has the forms before the CPS conversion. | It has 8. The others are stuck. | The theorems make no claim about programs that use the others. |
| It has exceptions, threads, masks, and I/O. | It has none of these. | A thunk that raises an exception is outside the model. |
| A primitive operation can call a function and can change arrays. | `prim` is an unknown function on values and the heap. | The theorems need the assumption `PrimsKeepNodes`. |
| `GrinUpdate` can write to each cell. | It is stuck. | With this construct, a node could change, and the rule would be wrong. |
| An unbound variable can name a global. | It is stuck. | The model has fewer correct programs. |
| A thunk of a function with an unlifted result is an error. | The model does not look at the result layout. | The model has more correct programs. |
| A bind without binders can forward an abstract result. | The bind needs zero results. | The model has fewer correct programs. |
| An operation can compare two pointers. | `prim` can also do this. | The theorems need the assumption `PrimsRespect`. |
| Values have a runtime layout. | Values have no layout. | The model does not show the reason for the test `isLiftedRuntimeRep`. |

## The comparison with the interpreter

`tests/Whole/Runs.lean` has closed programs with the text that the Haskell
interpreter prints for them. Lean runs `Grin.run` on each program and compares
the text. A program with a runtime error must be stuck.

The programs come from the functions of the fixtures, with arguments, and from
a random generator. The generator covers all 8 forms, both evaluation modes,
shared thunks, and errors. It does not make recursive programs, and it does not
make programs that show the known differences in the table above. Four explicit
programs cover single-entry thunks that are evaluated two times, a blackhole
that is entered again, and the order of the alternatives.

## Examples

`tests/Examples.lean` has executions with their states. They show an
evaluation of a node, a thunk, a chain of indirections, and stuck states.
