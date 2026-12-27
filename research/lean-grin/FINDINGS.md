# Findings

## Summary

AIHC can translate a real optimization to Lean, and Lean can prove properties
of the translated code.

- The translator reads the System FC of the whole program. It translates the
  present `simplifyExpr`, and all library code that it uses. The Haskell code did
  not change for this study.
- The generated code has 101 types and 481 values. Lean accepts it without a
  manual change.
- The code of `containers`, `text`, and `base` thus comes from its Haskell source.
  Only 287 lines for primitive operations and arrays are by hand.
- The generated and the Haskell functions gave the same result for 332 inputs.
- Lean proves that `simplifyExpr` is correct for code with binds, `case`,
  stores, evaluations, and direct calls. The proof has no `sorry` and uses only
  the three standard axioms of Lean.
- The theorem includes 41 of the 86 function bodies in the fixtures. It includes
  only 6 of the 32 bodies that the simplifier changes. Inlined calls and `apply`
  are the largest missing parts.
- The machine gives the same result as the Haskell interpreter for 219 programs.
- The study found two unwritten preconditions of the simplifier. When one of
  them is false, the simplifier gives a wrong program.

The work had three milestones. The first one proved straight-line code. The
second one added `case` and stores, the comparison with the interpreter, and the
report of the included functions. The third one moved the proofs to the
translation of the whole program.

AIHC had no Haskell-to-Lean translator before. This study wrote two. The first
one reads the surface syntax, and experiments 2 to 7 used it. The second one
reads System FC, and experiments 9 and 10 describe it. The proofs now use only the
second one. It is a part of the trusted base.

## Experiment 1: the optimization

AIHC has no pass with the name "peephole". The simplifier has this function, so
the study uses it. The first rule replaces `eval v` with `v` when `v` points at
a value. `source/OPTIMIZATION.md` has the rule, an example, and the corner cases.

### Preconditions that the code does not state

**New names.** Each binder must have a new name. This program uses the name `x` two times:

```text
source                      result of the simplifier

q <- store (CBox x)         constant y
x <- constant y
fetch (CBox) q
```

The source gives the first `x`. The result gives `y`. The Haskell function gives
this result, and `tests/driver/programs/reused-binder.yaml` has the program.

The cause is in `forget`. It removes the known node of a new binder. It keeps a
known node that has the binder in a field. The same function does this check
for `envPointers`, and `Aihc.Grin.Anf` has a similar check.

We found no way from Haskell source to this defect. `Aihc.Grin.Lower` gives a
new number to each binder. But the lint does not check the rule, so a later pass
could break it. The proof needs the precondition `Fresh` at this place.

**The order of alternatives.** The interpreter takes the first alternative that
matches. `selectAlternative` looks for a data alternative first, and then for a
default alternative. The two differ when a default alternative stands before a
data alternative. The fixtures have no such code, and the lint does not check
it. `tests/Examples.lean` has an example.

## Experiment 2: the translation

This experiment is about the first translator. The proofs do not use it any more.

The translator starts after the type checker of AIHC. Names are resolved, and
each binder has a type.

| Haskell feature | Translation |
| --- | --- |
| Data type | Inductive type, with the names of the source |
| Record | Structure. The type checker changes a record update to a `case`, and the translator finds it again. |
| Pattern match with guards | `match` and `if`. A guard that fails goes to a local function `next1`. |
| Structural recursion | A normal Lean function. Recursion through a list needs a termination argument in the table `terminationHint`. |
| General recursion | A function in the `Option` monad, with `partial_fixpoint`. `none` means that the function does not end. |
| Local function | A top-level function. The captured variables become parameters. |
| Library function | A translation of its source in `aihc-base` |
| Method of `Foldable`, `Traversable`, or `Bifunctor` | The method of the instance for lists or pairs, or the default method |
| `Map` and `Set` | `Std.TreeMap` and `Std.TreeSet`, through `runtime/Hs.lean` |
| Derived `Eq` | A generated function. Lean could derive it, but then a proof cannot open it. |
| Type class with an instance | `BEq` and `Ord` only |

### Recursion was the most difficult feature

`simplifyExpr` calls itself on expressions that it makes. No argument becomes
smaller, so Lean does not accept it as a total function. `partial_fixpoint`
solves this. Lean gives an equation for the function, and a proof can use it.
The cost is that each result has the type `Option`. The theorem
`simplifyExpr_correct` proves that the function ends for the included code.

### The libraries

At first, a person wrote all library functions in `runtime/Hs.lean`. Now this
file has 85 lines, and it had 218. The table shows where each part comes from.

| Part | Origin |
| --- | --- |
| `map`, `foldr`, `foldl'`, `foldMap`, `traverse`, `all`, `any`, `find`, `zip`, and similar functions | Translated from `aihc-base` |
| `Map` and `Set` | By hand: one line for each function, on the trees of the Lean library |
| `show` for `Int`, and `pack` | By hand |
| The order on pairs, `Text`, and `ByteString` | By hand |
| `stronglyConnComp` | An opaque name. The proofs are true for each function of its type. |

The termination rules in `runtime/Hs/Termination.lean` are theorems, so they are
not trusted. The code of `stronglyConnComp` in `runtime/Hs/Graph.lean` runs only
in the tests.

The translated functions have small internal functions, such as a loop with an
accumulator for `length`. `proofs/Grin/Library.lean` proves one time that they are
equal to the list functions of Lean. The other proofs did not change much.

The next candidate is `Data.Map` and `Data.Set` of `containers`. Their source has
these parts that the translator does not support:

- `ptrEq`, which compares two addresses,
- branches with `error` in the functions that balance a tree,
- a builder for `fromList`, with a stack of trees.

The proofs then also need the invariant of the search trees. This removes about
30 more lines from the trusted base.

### Features without support

The translator stops with an error for these features. It never writes a part of
a file.

- Partial functions, `error`, incomplete matches, and `IO`
- Type classes that the tables in `Lean/Names.hs` do not have
- GADTs, type families, and existential types
- Functions that are used at two instances of `Num`, `Foldable`, `Traversable`,
  `Applicative`, or `Bifunctor`. The translator uses `Int`, `List`, `List`,
  `Option`, and pairs for them. Lean rejects a use at a different type.
- View patterns, `mapM_`, and monads other than `Maybe`

### What can differ from Haskell

- `Int` has no overflow in Lean. The simplifier adds and compares small numbers.
- Lean evaluates all arguments. If the Lean function gives `some r`, then the
  Haskell function also gives `r`, because lazy evaluation does less work. The
  converse is not certain.
- A set can keep a different element when two variables have the same name but
  different representations.

### The trust boundary

A translated file that Lean accepts is not a proof that it agrees with Haskell.
The theorems are true for the compiler only if these parts are correct:

1. The parser, the resolver, and the type checker of AIHC.
2. The desugaring to System FC, and the translator `aihc-fc-lean` with its
   reductions.
3. `runtime/Primop.lean` and `runtime/External`, as a description of the primitive
   operations and of arrays.
4. The machine in `model/`, as a description of GRIN.
5. The compiler that builds AIHC, and the kernel of Lean.

A proof of part 2 needs a formal semantics of the Haskell subset in Lean. It
then needs a proof that each translation rule keeps this semantics, or a
certificate for each translated function. This is much more work than the study.
Until then, tests on equal inputs are the best evidence.

## Experiment 3: the semantics

The machine has 8 of the 29 forms of expressions, 5 kinds of cells, and 18
rules. It took 230 lines. It was easy to write, because the Haskell interpreter
already is an abstract machine with a heap, a stack, and blackholes. The second
milestone did not change the machine.

These points needed a decision, because GRIN has no written semantics:

- **The result of an `eval` on an indirection.** It is the target. This makes
  the condition of the rule necessary.
- **`GrinUpdate`.** The interpreter can write to each cell. The simplifier
  assumes that a node never changes. The model has no rule for `GrinUpdate`.
- **Equal binders in one bind.** The interpreter uses the last one.
- **A lifted representation.** The rule tests it. The model has no layouts, so
  the proof does not show why the test is necessary.

`model/README.md` has the full list of differences.

### Agreement with the interpreter

`tests/Whole/Runs.lean` has 219 programs, and the text that the Haskell
interpreter prints for each result. The machine gives the same text for all of
them. A larger set with 300 random programs also had no difference.

We put four defects into the machine. The comparison finds all four:

| Defect | Programs that differ |
| --- | --- |
| `eval` stops at an indirection | 101 |
| A `case` does not bind its binder | 37 |
| The result of a single-entry thunk can be a thunk | 1 |
| A single-entry thunk stays a thunk | 1, an explicit program |

The last two rows show that the random programs seldom have an error of a
single-entry thunk. This is a test, and not a proof of agreement.

## Experiment 4: the correctness property

`Refines` says: when the source has no runtime error, then the target has none,
and the two have the same results. Two results are the same when a relation
between the addresses connects the values and the heaps. A theorem from this is that
the two run for ever in the same cases. `proofs/README.md` compares this property
with equal results, traces, and simulations.

A forward simulation alone is not sufficient. The target has fewer steps, so a
simulation could hide a target that stops. The backward direction was cheap,
because the machine is deterministic.

The first milestone had equal heaps in this property. This is not possible with
stores, because the simplifier removes cells and shares equal nodes. The relation
permits two source nodes with one target node, and source cells without a target.
A cell that can change must have one partner only.

The cost of the relation is one new assumption, `PrimsRespect`: the result of a
primitive operation does not depend on an address. A comparison of pointers, such
as `reallyUnsafePtrEquality#`, does not have this property. The simplifier can
change the result of such an operation.

## Experiment 5: the proofs

| Theorem | Subject |
| --- | --- |
| `eval_rule_correct` | The rule, in the generated code |
| `bindResults_ok` | The facts that the simplifier adds are true |
| `simplifyExpr_correct` | The generated `simplifyExpr` on code that passes `inFragment` |
| `simplifyProgram_correct` | All function bodies that pass `bodyInFragment`, at the same time |

The model and the proofs had 2500 lines after the first milestone, and 4600 lines
after the second one. Now they have 6100 lines, and 2600 more lines about `Map`
and `Set`. The rule for `eval` itself needs about 100 lines.

The proofs of the first milestone compared the steps of the machine. This did not
work well with two heaps, so the second milestone uses an evaluator with a limit
on the depth of calls. The source and the target need the same limit, because in
this class they enter the same functions and thunks. The machine is still the
definition: `runs_iff` and `safe_iff` prove that the evaluator agrees with it.

### How much code the theorem includes

`tests/Coverage.lean` counts the fixtures, and the build prints this report:

| Group | Function bodies |
| --- | --- |
| All | 86 |
| Included | 41 |
| Changed by the simplifier | 32 |
| Changed and included | 6 |

The other 45 bodies have these forms. One body can have more than one form.

| Form | Bodies |
| --- | --- |
| An inlined call | 19 |
| `apply` | 15 |
| A call with a box worker | 4 |
| `throw` | 3 |
| A recursive store | 2 |
| A binder that is not new | 2, from the program with the reused name |
| A single-entry evaluation | 1 |

The first number looks good, but the last number of the first table is more
important. Most fixtures are tests of inlined calls and known applications, and
the theorem does not include these rules. The fixtures are small programs for the
tests, so the numbers do not describe the code of real packages.

### What is not proved

| Part | What it needs |
| --- | --- |
| Inlined calls and known applications | A proof that a substitution is correct. The target then enters fewer functions, so the equal limit of the evaluator is not sufficient. |
| Box workers, and calls that move into a `case` | A relation between two programs |
| Single-entry evaluation of a known thunk | The fact that no other code evaluates the thunk. The simplifier replaces the evaluation with a direct call. This is wrong if the thunk already has a value, because the target runs the function again. The analysis `Aihc.Grin.PointsTo` gives the fact, and the machine does not have it. |
| Recursive stores, `apply`, and `throw` | New rules in the machine |
| Termination of `simplifyExpr` for all code | A measure. The Haskell code has none. |

## Experiment 6: tests

Tests are not proofs. They look for defects in the trusted parts.

- `tests/Examples.lean` runs the machine and the rule: nodes, thunks, chains of
  indirections, blackholes, bad addresses, false facts, and shared nodes.
- `tests/Whole` has the results of the Haskell functions. It has 86 function
  bodies, 86 unfoldings, and 160 random expressions. The simplifier changes 125
  of the 246 expressions.
- `tests/Whole/Runs.lean` compares the machine with the interpreter, as
  Experiment 3 shows.
- `step?_iff` proves that the executable machine is the relation of the proofs.

We also put defects into the generated code to see which check finds them. The
table is from the present translation:

| Defect | Proofs | Fixture inputs | Random inputs |
| --- | --- | --- | --- |
| A thunk counts as a value | fail | fail | pass |
| The rule ignores its condition | fail | fail | fail |
| `forget` keeps known nodes | fail | **pass** | fail |
| Wrong free variables of a bind | fail | fail | fail |
| A known `case` takes the default alternative, when there is one | fail | **pass** | **pass** |
| A known `case` never takes the data alternative | fail | fail | pass |
| Two nodes with different constructors share a cell | fail | **pass** | **pass** |
| An evaluation without a use disappears | fail | fail | fail |
| The library function `any` uses `&&` in place of `||` | fail | fail | fail |
| A proof uses `sorry` | the axiom check fails | pass | pass |

Two results are important:

- The fixtures do not find the defect in `forget`. The proofs find it.
- Only the proofs find the defects in the shared nodes and in the known `case`.
  The fixtures and the random expressions do not show them.

In the first milestone, the proofs did not find the defect in the `case` rule,
because the theorem did not include `case`. Now they find it.

The inputs compare Lean with Haskell. They find a defect of the translation. If
the Haskell code itself has the defect, then the two agree, and only the proofs
can find it.

## Experiment 7: drift

The workflow is: change Haskell, translate, and run `lean.sh`. We used the first
translator, and changed a copy of the Haskell source in three ways:

| Change | Result |
| --- | --- |
| A thunk counts as a value | The translation passes. The proofs fail. |
| The parameters of `isEvaluated` in a different order | The translation passes. The two lemmas about `isEvaluated` fail. The correction is mechanical. |
| A refactoring of the guards and of `isEvaluated` | The translator had no rule for one pattern, so it stopped. After a new rule, one lemma failed. After a more general proof of this lemma, all proofs pass for both versions. |

Conclusions:

- The repository does not have the generated files, so they cannot be old. Each
  run of `check.sh` writes them again.
- A defect in the code that the theorem includes stops a proof. A defect in the
  other code passes. A reader must thus know what the theorem includes.
- The proofs were too close to the form of the code at first. Now each generated
  function has one lemma that gives its meaning.
- Coverage can become smaller without an error. For example, a new `apply` in
  most functions moves them out of the class. The report of `tests/Coverage.lean`
  shows this. It does not fail, so a person must read it.

We repeated the experiment after the second milestone, with the same results.

### A CI job

`scripts/check.sh` has the steps:

1. Build the compiler of the checkout and `aihc-fc-lean`, and use the build cache.
2. Translate the present Haskell code.
3. Run the Haskell simplifier and the Haskell interpreter on the test inputs.
4. Run Lean on all files. This includes the axiom check.

Automatic: steps 1 to 4. Manual and trusted: the settings of the translator,
`runtime/Primop.lean`, `runtime/External`, and the model. A change of the interpreter must also change
the model. Step 4 compares the results of step 3 with Lean. This comparison finds
many differences, but not all.

Do not make the job a required check at first. A correct change of the
simplifier can break a proof, and few contributors know Lean.

## Experiment 8: alternatives

| Alternative | Advantage | Disadvantage for AIHC |
| --- | --- | --- |
| Write the optimization in Lean | No translator to trust | Two languages in the compiler, and AIHC cannot build itself |
| Write a Lean specification by hand | Clean definitions | It does not say anything about the Haskell code, and drift is silent |
| Translation validation: a checker compares the input and the output of each run | It does not depend on the form of the optimizer, and it finds defects in real builds | It needs a checker that accepts all correct rewrites. It costs compile time. |
| A verified compiler such as CompCert | The strongest result | The compiler must be in the language of the prover |
| Agda, with `agda2hs` or a translator | Similar logic | Less automation and fewer libraries for this type of proof |
| HS-TO-LEAN (a thesis at Chapman University, 2025) | An existing Haskell-to-Lean translator | It uses the parser of GHC and accepts total functions only. `simplifyExpr` is not such a function. |
| hs-to-coq | The largest existing work of this type | It uses GHC and a different prover |

The translation gives AIHC a real advantage. The front end already gives names
and types, so the translator is small. The proofs found a precondition of the
present code. A specification by hand can miss it, because its author can write
`forget` correctly without a look at the Haskell code.

Translation validation is a good second method for the large rules, such as box
workers. The two methods can use the same machine.

## Experiment 9: the whole program

The first translator reads the surface syntax. It has tables for `Map`, `Set`,
and `Text`, and `runtime/Hs.lean` has these types by hand. This experiment asks if
AIHC can translate the library code also.

With `--lto --keep-core`, the compiler writes the System FC of each module before
it optimizes the program. `aihc-fc-lean` reads these files and merges them into
one program. System FC has only 13 forms of expressions, and no classes, guards,
or records.

### Results

| Measure | Number |
| --- | --- |
| Values that the simplifier reaches | 1209 |
| Values after the reductions | 481 |
| Types after the reductions | 101 |
| Primitive operations after the reductions | 62 |
| Lines of Lean | 10674 |
| Recursive functions that Lean can unfold in a proof | 107 of 107 |
| Time of the translation / of the check by Lean | 0.7 / 10 seconds |
| Lines by hand in `runtime/Primop.lean` and `runtime/External` | 287 |

Lean accepts the output without a manual change. All 332 inputs give the same
result as in Haskell, on the first run. The balanced trees of `containers` and
the byte arrays of `text` are thus the real code. The functions by hand are
`memcmp`, `listArray`, and `accumArray`.

### Method

- A type `a → b` is `A → Option B` in Lean. `none` is an error or an endless loop.
- A named function takes all its arguments in one step. A function that cannot
  fail has no `Option`.
- A `let` that the program does not always evaluate is a lazy value.
- A machine integer has 64 bits and wraps. The first translator uses numbers
  without a limit, so this version is nearer to Haskell.
- The translator first makes the program smaller. It selects the methods of known
  instances, and it removes error messages. These reductions are trusted.
- The translator makes copies of library functions for recursive calls in arguments.

### Arrays

`stronglyConnComp` of `Data.Graph` uses arrays of objects. An array that does not
change is a list in Lean. The program changes such an array only in `listArray`
and `accumArray`, inside `runST`. Thus, `runtime/External/GHC/Internal/Arr.lean` has these
two functions with lists. The visited vertices of the depth-first search are bits
in a byte array, and that code is the real code.

A general mutable array of objects needs a memory with values of any type. In
Lean, that memory is one type level higher than the values, so the type of `ST`
does not fit. A program that uses such arrays needs a different model.
`Primop.lean` does not define `newArray#`, so Lean rejects such a program.

### What can differ from Haskell

- Lean evaluates the arguments of unknown functions and the fields of constructors
  early. Haskell does not. Lean can then give an error or a loop where Haskell
  gives a value. By design, a value that Lean gives is the value of Haskell.
- No test input shows such a difference.
- `reallyUnsafePtrEquality#` has an unknown result in Lean. The proofs know one
  fact only: if the result is 1, then the two values are equal. The type of the
  operation in `runtime/Primop.lean` contains this fact, so it is not an axiom.
  It is a trusted assumption about the runtime system.

### Recursive functions

A proof needs a theorem that unfolds a recursive function. Lean can make this
theorem if `partial_fixpoint` accepts the function. Lean must then see that each
recursive call keeps the order of partial results. At first, it accepted only 81
of the 103 recursive functions, and `simplifyExpr` was not one of them. There
were three causes. The translator now removes each one:

| Cause | Example | Change in the translator |
| --- | --- | --- |
| The recursive call is in a function argument | `foldr (\alternative ...)` in `doesNotReturn` | A copy of `foldr` contains the argument |
| The recursive call is in a dictionary | `Eq [GrinRep]` in `Eq GrinRep` | A copy of the list `==` contains the dictionary |
| The recursive call is in an action of `ST` | `Text.pack`, and the search of `Data.Graph` | The function takes the state as a parameter |

Lean now accepts all 107 recursive functions. No function is `partial`.

`Whole/Specialize.hs` makes the copies. It uses these rules:

- It changes a call only if an argument contains a recursive call of the caller. Other
  calls continue to use the library function.
- A small function that is not recursive needs no copy. Its body replaces the call.
- The free variables of the argument are parameters of the copy.
- Two calls with equal arguments use one copy.

The program needs only 8 copies. These are `foldr` (3 times), the loop of `foldl'`
(2 times), `map`, and the list `==` (2 times). The name gives the caller and the
function, for example `simplifyExpr.map`.

The pass is trusted. The proofs are about the copies themselves, so an incorrect
copy in the included code stops a proof.

A copy of `foldr` can give a value where the library function gives `none`. The
library function evaluates the result for the other elements first. The
copy evaluates it only when the known function uses it, as Haskell does.

### The tests

We put ten defects into the generated library and simplifier code:

| Defect | Test |
| --- | --- |
| `Map.lookup` goes to the wrong subtree | 16 cases fail |
| A thunk counts as a value | 6 cases fail |
| `accumArray` ignores the updates | 5 cases fail |
| `listArray` reverses the elements | 5 cases fail |
| The copy of `map` in `simplifyExpr` stops after the first element | 50 cases fail |
| The copy of `foldr` in `doesNotReturn` gives `True` for `False` | 11 cases fail |
| The copy of the `foldl'` loop in `fieldTails` gives no result | 11 cases fail |
| The copy of `foldr` in `freeExprVars` stops after the first element | **all cases pass** |
| `xor#` is `or#` | **all cases pass** |
| `Set.delete` does not remove the element | **all cases pass** |

The simplifier calls `Set.delete` in one rule only, and no input shows its result.
The program uses `xor#` only to write `False` to an array of bits, and
`Data.Graph` never does this. No input shows the free variables that
`freeExprVars` finds in a second alternative. Thus the tests do not replace a proof of the library operations.

### The proofs about maps and sets

`proofs/Grin/Containers/` has theorems about the generated code of `Data.Map` and
`Data.Set`. The proofs of all passes can use them. `Facts.lean` has the results:

- An insertion, a deletion, a union, a difference, an intersection, a filter, and
  `fromList` have a result. The result is a valid tree, and its keys are sorted.
- For each of these operations, a theorem says what `member` or `lookup` then gives.
- `disjoint`, `foldr`, `foldrWithKey`, `toAscList`, and `findWithDefault` have the
  result that their names suggest.

The theorems need an order that is transitive. `Order.lean` proves this for the
generated `Ord` instances of `Int`, `Text`, pairs, `FunctionName`, and `GrinVar`.

The proofs showed these facts:

- **The balance is a part of the correctness.** `balanceL` removes elements from
  some trees that are not in balance, and it stops with an error for others. The
  theorems thus prove that each operation keeps the balance.
- **The sizes must be correct.** `difference` and `union` compare size fields to
  find their answer. A size field has 64 bits. The theorems have a condition: a
  tree has less than 2^60 elements. A proof about a pass must show this condition.
- **One proof is sufficient for the two modules.** The code that joins trees is the
  same in `Data.Map` and `Data.Set`. `MapTree.lean` proves this, and the theorems
  about sets then apply to maps. `MapTree.lean` has 230 lines.

We put four defects into the generated code of the two modules. The tests find
one of them. Lean rejects the proofs for each one:

| Defect | Tests | Proofs |
| --- | --- | --- |
| `Set.delete` does not remove the element | all cases pass | Lean rejects them |
| The limit for the balance of `Set` is 4 and not 3 | all cases pass | Lean rejects them |
| A rotation in `Map.balanceR` uses a wrong subtree | all cases pass | Lean rejects them |
| `Map.lookup` goes to the wrong subtree | 16 cases fail | Lean rejects them |

The proofs have about 2600 lines, and the modules have 90 generated functions. Lean
checks the proofs in approximately 30 seconds. A new version of `containers` can change the code, and
then the proofs about the changed functions can need a repair.

### Conclusion

The method works. It is
not specific to the simplifier, and it removes the tables and the library code by hand. The cost is Lean code that is longer and less
similar to the Haskell source. The proofs must use lemmas that hide this code.

## Experiment 10: the proofs on the whole program

All theorems of Experiment 5 are now about the translation of the whole program.
The first translator, `runtime/Hs.lean`, and the maps of the Lean library have no
part in them. The method of the proofs did not change: the machine, the evaluator,
and the relation between the heaps are the same.

### What the new code needs

The theorems have three new preconditions. The first translation hid them:

| Precondition | Reason |
| --- | --- |
| The size of a function body is less than 2^58. | A set or a map has a size field with 64 bits. |
| The comparison of a literal with an alternative has a result. | The `==` of address literals reads the memory. |
| The maps for unfoldings, box workers, and constructors are correct search trees. | `Map.lookup` gives a wrong result for other trees. |

A real program satisfies the first and the third one. `GoodMap.fromList` proves
the third one for the maps that `Map.fromList` makes. The second one excludes a
`case` on an address literal. The fixtures have no such code, so the theorem
includes the same 41 bodies as before.

The generated functions have the result type `Option`. The theorems prove that
`simplifyExpr` and each function that it calls have a result for the included
code.

### The cost

- The proofs about the simplifier have 5700 lines, and they had 4300 lines before.
- The lemma for each generated function changed. The theorems about programs
  changed only in their preconditions.
- Lean checks the generated code, the proofs, and the tests in 70 seconds.

### Drift between two steps

Other work changed the compiler between two steps of this study. The changes
broke five things in this directory:

| Change in the compiler | Effect | Correction |
| --- | --- | --- |
| `GrinProgram` has a new field | The program and the test driver did not compile | One line in each |
| A new format of `core.fc` | The released `aihc` writes a file that the checkout cannot read | `whole.sh` builds the compiler of the checkout, and uses it |
| The linker runs the inliner at `-O0` | Functions such as `functionUnfolding` were not in the merged program | The translator reads the files of the modules. The compiler writes them before all passes. |
| `-O0` gives derived instances that use tables | The generated `==` had a different form | `whole.sh` uses `-O1`, because an optimized compiler does not have these tables |
| Modules moved from `aihc-base` to `aihc-internal` | Library names changed. The first translator stopped. | New names in the proofs |

The bodies of the generated functions of `containers` did not change. Thus the
proofs about them needed new names only. The input is now independent of the optimizer, so changes of the
optimizer do not change the Lean code.

## Answers

### Translation

- *Can AIHC translate real compiler code to Lean?* Yes, for pure code with data
  types, pattern matches, maps, and recursion.
- *How much manual work is necessary?* None in the output. The settings file has
  the names of the functions to translate.
- *Which features give problems?* General recursion, recursion through library
  functions, guards that go to a later alternative, and inferred class
  constraints of local functions.

### Semantics

- *How difficult was the machine?* It was the easiest part, because the
  interpreter was a good reference.
- *How much GRIN was necessary?* 8 of 29 expressions. The rule for `eval` needs
  only `eval`, constants, and the heap.
- *Were there ambiguities?* Yes: updates of nodes, equal binders, and the
  reason for the lifted test. No document gives the rule for new binders.

### Proofs

- *What did we prove?* The generated simplifier keeps the results and the
  termination of the included code. The heaps agree up to the addresses.
- *How difficult was it?* Moderate for straight-line code, and difficult for
  stores. The relation between the heaps changed most proofs.
- *Which properties were difficult?* The shared nodes. The facts of the simplifier
  are about the source, but a shared pointer is a different address there. The
  free-variable sets were also difficult.
- *Can other proofs use this?* Yes. The machine, the evaluator, the heap relation,
  and `WholeProgram.lean` do not depend on the simplifier.

### Maintenance

- *Is the regeneration reliable?* Yes. Two runs gave the same files.
- *How fragile are the proofs?* A small refactoring broke one lemma in eleven
  proof files. A larger change will break more.
- *How do we prevent drift?* With the CI job above.

### Architecture

- *Is this possible for a long time?* Yes, for passes that are pure and have a
  local reason. It is too early to say this for passes over full programs.
- *One semantics for all optimizations?* Yes. The machine is small, and the
  theorems about binds and programs need one definition. Add a rule only when a
  proof needs it. Do not write one semantics for each optimization.
- *What does CI look like?* See "A CI job".

## Recommendation

The method works for local rules, and it found real preconditions. But the
theorem includes only 6 of the 32 bodies that the simplifier changes. The value
for the compiler thus depends on the next milestone.

**Now, without more proofs.** Add two checks to the GRIN lint, or correct the
simplifier: each binder is a new name, and a default alternative is the last one.
These checks are cheap, and they also protect the other passes.

**Next milestone: calls.**

1. Add `apply` to the machine and to the comparison with the interpreter.
2. Prove that a substitution of the parameters is correct.
3. Permit that the target enters fewer functions than the source.
4. Add the inlined calls and the known applications to the class.

By the report, no more than 34 more bodies then come into the class. Some of them
also have another form that stays outside.

**The translation of the whole program.** The proofs use the new code now. One
step remains: remove the first translator and `runtime/Hs.lean`.

**Estimate.** The second milestone made the proofs about 2000 lines longer, and
it changed most files. The next milestone has a similar size, because it also
changes the base of the proofs. This is not certain.

**Largest risks**

1. An inlined call removes an entry of a function. The proof method uses the same
   limit for the source and the target, so step 3 changes its base.
2. The translator is trusted, and each new pass needs new features in it.
3. The simplifier changes often. If each change needs a proof engineer, the
   proofs will stop the work on the compiler.

**Stop the project** if the next milestone does not include more than half of
the changed bodies. Also stop if more than one in three changes of the simplifier
needs a new proof idea. Translation validation is then the better method for the
large rules. It can use the same machine and the same relation.

## Open questions

- Must GRIN have unique binders in all passes? The lint does not say it.
- Must a default alternative be the last one? The lint does not say it.
- Can `simplifyExpr` get a measure that shows its termination?
- Is a node with a mutable field possible? Then `PrimsKeepNodes` is false.
- Which guarantee does GRIN give for an operation that compares pointers?
