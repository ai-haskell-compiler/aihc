# Findings

## Summary

AIHC can translate a real optimization to Lean, and Lean can prove properties
of the translated code.

- The translator reads the present `simplifyExpr`, and all functions and types
  that it uses. The Haskell code did not change for this study.
- The generated code has 24 types and 51 functions, without the equality tests.
  Lean accepts it without a manual change.
- The generated and the Haskell functions gave the same result for 332 inputs.
- Lean proves that `simplifyExpr` is correct for straight-line code. The proof
  has no `sorry` and uses only the three standard axioms of Lean.
- The study found one unwritten precondition of the simplifier. When it is
  false, the simplifier gives a wrong program.

AIHC had no Haskell-to-Lean translator before. This study wrote one, with about
1800 lines of Haskell. It includes only the Haskell features that the simplifier
uses. It is a part of the trusted base.

## Experiment 1: the optimization

AIHC has no pass with the name "peephole". The simplifier has this function, so
the study uses it. The first rule replaces `eval v` with `v` when `v` points at
a value. `source/OPTIMIZATION.md` has the rule, an example, and the corner cases.

### A precondition that the code does not state

Each binder must have a new name. This program uses the name `x` two times:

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

## Experiment 2: the translation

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
| `Map` and `Set` | `Std.TreeMap` and `Std.TreeSet`, through `runtime/Hs.lean` |
| Derived `Eq` | A generated function. Lean could derive it, but then a proof cannot open it. |
| Type class with an instance | `BEq` and `Ord` only |

### Recursion was the most difficult feature

`simplifyExpr` calls itself on expressions that it makes. No argument becomes
smaller, so Lean does not accept it as a total function. `partial_fixpoint`
solves this. Lean gives an equation for the function, and a proof can use it.
The cost is that each result has the type `Option`. The theorem
`simplifyExpr_correct` proves that the function ends for straight-line code.

### Features without support

The translator stops with an error for these features. It never writes a part of
a file.

- Partial functions, `error`, incomplete matches, and `IO`
- Type classes other than `Eq` and `Ord`, and classes that the source defines
- GADTs, type families, and existential types
- `where` functions with a constraint other than `Num` or `Foldable`. For these
  two, the translator uses `Int` and `List`.
- View patterns, irrefutable patterns, `mapM_`, and monads other than `Maybe`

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
2. The translator, with its tables in `Lean/Names.hs`.
3. `runtime/Hs.lean`, as a description of the Haskell libraries.
4. The machine in `model/`, as a description of GRIN.
5. The compiler that builds AIHC, and the kernel of Lean.

A proof of part 2 needs a formal semantics of the Haskell subset in Lean. It
then needs a proof that each translation rule keeps this semantics, or a
certificate for each translated function. This is much more work than the study.
Until then, tests on equal inputs are the best evidence.

## Experiment 3: the semantics

The machine has 8 of the 29 forms of expressions, 5 kinds of cells, and 18
rules. It took 230 lines. It was easy to write, because the Haskell interpreter
already is an abstract machine with a heap, a stack, and blackholes.

These points needed a decision, because GRIN has no written semantics:

- **The result of an `eval` on an indirection.** It is the target. This makes
  the condition of the rule necessary.
- **`GrinUpdate`.** The interpreter can write to each cell. The simplifier
  assumes that a node never changes. The model has no rule for `GrinUpdate`.
- **Equal binders in one bind.** The interpreter uses the last one.
- **A lifted representation.** The rule tests it. The model has no layouts, so
  the proof does not show why the test is necessary.

`model/README.md` has the full list of differences.

## Experiment 4: the correctness property

`Refines` says: when the source has no runtime error, then the target has none,
and the two have the same results and final heaps. A theorem from this is that
the two run for ever in the same cases. `proofs/README.md` compares this property
with equal results, traces, and simulations.

A forward simulation alone is not sufficient. The target has fewer steps, so a
simulation could hide a target that stops. The backward direction was cheap,
because the machine is deterministic.

## Experiment 5: the proofs

| Theorem | Subject |
| --- | --- |
| `eval_rule_correct` | The rule, in the generated code |
| `bindResults_ok` | The facts that the simplifier adds are true |
| `simplifyExpr_correct` | The generated `simplifyExpr` on straight-line code |
| `simplifyProgram_correct` | All straight-line functions at the same time |

The model and the proofs have about 2500 lines. The rule itself needs about 100
lines. Most lines are about binds, scopes, and whole programs.

39 of the 85 function bodies in the simplifier fixtures have only straight-line
expressions. This count does not look at the other preconditions, so the theorem
includes fewer bodies.

### What is not proved

| Part | What it needs |
| --- | --- |
| Stores | The simplifier removes unused stores and shares equal nodes. The addresses then change. The proof needs a relation between two heaps. |
| `case` | An induction over alternatives. The machine already has the rule. |
| Inlined calls and known applications | A proof that a substitution is correct |
| Box workers, and calls that move into a `case` | A relation between two programs |
| Single-entry thunks | A heap relation, because the cell does not become `entered` |
| Termination of `simplifyExpr` for all code | A measure. The Haskell code has none. |

## Experiment 6: tests

Tests are not proofs. They look for defects in the trusted parts.

- `tests/Examples.lean` runs the machine and the rule: nodes, thunks, chains of
  indirections, blackholes, bad addresses, and false facts.
- `tests/Compare` has the results of the Haskell functions. It has 86 function
  bodies, 86 unfoldings, and 160 random expressions. The simplifier changes 125
  of the 246 expressions.
- `step?_iff` proves that the executable machine is the relation of the proofs.

We also put defects into the generated code to see which check finds them:

| Defect | Proofs | Fixture inputs | Random inputs |
| --- | --- | --- | --- |
| A thunk counts as a value | fail | fail | pass |
| The rule ignores its condition | fail | fail | fail |
| `forget` keeps known nodes | fail | **pass** | fail |
| Wrong free variables of a bind | fail | fail | fail |
| A known `case` takes the default alternative | **pass** | fail | pass |
| A proof uses `sorry` | the axiom check fails | pass | pass |

Two rows are important:

- The fixtures do not find the defect in `forget`. The proofs find it.
- The proofs do not find the defect in the `case` rule, because the theorem does
  not include `case`.

The inputs compare Lean with Haskell. They find a defect of the translation. If
the Haskell code itself has the defect, then the two agree, and only the proofs
can find it.

## Experiment 7: drift

The workflow is: change Haskell, run `regenerate.sh`, and run `lean.sh`. We
changed a copy of the Haskell source in three ways:

| Change | Result |
| --- | --- |
| A thunk counts as a value | The translation passes. The proofs fail. |
| The parameters of `isEvaluated` in a different order | The translation passes. The two lemmas about `isEvaluated` fail. The correction is mechanical. |
| A refactoring of the guards and of `isEvaluated` | The translator had no rule for one pattern, so it stopped. After a new rule, one lemma failed. After a more general proof of this lemma, all proofs pass for both versions. |

Conclusions:

- `regenerate.sh --check` finds a generated file that is old or that a person
  changed.
- A defect in the code that the theorem includes stops a proof. A defect in the
  other code passes. A reader must thus know what the theorem includes.
- The proofs were too close to the form of the code at first. Now each generated
  function has one lemma that gives its meaning.
- Coverage can become smaller without an error. For example, a new `store` in
  most functions moves them out of `Straight`. A report with the number of
  included functions would show this. The study has no such report.

### A CI job

`scripts/check.sh` has the steps:

1. Build `aihc-lean` with the released `aihc`, and use the build cache.
2. Translate, and compare with `generated/`.
3. Run the Haskell simplifier on the test inputs, and compare with
   `tests/Compare`.
4. Run Lean on all files. This includes the axiom check.

Automatic: steps 1 to 4. Manual and trusted: the tables of the translator,
`runtime/Hs.lean`, and the model. A change of the interpreter must also change
the model. No check finds a difference between them now. A comparison of the
interpreter with `Grin.run` on the same programs would find many.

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

## Answers

### Translation

- *Can AIHC translate real compiler code to Lean?* Yes, for pure code with data
  types, pattern matches, maps, and recursion.
- *How much manual work is necessary?* None in the output. The translator has
  tables for library names and four termination hints.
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

- *What did we prove?* The generated simplifier keeps the results, the heap, and
  the termination of straight-line code.
- *How difficult was it?* Moderate. Determinism and a frame theorem for the
  stack made most proofs short.
- *Which properties were difficult?* The free-variable sets, and the step from
  one function to a full program with recursion.
- *Can other proofs use this?* Yes. The machine, the bind theorems, `EnvOK`, and
  `WholeProgram.lean` do not depend on the rule for `eval`.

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

Continue with one more milestone, and then decide.

**Next milestone: `case` and stores.** This includes the rules that removed
stores and known cases use. Most function bodies need these two constructs.

1. Add `case` to the theorem.
2. Replace the equal heaps in `Refines` with a relation between addresses.
3. Compare the machine with the Haskell interpreter on the fixtures.
4. Add a report that counts the functions that the theorem includes.
5. Add the check of new binders to the GRIN lint, or correct `forget`. This is
   useful without the proofs.

**Estimate.** The estimate is for one engineer who knows Lean and the compiler.
It comes from the size of the proofs here, and it is not certain.

| Work | Time |
| --- | --- |
| `case`, with the facts in alternatives | 1 week |
| The heap relation and stores | 3 to 5 weeks |
| The comparison with the interpreter, the report, and the CI job | 1 week |

**Largest risks**

1. The heap relation changes `Refines`, and thus most proofs that use it.
2. The model and the interpreter can differ. The proofs cannot find this.
3. The translator is trusted, and each new pass needs new features in it.
4. The simplifier changes often. If each change needs a proof engineer, the
   proofs will stop the work on the compiler.

**Stop the project** if the heap relation needs more than two months, or if more
than one in three changes of the simplifier needs a new proof idea.

## Open questions

- Must GRIN have unique binders in all passes? The lint does not say it.
- Can `simplifyExpr` get a measure that shows its termination?
- Is a node with a mutable field possible? Then `PrimsKeepNodes` is false.
