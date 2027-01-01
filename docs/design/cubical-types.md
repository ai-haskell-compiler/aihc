# Cubical types in AIHC

## 1. Summary

This document is the design for cubical types in AIHC.
It uses the results of the study in `research/cubical`.

The main purpose is research on cubical types. Proofs for Haskell packages are the second purpose.
Thus the language keeps univalence, and the next work is univalence at run time (section 7.1).

For proofs in Haskell packages, the recommendation is:

- Keep the cubical language separate from Haskell, with its own checker. `aihc-tc` does not change.
- Keep System FC. It needs no new form.
- Let the checker write a Haskell module. The source filter of `aihc` (`-F -pgmF`) can run the checker now.
  Thus the first four steps change no component of the compiler.
- Use one rule for the boundary: a value can come from Haskell only if its type is a Haskell type.
- Use the example package in Cubical Agda (`research/cubical-agda`) to decide if cubical proofs are useful.
  It shows an advantage for quotients, and no clear advantage for univalence.
- After step 4, decide with a real package if our language is better than Agda for this purpose.

In the usual code of a program, univalence is for proofs only.
Step R1 of the research removes this limit in the study: code with the mark `univalent` can use univalence to convert data.
It does not change the usual code. We know no other compiler that does this.

## 2. What a Haskell programmer gets

A programmer writes a small part of a package in the cubical language, with proofs.
Haskell modules import the result as usual functions and data types.

| Subject | Available |
| --- | --- |
| Proofs about functions that always stop | Yes |
| Equal functions if they give equal results (function extensionality) | Yes |
| Quotients: a function must give equal results for related values | Yes |
| Univalence, in proofs | Yes |
| Univalence, to convert data at run time | Not in a Haskell package. Write the conversion function and call it. In the study, use the mark `univalent` |
| Run-time cost of a proof | None, if the proof has the mark `erased` |
| Proofs about existing Haskell functions | Not in a Haskell package. `research/haskell4cub` studies proofs about rewrite rules, and `research/lean-grin` translates System FC to Lean |

A good first example is a queue that has two lists.
Many pairs of lists are the same queue, thus the queue is a quotient.
The checker makes sure that no function separates two equal queues.
At run time, the queue is only a constructor with the two lists.
Haskell uses the queue through a type with a hidden constructor. Section 4.4 shows this type.

## 3. Evidence

The study shows that the erased program needs no part of cubical type theory at run time.
It writes GRIN directly.
For this design, a prototype wrote Haskell modules from the same erased programs.
The released `aihc 1.4.1` compiled them with `--lint`.
The prototype is not in the repository.

### 3.1 System FC can hold the erased programs

The prototype compiled three test files of the study and 10 groups of random programs.
It compared 670 results with the output of `run`, and all were equal.
It did not compare 53 results that contain a function, because its printer cannot show a function.
The FC lint accepted each module.

### 3.2 The translation must keep the types

The table gives the shortest time of five runs.

| Route | Tree with 2^24 leaves | Recursion with unary numbers |
| --- | --- | --- |
| GRIN of the study | 0.19 s | 1.37 s |
| Prototype: each value has the type `Any`, `-O1` | 0.41 s | 1.96 s |
| Prototype: each value has the type `Any`, `-O2` | 0.22 s | 0.91 s |
| Haskell with types, `-O1` | 0.13 s | 0.90 s |
| Haskell with types, `-O2` | 0.12 s | 0.81 s |
| Haskell from Agda, `-O1` | 0.23 s | 1.37 s |
| Haskell from Agda, `-O2` | 0.09 s | 0.65 s |

The two programs with types are written by hand.
The Agda programs have the same data types and functions. Section 3.5 describes this route.

Agda gives types to the data types and functions, but it writes `unsafeCoerce` in almost each expression.
For these two programs, this code is the fastest at `-O2`.
But the queue of step 0 gives a different result: 0.37 s with Agda, and 0.08 s with Haskell.
There, the casts prevent optimizations between functions.
Thus the translation must give types to the declarations and also to the expressions.
Three programs are a small sample. The times of a program changed by up to 20% between two measurements.

### 3.3 A cubical module works in a Haskell package

A test package had a cubical module with the pragma `{-# OPTIONS_GHC -F -pgmF ... #-}`.
`aihc build` ran the checker, compiled the output, and linked it with a Haskell module.
The compiler needed no change.

A second package had the queue of section 2, with the types of section 4.4.
A Haskell module made a queue with `enqueue` and read it with `toList`, and the result was correct.
With `error` in place of the queue, the program stopped with this error.

### 3.4 The boundary needs a rule

The checker accepts this function, because `Empty` has no value:

```text
def wrong (x : Empty) : Nat := coe 0 1 (i. (elim x return (_. Bool = Nat) { }) i) true
```

Its code is `\x -> true`.
In the test package, a Haskell module called `wrong undefined`.
The result was a Boolean value with the type of a number.

A rule for direct arguments is not sufficient.
The second test used `map` with a Haskell function that gives `undefined`.
Thus `undefined` was below the constructor of a partial type, and the result was also wrong.

### 3.5 `aihc` compiles the output of Cubical Agda

Agda has a mode with the rule of the study: `Glue` can occur only in erased code (`--erased-cubical`).
Its GHC backend writes Haskell, and `transp` and `hcomp` become functions that return their value.

The directory `research/cubical-agda` has a package with the queue of section 2.
The Haskell from Agda 2.8.0 needed no change.
`aihc 1.4.1` compiled it with `--lint`, and its tests gave the correct results.
Agda also wrote the Haskell types of the exported functions, and `aihc` compared them with the types in the package.

The defect of section 3.4 also occurs there.
Agda accepts the function `wrong`, and its Haskell code does not use the argument.
The call `wrong undefined` gave a value that is not a number, and there was no error.

## 4. The design

### 4.1 Two languages

```text
cubical module -> checker -> erased program with types -> Haskell source
                                                               |
Haskell source ------------------------------------------------+-> aihc-resolve -> aihc-tc -> System FC -> GRIN
```

The checker does all work of the cubical language: names, types, evaluation, and erasure.
The result is usual Haskell.
Thus the optimizer, the interfaces, and the incremental build work without a change.

### 4.2 Haskell types in the cubical language

Step 5 of the study has partial data types.
The evaluation of a partial value possibly does not stop, and types cannot use such a value.
Each Haskell type is a partial type in this meaning.

The cubical language gets a sort with the name `Type`.
Its members are the Haskell types:

- An imported type, for example `Int`, or `Maybe a` if `a` is in `Type`.
- A type variable `(erased a : Type)`.
- `a -> b`, if `a` and `b` are in `Type`.
- A cubical data type with the declaration `partial data D (a : Type) : Type`.
  Each parameter must be a member of `Type`. A Haskell type cannot show another parameter.
  Thus Haskell could use a `Half m` as a `Half n`.

These rules apply:

1. Each member of `Type` is also a type in `U 0`.
2. `Type` is not a type, thus it has no paths.
   A path between `Int` and `Word` in `U 0` says nothing about the Haskell equality `Int ~ Word`.
3. A Haskell type constructor accepts only members of `Type`. Thus a Haskell type has no interval variable.
4. An `elim` on a member of `Type` must give a partial type or a member of `Type`. It always evaluates its value.
5. An imported Haskell value has a type and no value in types, as a partial definition.

Rule 4 has the effect that no proof can use a Haskell value.

The sort also corrects a limit of the study.
There, a type variable is not a partial type, thus `fix` needs the type `Partial A`.
With the sort, `fix` has its Haskell type:

```text
partial def fix (erased a : Type) (f : a -> a) : a := f (fix a f)
```

### 4.3 The boundary

A cubical module declares each Haskell name that it uses, with its type.
The syntax is a proposal:

```text
import Data.Function (fix : (erased a : Type) -> (a -> a) -> a)
```

The generated module has a definition with this type and the imported name.
Thus `aihc-tc` checks the declaration.
The checker does not read Haskell interfaces.

The checker examines the type of each name that crosses the boundary:

| Cubical type | A value can go to Haskell | A value can come from Haskell |
| --- | --- | --- |
| A member of `Type` | Yes | Yes |
| Another data type, for example `Nat` or `Partial Nat` | Yes | No |
| `(x : A) -> B` | If `A` can come from Haskell and `B` can go to Haskell | If `A` can go to Haskell and `B` can come from Haskell |
| `(a : Type) -> B`, erased or not | If `B` can go to Haskell | If `B` can come from Haskell |
| Another erased argument, a path, or a universe | No | No |

A Haskell caller can only give a Haskell type to a function.
Thus an exported function can also have the argument `(A : U 0)`. For Haskell, this is `(a : Type)`.

Two rules apply to the export of constructors:

- For a data type in `Type`, each field must be in `Type` and must not be erased.
  If not, Haskell sees a type without constructors. Without this rule, Haskell could make a value without its proof.
- For a data type with constructors of paths, Haskell never sees the constructors.
  Without this rule, a Haskell function could separate two equal values, for example two equal queues.

The rules exclude the two programs of section 3.4.
`Empty` and `Partial Empty` are not in `Type`, thus no value of these types can come from Haskell.

### 4.4 Total values in Haskell programs

A total value cannot come from Haskell. Two methods make total types useful there.

**A type with a hidden constructor.** The queue of section 2 is a total type, because its proofs need total lists.
The module exports a data type in `Type` that contains the queue:

```text
partial data HsQueue (a : Type) : Type := hide (q : Queue a)

def hsEnqueue (a : Type) (x : a) (h : HsQueue a) : HsQueue a :=
  elim h { hide q. hide (enqueue a x q) }
```

The field is not in `Type`, thus Haskell cannot see the constructor `hide`.
Only cubical functions make the total queue in it.
If Haskell gives `undefined`, `elim` evaluates it, and the program stops before a total function gets a value.
The cost is one more constructor and one evaluation for each call.

The present checker accepts these definitions with `U 0` in place of `Type`.
It refuses a function that gives different lists for two equal queues.

**A check.** If Haskell makes the value, a function must examine it first:

```text
partial data Unary : Type := none | next (n : Unary)

def check (n : Unary) : Partial Nat :=
  elim n { none. now zero; next k r. bind Nat Nat r (\m. now (suc m)) }
```

This function evaluates the complete value.
That is the cost of a total argument.

### 4.5 Why Haskell values prove nothing

The argument is the same as in step 5 of the study.
Give each member of `Type` the meaning of a type with exactly one value.
Give each imported value and each partial definition that value as its meaning.
All rules of the checker stay correct.
Thus an import gives a value of `Empty` only if the language without imports already has one.

This is an argument, and no program checked it.
It does not cover `unsafeCoerce` in a Haskell module.

### 4.6 The translation of types

| Cubical type | Haskell type |
| --- | --- |
| A data type `D A n` | `D a`. Only the parameters that are types stay |
| `(x : A) -> B` | `a -> b` |
| An argument that is a type | `forall a.` |
| An argument that is a type family | No argument |
| Another erased argument | No argument |
| `(x : A) * B` | `(a, b)` |
| A path between two values | The type of the values, because a path has the same code at each point |
| A type that depends on a value | `Any` |

A `coe`, or an evaluation in a type, can change the Haskell type of a value.
At these places, the translation writes `unsafeCoerce`.
Each binder gets a type signature, thus the translation does not depend on type inference.
Each data type gets nominal roles, thus Haskell cannot change its parameters with `coerce`.

The FC lint cannot find an `unsafeCoerce` between incorrect types.
Thus the comparison with `run` stays necessary.

## 5. The changes for each component

| Component | Steps 1 to 4 | Step 7, if we do it |
| --- | --- | --- |
| aihc-parser | None | None. The cubical language has its own parser |
| aihc-resolve, aihc-tc | None | None. The new component writes the interfaces that they read |
| System FC | None | None |
| GRIN | None | None |
| core-libs | None | None |
| Build driver | None | A new kind of module, with its interface in the store |
| The checker | The sort `Type`, modules, and the translation | System FC as its output, and a row in the component table of `AGENTS.md` |

The work of [`dependent-types-stage-1.md`](dependent-types-stage-1.md) is independent of this design.
Steps 1 to 8 of that document are on `main`. No step here waits for step 9.

## 6. Alternatives

### 6.1 Cubical types in `aihc-tc`

The GHC fork `TharkunAB/dependent-ghc` has a draft for this alternative, `specs/cubical-types.rst`.
The draft adds a universe `HType` to Haskell.
It has the mark "UNFINISHED", and GHC does not implement it.

`aihc-tc` would need all these parts:

- Terms in types, and their evaluation. `TcType` has nine forms, and none of them holds a term.
- A comparison of types on each face, also in the unifier.
- Universe levels. A Haskell program can use `Type :: Type`, and a logic cannot.
- Checks that each function stops and that each data type is strictly positive.
- Marks for erased arguments, and the rules of step 3 of the study.
- A boundary between paths and the equality `a ~ b`, in each GADT match and each cast.

The last part is the most difficult one.
All proofs of `a ~ b` are equal, and a cast has no code.
But univalence gives two different paths from `Bool` to `Bool`.
The draft does not yet have a rule for proofs that go through wrappers, GADT constraints, and casts.

The two designs are different in these points:

| Subject | Draft of the fork | This design |
| --- | --- | --- |
| Place | In Haskell types | A separate language |
| Conditions | `PropTypes` and `StratifiedTypes` first | None |
| Interval | De Morgan, with `transp` | Cartesian, with `coe` |
| Constancy condition for `transp` | Its form in Core is open | Not necessary, because `coe r r` is the identity |
| Boundary with strict equality | Six checks, and some rules are open | The sort `Type` |
| Run time | Operations for `transp` and `hcomp` are possible | No operation, if the code has no mark `univalent` |

Do not use this alternative now.
It changes the solver for all Haskell programs, and its boundary rule does not exist yet.

### 6.2 A cubical core in place of System FC

This alternative uses paths for all equalities of the compiler.
Newtypes, GADTs, and type families need an equality whose casts have no code.
Paths do not have this property: `coe` along `notPath` changes `true` to `false`.
Thus the core would need a second, strict equality, and then it has the problem of section 6.1.
The FC modules have approximately 50,000 lines, and all use the present equality.

Do not use this alternative.

### 6.3 GRIN from the checker

The study uses this route.
It has no System FC optimization, and section 3.2 shows the cost.
Also, `AGENTS.md` gives the GRIN modules a System FC program as their input.

Keep this route in the study only as a second comparison.

### 6.4 System FC from the checker

This route gives the same program as the Haskell source, but without `aihc-tc`.
It needs a new kind of module in the build driver.
The checker must also write the interfaces that `aihc-resolve` and `aihc-tc` read.

This is step 7.
It is necessary only if a package must import the cubical modules of another package.

### 6.5 Other proof languages

The type theory of the study is not new. This table compares the study with three proof languages.

| Subject | The study | Cubical Agda | Lean 4 | AnTT |
| --- | --- | --- | --- | --- |
| Theory | Cartesian: `coe`, `hcom` | De Morgan: `transp`, `hcomp` | Not cubical | Cartesian: `coe`, `hcom` |
| Univalence | Yes | Yes | No. It contradicts the next row | Yes |
| All proofs of an equality are equal | No | No | Yes, as in System FC | No |
| Function extensionality | A definition | A definition | A theorem from quotients | A definition |
| Quotients | Constructors of paths | Constructors of paths | Built in, with an axiom | Constructors of paths |
| Recursion | `elim`, or `partial` | A termination check, or a pragma | A termination check, or `partial` | Structural only |
| Code for programs | GRIN | Haskell and JavaScript | C | None found in its documents |
| Rule for values from Haskell | In this design | No | Not applicable | Not applicable |
| Data types with indices | No | Yes | Yes | Yes |
| Implicit arguments | No | Yes | Yes | Yes |
| Tactics | No | Macros | Yes | Yes |
| Libraries of proofs | 199 lines | `agda/cubical` | Mathlib | A translation of Mathlib |
| Proof that the rules are correct | For parts, in papers | For parts, in papers | For parts, in papers | For its second kernel, not published |
| Lines of code | 4,600 | 104,000 | 219,000 | 502,000 |

The last three line counts are from the AnTT documents.

**Cubical Agda** is the nearest alternative, and it works now, as section 3.5 shows.
It has implicit arguments, data types with indices, and a large library of proofs.
But a build needs the Agda program, or the package must contain the generated Haskell.
Also, Agda does not examine the values that come from Haskell, and its casts can make the code slower.
Step 0 uses Agda.

**Lean 4** is the strongest alternative if univalence is not necessary.
It has quotients, function extensionality, tactics, and Mathlib.
Its `partial` definitions have no value in proofs, as in the study.
Its output is C and not Haskell. Thus a Haskell package can use it only through foreign calls.

**AnTT** is the proof assistant of the Rattle language. It has the theory of the study.
Its purpose is different: a program is in Rattle, and AnTT has only its contracts and proofs.
For Haskell, this method agrees with `research/lean-grin`, which has proofs about existing code.
AnTT also shows a risk of the study.
It refuses a constructor with paths of its own type as arguments, because its published source does not include this form.
The type `Quotient` of the study has this constructor, with the name `square`.
Agda permits this form.
The AnTT repository is a research preview without maintenance. Do not depend on it.

## 7. Sequence of work

Section 7.1 is the next work. Section 7.2 waits.

### 7.1 Research: univalence at run time

[Abel, Danielsson, and Vezzosi](https://www.cse.chalmers.se/~nad/publications/abel-danielsson-vezzosi-erased-univalence.html) wrote the first compiler for a part of cubical type theory.
In their language, `Glue` is only in erased code. Cubical Agda and the usual code of the study use the same rule.
The paper gives the reason: the rules for `coe` compute below binders, and compiled code usually does not do this.
The authors also suspect that a compiler for the full theory makes code slower, also code without cubical types.

Thus the research question is:

> Can compiled code run univalence, without a cost for code that does not use it?

The design has three parts:

- **A type is a value at run time, but only where a `coe` needs it.** The value says if the type is a function type, a pair, a data type, or a `Glue` type.
- **A type line is a function from the interval to types.** The run-time library calls it with a point or with a new variable.
- **The two types of code are separate.** Usual code keeps the present rules, thus its `coe` has no cost.
  Code with the mark `univalent` can use `Glue`, and its `coe` calls the library.

| Step | Work | Lines |
| --- | --- | --- |
| R1 | The mark `univalent`, types as values, and `coe` and `hcom` for all types without constructors of paths | Done, 1,100 |
| R2 | Constructors of paths at run time | Done, 120 |
| R3 | The cost: a comparison with usual code, and with the evaluator `cctt` | Done, 270 |
| | **Decision R: does the idea work, and what does univalence cost?** | The answer is below |

The tests are:

- Step R2: the winding number of three loops of the circle is 3.
- Each step: the native code gives the same result as `eval` in the checker.
- Each step: the GRIN of all programs without the mark does not change. This is the evidence for "without a cost".

**Results of step R1.** `research/cubical/README.md` has the details.

- The program `coe 0 1 (i. notPath i) true` gives `false`. Before, the checker refused it.
- The function `add` on unary numbers becomes a function on binary numbers. In the test, it gives the correct sum.
- The GRIN of the nine programs without the mark did not change.
- The first plan was partly wrong. It said that the library needs no substitution in compiled code.
  But the rule for `Glue` replaces the variable in the parts of a type, and a part can contain a function.
  Thus each function in univalent code is a node with two functions: its call, and the same function after a replacement.
- `hcom` was necessary in step R1, because the rule for `Glue` uses it. Thus step R1 is larger than its estimate, and step R2 is smaller.
- The programs were large. The first program above had approximately 14,000 lines of GRIN. After step R3, it has 7,900 lines.

**Results of step R2.**

- The program for three loops of the circle gives 3. The two evaluators, the GRIN interpreter, and the native code agree.
- The GRIN of the programs without the mark did not change.
- A constructor of paths is a node, and `hcom` in its type is also a node.
- The program does not examine the boundary of a constructor. The checker compared the methods of `elim` with the boundary, and this is sufficient.
- `coe` must correct the boundary of a constructor. A test shows an error without this correction.
- The step also corrected three defects of step R1. The random programs of step R1 did not find them.

**Results of step R3.** The script `research/cubical/scripts/cost.sh` measures eight programs. The README of the study has the table.

| Code | Memory, compared with usual code |
| --- | --- |
| Code without the mark | The same |
| Univalent code without `coe` | 1.3 times |
| `coe` without `Glue` | 5 times |
| One `coe` with `Glue` in a list | 28 times |
| A chain of paths between types, or the turns of a loop | 220 to 340 times, approximately 12 µs for each path. A different order of the same chain needs much more |

- The time is almost equal to the time of `cctt` for the same chains and loops.
- The first measurement showed defects in the run-time library and in the library of paths.
  Before their correction, a chain with 256 paths needed 180 times the memory of the present version.
- In three programs, the cost of one step still increases with the number of steps.
  The largest cost is 14,000 times the memory of usual code, for a chain with 1,024 paths.
  `cctt` also has this growth for two of them, and it cannot complete the third one.
  The evaluator of the checker has much less growth. Thus a better run-time library is possible.

**The answer to decision R.** The idea works. Compiled code can run univalence, and code that does not use it has no cost.
Univalence itself has a large cost for each path that a `coe` goes through.
This cost is acceptable if a program converts data one time, and then uses it in usual code.
It is not acceptable in the inner loop of a program.

**A path in usual code.** In usual code, `subst` returns its value without a change.
If univalent code calls this `subst` with a path from `ua`, the result is wrong.
Step R1 compiles a second version of `subst` for univalent code.
If all arguments and the result of a function are plain data, for example numbers, one version is sufficient.
Usual code can call a univalent function only if the checker can convert each argument and the result.
If not, the checker refuses the call.

[`cctt`](https://github.com/AndrasKovacs/cctt) is an evaluator for closed programs. Its documentation says that only `coe` for `Glue` has a significant cost there.
Step R3 shows a similar result for compiled code. `coe` without `Glue` has a small cost there, and `coe` with `Glue` has a large cost.
Usual code pays for neither of them.

### 7.2 Proofs for Haskell packages

Each line is one PR. All steps before step 7 are in `research`.

| Step | Work | Estimated lines |
| --- | --- | --- |
| 0 | An example package with its proofs in Cubical Agda, compiled by `aihc` | Done |
| | **Decision 0: do cubical proofs help in a real package?** | |
| 1 | The sort `Type`, imports from Haskell, and the rules of the boundary | 300 to 500 |
| 2 | Modules: export lists, and imports of other cubical modules of the package | 300 to 600 |
| 3 | Erased code with types, and the translation to Haskell | 600 to 1,000 |
| 4 | The program for `-pgmF`, and the example package of step 0 in our language | 200 to 400 |
| | **Decision 1: is our language better than Agda for this package?** | |
| 5 | Implicit arguments, universe variables, and errors that show the goal of a proof | 1,000 to 2,000 |
| 6 | Faster evaluation in the checker, if a real proof is too slow | 500 to 1,000 |
| | **Decision 2: does the language become a component?** | |
| 7 | A component with its own interfaces and System FC output, and its tests in CI | 2,000 to 4,000 |

The checker has approximately 4,400 lines now. This includes the 1,200 lines for univalent code.
The numbers are an estimate, not a measurement.

The tests use the harness of the study:

- Step 1: rejected programs for each "No" in the table of section 4.3. The two programs of section 3.4 are the first ones.
- Step 2: a rejected program that uses a name that its module does not export.
- Step 3: the existing programs. Compare the output of each program with `run`.
- Step 4: the example package, with the Haskell program of step 0. Build it with `--lint` and compare its output.

For decision 0, step 0 compared the queue in Agda with the same queue in Haskell.
`research/cubical-agda/FINDINGS.md` has the details:

| Method | Lines for the queue and its laws or tests | Defects found, of 7 |
| --- | --- | --- |
| Haskell with property tests | 65 | 5 |
| Agda with plain proofs | 97 | 6 |
| Cubical Agda | 142 | 7 |

- Only the constructor of paths found the defect in a function without a test or a law.
- Univalence gave a stronger law, but it found no more defects in the operations.
- The queue is small, and the author of the proofs selected the defects.

Thus the result supports a language with quotients. It does not show that univalence is necessary for packages.
The language keeps univalence because of its main purpose.

For decision 1, compare our language with Agda.
Our language must have an advantage at the boundary, in the build, or in the run time.
If it does not have one, use Agda and stop the work on the checker.

## 8. Limits and risks

- **No proof of the rules.** The study compares results.
  [Abel, Danielsson, and Vezzosi](https://www.cse.chalmers.se/~nad/publications/abel-danielsson-vezzosi-erased-univalence.html) have a proof for a smaller language.
  An incorrect rule can cause a wrong cast, and then the program can stop or give a wrong result.
- **No transport at run time in Haskell packages.** Univalence cannot move a function from one representation to another in usual code.
  In the study, univalent code can do this. Section 7.1 has the results.
- **Total arguments have a cost.** A function such as `check` evaluates the complete value.
  A type with a hidden constructor prevents this cost, but it needs an export function for each operation.
- **No class constraints.** An import with a constraint needs a Haskell function without the constraint.
- **Proofs are long.** The language has no implicit arguments and no tactics. Step 5 helps only in part.
- **One package.** A source filter reads only the sources of its package.
  Thus another package can import the Haskell functions, but not the proofs.
- **Each build runs the checker.** `aihc` runs a source filter at each build, because the output can depend on other files.
  The library of the study has 199 lines, and its check needs less than 10 ms.

## 9. Open questions

1. Is univalence necessary? **Answer: yes, because the main purpose is research on cubical types.**
   For packages alone, observational type theory is an alternative. It has quotients and function extensionality.
   It has no univalence, and all proofs of an equality are equal there, as in System FC and Lean 4.
   The code for `Glue` is only approximately 5% of the type checker. The code to run univalence has 1,200 lines.
2. Which package is the example for decision 1? The queue is small. A package that you use now would be a better test.
3. Must the language get Haskell syntax? This design keeps the syntax of the study until decision 2.
4. Is an argument by hand sufficient for the rules, or must a proof assistant check them before decision 2?
5. Must the checker refuse a call from univalent code to usual code with a path, or compile a second version?
   **Answer: it compiles a second version.** In the other direction, it refuses a call if it cannot convert the values. Section 7.1 has the rule.

## 10. Sources

- `research/cubical/README.md`: the language, the rules for erased code, the translation to GRIN, partial definitions, and univalent code.
- [The Agda manual](https://agda.readthedocs.io/en/latest/language/cubical.html): Cubical Agda with erased `Glue`.
- The Lean manual: [quotients](https://lean-lang.org/doc/reference/latest/The-Type-System/Quotients/) and
  [recursive definitions](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/).
- [Rattle and AnTT](https://github.com/anthropics/rattle/tree/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt), commit `3237c14`:
  `docs/overview.md` for the comparison and the line counts, and `docs/kernel/hits.md` for the constructors of paths.
- `TharkunAB/dependent-ghc`, commit `0efb28a`, `docs/dependent-haskell/specs/cubical-types.rst`.
- `docs/design/dependent-types-stage-1.md` and `docs/system-fc.md`.
- Abel, Danielsson, and Vezzosi, *Compiling Programs with Erased Univalence*, sections 1 and 8.
- [Danielsson, *Erased Postulates, Identity Types and Quotients*](https://arxiv.org/abs/2609.08578): erased univalence without cubical types.
- [`cctt`](https://github.com/AndrasKovacs/cctt), commit `fa00f7d`, `README.md`: closed evaluation, and the cost of `coe` for `Glue`.
- `bin/aihc/src/Aihc/Cli/Install/Tools.hs`, function `filterFile`: the source filter of `aihc`.
