# A small total language with cubical types

This directory has a research study. Its question is:

> Can a small total language with cubical types produce GRIN, and which parts of
> cubical type theory must exist at run time?

The language does not use System FC. System FC has strict equality with casts,
and cubical types do not agree with that equality. Thus the language has its own
checker, and it has only one equality.

This is not a part of the compiler, and CI does not run it.

## Steps

| Step | Work | State |
| --- | --- | --- |
| 1 | The checker: functions, pairs, data types, paths, `coe`, `hcom`, and `Glue` | Done |
| 2 | Constructors of paths in data types, for example quotients | Not started |
| 3 | Erased arguments. `Glue` and constructors of paths are permitted only in erased code | Not started |
| 4 | GRIN from the erased program. `coe` becomes its value, and `hcom` becomes its base | Not started |
| 5 | General recursion, in a part of the language that types cannot use | Not started |

Step 4 answers the question. If step 3 excludes too many programs, `coe` must
exist at run time. Then the runtime needs types as values, and the study stops
with that result.

## The language

```text
data Nat : U 0 := zero | suc (n : Nat)

def add : Nat -> Nat -> Nat :=
  \m n. elim m { zero. n; suc k sum. suc sum }

def funext (A : U 0) (B : A -> U 0) (f g : (x : A) -> B x)
    (h : (x : A) -> f x = g x) : f = g :=
  \i x. h x i

def ua (A B : U 0) (e : Equiv A B) : A = B :=
  \i. Glue B [i=0. A, e; i=1. B, idEquiv B]

def cast (A B : U 0) (p : A = B) (x : A) : B := coe 0 1 (i. p i) x

eval cast Bool Bool notPath true   -- prints `false`
```

| Term | Meaning |
| --- | --- |
| `U n` | The universe with number `n` |
| `(x : A) -> B`, `(x : A) * B` | Functions and pairs |
| `elim t return (x. P) { c x. e; ... }` | Elimination of a data type |
| `a = b`, `Path (i. A) a b` | Paths in one type, and along a line of types |
| `\i. t`, `p r` | A path, and its value at an interval expression |
| `coe r s (i. A) t` | Move a value from `A` at `r` to `A` at `s` |
| `hcom r s A [i=0 j. t; ...] b` | Extend the base `b` from `r` to `s` with a tube on each face |
| `Glue B [i=0. A, e; ...]` | The type `B`, but on each face the equivalent type `A` |
| `glue b [i=0. a; ...]`, `unglue g` | The values of `Glue`, and their base |

An interval expression is `0`, `1`, or a variable. There are no connections and
no reversal. This is the Cartesian form of
[Angiuli and others](https://www.cs.cmu.edu/~cangiuli/papers/abcfhl.pdf). It has
the rule that `coe r r` is the identity. Thus `coe` does not need the constancy
condition that `transp` has.

In `elim`, a branch has a name for each argument of the constructor. Then it has
a name for the result of each recursive argument. If the value is a variable, the
checker can frequently find the motive, and `return` is not necessary.

## Why programs stop

There is no termination checker, because there is no recursion:

- A definition cannot use its own name.
- `elim` is the only operation that repeats work, and it follows the data.
- A data type can occur in its own constructors only as an argument, or as the
  result of a function argument.
- `U n` is a member of `U (n + 1)`, and not of itself.

These are the usual conditions for a total theory. This study has no proof that
they are sufficient for this checker.

## The design of the checker

- **Faces are replacements.** A face is a conjunction of equations between
  interval expressions. On a face, the checker replaces the variables in the
  context and in the terms. Thus evaluation and comparison need no face.
- **Evaluation works on terms.** There are no closures, because `coe` and `hcom`
  must replace interval variables below binders.
- **An equivalence is a function with contractible fibers.** With this
  definition, the rule of `coe` for `Glue` is short.
- **`hcom` in a universe is `Glue`.** The equivalence of each branch is `coe`
  from the identity equivalence, thus it needs no separate proof.

## Known limits

- `coe` along a constant line of an unknown type does not evaluate. The result
  is equal to the value only by a path.
- There are no implicit arguments and no universe variables. Thus the library
  works only for types in `U 0`.
- A data type cannot occur in the argument of a different data type. For
  example, a tree with a list of trees is not permitted.
- Data types have parameters, but no indices.
- The checker ignores a branch with a face that is never true, for example `0=1`.

## Directories

| Directory | Contents |
| --- | --- |
| `checker/` | The checker, in Haskell. It uses only `base` and `containers` |
| `library/` | Paths, equivalences, and univalence, in the language |
| `tests/accept/` | Programs that are correct |
| `tests/reject/` | Programs that are not correct, with the expected errors |
| `scripts/` | The command below |

Start with `library/prelude.cub` and `tests/accept/rules.cub`. The second file
states the rules of `coe` and `hcom` for each type in the language. The checker
finds the types of these rules, and then it compares them with the evaluator.

The modules of the checker have this order:

| Module | Contents |
| --- | --- |
| `Core` | Terms, binders, and faces |
| `Equivalence` | The types that `Glue` uses |
| `Evaluate` | The rules of `coe` and `hcom` |
| `Convert` | The comparison of terms |
| `Elaborate` | The type checker |

## Commands

You need `nix`. Build the checker, and run all tests:

```bash
research/cubical/scripts/check.sh
```

To check your own file, give the library first:

```bash
.aihc-target/bin/aihc-cubical research/cubical/library/prelude.cub my-file.cub
```
