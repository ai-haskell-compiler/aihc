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
| 2 | Constructors of paths in data types, for example quotients | Done |
| 3 | Erased arguments. `Glue` and constructors of paths are permitted only in erased code | Done |
| 4 | GRIN from the erased program. `coe` becomes its value, and `hcom` becomes its base | Not started |
| 5 | General recursion, in a part of the language that types cannot use | Not started |

Step 4 answers the question. If step 3 excludes too many programs, `coe` must
exist at run time. Then the runtime needs types as values, and the study stops
with that result.

## What step 2 shows for the run time

A constructor of paths needs no value at run time. A program that runs has no
interval variables, thus each interval argument is 0 or 1. There, the
constructor is equal to its boundary. If no face gives the value at an end, the
constructor is a usual value at that end.

`hcom` is different. In a data type with a constructor of paths, `hcom` is a new
value. For example, `hcom 0 1 Circle [] base` does not evaluate to `base`. The
two values are equal only by a path. Thus step 4 can replace `hcom` with its
base only if no type in the program can see the difference. This is the purpose
of the rules in step 3.

## What step 3 shows for the run time

Erased code can use the complete language. Run-time code cannot use `Glue`,
constructors of paths, erased variables, and erased definitions. The checker
then changes each program to code without types and paths:

| Term | Code |
| --- | --- |
| `coe r s (i. A) t` | The code of `t` |
| `hcom r s A [...] b` | The code of `b` |
| `\i. t`, `p r` | The code of `t`, the code of `p` |
| A type, an erased argument | A token without content |
| `elim t { }` for an empty type | Code that the program never evaluates |

The most important rule is for types. A type has no content at run time, but
the type line of a run-time `coe` must obey the rules for run-time code:

```text
def wrong : Bool := coe 0 1 (i. notPath i) true
```

The value of `wrong` is `false`, but its code would give `true`. The checker
refuses this definition, because `notPath` is erased. The rule also applies to
the type of a run-time `hcom` and to its tubes. It applies to the result type of
`elim` if the data type has a constructor of paths.

These rules are from the paper
[Compiling Programs with Erased Univalence](https://www.cse.chalmers.se/~nad/publications/abel-danielsson-vezzosi-erased-univalence.html)
by Abel, Danielsson, and Vezzosi. The paper proves that a closed program gives
the correct natural number, but the proof uses some assumptions. The language of
the paper is smaller. For example, a program cannot declare data types. Thus the
proof does not apply to this checker, and this study has no proof of its own.

For most rules, the tests have a program that shows the reason for the rule.
Without the rule, `eval` and `run` give different results for that program. For
four parts of the rules, the study has no such program. These parts are:

- the type of `hcom`
- the result type of `elim`
- the type line in a path type
- an erased variable in the result of a function type

The rules do not exclude the usual programs:

- A proof can be erased, and an erased proof can use univalence.
- An index can be erased. The type family must have an erased argument, as in
  `Vector (A : U 0) (erased n : Nat)`. Then an erased proof of `m = n` can change
  the type of a vector.
- A function from a quotient runs, and its proofs are erased.
- An argument that is a type can be erased, unless a `coe` or a `hcom` needs it.

In the library, only `ua`, `notPath`, and `quotientIsSet` cannot run. Thus the
study continues with step 4.

## The language

```text
data Nat : U 0 := zero | suc (n : Nat)

def add : Nat -> Nat -> Nat :=
  \m n. elim m { zero. n; suc k sum. suc sum }

def funext (A : U 0) (B : A -> U 0) (f g : (x : A) -> B x)
    (h : (x : A) -> f x = g x) : f = g :=
  \i x. h x i

erased def ua (A B : U 0) (e : Equiv A B) : A = B :=
  \i. Glue B [i=0. A, e; i=1. B, idEquiv B]

def cast (erased A B : U 0) (p : A = B) (x : A) : B := coe 0 1 (i. p i) x

eval cast Bool Bool notPath true   -- prints `false`

data Quotient (A : U 0) (erased R : A -> A -> U 0) : U 0
  := class (a : A)
   | related (a b : A) (r : R a b) <i> [i=0. class a; i=1. class b]
   | square (x y : Quotient A R) (p q : x = y) <i j> [i=0. p j; i=1. q j; j=0. x; j=1. y]

run add (suc zero) (suc zero)      -- prints `suc (suc zero)`
```

| Term | Meaning |
| --- | --- |
| `U n` | The universe with number `n` |
| `(x : A) -> B`, `(x : A) * B` | Functions and pairs |
| `(erased x : A) -> B` | Functions that cannot use the argument at run time |
| `elim t return (x. P) { c x. e; ... }` | Elimination of a data type |
| `a = b`, `Path (i. A) a b` | Paths in one type, and along a line of types |
| `\i. t`, `p r` | A path, and its value at an interval expression |
| `coe r s (i. A) t` | Move a value from `A` at `r` to `A` at `s` |
| `hcom r s A [i=0 j. t; ...] b` | Extend the base `b` from `r` to `s` with a tube on each face |
| `Glue B [i=0. A, e; ...]` | The type `B`, but on each face the equivalent type `A` |
| `glue b [i=0. a; ...]`, `unglue g` | The values of `Glue`, and their base |

A definition is run-time code, unless it starts with `erased def`. The arguments
of definitions, data types, and constructors can also have the mark `erased`. The
command `eval` evaluates the complete term, and `run` evaluates the code of the
term. In the output of `run`, the text `_` is a token without content.

An interval expression is `0`, `1`, or a variable. There are no connections and
no reversal. This is the Cartesian form of
[Angiuli and others](https://www.cs.cmu.edu/~cangiuli/papers/abcfhl.pdf). It has
the rule that `coe r r` is the identity. Thus `coe` does not need the constancy
condition that `transp` has.

In `elim`, a branch has a name for each argument of the constructor. Then it has
a name for the result of each recursive argument, and a name for each interval
variable. If the value is a variable, the checker can frequently find the motive,
and `return` is not necessary.

A constructor of paths has interval variables between `<` and `>`, and then its
boundary: its value on each face. The boundary can use only `hcom`, the recursive
arguments, and the constructors before it. In `elim`, the branch must agree with
the other branches on each face. Thus a function from a quotient cannot separate
two values that are related.

## Why programs stop

There is no termination checker, because there is no recursion:

- A definition cannot use its own name.
- `elim` is the only operation that repeats work, and it follows the data.
- A data type can occur in its own constructors only as an argument, or as the
  result of a function argument, or in a path between such values.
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
- **The results in a branch are variables.** To check a branch on a face, the
  checker applies the other branches to the boundary. It uses these variables for
  the recursive arguments.
- **`hcom` in a universe is `Glue`.** The equivalence of each branch is `coe`
  from the identity equivalence, thus it needs no separate proof.
- **The rules for run-time code are a separate pass.** The type checker does not
  use them. The pass reads the checked term, and it gives the code or an error.

## Known limits

- `coe` along a constant line of an unknown type does not evaluate. The result
  is equal to the value only by a path. This also makes a branch longer if the
  boundary of its constructor uses `hcom`. The function `foldPlane` in
  `tests/accept/paths.cub` is an example.
- There are no implicit arguments and no universe variables. Thus the library
  works only for types in `U 0`.
- A data type cannot occur in the argument of a different data type. For
  example, a tree with a list of trees is not permitted.
- Data types have parameters, but no indices.
- A pair has no erased part. Use a data type with an erased argument.
- An error in run-time code gives the position of the definition. It does not give
  the position in the term.
- The value of `refl` is the left end in its type. If run-time code cannot use
  this end, write the path as `\i. t`.
- The checker ignores a branch with a face that is never true, for example `0=1`.

## Directories

| Directory | Contents |
| --- | --- |
| `checker/` | The checker, in Haskell. It uses only `base` and `containers` |
| `library/` | Paths, equivalences, univalence, and quotients, in the language |
| `tests/accept/` | Programs that are correct |
| `tests/reject/` | Programs that are not correct, with the expected errors |
| `scripts/` | The command below |

Start with `library/prelude.cub` and `tests/accept/rules.cub`. The second file
states the rules of `coe` and `hcom` for each type in the language. The checker
finds the types of these rules, and then it compares them with the evaluator. The
file `tests/accept/paths.cub` does the same for constructors of paths. The file
`tests/accept/erasure.cub` compares `eval` with `run`.

The modules of the checker have this order:

| Module | Contents |
| --- | --- |
| `Core` | Terms, binders, and faces |
| `Equivalence` | The types that `Glue` uses |
| `Evaluate` | The rules of `coe` and `hcom` |
| `Convert` | The comparison of terms |
| `Code` | The run-time code, and its evaluator |
| `Erase` | The rules for run-time code |
| `Elaborate` | The type checker |

## Commands

You need `nix`. Build the checker, and run all tests:

```bash
research/cubical/scripts/check.sh
```

To check your own file, give the library first:

```bash
.aihc-target/bin/aihc-cubical research/cubical/library/{prelude,quotient}.cub my-file.cub
```
