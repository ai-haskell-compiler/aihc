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
| 4 | GRIN from the erased program. `coe` becomes its value, and `hcom` becomes its base | Done |
| 5 | General recursion, in a part of the language that types cannot use | Done |
| R1 | Univalent code: `Glue` and types as values at run time | Done |
| R2 | Constructors of paths in univalent code | Done |
| R3 | The cost of univalent code | Done |

The document [`docs/design/cubical-types.md`](../../docs/design/cubical-types.md)
gives the purpose of steps R1 to R3.

## The answer to the question

The language can produce GRIN, and no part of cubical type theory must exist at
run time. The GRIN program has no interval, no path, no `coe`, no `hcom`, and no
`Glue`. It uses the usual nodes of GRIN and no new operation.

A program can also run univalence, but then these parts must exist. Such code has
the mark `univalent`. Refer to [What step R1 shows](#what-step-r1-shows),
[What step R2 shows](#what-step-r2-shows), and
[What step R3 shows](#what-step-r3-shows).

This is also correct for programs with general recursion. They need one rule at
run time, and Haskell has the same rule: an elimination evaluates its value.

This answer has three conditions:

- The code must obey the rules of step 3. They exclude a function that uses
  `Glue` or a constructor of paths at run time.
- Types and proofs cannot use the result of a program that possibly does not
  stop. Refer to [What step 5 shows](#what-step-5-shows).
- The study compares results, and it has no proof. Refer to
  [What step 4 shows](#what-step-4-shows).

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

Erased code can use the complete language. Usual run-time code cannot use `Glue`,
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
refuses this definition, because usual code cannot use `notPath`. The rule also applies to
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

In the library, only `quotientIsSet` cannot run. The definitions `ua` and
`notPath` can run in univalent code.

## What step 4 shows

The code of step 3 has no types, thus the translation to GRIN uses no types:

| Code | GRIN |
| --- | --- |
| A function | A function with its free variables as the first parameters, and a closure node |
| An erased argument | An empty argument group, and no parameter |
| An erased argument of a constructor | Nothing. The node has no field for it |
| A type that is a run-time argument | The static node `$token` |
| An argument that needs work | A thunk |
| `elim` without results | `case` |
| `elim` with results | A recursive function. Each result is a thunk of this function |
| `elim t { }` for an empty type | A `case` without alternatives |

For example, this function moves a value along a proof:

```text
def substErased (erased A : U 0) (P : (erased x : A) -> U 0) (erased x y : A)
    (erased p : x = y) (px : P x) : P y :=
  coe 0 1 (i. P (p i)) px
```

Its GRIN function only evaluates the value:

```text
substErased (P :: BoxedRep Lifted) (px :: BoxedRep Lifted) -> BoxedRep Lifted =
  eval @(BoxedRep Lifted) (px :: BoxedRep Lifted)
```

The type family `P` stays as an argument, because the line of a run-time `coe`
must be run-time code. No code uses its content. Thus the cost of a type is one
argument, and a type family can also need a closure.

The elimination in `add` becomes a recursive function:

```text
def add : Nat -> Nat -> Nat :=
  \m n. elim m { zero. n; suc k sum. suc sum }

add$elim (n :: BoxedRep Lifted) (value :: BoxedRep Lifted) -> BoxedRep Lifted =
  value%1 :: BoxedRep Lifted <-
    eval @(BoxedRep Lifted) (value :: BoxedRep Lifted)
  case (value%1 :: BoxedRep Lifted) as value%2 :: BoxedRep Lifted of
    data zero%3 ->
      eval @(BoxedRep Lifted) (n :: BoxedRep Lifted)
    data suc%2 (k :: BoxedRep Lifted) ->
      result :: BoxedRep Lifted <-
        store (Fadd$elim (n :: BoxedRep Lifted) (k :: BoxedRep Lifted))
      store (Csuc (result :: BoxedRep Lifted))
```

For a program without partial definitions, each evaluation order gives the same
result. The code uses thunks, because the evaluation of an argument possibly does
not stop if its type is partial.

The evidence is a comparison of outputs. The script `scripts/grin.sh` runs each
GRIN program with the GRIN interpreter and as native code. It compares the two
outputs with the output of `run`. The GRIN lint of the compiler accepts all these
programs.

## What step 5 shows

The mark `partial` adds data types and definitions for general recursion:

| | Without the mark | With the mark `partial` |
| --- | --- | --- |
| Data type | The evaluation of each value stops | The evaluation of a value possibly does not stop |
| Definition | It cannot use its own name | It can use its own name. Its type must end in a partial data type |
| `elim` on the data type | The result can have each type | The type of the result must end in a partial data type |

A type ends in a partial data type if it is this data type, or a function type
that ends in it. For example, no person knows if this program stops for each
number:

```text
partial data Partial (A : U 0) : U 0 := now (x : A)

partial def collatz (n : Nat) : Partial Nat := ... collatz (halve n) ...
```

The second and the third rule keep the results away from types and proofs. In
types, a partial definition has no value, thus its recursion cannot make the
checker run forever. Without the third rule, the checker accepts this program:

```text
partial data Proof (A B : U 0) : U 1 := proof (p : A = B)
partial def loop : Proof Bool Nat := loop

def get (x : Proof Bool Nat) : Bool = Nat := elim x { proof p. p }
def number : Nat := coe 0 1 (i. get loop i) true
```

The code of `number` is `true`, because the code of `coe` does not use the proof.
Thus a Boolean value becomes a number, and `add number zero` fails.

A result can have a proof, and the program can use this proof after the result
exists. In `tests/accept/recursion.cub`, the function `search` tries each number.
Its result has an erased proof that the number is correct.

**Consequence for the run time.** An `elim` on a partial data type must evaluate
its value, although its branch does not use the value. If not, a program could
continue with a proof that does not exist. The programs in `tests/blackhole/` test
this rule. `case` in Haskell obeys it, thus GRIN needs no new operation.

**Consequence for Haskell.** A Haskell data type is similar to a partial data
type, because the evaluation of a Haskell value possibly does not stop. Thus a
Haskell function between such types can usually become a partial definition with
the same structure. But a type variable is not a partial data type. Thus the
function `fix :: (a -> a) -> a` needs a different type here:

```text
partial def fix (erased A : U 0) (f : Partial A -> Partial A) : Partial A := f (fix A f)
```

**Why a partial definition proves nothing.** Replace each partial data type with a
type that has exactly one value. Each type that ends in a partial data type then
also has exactly one value. Replace each partial definition, and each `elim` on a
partial data type, with this value. All rules of the checker stay correct. Thus a
partial definition gives a value of `Empty` only if the language without partial
definitions already has one. This is an argument, and no program checked it.

Related work has similar rules:

- The language of
  [Casinghino, Sjöberg, and Weirich](https://doi.org/10.1145/2535838.2535883) has a
  part for proofs and a part for programs. A proof can use the result of a program
  after its evaluation. That language evaluates each argument first. Here, the
  evaluation is lazy, thus the type must show which values possibly do not stop.
- In [Lean](https://lean-lang.org/doc/reference/latest/Definitions/Recursive-Definitions/),
  the logic also does not see the value of a `partial` definition. But there, the
  type must only have a value, thus `Nat` is permitted.

## What step R1 shows

A definition with the mark `univalent` can use `Glue` when it runs:

```text
univalent def flipped : Bool := coe 0 1 (i. notPath i) true

univalent def numbers : Nat = Binary := ua Nat Binary ...
univalent def addBinary : Binary -> Binary -> Binary :=
  coe 0 1 (i. numbers i -> numbers i -> numbers i) add
```

The program for `flipped` prints `false`. The function `addBinary` adds two
binary numbers. It converts the two numbers to unary numbers, calls `add`, and
converts the result. The library does this, because the definition of `addBinary`
only names the type line and `add`.

**What must exist at run time.** All these parts are usual functions and nodes of
GRIN. The GRIN syntax and the backend did not change:

| Part of the theory | At run time |
| --- | --- |
| A type | A node. It says if the type is a function type, a pair, a path type, a data type, `Glue`, or `U n` |
| An interval expression | A node: 0, 1, or a variable. A variable is a number |
| A partial value, for example the tubes of `hcom` | A list of faces and values. If a face is true, only its value stays |
| `coe`, `hcom` | A call of the run-time library. The library examines the node of the type |
| A function, a path, or a line of types | A node with two functions. The next paragraphs give the reason |
| A data type | Its parameters, and one function for `coe` and one for `hcom`. The checker makes these functions |

**A program must replace variables in values.** To compute `coe`, the library
gives a new variable to the type line. Then it examines the type. For `Glue`, it
must also know the type at 0 and at 1, thus it replaces the variable in the parts
of this type. A part can contain a function, and compiled code cannot look into a
usual closure. Thus each function in univalent code is a node with two functions.
One function is the call. The other one makes the same function with a
replacement in each value that it captures.

The value for a face must also have the replacements of the face. For example, a
type is `Glue` at a variable, but it is `Bool` on the face where this variable
is 0. Without the replacement, a program can use a `Bool` value as a `Glue` value.

**Usual code does not change.** Usual code and univalent code are two forms of
code. If a univalent definition uses a usual definition, the checker makes a
second version of the usual definition. For example, `cast` returns its value in
usual code, but the univalent version of `cast` calls the library. If each
argument and the result are data without functions, types, and paths, the second
version only calls the usual code. The function `add` is an example.

Usual code can use a univalent definition only through its type. The table shows
which types are permitted:

| Type of the definition | Usual code can use it |
| --- | --- |
| Data without functions, types, and paths. For example, `Bool` or `List Nat` | Yes |
| A function | If the result is permitted. Each argument must be such data, or a function, a pair, or a path that univalent code can convert |
| A pair, a path | If its parts are permitted |
| A type, for example `U 0` | No |

The GRIN of each test program without the mark is the same as before step R1.
This includes the names of its functions and the order of its definitions.

**The evidence.** In this step, `tests/accept/univalent.cub` had 12 programs. The
evaluator of the checker, the evaluator of the code, the GRIN interpreter, and the
native code give the same results. The study also compared `eval` with `run` for
1,006 random programs. They have compositions in universes, functions that move
along two lines, and values that contain types. There was no difference. These
programs are not in the repository. But this evidence was not sufficient, because
step R2 found three defects in the code of this step.

A second experiment examined the tests. It used 21 wrong versions of the code,
and each one leaves out one rule or one protection. The test file finds 16 of
them. The other five are:

- Three versions leave out a rule that a different rule makes unnecessary. For
  example, `coe r r` returns its value immediately. The general rule for `coe`
  gives the same result, but it does more work.
- One version does not give a new number to the variable of a line when it
  replaces a different variable below this line. In 120 random programs, 30 had
  such a replacement, but the two variables never had the same number.
- One version does not apply the new form of a face to its value, when a
  replacement changes the face.

The study has no proof that the last two protections are unnecessary. Thus they
stay in the code.

**The limits.**

- A univalent definition cannot be partial.
- A program with univalence is large. The program that prints `flipped` has
  approximately 7,900 lines of GRIN, and the program that prints `not true` has
  75 lines. The library has approximately 4,300 of these lines. The other lines
  are mainly the proof that `not` is an equivalence. Univalent code runs this
  proof, because the rule for `Glue` uses it. Before step R3, the program had
  approximately 14,000 lines.
- The study compares outputs, and it has no proof.

[Abel, Danielsson, and Vezzosi](https://www.cse.chalmers.se/~nad/publications/abel-danielsson-vezzosi-erased-univalence.html)
give a reason why their compiler does not run `Glue`: the rules compute below
binders. Here also, the library computes with a variable. But the code of the
program needs no change for this, because a variable is only a number.

## What step R2 shows

Univalent code can use a constructor of paths:

```text
data Circle : U 0 := base | around <i> [i=0. base; i=1. base]

univalent def Count (c : Circle) : U 0 := elim c { base. Int; around i. nextPath i }
univalent def turns (p : base = base) : Int := subst Circle Count base base p (pos zero)
```

The path `nextPath` adds one to an integer. Thus `turns` counts the turns of a
loop. For three turns, the program prints `pos (suc (suc (suc zero)))`.

**What must exist at run time.** This step adds only one node to the library:

| Part of the theory | At run time |
| --- | --- |
| A constructor of paths | A node. Its fields are the run-time arguments and the interval arguments |
| `hcom` in a data type with a constructor of paths | A node with the two ends, the tubes, and the base |
| `elim` on this `hcom` | An `hcom` of the results. Its type comes from the result type of `elim` |
| `coe` on a constructor of paths | The constructor with new arguments, and an `hcom` that corrects its boundary |

**A program does not examine the boundary.** The value `around 0` is equal to
`base`. But at run time, it can stay a node with the field 0. Only `elim` and
`coe` examine this node, and they give the same result as for `base`:

- For `elim`, the checker compared the method of `around` with the boundary.
- For `coe`, the `hcom` that corrects the boundary has a true face. Thus it gives
  the result for the boundary.

The first version of this step examined the boundary of each new node. The test
programs showed no difference without this work, thus the present version does not
do it.

**`coe` must correct the boundary.** For example, the value of a constructor at 0
is `result (f a)`. After `coe`, the function and its argument are new. The new
function moves its argument back, calls `f`, and moves the result. If `coe` moves
a value and then moves it back, the result is equal to the value only by a path.
Thus the new boundary is not the moved value of the old boundary, and an `hcom`
connects them. Without it, the program `alongResults` in
`tests/accept/univalent.cub` stops with an error.

**Quotients.** In the library, the proof in the constructor `related` is erased
now. The boundary does not use this proof. If the proof is not erased, the type
of the quotient needs the relation at run time, but the relation is erased. The
function `lift` of the library is only for usual code, because its proofs are
erased. In univalent code, these proofs run. For this purpose,
`tests/accept/turns.cub` has the function `liftPath`.

**Three defects of step R1.** This step also corrects these defects:

- If a function contained a number, a replacement in this function removed the
  field of `suc`. Then the program stopped with an error. Other data types without
  parameters had the same defect.
- Usual code and univalent code had different nodes for a constructor with an
  erased argument. Then a program stopped with an error.
- If no variable was between two nested uses of `elim`, the two recursive
  functions had the same name. Then a program possibly did not stop.

The random programs of step R1 did not find these defects. Their values had no
variables. They also had no constructor with an erased argument, and no such
nested uses of `elim`. In the new random programs, each definition has parameters.
The file `tests/accept/univalent.cub` has a program for each defect.

**The evidence.** `tests/accept/turns.cub` has 8 programs. The two evaluators, the
GRIN interpreter, and the native code give the same results for these programs.
They also give the same results for 36 random programs. For 1,505 random programs,
`eval` and `run` give the same results. A second experiment used 12 wrong versions
of the code, and the two test files find each of them.

**The limits.**

- Usual code cannot use a univalent value of a type with a constructor of paths.
  Use a function that gives usual data, for example `turns`.
- If a data type has a run-time parameter, `coe` uses the boundary of each
  constructor. Then a boundary cannot use an erased argument. If it does,
  univalent code cannot use the type in a `coe` or a `hcom`.
- The program that prints the three turns has approximately 8,900 lines of GRIN.

## What step R3 shows

Code without the mark has no cost. For univalent code, the cost depends on the
parts of the theory that the program uses. The script `scripts/cost.sh` measures
eight programs. Each program has a usual form and a univalent form with the same
result. The sources are in the directory `cost`.

The table gives the allocated memory for each step, in bytes. It also gives the
time for 1,024 steps, without the start of the program. The last column is the time
of [`cctt`](https://github.com/AndrasKovacs/cctt) for the same univalent program.

| Program | Usual, bytes | Univalent, bytes at 256 steps | At 1,024 steps | Time | Time of `cctt` |
| --- | ---: | ---: | ---: | ---: | ---: |
| `plain`: functions, and no `coe` | 168 | 224 | 224 | < 0.5 ms | 0.4 ms |
| `vector`: `coe` without `Glue` | 248 | 1,352 | 1,352 | < 0.5 ms | 1.1 ms |
| `list`: one `coe` with `notPath` in a list | 200 | 5,512 | 5,512 | 1.6 ms | 1.9 ms |
| `lines`: `notPath` in types of paths | 168 | 13,944 | 47,736 | 8.0 ms | No result |
| `leftChain`: `transU p notPath` | 80 | 27,376 | 27,376 | 11.8 ms | 9.9 ms |
| `rightChain`: `transU notPath p` | 80 | 297,584 | 1,111,664 | 1,266 ms | 728 ms |
| `reversed`: `symU p` | 80 | 82,209 | 272,678 | 300 ms | 693 ms |
| `circle`: the turns of a loop | 136 | 30,512 | 30,512 | 11.9 ms | 14.0 ms |

Each usual program needs less than 0.5 ms for 1,024 steps.

**Code without the mark.** The GRIN of each test program without the mark is the
same as before step R1. The study also examined a program with the two types of
code. Its usual functions are the same as in a program without univalent code. Only
the numbers in the names of constructors are different.

**Univalent code without `coe`.** A function is a node with two functions, and it
gets the stage as an argument. The program `plain` needs 1.3 times the memory.

**`coe` without `Glue`.** The library must examine the type at each step. The
program `vector` needs 5 times the memory.

**`coe` with `Glue`.** One step of `leftChain` needs 340 times the memory of the
usual step, and approximately 12 µs. It makes approximately 480 calls. Most of
these calls replace a variable, compare two variables, or solve a face.

**The comparison with `cctt`.** This evaluator has an interpreter, and it uses a
different definition of an equivalence. Thus the comparison shows only the order
of magnitude. For `leftChain` and `circle`, the two times are almost equal. Thus
a different method for the same rules also has this cost.

**Growth.** In three programs, the cost of one step increases with the number of
steps. In `rightChain` and `reversed`, each path contains all paths before it, and
each `coe` replaces a variable in all of them. The time of `cctt` also has a growth
for these two programs. For `lines`, `cctt` needs 0.5 s for 16 steps, and it gives
no result for 1,024 steps.

The theory does not cause most of this growth. In the compiled code, two times the
number of steps needs 3.6 to 3.9 times the memory. In the evaluator of the checker,
it needs only 2.2 times the memory.

**Four corrections.** The first measurement showed defects in the code of step R1:

- The library replaced a variable with the same variable. In a type in a type,
  each level added such a replacement.
- For a part of a type, for example the type of the elements of a list, the library
  calculated the complete type again at each point. Now it uses the known part at
  the variable of the line.
- In `trans`, `transU`, `sym`, and `symU`, a side of the composition was `p 0`. Then
  each level examined all levels before it. Now the side is the left end, and the
  end is a run-time argument.
- The GRIN program had a function for each delayed call in univalent code, and a
  case for each library node in the function that prints a value. They were not
  necessary.

The table shows the effect for 256 steps, in bytes for each step:

| Program | Before | After |
| --- | ---: | ---: |
| `plain` | 224 | 224 |
| `vector` | 64,864 | 1,352 |
| `list` | 19,128 | 5,512 |
| `lines` | 36,648 | 13,944 |
| `leftChain` | 5,004,688 | 27,376 |
| `rightChain` | 264,296 | 297,584 |
| `reversed` | 208,724 | 82,209 |
| `circle` | 6,581,619 | 30,512 |

One program, `rightChain`, needs 13% more memory. Its paths contain the additional
argument of `transU`.

**The evidence.** All tests give the same results as before, with no change in the
expected outputs. For 366 random programs, `eval` and `run` give the same results.
For 101 files with random chains of paths, `run` gives the known results. Such a
chain has a maximum of 150 steps. For 115 of all these files, the GRIN interpreter
also gives the same results. These programs are not in the repository.

A second experiment used 6 wrong versions of the new code. The tests find 5 of
them. The other version does not examine the number of arguments of a delayed call.
It gives the same GRIN for all programs, because each call in univalent code has all
its arguments.

**The limits.**

- A replacement in a system replaces the variables of a face again, but the value
  does not contain them. An experiment without this work saved 13% to 49% of the
  memory for five programs. The study does not use it, because it needs a proof
  about faces.
- The eight programs are small, and each one examines one part of the theory. The
  study has no measurement of a large program.
- The executable of `circle` has 1.36 MB, and its usual form has 0.57 MB.

## The language

```text
data Nat : U 0 := zero | suc (n : Nat)

def add : Nat -> Nat -> Nat :=
  \m n. elim m { zero. n; suc k sum. suc sum }

def funext (A : U 0) (B : A -> U 0) (f g : (x : A) -> B x)
    (h : (x : A) -> f x = g x) : f = g :=
  \i x. h x i

univalent def ua (A B : U 0) (e : Equiv A B) : A = B :=
  \i. Glue B [i=0. A, e; i=1. B, idEquiv B]

def cast (erased A B : U 0) (p : A = B) (x : A) : B := coe 0 1 (i. p i) x

eval cast Bool Bool notPath true   -- prints `false`

data Quotient (A : U 0) (erased R : A -> A -> U 0) : U 0
  := class (a : A)
   | related (a b : A) (erased r : R a b) <i> [i=0. class a; i=1. class b]
   | square (x y : Quotient A R) (p q : x = y) <i j> [i=0. p j; i=1. q j; j=0. x; j=1. y]

run add (suc zero) (suc zero)      -- prints `suc (suc zero)`

partial data Stream (A : U 0) : U 0 := end | next (x : A) (rest : Stream A)

partial def from (n : Nat) : Stream Nat := next n (from (suc n))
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

A definition is usual run-time code, unless it starts with `erased def` or
`univalent def`. An erased definition has no code. The arguments of definitions,
data types, and constructors can also have the mark `erased`. The command `eval`
evaluates the complete term, and `run` evaluates the code of the term. In the
output of `run`, the text `_` is a type or an erased argument. Only `run`
evaluates a partial definition.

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

## An example: a law about programs

The file `tests/accept/lambda.cub` has a small lambda calculus with types,
functions, and lists. It has a proof of this law:

```text
map f . map g = map (f . g)
```

The functions `map` and `.` are terms of the lambda calculus. The law applies to
all terms `f` and `g` with correct types, and these terms can have free variables.
The file has four parts:

- The terms, and their typing rules. A data type has no indices here. Thus
  `HasType` is a function that gives a type for each term.
- The meaning of a term: a function from the values of its free variables to its
  value.
- The same law for the lists of the cubical language, by induction on the list.
- The proof. It changes the meaning of the two programs to functions on these
  lists, and then it uses the law for lists.

The proof shows that the two programs have equal meanings. The two terms are
different. The meanings are functions, and here an equality of functions needs no
axiom. The calculus has no general recursion, thus the proof says nothing about
programs that do not stop.

## Why programs stop

There is no termination checker, because only partial definitions have recursion.
For all other definitions, these conditions apply:

- A definition cannot use its own name.
- `elim` is the only operation that repeats work, and it follows the data.
- A data type can occur in its own constructors only as an argument, or as the
  result of a function argument, or in a path between such values.
- `U n` is a member of `U (n + 1)`, and not of itself.
- A partial definition cannot give a value of a type that is not partial.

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
- A proof about a partial definition cannot use its body. For example, the checker
  refuses a proof that `from zero` is equal to `next zero (from (suc zero))`.
- Two partial definitions cannot use each other. Use one definition with an
  additional argument.
- A partial data type also cannot occur in the argument of a function in its
  constructors. Without this condition, a program without recursion could run
  forever, and also the checker.
- A data type cannot occur in the argument of a different data type. For
  example, a tree with a list of trees is not permitted.
- Data types have parameters, but no indices.
- A pair has no erased part. Use a data type with an erased argument.
- An error in run-time code gives the position of the definition. It does not give
  the position in the term.
- The value of `refl` is the left end in its type. If run-time code cannot use
  this end, write the path as `\i. t`.
- The checker ignores a branch with a face that is never true, for example `0=1`.
- The GRIN program has only the definitions that its `run` commands use. There are
  no modules, and there is no input.
- The GRIN program is not optimized before the backend gets it.

## Directories

| Directory | Contents |
| --- | --- |
| `checker/` | The checker, in Haskell. It uses the GRIN syntax of the compiler |
| `driver/` | A program that runs GRIN files, with the interpreter and the backend of the compiler |
| `library/` | Paths, equivalences, univalence, quotients, and the type `Partial`, in the language |
| `tests/accept/` | Programs that are correct |
| `tests/reject/` | Programs that are not correct, with the expected errors |
| `tests/blackhole/` | Programs with a thunk that needs its own value. The runtime must stop them |
| `cost/` | The programs that `scripts/cost.sh` measures, for this language and for `cctt` |
| `scripts/` | The commands below |

Start with `library/prelude.cub` and `tests/accept/rules.cub`. The second file
states the rules of `coe` and `hcom` for each type in the language. The checker
finds the types of these rules, and then it compares them with the evaluator. The
file `tests/accept/paths.cub` does the same for constructors of paths. The file
`tests/accept/erasure.cub` compares `eval` with `run`. The file
`tests/accept/grin.cub` has the programs for the GRIN code. The file
`tests/accept/recursion.cub` has the programs with general recursion. The file
`tests/accept/univalent.cub` has the programs with univalent code. The file
`tests/accept/turns.cub` has univalent code with constructors of paths. The file
`tests/accept/lambda.cub` has a proof about programs in a lambda calculus.

The modules of the checker have this order:

| Module | Contents |
| --- | --- |
| `Core` | Terms, binders, and faces |
| `Equivalence` | The types that `Glue` uses |
| `Evaluate` | The rules of `coe` and `hcom` |
| `Convert` | The comparison of terms |
| `Code` | The run-time code, and its evaluator |
| `Erase` | The rules for usual run-time code |
| `Open` | Code in which a value can contain interval variables |
| `Library` | The run-time library for univalent code: replacements, `coe`, and `hcom` |
| `Univalent` | The rules for univalent code, and its boundary with usual code |
| `Grin` | The GRIN program of the run-time code |
| `Elaborate` | The type checker |

## Commands

You need `nix`. Build the checker, and run its tests:

```bash
research/cubical/scripts/check.sh
```

Then compare `run` with the GRIN programs. The first build of `driver/` takes some
minutes, because it builds the compiler:

```bash
research/cubical/scripts/grin.sh
```

To measure the cost of univalent code, run this script. It needs approximately one
minute:

```bash
research/cubical/scripts/cost.sh
```

To check your own file, give the library first:

```bash
.aihc-target/bin/aihc-cubical research/cubical/library/{prelude,quotient,partial}.cub my-file.cub
```

To make a GRIN program from the `run` commands of your file, add `--grin`:

```bash
.aihc-target/bin/aihc-cubical --grin research/cubical/library/{prelude,quotient,partial}.cub my-file.cub > my-file.grin
```

To run it with the GRIN interpreter:

```bash
.aihc-target/bin/aihc-cubical-driver interpret my-file.grin
```

To make the native program `./my-file`:

```bash
nix develop --command .aihc-target/bin/aihc-cubical-driver build . my-file.grin
```
