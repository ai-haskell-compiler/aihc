# Optimization

This document is the design of the optimizer: what each `-O` level is for,
how a level turns into a plan of passes, how the System FC inliner decides,
and the rules that keep the passes from becoming a pile of special cases.
The implementation lives in `bin/aihc/compiler/fc` (the passes), in
`Aihc.Grin.PointsTo` (the GRIN analysis), and in
`Aihc.Cli.OptimizationPlan` (the plans). The document and the code change
together.

## The four modes

A level names what the build is for. Nothing else about it is fixed here.

| Level | Purpose | Scope |
| ----- | ------- | ----- |
| `-O0` | Finish as soon as possible. A pass runs only if it pays for its compile cost. | Each module on its own. |
| `-O1` | Optimize without whole-program transformations. | Each module uses the interfaces of its imports and resolved value references. |
| `-O2` | Produce fast code with the standard optimization passes. | The whole program, merged into one System FC program. |
| `-Os` | Produce a small executable, with the whole program in view. | The whole program. |

[optimization-levels.md](optimization-levels.md) gives the rule that puts a
pass in the plan of a level.

`-O2` and `-Os` merge the System FC of every module of the program, drop the
declarations the entry does not reach, and run the passes once on the result.
`-O0` and `-O1` run the passes on each module as it is lowered. `--lto` at
`-O0` or `-O1` merges the program without running any pass that the level
does not name.

## Dictionary facts across modules

At `-O1`, each module publishes safe function bodies and dictionary constructor facts.
The interface retains the existing body and total size limits.
The body limit also applies to each private helper that a fact needs.
A dictionary fact lets the simplifier select a method across module boundaries.
The simplifier does not copy costly shared dictionary fields.
`NOINLINE` values and private constructors remain unavailable to consumers.

The equal alternatives of each case merge before the interface measures a body.
A function that names each constructor of a type often gives the same result for most of them.
Its source has one alternative for each constructor, but it becomes small after the merge.

A dictionary of an instance with a type variable, such as `Monad (ST s)`, is also a fact.
A method that the class default gives is an application of the default method.
The interface copies such an application, because the copy does no more work than the call.

A public `INLINE` value is offered also when its body is not a lambda.
An example is `get = Parser $ \env i s -> OK# (I# s) i s` in a parser library.
The consumer simplifies the body, and the body becomes a function under a newtype.
The inliner copies the value only then.
If the body does not become a function, each site keeps the name of the value.
Thus, the work of the value stays shared.

An offered body can reach a private value that a consumer cannot copy.
Examples are a `NOINLINE` helper and an `INLINE` method that is larger than the body limit.
The module makes such a value public before its passes, and a consumer calls it.
Thus, the value does not refuse the bodies and the dictionaries that reach it.

A method of a public dictionary also becomes public when its size is larger than 20 nodes.
Before, each consumer got a private copy of the method.
A private copy with one use goes into its use, whatever its size.
Thus, the derived methods of a tree of types went into the methods of each type above them.
The core library of Parun compiled with 6% less allocation and got 4% less text without these copies.
A smaller method stays private, because a copy of it costs as much as a call.

The values that a rule names also become public, so that the interface can offer the rule.
A consumer gets a rule when it names the head, or when a body that it gets names the head.
The consumer also gets the bodies of the values that the right side of the rule names.
For example, the rule `"map"` rewrites a call of `map` to `foldr` and `mapFB`.
Without these bodies, the consumer cannot copy `foldr` and `mapFB` after the rule fires.

The loader follows resolved package and module identities.
This includes hidden modules of transitive dependencies and reexports.
It follows only bodies and rules that the consumer reaches.
Each loaded interface enters the backend stamp, so a changed fact causes a rebuild.

The loader reads all the interfaces that the closure of the offered bodies reaches.
But the passes do not get this full closure.
The graft starts from the values of the module and follows the offered bodies for two levels.
The inliner takes its candidates from the same two levels.
Before each inliner pass and each specializer pass, the graft adds the next two levels.
These levels start from the values of the module, and the copies in them.
Thus a body that no site copies does not bring its own callees.
A dictionary gets one more level, and the values that its body names get it too.
A call of a method of a known dictionary becomes a call of the method of the instance.
Without the dictionary body, the simplifier cannot resolve this call.
In `Data.ListLike.Text.Builder` of ListLike, the full closure was 1129 values for a module of size 910.

The graft does not limit the depth of a chain of copies.
A copy of an offered body can name a value that the program does not declare.
The inliner then gets the offered body of that value from the interfaces, in the same walk.
It gets a known dictionary and the rules of a head in the same way.
`Aihc.Fc.Offers` gives these bodies by name.
The program does not declare them, and no pass walks them.
Thus an offered body that no site copies costs one lookup.
The walk of a value that came from the graft gets them too.
Its sites copy its body, so its walk makes that body ready one time.
Without them, each site did the same work again in its copy, and the optimizer took 7% more time on the packages that ListLike needs.

The site policy decides such a copy as it decides each other copy.
A site of an `INLINE` value is a requested site.
A site of another value is a measured site, and the callee limit applies.
A recursive value and a dictionary function give no copy.
The body of such a copy is the body of the source, as the unfolding of an `INLINE` value is.
After the pass, the program gets an import for each name that the copies brought.
It also gets its own declaration of each private value that the copies name, as it does from a graft.

The `vector` package has chains of `INLINE` values that are deeper than two levels.
Its `stream` and `unstream` rules fire only at the end of such a chain.
With only the graft, `V.minIndex (V.map f v)` made an intermediate vector, and its loop was 4.8 times slower.

Imported public values stay public during optimization.
Their source modules keep the original code, so the inliner charges the full copy cost.
The worker/wrapper pass splits local values and private helpers only.
It does not create a local worker for an imported public function.
`PassStripImported` removes the imported public declarations after the last pass that copies them.
The import of a removed value keeps the strict parameters of the value, for the demand pass that comes later.
The compiler removes the remaining imported public declarations before GRIN conversion.

Nominal FC equality evidence can fix a runtime representation.
For example, `r ~ LiftedRep` fixes the layout of an expanded default method parameter.
FC calculates this representation from its existing evidence.
GRIN retains the evidence until it has calculated parameter layouts.

## Three axes, one plan

A level conflates three things that are separate in the code:

- **Scope**: per module or whole program. It decides where the passes run and
  which values are roots: the public values of a module, or the entry of a
  program.
- **Objective**: speed or size. It decides how the inliner prices a site.
- **Effort**: which passes run, and how many rounds each gets.

`Aihc.Cli.OptimizationPlan.optimizationPlan` expands a level and the `--lto`
flag into an `OptimizationPlan` once, at the command line. The plan holds the
scope, the list of System FC passes, and whether the heap points-to analysis
of GRIN runs. Everything downstream reads the plan.

**No pass and no driver reads the level.** The level still reaches Clang,
which gets it for the C sources of a package, and it is
part of the identity of an installed package. Nothing in the System FC, GRIN,
Lir or object pipeline branches on it. A new optimization is a pass with a
place in one or more plans, never a condition on the level inside another
pass.

## Derived instances as tables

A derived `Eq`, `Ord`, or `Show` instance has one of two forms.
In the first form, the instance has its own code for each field.
In the second form, the instance is a table, and the functions of `GHC.Prim.Deriving` read the table.
The type checker writes the instances, thus the plan gives it the limits in `planDerivingTables`.

The code of the first form compares one field after the other.
While it compares a field, it must keep all the later fields of the two records in a frame.
Thus the size of the code grows with the square of the number of fields.
The cost of an instance is the sum of the squares of the field counts of its constructors.
An instance is a table when its cost is equal to the limit or larger.

| Plan | Limit for `Eq` and `Ord` | Limit for `Show` |
| ---- | ------------------------ | ---------------- |
| `-O0` | 0, each instance is a table | 0, each instance is a table |
| `-O1` | 200 | 50 |
| `-O2`, `-Os` | no tables | no tables |

These times are for the comparison of equal records at `-O1`, with 7.2 million pairs of fields in total.
The size is the text of the module with the `Eq` and the `Ord` instance.

| Fields | Time of the code | Time of the table | Size of the code | Size with the table |
| -----: | ---------------: | ----------------: | ---------------: | ------------------: |
| 6 | 0.09 s | 0.19 s | 27 KB | 5 KB |
| 12 | 0.11 s | 0.18 s | 48 KB | 5 KB |
| 16 | 0.16 s | 0.18 s | 81 KB | 6 KB |
| 24 | 0.22 s | 0.17 s | 167 KB | 6 KB |
| 72 | 0.70 s | 0.16 s | 2,233 KB | 9 KB |

## Passes

A pass is a value of `Aihc.Fc.Pass.Pass`. Each one is a pure function from a
program to a program and a report, run by `runPass` with the roots of the
scope. The driver in `Aihc.Cli.Install.Backend.optimizeFcProgram` runs the passes of
the plan in order, logs each report under `--verbose`, and lints the program
after each pass under `--lint`.

| Pass | What it does |
| ---- | ------------ |
| `PassListFusion` | Express structural list loops with `foldr` and `build`. This exposes producer rules before phase 1. `Aihc.Fc.ListFusion`. |
| `PassEtaExpand` | Arity analysis, then eta expansion of every top-level value to the arity it finds. `Aihc.Fc.Arity`. |
| `PassInline policy rounds phase` | The inliner under a policy, for at most that many rounds, in a phase. `Aihc.Fc.Inline`. |
| `PassSimplify phase` | One walk over every body with the local rewrites and no copy of any callee, in a phase. `Aihc.Fc.Simplify`. |
| `PassFullLaziness` | Share closed lifted computations across function calls. Preserve lazy evaluation, local scope, and direct-call arity. `Aihc.Fc.FullLaziness`. |
| `PassFloatRootLets` | Move the lazy lets at the root of a top-level value to private top-level values, when the value under the lets is a function. The value is then a function and not a thunk, and the inliner sees its lambdas. `Aihc.Fc.FullLaziness`. |
| `PassLiftConstants` | Move closed constructor expressions to private constants. `Aihc.Fc.ConstantLift`. |
| `PassUnroll` | Copy the body of a small local loop, or of a top-level function that calls itself, at each call whose literal arguments decide its recursion, until no call is left. At most 8 copies of at most 200 nodes each. `Aihc.Fc.Unroll`. |
| `PassStateTokens` | Use the value of an earlier read of a `MutVar#` for a read that takes its token, and remove a `touch#` that a later `touch#` of the same object makes redundant. `Aihc.Fc.StateToken`. |
| `PassCse` | Use a let in scope for an equal pure expression, and bind a safe primitive call that one path calculates more than one time. `Aihc.Fc.Cse`. |
| `PassDemand rewrites` | Demand analysis, then a case for every strict let, and with `StrictLetsAndArguments` for every strict argument of a saturated call. `Aihc.Fc.Demand`. |
| `PassWorkerWrapper scope` | Split each function in the scope that takes apart a strict parameter of a type with one constructor, or that returns a constructor of such a type, into a worker that takes and returns fields and an `INLINE` wrapper. The scope is every function without a pragma, or, in the late run and in the local run, the local functions and the top-level `INLINE` functions that another value calls. `Aihc.Fc.WorkerWrapper`. |
| `PassSpecialise` | Copy each local function, recursive or not, whose calls give a constant dictionary, with the dictionary in place of the parameter. `Aihc.Fc.Specialise`. |
| `PassTopSpecialise` | Specialize closed dictionary calls before the final fusion and worker/wrapper passes. `Aihc.Fc.Specialise`. |
| `PassLiberateCase` | Put a copy of a local loop below the case that takes a free variable of the loop apart, so that only the first step evaluates the variable. `Aihc.Fc.LiberateCase`. |
| `PassCallPatterns phase` | Copy each local loop whose calls give a constructor in a position, with the fields in place of the parameter, in rounds with a simplifying walk in a phase. `Aihc.Fc.CallPattern`. |
| `PassStripImported` | Remove the copies of the public values of other modules. The later passes then do not walk them. `Aihc.Fc.Interface`. |

A phase is a number that counts down as GHC's phases do: the shrinking
inliner runs in phase 2, the growing inliner in phases 2 and 1, and the final
simplifying walk in phase 0. Nothing else reads the phase: it decides which
rewrite rules fire and which pragmas are active (see below). One round of
the growing inliner runs in phase 0 before the final walk, because a value
whose pragma is `INLINE [0]` is a candidate in no earlier pass. The
`binary` package marks its `Get` reader `readN` and the `pure` of `Get`
this way, so without the round every word read of a decoder stayed a call
with a continuation closure. A copy made that late can expose a strict let
that no earlier demand pass saw, so a demand pass runs after it.

A copy made that late can also be a new loop that returns an `ST` action at
each step. An example is `unstream` of `text`, whose pragma is `INLINE [0]`.
Thus `-O2` runs the eta expansion again after this round. The loop then takes
the state token as a parameter, and a step makes no closure.

The plans are:

| Level | Passes |
| ----- | ------ |
| `-O0` | inline `quickPolicy` [0] for one round |
| `-O1` | list producers, eta expand, specialise, inline `shrinkPolicy` [2], inline `growPolicy` [2], specialise top, worker/wrapper, simplify [1], specialise, inline `growPolicy` [1], eta expand, late worker/wrapper, inline `growPolicy` [0] for one round, strip imported, demand, unroll, simplify [0], call patterns [0], state tokens, cse, full laziness, lift constants |
| `-O2` | the same as `-O1`, on the whole program, with demand before the first inline `growPolicy` [2], with inline `shrinkPolicy` [2] and demand after specialise top, with liberate case and simplify [0] after unroll, and with eta expand after strip imported |
| `-Os` | list producers, eta expand, specialise, inline `shrinkPolicy` [2], demand, specialise top, inline `shrinkPolicy` [2], inline `shrinkPolicy` [1], inline `shrinkPolicy` [0], eta expand, demand loop arguments, simplify [0], state tokens, cse, full laziness, lift constants |

An inliner pass stops when a round makes no progress. At `-O1`, each inliner
pass has at most 2 rounds. At `-O2` and `-Os`, most have at most 4 rounds. At
`-O1`, the later passes do most of the work of a third and a fourth round.

By default, the packages that are not local have the level 1 in a build at
`-O0`. See `defaultDependencyLevel` in `bin/aihc/src/Aihc/Cli/Install.hs`.
Then the plan of `-O0` applies to the local packages only. With `--lto` or
`--dependency-optimization 0`, it applies to all packages.

Three rules make `-O0` code allocate less, and none of them is a pass:

- The desugarer gives `a && b` and `a || b` a case on the first operand, and
  not a call of the library function. A call makes a thunk for the second
  operand, and most conditions have such a thunk. The other levels inline the
  two functions.
- `quickPolicy` keeps the shared value of a closed dictionary. The other
  policies put the application of the dictionary function back at each use,
  because a later pass can select a method or make a specialized copy there.
  `-O0` has no such pass.
- The GRIN lowering gives a static object to each node in weak-head normal form
  that has only literals and globals. Examples are the box of a character
  literal and a lambda without captures. At the other levels, full laziness and
  the lift of constants make these constants in System FC.

In a build of Parun with its dependencies at level 1, the three rules
decreased the allocation of the compiler by 1.6%. The engine tests of Parun
then allocated 50% less, and they used 30% less CPU time.

`-O2` and `-Os` also run the heap points-to analysis of GRIN on the lowered
whole program. See "Heap points-to analysis" below.

`-Os` and `-O2` share their initial shrinking passes. Their early demand pass runs after the
shrinking inliner, so that the calls it sees are the calls that remain
after the dictionary selections and the aliases are gone, and before the
growing inliner, so that the cases it makes are in the program the
growing inliner copies. `-O1` does not run the early demand pass. The
self-compile of `aihc` was faster without it. The late demand pass makes
the cases of the strict lets that remain. The worker/wrapper pass does its own demand analysis.
It runs before the growing inliner of phase 1, which copies the wrappers at their
calls. A walk of the simplifier follows it, because the growing inliner
does not walk a body that calls no candidate, and a new worker is not
simplified yet. `-Os` does not split: the shrinking inliner would keep
each wrapper as a call. The specialisation pass runs before each inliner.
The first run copies the loops whose source gives the dictionary. The
second run copies the loops whose dictionary the shrinking inliner
exposed, when it copied an overloaded function into a caller that gives
the instance. Each run leaves a known dictionary in the body of a copy,
which the inliner that follows resolves. Eta expansion runs before the
inliner so that a value it turns into a function is a saturated call, and
after it because a call of a class method hides the arity of the method until
the selection is inlined. The final simplifying walk reduces the applications
and casts that the second expansion leaves behind.

The phase 2 grow pass exposes dictionary calls before top-level specialization.
Producer rules remain active in this phase.
The later passes optimize the specialized copies, including their state-token loops.
The existing specialization limits still bound code growth.

The list-producer pass recognizes local structural folds over lists.
It rejects a loop that uses its input tail outside its recursive call.
It abstracts list constructors only at result positions.
This preserves guard order, pattern failure, and lazy element evaluation.
The pass checks the definitions of `build` and `foldr` before use.
It does not transform those definitions.
Without these definitions, it leaves the program unchanged.

GRIN replaces a known single-entry thunk evaluation with a direct call.
The heap analysis proves that the thunk has at most one evaluation and returns a value.
GRIN also substitutes wrappers whose body is one application.
Known closure fields then permit direct calls or direct partial-closure allocation.
Shared thunks retain their update frames.

A case-selected function can receive an effectful unlifted argument.
GRIN puts a small call continuation in each case branch.
At most four branches copy at most eight operations.
At least one branch must expose a known closure.
Only the selected branch evaluates the argument.
This preserves evaluation order and removes the temporary function closure.

The simplifier is its own module because it is a different thing from the
inliner. It holds the rewrites that need no copy of a callee: beta reduction,
a let, a recursive group or a case in the head of an application, a cast on
such a head, the case of a known constructor, a case
on a comparison with a literal, common strict primitive calls, case of case
with join points, a match on an unboxed tuple that takes a component apart,
and cancelling casts. The inliner calls it on every copy it
makes, and the plan runs it standalone. A new local rewrite goes there. A new
rule about *which* copies to make goes in the inliner.

A shared lazy case can move into separate branches that use its result.
The move requires a path that does not use the result.
It does not enter a lambda or cross a use of the bound value.
Thus, each execution path evaluates the case at most once, and unused paths stay lazy.
The simplifier processes the copies before it applies the existing growth budget.
If the copies exceed that budget, it retains the original shared case.
This exposes scanner character conversions at their uses and can remove both the thunk and the character box.

A cast on a case, a let or a recursive group in the head of an application
moves into the branches, and the application follows it there. The lowered
code erases the cast, so a call in a branch then gives the arguments of the
application in one call. This is what gives an `IO` loop its state token:
the desugared body of `go m = act >> (case m of ... -> go m')` applies the
state token to a cast of the case, and after the rewrite each alternative
calls `go` with the state token, which the lowering compiles to one direct
call instead of a partial application and a second application.

The case of a case also sees through a cast on the inner case. A derived
`Generic` instance gives this shape. Its `from` puts the cast of the `M1`
newtype on a case whose alternatives build `L1`, `R1` and `:*:`, and a
generic consumer such as `rnf` takes the result apart at once. The outer
case moves into the alternatives, and the cast goes with it to each tail.
There, the cast meets the cast of the tail, and the case of a known
constructor removes the representation. On the `aihc-parser-stackage`
corpus, this removed all of the `L1`, `R1` and `:*:` allocation.

A strict match on an unboxed tuple can take one component apart at once.
The bind of an `IO Int` action gives this shape:

```text
let! (# s, v #) = case n of { 1# -> (# s0, I# e1 #); _ -> ... };
let! I# x = v;
rest
```

Case of case would copy `rest` into each tail of the scrutinee, and the
size rule refuses that copy for a large `rest`. A join point would also
take `v` as a parameter, so each tail would still build the box. The
simplifier changes each tail in place: a tail gives the fields of the
component in place of the component, and the match takes the fields.

```text
let! (# s, x #) = case n of { 1# -> (# s0, e1 #); _ -> ... };
rest
```

A tail that builds the tuple gives the arguments of the constructor. A
tail whose component is a variable gets a case on that variable. Any other
tail, such as a call, gets a case on its tuple and then on its component.
The match evaluates the component at once, so the tails can evaluate it
too. The order in which a tuple evaluates its arguments is not fixed. Thus
a tail gives the fields in place only when the other components are
trivial, or when the fields are safe to evaluate early. The rewrite
applies only when one or more tails build the constructor, the type of the
component has one constructor, and the program has the larger tuple. The
binders of the tuple and of the component must have no other use.

A match on an unboxed tuple that builds the same tuple again from its
binders is its scrutinee, as `case e of r -> r` is. The type arguments of
an unboxed tuple follow from the types of its components, so the two
tuples have the same type. A recursive call of a worker that returns an
unboxed tuple thus stays a tail call.

The simplifier moves a binding with one use to that use, unless the use is
under a lambda, where the work would repeat. A lambda is entered at most
once per closure when the closure is a partial application that no use
shares. The call arity of a binding, the fewest value arguments that any
use of it gives, says how many of its leading lambdas are such: every use
of `go` in `go m s` gives two arguments, so no `go m` is ever shared, and
a binding with one use under the second lambda moves there. A use that is
not a call, such as the binding passed as an argument or returned, gives
call arity zero.

A lazy let of a constructor with trivial arguments only allocates, so the
simplifier moves it to its uses even when it has more than one: past the
lets after it, and into each alternative of a case that uses it, when the
scrutinee and at least one alternative do not use it. Each path still
allocates the constructor at most once, and a path that does not use it
allocates nothing. When every alternative uses it, the let stays above the
case, because a copy in each alternative would only add code. A worker
builds its unboxed parameters again with such lets, and often only one
branch needs the box.

A constructor with a field of an unlifted type that is not trivial is a
thunk in a lazy let. The simplifier binds such a field with a strict let
in front of the constructor, so that the constructor has trivial fields
and the rule above applies. A case on the binder then selects its
alternative, and no path allocates the box. The field must be safe to run
at that point:

- A safe primitive call can always run early. A safe primitive call is an
  arithmetic, comparison, bit, or conversion primitive on trivial values
  or on safe primitive calls. A case on such a call or on an unlifted
  trivial value is safe too, when its alternatives are literals or the
  default and their right-hand sides are safe.
- Any other primitive call without a state token, such as a read of
  memory or a division, can run early only when every path evaluates the
  binder before any effect. Such a path goes through lazy lets, strict
  lets of safe primitive calls, and cases on safe primitive calls, and it
  ends at a case on the binder. Thus a read never moves to a path that
  does not read, and never moves before a write.

On `snappy-roundtrip` at `-O2`, the probe loop of the compressor and the
copy loop of the decompressor allocated a 16-byte `I#` and took it apart
again in each iteration. The rule took the allocation from 281.0 MB to
254.6 MB.

A function or a partial application is a value, so it moves to its one use
under a lambda when that use is a call: the move repeats no work. A call
with fewer arguments than the arity is a partial application at the use.
That application allocates a closure each time the lambda around it runs.
After the move, the simplifier reduces the call to a smaller function, and
that function allocates one closure in its place. The call of the closure
is then a known call, not an unknown application of a partial
application. The arity holds for a local binding by a scan of its
scope, and for a top-level value by a scan of the program, where an
exported value and a value a rewrite rule names count as escaping. The
simplifier carries the arity as a budget into the right-hand side of the
binding, through its leading lambdas, casts, let bodies, and case
alternatives. This is Breitner's call arity; the state hack, which GHC
applies to a lambda over a state token by its type, is not used.

For a default case on a variable, the simplifier uses the evaluated case
binder in the case body. This gives a strict constructor field one use before
the case. The simplifier can then move a single-use thunk into the case.

System FC knows every constructor of a data type. A local type declaration
lists them, and an imported data type carries them in front of its header,
as `constructors [3.cI#] 3.tInt :: 3.sType`. The type checker gives the
list in its interface, and the desugarer copies it into the imports. A type
with no constructor, such as a primitive type, has no list, so its
constructors are not known.

System FC also knows which names are type families, and how many arguments
each family takes. The number includes the kind arguments. A local
declaration has the mark `type family`. An imported family carries the number
in front of its header, as `family [1] 3.tElem :: 3.sType 3.→ 3.sType`. A
family can have no equation in scope, so the equations do not give this fact.
An application of a family to at most that number of arguments is not
injective.

The simplifier uses the list to speculate a case. An argument of a call can
be a case on an evaluated variable with one alternative, whose constructor
is the only constructor of its type. Such a case cannot fail and evaluates
nothing, so it moves out of the argument and around the call:
`Box (case x of I# a -> I# (a +# 1#))` becomes
`case x of I# a -> let argument = a +# 1# in Box (I# argument)`. The lazy
argument then holds a value instead of a thunk. The case gets the type of
the call, so the head of the call must be a constructor or a top-level value
with a known type. A case in a lazy let is not speculated yet, because the
simplifier does not know the type of the body of the let.

## State tokens and common subexpressions

`PassStateTokens` and `PassCse` run after the last simplifying walk and
before constant lifting.

`PassStateTokens` does two rewrites:

- A read `readMutVar# r s1` that takes the token `s1` of an earlier read
  of `r` gets the value of the earlier read. No operation runs between the
  two reads in that state thread.
- A `touch#` keeps an object alive until the point where it runs. A
  `let _ : State# s = touch# o s1` whose token no code uses is correct: a
  let of an unlifted type is strict, so the `touch#` runs after the
  operation that gave `s1`. When a later `touch#` of the same object
  follows on the same straight path, the pass moves the earlier `touch#`
  down to it and removes it. Each operation on the way that starts a state
  thread from `realWorld#` takes the token before it. Thus the token
  orders the operations and the remaining `touch#` by data. The byte reads
  of a `ByteString` through `accursedUnutterablePerformIO` start such
  threads, so the reads of a word share one `touch#`.

`PassCse` does two rewrites:

- An expression that is equal to the pure right-hand side of a let in
  scope becomes the binder of that let. A pure right-hand side has
  applications of variables and constructors, casts, and safe primitive
  calls, and no state token.
- A safe primitive call that one path calculates two or more times gets
  one strict let, at the lowest body position that has these
  occurrences. A case counts the largest number of one alternative, so a
  call that two alternatives calculate one time each stays.

## Constant lifting

`PassLiftConstants` runs after the final simplification pass. It moves closed,
saturated constructor expressions to private constants and reuses identical
expressions. For example, repeated call-stack constructors can share one
constant instead of a new graph on each function call.

The pass requires a lifted result and no local term, type, or coercion
references. Nullary constructors already have static objects. Partial
constructors and unboxed results stay in place. Arbitrary function calls
are not candidates by themselves.

The pass preserves lazy fields. A field can contain a closed computation,
but the pass does not evaluate it early. An IO action in a shared field
still takes its state argument on each execution. Shared fields can retain
their evaluated results for longer.

The report gives the number of new constants and the number of replaced
sites. The constants have private names and a `NOINLINE` annotation.

A box of one integer or character literal gets a name from its value:
`I# 3#` becomes `$int_3`, `I# -1#` becomes `$int_minus1`, `C# '-'#` becomes
`$char_minus`, and `IS 0#` becomes `$integer_0`. Many unrelated sites use
the same small value, so a name from its first site is not correct. Other
constants get the name of the value that has the first site, and
`$constant$` with a number.

A program can get the pass more than one time: each module gets it, and
then the whole program gets it. A new site uses a private `NOINLINE`
constant that is already in the program and has the same expression.

## The end of a whole program

After the last pass, `aihc build` removes the rewrite rules of a whole
program and prunes it again (`Aihc.Fc.dropRules` in `Aihc.Cli.Lto`). No pass
can fire a rule after this point, but a rule keeps the values of its
right-hand side, for example `build`, `augment` and the `Foldable []`
dictionary. A module keeps its rules, because the modules that import it can
fire them.

## Demand analysis

`PassDemand` is `Aihc.Fc.Demand`. It finds, for every function, which
parameters the body evaluates on every path, and uses that in two
rewrites:

- A let whose body evaluates the binder becomes a case on the right-hand
  side, with the binder as the case binder. The right-hand side runs
  before the body instead of in a thunk that the body enters.
- A saturated call evaluates each argument the callee is strict in before
  the call. The argument becomes a case whose default alternative makes
  the call with the case binder. An argument that is already a value, a
  variable, a constructor application or a partial application of a known
  function, or that has an unlifted type, is left alone.
  A constructor application with a call in an unlifted field, such as
  `I# (go x)`, is not a value. A lazy let would run the call in a thunk.

Both rewrites are equalities of values: when the function or the body is
strict, the result is undefined exactly when the argument is, so the case
changes the order of evaluation and the number of thunks and nothing
else.

The analysis gives every function a signature with one demand, `Strict`
or `Lazy`, per manifest lambda. A variable evaluates itself. A lambda
evaluates nothing. A case evaluates its scrutinee and what every one of
its alternatives evaluates. A let evaluates its right-hand side when its
body evaluates the binder or when the binder is unlifted. A saturated
call of a function with a signature evaluates the arguments the signature
calls strict, and any other call evaluates only its head. A primitive
call evaluates its arguments of unlifted type.

A step of a loop in `ST` or `IO` gives the state token outside a cast, as in
`((go x y) ▷ co) s`. The analysis counts the arguments outside the cast, so
this call is saturated, and `x` and `y` get their demands.

An `IO` effect can throw an exception or stop the program. The code after
such an effect can never run, so it gives no strictness. In
`do { putStrLn "a"; case x of ... }`, the program must print `a` before it
evaluates `x`. This is the `IO` hack of GHC. An effect that only reads or
writes memory of the program cannot throw, so it does not end the
strictness. Examples are the operations on arrays, addresses and `MutVar#`,
and an unsafe C call. The rule applies only to `State# RealWorld`.

Top-level values get signatures in dependency order. A recursive group
gets a fixpoint that starts from the guess that every parameter is strict
and weakens the guess until it holds. The guess is what makes an
accumulating loop strict in its accumulator: the base case returns it and
the recursive case passes it to a call the guess already calls strict. A
base case that drops the accumulator weakens the guess to lazy. Local
functions get signatures the same way, in the scope of their let or
recursive group.

The signatures live nowhere. The pass computes them, writes the strict
lets and strict arguments into the program as cases, and drops them, the
way the arity pass writes arity into the lambdas. A fact in the syntax
cannot go stale under the other passes, and the golden fixtures pin it
with nothing else to check. A per-module build that wants the demands of
imported values is part of "-O1 in import order" below: it will read them
from the interface as import facts, not from an annotation on the value.

The pass needs the type of the scrutinee and of the result for each case
it makes. No expression carries its type, so the walk carries the type of
the expression it is in down from the declared type of the value, and
reads the types of arguments off the type of the head of a call. Where a
type is unknown the rewrite does not happen.

The `-O1` and `-O2` plans use `StrictLetsAndArguments` in their late
demand pass. The early pass of `-O2` and `-Os` uses `StrictLetsOnly`. The late pass
keeps closed arguments lazy. A case for a closed argument adds local
names. These names can prevent constant lifting of an outer constructor
expression. This can increase code size and memory use. The pass
evaluates strict arguments only when they reference a local value.

Strict argument evaluation can also increase continuation frame costs.
The native backend puts these frames on thread stacks.

The `-Os` plan uses `StrictLetsAndLoopArguments` in its late demand pass.
This mode evaluates a strict argument before the call only when the call
is a loop step. A loop step is a call of the top-level value that contains
the call, or of a binder of an enclosing `rec`. An accumulator that a loop
step gives lazily makes a chain of thunks. In the `pixelFold` loop of
JuicyPixels, the chain had one thunk for each pixel. The chain made the
program use 64 MB of memory, and the collector took 29% of the time. The
evaluation of all strict arguments made the `-Os` executables
approximately 9% larger. The evaluation of loop arguments only changed
their size by less than 1%.

The `-Os` plan also runs the specialization of top-level values and the
shrinking inliner in phases 1 and 0. A value whose `INLINE` pragma names
phase 1, such as `unsafeIndex` of `vector`, is then a candidate. The
specialized copy replaces the calls that give a known dictionary. On the
`-Os` benchmarks, the text of the executables became 3% to 10% smaller, because the
general values and the dictionaries that the calls made often go away.

The report gives the number of top-level values with a strict parameter,
the number of lets that became cases, and the number of arguments that
are evaluated before their call. The fixtures are the
`demand-*.yaml` files under `compiler/fc/test/Test/Fixtures/golden`; a
`demand` entry in `passes:` runs both rewrites, `demand: lets` the
strict lets alone, and `demand: loop-arguments` the strict lets and the
arguments of loop steps.

A strict parameter gets the `StrictProduct` demand when the body takes
it apart, and its type has one constructor that a worker can take apart
and build again (see `productConstructor`). The body takes the parameter
apart when a case on it has an alternative for its constructor, or when a
saturated call gives it to a parameter that has the `StrictProduct`
demand. The second rule is necessary before the inliner runs: then a
function on `Int` often only gives its parameter to calls such as `+` of
the `Num Int` instance, and the callee gets a worker of its own. The
worker/wrapper pass reads that demand.

The binder of a case on a parameter is an alias of the parameter, because
it is the same value. A case on the alias, or a call with the alias, takes
the parameter apart. A bang pattern and the `Strict` extension give this
shape: `let! _ as (s : tInt) = x` evaluates the parameter `x`, and the
body uses only `s`.

In a recursive group, the fixpoint compares the strictness of the
members, not their `StrictProduct` demands. The members see each other as
`Strict` in each guess, so a call of a member does not make a
`StrictProduct` demand. The result keeps the `StrictProduct` demands of
the last step. Thus the iteration stops after the same number of steps
as before.

Not done: divergence, so a branch that calls `error` evaluates nothing
and makes its function lazy in what the other branches evaluate; and
demands on the fields of a constructor, so a field of a field is not
taken apart. Both are steps on the same lattice.

## Worker/wrapper

`PassWorkerWrapper` is `Aihc.Fc.WorkerWrapper`. It splits a top-level
function that has a parameter with the `StrictProduct` demand, or whose
result is a constructed product (see below). The worker
takes the fields of the one constructor in place of the parameter, and
builds the value again for its body with a let. The function keeps its
name and becomes an `INLINE` wrapper that takes the parameter apart and
calls the worker:

```text
add = λx y. case x of I# a -> case y of I# b -> I# (a +# b)

$wadd = λx y. let x' = I# x; y' = I# y in <the body of add on x' and y'>
add {-# INLINE #-} = λx y. case x of I# a -> case y of I# b -> $wadd a b
```

The simplifier walk after the pass reduces each case on the value that
the worker builds again, and the let goes away when nothing else uses the
value. The growing inliner copies the wrapper at each call, and there a
constructor argument meets the case of the wrapper, so the call gives the
fields to the worker and no box is built. A recursive call in the body of
the worker calls a copy of the wrapper, so the worker calls itself with
the fields, and the wrapper is not in a recursive group, which the inliner
never copies.

A function has a constructed product result when its result type has one
constructor that a worker can take apart and build again, and every tail
of its body is that constructor, a recursive call, an expression that
raises an exception, or an unboxed
parameter, which the worker builds from its fields. The binder of a case
on an unboxed parameter is an alias of the parameter, and a tail that is
that binder counts as the parameter. The worker then
returns the fields: the field itself when there is one and its type is
unlifted, and an unboxed tuple of the fields when there are more. A
single lifted field is not returned as it is: the wrapper evaluates what
the worker returns, and the field of a lazy constructor such as
`data Box = Box Int` must stay unevaluated. Each tail that is the
constructor gives its arguments, and another tail is taken apart by a
case. The wrapper builds the constructor again from what the worker
returns, and at a call whose result a case takes apart, that constructor
meets the case and goes away:

```text
count = λn. case n of I# i -> case i of 0# -> n; _ -> count (I# (i -# 1#))

$wcount = λx. case x of 0# -> x; _ -> $wcount (x -# 1#)
count {-# INLINE #-} = λn. case n of I# i -> case $wcount i of r -> I# r
```

A strict parameter that no case takes apart stays boxed, with one
exception: an accumulator that the function returns. The strict left fold
of a `Map` has such a parameter:

```text
go = λacc t. case t of
  Tip -> acc
  Bin _ _ x l r -> let! acc' = go acc l in go (f acc' x) r
```

Only the caller takes `acc` apart. Thus the demand of the parameter is
`Strict`, and not `StrictProduct`. But `acc` is also a tail of the body. When
the worker takes the fields of `acc` and returns the fields of the result,
no step builds a box. The pass first tries the split with these
accumulators unboxed. It keeps that split only when the result is a
constructed product too. Without the split of the result, the split of the
parameter only moves the box. A parameter that each recursive call passes
on unchanged is not an accumulator.

The pass uses an unboxed tuple only when the program already has its
type and constructor, because the pass cannot add an import. Without it,
the worker returns the constructor as it is.

A tail can also be a call of a join point. A join point is a local
function whose every use is a saturated call in a tail of the body or of
another join point. The case of a case makes many of them. The tails of
a join point are tails of the function, so the same rule applies to
them. The worker also returns the fields from each join point, and the
type of the join point gets the type that the worker returns. A call of
a join point stays as it is.

A recursive call in the worker becomes a case on the call that returns
its binder, `case $wcount x of r -> r`. The simplifier makes such a case
its scrutinee, so the recursive call stays a tail call. Both are
undefined when the scrutinee is, and both are its value otherwise.

A local recursive function gets the same split. Its worker takes its place
in the recursive group, and each occurrence of the function becomes a copy
of the wrapper. The simplifier reduces each copy, so no inliner is
necessary.

In a local recursive group of more than one function, each member splits
on its own. The members call each other through copies of the wrappers, so
a call from one member to another gives the fields to the worker. A
top-level group stays as it is, because its wrappers would be calls in a
cycle, which the inliner never copies.

A function whose result is a newtype of a function, such as an `IO`
action, shows its last lambdas under a cast:
`f = λx. (λs. body) ▷ sym co`. The demand analysis counts those lambdas.
The worker takes those parameters too, and the cases of the wrapper stand
under them: `f = λx. (λs. case x of I# a -> $wf a s) ▷ sym co`. Thus the
wrapper evaluates nothing before the action runs, and a call that gives
the state token reduces to a call of the worker.

An `IO Int` action returns `(# State# RealWorld, Int #)`. The unboxed
tuple is not a product that the worker can return as its fields, but its
`Int` component is. A function whose result is an unboxed tuple has a
nested constructed result when every tail of its body gives a component
as the one constructor of a product. A tail can also be a recursive call,
an absurd case, or a tuple whose component is an unboxed parameter or an
evaluated value, such as the binder of a case. One or more tails must not
be a recursive call. The worker then returns a larger unboxed tuple, with
the fields of each such product in place of the product. The wrapper
builds each product again in a lazy component of the tuple:

```text
go = λn acc s. case n of 0# -> (# s, I# acc #); _ -> go (n -# 1#) (acc +# n) s

$wgo = λn acc s. case n of 0# -> (# s, acc #); _ -> $wgo (n -# 1#) (acc +# n) s
go {-# INLINE #-} = λn acc s. case $wgo n acc s of (# s', r #) -> (# s', I# r #)
```

A component of an unboxed tuple is lazy. The worker evaluates the fields
that it returns, but the caller does not have to use the component. Each
unlifted argument of the constructor must therefore be trivial or a
primitive call that is safe to run early. A division can fail, so a tail
`(# s, I# (quotInt# n d) #)` stops the split. A lifted field stays lazy in
the larger tuple.

A lifted strict field, such as the array bounds of an `STUArray`, already
holds a value in the larger tuple. The wrapper evaluates such a field
before it builds the smaller tuple, and then applies the constructor. An
evaluation in the component would make the component a thunk:

```text
swap {-# INLINE #-} = λa b s. case $wswap a b s of
  (# s', x, y #) -> let! _ = x; let! _ = y; (# s', Pair x y #)
```

On the `regex-log-extract` benchmark at `-O2`, this rule took the
instructions from 7,319,288,315 to 6,703,122,950. The benchmark keeps the
arrays of `newArray` in a mutable array, and it reads each array many
times.

The split also applies under the cast of an `IO` action, because the state
token is a parameter that the worker takes. A recursive call in such an
action is a call under a cast that is applied to the state token,
`((go a) ▷ co) s`. The pass sees through the cast. The flat constructed
result does not apply under a cast.

On the `snappy-roundtrip` benchmark at `-O2`, the split and the match
rewrite of the simplifier took the allocation from 280,966,312 bytes to
280,333,496 bytes, and the size of the program from 254,413 to 251,869
nodes. Most of the allocation of the benchmark is the list that builds its
input, so the loops of the codec are a small part of it.

The pass runs a second time after the growing inliner. This late run
splits the local functions, and the top-level `INLINE` functions that
another value still calls. The growing inliner makes new local loops: when
it copies a fused producer, such as `take n (iterate f x)`, into its
consumer, the loop that results takes the count as a boxed `Int`. Eta
expansion first gives such a loop all its lambdas, and then the split gives
it an `Int#` counter.

A local loop can contain another local loop that calls it. The inner loop
splits first. It reads from the signature of the outer loop that the outer
loop takes a parameter apart. Thus the inner loop gives the fields to the
outer loop and builds no box.

The growing inliner copies a large `INLINE` value only where the site
policy finds the copy useful (see "Inline pragmas" below). Thus a call of
such a value can stay a call that builds a box for each argument. The first
run does not split the value. Before the growing inliner, the body often
still calls the class methods that take the parameters apart. After the
growing inliner, the body takes them apart. The late run splits the value, and the
round of the growing inliner in phase 0 copies the small wrapper at each
call. The worker keeps the pragma of the value, so the inliner decides each
copy of the worker as it decided each copy of the value. A small worker
can thus be copied into its wrapper again.

The first run already split a function without a pragma when it could.
Thus the late run splits such a function only for a nested constructed
result or for a constructed sum result (see below).

On the `snappy-roundtrip` benchmark at `-O2`, `Snappy.copyOverlap` is
`INLINE` and has four parameters. It stayed a call with three `I#` boxes at
each of its three calls in the decoder loop. With the late split, the calls
give `Int#` fields to the worker. The run allocates 232.0 MB in place of
241.8 MB (4.0% less), and runs 3.885 G instructions in place of 3.896 G.
The split costs code in one place. The late run also splits `showsPrec` of
`Show IOException`, which the dictionary keeps as a value. Thus the
wrapper and the worker both stay, and each example program has 468 more
bytes of code.

An `INLINE` value with a stable unfolding does not split in the late run,
because the inliner of phase 0 copies its unfolding. The local run comes
after that inliner, and no later pass reads an unfolding. A call of an
`INLINE` value that is still there stays a call. Thus the local run also
splits each `INLINE` value that another value still calls, and puts a copy
of the wrapper at each call.

The local run splits the top-level function first, and then the local
functions in its worker. A copy of the wrapper of a join point in a tail
would hide the constructor from the split of the top-level function. The
join points of a function do not split for their results. The function
returns such a result as it is, so a copy of the wrapper in a tail would
only build the product again.

The benchmark `aihc-parser-stackage-v1` parses 1,240 modules at `-O2`. Its
layout functions `closeBeforeToken`, `openPendingLayout` and
`layoutTransition` are such `INLINE` values. Each one returned a boxed
pair or triple for each token. With this split, the benchmark allocates
2,813.8 MB in place of 2,864.7 MB (1.8% less).

### Constructed sum results

A function has a constructed sum result when its result type has two to
four constructors, such as a `Maybe`, and every tail of its body is one of
them. A tail can also be an absurd case, a call of a join point, a
recursive call, or a call of another function with the same constructed
sum result. The worker returns an unboxed sum with one alternative for
each constructor. The payload of an alternative is the field itself when
there is one, and an unboxed tuple of the fields otherwise:

```text
name = λn k. case n of I# 7# -> Nothing; _ -> Just k

$wname = λn k. case n of
  I# 7# -> Sum2_1# Tuple0#
  _ -> Sum2_2# k
name {-# INLINE #-} = λn k. case $wname n k of
  Sum2_1# _ -> Nothing
  Sum2_2# a -> Just a
```

A field of a constructor is lazy, and the payload is lazy too. The worker
returns the fields of a product, such as the pair in `Just (a, b)`, only
when every tail with that constructor builds the product. The rules for
such a field are the rules of a nested constructed result.

A top-level function can call another one in a tail. Thus the pass finds
the constructed sum results of the whole program as a greatest fixpoint.

The split is useful only where a case takes the result apart. At another
use, the wrapper only builds the constructor that the function built.
Thus the pass splits a function for a sum only when every use is a call
whose result goes to a case. A tail call gives its result to the case of
the caller, so the pass follows the tail calls. A split of each function
with one such call made MicroHs 4.5% larger, and its self-compile ran 2.0%
more instructions.

The first run does not split for a sum. Its workers would hide the
constructors from the inliner. The late run and the local run do it, at
`-O2` only. At `-O1`, the self-compile of `aihc` allocated 0.7% more with
these splits. The compiler that it made allocated 1.2% less, but its run
time did not change.

With this split, the `aihc-parser-stackage-v1` benchmark at `-O2`
allocates 2,683.7 MB in place of 2,691.4 MB (0.3% less), and its code is
0.1% smaller.

### Limits

The pass does not split:

- a top-level function in a recursive group of more than one value;
- a function with a `NOINLINE` pragma, or that a rewrite rule names;
- in the first run, a function with an `INLINE` pragma;
- in the late run and the local run, a top-level function without an
  `INLINE` pragma. The exceptions are a nested constructed result in the
  late run, and a constructed sum result in the two runs;
- a function whose lambdas are not type lambdas followed by value lambdas;
- a parameter of a type with more than one constructor, an existential
  type or an equality, a class dictionary, or a constructor with a lifted
  strict field or with no field. A worker could not show that a lifted
  strict field is evaluated when it builds the value again, and it would
  take every method of a dictionary as a parameter;
- a parameter of a type with more than `maxWorkerArguments` (10) fields,
  unless the body uses the parameter only to take it apart. The worker would
  build the record again for each other use;
- a result of a type with more than `maxWorkerArguments` fields.

On the `sha-digest` benchmark at `-O2`, the pass took the run time from
20 ms to 10 ms, the allocation from 59 MB to 43 MB, and the program object
from 2.29 MB to 1.66 MB. The program objects of the examples became 1.5%
to 8.6% smaller. The argument side alone gave no change in run time and
52.7 MB of allocation.

A copy of a wrapper gives a case on the call of the worker,
`case $wf x as r of _ -> I# r`. When the worker is a safe primitive
call, the case is `case x +# y as r of _ -> I# r`. In an argument of an
application, such as an argument of `(:)`, that case is a thunk, where
`I# (x +# y)` is a constructor whose primitive call `bindLazyPrimitives`
binds in front of the application. The simplifier therefore makes such an
argument the constructor with the call as its argument. Before that rule,
the examples allocated up to 3.4% more with constructed results than
without them. The rule applies to arguments only: applied to every such
case, it changed the inlining of the block functions of `sha-digest` and
made it allocate 8% more.

A constructed result with one lifted field is not returned as the field,
because the wrapper would evaluate it (see above). The first version of
the pass did return it, and so evaluated the lazy field of a constructor
such as `Box` too early.

The report gives the number of workers, the number of parameters they
take as fields, and the number of workers that return fields. The fixtures are the `worker-wrapper-*.yaml` files; a
`worker-wrapper` entry in `passes:` runs the first run, and
`worker-wrapper: late` runs the late run. `worker-wrapper: local` runs the
local run. `late-sums` and `local-sums` run them with the splits for sum
results.

## Specialisation

`PassSpecialise` is `Aihc.Fc.Specialise`. The type checker generalizes a
local function that has no signature, so a loop in a `where` clause that
uses a class method gets a type parameter and a dictionary parameter:

```text
go : ∀a. $Dict$Storable a → ForeignPtr a → [a] → IO ()
go = Λa. λ$d. λp. λxs. ... $d ... go @a $d p' xs' ...

go @Word8 $fStorableWord8 p xs
```

Each recursive call passes the parameters on unchanged, and the call from
outside gives a constant dictionary. The method selection in the body
stays a selection from a parameter, which is an unknown call at each
iteration, and the lowered loop builds a partial application for it. The
pass copies the function once for each distinct static prefix that its
calls give, with the prefix in place of the parameters:

```text
$sgo : ForeignPtr Word8 → [Word8] → IO ()
$sgo = λp. λxs. ... $fStorableWord8 ... $sgo p' xs' ...

$sgo p xs
```

The dictionary is then a known constructor in the body, and the case of
known constructor in the simplifier resolves the selection to the
instance method, which the inliner copies or calls directly.

A local function without recursion gets the same copies. The type checker
generalizes it in the same way. When it is too large to inline at each
call, its body otherwise keeps the dictionary parameter, and each step of
an inner loop in it calls the methods of the dictionary as unknown
functions. The register allocator had such functions over `MArray`: each
step of its loops built a thunk, a closure, and a boxed `Int`.

The static prefix of a binding is its leading type parameters and the
value parameters that follow them while their type is a dictionary, an
application of a `$Dict$` type constructor. A binding is specialised when
all of these hold:

- It is alone in its group, recursive or not.
- It has at least one dictionary parameter. A copy at a type alone
  changes no code.
- Every recursive call in its body gives its own dictionary parameters,
  and the type variables that the types of these parameters mention.
  Polymorphic recursion that gives a different dictionary stays. A type
  variable that only the recursion changes stays a type parameter of the
  copy (see below).
- Every call from outside gives the whole prefix, and every name in that
  prefix is in scope where the binding is. A dictionary that a case
  between the binding and the call binds, such as the dictionary of an
  existential constructor, cannot move to the binding, and such a binding
  stays.
- The calls give at most `specialisationLimit` (4) distinct prefixes.

A finger tree has polymorphic recursion, but its dictionary is static:

```text
foldMapTree : ∀a. ∀m. $Dict$Monoid m → (a → m) → FingerTree a → m
foldMapTree = Λa. Λm. λ$d. λf. λt. ... foldMapTree @(Node a) @m $d g middle ...
```

The copy keeps the type parameter that the recursion changes, so each
recursive call gives it a type:

```text
$sfoldMapTree : ∀a. (a → Any) → FingerTree a → Any
```

Each copy gets the name of the binding with a `$s` prefix and the type of
the binding at the types of its prefix, without the dictionary arrows.
A dictionary argument that is trivial goes into the copy as it is; any
other goes into a let before the copy, so the copy does not build it
again on each iteration. The original binding has no call left and goes
away. The report gives the number of bindings, of copies, and of calls
that now name a copy.

The pass copies local bindings only. A top-level overloaded function that
a module calls with a constant dictionary gets no copy from this pass;
the inliner copies it into the caller when its policy permits, and the
pass then copies the local loop that the copy exposes.

## Liberate case

`PassLiberateCase` is `Aihc.Fc.LiberateCase`, after the liberate-case pass of
GHC. A loop can take apart a variable from outside the loop in each step. The
code before the loop cannot do this evaluation, because a loop without a step
must not evaluate the variable. The recursive call comes after the
evaluation, so the pass puts a copy of the loop around that call:

```text
go = λk. case k >=# n of { 1# -> r; _ -> case t of I# v -> ... go (k +# 1#) }

go = λk. case k >=# n of { 1# -> r; _ -> case t of I# v ->
       rec go' = λk. case k >=# n of { 1# -> r; _ -> case t of I# w -> ... go' (k +# 1#) }
       in ... go' (k +# 1#) }
```

The simplifying walk after the pass removes the case on `t` in the copy. Thus
only the first step evaluates `t`.

- The loop must be the only member of its recursive group. Its right-hand side
  has at most 500 nodes.
- All calls of the loop in its body must be tail calls, or the loop must take
  at least two free variables apart. A copy can cost a closure, and a loop of
  a few steps does not get this cost back from one evaluation.
- Each case on the path to the recursive call must have the call in one
  alternative only.
- The pass visits the inner loops first and copies each loop one time.

Only the `-O2` plan runs it, after `PassUnroll` and before
`PassCallPatterns`, because the copies make the code larger.

## Call-pattern specialisation

`PassCallPatterns` is `Aihc.Fc.CallPattern`, after GHC's SpecConstr. A loop
can take a boxed parameter that it does not always evaluate, so the
worker/wrapper split, which needs a strict parameter, leaves the box. When
every call of the loop gives a constructor in that position, the pass copies
the loop with the fields of the constructor in place of the parameter, and
the calls name the copy:

```text
go = λx n. ... c x (go (case x of W64# s -> W64# (f s)) (n -# 1#))
go (W64# s0) 64#

$sgo = λs n. let x = W64# s in ... c x ($sgo (f s) (n -# 1#))
$sgo s0 64#
```

- An argument counts as the constructor when it is the constructor
  application, a case on a parameter of the copy that is that constructor,
  or a case or a strict let around such an argument whose scrutinee is a
  safe primitive call. A field of an unlifted type must be a safe primitive
  call or trivial. Thus no call evaluates anything earlier than before.
- A position is specialised only when every recursive call gives the
  constructor there, so that the copy calls only itself, and when a call
  from outside the loop gives the constructor in every specialised position.
- A local loop that is the only member of its recursive group gets at most
  one copy. The original stays when a use of it remains.
- The rewrite of an outer loop can show the constructor in a call of an
  inner loop, after the simplifier reduces the cases on the parameter that
  the copy builds again. So the pass runs in at most `callPatternRounds`
  rounds, with a simplifying walk after each round that changes the program.
- The copy can give a constructor to a local function that the loop calls,
  where the original gave it an unknown parameter. The simplifying walk of
  the pass copies a local function at such a reducing site within the site
  limit of `growPolicy` (see "Local functions" below). No inliner walk
  follows the pass, so without this the call stays.

- A strict field gives an argument such as `case x of _ -> Box x`. When `x`
  is lifted, the case stays in the argument, and the argument does not count
  as the constructor. The parameter is lazy, so a call that evaluates `x`
  could run a computation that never ends.

The `-O1` and `-O2` plans run it at the end of the growing phase. In
`snappy-roundtrip` it copies the fused loop over the block index and then the
loop of `take` over `iterate`, and the 722,752 thunks of the seeds go away.

### Patterns of the recursive calls

`PassRecursivePatterns` is `Aihc.Fc.RecursivePattern`. `PassCallPatterns`
starts from the first call of a loop, and it copies only local loops with a
parameter that has one constructor. This pass starts from the recursive
calls. It copies local and top-level functions, and the type of the
parameter can have more than one constructor:

```text
ins = λt. case t of One a -> ins (Node Nil a Nil); Node l a r -> ...

ins = λt. case t of One a -> $sins Nil a Nil; Node l a r -> ...
$sins = λl a r. ...
```

- Only a call in the recursive group asks for a copy. A call from outside
  runs one time for each loop, so its constructor costs little. Such a call
  uses a copy that exists.
- A function gets one copy, for the first pattern that the walk finds. A call
  uses the copy when it gives each constructor of the pattern.
- A position counts only when the body takes the parameter apart with a case
  on a constructor.
- A case in a thunk or in a closure counts only for a constructor with one
  field, and only when no use needs the full value. The thunk captures the
  parameter as one pointer. In a copy, it would capture each field, and the
  box that the copy builds again. In the parser that `happy` makes, such
  copies allocated 1.6% more.
- A function larger than `recursivePatternSizeLimit` gets no copy.

Only the `-O2` plan runs the pass, before its last demand analysis. When
MicroHs compiles itself, it allocates 1.4% less, and its text is 1.2%
larger. `lookup` and `insert` of its integer map give most of the gain.

### Constant arguments of a top-level call

The simplifier also specialises a saturated call of a top-level value at
its constant arguments: type arguments without type variables, and
constructors without fields. It simplifies the body of the value once with
these arguments in place of its parameters. When the result is not larger
than the call, the call becomes the result, applied to the other
arguments. A recursive value is never inlined, but such a call can make it
small. The hints of `megaparsec` merge with `union hs Tip`, and the body of
`union` with `Tip` reduces to `hs`. The lazy argument is then a variable,
and no thunk is built. A constructor under a cast to its own type
constructor, as a newtype round trip gives, is the constructor at the type
arguments of the cast.

The walk keeps the result for each value and pattern, and does not
specialise again inside a specialisation. Only a value without a pragma,
or with an `INLINABLE` pragma that is always active, is specialised, and
not a value that a rule names. The body must not be larger than
`callPatternBodyLimit`.

## The inliner

The inliner walks the values from the leaves of the call graph to the
roots, as the non-recursive inliner of MLton does. At a use of a
non-recursive value it decides the site from what it knows about the body
and the arguments, as GHC's `callSiteInline` decides from an unfolding.
When the policy accepts the site, it puts a copy of the body in place and
simplifies the copy once, in the position it lands in. No copy is made for
a site that is rejected, and no copy is thrown away: the sites inside a
copy are decided when the walk reaches them, with the same rule, and a
decision is never revisited. A value that nothing uses after a round is
dropped, unless it is a root.

The earlier inliner made the copy first, simplified it, measured the
result, and reverted the site when the policy rejected it. A rejected site
inside a trial copy was tried again inside every trial copy of every site
around it, and once more in the original when the outer site was reverted.
The `Get` reader of the SHA message schedule, a chain of eighty `>>=`, made
1.4 million trial copies for 33 sites, and the shrinking inliner took 69 of
the 85 seconds of the `sha-digest` build. The decision before the copy
takes that pass to under four seconds.

### The policy

Every decision is local. A site is accepted or rejected from the callee, the
arguments at that site, and the value the site sits in. No decision depends on
what the walk did to any other value, so the result of one value is stable
under edits to unrelated values, and any single decision can be read off a
dump of the program.

`Aihc.Fc.Inline.InlinePolicy` has seven knobs:

| Knob | Meaning |
| ---- | ------- |
| `policyCalleeLimit` | The largest body that is a candidate. A larger value is never copied, whatever the site. A value used once is copied whatever its size, because the copy replaces the value. |
| `policySiteLimit` | The largest growth one site may cause, after discounts. Zero means a site is taken only when the program does not grow. |
| `policyFunctionArgumentDiscount` | What a site earns for each argument that names a function the callee applies. The saving is a closure not allocated and a call made direct, which no size of the result shows. |
| `policyValueGrowth` | How far one top-level value may grow in the pass, as a percentage of its size when the pass began. |
| `policyValueSlack` | Nodes every value may grow by in the pass, whatever its size, so that a small value can still take one useful copy. |
| `policyRequestedSiteLimit` | The largest growth a site of an `INLINE` value within the callee limit may cause without a charge to the allowance of the value it lands in. A larger requested copy is decided like a measured site. |
| `policyProjectionSiteLimit` | The largest growth a site of an `INLINE` value may cause without a charge to the allowance when it gives a projection, such as `const`, to a parameter that the callee calls. The callee limit does not apply. |
| `policyReducingSiteLimit` | The largest growth a strong reducing site of an `INLINE` value may cause without a charge to the allowance, with the copies inside it. The callee limit does not apply. |

`shrinkPolicy` sets the callee limit to 80 and every other limit to zero, so
a requested copy goes free only when the program does not grow.
The callee limit reduces work on large copies that the site rule would reject.
A removable value bypasses this limit when its copies together replace it.
`growPolicy` is the speed policy. Its numbers are in the code.

### The estimate

A site is decided from the growth its copy is expected to cause, which
`Aihc.Fc.Simplify.Site.estimateGrowth` computes from the body and the arguments
without a copy:

- The copy is the body less the lambdas the arguments remove. A case in
  the body on a parameter that gets a known constructor or literal selects
  its alternative, so the copy counts that alternative alone, with no case
  and no other alternative (`Aihc.Fc.Size.exprSizeWith`). An argument is
  known when it is a constructor application, a literal, a constructor, a
  known top-level value such as a dictionary, or a local binding of a
  constructor application.
- Each argument that is not trivial is bound by a let, except one that the
  copy consumes. A constructor application given to a parameter the body
  scrutinises goes with the case that selects on it, and only its fields
  that are not trivial are bound. A function given to a parameter the body
  calls once lands on its arguments, so the let, the lambdas and the call
  go, and the lets around such a function float out of it first.
- The call the copy replaces comes off, and so does the function argument
  discount of the policy.
- When every tail of the body is a known constructor or a literal and the
  site is the scrutinee of a case, or in the tail of a copy made in the
  scrutinee of a case, that case resolves in each tail. The case and its
  alternatives come off, and each tail becomes the alternative it selects.
  The copy keeps the alternatives of the case for the sites in its tails,
  and a part of the copy that is not in its tail, such as an argument or
  the right-hand side of a let, sees no case.

The estimate is a lower bound on the saving in most cases: a case on a
field of a known constructor, on the case binder of an alternative, or on
the result of a consumed function is not followed. The size is
`Aihc.Fc.Size.exprSize`, which follows the code the CPS conversion of GRIN
makes: a case in bind position copies its continuation into each
alternative, so a case whose scrutinee has several tail leaves counts its
alternatives once per leaf.

A taken site charges the allowance of the value it lands in with the
growth its copy measured after the one simplification, not with the
estimate, less what the sites inside the copy paid, so that a copy is
not charged twice. A site that the policy takes free of the allowance
adds its growth to the limit of the value instead. An estimate that was
too low can therefore take the allowance below zero, which rejects the
measured sites that follow in the walk, and the value grows back to its
limit at most in a later round. The shrinking policy takes a measured
site only at an estimated growth of zero or less, and a copy whose
estimate was low can still grow the program by a few nodes, so the
bound of that policy holds in practice and not as a rule.

What the estimate changed on the `sha-digest` benchmark: the `-O2`
executable builds in 17 seconds in place of 85, and its program is 7%
smaller, 1.14 MB in place of 1.22 MB. The `-Os` executable builds in 3
seconds in place of 5 minutes, and its program is 6% larger, 1.45 MB in
place of 1.37 MB. The
measured decisions compared a scrutinee site against a fallback whose
size the CPS-aware metric multiplied by the tails of the copy, so they
took a chain of calls of the arithmetic of a boxed word apart into
unboxed arithmetic wherever a case took the result apart, whatever the
node count said. That is more nodes and less object. The estimate
follows the node count, so at `-Os` such a chain stays calls. A site
limit for reducing sites of two nodes recovers a third of the
difference, and a larger one makes the object grow again, because the
copies land in scrutinee positions that the CPS conversion multiplies.

A value that is copied at every use and then dropped is exempt from the
callee limit and from the growth of the value it lands in: the copies
together are no larger than the value, so the program shrinks whatever the
value's size.

Such a copy can still add code to its context: a case in bind position
gets a copy of its alternatives at each new tail leaf. Only this extra
growth must fit the allowance. An earlier version compared the sum of the
growth of the copy and the extra growth with the allowance. Thus a value
with one use could stay a call. In `aihc-parser-stackage-v1`, the scanner
step `scanOneToken` has one call, and it returned a `Just` of a pair for
each token. With the correct check, the call goes away, and the benchmark
allocates 2,717.3 MB in place of 2,813.8 MB (3.4% less).

A site reduces when it gives a known constructor to a parameter that the
callee scrutinises. In the copy, the case on the parameter selects its
alternative, and when the callee returns a constructor, the case of the
next call on the result selects its alternative too. A chain of such calls
becomes straight-line code, with no call, no case, and no constructor
between the steps. No size of the result shows that saving, so a reducing
site is free of the allowance of the value it lands in. There are two
strengths of reduction:

- A strong reduction gives a constructor application, an expression whose
  every tail is one, or a variable that names a known top-level value,
  such as a dictionary. The copy removes an allocation or selects the
  methods of a dictionary.
- A weak reduction gives a local variable that holds a known constructor,
  such as the case binder of an alternative. The copy removes only the
  case.

The rules are:

- A reducing site that is not unconditional is taken when its growth, with
  the copies inside it, is within the site limit.
- A strong reducing site of an `INLINE` value is taken when that growth is
  within the reducing site limit, whatever the callee limit.
- The allowance that the copies inside the site took is given back, and
  the limit of the value grows by the growth of the site, so a later round
  does not charge it either. A requested copy within the requested site
  limit also grows the limit of the value.

A weak reduction gets only the site limit because of the `text` package. It
gives `INLINE` functions of about two hundred nodes, such as `mul`, `index`
and `unsafeHead`, a case binder at many sites. When the reducing site limit
applied to those sites, the example of `text` grew by 21% at `-O2` in
System FC nodes. With the site limit, it grows by 2%.

`growPolicy` sets the reducing site limit to 256, the smallest round number
that takes the step of SHA-256 in the `SHA` package. That step is an
`INLINE` value of 124 nodes, and the block function calls it sixty-four
times in a chain, each call on the result of the one before. Each copy,
with the `Word32` arithmetic inside it, grows the block function by about
250 nodes, which no per-value allowance can hold. On the `sha-digest`
benchmark at `-O2`, the rules took the run time from 58 ms to 29 ms and
the allocation from 226 MB to 59 MB, and the program object from 2.04 MB
to 2.30 MB. The program objects of the examples grew by 0% to 5%, and by 8%
for `pretty`. `shrinkPolicy` sets the limit to zero, and the `-Os` objects
do not change.

Why these rules bound the program without a global counter: every accepted
site adds at most the callee limit, every value grows at most to its own
multiple, an exempt copy never grows the program, a requested copy that is
free of the allowance adds at most the requested site limit or the
projection site limit in place of a call of at least two nodes, a reducing copy adds at most the site limit or
the reducing site limit in place of a call, recursive groups are never copied into
themselves, and the round count is fixed. Total growth is bounded by
construction. There is no program budget and no backstop: a program that
grows more than expected is a mis-tuned knob, found by reading the pass
reports, not by bisecting a limit.

The requested site limit is what keeps the bound real. A requested copy
that was free whatever its growth had no bound: the `text` package marks
`==` on `Text` `INLINE`, a parser compared text at eighteen thousand sites,
and each copy of `==` inside a copy of another `INLINE` value went free as
well. The growing inliner made that program six times larger, and the
compile ran out of memory at two gigabytes.

A projection is a function that does no work and gives one of its arguments,
a name, or a literal. Examples are `id`, `const`, and `const f`. When an
`INLINE` callee calls its parameter in a lazy field, the call is a thunk,
and the thunk keeps each argument of the call alive. When the parameter is
a known projection, the copy holds the selected argument in place of the
thunk. The size of the copy does not show this gain. Thus such a site has
its own limit, the projection site limit. The `unordered-containers`
package defines `union` as `unionWithKey` with `const const`, and
`unionWithKey` grows `union` by 778 nodes. Without the copy, the result of
`union` had a thunk for each key that is in both maps, and `unionWith` kept
each such key alive. `growPolicy` sets the limit to 1000. The allowance of
the free sites also bounds these copies.

A callee with a local loop keeps its call when the site does not make the
loop better (`Aihc.Fc.Simplify.Site.keepsLoop`). The copy of such a loop is a
second loop of the same size. The site makes the loop better when it gives a
known constructor or a function to the loop. The function can be a top-level
one or a local one. The rule does not apply to an `INLINE` value.
Its pragma asks for the copy, and the limits of the policy still bound the
copy. The parser of `aihc-parser` has an `INLINE` search for the next visible
token that returns a `Maybe`. With the copy, the parser takes the result
apart without the `Maybe` and without a call.

A call in a lazy field keeps its call when a copy does not help
(`Aihc.Fc.Simplify.Site.boringLazyField`). A copy helps when an argument tells
the callee something: a literal, a constructor, or a function. The function
can be a top-level one or a local one. A parser such as
`MkDone () (Text.dropWhile isBlank rest)` has both parts: `isBlank` is a local
function after the inliner copies the parser, and the call is in a lazy field.
Without a copy of `dropWhile`, the loop calls `isBlank` as an unknown function
with a box for each character.

### Local functions

A lifted, non-recursive local lambda that scrutinises a parameter is a
candidate in the body of its let (`Aihc.Fc.Simplify.Scope.localCandidateEnv`).
Only a reducing site takes a copy, within the site limit and free of the
allowance. Any other call stays a call. The copy of a lambda at a saturated
call does no work twice. When a copy is at each use, the let has no use and
goes.

A binder between the let and a call can bind again a name that the body of
the function uses. A copy under that binder would capture the name, so the
binder removes the candidate (`shadowNames`).

The inliner walks a body that binds such a function, also when the body
references no top-level candidate. The standalone simplifying walk takes
the site limit as an argument. `PassSimplify` gives it zero. The walk in
call-pattern specialisation gives it the site limit of `growPolicy`.

In `snappy-roundtrip`, `toByte` is a local function of the block. After
call-pattern specialisation, the fused loop gives it the box `W64# s` at two
calls, and the function takes the box apart in the lazy field of `W8#`.
Before, the field held a case on the box and the call allocated the box. At
`-O2` the copies took the allocation from 281 MB to 269 MB, the GC time from
206 ms to 182 ms, and the instructions from 6.12 G to 5.65 G. The head of
each cell is still a thunk: the field is the `Integer` path of
`fromIntegral :: Word64 -> Word8`, a case that the simplifier cannot run
early.

### What is deliberately not a rule

- A global size budget. It made a site's fate depend on how much the walk had
  spent before reaching it, so early sites starved later ones and an edit in
  one module changed the inlining of another.
- A budget relative to a separate `-Os` build. `-Os` is a prefix of `-O2`
  instead, so the shrink phase gives the base size for free.
- A ratio backstop over the whole program. It would only ever fire when a
  local rule is wrong, and then it would hide the wrong rule.

## Rewrite rules

A `{-# RULES #-}` pragma reaches System FC as a `DeclRule`: the rule's type
binders, the dictionaries of its constraints, and its pattern variables, the
shared type of its sides, and the two sides as expressions (`docs/system-fc.md`).
The simplifier fires rules, in `Aihc.Fc.Simplify.Site.fireRule`, and the matcher
is `Aihc.Fc.Rules`.

- A rule is tried at an application whose head names the head of its
  left-hand side, after the arguments are simplified and before the head is
  inlined, so that a rule written for a function sees its calls. Because the
  inliner simplifies every copy it makes, rules fire on inlined code too.
- Matching is first-order and syntactic, modulo the names of binders both
  sides bind in the same place. Type binders of the rule match the type
  arguments; a ground type of the pattern is compared up to synonyms. No
  beta reduction or eta expansion is attempted. An application may give the
  head more arguments than the left-hand side names; the surplus applies to
  the result.
- A pattern variable never takes an expression that names a variable the
  application binds inside the part being matched, as in GHC, because that
  variable would escape into the right-hand side.
- The right-hand side is copied with fresh binders, instantiated, and
  simplified again in place. Each walk over one body fires at most
  `ruleFuel` rules, so a looping pair of rules stays finite.
- A rule fires only in the phases its activation names: `[n]` from phase
  `n` down to 0, `[~n]` before phase `n`, `[~]` never. `Aihc.Fc.Rules.ruleTable`
  selects the rules of a pass.
- A value a rule names is a root of the inliner: it is never dropped while
  the rule may still put it in place.
- Every pass report counts the rules it fired; `--verbose` prints it.
- A template that is an eta-expansion of a binder, `Λb. g @b` or `λx. g x`,
  is matched eta-reduced: the desugarer expands a binder passed at a
  polymorphic or a function type, and the source meant the binder alone.
- The inliner binds the arguments of a copy to lets, so an argument often
  arrives under lets: `foldr k z (let x = e in build g)`. When no rule
  matches the arguments as they are, the lazy lets at the front of each
  value argument come off, with fresh binders, and the rules are tried
  again. A rule that then matches fires, and the lets go around the result,
  as in GHC's Note [Matching lets]. A strict let stays where it is.

### List fusion in the core libraries

`GHC.Base`, `Prelude` and `GHC.Enum` carry GHC's foldr/build scheme: a
producer (`map`, `filter`, `++`, an `Int` range) turns into its `build` form
in phase 2 by a `[~1]` rule, `foldr` over a `build` fuses there, and from
phase 1 a `[1]` rule turns what did not fuse back into the plain function.
Two things differ from GHC:

- Each producer also has a `[1]` rule from its `build` form straight back to
  the plain call (`"map/build"`, `"filter/build"`, `"++/augment"`,
  `"enumIntFromTo/build"`), so the round trip does not depend on `build`
  being inlined, which a size-bound pass or the `-Os` plan may not do.
- `foldr` takes all three arguments in its head, so that a consumer written
  as a partial application, `sum = foldr (+) 0`, has the arity of its type
  and is copied at its calls. The arity pass reads arity from the body, and
  GHC's `foldr k z = go` gives it arity 2.

`foldl'` on a list is a consumer too. In phase 2 the rule `"listFoldl'"`
makes it a `foldr` whose result is a function of the accumulator, with the
step `foldlStrictFB`, as GHC's `foldl'` is. A producer then gives each
element to the step, and no list exists. From phase 1 the rule
`"listFoldl'/list"` turns a fold that did not fuse back into the loop
`listFoldlEvaluated`, which is `INLINE` with a local loop, so each call has a
loop with its own step function. Two parts of the optimizer make the fused
form a loop of two arguments:

- The result of the fused loop is a function that each caller applies one
  time. The one-shot analysis of the arity pass accepts a local function
  that a path applies or returns as the result (`Aihc.Fc.Arity`), so the
  loop takes the accumulator also after work that is not cheap.
- A step can reach a loop as a local partial application,
  `let c = foldlStrictFB k`. The simplifier makes each call of such a
  binder a call of its function (`spLocalPartials`), which the inliner
  copies.

An alias, such as the instance method `enumFromTo = enumIntFromTo`, must
stay an alias for the rules of the name it stands for to fire at its uses.
Thus the arity pass does not eta expand a trivial body, as in GHC's Note
[Do not eta-expand trivial expressions]. An expansion made such a method a
function: the `[~1]` rule of `enumIntFromTo` fired inside it, the inliner did
not copy it into a large caller, and a `foldr` over `[x .. y]` never met the
`build`.

Rules are matched in the program the pass is given. At the per-module scope
that is the module's own rules; at the whole-program scope it is every rule
of every module, which is what makes rules from a library fire in a program
that uses it. Per-module firing of imported rules waits on the same import
facts as "-O1 in import order" below.

### Inline pragmas

A top-level value and an instance method carry their `INLINE`, `INLINABLE`
or `NOINLINE` pragma into System FC as the `valInline` of the `ValDecl`
(`inline [2]`, `inlinable`, `noinline [~1]` in the text form). The inliner
reads it per phase, with the activation read as a rule's is:

| Pragma | In the phases the activation names | In the other phases |
| ------ | ---------------------------------- | ------------------- |
| `INLINE` | a candidate whatever its size; within the callee limit, copied at each admitted site whose growth is within the requested site limit, whatever the allowance; at a strong reducing site, copied when the growth is within the reducing site limit, whatever the allowance; otherwise the site policy decides each copy | never copied |
| `INLINABLE` | the usual policy | never copied |
| `NOINLINE` | the usual policy | never copied |
| none | the usual policy | the usual policy |

A plain `NOINLINE` names no phase, so the value is never copied (the text form
leaves its `[~]` unsaid); a plain `INLINE` names every phase.

GHC copies an `INLINE` value at every saturated call whatever the growth.
`growPolicy` does the same for an `INLINE` value within the callee limit
when the copy costs at most the requested site limit, ten nodes. Such a
site does not charge the allowance of the value it lands in, so the other
sites of that value keep their room. The sites inside the copy still charge
it. The core libraries mark the small wrappers `INLINE`: `(.)`, `thenIO`,
`bindIO`, `returnIO`, and the `Monad IO` methods. Without the pragma, a
large value such as `bufWrite` used its allowance before it reached them,
and `>>` and `(.)` stayed calls and partial applications.

Three things differ from GHC:

- The site rule decides which sites are admitted. A call that gives every
  parameter is admitted, and so is a partial call with an interesting
  argument. System FC does not keep the arity of the left-hand side apart
  from the lambdas of the body, so `(.) f g = \x -> f (g x)` has arity three.
  A partial call is also admitted when the copy is at most one unit larger
  than the call. The lambda of the copy holds the same values as the
  partial application, and in the copy the body sees its arguments. Thus
  the continuation `cok . f` of a `megaparsec` parser is `λx. cok (f x)`,
  and no call of it builds a thunk of `f x`. A value that the left-hand
  side of an active rule names keeps its partial calls, so that the rule
  still matches them.
- A larger `INLINE` value is only a candidate, and the site policy decides
  each copy. The `text` package marks large functions `INLINE`, and
  honouring them GHC's way made its example two and a half times larger at
  `-O2`. A strong reducing site of such a value is the exception, within
  the reducing site limit. A call that stays a call does not keep its
  boxed arguments: the late worker/wrapper split takes them off (see
  "Worker/wrapper").
- A copy of a small `INLINE` value that grows the site by more than the
  requested site limit charges the allowance like a measured copy. The
  growth of a site counts the free copies inside it, so a chain of
  `INLINE` values stops where it grows past the limit.

An `INLINE` value is a template: its body is what every call gets in the
phases its pragma names. So a use inside it counts once more for each call
of the template, and a value whose one use is inside a template with many
calls is not copied into it as a value with one use. Without this rule the
shrinking pass copied the refill loop of `binary` into `readN`, and the
round of phase 0 then copied the loop at each of the 48 word reads of a
SHA block. A template with no call, such as an exported wrapper, adds
nothing, so its worker still folds back into it. Measured copies into a
template are decided like any other: the template's own body is what its
direct calls run, so it is optimised like every value, and a copy of it
carries only what its allowance admitted.

`shrinkPolicy` sets the requested site limit to zero, so it keeps its invariant
below, and an `INLINE` value that it rejects stays a call. This is what lets a rule beat the inliner to a
call: `NOINLINE [1] f` keeps `f` a call through phase 2, where a rule on
`f` fires, and lets the growing inliner copy it afterwards. `CONLIKE` is
read and ignored. A recursive value is never copied whatever its pragma.

## Heap points-to analysis

`Aihc.Grin.PointsTo` is the heap points-to analysis of Boquist's GRIN
thesis, in the inclusion-based form of Andersen's analysis. It runs on the
GRIN of a whole program, after lowering and before the CPS conversion.
`Aihc.Cli.Install.Backend.optimizeGrinPointsTo` runs it when the plan sets
`planGrinPointsTo`, and it prints one report line under `--verbose`.

The analysis finds the heap locations that each pointer variable can point
at. A location is a `store`, a binding of a `store-rec`, one shape of
partial application that an `apply` site makes, a global, or the shared
object of a nullary constructor. Each location holds one node, from its
creation, so no trigger has to see a location a second time. The analysis
also finds the node of each location and the
locations of each field. Two locations stand for objects that the program
cannot see: one that can be a thunk, and one in weak-head normal form. A
value that a foreign call or a primitive without a model gives is one of
them. A value that goes to such code, and each public global, escapes: the
unknown code can read, apply, and evaluate it.

`primitiveEffects` lists the primitives with a model. A `MutVar#`, an
`MVar#`, a `TVar#`, and a boxed array are cells: a read gives only the values
that the program put there. A weak object has three such fields. The runtime
evaluates and applies the action of `fork#` or of a mask primitive, and it
raises the exceptions of `killThread#` and `aihcSetDeadlockException#`. Add
a primitive with pointer arguments to this list when you make it. Without a
model, its arguments escape, and that makes many sets unknown.

`Constraints` makes the constraint graph. A parameter, a result, and a field
are each a set node. A copy is an edge. `eval`, `apply`, `case`, and `fetch`
are triggers on the set node of their operand. A variable with one input has
no set node of its own: it is the set node of its input.

`Solver` finds the sets on all capabilities. The set nodes are in 16
partitions, and the solver works in rounds. A round has three phases:

1. Merge: each partition adds the locations of its messages to its sets.
2. Spread: each partition gives the new locations of its sets to the
   successors and to the triggers, as messages.
3. Link: each partition adds its new edges. The new successor gets the full
   set as a message.

In a phase, a partition writes only its own data, and it reads only data that
no partition writes in this phase. It reads the messages in the order of the
partitions. Thus the result does not depend on the number of capabilities or
on the time of each thread. The number of partitions is a constant for the same
reason. Between the phases, one thread merges cycles and makes the set nodes and
the locations that the triggers request.

All data of the solver is in arrays of numbers. A message has the position of
its locations and no copy of them. The collector does not read the arrays, and
the threads share them without a promotion.

A set node that gathers more than `widenLimit` locations (512) joins one
large node, which has the union of all such sets. The locations of the large
node do not escape. All operations of one kind on the large node share one
trigger. An apply site of the large node does not see each location: it
sees each node tag one time. The sets of such variables, copied along every
edge, held the memory of a large whole program: a parser that passes closures
through continuations ran the compiler out of memory at two gigabytes before
the limit existed.

The analysis refuses a program that has an explicit `update`, because an update
can change a value node into an indirection.

The rewrites are:

| Rewrite | Condition |
| ------- | --------- |
| Remove a case alternative | No location of the scrutinee holds its constructor. |
| Replace `eval x` with `x` | Each location of `x` holds only nodes in weak-head normal form. |
| Replace a saturated `apply` with `fetch` and `call` | Each location holds the same closure tag, and the argument and result layouts match. |
| Replace `eval` with `eval-once` | Each thunk that `eval` can enter is single-entry, and its function gives a value in weak-head normal form. |

The pass can join consecutive applications of a known closure into one
call. Each intermediate partial application must occur only as the next
callee. The pass preserves logical argument groups, including empty groups
and groups with several values. It fetches captured fields from the original
closure. It does not cross an evaluation or effect. An oversaturated call
keeps the application of its remaining arguments.

A thunk is single-entry when its location is not shared. A location is
shared when a variable that points at it has two uses, when a shared or an
escaped node holds it in a field, when it is a static object, or when it is
the result of a shared thunk. Alternatives count as the largest use of any
one of them. A case binder and the binders of a default alternative are
other names for the scrutinee. A program that calls `aihcControl0#` gets no
single-entry evaluations, because a captured continuation can resume an
evaluation more than one time.

Each rewrite removes code or replaces a runtime dispatch with a direct
jump. An `eval` that CPS would change into `if-whnf` and a continuation
frame goes away completely. Thus the analysis runs at `-Os` as well as at
`-O2`. After the rewrites, the program gets the normalization, the
simplification, the sweep, and the renumbering that lowering gives it.

The report line gives the time of the analysis and of the rewrites, the
number of solver iterations (the number of times that a set node had new
locations), the numbers of variables, set nodes, locations, shared
locations, single-entry thunks and widened set nodes, and the number of
rewrites of each kind.

The fixtures are in `compiler/grin/test/Test/Fixtures/grin-points-to`. The
shared evaluation fixtures that name the `grin-points-to` evaluator also run
as whole programs with the rewrites, in the GRIN interpreter. The interpreter
marks a thunk that a single-entry evaluation entered, and a second evaluation
of it fails. A fixture that exercises sharing or evaluation order opts in with
`evaluators: [fc, grin, grin-points-to]`.

## Unused parameters

`Aihc.Grin.UnusedParameters` removes the parameters of functions that no code
needs. It runs after the points-to rewrites and the array loop rewrite, and
before the argument bundle rewrite. The normalization and the simplification
that follow it are the same ones that the array loop rewrite needs.

The worker/wrapper pass removes absent parameters in System FC. Parameters
without a use also occur later. Lowering changes the free values of a join
point into parameters. The points-to rewrites then change applications into
direct calls and remove alternatives. A caller of such a function builds each
argument, which can be a thunk or a closure that no code reads.

The pass finds the necessary variables of the whole program. An argument of a
direct call is necessary only when the callee needs the parameter. The same
rule applies to a field of a thunk node or a closure node. The pass starts
with no necessary parameter. Thus, it also removes a parameter that a loop
only gives to its next iteration.

These parameters always stay:

- The parameters of an exported function.
- The parameters of a function that a global names.
- The parameters of a closure that an application supplies.

The fixtures are in `compiler/grin/test/Test/Fixtures/grin-unused-parameters`.

## Identical functions

`Aihc.Grin.Merge` merges identical functions of a GC-GRIN program. It runs
after GC lowering and before the Lir lowering, at each optimization level.
Inlining, CPS conversion, and closure conversion make many functions with the
same code. Examples are a continuation for each call site of an inlined
function, and a closure for each copy of a lambda.

A program that enumerates its thunks and closures also gets the pass before the
enumeration. See `docs/cps-grin.md`.

Two functions are identical when these items are the same:

- The parameters, the result, and the body, after a consistent renaming of
  the variables. A call of the function itself is the same in both.
- The continuation frame kind, whether the function is a continuation, and
  the continuation parameter of the function.

The first function of each group in program order stays. Each reference to
another function of the group then refers to it. A merge can make two other
functions identical, so the merge repeats until a round merges no function.
The pass does not merge an exported function, because another unit can call
it by its name.

The backends make the info tables, the entry code, and the static reference
tables of a function from its name. Thus a merged function also has only one
of each. On `aihc-tc-bench` at `-Os`, the pass removes 1.39 MB (11.9%) of
the executable.

The fixture `compiler/grin/test/Test/Fixtures/grin-gc/merge-identical-functions.yaml`
sets `merge: true`. The harness then runs the pass after GC lowering.

## Invariants

These are the properties the structure is meant to keep. Each is checkable,
and a change that breaks one needs a reason in its pull request.

- A pass at `-O0` exists only if it pays for its compile cost.
- `shrinkPolicy` never grows the program under `programSize`.
- Running a plan twice on its own output changes nothing but local names.
  A rewrite that ping-pongs shows up here.
- A per-module result depends only on that module and the interfaces of its
  imports.
- Every pass has golden fixtures under
  `compiler/fc/test/Test/Fixtures/golden`, run through `passes:` in the
  fixture, in the order a plan would run them. A `simplify` entry may carry a
  phase (`simplify: 2`), and an `inline` object a `phase` knob.

## Not done

- **Nested results of top-level actions.** The pass splits a top-level
  function before the growing inliner only. At that time, the body of an
  `IO` action such as `writeLiteral` of `snappy-hs` still calls `thenIO`
  and `returnIO`, so its tails are not known, and it keeps its boxed
  result. A local loop gets its split after the growing inliner.

- **Faster points-to solving.** The solver does not use more than one
  core. Constraint generation for each function is independent, so it can
  run in parallel. Measure first: the analysis takes about 100 ms
  for the largest example.
- **More precise points-to analysis.** The analysis is not context
  sensitive. In microhs-self-compile, a third of the evaluations use the set
  of the large node.

- **Growth in context.** A site's growth is estimated and measured on the
  copy alone. A copy that adds tail leaves to a strict let or a case
  scrutinee multiplies the enclosing body under the CPS-aware size without
  charging the site. The fix is to measure at the enclosing let or case,
  or to give the CPS conversion a join point for a case in bind position.
- **A size that follows the object.** The CPS-aware size compounds through
  a chain of strict lets, and reports the `sha-digest` program at tens of
  millions of nodes where its object is 1.7 MB. The limit of a value that
  the size inflates is then exhausted whatever its copies cost. A call
  costs its nodes, where the lowered code pays a call sequence and a
  continuation, so the shrinking policy keeps a chain of calls on boxed
  words that the object would rather have as unboxed arithmetic. A size
  that prices a call above its nodes was tried: with two or four nodes per
  call the `-Os` object of `sha-digest` grew, because the callee limit and
  the allowances of the values scale with the same size. A size that
  follows the GRIN of the program, with the limits rebalanced to it, would
  make the per-value allowance mean what it says.
- **`-O1` in import order.** The inliner takes its candidates from the
  program it is given. The DAG mode is a second source of candidates: the
  small bodies that the System FC of an import exports, under the callee
  limit. Nothing else in the plan changes.
- **Offered bodies from the passes of a module.** An interface has the
  bodies of the source. Thus each consumer optimizes each copy of an
  offered body again, and the estimate of a site uses the size of the
  source body. The shrinking policy then rejects a copy that is small
  only after a rule fires in it. A module can publish the bodies that
  its own inliner uses, with their guidance. The optimizer of a consumer
  must then wait for the optimizer of each module below it.
- **Facts of offered values in the simplifier.** The inliner does not
  copy a large offered value that diverges. But the simplifier does not
  know the divergence or the strict parameters of an offered value that
  the program does not declare. It gets them when a later graft makes
  the value a declaration.
- **The dictionary field rule.** A method whose one use is its dictionary
  field is treated as used once and copied unconditionally, which the
  case-of-known rule then selects at every site. The rule should count only
  saturated calls as the uses that make a value unconditional.

## Full laziness

The pass moves closed lifted computations below function parameters to private top-level thunks.
Each thunk has `NOINLINE` to preserve its shared result across later module passes.
Equal expressions in the same pass use the same thunk.
The root of a declaration already has a shared result and stays in place.

Free local term, type, and coercion names prevent a move.
Captured computations stay local because extra captured thunks caused benchmark regressions.
The pass preserves direct-call arity, including parameters under casts.
It excludes unlifted results, function results, explicit foreign calls, and primitive calls whose types contain `State#`.
The state-token check expands type synonyms.
Constructor applications remain with the constant lift pass.
The pass does not evaluate a computation before its original use.

A closed lambda that is an argument or the right-hand side of a let moves to a private top-level function.
A closure of it holds nothing, and a top-level function needs no allocation.
The body of a lambda stays in place, so no function loses a parameter.

Full laziness can increase result lifetime.
Benchmark checks must include heap use as well as execution time.

## Super-specialization

The `-O2` plan runs `PassSuperSpecialise`.
The other levels do not run it.
At `-O1`, each module must make its own copies.
On the compile of the local packages of aihc at `-O1`, the copies made 40% more code.
That compile then used 31% more instructions, and the compiler that the copies gave was only 4% faster.
Thus, the `-O1` plan does not run the pass.

The pass runs on merged System FC after the first small inliner.
It runs before demand analysis and worker/wrapper.
A small inliner follows the pass to remove dictionary projections and direct lambda applications.
The existing local dictionary pass also runs after it.
The pass runs a second time after the first growing inliner and before the top-level specialization.
The growing inliner copies wrappers, such as `differenceWith f` of `containers`.
Such a wrapper gives a new anonymous function to a worker, such as `differenceWithKey`.
The first run cannot see these calls.
After late dictionary cleanup, the plan repeats demand analysis and simplification.
This step evaluates strict arguments that late cleanup exposes.
Common-subexpression elimination, full laziness, and constant lifting then restore sharing.

The pass specializes functions on known dictionary and function references.
It substitutes their actual evidence arguments, without instance resolution or Haskell type checks.
It also substitutes the available type arguments.
It does not make copies for type arguments alone.
Each copy retains its unknown arguments.
The generic function remains available for unknown calls.
Subsequent passes remove unreachable functions.
Dictionary-producing functions remain generic.
Their shared identities let later passes specialize dictionary consumers without duplicate producers.

A cache maps each original function and its static arguments to a copy.
The key omits trailing dynamic argument positions.
Thus, partial applications and full applications can share a copy.
The pass reserves the name before it processes the body.
Recursive calls and mutually recursive calls can then reuse that name.
Calls in each new body can request further copies.

A local copy remains at its call site.
It can capture local functions, runtime values, and existential type variables.
Only copies that call each other go into a recursive group.
Each other copy gets a non-recursive binding, because the inliner does not copy a recursive binding.
The pass gives anonymous functions and dictionary or function applications a local name before specialization.
If the pass does not change a call, the call keeps its original arguments.
Thus, the inliner still sees an anonymous function at that call.
It substitutes references, not arbitrary computations.
Thus, shared dictionary thunks remain shared and evaluation does not occur early.
Unknown existential evidence remains available at runtime.

A dictionary is a known argument only if no parameter or other unknown value decides it.
A copy on a dictionary that a parameter decides cannot select a method.
Such a copy also makes the enclosing function larger.
An inlining candidate, such as a small parser combinator, can then become too large to inline.

The pass excludes functions that rewrite rules reference.
It also excludes functions with phase-controlled pragmas and `NOINLINE` pragmas.
These exclusions preserve the original calls for subsequent phases.

A call in the body of a copy can request a copy of the same function for a different key.
Polymorphic recursion makes such requests, for example a fold over a finger tree that gives `node f` to its recursive call.
The pass makes no copy for such a request, and the call keeps the general function.
Otherwise, each copy requests a copy for a larger argument until a limit stops the chain.
In a test at `-O1`, the growing inliner expanded the nested functions of such a chain in `Data.Sequence.Internal.Sorting`.
That module grew from 26,086 to 624,231 nodes in one inliner round.

A local copy stays at its call site.
In code in continuation-passing style, the argument of a call holds the next call.
Thus, each call can get a local copy inside the argument of the call around it.
The pass makes local copies to a nesting depth of four.
A copy whose static arguments name a copy at that depth keeps the general function.
The demand pass analyzes a local recursive group again for each fixpoint step of the group around it.
Thus, its cost grows exponentially with the nesting depth.
In a test at `-O1`, the derived `Read` instance of a record in `GHC.Stats` gave sixteen nested copies, and the demand pass took more than a minute.

The pass permits sixteen copies per original function across all call sites.
Its total copy budget is the input syntax size, between 256 and 100000 nodes.
The pass does not copy a function that is larger than 2000 nodes.
One budget serves the complete program, and the pass walks the libraries first.
Thus, a few large copies can use the budget before the walk comes to the program.
In the vector scene of `Rasterific`, the copy limit and the budget removed 46% of the instructions and 15% of the text.
A specialization key can contain at most 256 type and reference nodes.
When a limit prevents a copy, the original call remains.
The pass report gives copy, rewritten-call, and budget-rejection counts.

This pass removes known higher-order arguments before closure conversion.
It does not perform general defunctionalization.
GRIN conversion and points-to analysis retain responsibility for residual closures and indirect applications.

## Loop environments and nested fields

GRIN conversion lifts local recursive functions when every use supplies all arguments.
Each direct call supplies the captured values as explicit parameters.
Nested closures also capture those values, rather than a recursive function closure.
Mutually recursive functions share the same capture list.
Functions with partial applications retain their original environments.
This restriction avoids extra argument transfers and larger partial applications.

A recursive group that captures eight variables or more keeps them in one environment node.
The code before the loop stores the node one time.
Each function of the group takes the pointer of the node and fetches the variables at its start.
A continuation frame in the loop then holds the pointer in place of the variables.
A local function in the loop that needs many of the variables also takes the pointer.
A smaller group keeps its variables as parameters, because they fit in registers.
The main loop of the `aihc-parser` lexer captures more than ten variables.

The points-to rewrite also exposes known partial applications as closure nodes.
The GRIN simplifier can remove these nodes when later operations use only their fields.
This rewrite does not move intervening effects.

A closure reads the fields of a known constructor from the constructor when
it uses both, so that it holds the constructor only. A local function whose
every use is a call with all its arguments is not a closure: GRIN conversion
calls it directly. Such a function keeps its fields. A read would keep the
constructor alive at each call, and a loop would build it in each
iteration. In the case conversion loop of `text`, the box of the output
index was built for each character for this reason.

Demand analysis records nested field demands from product cases that every path reaches.
The worker/wrapper pass passes these fields directly and reconstructs products only where necessary.
A field without a demand remains lazy.
New field cases cannot move before state operations.

## State traversal fusion

The list traversal has a specialized `ST` producer.
A pure `foldr` consumer can supply its combination function and initial value directly to this producer.
The producer completes the state operations in their original order.
It returns the fold result lazily.
Thus, an unused result or an exception in the combination function cannot skip earlier state operations.
This rule does not interleave two effectful traversals.

## Bulk array fills

After points-to simplification, the array pass recognizes uniform integer-array fill loops.
Each accepted loop writes one element and increments its index by one.
The store can be in the two branches of the end test, or one time before the test.
All other parameters remain unchanged on the back edge.
The final continuation must not use the index or the comparison result.

Zero and all-one fills can use `setByteArray#`.
Runtime checks establish a nonnegative start, an ordered interval, and an end within the array.
These checks also prevent overflow in the byte offset and byte count.
Other values and invalid intervals use an unchanged copy of the original loop.
The fallback has no additional checks on its back edge.
