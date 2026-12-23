# System FC

Status: complete.
Date: 2026-08-18.

This document records the System FC design.
The code lives in `bin/aihc/compiler/fc/src/Aihc/Fc/`.
The old System FC 1 code is removed.

System FC is a Core language.
It is similar to Haskell.
It has no sugar.
It has no ambiguity.

## Goals

- Put a type on each binder.
- Put no type on a use.
- Use one namespace for types and values.
- Make the text readable for a person.

## Non-goals

- Do not add join points.
- Do not add `INLINE`, demand, unfolding, or linear types.
- Do not add source spans in the first version.
- Do not add an evaluator in the first version.
- Do not add a CBOR schema in the first version.

## Place in the compiler

```text
source
  -> aihc-resolve
  -> aihc-tc
  -> Aihc.Fc.Desugar    -> store .../core.fc (with --keep-core)
```

GRIN lowering is temporarily disabled.

## Key decisions

1. One namespace.
   Collapse the type namespace and the value namespace.

2. Prefix marks are print and parse only.
   The AST stores the Haskell name plus a sort.
   Print `tBool` and `vFalse`.
   Do not store `tBool` as the real name.

3. Name equality uses origin, text, and name class.
   Type constructors and synonyms share the `t` class.
   Values and data constructors share the `v` class.
   So `t[]` is not `v[]`.

4. Types sit on binders only.

5. Local binders are non-recursive or a recursive group.
   A top-level `val` has no recursion mark.
   It may be recursive.

6. A local binder must not hide an outer binder.
   If the text name would hide, print `x{12}`.

7. `pub` means export.
   There is no `external` form.

8. One module file is not standalone.
   Parse accepts free `N.name` after a scope table.
   Later checks load the package or store.

9. Types and kinds are one language.
   `TYPE`, `RuntimeRep`, `Levity`, and `Constraint` are ordinary `GHC.Types` names.

10. The function arrow is `FUN` in the AST.
    `TyFun` always has four arguments.
    `forall` is a pi-binder.
    A later binder type may mention an earlier binder.

11. Print `a → b` when both stored representations are lifted.
    Parse `→` and `->` as `FUN` on `LiftedRep`.
    The arrow names the `LiftedRep` synonym, so it follows the rule of the other names.
    It is `N.→` with the scope of the synonym, or `→` when the short name `sLiftedRep` is unambiguous.
    Print `FUN @r1 @r2 a b` when a side is not lifted.

12. Coercions stay a separate AST.
    First set: `CoVar`, `Refl`, `Sym`, `Trans`, `TyConAppCo`, `AxiomInstCo`, roles, and casts.
    Add a form only when a fixture needs it.

13. Each data constructor has a full GADT type.

14. Classes become `$Dict$Class` data types.
    Newtypes become a type plus a representational axiom.
    Type families become named axioms.

15. Data families become an empty type plus instance axioms.
    Omit `pub` to hide constructors.

16. Keep type synonym declarations.
    `Type` and `LiftedRep` stay as binders.

17. `a ~ b` is the one equality type.
    Axioms and type-constructor parameters carry roles.

18. A foreign import declares no Fc value.
    Each use of the import is a saturated foreign call expression:
    `foreign {prim 1.vf :: type} @t x y`.
    The call carries the calling convention, the marshalling dependencies,
    and the declared type of the import.
    The type checker interface records the convention of each foreign import.
    This lets a module that imports the name build the call.
    A use with too few arguments becomes a lambda around the call.
    The declared type gives the arity of the call.
    A `ccall` keeps its safety mark.
    The runtime has one thread, thus safe, unsafe and interruptible calls
    are equal: no other thread can raise the asynchronous exception that
    would interrupt an `interruptible` call.
    An omitted safety mark means `safe`.
    A `ccall` whose entity is `&sym` names static data instead of a function.
    It prints as `ccall address`, takes no arguments and yields the symbol
    address.

19. Recognise `GHC.Types` names by package and module identity.
    Do not add extra axioms for them.

20. Scope syntax stays: `scope 1 = "pkg-id" ModuleName`.
    The printer writes each scope of the program, so the parser gives back the same scope table.
    The type of each foreign call has canonical binder names (`canonicalForeignCalls`), so equal calls are equal values and share one primitive alias.

21. A lambda, pattern or case binder that its scope does not use has the mark `unused` before its name.
    Example: `(unused _pat{9} : tInt)`.
    The binder keeps its name, its unique and its type, so the parser gives back the same binder.
    `unused` is a reserved word.
    Thus a binder with the name `unused` prints with its unique, `unused{0}`, and it is not the mark.
    The parser reads the mark and does not change the binder.

## Syntax

```text
scope 1 = "" Test
scope 2 = "aihc-prim" GHC.Types

pub type 1.tBool :: 2.sType {
    pub 1.cFalse :: 1.tBool
    pub 1.cTrue :: 1.tBool
}

pub val 1.vnot :: 1.tBool → 1.tBool
 = λ(x : 1.tBool).
     case x as (w{1} : 1.tBool) of {
       1.cTrue → 1.cFalse;
       1.cFalse → 1.cTrue
     }
```

Use `::` on declarations.
Use `:` on `λ`, `Λ`, and `∀` binders.
Use `case` with an optional case binder and `_` for default.
The first alternative gives the result type.
All alternatives must have the same result type.
An alternative type variable must not occur free in the result type.
Use `lit (1#cIntRep) :: tInt#` for a literal expression.
Each literal expression has its full type and runtime representation.
Use `@(a : k)` before field binders to bind existential types in constructor alternatives.
Require at least one alternative in each `case` expression.
The printer shows a `case` with one alternative as a strict pattern binding.
Example: `let! 1.cI# (n : 2.tInt#) as (w : 2.tInt) = x; body` is `case x as (w : 2.tInt) of { 1.cI# (n : 2.tInt#) → body }`.
The body of a `let!` has the same indentation as the `let!`.
The parser accepts the two forms and makes the same `case` expression.
Use `absurd e return (T)` for an empty case.
This expression evaluates `e` and reports a match failure if evaluation returns.
Its result type is `T`.
Use `let` and `rec` for local groups.
Use `val` for top-level values.
Use `rule "name" [phase] Λ(a : k). λ(x : t). lhs = rhs :: type` for a rewrite rule; its binders are the pattern variables, dictionaries first among the value binders.
Use `type T { cons }` for data types.
Use `axiom` for axioms.
Use `e ▷ γ` for cast.
Use `foreign {convention deps name :: type} @t... e...` for a foreign call.
`[]` and `:` are ordinary names.

## Order of evaluation

A pass must not change the order of an effect and other work.
The lowering to GRIN (`Aihc.Grin.Lower`) gives this order:

- A strict let evaluates its right-hand side before its body.
- A lazy let and a lifted argument that is not a value become a thunk. They do no work at that point.
- A case evaluates its scrutinee before it selects an alternative.
- An application evaluates its unlifted arguments from left to right, and then it calls the function.
- A function that has fewer arguments than its arity is a value. It does no work.
- An unknown function runs before its arguments. A function also runs before each argument that is after its arity.
  For example, if `f` has the arity 1, `f p (write s)` evaluates `f p` before the write.
- For an imported function, the arity comes from its type. The program evaluates all these arguments before the call.
  The code of the function can do work between its lambdas.
  Thus a pass must not rely on an order when the code has fewer lambdas than arguments.

A state token gives the order of the calls that take it.
A read without a state token, such as `indexIntOffAddr#`, has no such order.
Only its position gives the order of the read and a write.
A division has the same problem, because it can fail.
Thus a pass can move a call freely only when the call is safe (`safePrimitiveCall`).
The function `movesInOrder` of the simplifier examines the moves of all other strict values.

A strict function permits the evaluation of its argument before the call.
Thus, if a function writes and then evaluates its argument, the evaluation can come before the write.
GHC does the same.

## Names

| Sort | Prefix | Example print | Real name |
| --- | --- | --- | --- |
| Type constructor | `t` | `1.tBool` | `Bool` |
| Synonym | `s` | `2.sType` | `Type` |
| Data constructor | `c` | `1.cFalse` | `False` |
| Value | `v` | `1.vnot` | `not` |
| Type variable | none | `a`, `x{12}` | `a`, `x` |
| Axiom | none | `1.$ax$Age` | `$ax$Age` |

`aihc-tc` stores the list type as `[]`.
Print that type as `t[]` until `aihc-tc` stores `List`.

## FUN

`FUN` is an AST constructor.
It is not a scoped name.

A full `TyFun r1 r2 a b` has type `Type`.

Print `2.tFlag → 1.tBox` when both representations are lifted.
This includes an imported type.
Print explicit `FUN` only when a representation is not lifted.

## Coercions

A cast is legal when the term type is the left side of the coercion type.
The result type is the right side.

```text
Γ ⊢ e : τ1
Γ ⊢ γ : τ1 ~ τ2
--------------------
Γ ⊢ e ▷ γ : τ2
```

An axiom prints its role as `~N` or `~R`.

```text
axiom 1.$ax$Age : 1.tAge ~R 1.tInt
```

## Desugar

Read checked facts from `aihc-tc`.
Do not rebuild Haskell types in Fc.

| Surface | Fc |
| --- | --- |
| Data type | `type T { cons }` with full constructor types |
| Type synonym | `type T :: k = rhs` |
| Class | `$Dict$Class` data type plus selectors |
| Newtype | empty type plus `~R` axiom |
| Type family | empty type plus named axioms |
| Data family | empty family type plus instance type and axiom |
| Value | `val` with no `rec` mark |
| Use of a `foreign import prim` | `foreign {prim ...}` call |
| Use of a `foreign import ccall` | `foreign {ccall ...}` call with its safety mark |
| Use of a `foreign import ccall "&sym"` | `foreign {ccall address ...}` call with its safety mark |

`desugarModuleFc` already emits data types, synonyms, values, and foreign calls.

## Tests

Use test-first development.

Before desugar exists for a form, put Fc text in `test/Test/Fixtures/fc/`.
After desugar exists, put Haskell fixtures in `test/Test/Fixtures/golden/`.

Do not change `test/Test/Fixtures/golden/`.
Hedgehog may build an AST.
Do not add a `testCase` that builds `Expr`.

Hedgehog checks `parseProgram . renderProgram = id` on self-contained programs.

A golden fixture passes Fc lint by default. A fixture may set `lint: xfail`
to pin the Core of a program the lint rejects for a defect the compiler
cannot fix yet, such as a kind that only scoped equality evidence refines:
Fc types have no cast, so the coercion cannot be written. Such a fixture
needs a `reason` naming the defect, and it still compares `expected`, so
the Core is checked exactly. Once the lint accepts the program the fixture
fails and asks for the key to be dropped.

## install

`install` writes the Core program of each module when `--keep-core` or
`--lto` is given. A `--lto` build reads the files back and merges them.
The file is in the binary format of `Aihc.Fc.Binary`. Each distinct text,
name, and type is in the file one time. To show the file in the text
format, use `aihc-dev fc-print`:

```text
{store}/{pkg}-{version}-{dephash}/{Module/Path}/core.fc
```

Example: `Demo/A/core.fc`.

If Fc desugar fails, the install fails.
If Fc lint fails, the install fails.
Keep the `core.fc` file at its normal path when Fc lint fails.
Do not write `core.fc` without `core.fc`.
`install` does not read the `core.fc` file that it writes.
It can decode imported `core.fc` files through the store loader.

## PR plan

| PR | Title | Status |
| --- | --- | --- |
| 1 | `feat(fc): add System FC AST, pretty printer, and parser` | done, #1488 |
| 2 | `feat(fc): desugar data types and synonyms to System FC` | done, #1489 |
| 3 | `feat(fc): desugar values, lambda, application, and case` | done, #1490 |
| 4 | `feat(fc): desugar classes to dictionary data types` | done, #1492 |
| 5 | `feat(fc): desugar newtypes to types, axioms, and casts` | done, #1492 |
| 6 | `feat(fc): desugar data families` | done, #1492 |
| 7 | `feat(fc): desugar type families` | done, #1492 |
| 8 | `feat(fc): accept foreign import prim and reject ccall` | done, #1493 |
| 9 | `feat(fc): write core from install` | done |
| 10 | `fix(fc): correct System FC output for aihc-prim` | done |
| 11 | `feat(fc): add System FC type linter` | done |

PR 4 depends on PR 3.
PR 5 depends on PR 3.
PR 6 depends on PR 5.
PR 7 depends on PR 6 and an `aihc-tc` equation store.
PR 8 depends on PR 3.
PR 9 depends on PR 4, PR 5, PR 6, and PR 8.
PR 10 depends on PR 9.

Do not invent type-family equations in Fc.

## Defaults

| Topic | Default |
| --- | --- |
| Axiom print | `axiom N.$ax$Name ∀(a : τ) : lhs ~N rhs` |
| Role list | After the kind as `@N @R @P`. Omit when all are `R`. |
| Data roles | All `Representational` until `aihc-tc` stores them |
| Family roles | All `Nominal` |
| `Constraint` | `GHC.Types.Constraint` with `primPackageId` |
| Parser | Hand-written Megaparsec in `Aihc.Fc.Parser` |
| Lifted kind print | `Type` |

## References

- `bin/aihc/compiler/fc/src/Aihc/Fc/`
- `docs/compilation.md`
- `docs/system-fc-primer.md`
- `core-libs/aihc-prim/src/GHC/Types.hs`
