# Dependent types, stage 1: the erased forms

## 1. Purpose

The GHC fork `TharkunAB/ghc` (branch `dependent-haskell`) adds the extension `DependentTypes`.
It implements GHC proposal 378 and its companion proposals.
This document is the design for the first stage of the same extension in AIHC.

Stage 1 has only the erased forms.
An erased form has no value at run time.
Thus stage 1 needs no term in a type, no evaluation in the type checker, and no termination check.

Stage 1 is useful without the subsequent stages.
It completes `RequiredTypeArguments` and `TypeAbstractions`, which Hackage packages use now.

## 2. Scope

### 2.1 In scope

| Form | Example | Source |
| --- | --- | --- |
| Extension name and its implied set | `{-# LANGUAGE DependentTypes #-}` | Proposal 378 |
| Required type argument | `sizeOf :: forall a -> Int` | Proposal 281 |
| Type abstraction | `f @a x = ...`, `\ @a x -> ...`, `data P @k a` | Proposals 425 and 448 |
| The heralds `type` and `data` | `f (type (Int -> Bool))` | Proposal 281 |
| Erased existential | `exists (n :: Nat). Vec a n` | Draft proposal 473 |

### 2.2 Not in scope

- `foreach`, the retained dependent function.
- `some`, the retained dependent pair.
- A term variable or a term call in a type.
- The promotion of a term function to a type family.
- The pragmas `TOTAL`, `TERMINATING`, and `PARTIAL`.
- Matchability (`%M` and `%U`) and the logical modes (`%L` and `%P`).
- `ClassMethodHeaders`. The fork does not imply it from `DependentTypes`.
- The lazy implicit open of an existential (see section 6.1).

## 3. The present state

The table shows seven probe programs.
The released compiler `aihc 1.3.0` compiled each program with `--lint`.
Each diagnostic is also in the source of this branch, at the given line.
Compile each probe again with `just aihc-dev` before the related change starts.

| Probe | Result | Source of the diagnostic |
| --- | --- | --- |
| `sizeOf Int`, `sizeOf (Maybe Int)`, `sizeOf [Int]` | Pass | |
| `sizeOf (Int -> Bool)` | Fail: a required type argument can only be a name, a literal, a type after `type`, an application, a list, or a tuple | `Generate/Expr.hs:1453` |
| `nat 3`, `nat (type 4)` with `forall n -> KnownNat n => Integer` | Pass, and the program prints the correct value | |
| GADT constructor `MkW :: forall a -> Show a => a -> W`, use `MkW Int 3` | Fail: unsupported expression form `ETypeSyntax` | `Generate/Expr.hs:246` |
| Class method `m :: forall b -> a -> b -> a`, use `m Bool 1 True` | Fail: unsupported expression form `ETypeSyntax` | `Generate/Expr.hs:246` |
| Lambda `\ t x -> (x :: t)` for `forall a -> a -> a` | Fail: higher-rank type variable escapes its argument | `Generate/Expr.hs:2353` |
| Lambda `\ @c y -> (y :: c)` for `forall a. a -> a` | Fail: higher-rank type variable escapes its argument | `Generate/Expr.hs:2353` |
| `type P :: forall k. k -> Type` with `data P @k a = MkP` | Fail: standalone kind signature arity does not match | `Generate/Decl.hs:7480` |

Other facts:

- The parser has `TForall` with `ForallVisible`, `ETypeSyntax`, `PTypeSyntax`, `PTypeBinder`, and `ETypeApp`.
  It accepts an arrow type in a term argument, because the second probe fails in the type checker.
- The resolver has one rule for a type name in a term, `termAsType` in `Resolve.hs`.
  The rule accepts a type constructor and a type variable that is in scope.
- The type checker has three records of visibility.
  Section 5.4 of `tc-hackage-failures-dec21.md` gives them: the lists of `TypeScheme`, the mark `visibleDependentPred`, and `checkedSigRequiredPositions`.
- `TyVarId` has a visibility field since PR #4904. `Eq` and `Ord` ignore the field.
- A required argument works only for a function with a signature.
  The record `RequiredTypeArgument` keeps the argument positions for each such function.
  A data constructor, a class method, and a local function with a higher-rank type have no such record.
- System FC has `TyForAll` for types only. It has no existential type form.

## 4. Design principles

- Keep the component boundaries. The resolver selects the namespace of each name. The type checker selects the type.
- Use one representation of visibility. Do not add a fourth record.
- Add no form to System FC for an erased quantifier that FC can already express.
  A required type argument becomes an ordinary type application.
- A module without the extension must accept each type that stage 1 adds.
  The extension controls only the syntax that the module can write.

## 5. Changes for each component

### 5.1 aihc-parser

The parser is in its own repository. Each change needs a parser release and a new bound in the Cabal files.

- Add `DependentTypes` to the extension list.
  Add `ExistentialTypes` as a second name of the same extension, as the fork does.
- Add the implied set to the extension table:
  `GADTs`, `DataKinds`, `PolyKinds`, `TypeOperators`, `RankNTypes`, `ScopedTypeVariables`, `TypeApplications`, `TypeAbstractions`, `StandaloneKindSignatures`, `EmptyCase`, `RequiredTypeArguments`, and `ExplicitNamespaces`.
  The fork also implies `Modifiers`. AIHC adds it when matchability comes into scope.
- Add the type form `TExists`, with the same telescope as `TForall`.
  The syntax is `exists (a :: k). body`. A binder group `(m n :: Nat)` and an inferred binder `{k}` are permitted.
- Make `exists` a keyword in type syntax only, and only when the extension is on.
  In term syntax, `exists` stays an ordinary name.
  Thus a term argument needs the herald: `f (type (exists n. Vec Int n))`.
- Add the herald `data` in type syntax, for a data constructor name.
- Confirm that `forall` and `=>` parse in a term argument without the herald. If not, add them.

### 5.2 aihc-resolve

- Bind the variables of `TExists` in the type scope, as for `TForall`.
- Resolve a name after the herald `data` in the term namespace.
- Keep the rule of proposal 281 for a name in a term: the term namespace first, then the type namespace.
  `termAsType` does this now for a type constructor and for a local type variable.
- Extend `termAsType` to each name in a compound argument, such as `Maybe a` and `a -> b`.
- Let a type binder in a lambda or in a `case` alternative bind a type variable for the body.
  The resolver cannot know which lambda parameter is a required type argument.
  Thus it binds a plain variable pattern in the term scope.
  The type checker then records the alias from the term variable to the type variable, as `dropTypePatterns` does now.
- Use `moduleInfoRequiredTypeArguments` for `DependentTypes` also, through the implied set.

Estimated size: 300 to 600 lines.

### 5.3 aihc-tc: one visibility flag

Do this refactor first. It is step 5 of `tc-hackage-failures-dec21.md`.

- Give each quantified binder one flag: required, specified, or inferred.
  The field of `TyVarId` becomes this flag.
- Remove `visibleDependentPred` and `checkedSigRequiredPositions`.
- Remove the map `tcsRequiredTypeArguments` and the interface map `tcInterfaceRequiredArgumentMap`.
  The type of an entity then gives its required positions.
- Keep `Eq` and `Ord` of `TyVarId` structural. They ignore the flag.

This is a refactor. It adds no test. The existing fixtures are the proof.

### 5.4 aihc-tc: required type arguments

With the flag on the quantifier, application has one rule.
When the function type starts with a required binder, the subsequent argument is a type.

- Apply the rule to each head: a function, a data constructor, a class method, a field selector, and a local variable with a higher-rank type.
- Convert the argument expression to a type with the full type syntax.
  Add the arrow, the context arrow, `forall`, the kind signature, and the promoted forms.
- In a pattern, a required binder of a constructor takes a type pattern.
  A variable binds the type variable. A wildcard binds nothing.
- In check mode, a lambda for `forall a -> t` binds its first parameter as a type variable.
  The same rule applies to a function equation without a signature in check mode.
- In infer mode, a lambda cannot bind a type variable. Emit a diagnostic that asks for a signature.
- The elaborated output is a type application or a type lambda. The term argument is not in the output.

### 5.5 aihc-tc: type abstraction

- Accept `\ @a x -> body` in check mode for `forall a. t`. The binder `a` becomes the skolem of the type.
- Accept `@_` to skip one specified binder.
- An inferred binder `{a}` takes no `@` pattern.
- Accept an invisible binder in the head of a `data`, `newtype`, and `class` declaration.
  Count only the visible binders for the arity check of the standalone kind signature.
  The synonym and family heads accept the binder now.

### 5.6 aihc-tc: the erased existential

Add the form `TcExistsTy TyVarId TcType` to `TcType`.

Rules:

- Kind: `exists (a :: k). t` has kind `Type` when `t` has kind `Type` with `a` in scope.
  An unlifted body is an error.
- Equality: two `exists` types are equal when their bodies are equal after the binders are made the same. This is the rule of `TcForAllTy`.
- A meta variable does not unify with an `exists` type. This is also the rule of `TcForAllTy`.
- Explicit pack: `Pack @w e` in check mode for `exists a. t` checks `e` with the type `t[a := w]`.
- Implicit pack: another expression in check mode for `exists a. t` makes a fresh meta variable `m`.
  The checker then checks the expression with the type `t[a := m]`.
  If the solver cannot solve `m`, emit an ambiguity diagnostic.
- `Pack` in infer mode is an error. The diagnostic asks for a type annotation.
- Open: the pattern `Pack @b p` for a scrutinee of type `exists a. t` makes a fresh skolem `b`.
  The checker then checks `p` with the type `t[a := b]`.
  The skolem must not be in the result type. The implication code for an existential constructor pattern gives this check.
- `Pack` is a wired-in name of the module `GHC.Exists`. It is not a data constructor with a declaration.

The constraint form needs no checker change.
`c /\ t` is an ordinary data type of the library: `data c /\ t = c => MkCPair t`.

### 5.7 System FC

Only the existential needs new forms.

| Form | Meaning |
| --- | --- |
| `TyExists Binder Type` | The type `exists (a :: k). t` |
| `ExPack Type Type Expr` | The package type, the witness type, and the payload |
| `ExUnpack Binder Binder Expr Expr` | The type binder, the value binder, the package, and the body |

- Lint: `ExPack p w e` is correct when `p` is `TyExists a t` and `e` has the type `t[a := w]`.
- Lint: `ExUnpack b x e1 e2` gives the body type. The binders `b` and `x` must not be free in that type.
- `ExUnpack` is lazy. It does not evaluate the package.
- Add the forms to the text format, the parser, the binary interface, and each traversal.
- The optimizer treats `ExPack` as a cast: it is transparent to the cost model and to the demand analysis.

An alternative is a wired-in data type with an existential constructor, and no change to FC.
Do not use it. It adds one heap object for each package, which the fork does not have.
It also gives a different result for `seq` on a package.

### 5.8 GRIN

GRIN gets no new form.
The conversion drops types now. It makes `ExPack p w e` the payload `e`, and `ExUnpack b x e1 e2` a `let` of `x`.

### 5.9 core-libs

Add the module `GHC.Exists` with our own code:

- `Pack` (wired-in), `/\`, and `MkCPair`.
- `withExists`, `mapExists`, `withEvidence`, and `discardEvidence`.

Do not add the type-level function `Witness`. The fork does not implement it.

## 6. Mixed code

- The extension applies to one module.
- A module without the extension can import a function that has a required type argument or an `exists` type.
  It can call the function with `(type T)` only if `RequiredTypeArguments` is on. This is the rule of GHC.
- A module without the extension gets an implicit pack. It cannot write `exists` in a signature.
- An interface needs two new encodings: the visibility flag on each binder, and `TcExistsTy`.
  A change of the interface format makes new store entries for all packages.
- Existing packages need no change, because the keywords are active only with the extension.

### 6.1 Limit: no lazy implicit open

The fork opens `c /\ t` and a package automatically in applications, tuples, `let`, and `case`.
The source text for this rule was not fully available, and the draft proposal can change.
Stage 1 has only the explicit pattern `Pack @b p` and the functions of `GHC.Exists`.
This subset is forward compatible: each program that stage 1 accepts stays correct when the implicit open comes.

## 7. Sequence of work

Each line is one PR. The order is the dependency order.

| Step | Title | Component | Tests |
| --- | --- | --- | --- |
| 1 | `refactor(tc)`: one visibility flag on the quantifier | aihc-tc | None |
| 2 | `feat(tc)`: full type syntax in a required type argument | aihc-tc | One tc fixture |
| 3 | `feat(tc)`: required type arguments of constructors and methods | aihc-tc | Two tc fixtures |
| 4 | `feat(tc)`: type binders in a higher-rank lambda | aihc-resolve, aihc-tc | One resolver fixture, two tc fixtures |
| 5 | `feat(tc)`: invisible binders in a data or class head | aihc-tc | One tc fixture |
| 6 | `feat(parser)`: `DependentTypes`, `exists`, and the `data` herald | aihc-parser | Parser fixtures in that repository |
| 7 | `feat(resolve)`: scope of `exists` and the `data` herald | aihc-resolve | Two resolver fixtures |
| 8 | `feat(fc)`: `TyExists`, `ExPack`, and `ExUnpack` | FC and GRIN modules | One FC lint fixture, one GRIN fixture |
| 9 | `feat(tc)`: the erased existential | aihc-tc, core-libs | tc fixtures, one eval fixture |

Steps 1 to 5 need no parser release. They complete two GHC extensions and have value alone.
Steps 6 to 9 add the new syntax.

The probes of section 3 become the fixtures of steps 2 to 5. Each fails on `main`.
Each rejected program of sections 5.4 to 5.6 gets a fixture for its diagnostic.

Estimated size, from the module sizes and the fork numbers:

| Part | Lines |
| --- | --- |
| Step 1 | 800 to 1,500 changed |
| Steps 2 to 5 | 1,000 to 2,000 |
| Steps 6 and 7 | 500 to 1,000 |
| Steps 8 and 9 | 2,000 to 3,500 |

These numbers are an estimate, not a measurement.

## 8. Open questions

1. The bar form `exists a | body` requires an explicit `Pack` in the fork. Is the bar form necessary in stage 1?
2. Can an `exists` type be the type of a data field? The fork documents do not say.
3. The fork puts `Typeable` evidence on a `foreach` binder of kind `Type`. This does not apply to stage 1, but step 1 must not prevent it.
4. Does `DependentTypes` turn off CUSKs, as in the fork? AIHC must then examine each declaration that depends on a CUSK.
5. Draft proposal 473 is not accepted. If the syntax changes, AIHC must follow GHC or the fork. Which one is the reference?

## 9. Sources

- Announcement: `discourse.haskell.org/t/ann-experimental-dependent-types-in-haskell-fork/15214`.
- Fork documents in `TharkunAB/ghc`, branch `dependent-haskell`:
  `docs/dependent-haskell/PROPOSAL-378.md`, `CORE.md`, `IMPLEMENTATION-NOTES.md`, and `docs/users_guide/exts/dependent_types.rst`.
- `PROPOSAL-378.md` was read in full.
  The other three documents were read only in part.
  The rules for `exists`, `Pack`, and the erasure come from a summary of the parts that were not read directly.
  Read those sections in the fork before step 8 starts.
- `docs/design/tc-hackage-failures-dec21.md`, section 5.4.
- `docs/design/tc-kind-arguments.md`.
