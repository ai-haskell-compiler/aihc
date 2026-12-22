# Type checker failures of eight Hackage packages (December 21, 2026)

## 1. Purpose

This document records an analysis of eight Hackage packages.
Each package fails `aihc run exe:aihc -- install --lint <package>` on `main` at `9fe9ab22b`.
The analysis has three steps:

1. Reproduce each failure.
2. Remove the failures that do not come from the type checker.
3. For each type checker failure, find the concept or the code structure that is missing.

The priority is the structure of `aihc-tc`.
If a refactor makes a group of failures simple to correct, do the refactor first.
Then correct the failures on top of the refactor.

## 2. Summary

| Package | Error | Layer | Cause | Program |
| --- | --- | --- | --- | --- |
| `relational-query-HDBC-0.7.2.1` | `unsolved constraint ToSql SqlValue ([Char], [Char])` and 30 more | Template Haskell | `reify` gives `[Char]` for an instance head that says `String` | T7 |
| `proxied-0.3.2` (part 1) | `kind mismatch: expected Meta, got k` (66 times) | `aihc-base` | `Datatype`, `Constructor` and `Selector` have the parameter kind `Meta`, not `k` | T8 |
| `proxied-0.3.2` (part 2) | `resolved term missing from type environment: "a"` | tc | A term equation cannot bind the variable of `forall a ->` | T6 |
| `kind-generics-0.5.0.0` | `kind mismatch: expected j, got k` | tc | A kind parameter of a GADT result gives no equality at its other positions | T5, T5b |
| `SciBaseTypes-0.1.1.0` | `unsolved constraint Coercible x (zeroMonoid x)` | tc | The `Coercible` solver does not unwrap a newtype in a given | T3b |
| `generic-data-surgery-0.3.0.0` | `unsolved constraint Coercible (Lazify (Rep a) x) (Rep a x)` | tc | The `Coercible` solver does not use a given at a partial application | T4 |
| `type-level-show-0.3.0` | `unsolved constraint SSymbol (ConsSymbol ch t0) ~ SSymbol (ConsSymbol ch "")` | tc | `ConsSymbol` has no improvement rule | T2 |
| `typelevel-tools-yj-0.1.0.9` | `unsolved constraint Show (t a)` | tc | A branch with a contradictory given is not inaccessible | T1, T1b |
| `type-of-html-1.6.2.0` | `FC generation failed: ... body: type still has a meta variable` | tc | The stored body of a synonym is not zonked after the kind generalization | T9 |

Two failures do not come from the type checker:
`relational-query-HDBC` (Template Haskell) and part 1 of `proxied` (a core library).
The other seven failures come from five concepts that `aihc-tc` does not have.
Section 5 gives these concepts.

## 3. The failures that do not come from the type checker

### 3.1 relational-query-HDBC: `reify` expands a synonym in an instance head

`Database.HDBC.Record.InternalTH` calls `reify ''Convertible`.
It keeps an instance only if each argument is `ConT _`.
HDBC declares `instance Convertible String SqlValue`.
GHC gives the head `ConT GHC.Base.String`.
AIHC gives `AppT ListT (ConT GHC.Types.Char)`.
Thus the splice makes no `ToSql SqlValue String` instance.
All 31 errors follow from the missing `String` instances.

T7 (run it with `-p template-haskell`):

```haskell
-- T7A.hs
{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances #-}
module T7A where
class Conv a b
instance Conv String Int

-- T7.hs
{-# LANGUAGE TemplateHaskell #-}
module Main where
import T7A
import Language.Haskell.TH
main :: IO ()
main = putStrLn $(do ClassI _ is <- reify ''Conv; stringE (unlines (map pprint is)))
```

AIHC prints `instance T7A.Conv [GHC.Types.Char] GHC.Types.Int`.
GHC prints `instance T7A.Conv GHC.Base.String GHC.Types.Int`.
The instance facts keep the head after synonym expansion.
`reify` must give the head as the source wrote it.

### 3.2 proxied part 1: the kind of the Generic metadata classes

`core-libs/aihc-base/src/GHC/Generics.hs` declares `class Datatype (d :: Meta)`.
GHC declares `class Datatype (d :: k)`.
The same applies to `Constructor` and `Selector`.
`proxied` uses `forall k (d :: k). Datatype d => ...`.

T8:

```haskell
{-# LANGUAGE PolyKinds, TypeApplications, AllowAmbiguousTypes, ScopedTypeVariables #-}
module Main where
import GHC.Generics
theName :: forall k (d :: k). Datatype d => String
theName = datatypeName @d undefined
main :: IO ()
main = pure ()
```

## 4. The type checker failures

Each program is the smallest program that we found.
GHC 9.12 accepts each program.
To run one, use the compiler of this checkout:
`AIHC_CORE_LIBS_ROOT=<checkout> bin/aihc/.aihc-target/arm64-macos-apple/bin/aihc build T.hs -O0`.

### 4.1 T1: a contradictory given does not make a branch inaccessible (typelevel-tools-yj)

```haskell
{-# LANGUAGE GADTs, DataKinds, PolyKinds, FlexibleInstances #-}
module Main where
import Data.Kind
data M (t :: k -> Type) (m :: Maybe k) where
  N :: M t 'Nothing
  J :: t a -> M t ('Just a)
class C a where c :: a -> String
instance C (M t 'Nothing) where
  c N = "N"
  c (J x) = show x
main :: IO ()
main = putStrLn (c (N :: M Maybe 'Nothing))
```

Error: `unsolved constraint Show (t a)`.
The match on `J` gives `'Nothing ~ 'Just a`.
This given cannot be true, so the branch is inaccessible.
GHC does not report the wanteds of an inaccessible branch.
`deriving instance Show (M t 'Nothing)` gives the same branch (T1).

In AIHC, `Implication` has skolems, givens and wanteds, but no status.
No code finds a contradictory given.
`grep -i "inaccessible\|insoluble"` finds no rule in the solver.

### 4.2 T2: `ConsSymbol` has no improvement rule (type-level-show)

```haskell
{-# LANGUAGE DataKinds #-}
module Main where
import GHC.TypeLits
cons :: SChar ch -> SSymbol str -> SSymbol (ConsSymbol ch str)
cons = undefined
showChar1 :: SChar ch -> SSymbol (ConsSymbol ch "")
showChar1 ch = cons ch symbolSing
main :: IO ()
main = pure ()
```

Error: `unsolved constraint SSymbol (ConsSymbol ch t0) ~ SSymbol (ConsSymbol ch "")`.
GHC improves `ConsSymbol a b ~ ConsSymbol c d` to `a ~ c` and `b ~ d`.
AIHC has this kind of rule only for `+` and `-`.

The rules of the built-in families are in four places.
Each place selects the family by its name text:

- `TypeLitFamily.evaluateTypeLitFamily`: reduction of literal arguments.
- `TypeLitFamily.simplifyTypeLitFamily`: identities such as `AppendSymbol "" b = b`.
- `TypeLitFamily.cancellableTypeLitFamily`: which families cancel an equal argument.
- `Solve/Injective.literalResult`: the result `n + 1 ~ 2` gives `n ~ 1`.

A new family rule must change more than one of these places.

### 4.3 T3b: the Coercible solver does not unwrap a newtype in a given (SciBaseTypes)

```haskell
{-# LANGUAGE ScopedTypeVariables, KindSignatures #-}
module Main where
import Data.Coerce
import Data.Kind
newtype G (z :: Type -> Type) x = G x
back :: forall z x. (Coercible (z x) (G z x)) => x -> z x
back x = coerce x
main :: IO ()
main = pure ()
```

Error: `unsolved constraint Coercible x (z x)`.
GHC unwraps `G` in the given and gets `z x ~R x`.
The wanted is the symmetric form of this given.
AIHC uses a `Coercible` given only as a graph edge between two types.
`solveCoercibleWith` compares a wanted pair with each edge by `==`.
It does not unwrap a newtype in an edge.
The other direction, `Coercible (z x) (G z x)` with `coerce (mempty :: z x)`, passes.

### 4.4 T4: the Coercible solver does not use a given at a partial application (generic-data-surgery)

```haskell
{-# LANGUAGE TypeFamilies, ScopedTypeVariables, TypeApplications, ConstraintKinds, PolyKinds, AllowAmbiguousTypes, FlexibleContexts #-}
module Main where
import Data.Coerce
import Data.Kind
import GHC.Generics
type family Lazify (f :: k -> Type) :: k -> Type
type family Arborify (l :: k -> Type) :: k -> Type
type family Linearize (f :: k -> Type) :: k -> Type
class GArborify f where
  gArborify :: Linearize f x -> f x
coerce' :: Coercible (f x) (g x) => f x -> g x
coerce' = coerce
type FromOR f l = (GArborify f, Linearize f ~ l, f ~ Arborify l)
type FromORLazy f l = (FromOR (Lazify f) l, Coercible (Arborify l) f)
fromIt :: forall a l x. (Generic a, FromORLazy (Rep a) l) => l x -> a
fromIt = to . coerce' . gArborify @(Lazify (Rep a))
main :: IO ()
main = pure ()
```

Error: `unsolved constraint Coercible (Lazify (Rep a) x) (Rep a x)`.
The givens are `Lazify (Rep a) ~ Arborify l` and `Coercible (Arborify l) (Rep a)`.
GHC rewrites `Lazify (Rep a)` to `Arborify l`, and then `Arborify l` to `Rep a`, in the wanted.
AIHC uses the `Coercible` given only for a wanted pair that is equal to it.
The given relates two partial applications. The wanted applies both to `x`.

### 4.5 T5 and T5b: a constructor has no equality for a kind parameter (kind-generics)

```haskell
{-# LANGUAGE GADTs, PolyKinds, DataKinds, RankNTypes #-}
module Main where
import Data.Kind
data P' j (a :: k) where
  P' :: forall k (a :: k). P' k a
g :: forall j k (a :: k) r. P' j a -> ((k ~ j) => r) -> r
g P' r = r
main :: IO ()
main = pure ()
```

Error: `could not match k with j`.
T5 is the same, with `f :: forall j k (a :: k). P' j a -> j -> k` and `f P' x = x`.
In GHC, `P'` has the equality `j ~ k`, because `k` is a kind parameter of `P'`.
AIHC gave `k` to the position `j`, and it gave `a` the heterogeneous equality `a1 ~ a`.
Thus the solver had no given `j ~ k` for a wanted type equality.

This is corrected in `Generate/Decl.rejigIndices`: a kind parameter claims its variable first.
The package needed more corrections, because a given rewrote kind arguments that must stay as written.

### 4.6 T6: a term equation cannot bind the variable of `forall a ->` (proxied part 2)

```haskell
{-# LANGUAGE RequiredTypeArguments, ScopedTypeVariables, TypeApplications, AllowAmbiguousTypes #-}
module Main where
sizeOf' :: forall a. Show a => Int
sizeOf' = 1
theSize :: forall a -> Show a => Int
theSize a = sizeOf' @a
main :: IO ()
main = pure ()
```

Error: `type checker diagnostic has no matching syntax node`.
In `proxied`, the same code gives `resolved term missing from type environment: "a"`.
`TcForAllTy` has no visibility.
`Generate/Decl.dropRequiredTypeArguments` removes each required argument pattern from the equation.
It accepts only a wildcard pattern there.
For another pattern, it emits `unsupported: a required type argument can only have a wildcard pattern`.
This diagnostic has no syntax node, thus the error above.
In `proxied`, the binder `a` is lost, and `@a` has no type variable.
A use such as `theSize Int` also fails in the resolver: `unbound term name 'Int'`.

### 4.7 T9: the stored body of a synonym keeps a solved meta (type-of-html)

```haskell
{-# LANGUAGE DataKinds, PolyKinds, GADTs, KindSignatures #-}
module Main where
import GHC.TypeLits
data Attribute name global boolean where
  HrefA :: Attribute "href" False False
type GetAttributeName (e :: Attribute a global boolean) = a
type Get2 k = GetAttributeName k
main :: IO ()
main = pure ()
```

Error: `FC generation failed: Main: body: type still has a meta variable`.
With `type Get2 (k :: Attribute n g b) = GetAttributeName k`, the program passes.
The expansion of `GetAttributeName k` is the meta for `a` in the kind of `k`.
`generalizeDeclarationKinds` makes this meta a kind variable of `Get2`.
But the stored body is not zonked after this step.
The later defaulting of kinds does not zonk a meta of a type, thus FC gets the meta.
The first version of this section gave `tcsTrackedKindMetas` as the cause.
A trace showed that the generalization solves the meta, thus that cause is not correct.
The fix zonks the synonym bodies after the generalization.

## 5. The concepts that the type checker does not have

### 5.1 Levels and an implication tree (T1 and the earlier GADT branch work)

GHC gives each meta variable and each implication a level.
An implication has a status: solved, unsolved, or insoluble.
A meta of an outer level is untouchable inside a branch that has given equalities.
Generalization quantifies the metas of the inner level.

AIHC has no levels. It uses other mechanisms for the same purposes:

- `Ct` has `ctBranchGivens`, `ctBranchSkolems`, and `ctBranchOuterMetas`.
  A wanted that leaves a branch copies the givens and the skolems of the branch.
- `PatternBranch.solvePatternBranch` solves one branch at once.
  It finds the outer metas from the result type, the local binders, and the local terms.
  Then it tries `retryWithoutEscape` when a skolem escapes.
- `tcsTrackedKindMetas` separates the metas of a declaration from the metas of a use site.
  Kind generalization and kind defaulting use this set.
- `tcEnvGivenPredicates` is a reader list of givens.
  It is active during constraint generation and during the solve.
- `Implication` has no nested implications and no status (T1).

With an implication status, T1 becomes "a contradictory given makes the implication insoluble".
The earlier analysis (December 20) gave the same concept as finding 1.
The GADT fixes #4403, #4405, #4418 and #4429 each changed the branch heuristics.

### 5.2 One set of canonical givens for all equalities (T3b, T4)

AIHC has at least six mechanisms that read given equalities:

| Place | Mechanism |
| --- | --- |
| `Solve.canonicalizeGiven` | Decomposition into atomic pairs for a branch |
| `Solve/Equality.givenRewrites`, `rewriteByGivens`, `givenSaturationRounds` | Rewrite rounds for wanted equalities |
| `Solve/Congruence` (1,200 lines) | Congruence closure and proofs for given equalities |
| `Solve/Dict.givenRewriteRuleSets` | Rewrite of class wanteds through given family equalities |
| `Solve/Coercible.givenRewrites`, `solveCoercibleFromGivens`, `connected` | Graph search over `Coercible` givens, with `Bool` as the result |
| `Kind.refineGivenKind`, `givenKindEqualities`, `rewriteGivenKind` | Rewrite of kinds, with no evidence |

Each mechanism sees a different form of the same givens.
Thus a given that one mechanism understands can be invisible to another mechanism.
T3b and T4 are examples:

- T3b: the `Coercible` graph does not normalize a given edge.
- T4: the `Coercible` graph does not rewrite under an application.

T5 does not need this set. Its cause was in the constructor type (see section 4.5).

GHC has one inert set of canonical equalities.
Each canonical equality has a role (nominal or representational) and evidence.
The canonicalizer unwraps newtypes, decomposes applications, and splits a heterogeneous equality into a kind equality and a homogeneous equality.
One rewriter then uses the inert set for all wanteds, including the kinds.

The recent `Coercible` fixes (#4378, #4407, #4440, #4442) each added one more rule to the graph search.
`Coercible` also has no evidence: `solveCoercible` returns `Bool`.

### 5.3 A table of built-in families (T2)

GHC has one record for each built-in family: the reduction and the improvement rules.
AIHC selects each rule by the family name in four places (section 4.2).
One record for each family puts all rules of a family together.
This is a small refactor.

### 5.4 Visibility on the quantifier (T6)

AIHC has three representations of "which binders are visible":

- `TypeScheme` has an inferred list and a specified list.
- A kind scheme marks a visible dependent binder with `visibleDependentPred`, an `EqPred` with a literal.
- A term signature with `forall a ->` keeps the positions in `checkedSigRequiredPositions`.
  The equation then drops the argument.

GHC has one quantifier with a flag: required, specified, or inferred.
The flag on `TcForAllTy` lets a term pattern bind a type variable, as in T6.
The December 20 analysis found that the `visibleDependentPred` marks also limit dependent class parameters.

### 5.5 Summary of the concepts

| Concept | Failures here | Size of refactor |
| --- | --- | --- |
| Table of built-in families | T2 | Small |
| Visibility flag on the quantifier | T6 | Medium |
| Levels and an implication tree with a status | T1 | Large |
| One set of canonical givens, with roles and kind evidence | T3b, T4 | Large |

## 6. Suggested order

1. `refactor(tc)`: one record for each built-in family.
   Then add the `ConsSymbol` improvement (T2) as a `fix(tc)`.
   This is small and independent.
2. `refactor(tc)`: levels on meta variables and on implications.
   Make generalization use the level and not `tcsTrackedKindMetas`.
   T9 does not need the levels: a zonk of the synonym bodies corrects it.
3. `refactor(tc)`: a nested implication tree with a status.
   Replace `ctBranchGivens`, `ctBranchSkolems` and `ctBranchOuterMetas` with the tree and the levels.
   Then correct T1 as a `fix(tc)`.
4. `refactor(tc)`: one canonical given set.
   Start with nominal equalities: move `Solve/Equality`, `Solve/Dict` and `Kind.refineGivenKind` to it.
   Then add the role, and make `Coercible` a representational equality with evidence.
   Then correct T3b and T4.
   Then split heterogeneous givens with kind evidence.
   This needs a kind coercion in System FC.
5. `refactor(tc)`: a visibility flag on `TcForAllTy`.
   Replace the `visibleDependentPred` marks and `checkedSigRequiredPositions`.
   Then correct T6. The resolver part of T6 (`theSize Int`) is a separate change.

Steps 2 and 3 come before step 4, because the canonical given set belongs to an implication.
Correct the two failures of section 3 separately, at any time.

## 7. Reproduction log

- Command: `nix develop --command aihc run exe:aihc -- install --lint <package>` for each package, one at a time.
- All eight packages failed with the errors of section 2.
- Each program in this document reproduces its error with the compiler of `9fe9ab22b`.
