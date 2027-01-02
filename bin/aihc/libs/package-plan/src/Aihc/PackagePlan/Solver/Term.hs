-- | The terms and the incompatibilities, and the relation of a partial
-- solution to them.
module Aihc.PackagePlan.Solver.Term
  ( Var (..),
    rootVersion,
    unsupportedVersion,
    flagOff,
    flagOn,
    flagVersions,
    flagVersion,
    Term (..),
    negateTerm,
    Incompat (..),
    Kind (..),
    Assigned (..),
    Partial (..),
    emptyPartial,
    assign,
    decideIn,
    backtrackTo,
    Relation (..),
    relationOf,
    isFailure,
    firstSatisfying,
  )
where

import Aihc.Hackage.Package (FlagName, PackageName, Version, VersionRange, versionFromList)
import Aihc.PackagePlan.Solver.Types (IncompatId)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Monoid.Null (MonoidNull (null))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set

-- | A search variable.
data Var
  = -- | Stands for the roots and the goals. It has the single version
    -- 'rootVersion', and its dependencies are the roots and goals.
    VarRoot
  | VarPackage !PackageName
  | -- | An automatic flag of a package that guards a dependency. Its
    -- versions are 'flagOff' and 'flagOn'.
    VarFlag !PackageName !FlagName
  deriving (Eq, Ord, Show)

rootVersion, unsupportedVersion, flagOff, flagOn :: Version
rootVersion = versionFromList [0]
unsupportedVersion = versionFromList [0]
flagOff = versionFromList [0]
flagOn = versionFromList [1]

flagVersions :: Set Version
flagVersions = Set.fromList [flagOff, flagOn]

flagVersion :: Bool -> Version
flagVersion on = if on then flagOn else flagOff

-- | A statement about one variable. A positive term says the variable
-- takes a version in the set; a negative term says it does not, which a
-- variable outside the plan also satisfies.
data Term
  = Positive !(Set Version)
  | Negative !(Set Version)
  deriving (Eq, Ord, Show)

-- | The intersection of two terms.
instance Semigroup Term where
  Positive a <> Positive b = Positive (Set.intersection a b)
  Positive a <> Negative b = Positive (Set.difference a b)
  Negative a <> Positive b = Positive (Set.difference b a)
  Negative a <> Negative b = Negative (Set.union a b)

-- | The term that excludes nothing.
instance Monoid Term where
  mempty = Negative Set.empty

instance MonoidNull Term where
  null (Positive _) = False
  null (Negative versions) = Set.null versions

negateTerm :: Term -> Term
negateTerm (Positive versions) = Negative versions
negateTerm (Negative versions) = Positive versions

-- | Every value that satisfies the first term satisfies the second.
subsetOf :: Term -> Term -> Bool
subsetOf (Positive a) (Positive b) = Set.isSubsetOf a b
subsetOf (Positive a) (Negative b) = Set.disjoint a b
subsetOf (Negative _) (Positive _) = False
subsetOf (Negative a) (Negative b) = Set.isSubsetOf b a

-- | No value satisfies both terms.
disjointTerms :: Term -> Term -> Bool
disjointTerms (Positive a) (Positive b) = Set.disjoint a b
disjointTerms (Positive a) (Negative b) = Set.isSubsetOf a b
disjointTerms (Negative a) (Positive b) = Set.isSubsetOf b a
disjointTerms (Negative _) (Negative _) = False

-- | A set of terms that cannot all hold.
data Incompat = Incompat
  { incTerms :: !(MonoidMap Var Term),
    incKind :: !Kind
  }
  deriving (Eq, Show)

-- | Where an incompatibility comes from. The root and the dependencies
-- are the external facts; a derived incompatibility names the two it was
-- combined from.
data Kind
  = -- | The root must be in the plan.
    KindRoot
  | -- | The root needs a package in a range. The flag says that the
    -- package has no candidate at all.
    KindRootNeeds !PackageName !VersionRange !Bool
  | -- | A constraint forbids the versions of a package outside a range.
    KindConstraint !PackageName !VersionRange
  | -- | The positive terms, a package with its flags, need a package in a
    -- range. The flag says that the package has no candidate at all.
    KindDependency !PackageName !VersionRange !Bool
  | -- | A version of a package has a searchable flag.
    KindFlag !PackageName !FlagName
  | -- | The library of a version of a package is not buildable on the
    -- target, with the flags of the terms.
    KindUnbuildable !PackageName
  | KindDerived !IncompatId !IncompatId
  deriving (Eq, Show)

-- | One assignment of the partial solution: a decision when it has no
-- cause, else the derivation from the incompatibility it names.
data Assigned = Assigned
  { asgVar :: !Var,
    asgTerm :: !Term,
    asgLevel :: !Int,
    asgCause :: !(Maybe IncompatId)
  }

data Partial = Partial
  { -- | Newest first.
    partialHistory :: ![Assigned],
    -- | The intersection of the terms of each variable.
    partialTerms :: !(MonoidMap Var Term),
    partialDecisions :: !(Map Var Version),
    partialLevel :: !Int
  }

emptyPartial :: Partial
emptyPartial = Partial [] MonoidMap.empty Map.empty 0

assign :: Assigned -> Partial -> Partial
assign assigned partial =
  partial
    { partialHistory = assigned : partialHistory partial,
      partialTerms = MonoidMap.adjust (asgTerm assigned <>) (asgVar assigned) (partialTerms partial),
      partialDecisions =
        case (asgCause assigned, asgTerm assigned) of
          (Nothing, Positive versions) | [version] <- Set.toList versions -> Map.insert (asgVar assigned) version (partialDecisions partial)
          _ -> partialDecisions partial
    }

decideIn :: Var -> Version -> Partial -> Partial
decideIn var version partial =
  (assign (Assigned var (Positive (Set.singleton version)) level Nothing) partial) {partialLevel = level}
  where
    level = partialLevel partial + 1

-- | Drop every assignment above a decision level.
backtrackTo :: Int -> Partial -> Partial
backtrackTo level partial =
  (foldl (flip assign) emptyPartial (reverse (filter ((<= level) . asgLevel) (partialHistory partial)))) {partialLevel = level}

-- | How the partial solution stands to an incompatibility.
data Relation
  = -- | Every term holds: a conflict.
    Satisfied
  | -- | Every term but one holds, so the negation of that one follows.
    AlmostSatisfied !Var !Term
  | Inconclusive
  | Contradicted
  deriving (Eq, Show)

relationOf :: Partial -> Incompat -> Relation
relationOf partial inc = go Satisfied (MonoidMap.toList (incTerms inc))
  where
    go relation [] = relation
    go relation ((var, term) : rest)
      | subsetOf assigned term = go relation rest
      | disjointTerms assigned term = Contradicted
      | Satisfied <- relation = go (AlmostSatisfied var term) rest
      | otherwise = go Inconclusive rest
      where
        assigned = MonoidMap.get var (partialTerms partial)

-- | An incompatibility that no plan satisfies: no term, or the root alone.
isFailure :: Incompat -> Bool
isFailure inc =
  case MonoidMap.toList (incTerms inc) of
    [] -> True
    [(VarRoot, Positive _)] -> True
    _ -> False

-- | The first assignment at which the terms of a variable so far satisfy
-- a term, with its position in the history.
firstSatisfying :: [(Int, Assigned)] -> Var -> Term -> Maybe (Int, Assigned)
firstSatisfying history var term = go mempty history
  where
    go _ [] = Nothing
    go acc ((index, assigned) : rest)
      | asgVar assigned /= var = go acc rest
      | otherwise =
          let acc' = asgTerm assigned <> acc
           in if subsetOf acc' term then Just (index, assigned) else go acc' rest
