{-# LANGUAGE OverloadedStrings #-}

-- | Ambiguity resolution and defaulting.
--
-- Haskell 2010 section 4.3.4 makes an ambiguous type variable concrete when
-- its constraints permit only one sensible choice. A type variable @v@ is a
-- candidate when every unsolved constraint that mentions @v@ has the form
-- @C v@, at least one @C@ is a numeric class, and every @C@ is a standard
-- class. The solver then takes the first type of the default list that is an
-- instance of every @C@ in the group.
--
-- Haskell 2010 section 4.5.3 reduces a context to head normal form before
-- defaulting runs. The dictionary solver leaves a wanted such as @Eq [v]@
-- unsolved when the context @Eq v@ of the matching instance is stuck on the
-- meta-variable. This module reduces such a wanted through the instance head
-- to @Eq v@ for the group test only. Once the variable is concrete, the
-- caller solves the original wanted again.
--
-- The group test also reduces the type family applications in each
-- wanted, before and after each instance step. Thus @Show [Element [v]]@
-- becomes @Show v@ when an equation gives @Element [a] = a@.
--
-- The default list comes from the module @default@ declaration. A module
-- without one uses @(Integer, Double)@.
--
-- OverloadedStrings extends these rules as GHC does. @IsString@ counts as a
-- numeric class in the group test, and a module without a @default@
-- declaration uses @(Integer, Double, String)@. Thus @const "x"@ with an
-- otherwise unconstrained literal type gets the type @String@.
--
-- ExtendedDefaultRules relaxes the group test as GHC does. A group needs a
-- numeric class or one of the interactive classes @Show@, @Eq@, @Ord@,
-- @Foldable@, and @Traversable@. The classes of the group can be any
-- single-parameter classes. A constraint that is not of the form @C v@ does
-- not stop defaulting, and it is not in the group. A module without a @default@ declaration puts
-- @()@ and the list type constructor before the standard list. Thus
-- @print []@ defaults its element type to @()@.
module Aihc.Tc.Solve.Defaulting
  ( defaultAmbiguousMetas,
    headNormalForm,
    isNumericClassName,
    isStandardClassName,
    standardDefaultTypeNames,
  )
where

import Aihc.Tc.Constraint (Ct (..), CtOrigin (..), mkWantedCt)
import Aihc.Tc.Env (TyConInfo (..))
import Aihc.Tc.Generalize (predMetaVars)
import Aihc.Tc.Monad (TcM, freshEvVar, getDefaultTypes, getExtendedDefaultRules, getOverloadedStrings, listTyConType, lookupTyCon, reductionOverflowed, stringType, tcSpeculate, unitType, writeMetaTv)
import Aihc.Tc.Solve.Dict (DictResult (..), contextByInstance, solveDict)
import Aihc.Tc.Solve.Family (reducePredFamilies)
import Aihc.Tc.Types (Exact (..), Pred (..), TcType (..), TyCon (..), Unique)
import Aihc.Tc.Zonk (zonkPred)
import Control.Monad ((<=<))
import Data.Either (lefts, rights)
import Data.List (nub)
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)

-- | Apply Haskell 2010 defaulting to the ambiguous meta-variables of a set of
-- unsolved constraints.
--
-- @keep@ holds the meta-variables that the enclosing binding still
-- generalizes over, plus those that the environment mentions. Defaulting
-- never touches them, so an inferred @Num a => a -> a@ stays polymorphic.
--
-- The result reports whether any meta-variable got a solution. A caller that
-- gets 'True' must solve its constraints again, because the new solutions can
-- discharge them.
defaultAmbiguousMetas :: [Unique] -> [Ct] -> TcM Bool
defaultAmbiguousMetas keep constraints = do
  reduced <- concat <$> mapM headNormalForm constraints
  -- Most constraint sets have no ambiguous meta-variable. The candidate
  -- types come from a search of all visible type constructors, so the
  -- search runs only when a meta-variable needs a candidate.
  case filter (`notElem` keep) (nub (concatMap predMetaVars reduced)) of
    [] -> pure False
    ambiguous -> do
      rules <- DefaultingRules <$> getOverloadedStrings <*> getExtendedDefaultRules
      candidates <- defaultCandidateTypes rules
      if null candidates
        then pure False
        else do
          results <- mapM (defaultOneMeta rules candidates reduced) ambiguous
          pure (or results)

-- | The head normal form of a constraint, after the reduction of its type
-- family applications. The view binds no evidence.
headNormalForm :: Ct -> TcM [Pred]
headNormalForm constraint = do
  -- The solver stopped this constraint at its depth limit. The program has
  -- that error, and the parts of the constraint grow without end here too.
  predicate <- zonkPred (ctPred constraint)
  overflowed <- reductionOverflowed predicate
  if overflowed
    then pure [predicate]
    else reduceToHeadNormalForm constraint

-- | Reduce a class constraint to head normal form through the instance that
-- matches it, as Haskell 2010 section 4.5.3 does before defaulting.
--
-- A constraint on a bare meta-variable is already in head normal form. A
-- constraint that exactly one instance matches becomes the instance
-- context under the match substitution, reduced again. Any other
-- constraint stays as it is, so it blocks defaulting as before.
--
-- The instance must match the normal form of the constraint for its givens,
-- as in the solver (see 'contextByInstance'). With the given @a ~ Char@ and
-- the instances @C t b@ and @C Char Int@, the constraint @C a b0@ waits for
-- the type of @b0@. It then stays as it is, and @b0@ gets no default.
--
-- The reduction is only a view for the group test. It binds no evidence and
-- no kind meta-variable. The depth limit stops an instance chain that does
-- not terminate.
--
-- The reduction goes one instance step at a time for all the parts, and it
-- reduces each different part one time. An instance can need one constraint
-- at two places, or it can need itself again. If each place was reduced,
-- each step would double the work. A part that comes again adds no
-- constraint to the group.
reduceToHeadNormalForm :: Ct -> TcM [Pred]
reduceToHeadNormalForm constraint = go reductionDepthLimit Set.empty [ctPred constraint]
  where
    go _ _ [] = pure []
    go depth seen parts = do
      predicates <- mapM (reducePredFamilies <=< zonkPred) parts
      let new = Set.fromList (map Exact predicates) `Set.difference` seen
      steps <- mapM (step depth) (Set.toList new)
      (lefts steps <>) <$> go (depth - 1) (new <> seen) (concat (rights steps))
    -- The predicate if it is in head normal form, or else its parts.
    step depth (Exact predicate) =
      case predicate of
        ClassPred _ [TcMetaTv _] -> pure (Left predicate)
        ClassPred _ _
          | depth > 0 ->
              maybe (Left predicate) (Right . map ctPred) <$> contextByInstance constraint {ctPred = predicate}
        _ -> pure (Left predicate)

-- | The number of instance steps that 'reduceToHeadNormalForm' takes at
-- most.
reductionDepthLimit :: Int
reductionDepthLimit = 32

-- | The language extensions of the module that change defaulting.
data DefaultingRules = DefaultingRules
  { rulesOverloadedStrings :: !Bool,
    rulesExtendedDefaultRules :: !Bool
  }

-- | Default one meta-variable, if its constraint group permits it.
defaultOneMeta :: DefaultingRules -> [TcType] -> [Pred] -> Unique -> TcM Bool
defaultOneMeta rules candidates constraints unique =
  case defaultableGroup rules unique constraints of
    Nothing -> pure False
    Just classes -> do
      solution <- firstSatisfying candidates classes
      case solution of
        Nothing -> pure False
        Just ty -> do
          writeMetaTv unique ty
          pure True

-- | The classes constraining one meta-variable, when the Haskell 2010 rule
-- allows defaulting it.
--
-- Every constraint that mentions the variable must be a single-parameter
-- class constraint applied to the bare variable. The constraints are in
-- head normal form, so @C [v]@ reaches here only when no instance reduces
-- it. Such a constraint, @C v w@, or an unsolved equality blocks
-- defaulting, as does a non-standard class or a group without a numeric
-- class. Under OverloadedStrings, @IsString@ counts as a numeric class.
-- Under ExtendedDefaultRules, an interactive class also permits the group,
-- and the group can contain a non-standard class. The group then has only
-- the constraints of the form @C v@, and the other constraints do not block
-- defaulting.
defaultableGroup :: DefaultingRules -> Unique -> [Pred] -> Maybe [TyCon]
defaultableGroup rules unique constraints = do
  classes <-
    if extended
      then Just (mapMaybe classOfConstraint mentioning)
      else traverse classOfConstraint mentioning
  let names = map tyConName classes
  if any permitsDefaulting names && all isAllowedClass names
    then Just (nub classes)
    else Nothing
  where
    mentioning = [predicate | predicate <- constraints, unique `elem` predMetaVars predicate]

    -- GHC keeps only the constraints of the form @C v@ in the group under
    -- ExtendedDefaultRules. Another constraint that mentions @v@, such as
    -- @C [v]@ with no instance that reduces it, does not stop defaulting.
    -- The caller solves that constraint again after defaulting.
    extended = rulesExtendedDefaultRules rules

    permitsDefaulting name =
      isNumericClassName name
        || (rulesOverloadedStrings rules && name == "IsString")
        || (extended && isInteractiveClassName name)

    isAllowedClass name = extended || isStandardClassName name

    classOfConstraint predicate =
      case predicate of
        ClassPred className [TcMetaTv argument]
          | argument == unique -> Just className
        _ -> Nothing

-- | The first candidate type that is an instance of every class in the group.
firstSatisfying :: [TcType] -> [TyCon] -> TcM (Maybe TcType)
firstSatisfying [] _ = pure Nothing
firstSatisfying (candidate : rest) classes = do
  ok <- allM (hasInstance candidate) classes
  if ok
    then pure (Just candidate)
    else firstSatisfying rest classes

-- | Whether a type is an instance of a class.
--
-- The trial runs the real dictionary solver so that superclasses and
-- instance contexts count, then discards everything it did.
hasInstance :: TcType -> TyCon -> TcM Bool
hasInstance ty className = tcSpeculate $ do
  evidence <- freshEvVar
  let constraint = mkWantedCt (ClassPred className [ty]) evidence (InstOrigin (tyConName className)) Nothing
  result <- solveDict constraint
  case result of
    DictSolved -> pure True
    DictStuck _ -> pure False

-- | The candidate types that defaulting may choose from.
--
-- Under OverloadedStrings, a module without a @default@ declaration also
-- has @String@ after the standard list. Under ExtendedDefaultRules, such a
-- module has @()@ and @[]@ before the standard list. A @default@
-- declaration replaces the full list in both cases, as in GHC.
defaultCandidateTypes :: DefaultingRules -> TcM [TcType]
defaultCandidateTypes rules = do
  declared <- getDefaultTypes
  case declared of
    Just types -> pure types
    Nothing -> do
      standard <- mapMaybe (fmap standardType) <$> mapM lookupTyCon standardDefaultTypeNames
      prefix <-
        if rulesExtendedDefaultRules rules
          then sequence [unitType, listTyConType]
          else pure []
      suffix <-
        if rulesOverloadedStrings rules
          then pure <$> stringType
          else pure []
      pure (prefix <> standard <> suffix)
  where
    standardType info = TcTyCon (tciTyCon info) []

-- | The Haskell 2010 default list for a module without a @default@
-- declaration.
standardDefaultTypeNames :: [Text]
standardDefaultTypeNames = ["Integer", "Double"]

-- | The numeric classes of the Haskell 2010 report. A defaultable group must
-- contain at least one of them.
isNumericClassName :: Text -> Bool
isNumericClassName name =
  name `elem` ["Num", "Real", "Integral", "Fractional", "Floating", "RealFrac", "RealFloat"]

-- | The interactive classes of GHC. Under ExtendedDefaultRules, one of them
-- in a group permits defaulting as a numeric class does.
isInteractiveClassName :: Text -> Bool
isInteractiveClassName name =
  name `elem` ["Show", "Eq", "Ord", "Foldable", "Traversable"]

-- | The standard classes. Defaulting refuses a group that mentions a class
-- outside this set, so a user class never gets a defaulted argument.
isStandardClassName :: Text -> Bool
isStandardClassName name =
  isNumericClassName name
    || name
      `elem` [ "Eq",
               "Ord",
               "Show",
               "Read",
               "Enum",
               "Bounded",
               "Ix",
               "Functor",
               "Applicative",
               "Alternative",
               "Monad",
               "MonadPlus",
               "MonadFail",
               "Foldable",
               "Traversable",
               "Semigroup",
               "Monoid",
               "IsString"
             ]

allM :: (Monad m) => (a -> m Bool) -> [a] -> m Bool
allM _ [] = pure True
allM predicate (x : xs) = do
  ok <- predicate x
  if ok then allM predicate xs else pure False
