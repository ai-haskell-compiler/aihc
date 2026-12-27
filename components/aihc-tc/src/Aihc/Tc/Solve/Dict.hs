{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Dictionary (class constraint) solver.
--
-- For the MVP, this is a stub. The full implementation will match
-- wanted class constraints against given dictionaries and instance
-- declarations.
module Aihc.Tc.Solve.Dict
  ( solveDict,
    couldMatchLater,
    solveDictWithGivens,
    DictResult (..),
    callStackOrigin,
    isDefaultedImplicitParam,
    reportUnsolvedDict,
    splitTypeable,
    reduceByInstance,
    classFieldTypes,
    mostSpecificInstances,
    matchInstanceKinds,
    typeLitClassSort,
    rewritePredicateWithRules,
  )
where

import Aihc.Resolve (PackageId (..), ResolutionNamespace (..), SourceLocation (..), fieldOnlyName, fieldSelectorName)
import Aihc.Tc.Annotations (renderPred, renderTcType)
import Aihc.Tc.Constraint
import Aihc.Tc.Env (ClassInfo (..), DataConFieldInfo (..), DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), InstanceInfo (..), TyConFlavor (..), TyConInfo (..), classFieldTypes, superClassPred)
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence (CallSite (..), Coercion (..), EvTerm (..), TypeableKind (..), TypeableTyCon (..))
import Aihc.Tc.Instantiate (Instantiation (..), instantiateWithArgs)
import Aihc.Tc.Kind (bindKindMeta, kindMentionsMeta, refineKeptKindArguments, tcTypeKind, typeVariableUniques, unifyKinds, zonkKind)
import Aihc.Tc.Match (matchInstanceHead, matchTypes, openHeadKinds)
import Aihc.Tc.Monad ( sourceLocation,TcM, TcState (..), TcTables (..), abortTc, addRecursiveGroupBinding, bindEvidence, clearFailedDicts, emitError, forgetReductionOverflow, freshEvVar, freshMetaTvOfKind, freshSkolemTv, getClassInstancesForArguments, getDataFamilyInstances, getGivenPredicates, getKinds, getRecursiveDictionaries, getRecursiveGroup, getTcState, getWiring, getsTables, implicitParamType, injectivityFuel, injectivityFuelUsed, isFailedDict, isTermVisible, lookupClass, lookupClassByName, lookupDataType, lookupEvidence, lookupRecursiveGroup, lookupSolvedDict, lookupTermPackages, lookupTyConByIdentity, modifyTcState, recordFailedDict, recordReductionOverflow, recordSolvedDict, reductionOverflowed, setRecursiveGroup, undeterminedTypeOfKind, wiredTyCon, wiredTyConIdentity, withErrorTracking, withGivenPredicates, withRecursiveDictionary)
import Aihc.Tc.Solve.Coercible (isCoercibleClass, solveCoercible, solveCoercibleFromGivens)
import Aihc.Tc.Solve.Congruence (KindContext, allGivenEqualities, currentKindContext, cycleBreakers, proveGivenEquality, rewriteApplicationPrefix, rewriteTyConArguments, stuckGivenConstraints)
import Aihc.Tc.Solve.Decompose (projectNominalEquality)
import Aihc.Tc.Solve.Equality (EqResult (..), solveEquality)
import Aihc.Tc.Solve.Family (irreduciblePred, isFamilyHeadedApplication, isTypeFamilyApplication, isTypeFamilyTyCon, normalizeFamilyPred, reclassifyIrreduciblePred, reducePredFamilies, reduceTypeFamilies, tyVarOccursOutsideFamilies)
import Aihc.Tc.Solve.FunDep (improveFromGivens, improveFunDeps, improveSuperClassEqualities, superClassClosure, superClassFuel)
import Aihc.Tc.Solve.Injective (improveInjectivity)
import Aihc.Tc.Solve.KindMatch (matchInstanceKinds, matchKinds)
import Aihc.Tc.Tidy (predMetas)
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyDeferring)
import Aihc.Tc.Wiring (TcWiring (..))
import Aihc.Tc.Zonk (zonkImplicitParamPred, zonkPred, zonkType)
import Control.Applicative ((<|>))
import Control.Monad (foldM, foldM_, guard, when, zipWithM, zipWithM_, (<=<), (>=>))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT (..), runMaybeT)
import Data.Char (isAlphaNum, isUpper)
import Data.List (elemIndex, partition, sortOn)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Result of attempting to solve a dictionary constraint.
data DictResult
  = -- | Solved by given or instance.
    DictSolved
  | -- | Cannot solve yet; leave in inert set.
    DictStuck !Ct
  deriving (Show)

-- | Attempt to solve a dictionary (class) constraint.
--
-- This covers the Haskell 2010 instance path used by the current Prelude:
-- match a wanted class predicate against an in-scope instance head, solve the
-- instance context recursively, and bind the wanted evidence to a dictionary
-- term. The plain entry point has no local givens; annotation generation uses
-- 'solveDictWithGivens' when elaborating inside a qualified binding.
solveDict :: Ct -> TcM DictResult
solveDict = solveDictWithGivens []

-- | A wanted that left a pattern branch keeps the givens of the branch,
-- so they join the givens of the caller.
solveDictWithGivens :: [Pred] -> Ct -> TcM DictResult
solveDictWithGivens givens ct = do
  outerGivens <- getGivenPredicates
  -- The kind computations of the solver read the given kind equalities
  -- from the scope (see 'Aihc.Tc.Kind.refineGivenKind'). Thus, the givens
  -- of the branch must be in scope too, and not only in the list.
  let branchGivens = givens <> map ctPred (ctBranchGivens ct)
  -- The failed wanteds are for one top-level solve only. Another solve can
  -- start after a unification that changes the result.
  clearFailedDicts
  result <-
    withGivenPredicates branchGivens $
      solveDictWithGivensVisited [] (branchGivens <> outerGivens) ct
  clearFailedDicts
  -- A wanted that an instance candidate overflowed and another candidate
  -- solved keeps no record of the overflow.
  case result of
    DictSolved -> zonkPred (ctPred ct) >>= forgetReductionOverflow
    DictStuck _ -> pure ()
  pure result

solveDictWithGivensVisited :: [Pred] -> [Pred] -> Ct -> TcM DictResult
solveDictWithGivensVisited visited givens ct0 = do
  -- A given that came from a stored superclass type may still be headed by
  -- a family; see 'normalizeFamilyPred'.
  givens' <- mapM normalizeFamilyPred givens
  predicate <- normalizeFamilyPred (ctPred ct0)
  solveNormalizedDict visited givens' ct0 {ctPred = predicate}

-- | Restore the state from before a failed attempt, but keep a recorded
-- reduction overflow, so that the report of the wanted can name it. Keep
-- the failed wanteds too: a failure does not depend on the state of the
-- failed attempt.
restoreKeepingOverflow :: TcState -> TcM ()
restoreKeepingOverflow saved =
  modifyTcState $ \state ->
    let current = tcsTables state
     in saved {tcsTables = (tcsTables saved) {tcsReductionOverflow = tcsReductionOverflow current, tcsFailedDicts = tcsFailedDicts current}}

-- | The maximum number of nested reduction steps of one wanted, as the
-- default of GHC's @-freduction-depth@.
reductionDepthLimit :: Int
reductionDepthLimit = 200

-- | Do a search through the superclasses of a class only when a superclass
-- of the class, at some depth, can be the class of the wanted. Otherwise
-- the result is 'Nothing'.
--
-- The superclasses of a given are found again for each wanted, and each
-- time their kinds are matched. The instances of @morpheus-graphql-server@
-- have many givens and many wanteds, and this search made the type check
-- of a module take more than 15 minutes. The classes of the superclasses do
-- not depend on the arguments, so this check does no kind work.
whenSuperClassCanGive :: TyCon -> Pred -> TcM (Maybe a) -> TcM (Maybe a)
whenSuperClassCanGive source target search = do
  possible <- superClassCanGive source target
  if possible then search else pure Nothing

-- | Whether a superclass of the class, at some depth, can be the class of
-- the predicate. The answer is 'True' for a predicate that is not a class
-- predicate, and for a class with a superclass that is not a class or a
-- quantified class, such as @gql a@ with a variable @gql@ or a family
-- application. A substitution can make such a superclass any class.
superClassCanGive :: TyCon -> Pred -> TcM Bool
superClassCanGive source target =
  case target of
    ClassPred targetClass _ -> do
      kinds <- getKinds
      search kinds targetClass [] [source]
    _ -> pure True
  where
    search _ _ _ [] = pure False
    search kinds targetClass seen (current : rest)
      | current `elem` seen = search kinds targetClass seen rest
      | otherwise = do
          info <- lookupClass current
          case info >>= traverse (superClassHeads kinds) . ciSuperClassTypes of
            Nothing -> pure True
            Just heads
              | targetClass `elem` concat heads -> pure True
              | otherwise -> search kinds targetClass (current : seen) (concat heads <> rest)
    -- The classes that a declared superclass can give, or 'Nothing' when
    -- they are not known.
    superClassHeads kinds declared =
      case constraintTypeToPred kinds declared of
        Just (ClassPred superClass _) -> Just [superClass]
        Just (QuantifiedPred _ _ (ClassPred superClass _)) -> Just [superClass]
        Just EqPred {} -> Just []
        Just IParamPred {} -> Just []
        _ -> Nothing

solveNormalizedDict :: [Pred] -> [Pred] -> Ct -> TcM DictResult
solveNormalizedDict visited givens ct = do
  kindContext <- currentKindContext
  -- The solver records the wanted in 'visited' and in the recursive
  -- dictionaries, and it compares a later wanted with these records. Thus
  -- the wanted must be zonked. In @instance c (H c) => Box (H c)@, the
  -- wanted @Box f@ with @f := H Box@ comes back from the context as @Box (H
  -- Box)@. If the record is @Box f@, the solver does not see the loop.
  predicate <- zonkPred (ctPred ct)
  solveNormalizedDictWith kindContext visited givens ct {ctPred = predicate}

solveNormalizedDictWith :: KindContext -> [Pred] -> [Pred] -> Ct -> TcM DictResult
solveNormalizedDictWith kindContext visited givens ct
  -- Each level of 'visited' is one step of instance or superclass
  -- reduction. An instance such as @instance Loop [a] => Loop a@ makes a
  -- larger wanted at each step, and the reduction does not end. GHC stops
  -- it at its reduction depth limit, 200 by default, and so does the solver
  -- here. The wanted then stays unsolved.
  | length visited >= reductionDepthLimit = do
      -- The record names the wanted that started the reduction: the
      -- oldest entry of 'visited'.
      recordReductionOverflow =<< zonkPred (last (ctPred ct : visited))
      pure (DictStuck ct)
  | ctPred ct `elem` visited = do
      -- A wanted that comes back to a dictionary that an instance is
      -- building names that dictionary. The loop goes through the
      -- instance, so the recursive dictionary is productive. Any other
      -- loop cannot be solved.
      recursive <- getRecursiveDictionaries
      if ctPred ct `elem` recursive
        then do
          bindEvidence (ctEvVar ct) (EvGiven (ctPred ct))
          pure DictSolved
        else pure (DictStuck ct)
  | otherwise =
      case ctPred ct of
        ClassPred className args -> do
          args' <- mapM (reduceTypeFamilies <=< zonkType) args
          kinds <- getKinds
          case implicitParamClassPred kinds className args' of
            -- A wanted @IP "x" a@, as from @ip \@"x"@, is the implicit
            -- parameter @?x :: a@. Its evidence is the value of the
            -- parameter.
            Just implicitParam ->
              solveNormalizedDict visited givens ct {ctPred = implicitParam}
            Nothing -> do
              givens' <- mapM zonkGivenPred givens
              solveClassCached className args' givens'
        IrredPred constraint -> do
          -- A stuck constraint says nothing until its families reduce. Once
          -- they do it is an ordinary constraint -- a class, an equality, or
          -- the empty constraint tuple -- and the ordinary machinery solves
          -- it and builds its dictionary.
          reduced <- reduceTypeFamilies =<< zonkType constraint
          reclassified <- irreduciblePred reduced
          case reclassified of
            Just equality@(EqPred left right) -> do
              -- A constraint family can reduce to an equality.
              -- Its dictionary contains the checked coercion as a field.
              proof <- freshEvVar
              result <- withGivenPredicates givens (solveEquality ct {ctPred = equality, ctEvVar = proof})
              case result of
                EqSolved -> do
                  kinds <- getKinds
                  let constructor = case collectTypeApplications reduced of
                        (TcTyCon tyCon _, _) | isEqualityTyCon kinds tyCon -> tyCon
                        _ -> kindsEqualityTyCon kinds
                  checkedProof <- lookupEvidence proof
                  case checkedProof of
                    Just (EvCoercion coercion) -> bindEvidence (ctEvVar ct) (EvEqualityDict constructor left right coercion)
                    _ -> abortTc "equality dictionary has no checked coercion"
                  pure DictSolved
                _ -> pure (DictStuck ct {ctPred = IrredPred reduced})
            Just solvable ->
              solveDictWithGivensVisited (ctPred ct : visited) givens ct {ctPred = solvable}
            Nothing -> do
              -- A stuck constraint is discharged by a given of the same
              -- shape, or by a superclass of one: @1 <= SeedSize g@ is a
              -- superclass of @SeedGen g@, and an instance for @SeedGen
              -- (StateGen g)@ owes it for @SeedSize (StateGen g)@, which
              -- reduces to the given's.
              givens' <- mapM zonkGivenPred givens
              evidence <- firstGivenOrSuperclass (ctPred ct : visited) (IrredPred reduced) givens'
              case evidence of
                Just given -> do
                  bindEvidence (ctEvVar ct) given
                  pure DictSolved
                Nothing -> do
                  rules <- givenRewriteRuleSets givens'
                  -- The rules can rewrite a stuck given to the wanted: with
                  -- the given @p ~ Wrapped arr@, the given @Constraints k p@
                  -- is the wanted @Constraints k (Wrapped arr)@.
                  fromGivens <- firstRuleSet (\ruleSet -> rewrittenIrreducibleGiven (ctPred ct : visited) ruleSet (IrredPred reduced) givens') rules
                  case fromGivens of
                    Just given -> do
                      bindEvidence (ctEvVar ct) given
                      pure DictSolved
                    Nothing -> do
                      rewrittenStuck <- rewrittenStuckGiven (ctPred ct : visited) (IrredPred reduced) givens'
                      case rewrittenStuck of
                        Just given -> do
                          bindEvidence (ctEvVar ct) given
                          pure DictSolved
                        Nothing -> do
                          result <- tryIrreducibleRules (ctPred ct : visited) givens' reduced rules
                          case result of
                            DictSolved -> pure DictSolved
                            DictStuck _ -> do
                              congruent <- congruentIrreducibleGiven givens' reduced
                              case congruent of
                                Just given -> do
                                  bindEvidence (ctEvVar ct) given
                                  pure DictSolved
                                Nothing -> pure result
        quantified@QuantifiedPred {} -> solveQuantifiedWanted visited givens quantified
        EqPred {} -> pure (DictStuck ct)
        IParamPred name payload -> do
          payload' <- zonkType payload
          givens' <- mapM zonkGivenPred givens
          -- The innermost binding of the name wins. Givens are outermost first.
          case [given | given@(IParamPred givenName _) <- reverse givens', givenName == name] of
            given@(IParamPred _ givenPayload) : _ -> do
              -- The name determines the type of an implicit parameter.
              -- A type family application in the payload can stay stuck
              -- until a later improvement solves a meta variable, as
              -- @Token s@ waits for a functional dependency to find @s@.
              -- Then the wanted stays and the solver tries it again.
              deferred <- unifyDeferring (ctLoc ct) (ctOrigin ct) payload' givenPayload
              if null deferred
                then do
                  implicitParamEvidence ct name givenPayload (EvGiven given) >>= bindEvidence (ctEvVar ct)
                  pure DictSolved
                else pure (DictStuck ct)
            _ -> pure (DictStuck ct)
  where
    -- The solver keeps two caches of class wanteds, by their givens and
    -- their zonked predicate.
    --
    -- A solved wanted with no meta variables, in the givens and in the
    -- predicate, has the same evidence each time that the solver meets it.
    -- The solver keeps this evidence for the declaration, as GHC does. A
    -- wanted with a meta variable is not in this cache, because its
    -- solution can unify the meta variable.
    --
    -- A failed wanted stays failed for the rest of one top-level solve.
    -- The given equalities can rewrite a wanted in many orders to the same
    -- wanted. In @morpheus-graphql-server@, two givens @UseNamedResolver
    -- n r g v ~ ctx@ with different variables give 16 forms of one stuck
    -- wanted, and the search met them hundreds of thousands of times. A
    -- failure that a reduction overflow caused is not kept, because a
    -- shorter path can solve the wanted. A success clears the failures,
    -- because a failure can depend on a loop through a wanted that is now
    -- solved.
    solveClassCached className args' givens' = do
      let predicate = ClassPred className args'
          cacheable = not (any mentionsAnyMeta (predicate : givens'))
      grouped <- lookupRecursiveGroup givens' (ctPred ct)
      cached <- if cacheable then lookupSolvedDict givens' predicate else pure Nothing
      knownFailure <- isFailedDict givens' predicate
      case (grouped, cached) of
        (Just binding, _) -> do
          bindEvidence (ctEvVar ct) (EvGiven binding)
          pure DictSolved
        (Nothing, Just evidence) -> do
          bindEvidence (ctEvVar ct) evidence
          pure DictSolved
        (Nothing, Nothing)
          | knownFailure -> pure (DictStuck ct)
          | otherwise -> do
              overflowBefore <- getsTables tcsReductionOverflow
              (result, failed) <- withErrorTracking (solveClass className args' givens')
              case result of
                DictSolved -> do
                  clearFailedDicts
                  when (cacheable && not failed) $ do
                    evidence <- lookupEvidence (ctEvVar ct)
                    recursive <- (<>) <$> getRecursiveDictionaries <*> groupPredicates
                    case evidence of
                      -- Evidence that names a recursive dictionary is
                      -- correct only in the body of that dictionary. A
                      -- binding of the open group is such a dictionary.
                      -- Evidence that names an evidence variable depends
                      -- on other wanteds.
                      --
                      -- A closed group of recursive dictionaries is correct
                      -- evidence, but each use of the cache puts a full copy
                      -- of the group in the program. A copy can occur in the
                      -- binding of a later group, so the copies nest. In
                      -- futhark Futhark.IR.MCMem, one method got 3,951 copies
                      -- of one group. Thus, the solver solves such a wanted
                      -- again, in the group that is open at that place.
                      Just term
                        | not (mentionsEvidenceVariable term),
                          not (containsRecursiveDictionary term),
                          not (any (`mentionsGiven` term) recursive) ->
                            recordSolvedDict givens' predicate term
                      _ -> pure ()
                DictStuck _ -> do
                  overflowAfter <- getsTables tcsReductionOverflow
                  when (overflowAfter == overflowBefore) (recordFailedDict givens' predicate)
              pure result

    -- The predicates that name the bindings of the open group.
    groupPredicates = maybe [] (map (\(binding, _, _) -> binding) . Map.elems) <$> getRecursiveGroup

    -- The kinds of type variables count too, as in 'kindMentionsMeta'.
    mentionsAnyMeta predicate = kindMentionsMeta (TcQualTy [predicate] TcArrowTy)

    solveClass className rawArgs givens' = do
      args' <- improveUnsatisfiable className rawArgs givens'
      coercibleClass <- isCoercibleClass className
      withDictClass <- (className ==) <$> wiredTyConIdentity tcWiringWithDictTyCon
      hasFieldClass <- (`isHasFieldClass` className) <$> getWiring
      literalSort <- (`typeLitClassSort` className) <$> getWiring
      typeableClass <- (`isTypeableClass` className) <$> getWiring
      givenEvidence <- givenDict (ctPred ct : visited) givens' className args'
      case givenEvidence of
        Just evidence -> do
          bindEvidence (ctEvVar ct) evidence
          pure DictSolved
        Nothing -> do
          -- A functional dependency with a given can solve a meta
          -- variable of the wanted. The given then solves the wanted, and
          -- no instance has to match it. See 'improveFromGivens'.
          improved <- improveFromGivens givens' (ClassPred className args')
          if improved
            then mapM zonkType args' >>= \improvedArgs -> solveClass className improvedArgs givens'
            else solveWithoutGiven className args' givens' coercibleClass withDictClass hasFieldClass typeableClass literalSort

    solveWithoutGiven className args' givens' coercibleClass withDictClass hasFieldClass typeableClass literalSort =
      case (tyConName className, args') of
        (_, [constraintType, methodType]) | withDictClass -> tryWithDict className constraintType methodType
        (_, [left, right]) | coercibleClass -> do
          info <- lookupClass className
          solved <- case info of
            Just classInfo
              | null (ciMethods classInfo),
                null (ciSuperClassTypes classInfo) -> do
                  -- A Coercible superclass of a given is a given
                  -- too: @class Coercible a (Old a) => Newtype a@
                  -- gives @Coercible (Old a) a@ by symmetry.
                  closure <- superClassClosure givens'
                  direct <- solveCoercible className closure (nestedCoercible className givens') left right
                  if direct
                    then pure True
                    else solveCoercibleFromGivens className closure left right
            _ -> pure False
          if solved
            then do
              bindEvidence (ctEvVar ct) (EvCoercible className left right)
              pure DictSolved
            else pure (DictStuck ct)
        (_, [ty]) | typeableClass -> do
          result <- solveThroughGivenEqualities (ctPred ct : visited) givens' className args'
          case result of
            DictSolved -> pure DictSolved
            DictStuck _ -> tryTypeable className ty
        (_, [ty]) | Just matchesSort <- literalSort -> tryTypeLitOrGivens (ctPred ct : visited) givens' className args' matchesSort ty
        ("HasField", _)
          | hasFieldClass -> do
              solved <- solveHasField ct className args'
              if solved then pure DictSolved else solveFromInstances className args' givens'
        _ -> solveFromInstances className args' givens'

    -- A stuck given can be equal to the stuck wanted only through a chain
    -- of given equalities and reductions. With the givens @s ~ 'R r@, @'R
    -- (x ': r) ~ E x ('R r)@ and @U (Map f (E x s)) ~ U (E x s)@, the
    -- wanted @UR (f x ': MapR f r)@ is the left side after the rewrites
    -- and reductions, and the given @U (E x s)@ is the right side. The
    -- congruence closure finds that chain, and the given dictionary is
    -- cast along it.
    congruentIrreducibleGiven givens' wanted = firstCongruent [given | given@IrredPred {} <- givens']
      where
        firstCongruent [] = pure Nothing
        firstCongruent (given@(IrredPred constraint) : rest) = do
          proof <- proveGivenEquality givens' wanted constraint
          case proof of
            Just coercion -> pure (Just (EvCast (EvGiven given) (Sym coercion)))
            Nothing -> firstCongruent rest
        firstCongruent (_ : rest) = firstCongruent rest

    -- A class given can be equal to the wanted only through equalities
    -- that no given states as written. In @withReactive@ of @apecs@, the
    -- givens are @Has w (Elem r)@, @Storage (Elem r) ~ Reactive r s@ and
    -- the superclass @Elem (Storage (Elem r)) ~ Elem r@. The wanted is
    -- @Has w (Elem s)@. The rewrite of the superclass with the second
    -- given reduces to @Elem s ~ Elem r@. The congruence closure finds
    -- this chain, and the given dictionary is cast along it.
    congruentClassGiven allGivens className args =
      firstCongruent [(given, givenArgs) | given@(ClassPred givenClass givenArgs) <- allGivens, givenClass == className, length givenArgs == length args]
      where
        firstCongruent [] = pure Nothing
        firstCongruent ((given, givenArgs) : rest) = do
          proofs <- proveAll givenArgs args
          case proofs of
            Just coercions -> pure (Just (EvCast (EvGiven given) (TyConAppCo className givenArgs coercions [])))
            Nothing -> firstCongruent rest
        proveAll [] [] = pure (Just [])
        proveAll (givenArg : givenRest) (wantedArg : wantedRest) = do
          proof <- proveGivenEquality allGivens givenArg wantedArg
          case proof of
            Nothing -> pure Nothing
            Just coercion -> fmap (coercion :) <$> proveAll givenRest wantedRest
        proveAll _ _ = pure Nothing

    -- A @WithDict cls meth@ wanted is solved when @cls@ is a class with one
    -- method and no superclasses, and @meth@ equals the type of that method.
    tryWithDict adapter constraintType methodType = do
      target <- reclassifyIrreduciblePred (IrredPred constraintType)
      evidence <- runMaybeT $ do
        ClassPred targetClass targetArguments <- pure target
        adapterInfo <- MaybeT (lookupClass adapter)
        targetInfo <- MaybeT (lookupClass targetClass)
        guard (null (ciSuperClassTypes targetInfo) && length (ciMethods targetInfo) == 1)
        guard (length targetArguments == length (ciTyVars targetInfo))
        substitution <- MaybeT (matchInstanceKinds (ciTyVars targetInfo) (classArguments targetInfo targetArguments))
        [adapterField] <- pure (classFieldTypes adapterInfo (classArguments adapterInfo [constraintType, methodType]))
        [targetMethod] <- pure (classFieldTypes targetInfo substitution)
        Just (EvCoercion proof) <- lift (solveSubPred visited (EqPred methodType targetMethod))
        pure (EvWithDict adapter [constraintType, methodType] adapterField targetClass targetArguments proof)
      case evidence of
        Just solved -> do
          bindEvidence (ctEvVar ct) solved
          pure DictSolved
        Nothing -> pure (DictStuck ct)

    classArguments info arguments = Map.fromList (zip (map tvUnique (ciTyVars info)) arguments)

    -- A wanted @Unsatisfiable msg@ with an unknown message, as the call
    -- @unsatisfiable@ gives, takes the message of the innermost given of
    -- the class. GHC solves each wanted in the scope of such a given.
    improveUnsatisfiable className args zonkedGivens = do
      unsatisfiableClass <- (`isUnsatisfiableClass` className) <$> getWiring
      case args of
        [message@TcMetaTv {}] | unsatisfiableClass -> do
          outerGivens <- mapM zonkGivenPred =<< getGivenPredicates
          closure <- superClassClosure (outerGivens <> zonkedGivens)
          case reverse [given | ClassPred givenClass [given] <- closure, givenClass == className] of
            given : _ -> do
              deferred <- unifyDeferring (ctLoc ct) (ctOrigin ct) message given
              if null deferred then mapM zonkType args else pure args
            [] -> pure args
        _ -> pure args

    givenDict visited' zonkedGivens className args =
      firstGivenOrSuperclass visited' (ClassPred className args) zonkedGivens

    -- A given equality with a type family application on one side rewrites
    -- that application in the wanted: @Token s ~ Word8@ turns @Num (Token
    -- s)@ into @Num Word8@, which an instance solves, and @a ~ Tokens s@
    -- turns @IsString (Tokens s)@ into @IsString a@, which is a given. A
    -- given equality between two rigid variables, or between a rigid
    -- variable and another type, rewrites the variable in the same way:
    -- @a ~ b@ turns @HasSetter t a@ into @HasSetter t b@, which the
    -- superclass of a given @HasUpdate t a b@ solves. Such an equality has
    -- no preferred side, so each direction is tried as an alternative. The
    -- evidence for the rewritten wanted is cast back to the original
    -- predicate along the congruence of the given coercions.
    tryIrreducibleRules _ _ reduced [] = pure (DictStuck ct {ctPred = IrredPred reduced})
    tryIrreducibleRules visited' localGivens reduced (rules : rest) = do
      let (rewritten, proof) = rewriteWithRules kindContext rules reduced
      if sameType rewritten reduced
        then tryIrreducibleRules visited' localGivens reduced rest
        else do
          saved <- getTcState
          variable <- freshEvVar
          result <- solveDictWithGivensVisited visited' localGivens ct {ctPred = IrredPred rewritten, ctEvVar = variable}
          case result of
            DictStuck _ -> do
              restoreKeepingOverflow saved
              tryIrreducibleRules visited' localGivens reduced rest
            DictSolved -> do
              evidence <- lookupEvidence variable
              case evidence of
                Just term -> do
                  bindEvidence (ctEvVar ct) (EvCast term (Sym proof))
                  pure DictSolved
                Nothing -> pure (DictStuck ct)

    solveThroughGivenEqualities visited' zonkedGivens className args = do
      outerGivens <- mapM zonkGivenPred =<< getGivenPredicates
      let allGivens = zonkedGivens <> filter (`notElem` zonkedGivens) outerGivens
      ruleSets <- givenRewriteRuleSets allGivens
      tryRuleSets visited' zonkedGivens allGivens className args ruleSets

    tryRuleSets visited' _ allGivens className args [] = do
      rewrittenStuck <- rewrittenStuckGiven visited' (ClassPred className args) allGivens
      case rewrittenStuck of
        Just evidence -> do
          bindEvidence (ctEvVar ct) evidence
          pure DictSolved
        Nothing -> do
          congruent <- congruentClassGiven allGivens className args
          case congruent of
            Just evidence -> do
              bindEvidence (ctEvVar ct) evidence
              pure DictSolved
            Nothing -> pure (DictStuck ct)
    tryRuleSets visited' zonkedGivens allGivens className args (rules : rest) = do
      let (rewrittenArgs, coercions) = unzip (map (rewriteWithRules kindContext rules) args)
      -- The rules rewrite the givens as well as the wanted: with the
      -- given @d ~ Maybe x@ a wanted @C (Maybe x)@ names no @d@, but the
      -- given @C d@ rewrites to @C (Maybe x)@ and solves it. The given
      -- dictionary is cast along the congruence of the rules.
      matches <- rewrittenGivenMatches rules allGivens className args
      case matches of
        (given, givenArgs, givenCoercions) : _ -> do
          bindEvidence (ctEvVar ct) (EvCast (EvGiven given) (TyConAppCo className givenArgs givenCoercions []))
          pure DictSolved
        [] -> do
          irreducible <- rewrittenIrreducibleGiven visited' rules (ClassPred className args) allGivens
          case irreducible of
            Just evidence -> do
              bindEvidence (ctEvVar ct) evidence
              pure DictSolved
            Nothing ->
              if null rules || and (zipWith sameType rewrittenArgs args)
                then tryRuleSets visited' zonkedGivens allGivens className args rest
                else tryRewrittenWanted visited' zonkedGivens allGivens className args rest rewrittenArgs coercions

    -- The rules can also make a stuck given reduce: with the given @k ~
    -- 'Iso@, the given @Constraints k p@ rewrites to @Constraints 'Iso p@,
    -- which reduces to @Pro p@. That given, or one of its superclasses,
    -- then solves the wanted. The given dictionary is cast along the
    -- rewrite.
    firstRuleSet _ [] = pure Nothing
    firstRuleSet attempt (ruleSet : rest) = do
      found <- attempt ruleSet
      maybe (firstRuleSet attempt rest) (pure . Just) found

    rewrittenIrreducibleGiven _ _ _ [] = pure Nothing
    rewrittenIrreducibleGiven visited' rules target (given : rest) =
      case given of
        IrredPred written -> do
          -- The rules have reduced sides, so they are compared with the
          -- given in its reduced form too. With the given @TagOf f ~
          -- 'TagId@, the given @c (Payload f a)@ shows @TagOf f@ only
          -- after @Payload f a@ reduces to @Apply (TagOf f) a@. The proof
          -- still names the given as written.
          constraint <- reduceTypeFamilies written
          let (rewritten, proof) = rewriteWithRules kindContext rules constraint
          if sameType rewritten constraint
            then rewrittenIrreducibleGiven visited' rules target rest
            else do
              normalized <- normalizeGiven (IrredPred rewritten)
              let evidence = EvCast (EvGiven given) proof
              found <-
                if samePredicate normalized target
                  then pure (Just evidence)
                  else superclassEvidence [] visited' target evidence normalized
              maybe (rewrittenIrreducibleGiven visited' rules target rest) (pure . Just) found
        -- A class given rewrites in the same way, and a superclass of the
        -- rewritten given can solve the wanted: with the given @a ~ ()@,
        -- the given @Gen (m a)@ rewrites to @Gen (m ())@, and its
        -- superclass is the wanted @Str (m ())@.
        ClassPred givenClass givenArgs
          | let (rewrittenArgs, coercions) = unzip (map (rewriteWithRules kindContext rules) givenArgs),
            not (and (zipWith sameType rewrittenArgs givenArgs)) -> do
              let evidence = EvCast (EvGiven given) (TyConAppCo givenClass givenArgs coercions [])
              found <- superclassEvidence [] visited' target evidence (ClassPred givenClass rewrittenArgs)
              maybe (rewrittenIrreducibleGiven visited' rules target rest) (pure . Just) found
        ClassPred {} -> do
          found <- rewrittenSuperclassEvidence [] visited' rules target (EvGiven given) given
          maybe (rewrittenIrreducibleGiven visited' rules target rest) (pure . Just) found
        _ -> rewrittenIrreducibleGiven visited' rules target rest

    -- A stuck family constraint among the givens, or among their
    -- superclasses, can need all given equalities at once before it
    -- reduces. In @trans_NP@ of @sop-core@, the given @AllZip c xs ys@ has
    -- the superclass @AllZipF c xs ys@. The match on @x :* xs'@ gives @xs ~
    -- (x ': xs')@, and the superclass @SameShapeAs xs ys@ then gives @ys ~
    -- (Head ys ': Tail ys)@. Only with both rewrites does the superclass
    -- reduce to @(c x (Head ys), AllZip c xs' (Tail ys))@, which holds the
    -- wanted. A rewrite replaces a rigid variable with the other side of its
    -- equality. The variable can occur in a family argument of that side,
    -- because each occurrence is rewritten once. The given dictionary is
    -- cast along the rewrite.
    rewrittenStuckGiven visited' target givens'' = do
      stuck <- concat <$> traverse (\given -> stuckGivenConstraints [] (given, EvGiven given)) givens''
      if null stuck
        then pure Nothing
        else do
          equalities <- allGivenEqualities givens''
          outside <- tyVarOccursOutsideFamilies
          let rules = concatMap (variableRewrite outside) equalities
          if null rules then pure Nothing else searchStuck rules [(0 :: Int, constraint, evidence) | (constraint, evidence) <- stuck]
      where
        searchStuck _ [] = pure Nothing
        searchStuck rules ((depth, constraint, evidence) : rest) = do
          let (rewritten, proof) = rewriteWithRules kindContext rules constraint
          if sameType rewritten constraint
            then searchStuck rules rest
            else do
              normalized <- normalizeGiven (IrredPred rewritten)
              let castEvidence = EvCast evidence proof
              found <-
                if samePredicate normalized target
                  then pure (Just castEvidence)
                  else superclassEvidence [] visited' target castEvidence normalized
              case found of
                Just _ -> pure found
                Nothing -> do
                  -- The reduced constraint can have stuck superclasses of
                  -- its own, and a different given equality can rewrite
                  -- them. In @hcpure@ of @nthese@, two matches give @xs ~
                  -- (y ': ys)@ and @ys ~ (z ': zs)@. The superclass @AllF c
                  -- xs@ of the given @All c xs@ reduces to @(c y, All c
                  -- ys)@ after the first rewrite. The superclass @AllF c
                  -- ys@ of its component reduces to @(c z, All c zs)@ only
                  -- after the second rewrite. A rule can put a family of
                  -- its variable in the result, as @ys ~ (Head ys ': Tail
                  -- ys)@ does. Thus the search has the fuel of the
                  -- superclass search.
                  deeper <-
                    if depth + 1 >= superClassFuel
                      then pure []
                      else stuckGivenConstraints [] (normalized, castEvidence)
                  searchStuck rules (rest <> [(depth + 1, next, nextEvidence) | (next, nextEvidence) <- deeper])
        variableRewrite outside (left, right, proof) =
          case (left, right) of
            (TcTyVar tyVar, _) | not (outside tyVar right) -> [(left, right, proof)]
            (_, TcTyVar tyVar) | not (outside tyVar left) -> [(right, left, Sym proof)]
            _ -> []

    -- The rewritten given is compared in the normal form of the wanted:
    -- its families reduced. With the given @s ~ 'R r@, the given @C (Map
    -- f s)@ rewrites to @C (Map f ('R r))@, which reduces to the wanted
    -- @C ('R (MapR f r))@.
    rewrittenGivenMatches rules allGivens className args =
      fmap concat . sequence $
        [ do
            reducedGivenArgs <- mapM reduceTypeFamilies rewrittenGivenArgs
            pure
              [ (given, givenArgs, givenCoercions)
              | and (zipWith sameType rewrittenGivenArgs args) || and (zipWith sameType reducedGivenArgs args)
              ]
        | given@(ClassPred givenClass givenArgs) <- allGivens,
          givenClass == className,
          not (and (zipWith sameType givenArgs args)),
          let (rewrittenGivenArgs, givenCoercions) = unzip (map (rewriteWithRules kindContext rules) givenArgs)
        ]

    tryRewrittenWanted visited' zonkedGivens allGivens className args rest rewrittenArgs coercions = do
      saved <- getTcState
      rewrittenEvidence <- freshEvVar
      let rewritten = ClassPred className rewrittenArgs
      result <- solveDictWithGivensVisited visited' zonkedGivens (ct {ctPred = rewritten, ctEvVar = rewrittenEvidence})
      case result of
        DictStuck _ -> do
          -- A failed alternative must not change another alternative's types or evidence.
          restoreKeepingOverflow saved
          tryRuleSets visited' zonkedGivens allGivens className args rest
        DictSolved -> do
          inner <- lookupEvidence rewrittenEvidence
          case inner of
            Nothing -> pure (DictStuck ct)
            Just evidence -> do
              bindEvidence (ctEvVar ct) (EvCast evidence (Sym (TyConAppCo className args coercions [])))
              pure DictSolved

    -- A given that does not match as written is compared in the normal
    -- form the wanted has: its families reduced. The given @NatWithinBound
    -- Word64 n@ reduces to the same stuck @If@ application as a wanted at
    -- the same rigid @n@, and only then are the two equal. The evidence
    -- names the given as written, because that is the dictionary the
    -- desugarer binds.
    firstGivenOrSuperclass visited' target givens' = do
      asWritten <- firstGivenOrSuperclassAsWritten visited' target givens'
      case asWritten of
        Just evidence -> pure (Just evidence)
        Nothing -> do
          normalized <- mapM normalizeGiven givens'
          normalizedEvidence (zip givens' normalized)
      where
        normalizedEvidence [] = pure Nothing
        normalizedEvidence ((given, normalized) : rest)
          | samePredicate normalized target = pure (Just (EvGiven given))
          | otherwise = do
              quantified <- useQuantifiedEvidence visited' target (EvGiven given) normalized
              projected <- superclassEvidence [] visited' target (EvGiven given) normalized
              case quantified <|> projected of
                Just evidence -> pure (Just evidence)
                Nothing -> normalizedEvidence rest

    normalizeGiven given = do
      familyPredicate <- normalizeFamilyPred given
      reduced <- reducePredFamilies familyPredicate
      normalized <- normalizeFamilyPred reduced
      case normalized of
        IrredPred constraint -> do
          reclassified <- irreduciblePred constraint
          pure (fromMaybe normalized reclassified)
        _ -> pure normalized

    firstGivenOrSuperclassAsWritten _ _ [] = pure Nothing
    firstGivenOrSuperclassAsWritten visited' target (given : rest)
      | target == given = pure (Just (EvGiven given))
      | otherwise = do
          quantified <- useQuantifiedEvidence visited' target (EvGiven given) given
          projected <- superclassEvidence [] visited' target (EvGiven given) given
          case quantified <|> projected of
            Just evidence -> pure (Just evidence)
            Nothing -> firstGivenOrSuperclassAsWritten visited' target rest

    -- The search enters a class at most 'superClassFuel' times in one
    -- chain, as GHC does, so that a cycle of superclasses ends. In @class
    -- (IsMany a b, Is b a) => Is a b@, the given @Is a b@ gives @Is b a@,
    -- and that gives @IsMany b a@. A constraint tuple is the exception: its
    -- superclasses are its arguments, which are smaller. A nested tuple, as
    -- the reduct @(Member A r, (Member B r, ()))@ of the @Members@ family of
    -- polysemy, gives each of its components.
    superclassEvidence classVisited solveVisited target sourceEvidence sourcePredicate =
      case sourcePredicate of
        ClassPred sourceClass _ -> do
          kinds <- getKinds
          let tuple = isConstraintTupleTyCon kinds sourceClass
          if length (filter (== sourceClass) classVisited) >= superClassFuel && not tuple
            then pure Nothing
            else whenSuperClassCanGive sourceClass target $ do
              found <- normalizedSuperClasses sourcePredicate
              case found of
                Just (origin, fieldTypes, normalized) ->
                  searchSuperClasses (if tuple then classVisited else sourceClass : classVisited) solveVisited sourceEvidence origin sourcePredicate fieldTypes target 0 normalized
                Nothing -> pure Nothing
        _ -> pure Nothing

    -- The superclasses of a class predicate, with the origin of the class
    -- and the field types of its dictionary. A superclass is in the same
    -- normal form as the wanted: families reduced, and a family-headed one
    -- irreducible rather than a class predicate.
    normalizedSuperClasses sourcePredicate =
      case sourcePredicate of
        ClassPred sourceClass sourceArgs -> do
          classInfo <- lookupClass sourceClass
          case classInfo of
            Nothing -> pure Nothing
            Just info -> do
              kinds <- getKinds
              let visibleSubstitution = Map.fromList [(tvUnique tyVar, argument) | (tyVar, argument) <- zip (ciTyVars info) sourceArgs]
              substitution <- fromMaybe visibleSubstitution <$> matchInstanceKinds (ciTyVars info) visibleSubstitution
              let fieldTypes = classFieldTypes info substitution
              case traverse (superClassPred kinds substitution) (ciSuperClassTypes info) of
                Just superClasses -> do
                  normalized <- mapM normalizeGiven superClasses
                  pure (Just (ciOrigin info, fieldTypes, normalized))
                Nothing -> pure Nothing
        _ -> pure Nothing

    -- The rules can rewrite a superclass of a given that they do not
    -- rewrite: with the given @Dim v ~ 'S k@, the given @V v@ has the
    -- superclass @C (Dim v)@, which rewrites to the wanted @C ('S k)@. The
    -- projected dictionary is cast along the rewrite.
    rewrittenSuperclassEvidence classVisited solveVisited rules target sourceEvidence sourcePredicate =
      case sourcePredicate of
        ClassPred sourceClass _
          | length (filter (== sourceClass) classVisited) >= superClassFuel -> pure Nothing
          | otherwise -> whenSuperClassCanGive sourceClass target $ do
              found <- normalizedSuperClasses sourcePredicate
              case found of
                Nothing -> pure Nothing
                Just (origin, fieldTypes, superClasses) ->
                  let search _ [] = pure Nothing
                      search index (superClass : rest) = do
                        let projection = EvSuperClass sourceEvidence origin sourcePredicate fieldTypes index
                        result <- rewrittenProjection (sourceClass : classVisited) projection superClass
                        maybe (search (index + 1) rest) (pure . Just) result
                   in search (0 :: Int) superClasses
        _ -> pure Nothing
      where
        rewrittenProjection classVisited' projection superClass =
          case superClass of
            ClassPred superClassName superClassArgs
              | let (rewrittenArgs, coercions) = unzip (map (rewriteWithRules kindContext rules) superClassArgs),
                not (and (zipWith sameType rewrittenArgs superClassArgs)) -> do
                  normalized <- normalizeGiven (ClassPred superClassName rewrittenArgs)
                  let evidence = EvCast projection (TyConAppCo superClassName superClassArgs coercions [])
                  if samePredicate normalized target
                    then pure (Just evidence)
                    else superclassEvidence [] solveVisited target evidence normalized
              | otherwise -> rewrittenSuperclassEvidence classVisited' solveVisited rules target projection superClass
            _ -> pure Nothing

    searchSuperClasses _ _ _ _ _ _ _ _ [] = pure Nothing
    searchSuperClasses classVisited solveVisited sourceEvidence sourceOrigin sourcePredicate fieldTypes target index (superClass : rest)
      | samePredicate superClass target =
          pure (Just (EvSuperClass sourceEvidence sourceOrigin sourcePredicate fieldTypes index))
      | otherwise = do
          let projection = EvSuperClass sourceEvidence sourceOrigin sourcePredicate fieldTypes index
          quantified <- useQuantifiedEvidence solveVisited target projection superClass
          nested <- superclassEvidence classVisited solveVisited target projection superClass
          case quantified <|> nested of
            Just evidence -> pure (Just evidence)
            Nothing -> searchSuperClasses classVisited solveVisited sourceEvidence sourceOrigin sourcePredicate fieldTypes target (index + 1) rest

    tryInstances _ _ _ _ [] = pure (DictStuck ct)
    tryInstances visited' givens' className args (instanceInfo : rest) = do
      saved <- getTcState
      matched <- case matchInstanceHead (iiHead instanceInfo) args of
        Nothing -> pure Nothing
        Just substitution -> matchInstanceKinds (iiTyVars instanceInfo) substitution
      case matched of
        Nothing -> tryInstances visited' givens' className args rest
        Just headSubst -> do
          -- A variable that the head does not bind takes its type from the
          -- context, through the functional dependencies of the class that
          -- constrains it, as @all@ does in @(AllNullary a l, AllNullary b
          -- r, And l r all) => AllNullary (a :+: b) all@. It is a meta
          -- variable until the context determines it.
          unboundMetas <-
            mapM
              (\tyVar -> (,) (tvUnique tyVar) <$> freshMetaTvOfKind (applySubst headSubst (tvKind tyVar)))
              (filter (\tyVar -> not (Map.member (tvUnique tyVar) headSubst)) (iiTyVars instanceInfo))
          let subst = headSubst <> Map.fromList unboundMetas
          settled <- settleOpenHeadKinds subst (iiHead instanceInfo) args
          if not settled
            then do
              restoreKeepingOverflow saved
              tryInstances visited' givens' className args rest
            else do
              settleHeadKinds subst [unique | (_, TcMetaTv unique) <- unboundMetas] (iiHead instanceInfo)
              let context = map (applySubstPred subst) (iiContext instanceInfo)
                  typeArgs = map (applySubst subst . TcTyVar) (iiTyVars instanceInfo)
              -- The outermost instance opens the group of recursive
              -- dictionaries. See 'bindInstanceDictionary'.
              opensGroup <- isNothing <$> getRecursiveGroup
              when opensGroup (setRecursiveGroup (Just Map.empty))
              (contextEvidence, failed) <- withErrorTracking (withRecursiveDictionary (ctPred ct) (improveContext context >> solveContext visited' context))
              case contextEvidence of
                Just evidence | not failed -> do
                  let dictionary = EvDict (iiDictOrigin instanceInfo) (iiDictName instanceInfo) typeArgs evidence
                  bindInstanceDictionary opensGroup givens' dictionary
                  pure DictSolved
                _ -> do
                  -- A failed candidate must not change another candidate's
                  -- types or evidence. A reduction overflow stays recorded, so
                  -- that the report of the wanted can name it.
                  restoreKeepingOverflow saved
                  tryInstances visited' givens' className args rest

    -- A cycle of instances makes recursive dictionaries. In
    -- @instance (RepTypes rep, Eq (Op (Aliases rep))) => RepTypes (Aliases
    -- rep)@ with @instance RepTypes rep => Eq (Op rep)@, the wanted
    -- @RepTypes (Aliases r)@ needs @Eq (Op (Aliases r))@, which needs
    -- @RepTypes (Aliases r)@ again. A wanted of the cycle can occur at many
    -- places, and each place has a different path to the dictionaries that
    -- the cycle is building. If each place builds its own dictionaries, the
    -- evidence grows exponentially with the number of classes in the cycle.
    --
    -- Thus, the outermost instance opens one group of recursive bindings,
    -- as the evidence bindings of GHC. The dictionary of a wanted that
    -- depends on the cycle becomes a binding of the group, and each later
    -- place names that binding. A dictionary that does not depend on the
    -- cycle stays in its place. When the outermost instance is complete, the
    -- group closes and its evidence binds all the dictionaries.
    bindInstanceDictionary opensGroup givens' dictionary = do
      group <- fromMaybe Map.empty <$> getRecursiveGroup
      recursive <- getRecursiveDictionaries
      let self = ctPred ct
          bindings = Map.elems group
          bound = [binding | (binding, _, _) <- bindings]
      if opensGroup
        then do
          setRecursiveGroup Nothing
          let used = reachableBindings bindings dictionary
              mentionsSelf = any (\(_, _, rhs) -> mentionsGiven self rhs) used || mentionsGiven self dictionary
          dictionaryType <- predicateType self
          bindEvidence (ctEvVar ct) $ case (used, mentionsSelf) of
            ([], False) -> dictionary
            ([], True) -> EvRecursive self dictionaryType dictionary
            (_, False) -> EvRecursiveGroup used dictionary
            (_, True) -> EvRecursiveGroup (used <> [(self, dictionaryType, dictionary)]) (EvGiven self)
        else
          if any (`mentionsGiven` dictionary) (self : recursive <> bound)
            then do
              dictionaryType <- predicateType self
              addRecursiveGroupBinding givens' self (self, dictionaryType, dictionary)
              bindEvidence (ctEvVar ct) (EvGiven self)
            else bindEvidence (ctEvVar ct) dictionary

    -- The bindings of a group that some evidence needs, in the group order.
    reachableBindings bindings evidence = filter (\(binding, _, _) -> binding `Set.member` reached) bindings
      where
        reached = go Set.empty [evidence]
        go seen [] = seen
        go seen (term : terms) =
          let new = [binding | (binding, _, _) <- bindings, not (binding `Set.member` seen), mentionsGiven binding term]
              seen' = foldr Set.insert seen new
              next = [rhs | (binding, _, rhs) <- bindings, binding `elem` new]
           in go seen' (next <> terms)

    -- A kind variable of an instance can occur only in the kind arguments
    -- of its head: @k2@ in @instance C ((:~~:) \@k1 \@k2 a)@. A partial
    -- application such as @(:~~:) Int@ in the wanted does not keep that
    -- kind argument, so the head match leaves @k2@ open. The wanted
    -- argument as it was written can still be a meta variable whose kind
    -- tells the kind, so match the kind of the head against it. Only the
    -- open variables of the instance get a binding here.
    --
    -- The solver can zonk the wanted before it gets here, so use the
    -- predicate as it was made. A constraint that the solver made from
    -- another one keeps the written predicate of the other one, so use
    -- it only when it zonks to the wanted.
    settleHeadKinds subst openMetas heads
      | null openMetas = pure ()
      | otherwise = do
          written <- zonkPred (ctWrittenPred ct)
          current <- zonkPred (ctPred ct)
          case ctWrittenPred ct of
            ClassPred _ writtenArgs
              | written == current,
                length writtenArgs == length heads ->
                  zipWithM_ settleHeadKind heads writtenArgs
            _ -> pure ()
      where
        settleHeadKind headType writtenArg = do
          headKind <- tcTypeKind (applySubst subst headType) >>= zonkKind
          writtenKind <- tcTypeKind writtenArg >>= zonkKind
          case matchKinds headKind writtenKind of
            Just (_, metas) -> mapM_ (uncurry bindKindMeta) [binding | binding@(unique, _) <- metas, unique `elem` openMetas]
            Nothing -> pure ()

    -- Let the constraints of an instance context improve each other before
    -- any of them is solved. One constraint can fix a meta variable that
    -- another needs to select its instance. This has no effect on a
    -- context without metas or without functional dependencies.
    --
    -- An equality superclass of a constraint of the context can fix a meta
    -- variable too, as for a wanted of a binding (see
    -- 'improveSuperClassEqualities'). In @(EitherNoPar1 b1 b2 l r) =>
    -- Functor (l :*: r)@ of @linear-base@, the head does not bind @b1@ and
    -- @b2@. The class @(b1 ~ NoPar1 l, b2 ~ NoPar1 r) => EitherNoPar1 b1 b2
    -- l r@ gives them.
    --
    -- An equality of the context can also fix a meta variable through
    -- injectivity, read with the givens: the context @n ~ 1 + m0@ with the
    -- given @n ~ 1 + m@ gives @m0 ~ m@, as in GHC.
    --
    -- A constraint variable of the instance, as a component of a
    -- constraint tuple, gives an irreducible predicate. The substitution
    -- can make it a class predicate, as @Conv Int h@ in the tuple @(Conv
    -- Int h, AllZip '[] '[])@ that the family @AllZipF@ of @sop-core@
    -- reduces to. Thus such a predicate is reclassified first.
    improveContext predicates0 = do
      predicates <- mapM reclassify predicates0
      let dictionaries = [predicate | predicate@ClassPred {} <- predicates]
          equalities = [predicate | predicate@EqPred {} <- predicates]
      cts <- mapM (\predicate -> (\ev -> ct {ctPred = predicate, ctEvVar = ev}) <$> freshEvVar) dictionaries
      improveRounds (8 :: Int) cts equalities
      where
        improveRounds rounds cts equalities
          | rounds <= 0 || (null cts && null equalities) = pure ()
          | otherwise = do
              changed <- improveFunDeps givens cts
              superClass <- improveSuperClassEqualities givens cts
              injective <- if null equalities then pure False else improveInjectivity givens equalities
              when (changed || superClass || injective) (improveRounds (rounds - 1) cts equalities)
        reclassify predicate =
          case predicate of
            IrredPred {} -> reclassifyIrreduciblePred =<< zonkPred predicate
            _ -> pure predicate

    -- Solve equalities first, but retain the dictionary field order.
    --
    -- An equality can need a variable that a later equality of the context
    -- fixes. In @(N a ~ N b, r ~ Located b) => C (Located a) r@, the first
    -- equality is stuck until the second one gives @b@. Thus a stuck
    -- equality is tried again after the other equalities make progress,
    -- and once more after the dictionaries, as GHC solves the context in
    -- any order.
    --
    -- A solved constraint of the context can bind a meta variable of a
    -- stuck dictionary. Then the stuck dictionaries improve each other
    -- again, and the solver tries them again. In @(SameShapeAs xs ys, Conv
    -- (Head xs) (Head ys)) => AllZip xs ys@, the family @SameShapeAs@
    -- gives @ys := h ': t@. The dependency of @Conv@ can improve @h@ only
    -- after @Head (h ': t)@ reduces to @h@.
    solveContext visited' predicates = do
      let (equalities, dictionaries) = partition (isEquality . snd) (zip [0 :: Int ..] predicates)
      (solvedEqualities, stuckEqualities) <- equalityRounds [] equalities
      dictionaryResults <- dictionaryRounds (8 :: Int) [] dictionaries
      lateResults <- mapM solveOne stuckEqualities
      pure (traverse snd (sortOn fst (solvedEqualities <> dictionaryResults <> lateResults)))
      where
        dictionaryRounds rounds solved pending = do
          start <- mapM (zonkPred . snd) pending
          results <- mapM (\entry -> (,) entry <$> solveOne entry) pending
          let progress = [result | (_, result@(_, Just _)) <- results]
              stuck = [entry | (entry, (_, Nothing)) <- results]
              stuckStart = [predicate | (predicate, (_, (_, Nothing))) <- zip start results]
              done = pure (solved <> map snd results)
          if null stuck || rounds <= 0
            then done
            else do
              reduced <- mapM (reducePredFamilies <=< zonkPred . snd) stuck
              improveContext reduced
              after <- mapM (zonkPred . snd) stuck
              if after /= stuckStart
                then dictionaryRounds (rounds - 1) (solved <> progress) stuck
                else done
        solveOne (index, predicate) = do
          evidence <- solveSubPred visited' predicate
          pure (index, evidence)
        equalityRounds solved pending = do
          results <- mapM (\entry -> (,) entry <$> solveOne entry) pending
          let progress = [result | (_, result@(_, Just _)) <- results]
              stuck = [entry | (entry, (_, Nothing)) <- results]
          if null progress || null stuck
            then pure (solved <> progress, stuck)
            else equalityRounds (solved <> progress) stuck
        isEquality EqPred {} = True
        isEquality _ = False

    solveSubPred visited' pred' = do
      ev <- freshEvVar
      case pred' of
        EqPred {} -> do
          result <- withGivenPredicates givens (solveEquality (ct {ctPred = pred', ctEvVar = ev}))
          case result of
            EqSolved -> lookupEvidence ev
            _ -> pure Nothing
        _ -> do
          result <- solveDictWithGivensVisited visited' givens (ct {ctPred = pred', ctEvVar = ev})
          case result of
            DictSolved -> lookupEvidence ev
            DictStuck _ -> pure Nothing

    -- A literal argument builds the dictionary. Otherwise a given
    -- equality can still rewrite the argument to one a given names.
    -- A given equality with a type family application on one side rewrites
    -- that application in the wanted before the instance search, as in
    -- GHC. With the given @V a ~ v@, the wanted @(E v ::: t) :>: E (V a)@
    -- becomes @(E v ::: t) :>: E v@, and the more specific instance for
    -- @(x ::: t) :>: x@ matches. As written, only the general instance
    -- for @(y ::: t) :>: x@ matches. Its context is a new wanted of the
    -- same form, one level down, and each level tries the rule sets again
    -- after the instances fail. Thus the time grows exponentially with
    -- the depth. If the rewritten wanted is stuck, the search continues
    -- with the wanted as written.
    solveFromInstances className args' givens' = do
      rewritten <- familyRewrittenArguments givens' args'
      case rewritten of
        Just (rewrittenArgs, coercions) -> do
          saved <- getTcState
          variable <- freshEvVar
          -- The rewrite is not a step of reduction, so 'visited' does not
          -- get the wanted as written. Its instance can need it again: in
          -- the branch with the given @Unboxable a ~ 'False@, the wanted
          -- @C (KindOf (a, b)) (a, b)@ becomes @C 'RBoxed (a, b)@, and the
          -- context of the instance for @C 'RBoxed x@ needs @C (KindOf (a,
          -- b)) (a, b)@. Only the rewritten wanted is a recursive
          -- dictionary. Thus, the wanted as written is rewritten again, and
          -- the loop comes back to the recursive dictionary.
          result <- solveDictWithGivensVisited visited givens' ct {ctPred = ClassPred className rewrittenArgs, ctEvVar = variable}
          evidence <- case result of
            DictSolved -> lookupEvidence variable
            DictStuck _ -> pure Nothing
          case evidence of
            Just term -> do
              bindEvidence (ctEvVar ct) (EvCast term (Sym (TyConAppCo className args' coercions [])))
              pure DictSolved
            Nothing -> do
              restoreKeepingOverflow saved
              solveFromInstancesAsWritten className args' givens'
        Nothing -> solveFromInstancesAsWritten className args' givens'

    solveFromInstancesAsWritten className args' givens' = do
      instances <- getClassInstancesForArguments className args'
      result <- tryInstances (ctPred ct : visited) givens' className args' (mostSpecificInstances args' instances)
      case result of
        DictSolved -> pure DictSolved
        DictStuck _ -> do
          -- The given kind equalities can make a kept kind argument of the
          -- wanted equal to the kind argument of an instance head (see
          -- 'refineKeptKindArguments').
          refined <- mapM refineKeptKindArguments args'
          refinedResult <-
            if refined == args'
              then pure (DictStuck ct)
              else do
                refinedInstances <- getClassInstancesForArguments className refined
                tryInstances (ctPred ct : visited) givens' className refined (mostSpecificInstances refined refinedInstances)
          case refinedResult of
            DictSolved -> pure DictSolved
            DictStuck _ -> solveThroughGivenEqualities (ctPred ct : visited) givens' className args'

    -- The arguments with the family rules of the given equalities applied,
    -- when an argument has a type family application that a rule rewrites.
    familyRewrittenArguments givens' arguments = do
      isFamily <- isTypeFamilyTyCon
      if not (any (mentionsFamily isFamily) arguments)
        then pure Nothing
        else do
          outerGivens <- mapM zonkGivenPred =<< getGivenPredicates
          let allGivens = givens' <> filter (`notElem` givens') outerGivens
          ruleSets <- givenRewriteRuleSets allGivens
          pure $ case ruleSets of
            familyRules@(_ : _) : _
              | let (rewrittenArgs, coercions) = unzip (map (rewriteWithRules kindContext familyRules) arguments),
                not (and (zipWith sameType rewrittenArgs arguments)) ->
                  Just (rewrittenArgs, coercions)
            _ -> Nothing

    mentionsFamily isFamily ty =
      case ty of
        TcTyConApp tyCon _ arguments -> isFamily tyCon || any (mentionsFamily isFamily) arguments
        TcFunTy argument result -> mentionsFamily isFamily argument || mentionsFamily isFamily result
        TcAppTy function argument -> mentionsFamily isFamily function || mentionsFamily isFamily argument
        TcForAllTy _ body -> mentionsFamily isFamily body
        TcQualTy _ body -> mentionsFamily isFamily body
        _ -> False

    tryTypeLitOrGivens visited' zonkedGivens className args matchesSort ty = do
      result <- tryTypeLit className matchesSort ty
      case result of
        DictSolved -> pure DictSolved
        DictStuck _ -> solveThroughGivenEqualities visited' zonkedGivens className args

    -- A @KnownNat@, @KnownSymbol@, or @KnownChar@ constraint is solved when its argument
    -- is a literal of the matching sort. The dictionary carries the
    -- literal's value, which the desugarer builds; nothing here needs the
    -- class declaration beyond where it comes from.
    tryTypeLit className matchesSort ty = do
      zonked <- zonkType ty
      case zonked of
        TcTyLit literal
          | matchesSort literal -> do
              classOrigin <- maybe Nothing ciOrigin <$> lookupClass className
              bindEvidence (ctEvVar ct) (EvTypeLit classOrigin zonked literal)
              pure DictSolved
        _ -> pure (DictStuck ct)

    tryTypeable typeableTyCon ty = do
      kinds <- getKinds
      kind <- tcTypeKind ty >>= zonkKind
      let literalClasses =
            [ (kindsNaturalTyCon kinds, "KnownNat", "typeRepNat"),
              (kindsSymbolTyCon kinds, "KnownSymbol", "typeRepSymbol"),
              (kindsCharTyCon kinds, "KnownChar", "typeRepChar")
            ]
      case [(className, helper) | (constructor, className, helper) <- literalClasses, sameType kind (TcTyCon constructor [])] of
        (className, helper) : _ -> do
          wiring <- getWiring
          info <- lookupClassByName className
          evidence <- case info of
            -- A class of the same name from a different module is not the
            -- class of the literals.
            Just classInfo | isJust (typeLitClassSort wiring (ciTyCon classInfo)) -> solveSubPred (ctPred ct : visited) (ClassPred (ciTyCon classInfo) [ty])
            _ -> pure Nothing
          case evidence of
            Just singleton -> do
              origin <- maybe Nothing ciOrigin <$> lookupClass typeableTyCon
              -- "Type.Reflection.Literal" defines the helper. It can be in a
              -- package other than the class.
              helperPackages <- lookupTermPackages "Type.Reflection.Literal" helper
              let helperOrigin = case helperPackages of
                    package : _ -> Just (packageIdText package, "Type.Reflection.Literal")
                    [] -> Nothing
              bindEvidence (ctEvVar ct) (EvTypeableLiteral origin ty helperOrigin helper singleton)
              pure DictSolved
            Nothing -> pure (DictStuck ct)
        [] -> tryStructuralTypeable typeableTyCon ty

    tryStructuralTypeable typeableTyCon ty =
      case typeableArguments ty of
        -- An application whose head is not a type constructor, as @f a@
        -- with the givens @Typeable f@ and @Typeable a@, is the application
        -- of the two representations.
        --
        -- The kind of the function fixes the kind of the argument. The
        -- argument @Tok "arg"@ of @f (Tok "arg")@, with @f :: Type -> Type@
        -- and @data family Tok (arg :: Symbol) :: k@, has the kind 'Type'.
        Nothing
          | TcAppTy function argument <- ty -> do
              classOrigin <- maybe Nothing ciOrigin <$> lookupClass typeableTyCon
              functionKind <- tcTypeKind function >>= zonkKind
              let formal = case functionKind of
                    TcFunTy argumentKind _ -> Just argumentKind
                    _ -> Nothing
              kindedArgument <- kindedTypeableArgument formal argument
              functionEvidence <- solveSubPred (ctPred ct : visited) (ClassPred typeableTyCon [function])
              argumentEvidence <- typeableArgumentEvidence typeableTyCon classOrigin kindedArgument
              case (functionEvidence, argumentEvidence) of
                (Just functionTerm, Just argumentTerm) -> do
                  bindEvidence (ctEvVar ct) (EvTypeableApp classOrigin function argument functionTerm argumentTerm)
                  pure DictSolved
                _ -> pure (DictStuck ct)
        Nothing -> pure (DictStuck ct)
        Just rawArguments -> do
          classOrigin <- maybe Nothing ciOrigin <$> lookupClass typeableTyCon
          arguments <- kindedTypeableArguments ty rawArguments
          argumentEvidence <- mapM (typeableArgumentEvidence typeableTyCon classOrigin) arguments
          case sequence argumentEvidence of
            Just evidence -> do
              (constructor, kindArguments) <- typeableConstructor ty
              kindEvidence <- mapM (solveSubPred (ctPred ct : visited) . ClassPred typeableTyCon . (: [])) kindArguments
              case sequence kindEvidence of
                Just solvedKinds -> do
                  bindEvidence (ctEvVar ct) (EvTypeable classOrigin ty constructor (zip kindArguments solvedKinds) evidence)
                  pure DictSolved
                Nothing -> pure (DictStuck ct)
            Nothing -> pure (DictStuck ct)

    -- An argument with explicit kind arguments gets its evidence here. A
    -- new wanted would lose these kind arguments, because the zonker
    -- rebuilds a saturated application without them.
    typeableArgumentEvidence typeableTyCon classOrigin argument =
      case collectTypeApplications argument of
        (TcKindedTyCon {}, arguments@(_ : _)) -> do
          (constructor, kindArguments) <- typeableConstructor argument
          kindEvidence <- mapM (solveSubPred (ctPred ct : visited) . ClassPred typeableTyCon . (: [])) kindArguments
          argumentEvidence <- mapM (solveSubPred (ctPred ct : visited) . ClassPred typeableTyCon . (: [])) arguments
          pure (EvTypeable classOrigin argument constructor . zip kindArguments <$> sequence kindEvidence <*> sequence argumentEvidence)
        _ -> solveSubPred (ctPred ct : visited) (ClassPred typeableTyCon [argument])

    -- An inner pair of a @Coercible@ wanted can follow from a quantified
    -- given, such as the superclass @forall a b. Coercible a b =>
    -- Coercible (m a) (m b)@ of a class. Solve the pair as a new wanted
    -- with all the given machinery. A failed attempt keeps no unifications.
    nestedCoercible className givens' left right = do
      saved <- getTcState
      proof <- freshEvVar
      let predicate = ClassPred className [left, right]
      result <- solveDictWithGivensVisited (ctPred ct : visited) givens' ct {ctPred = predicate, ctEvVar = proof}
      case result of
        DictSolved -> pure True
        DictStuck _ -> False <$ restoreKeepingOverflow saved

    solveQuantifiedWanted visited' localGivens (QuantifiedPred variables antecedents consequent) = do
      (freshVariables, substitution) <- freshQuantifiedVariables variables
      let instantiatedAntecedents = map (applySubstPred substitution) antecedents
          instantiatedConsequent = applySubstPred substitution consequent
      consequenceVariable <- freshEvVar
      -- The evidence of a quantified wanted is under its type and
      -- dictionary lambdas, so a dictionary of it cannot be a binding of
      -- an outer group.
      outerGroup <- getRecursiveGroup
      setRecursiveGroup Nothing
      result <-
        solveDictWithGivensVisited
          (ctPred ct : visited')
          (localGivens <> instantiatedAntecedents)
          (ct {ctPred = instantiatedConsequent, ctEvVar = consequenceVariable})
      setRecursiveGroup outerGroup
      case result of
        DictStuck _ -> pure (DictStuck ct)
        DictSolved -> do
          maybeBody <- lookupEvidence consequenceVariable
          case maybeBody of
            Nothing -> pure (DictStuck ct)
            Just body -> do
              antecedentTypes <- mapM predicateType instantiatedAntecedents
              let dictionaryBody = foldr (uncurry EvDictLam) body (zip instantiatedAntecedents antecedentTypes)
                  quantifiedBody = foldr EvTypeLam dictionaryBody freshVariables
              bindEvidence (ctEvVar ct) quantifiedBody
              pure DictSolved
    solveQuantifiedWanted _ _ _ = pure (DictStuck ct)

    useQuantifiedEvidence visited' target source (QuantifiedPred variables antecedents consequent) =
      searchQuantifiedChain
        visited'
        target
        variables
        (applyQuantifiedEvidence visited' source variables antecedents)
        consequent
        []
    useQuantifiedEvidence _ _ _ _ = pure Nothing

    applyQuantifiedEvidence visited' source variables antecedents substitution = do
      let typeArguments = map (\variable -> Map.findWithDefault (TcTyVar variable) (tvUnique variable) substitution) variables
          instantiatedAntecedents = map (applySubstPred substitution) antecedents
      antecedentEvidence <- mapM (solveSubPred visited') instantiatedAntecedents
      pure $ do
        evidence <- sequence antecedentEvidence
        pure (foldl EvDictApp (foldl EvTypeApp source typeArguments) evidence)

    searchQuantifiedChain visited' target variables build sourcePredicate classVisited =
      case matchQuantifiedPredicate variables sourcePredicate target of
        Just substitution -> build =<< completeQuantifiedSubstitution variables substitution
        Nothing ->
          case sourcePredicate of
            ClassPred sourceClass sourceArguments
              | sourceClass `elem` classVisited -> pure Nothing
              | otherwise -> whenSuperClassCanGive sourceClass target $ do
                  classInfo <- lookupClass sourceClass
                  case classInfo of
                    Nothing -> pure Nothing
                    Just info -> do
                      kinds <- getKinds
                      let visibleSubstitution =
                            Map.fromList
                              [ (tvUnique variable, argument)
                              | (variable, argument) <- zip (ciTyVars info) sourceArguments
                              ]
                      classSubstitution <- fromMaybe visibleSubstitution <$> matchInstanceKinds (ciTyVars info) visibleSubstitution
                      let fieldTypes = classFieldTypes info classSubstitution
                      case traverse (superClassPred kinds classSubstitution) (ciSuperClassTypes info) of
                        Nothing -> pure Nothing
                        Just superClasses -> do
                          normalized <- mapM normalizeGiven superClasses
                          searchQuantifiedSuperClasses
                            visited'
                            target
                            variables
                            build
                            sourcePredicate
                            (sourceClass : classVisited)
                            (ciOrigin info)
                            fieldTypes
                            0
                            normalized
            _ -> pure Nothing

    -- A superclass of a quantified given need not mention every bound
    -- variable: @forall a. V v a@ has the superclass @C v@. Then the match
    -- leaves @a@ free, and the evidence must still apply the given to a
    -- type. As in GHC, any type does: the unit type at @Type@, and @Any@ at
    -- another kind.
    completeQuantifiedSubstitution variables substitution = foldM complete substitution variables
      where
        complete current variable
          | Map.member (tvUnique variable) current = pure current
          | otherwise = do
              filler <- undeterminedTypeOfKind =<< zonkType (applySubst current (tvKind variable))
              pure (Map.insert (tvUnique variable) filler current)

    searchQuantifiedSuperClasses _ _ _ _ _ _ _ _ _ [] = pure Nothing
    searchQuantifiedSuperClasses visited' target variables build sourcePredicate classVisited sourceOrigin fieldTypes index (superClass : rest) = do
      let project substitution = do
            source <- build substitution
            pure $ do
              sourceEvidence <- source
              pure
                ( EvSuperClass
                    sourceEvidence
                    sourceOrigin
                    (applySubstPred substitution sourcePredicate)
                    (map (applySubst substitution) fieldTypes)
                    index
                )
      result <-
        case superClass of
          QuantifiedPred newVariables antecedents consequent ->
            searchQuantifiedChain
              visited'
              target
              (variables <> newVariables)
              ( \substitution -> do
                  projected <- project substitution
                  case projected of
                    Nothing -> pure Nothing
                    Just evidence -> applyQuantifiedEvidence visited' evidence newVariables antecedents substitution
              )
              consequent
              classVisited
          _ ->
            searchQuantifiedChain visited' target variables project superClass classVisited
      case result of
        Just evidence -> pure (Just evidence)
        Nothing ->
          searchQuantifiedSuperClasses visited' target variables build sourcePredicate classVisited sourceOrigin fieldTypes (index + 1) rest

    freshQuantifiedVariables = foldM freshOne ([], Map.empty)
      where
        freshOne (variables, substitution) variable = do
          fresh <- freshSkolemTv (tvName variable)
          let kind = applySubst substitution (tvKind variable)
              freshVariable = setTyVarKind kind fresh
          pure (variables <> [freshVariable], Map.insert (tvUnique variable) (TcTyVar freshVariable) substitution)

    predicateType predicate =
      case predicate of
        ClassPred classTyCon arguments -> pure (TcTyCon classTyCon arguments)
        EqPred left right -> do
          kinds <- getKinds
          equalityTyCon <- wiredTyCon tcWiringEqualityTyCon (KFun (typeKind kinds) (KFun (typeKind kinds) (constraintKind kinds)))
          pure (TcTyCon equalityTyCon [left, right])
        IParamPred name payload -> implicitParamType name payload
        IrredPred constraint -> pure constraint
        QuantifiedPred variables antecedents consequent -> do
          consequentType <- predicateType consequent
          let qualified = if null antecedents then consequentType else TcQualTy antecedents consequentType
          pure (foldr TcForAllTy qualified variables)

-- | Whether evidence names a given predicate. A recursive dictionary names
-- itself in this way.
mentionsGiven :: Pred -> EvTerm -> Bool
mentionsGiven predicate evidence =
  case evidence of
    EvGiven given -> given == predicate
    EvDict _ _ _ arguments -> any (mentionsGiven predicate) arguments
    EvSuperClass inner _ _ _ _ -> mentionsGiven predicate inner
    EvCast inner _ -> mentionsGiven predicate inner
    EvTypeable _ _ _ kindArguments arguments -> any (mentionsGiven predicate . snd) kindArguments || any (mentionsGiven predicate) arguments
    EvTypeableLiteral _ _ _ _ inner -> mentionsGiven predicate inner
    EvTypeableApp _ _ _ functionEvidence argumentEvidence -> mentionsGiven predicate functionEvidence || mentionsGiven predicate argumentEvidence
    EvTypeLam _ body -> mentionsGiven predicate body
    EvDictLam _ _ body -> mentionsGiven predicate body
    EvTypeApp function _ -> mentionsGiven predicate function
    EvDictApp function argument -> mentionsGiven predicate function || mentionsGiven predicate argument
    EvCallStackPush _ _ _ parent -> mentionsGiven predicate parent
    EvRecursive inner _ body -> inner /= predicate && mentionsGiven predicate body
    EvRecursiveGroup bindings body ->
      predicate `notElem` [inner | (inner, _, _) <- bindings]
        && (any (\(_, _, dictionary) -> mentionsGiven predicate dictionary) bindings || mentionsGiven predicate body)
    EvVarTerm {} -> False
    EvEqualityDict {} -> False
    EvCoercible {} -> False
    EvCoercion {} -> False
    EvTypeLit {} -> False
    EvHasField {} -> False
    EvWithDict {} -> False
    EvCallStackEmpty {} -> False
    EvExceptionContextEmpty {} -> False

-- | Whether evidence holds a recursive dictionary or a group of recursive
-- dictionaries.
containsRecursiveDictionary :: EvTerm -> Bool
containsRecursiveDictionary evidence =
  case evidence of
    EvRecursive {} -> True
    EvRecursiveGroup {} -> True
    EvDict _ _ _ arguments -> any containsRecursiveDictionary arguments
    EvSuperClass inner _ _ _ _ -> containsRecursiveDictionary inner
    EvCast inner _ -> containsRecursiveDictionary inner
    EvTypeable _ _ _ kindArguments arguments -> any (containsRecursiveDictionary . snd) kindArguments || any containsRecursiveDictionary arguments
    EvTypeableLiteral _ _ _ _ inner -> containsRecursiveDictionary inner
    EvTypeableApp _ _ _ functionEvidence argumentEvidence -> containsRecursiveDictionary functionEvidence || containsRecursiveDictionary argumentEvidence
    EvTypeLam _ body -> containsRecursiveDictionary body
    EvDictLam _ _ body -> containsRecursiveDictionary body
    EvTypeApp function _ -> containsRecursiveDictionary function
    EvDictApp function argument -> containsRecursiveDictionary function || containsRecursiveDictionary argument
    EvCallStackPush _ _ _ parent -> containsRecursiveDictionary parent
    EvVarTerm {} -> False
    EvGiven {} -> False
    EvEqualityDict {} -> False
    EvCoercible {} -> False
    EvCoercion {} -> False
    EvTypeLit {} -> False
    EvHasField {} -> False
    EvWithDict {} -> False
    EvCallStackEmpty {} -> False
    EvExceptionContextEmpty {} -> False

-- | Whether evidence names an evidence variable.
mentionsEvidenceVariable :: EvTerm -> Bool
mentionsEvidenceVariable evidence =
  case evidence of
    EvVarTerm {} -> True
    EvGiven {} -> False
    EvDict _ _ _ arguments -> any mentionsEvidenceVariable arguments
    EvSuperClass inner _ _ _ _ -> mentionsEvidenceVariable inner
    EvCast inner _ -> mentionsEvidenceVariable inner
    EvTypeable _ _ _ kindArguments arguments -> any (mentionsEvidenceVariable . snd) kindArguments || any mentionsEvidenceVariable arguments
    EvTypeableLiteral _ _ _ _ inner -> mentionsEvidenceVariable inner
    EvTypeableApp _ _ _ functionEvidence argumentEvidence -> mentionsEvidenceVariable functionEvidence || mentionsEvidenceVariable argumentEvidence
    EvTypeLam _ body -> mentionsEvidenceVariable body
    EvDictLam _ _ body -> mentionsEvidenceVariable body
    EvTypeApp function _ -> mentionsEvidenceVariable function
    EvDictApp function argument -> mentionsEvidenceVariable function || mentionsEvidenceVariable argument
    EvCallStackPush _ _ _ parent -> mentionsEvidenceVariable parent
    EvRecursive _ _ body -> mentionsEvidenceVariable body
    EvRecursiveGroup bindings body -> any (\(_, _, dictionary) -> mentionsEvidenceVariable dictionary) bindings || mentionsEvidenceVariable body
    EvEqualityDict {} -> False
    EvCoercible {} -> False
    EvCoercion {} -> False
    EvTypeLit {} -> False
    EvHasField {} -> False
    EvWithDict {} -> False
    EvCallStackEmpty {} -> False
    EvExceptionContextEmpty {} -> False

-- | The instances whose heads match the arguments, without an instance that
-- a more specific match overlaps. For @MonadState s (StateT s m)@ the
-- instance for @StateT s m@ wins over an overlappable instance for @t m@,
-- although the context of the overlappable instance can also be solvable.
--
-- A more specific instance that does not match yet can match when the meta
-- variables of the wanted get a type. Then no candidate that it overlaps
-- is correct yet, as in GHC. For example, the wanted @Wrap b0 A@ must wait
-- for @b0@ when the instances are @Wrap a A@ and @Wrap A A@. If the solver
-- uses @Wrap a A@ immediately, its context can make the same wanted again
-- with a new meta variable, and the solver does not stop.
--
-- As in GHC, an incoherent instance does not cause a wait. An incoherent
-- candidate is correct immediately, and an incoherent instance that can
-- match later does not stop another candidate.
mostSpecificInstances :: [TcType] -> [InstanceInfo] -> [InstanceInfo]
mostSpecificInstances args instances =
  [ candidate
  | candidate <- candidates,
    not (any (`moreSpecificThan` candidate) candidates),
    iiIncoherent candidate
      || not (any (\other -> not (iiIncoherent other) && other `moreSpecificThan` candidate && couldMatchLater (iiHead other) args) others)
  ]
  where
    (openCandidates, openOthers) = partition (\instanceInfo -> isJust (matchInstanceHead (iiHead instanceInfo) args)) instances
    -- An open kind meta of the wanted can match the heads of two
    -- instances at different kinds, as @C ('Nothing \@m)@ matches @C
    -- ('Nothing \@Type)@ and @C ('Nothing \@Bool)@. The order of the
    -- instances must not select the kind. Thus an open kind settles only
    -- when one candidate matches. Else only the exact matches are
    -- candidates.
    (candidates, others) = case openCandidates of
      [_] -> (openCandidates, openOthers)
      _ ->
        let (exact, inexact) = partition (\instanceInfo -> isJust (matchTypes (iiHead instanceInfo) args)) openCandidates
         in (exact, inexact <> openOthers)
    moreSpecificThan specific general =
      isJust (matchTypes (iiHead general) (iiHead specific))
        && isNothing (matchTypes (iiHead specific) (iiHead general))

-- | Whether instance head types can match the wanted types after the meta
-- variables of the wanted types get types. A rigid type variable of the
-- wanted types does not change. A pattern variable that occurs two times
-- must bind types that can become equal.
couldMatchLater :: [TcType] -> [TcType] -> Bool
couldMatchLater patterns targets
  | length patterns /= length targets = False
  | otherwise =
      case concat <$> zipWithM bindings patterns targets of
        Nothing -> False
        Just bound ->
          and
            [ canBecomeEqual left right
            | values <- Map.elems (Map.fromListWith (<>) [(tvUnique variable, [target]) | (variable, target) <- bound]),
              (left, right) <- zip values (drop 1 values)
            ]
  where
    bindings patternType target =
      case (patternType, target) of
        (TcTyVar variable, _) -> Just [(variable, target)]
        (_, TcMetaTv _) -> Just []
        (TcTyConApp tyCon kindArguments arguments, TcTyConApp targetTyCon targetKindArguments targetArguments)
          | not (isKindedTyCon patternType || isKindedTyCon target),
            tyCon == targetTyCon && length arguments == length targetArguments ->
              concat <$> mapM (uncurry bindings) (pairedKindArguments kindArguments targetKindArguments <> zip arguments targetArguments)
        (TcFunTy argument result, TcFunTy targetArgument targetResult) -> (<>) <$> bindings argument targetArgument <*> bindings result targetResult
        (TcAppTy function argument, TcAppTy targetFunction targetArgument) -> (<>) <$> bindings function targetFunction <*> bindings argument targetArgument
        (TcAppTy function argument, TcTyConApp targetTyCon targetKinds targetArguments@(_ : _)) ->
          (<>) <$> bindings function (TcTyConApp targetTyCon targetKinds (init targetArguments)) <*> bindings argument (last targetArguments)
        (TcTyConApp tyCon kindArguments arguments@(_ : _), TcAppTy targetFunction targetArgument) ->
          (<>) <$> bindings (TcTyConApp tyCon kindArguments (init arguments)) targetFunction <*> bindings (last arguments) targetArgument
        _
          | isJust (matchTypes [patternType] [target]) -> Just []
          | otherwise -> Nothing
    canBecomeEqual left right =
      case (left, right) of
        (TcMetaTv _, _) -> True
        (_, TcMetaTv _) -> True
        (TcTyCon tyCon arguments, TcTyCon tyCon' arguments') ->
          tyCon == tyCon' && length arguments == length arguments' && and (zipWith canBecomeEqual arguments arguments')
        (TcFunTy argument result, TcFunTy argument' result') -> canBecomeEqual argument argument' && canBecomeEqual result result'
        (TcAppTy function argument, TcAppTy function' argument') -> canBecomeEqual function function' && canBecomeEqual argument argument'
        _ -> left == right

typeableArguments :: TcType -> Maybe [TcType]
typeableArguments ty =
  case ty of
    TcTyCon _ arguments -> Just arguments
    TcKindedTyCon {} -> Just []
    TcFunTy argument result -> Just [argument, result]
    TcTyVar {} -> Nothing
    TcMetaTv {} -> Nothing
    -- The bare function arrow, as in @Typeable (->)@, is a type constructor.
    TcArrowTy -> Just []
    TcTyLit {} -> Nothing
    TcForAllTy {} -> Nothing
    TcQualTy {} -> Nothing
    TcAppTy {} ->
      case collectTypeApplications ty of
        (TcKindedTyCon {}, arguments) -> Just arguments
        (TcArrowTy, arguments) -> Just arguments
        _ -> Nothing

-- | The rewrite rule sets that the given equalities permit, most
-- specific first. Each rule's coercion proves @from ~ to@.
--
-- The first set holds every family rule: a family application rewrites to
-- the other side of its given. A given whose two sides are both family
-- applications rewrites nothing.
--
-- The given equalities between two rigid variables divide the variables
-- into classes. For each variable of a class, a set rewrites all the
-- variables of the class to that variable, and the family rules with the
-- same rewrites. The solver rewrites the givens as well as the wanted.
-- One set for each class is necessary: the givens @a ~ a2, ..., a ~ a9@
-- of the tuple instances of @Control.Lens.At@ make the wanted @Each (a,
-- a2, ..., a9) t a b@. Only the rewrite of all the variables to one
-- variable matches the instance @Each (a, a, ..., a)@. A set for each
-- rewrite of one variable made the solver try each order of the rewrites,
-- and the number of orders is exponential. The target of the rewrite is
-- important: with the givens @m ~~ m'@ and @MonadReader r m'@, only the
-- rewrite to @m'@ solves the wanted @Monad m@.
--
-- Each later set adds one rule to the family rules. A rigid variable equal
-- to a type that is not a variable rewrites to that type.
--
-- The last set adds one rule for each such variable. The rules also rewrite
-- the superclasses of a given, and one of them can need more than one rule.
-- With the givens @ColorModel cs e@, @cs ~ Alpha b@ and @e ~ Word8@ of
-- @massiv-io@, the superclass @Storable (Color cs e)@ solves the wanted
-- @Storable (Color (Alpha b) Word8)@ only after the two rewrites.
givenRewriteRuleSets :: [Pred] -> TcM [[(TcType, TcType, Coercion)]]
givenRewriteRuleSets givens = do
  kindContext <- currentKindContext
  written <- allGivenEqualities givens
  decomposed <- concat <$> mapM (decomposeGiven (8 :: Int)) written
  -- A rule is compared with a wanted whose families are reduced, so its
  -- sides are reduced too. The proof still names the given as written.
  reduced <- traverse (\(left, right, proof) -> (,,proof) <$> reduceTypeFamilies left <*> reduceTypeFamilies right) decomposed
  let reducedEqualities = decomposed <> [equality | equality@(left, right, _) <- reduced, (left, right) `notElem` [(l, r) | (l, r, _) <- decomposed]]
  derived <- substitutedEqualities reducedEqualities
  let equalities = reducedEqualities <> derived
  oriented <- mapM orient equalities
  let familyRules = concat [rules | (rules, _, _) <- oriented]
      variableRules = concat [rules | (_, rules, _) <- oriented]
      -- A renaming can change the kind of its variable too. With @m ~~
      -- m1@ for @m :: Method t@ and @m1 :: Method 'Request@, the rewrite of
      -- @TMessage \@t m@ to @TMessage \@'Request m1@ needs the rule of @t@
      -- (see 'kindRules').
      renamingRules =
        [ renamedFamilyRules renaming <> familyRules <> renaming <> concatMap (kindRules variableRules) renaming
        | renaming <- variableRenamings (concat [pairs | (_, _, pairs) <- oriented])
        ]
      renamedFamilyRules renaming =
        [ (from', to', Trans (Sym fromProof) (Trans proof toProof))
        | (from, to, proof) <- familyRules,
          let (from', fromProof) = rewriteWithRules kindContext renaming from
              (to', toProof) = rewriteWithRules kindContext renaming to,
          not (sameType from' from && sameType to' to)
        ]
      -- The first rule of each variable.
      firstRules = List.nubBy (\(left, _, _) (right, _, _) -> sameType left right) variableRules
      variableSets = [([rule], kindRules variableRules rule) | rule <- variableRules] <> [(firstRules, []) | _ : _ : _ <- [firstRules]]
  variableRuleSets <- mapM (\(rules, ruleKinds) -> (\breakers -> familyRules <> breakers <> rules <> ruleKinds) . concat <$> mapM breakerRules rules) variableSets
  pure (familyRules : renamingRules <> variableRuleSets)
  where
    -- The first rule that matches a type rewrites it. Thus an identity rule
    -- before the rule of the variable keeps an application as it is. See
    -- 'cycleBreakers'.
    breakerRules (variable, to, _) = do
      breakers <- cycleBreakers variable to
      pure [(application, application, Refl application) | application <- breakers]
    -- A heterogeneous given changes the kind of its variable. The match on
    -- @SMA :: SMethod 'MA@ gives @m ~ 'MA@ with @m :: Method k0 k1@, and
    -- the kind equality gives @k0 ~ 'FC@ and @k1 ~ 'TN@. The rewrite of
    -- @Cap \@k0 \@k1 m@ to @Cap \@'FC \@'TN 'MA@ must prove its kind
    -- arguments from these equalities. Thus the set of a variable rule
    -- also has the rules of the variables in the kind of that variable.
    kindRules rules (TcTyVar variable, _, _) =
      [ rule
      | rule@(TcTyVar kindVariable, _, _) <- rules,
        tvUnique kindVariable `elem` typeVariableUniques (tvKind variable)
      ]
    kindRules _ _ = []
    -- A given that fixes a variable rewrites the other givens, and the
    -- result can reduce. Two nested GADT matches give @tp ~ Base sr@ and
    -- then @sr ~ 'SRInt@. The second given rewrites the first to @tp ~
    -- Base 'SRInt@, which reduces to @tp ~ 'IntT@. Only that equality
    -- rewrites the wanted @Num (GroundValue tp)@ to @Num (GroundValue
    -- 'IntT)@. The proof names the givens as written.
    --
    -- The given @b ~ Body b P@ for @type Body b :: Type -> Type@ names @b@
    -- in its own family application. It rewrites the application to @b@,
    -- because the opposite direction makes a type larger. With the given
    -- @Anno (T (Body b P)) ~ E@, the result @Anno (T b) ~ E@ rewrites the
    -- wanted @HasLoc (Anno (T b))@. Each step makes the type smaller, thus
    -- the rewrite repeats until @Body (Body b P) P@ also becomes @b@.
    substitutedEqualities equalities = do
      kindContext <- currentKindContext
      substitution <- fmap concat . sequence $
        [ do
            family <- isTypeFamilyApplication to
            cyclic <- isFamilyHeadedApplication to
            pure $
              if containsType (TcTyVar variable) to
                then [(to, TcTyVar variable, Sym proof) | cyclic]
                else [(TcTyVar variable, to, proof) | not family]
        | (left, right, given) <- equalities,
          (TcTyVar variable, to, proof) <- [(left, right, given), (right, left, Sym given)],
          not (isTyVar to)
        ]
      let folds = [rule | rule@(_, TcTyVar _, _) <- substitution]
          fold ty
            | null folds || sameType folded ty = (ty, Refl ty)
            | otherwise = (result, Trans proof rest)
            where
              (folded, proof) = rewriteWithRules kindContext folds ty
              (result, rest) = fold folded
          substitute ty
            | sameType substituted ty = (ty, Refl ty)
            | null folds = (substituted, proof)
            | otherwise = (result, Trans proof rest)
            where
              (substituted, proof) = rewriteWithRules kindContext substitution ty
              (result, rest) = fold substituted
      if null substitution
        then pure []
        else fmap concat . sequence $
          [ do
              left'' <- reduceTypeFamilies left'
              right'' <- reduceTypeFamilies right'
              pure
                [ (left'', right'', Trans (Sym leftProof) (Trans proof rightProof))
                | not (sameType left'' right''),
                  (left'', right'') `notElem` [(l, r) | (l, r, _) <- equalities]
                ]
          | (left, right, proof) <- equalities,
            let (left', leftProof) = substitute left
                (right', rightProof) = substitute right,
            not (sameType left' left && sameType right' right)
          ]
    isTyVar ty =
      case ty of
        TcTyVar _ -> True
        _ -> False
    -- For each variable of each class, the rules that rewrite all the
    -- variables of the class to that variable. The root of a class is the
    -- left side of a given, and the last target. Thus the given @a ~ b@
    -- first rewrites @a@ to @b@, as the given states it.
    variableRenamings pairs =
      [ [ (TcTyVar variable, TcTyVar target, compose proof (symmetric targetProof))
        | (variable, proof) <- members,
          not (sameTyVar variable target)
        ]
      | members <- variableClasses pairs,
        (target, targetProof) <- reverse members
      ]
    compose (Refl _) proof = proof
    compose proof (Refl _) = proof
    compose first second = Trans first second
    symmetric proof = case proof of
      Refl {} -> proof
      Sym inner -> inner
      _ -> Sym proof
    -- The classes of the variables. Each variable has a proof of
    -- @variable ~ root@ along a path of givens. The root is the first
    -- variable of its class.
    variableClasses pairs = go [] pairs
      where
        go _ [] = []
        go seen ((left, _, _) : rest)
          | any (sameTyVar left) seen = go seen rest
          | otherwise =
              let members = walk [(left, Refl (TcTyVar left))] [left]
               in members : go (map fst members <> seen) rest
        walk reached [] = reached
        walk reached (current : queue) =
          let toRoot = fromMaybe (Refl (TcTyVar current)) (listToMaybe [proof | (other, proof) <- reached, sameTyVar other current])
              next =
                [ (other, compose step toRoot)
                | (left, right, proof) <- pairs,
                  (other, step) <-
                    [(right, Sym proof) | sameTyVar left current]
                      <> [(left, proof) | sameTyVar right current],
                  not (any (sameTyVar other . fst) reached)
                ]
              new = List.nubBy (\(x, _) (y, _) -> sameTyVar x y) next
           in walk (reached <> new) (queue <> map fst new)
    -- A given equality between two applications of one constructor also
    -- gives the equalities of their arguments: @M1 f ~ M1 g@ gives @f ~
    -- g@, which can rewrite a wanted @C f@ to the given @C g@. Each part
    -- keeps the given and its projection. See 'projectNominalEquality'.
    decomposeGiven depth equality@(left, right, proof)
      | depth <= 0 || not (decomposable left && decomposable right) = pure [equality]
      | otherwise = do
          projected <- projectNominalEquality left right proof
          case projected of
            Nothing -> pure [equality]
            Just parts -> do
              decomposed <-
                mapM
                  (decomposeGiven (depth - 1))
                  [part | part@(childLeft, childRight, _) <- parts, not (sameType childLeft childRight)]
              pure (equality : concat decomposed)
    decomposable ty =
      case ty of
        TcTyCon {} -> True
        TcAppTy {} -> True
        TcFunTy {} -> True
        _ -> False
    orient (left, right, proof) = do
      leftIsFamily <- isFamilyHeadedApplication left
      rightIsFamily <- isFamilyHeadedApplication right
      pure $ case (leftIsFamily, rightIsFamily) of
        (True, False) -> ([(left, right, proof)], skolemRule right left (Sym proof), [])
        (False, True) -> ([(right, left, Sym proof)], skolemRule left right proof, [])
        (False, False) -> case (left, right) of
          (TcTyVar leftVar, TcTyVar rightVar)
            | sameTyVar leftVar rightVar -> ([], [], [])
            | otherwise -> ([], [], [(leftVar, rightVar, proof)])
          _ -> ([], variableRule left right proof, [])
        -- Two family applications have no preferred side. Each direction
        -- is an alternative: the given @AllB c b ~ GAll 0 c (Rep b)@
        -- rewrites a wanted @GAll 0 c (Rep b)@ to the given @AllB c b@.
        -- A direction whose result contains its own left side is not a
        -- rule: the given @F (F a) ~ F a@ would rewrite @F a@ to @F (F
        -- a)@, and each rewritten wanted to a larger one, without end.
        (True, True)
          | sameType left right -> ([], [], [])
          | otherwise ->
              ( [],
                [ rule
                | rule@(from, to, _) <- [(left, right, proof), (right, left, Sym proof)],
                  not (containsType from to)
                ],
                []
              )
    containsType from ty =
      sameType from ty
        || case ty of
          TcKindedTyCon {} -> False
          TcTyConApp _ kindArguments arguments -> any (containsType from) kindArguments || any (containsType from) arguments
          TcAppTy function argument -> containsType from function || containsType from argument
          TcFunTy domain range -> containsType from domain || containsType from range
          TcForAllTy _ body -> containsType from body
          _ -> False
    -- A rigid variable equal to a family application also rewrites to
    -- that application, as an alternative. The given @bool ~ BooleanOf
    -- a@ turns the wanted @Boolean bool@ into @Boolean (BooleanOf a)@,
    -- which the superclass of a given @EqB a@ solves.
    skolemRule variable application proof =
      case variable of
        TcTyVar _
          | not (containsType variable application) -> [(variable, application, proof)]
        _ -> []
    variableRule left right proof =
      case (left, right) of
        (TcTyVar _, _) -> [(left, right, proof)]
        (_, TcTyVar _) -> [(right, left, Sym proof)]
        _ -> []

-- | Whether two predicates are the same up to the spelling of their
-- applications ('canonicalPred'). The evidence keeps each predicate as
-- written, because only that spelling has its kind arguments.
samePredicate :: Pred -> Pred -> Bool
samePredicate left right = left == right || canonicalPred left == canonicalPred right

-- | One spelling of a predicate for the comparison with a given. A
-- poly-kinded constructor that a use site applied to its kinds heads an
-- application spine (@Product \@k f g@), and another use can write the
-- same type as a partial application without its kinds (@Product f g@).
-- Both become the partial application. The kinds follow from the
-- arguments.
canonicalPred :: Pred -> Pred
canonicalPred predicate =
  case predicate of
    ClassPredApp className classKindArguments arguments -> ClassPredApp className (map canonicalApplications classKindArguments) (map canonicalApplications arguments)
    -- A stuck constraint compares the same way: the given @Constraints k
    -- (Re p a b)@ of a signature and the wanted at the same type.
    IrredPred constraint -> IrredPred (canonicalApplications constraint)
    EqPred left right -> EqPred (canonicalApplications left) (canonicalApplications right)
    _ -> predicate

-- | Rewrite every occurrence of a rule's left side, outermost first, and
-- prove the result equal to the original by congruence. Types under a
-- binder stay as they are.
rewriteWithRules :: KindContext -> [(TcType, TcType, Coercion)] -> TcType -> (TcType, Coercion)
rewriteWithRules context rules = go
  where
    go ty =
      case [(to, proof) | (from, to, proof) <- rules, sameType from ty] of
        (to, proof) : _ -> (to, proof)
        [] ->
          case ty of
            TcTyConApp tyCon kindArguments arguments
              | Just (to, proof, extra) <- rewriteApplicationPrefix rules tyCon kindArguments arguments ->
                  let (extra', extraProofs) = unzip (map go extra)
                   in (List.foldl' mkAppTy to extra', List.foldl' AppCo proof extraProofs)
            TcTyConApp tyCon kindArguments arguments ->
              let (arguments', proofs) = unzip (map go arguments)
               in if and (zipWith sameType arguments' arguments)
                    then (ty, Refl ty)
                    else rewriteTyConArguments context rules tyCon kindArguments arguments arguments' proofs
            TcAppTy function argument ->
              let (function', functionProof) = go function
                  (argument', argumentProof) = go argument
               in if sameType function' function && sameType argument' argument
                    then (ty, Refl ty)
                    else (mkAppTy function' argument', AppCo functionProof argumentProof)
            TcFunTy domain range ->
              let (domain', domainProof) = go domain
                  (range', rangeProof) = go range
               in if sameType domain' domain && sameType range' range
                    then (ty, Refl ty)
                    else (TcFunTy domain' range', FunCo domainProof rangeProof)
            TcForAllTy variable body ->
              let (body', proof) = go body
               in if sameType body' body
                    then (ty, Refl ty)
                    else (TcForAllTy variable body', ForAllCo variable proof)
            TcQualTy predicates body
              | Just rewrittenPredicates <- traverse (rewritePredicateWithRules context rules) predicates ->
                  let (body', bodyProof) = go body
                      (predicates', proofs) = unzip rewrittenPredicates
                   in if predicates' == predicates && sameType body' body
                        then (ty, Refl ty)
                        else (TcQualTy predicates' body', foldr FunCo bodyProof proofs)
            _ -> (ty, Refl ty)

-- | Rewrite a predicate as 'rewriteWithRules' does, and prove its evidence
-- type equal to the original one. The evidence type of a quantified
-- predicate is a polymorphic function from its antecedents. The evidence
-- type of an implicit parameter is its payload. An equality gives nothing,
-- thus a quantified predicate with an equality in it gives nothing.
rewritePredicateWithRules :: KindContext -> [(TcType, TcType, Coercion)] -> Pred -> Maybe (Pred, Coercion)
rewritePredicateWithRules context rules predicate =
  case predicate of
    ClassPred constructor arguments ->
      let (arguments', proofs) = unzip (map (rewriteWithRules context rules) arguments)
       in Just (ClassPred constructor arguments', TyConAppCo constructor arguments proofs [])
    IrredPred constraint ->
      let (constraint', proof) = rewriteWithRules context rules constraint
       in Just (IrredPred constraint', proof)
    QuantifiedPred variables antecedents consequent -> do
      (antecedents', antecedentProofs) <- unzip <$> traverse (rewritePredicateWithRules context rules) antecedents
      (consequent', consequentProof) <- rewritePredicateWithRules context rules consequent
      Just (QuantifiedPred variables antecedents' consequent', foldr ForAllCo (foldr FunCo consequentProof antecedentProofs) variables)
    IParamPred name payload ->
      let (payload', proof) = rewriteWithRules context rules payload
       in Just (IParamPred name payload', proof)
    EqPred {} -> Nothing

-- | The evidence for a wanted implicit parameter from the evidence of its binding.
--
-- An occurrence of a function with a @HasCallStack@ constraint pushes its call
-- site onto the parent call stack. As in GHC, the call stack names the
-- function without the module qualifier of the occurrence. Thus @H.foo@
-- gives the name @foo@. An occurrence without a location pushes nothing.
implicitParamEvidence :: Ct -> Text -> TcType -> EvTerm -> TcM EvTerm
implicitParamEvidence ct name payload parent =
  case (callStackOrigin name payload, ctOrigin ct, ctLoc ct) of
    (Just origin, OccurrenceOf function, Just span') -> do
      location <- sourceLocation span'
      pure $ case location of
        Just (SourceLocation file startLine startColumn endLine endColumn) ->
          EvCallStackPush origin (unqualifiedOccurrence function) (CallSite file startLine startColumn endLine endColumn) parent
        Nothing -> parent
    _ -> pure parent

-- | The name of an occurrence without its module qualifier. A qualifier is
-- a sequence of module name parts, and each part is followed by a dot.
-- Thus @M.foo@ gives @foo@, and @M..@ gives the operator @.@.
unqualifiedOccurrence :: Text -> Text
unqualifiedOccurrence occurrence =
  case T.uncons occurrence of
    Just (first, _)
      | isUpper first,
        (part, rest) <- T.span isModuleNameCharacter occurrence,
        Just (_, name) <- T.uncons rest,
        T.isPrefixOf "." rest,
        not (T.null name),
        not (T.null part) ->
          unqualifiedOccurrence name
    _ -> occurrence
  where
    isModuleNameCharacter character = isAlphaNum character || character == '_' || character == '\''

-- | The package and module of the @CallStack@ type when the implicit
-- parameter has the type @CallStack@.
--
-- The type alone makes an implicit parameter a call stack. Like GHC, the
-- solver accepts a name other than @?callStack@, such as @?callstack@. A
-- given solves only a wanted with the same name, so a wanted with another
-- name gets the empty call stack.
callStackOrigin :: Text -> TcType -> Maybe (Text, Text)
callStackOrigin _name payload =
  case payload of
    TcTyCon tyCon []
      | tyConName tyCon == "CallStack" ->
          Just (packageIdText (tyConPackageId tyCon), tyConModuleName tyCon)
    _ -> Nothing

-- | The package and module of the @ExceptionContext@ type when the
-- implicit parameter has the type @ExceptionContext@.
--
-- Like GHC, the solver gives the empty exception context to an unsolved
-- parameter of this type. Thus, the construction of a @SomeException@
-- outside a handler does not need a binding of @?exceptionContext@.
exceptionContextOrigin :: TcType -> Maybe (Text, Text)
exceptionContextOrigin payload =
  case payload of
    TcTyCon tyCon []
      | tyConName tyCon == "ExceptionContext" ->
          Just (packageIdText (tyConPackageId tyCon), tyConModuleName tyCon)
    _ -> Nothing

-- | True for an implicit parameter that gets a default value when it is
-- unsolved: a call stack or an exception context. GHC never infers these
-- constraints.
isDefaultedImplicitParam :: Pred -> Bool
isDefaultedImplicitParam predicate =
  case predicate of
    IParamPred name payload -> isJust (callStackOrigin name payload) || isJust (exceptionContextOrigin payload)
    _ -> False

-- | Report an unsolved dictionary constraint.
--
-- An unsolved call-stack parameter is not an error. It gets the empty call
-- stack, as in GHC.
-- | The sort of literal that a class of the type-level literals takes:
-- @KnownNat@, @KnownSymbol@ or @KnownChar@ of the wiring. The result is
-- 'Nothing' for each other class.
--
-- The module, name, namespace, and arity identify the class, as for
-- 'isHasFieldClass'. A user class with the name @KnownNat@ in a different
-- module is not this class. Its instances solve its wanteds.
typeLitClassSort :: TcWiring -> TyCon -> Maybe (TyLit -> Bool)
typeLitClassSort wiring tyCon
  | tyConModuleName tyCon `elem` tcWiringTypeLitClassModules wiring,
    tyConNamespace tyCon == ResolutionNamespaceType,
    tyConArity tyCon == 1 =
      case tyConName tyCon of
        "KnownNat" -> Just isNatLiteral
        "KnownSymbol" -> Just isSymbolLiteral
        "KnownChar" -> Just isCharLiteral
        _ -> Nothing
  | otherwise = Nothing

-- | True for the class @Typeable@ of the wiring. The module, name,
-- namespace, and arity identify the class, as for 'isHasFieldClass'. A user
-- class with the name @Typeable@ in a different module is not this class.
isTypeableClass :: TcWiring -> TyCon -> Bool
isTypeableClass wiring tyCon =
  tyConName tyCon == "Typeable"
    && tyConModuleName tyCon `elem` tcWiringTypeableClassModules wiring
    && tyConNamespace tyCon == ResolutionNamespaceType
    && tyConArity tyCon == 1

isNatLiteral :: TyLit -> Bool
isNatLiteral literal = case literal of
  TyLitNat {} -> True
  _ -> False

isSymbolLiteral :: TyLit -> Bool
isSymbolLiteral literal = case literal of
  TyLitSymbol {} -> True
  _ -> False

isCharLiteral :: TyLit -> Bool
isCharLiteral literal = case literal of
  TyLitChar {} -> True
  _ -> False

-- | True for the class @HasField@ of the wiring.
--
-- A core class outside the primitive package has no known package
-- identity, so its module, name, namespace, and arity identify it. This is
-- the same rule that the deriving wiring uses for such a class. A user
-- class with the name @HasField@ in a different module is not this class.
isHasFieldClass :: TcWiring -> TyCon -> Bool
isHasFieldClass wiring tyCon =
  (tyConModuleName tyCon, tyConName tyCon) == tcWiringHasFieldClass wiring
    && tyConNamespace tyCon == ResolutionNamespaceType
    && tyConArity tyCon == 3

-- | True for the class @Unsatisfiable@ of the wiring. See 'isHasFieldClass'
-- for the rule that identifies it.
isUnsatisfiableClass :: TcWiring -> TyCon -> Bool
isUnsatisfiableClass wiring tyCon =
  (tyConModuleName tyCon, tyConName tyCon) == tcWiringUnsatisfiableClass wiring
    && tyConNamespace tyCon == ResolutionNamespaceType
    && tyConArity tyCon == 1

-- | Solve @HasField x r a@ for a field of a record type, as GHC does.
--
-- The label @x@ must be a symbol literal, and @r@ must be a data type with
-- a field of that label. The field type must not mention an existential
-- variable or a @forall@, and the constructors must not have a context.
-- The selector of the field must be in scope at the use site. The resolver
-- gives the terms that the module can see, and the solver reads them.
-- The dictionary selects the field, and @a@ becomes the field type.
solveHasField :: Ct -> TyCon -> [TcType] -> TcM Bool
solveHasField ct className args =
  case reverse args of
    fieldTy : recordTy : TcTyLit (TyLitSymbol label) : _ -> do
      recordTy' <- zonkType recordTy
      field <-
        case collectTypeApplications recordTy' of
          (TcTyCon recordTyCon _, _) -> do
            ordinary <- (>>= recordField label recordTy') <$> lookupDataType recordTyCon
            case ordinary of
              Just _ -> pure ordinary
              Nothing -> do
                -- An application of a data family is a record type when
                -- one instance of the family matches it. The constructors
                -- of that instance give the field.
                kinds <- getKinds
                instances <- getDataFamilyInstances
                let fields =
                      [ field
                      | info <- instances,
                        TcTyCon familyTyCon _ <- [dfiiFamilyType info],
                        familyTyCon == recordTyCon,
                        Just field <- [recordField label recordTy' (DataTypeInfo (dfiiFamilyName info) (dfiiRepresentationTyCon info) (dfiiTyVars info) (typeKind kinds) DataTyCon (dfiiConstructors info) [] Nothing False)]
                      ]
                pure $ case fields of
                  [field] -> Just field
                  _ -> Nothing
          _ -> pure Nothing
      visible <- case field of
        Just (_, _, selectors) -> or <$> mapM isTermVisible selectors
        Nothing -> pure False
      case field of
        Just (fieldType, constructors, _)
          | visible -> do
              deferred <- unifyDeferring (ctLoc ct) (ctOrigin ct) fieldTy fieldType
              if null deferred
                then do
                  bindEvidence (ctEvVar ct) (EvHasField className args recordTy' fieldType label constructors)
                  pure True
                else pure False
        _ -> pure False
    _ -> pure False

-- | The type of a record field at a record type, the data constructors
-- that have the field, and the possible global keys of the field selector.
--
-- The selector has the name of the label. When DuplicateRecordFields
-- gives the label to more than one declaration of the module, the resolver
-- gives the selector the name from 'fieldSelectorName' and the first
-- constructor of the declaration. With NoFieldSelectors, the name comes from
-- 'fieldOnlyName'. Only one of the keys can exist.
recordField :: Text -> TcType -> DataTypeInfo -> Maybe (TcType, [(Text, Text, Text)], [Entity])
recordField label recordTy dataType = do
  let candidates =
        [ (constructor, field)
        | constructor <- dtiConstructors dataType,
          field <- dciFields constructor,
          dcfiLabel field == Just label
        ]
  (constructor, field) <- listToMaybe candidates
  guard (all (\(candidate, _) -> null (dciExTyVars candidate) && null (dciTheta candidate)) candidates)
  substitution <- matchTypes [dciResTy constructor] [recordTy]
  let fieldType = applySubst substitution (dcfiType field)
  guard (not (isForAll fieldType))
  pure
    ( fieldType,
      [ (packageIdText package, moduleName', dciName candidate)
      | (candidate, _) <- candidates,
        let (package, moduleName') = dciOrigin candidate
      ],
      let (package, moduleName') = dciOrigin constructor
       in [ GlobalTerm package moduleName' name
          | name <- label : concat [[fieldSelectorName label (dciName first), fieldOnlyName label (dciName first)] | first <- take 1 (dtiConstructors dataType)]
          ]
    )
  where
    isForAll ty =
      case ty of
        TcForAllTy {} -> True
        TcQualTy {} -> True
        _ -> False

reportUnsolvedDict :: Ct -> TcM ()
reportUnsolvedDict ct = do
  predicate <- zonkPred (ctPred ct)
  wiring <- getWiring
  overflowed <- reductionOverflowed predicate
  limited <- injectivityFuelUsed (concatMap predMetas [ctPred ct, predicate])
  case predicate of
    _
      | overflowed ->
          emitError
            (ctLoc ct)
            ( OtherError
                ( "Reduction stack overflow; size = "
                    <> show reductionDepthLimit
                    <> " when simplifying the constraint "
                    <> renderPred predicate
                )
            )
    EqPred {}
      | limited -> emitError (ctLoc ct) (InjectivityLimit injectivityFuel predicate)
    IParamPred name payload
      | Just origin <- callStackOrigin name payload ->
          implicitParamEvidence ct name payload (EvCallStackEmpty origin) >>= bindEvidence (ctEvVar ct)
    IParamPred _ payload
      | Just origin <- exceptionContextOrigin payload ->
          bindEvidence (ctEvVar ct) (EvExceptionContextEmpty origin)
    -- A custom type error is not an unsolved constraint but a message the
    -- library author wrote. It stands where a constraint would, so it
    -- arrives here; what it says is the diagnostic.
    IrredPred constraint
      | Just message <- customTypeErrorMessage wiring constraint ->
          emitError (ctLoc ct) (OtherError message)
    _ -> emitError (ctLoc ct) (UnsolvedWanted predicate (ctOrigin ct))

-- | The rendered message of a @TypeError@ application, if the constraint
-- is one.
customTypeErrorMessage :: TcWiring -> TcType -> Maybe String
customTypeErrorMessage wiring constraint =
  case constraint of
    -- @TypeError@ is polymorphic in its result kind, so an application
    -- carries that kind before the message and the message is last.
    TcTyCon tyCon arguments
      | (tyConModuleName tyCon, tyConName tyCon) == tcWiringTypeErrorFamily wiring,
        message : _ <- reverse arguments ->
          Just (renderErrorMessage wiring message)
    _ -> Nothing

-- | An @ErrorMessage@ as the text it spells. A part that is not one of the
-- four constructors is shown as the type it is, which is what GHC does
-- with a message it cannot reduce any further.
renderErrorMessage :: TcWiring -> TcType -> String
renderErrorMessage wiring = go
  where
    (textCon, showTypeCon, appendCon, aboveCon) = tcWiringErrorMessageCons wiring
    go message =
      case message of
        TcTyCon tyCon [TcTyLit (TyLitSymbol literal)]
          | tyConName tyCon == textCon -> T.unpack literal
        TcTyCon tyCon arguments
          | tyConName tyCon == showTypeCon,
            [shown] <- arguments ->
              renderTcType shown
          -- The constructor is poly-kinded, so the kind comes first.
          | tyConName tyCon == showTypeCon,
            [_, shown] <- arguments ->
              renderTcType shown
          | tyConName tyCon == appendCon,
            [left, right] <- lastTwo arguments ->
              go left <> go right
          | tyConName tyCon == aboveCon,
            [left, right] <- lastTwo arguments ->
              go left <> "\n" <> go right
        _ -> renderTcType message
    lastTwo arguments = drop (length arguments - 2) arguments

matchQuantifiedPredicate :: [TyVarId] -> Pred -> Pred -> Maybe (Map Unique TcType)
matchQuantifiedPredicate variables patternPredicate targetPredicate =
  case (patternPredicate, targetPredicate) of
    (ClassPred patternClass patternArguments, ClassPred targetClass targetArguments)
      | patternClass == targetClass,
        length patternArguments == length targetArguments ->
          foldM matchOneQuantified Map.empty (zip patternArguments targetArguments)
    (IrredPred patternType, IrredPred targetType) ->
      matchOneQuantified Map.empty (patternType, targetType)
    (EqPred patternLeft patternRight, EqPred targetLeft targetRight) ->
      foldM matchOneQuantified Map.empty [(patternLeft, targetLeft), (patternRight, targetRight)]
    _ -> Nothing
  where
    quantified = map tvUnique variables
    matchOneQuantified = matchTypeQuantified quantified

matchTypeQuantified :: [Unique] -> Map Unique TcType -> (TcType, TcType) -> Maybe (Map Unique TcType)
matchTypeQuantified quantified substitution (TcTyVar variable, target)
  | tvUnique variable `elem` quantified =
      case Map.lookup (tvUnique variable) substitution of
        Nothing -> Just (Map.insert (tvUnique variable) target substitution)
        Just existing
          | existing == target -> Just substitution
          | otherwise -> Nothing
matchTypeQuantified quantified substitution (patternType@(TcTyConApp tyCon kindArguments arguments), targetType@(TcTyConApp targetTyCon targetKindArguments targetArguments))
  | not (isKindedTyCon patternType || isKindedTyCon targetType),
    tyCon == targetTyCon,
    length arguments == length targetArguments =
      foldM (matchTypeQuantified quantified) substitution (pairedKindArguments kindArguments targetKindArguments <> zip arguments targetArguments)
matchTypeQuantified quantified substitution (TcFunTy argument result, TcFunTy targetArgument targetResult) =
  matchTypeQuantified quantified substitution (argument, targetArgument)
    >>= \substitution' -> matchTypeQuantified quantified substitution' (result, targetResult)
matchTypeQuantified quantified substitution (TcAppTy function argument, TcAppTy targetFunction targetArgument) =
  matchTypeQuantified quantified substitution (function, targetFunction)
    >>= \substitution' -> matchTypeQuantified quantified substitution' (argument, targetArgument)
-- An application of a variable matches a constructor application: @sing
-- z@ matches @Sing \@k a@ with @sing := Sing \@k@ and @z := a@, as in
-- the superclass @forall sing. sing ~ Sing => Show (sing z)@ of
-- @ShowSing'@ in @singletons@.
matchTypeQuantified quantified substitution (TcAppTy function argument, TcTyConApp targetTyCon targetKindArguments targetArguments@(_ : _)) =
  let remaining = init targetArguments
      targetFunction
        | null remaining = kindedTyCon targetTyCon targetKindArguments
        | otherwise = TcTyConApp targetTyCon targetKindArguments remaining
   in matchTypeQuantified quantified substitution (function, targetFunction)
        >>= \substitution' -> matchTypeQuantified quantified substitution' (argument, last targetArguments)
matchTypeQuantified _ substitution (patternType, targetType)
  | patternType == targetType = Just substitution
  | otherwise = Nothing

-- | Split a @Typeable@ wanted for a type constructor application into one
-- @Typeable@ wanted for each kind argument and each type argument. The
-- representation of the application is built from the representations of
-- the parts, so the evidence of the wanted refers to the new wanteds.
--
-- A branch of a GADT match uses this for a wanted that it cannot solve as a
-- whole. In @Typeable (T t0 a)@, the given of the branch can solve
-- @Typeable a@ for the existential @a@, but @Typeable t0@ must wait until
-- the enclosing scope solves the meta variable @t0@.
splitTypeable :: Ct -> TcM (Maybe [Ct])
splitTypeable ct = do
  wiring <- getWiring
  case ctPred ct of
    ClassPred className [ty]
      | isTypeableClass wiring className -> do
          zonked <- zonkType ty
          case typeableArguments zonked of
            Just arguments@(_ : _) -> do
              (constructor, kindArguments) <- typeableConstructor zonked
              kindWanteds <- mapM part kindArguments
              argumentWanteds <- mapM part arguments
              classOrigin <- maybe Nothing ciOrigin <$> lookupClass className
              bindEvidence
                (ctEvVar ct)
                ( EvTypeable
                    classOrigin
                    zonked
                    constructor
                    (zip kindArguments (map (EvVarTerm . ctEvVar) kindWanteds))
                    (map (EvVarTerm . ctEvVar) argumentWanteds)
                )
              pure (Just (kindWanteds <> argumentWanteds))
            _ -> pure Nothing
      where
        part argument = do
          evidence <- freshEvVar
          pure ct {ctPred = ClassPred className [argument], ctEvVar = evidence}
    _ -> pure Nothing

-- | Give each kind meta of a wanted that the instance head match left
-- open the kind of the head at the same place (see 'openHeadKinds').
-- Two places can require different kinds of one meta, as the wanted @C
-- ('Nothing \@m) ('Nothing \@m)@ and the head @C ('Nothing \@Type)
-- ('Nothing \@Bool)@. Then the instance does not match, the result is
-- 'False', and no meta gets a kind.
settleOpenHeadKinds :: Map Unique TcType -> [TcType] -> [TcType] -> TcM Bool
settleOpenHeadKinds subst heads args = do
  obligations <-
    mapM
      (\(unique, kind) -> (,) <$> zonkKind (TcMetaTv unique) <*> zonkKind kind)
      (openHeadKinds (map (applySubst subst) heads) args)
  case foldM settle Map.empty obligations of
    Nothing -> pure False
    Just bindings -> do
      mapM_ (uncurry bindKindMeta) (Map.toList bindings)
      pure True
  where
    settle bindings (current, kind) =
      case current of
        TcMetaTv open -> case Map.lookup open bindings of
          Just bound | bound /= kind -> Nothing
          _ -> Just (Map.insert open kind bindings)
        _
          | current == kind -> Just bindings
          | otherwise -> Nothing

-- | Reduce a class wanted through its single matching instance. The
-- wanted gets the dictionary of the instance, and the context of the
-- instance becomes new wanteds.
--
-- The solver only uses an instance when it can solve all the context.
-- A higher-rank argument cannot keep a wanted that mentions a skolem of
-- its polytype. In @D get@ with @data D s = D (forall g. Fn g => P g s)@
-- and @instance Ord s => IP (P g s)@, the wanted @IP (P g s0)@ waits on
-- @Ord s0@. As in GHC, the single instance then reduces the wanted, and
-- only @Ord s0@ leaves the argument.
reduceByInstance :: Ct -> TcM (Maybe [Ct])
reduceByInstance ct = do
  predicate <- zonkPred (ctPred ct)
  case predicate of
    ClassPred className args -> do
      instances <- getClassInstancesForArguments className args
      case mostSpecificInstances args instances of
        [instanceInfo] -> do
          matched <- case matchInstanceHead (iiHead instanceInfo) args of
            Nothing -> pure Nothing
            Just substitution -> matchInstanceKinds (iiTyVars instanceInfo) substitution
          case matched of
            Just subst
              | all (\tyVar -> Map.member (tvUnique tyVar) subst) (iiTyVars instanceInfo),
                all isClassPred (iiContext instanceInfo) -> do
                  settled <- settleOpenHeadKinds subst (iiHead instanceInfo) args
                  if not settled
                    then pure Nothing
                    else do
                      let context = map (applySubstPred subst) (iiContext instanceInfo)
                          typeArgs = map (applySubst subst . TcTyVar) (iiTyVars instanceInfo)
                      wanteds <- mapM part context
                      bindEvidence
                        (ctEvVar ct)
                        (EvDict (iiDictOrigin instanceInfo) (iiDictName instanceInfo) typeArgs (map (EvVarTerm . ctEvVar) wanteds))
                      pure (Just wanteds)
            _ -> pure Nothing
        _ -> pure Nothing
    _ -> pure Nothing
  where
    part contextPredicate = do
      evidence <- freshEvVar
      pure ct {ctPred = contextPredicate, ctEvVar = evidence}
    isClassPred ClassPred {} = True
    isClassPred _ = False

-- | The arguments of a @Typeable@ wanted for a type constructor
-- application, each with the kind arguments that its position fixes.
--
-- A saturated application keeps no kind argument, because its visible
-- arguments usually fix the kinds. A kind that only the result kind
-- mentions is not fixed by them: in @Dir (Tok "baseDir")@ with
-- @data family Tok (arg :: Symbol) :: k@, only the position under @Dir@
-- gives @k = Type@. The @Typeable@ wanted of the argument alone cannot find
-- that kind, so the argument becomes an application of the constructor with
-- its kind arguments.
kindedTypeableArguments :: TcType -> [TcType] -> TcM [TcType]
kindedTypeableArguments ty arguments =
  case ty of
    TcTyCon constructor _ -> do
      info <- lookupTyConByIdentity constructor >>= maybe (abortTc "Typeable constructor has no checked kind") pure
      instantiated <- instantiateWithArgs (tciKindScheme info)
      formals <- argumentKinds (instType instantiated) arguments
      zipWithM kindedTypeableArgument (map Just formals <> repeat Nothing) arguments
    -- Both sides of a function type have a runtime kind. The result-only
    -- kind of @Tok "depsRes"@ in @Tok "depsRes" -> IO ()@ is 'Type'.
    TcFunTy {} -> do
      kinds <- getKinds
      mapM (kindedTypeableArgument (Just (typeKind kinds))) arguments
    _ -> pure arguments
  where
    argumentKinds _ [] = pure []
    argumentKinds kind (argument : rest) = do
      kind' <- zonkKind kind
      case kind' of
        TcFunTy formal result -> do
          actual <- tcTypeKind argument
          unifyKinds formal actual
          formal' <- zonkKind formal
          (formal' :) <$> argumentKinds result rest
        _ -> pure []

-- | An argument of a @Typeable@ wanted, with the kind arguments that the
-- kind of its position fixes. See 'kindedTypeableArguments'.
kindedTypeableArgument :: Maybe TcType -> TcType -> TcM TcType
kindedTypeableArgument = withKindArguments
  where
    withKindArguments (Just formal) argument@(TcTyCon constructor constructorArguments@(_ : _))
      | not (kindMentionsMeta formal) = do
          info <- lookupTyConByIdentity constructor >>= maybe (abortTc "Typeable constructor has no checked kind") pure
          instantiated <- instantiateWithArgs (tciKindScheme info)
          result <- foldM applyKind (instType instantiated) constructorArguments
          open <- any kindMentionsMeta <$> mapM zonkKind (instTypeArgs instantiated)
          if open
            then do
              unifyKinds formal result
              kindArguments <- mapM zonkKind (instTypeArgs instantiated)
              pure
                ( if any kindMentionsMeta kindArguments
                    then argument
                    else foldl TcAppTy (TcKindedTyCon constructor kindArguments) constructorArguments
                )
            else pure argument
    withKindArguments _ argument = pure argument
    applyKind kind argument = do
      kind' <- zonkKind kind
      case kind' of
        TcFunTy formal result -> do
          actual <- tcTypeKind argument
          unifyKinds formal actual
          pure result
        _ -> abortTc "Typeable constructor has an invalid application"

-- | Resolve the kind arguments before FC constructs a runtime representation.
typeableConstructor :: TcType -> TcM (TypeableTyCon, [TcType])
typeableConstructor ty = do
  kinds <- getKinds
  case ty of
    -- The application keeps the kind arguments of its use.
    TcTyConApp constructor kindArguments@(_ : _) _ -> do
      zonked <- mapM zonkKind kindArguments
      metadata <- typeableTyConMetadata constructor
      pure (metadata, zonked)
    TcTyCon constructor arguments -> do
      info <- lookupTyConByIdentity constructor >>= maybe (abortTc "Typeable constructor has no checked kind") pure
      instantiated <- instantiateWithArgs (tciKindScheme info)
      foldM_ applyArgument (instType instantiated) arguments
      kindArguments <- mapM zonkKind (instTypeArgs instantiated)
      metadata <- typeableTyConMetadata constructor
      pure (metadata, kindArguments)
    -- A poly-kinded constructor carries the kind arguments of its use.
    TcKindedTyCon constructor kindArguments -> do
      zonked <- mapM zonkKind kindArguments
      metadata <- typeableTyConMetadata constructor
      pure (metadata, zonked)
    TcAppTy function _ -> typeableConstructor function
    TcFunTy {} -> arrowConstructor kinds
    TcArrowTy -> arrowConstructor kinds
    _ -> abortTc "Typeable evidence has no constructor"
  where
    arrowConstructor kinds' = do
      let lifted = TypeableKindType (liftedRep kinds')
          liftedKind = typeKind kinds'
      constructor <- wiredTyCon tcWiringArrowTyCon (TcFunTy liftedKind (TcFunTy liftedKind liftedKind))
      pure (TypeableTyCon constructor 0 (TypeableKindFun lifted (TypeableKindFun lifted lifted)), [])
    applyArgument kind argument = do
      kind' <- zonkKind kind
      case kind' of
        TcFunTy formal result -> do
          actual <- tcTypeKind argument
          unifyKinds formal actual
          pure result
        _ -> abortTc "Typeable constructor has an invalid application"

typeableTyConMetadata :: TyCon -> TcM TypeableTyCon
typeableTyConMetadata constructor = do
  info <- lookupTyConByIdentity constructor >>= maybe (abortTc "Typeable kind constructor has no checked kind") pure
  let ForAll variables _ body = tciKindScheme info
  TypeableTyCon constructor (length variables) <$> typeableKindMetadata variables body

typeableKindMetadata :: [TyVarId] -> TcType -> TcM TypeableKind
typeableKindMetadata variables kind =
  case kind of
    KTYPE representation -> pure (TypeableKindType representation)
    TcTyVar variable ->
      maybe (abortTc "Typeable kind has an unbound variable") (pure . TypeableKindVar) (elemIndex variable variables)
    TcFunTy argument result -> TypeableKindFun <$> recur argument <*> recur result
    TcTyCon _ arguments -> do
      (constructor, kindArguments) <- typeableConstructor kind
      TypeableKindCon constructor <$> mapM recur (kindArguments <> arguments)
    TcAppTy function argument -> TypeableKindApp <$> recur function <*> recur argument
    TcTyLit literal -> pure (TypeableKindLit literal)
    _ -> abortTc "Typeable kind has no runtime representation"
  where
    recur = typeableKindMetadata variables

-- | Zonk a given, and reclassify an irreducible one whose head is now a
-- class. A given @q b@ from a rank-2 argument @forall b. q b => f b@ is
-- irreducible when the class variable @q@ is a meta variable; once @q@ is
-- @Eq@, the given has to compare equal to the wanted @Eq b@.
zonkGivenPred :: Pred -> TcM Pred
zonkGivenPred = zonkPred >=> reclassifyIrreduciblePred >=> zonkImplicitParamPred
