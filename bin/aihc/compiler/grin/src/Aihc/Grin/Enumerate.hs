{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | Eval and apply as GRIN code, as in the original GRIN papers.
--
-- The program is whole, so all its thunks and closures are known. An
-- evaluation calls a function that has one alternative for each thunk that
-- the evaluated value can be, and each alternative calls the entry of its
-- thunk. An application calls a function that has one alternative for each
-- closure that the applied value can be. An alternative calls the function
-- of the closure, makes a larger closure, or calls the function and applies
-- the result to the other arguments. The points-to analysis gives the sets.
--
-- Thus no call of a thunk or of a closure is indirect. Only the return to a
-- continuation frame is.
--
-- The default alternative of an evaluation returns the value of an
-- evaluated thunk or of an indirection. It gives a claimed thunk to the
-- runtime. The default alternative of an application gives the object to the
-- runtime: a partial constructor, or an object that the analysis did not
-- find. An application that cannot get such an object has no default
-- alternative. The runtime calls the functions of
-- 'Aihc.Grin.Cps.Enumeration', which have an alternative for each thunk and
-- for each closure of the program.
module Aihc.Grin.Enumerate
  ( enumerateEvalApply,
  )
where

import Aihc.Grin.Analysis (isSaturatedConstructor, maximumProgramVarUnique)
import Aihc.Grin.Cps (EvalDispatch (..), slotClass)
import Aihc.Grin.PointsTo (PointsTo, PointsToSet, PossibleTags (..), escapedTags, resultSet, setTags, singleEntryFunctions, valueSet)
import Aihc.Grin.Syntax
import Control.Monad (forM_)
import Control.Monad.Trans.State.Strict (State, gets, modify', runState)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | The closures that an application can get: the closures with the given
-- tags, or all closures of the program.
data Closures
  = SomeClosures !(Set GrinNodeTag)
  | AllClosures
  deriving (Eq, Ord)

-- | The closures of one application: the closures that the analysis found,
-- and the large set that many applications share. The flag tells if the
-- application can also get a different object, such as a partial constructor.
data SiteClosures = SiteClosures !Bool !(Set GrinNodeTag) !Closures

-- | The objects of a value: a set of the analysis, or tags that are known
-- without the analysis.
data SiteObjects
  = KnownSet !PointsToSet
  | OtherObjects !(Maybe PossibleTags)

-- | An application function: its closures, the layout of its argument groups,
-- and its result. The flag tells if the function can also get a different
-- object. The function for the large sets of a layout has no closures in its
-- key.
data ApplyKey = ApplyKey !(Maybe (Bool, Set GrinNodeTag)) ![[GrinRep]] !ApplyResult
  deriving (Eq, Ord)

-- | An application function. The function for the large sets of a layout
-- gets an alternative for a closure when the first application needs it.
data ApplyFunction = ApplyFunction
  { applyName :: !FunctionName,
    applyFunctionVar :: !GrinVar,
    applyBinder :: !GrinVar,
    applyGroups :: ![[GrinVar]],
    -- | The closures that have an alternative, or for which the enumeration
    -- makes one now.
    applyMembers :: !(Set GrinNodeTag),
    applyAlternatives :: !(Map GrinNodeTag GrinAlt)
  }

-- | 'GrinResultRep' has no order, so its text is the key.
data ApplyResult = ApplyResult !String !GrinResultRep

instance Eq ApplyResult where
  ApplyResult left _ == ApplyResult right _ = left == right

instance Ord ApplyResult where
  compare (ApplyResult left _) (ApplyResult right _) = compare left right

data EnumerateState = EnumerateState
  { enumerateNames :: !FunctionNames,
    enumerateUnique :: !Int,
    enumerateEvals :: !(Map (Set FunctionName) FunctionName),
    enumerateApplies :: !(Map ApplyKey ApplyFunction),
    -- | The closures that agree with a layout: all closures of the program,
    -- or the closures that escaped.
    enumerateFitting :: !(Map (Bool, [[GrinRep]], String) (Set GrinNodeTag)),
    -- | The function of each evaluation of a set of the analysis. Many
    -- sites have the same set, and a set can have thousands of tags.
    enumerateSetEvals :: !(Map PointsToSet FunctionName),
    -- | The function of each application of a set of the analysis, if a
    -- closure of the set agrees with the layout.
    enumerateSetApplies :: !(Map (PointsToSet, [[GrinRep]], ApplyResult) (Maybe FunctionName)),
    -- | The function for the large sets of a layout that has the closures of
    -- a set of the analysis.
    enumerateSetOvers :: !(Map (PointsToSet, [[GrinRep]], ApplyResult) FunctionName),
    -- | The functions that apply a closure to its groups and the result to
    -- the other groups, by the number of the first groups.
    enumerateOvers :: !(Map (Int, [[GrinRep]], ApplyResult) GrinFunction)
  }

type EnumerateM = State EnumerateState

-- | The most alternatives of a function for one set of thunks or closures.
-- A larger set of thunks uses the function for all thunks. All larger sets
-- of closures with one layout share a function that has the closures of
-- these sets. Such a function selects its alternative with a branch table,
-- so its size does not change its time, and one copy keeps the code small.
enumerateSetLimit :: Int
enumerateSetLimit = 12

-- | A set with more thunks uses the direct entry in the header, which is the
-- same code for each set.
thunkSetLimit :: Int
thunkSetLimit = 4

-- | Make each evaluation and each application of a program call a function
-- that selects the entry by the tag of the object. The set has the entries
-- of all thunks. The analysis is the analysis of this program. Without an
-- analysis, each site can get each object.
enumerateEvalApply :: Maybe PointsTo -> Set FunctionName -> GrinProgram -> (GrinProgram, EvalDispatch)
enumerateEvalApply analysis thunks program =
  ( program {grinFunctions = functions <> List.sortOn grinFunctionName ([applyDefinition key function | (key, function) <- Map.toList (enumerateApplies final)] <> Map.elems (enumerateOvers final))},
    EvalDispatch
      { dispatchThunks = thunks,
        dispatchSingleEntry = maybe Set.empty (Set.intersection thunks . singleEntryFunctions) analysis,
        dispatchEvals = Map.fromList [(name, members) | (members, name) <- Map.toList (enumerateEvals final), name /= allThunks],
        dispatchAll = allThunks
      }
  )
  where
    names = functionNamesFrom (Set.fromList (map grinFunctionName (grinFunctions program) <> map grinExternName (grinExternFunctions program)))
    (allThunks, names') = claimFunctionName "$eval_all" names
    (functions, final) =
      runState
        (mapM enumerateFunction (grinFunctions program))
        (EnumerateState names' (1 + maximumProgramVarUnique program) (Map.singleton thunks allThunks) Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty)
    signatures =
      Map.fromList
        ( [(grinFunctionName function, (map grinVarRuntimeRep (grinFunctionParameters function), grinFunctionResultRep function)) | function <- grinFunctions program]
            <> [(grinExternName extern, (grinExternParameters extern, grinExternResultRep extern)) | extern <- grinExternFunctions program]
        )
    globalNodes = Map.fromList [(grinGlobalName global, grinGlobalNode global) | global <- grinGlobals program]
    -- Each closure of the program, and each closure that an application
    -- can make from it.
    allClosures =
      foldMap closureStages (Set.fromList [tag | GrinNode tag _ <- Map.elems globalNodes <> concatMap (grinExprNodes . grinFunctionBody) (grinFunctions program)])
    escaped = foldMap escapedTags analysis
    escapedClosures = foldMap closureStages escaped

    enumerateFunction function = do
      body <- enumerate (grinFunctionName function) (grinFunctionBody function)
      pure function {grinFunctionBody = body}

    enumerate function expression =
      case expression of
        GrinBind vars value body -> GrinBind vars <$> enumerate function value <*> enumerate function body
        GrinStoreRec bindings body -> GrinStoreRec bindings <$> enumerate function body
        GrinCase scrutinee binder alternatives ->
          GrinCase scrutinee binder <$> mapM (\alternative -> (\rhs -> alternative {grinAltRhs = rhs}) <$> enumerate function (grinAltRhs alternative)) alternatives
        GrinEval _ runtimeRep value -> do
          entry <- siteEval (siteObjects function value)
          pure (GrinEval (EvalEnter entry) runtimeRep value)
        GrinApply resultRep value groups ->
          applyCall (siteObjects function value) resultRep value groups
        _ -> pure expression

    -- The objects of a value, if the analysis has them.
    siteObjects function value =
      case value of
        GrinVarValue var
          | Just set <- analysis >>= \result -> valueSet result function var -> KnownSet set
          | otherwise -> OtherObjects (globalTags (grinVarName var))
        GrinGlobalValue name -> OtherObjects (globalTags name)
        GrinLitValue {} -> OtherObjects Nothing
    objectTags objects =
      case objects of
        KnownSet set -> (`setTags` set) <$> analysis
        OtherObjects tags -> tags
    globalTags name = (\node -> PossibleTags (Set.singleton (grinNodeTag node)) False) <$> Map.lookup name globalNodes

    siteThunks known =
      case known of
        Nothing -> thunks
        Just (PossibleTags tags unknown)
          | unknown, Set.size escapedThunks > thunkSetLimit -> thunks
          | otherwise -> thunkTags tags <> if unknown then escapedThunks else Set.empty
    thunkTags tags = Set.intersection thunks (Set.fromList [name | GrinThunk name <- Set.toList tags])
    escapedThunks = thunkTags escaped

    siteClosures known =
      case known of
        Nothing -> SiteClosures True Set.empty AllClosures
        Just (PossibleTags tags unknown) ->
          SiteClosures (unknown || not (all (\tag -> isFunctionClosure tag || isSaturatedConstructor tag) tags)) (Set.filter isFunctionClosure tags) (SomeClosures (if unknown then escapedClosures else Set.empty))

    siteEval objects =
      case objects of
        OtherObjects tags -> evalFunction (siteThunks tags)
        KnownSet set -> do
          known <- gets (Map.lookup set . enumerateSetEvals)
          case known of
            Just name -> pure name
            Nothing -> do
              name <- evalFunction (siteThunks (objectTags objects))
              modify' (\state -> state {enumerateSetEvals = Map.insert set name (enumerateSetEvals state)})
              pure name

    evalFunction members
      | Set.size members > thunkSetLimit = pure allThunks
      | otherwise = do
          known <- gets (Map.lookup members . enumerateEvals)
          case known of
            Just name -> pure name
            Nothing -> do
              name <- freshName "$eval"
              modify' (\state -> state {enumerateEvals = Map.insert members name (enumerateEvals state)})
              pure name

    applyCall objects resultRep value groups = do
      selected <- case objects of
        OtherObjects tags -> selectFunction (siteClosures tags)
        KnownSet set -> do
          let key = (set, shape, ApplyResult (show resultRep) resultRep)
          known <- gets (Map.lookup key . enumerateSetApplies)
          case known of
            Just name -> pure name
            Nothing -> do
              name <- selectFunction (siteClosures (objectTags objects))
              modify' (\state -> state {enumerateSetApplies = Map.insert key name (enumerateSetApplies state)})
              pure name
      pure $ case selected of
        Nothing -> GrinApply resultRep value groups
        Just name -> GrinCall resultRep name (value : concat groups)
      where
        shape = map (map grinValueRuntimeRep) groups
        selectFunction = applySelection resultRep shape

    -- The function that applies one of the closures, if one of them agrees
    -- with the layout.
    applySelection resultRep shape (SiteClosures open known shared) = do
      sharedFitting <- fittingClosures shared
      -- A closure without an alternative goes to the default alternative.
      let (fits, others) = Set.partition (isJust . applicationOf resultRep shape) known
          fitting = fits <> sharedFitting
      if Set.null fitting
        then pure Nothing
        else Just <$> applyFunction (if Set.size fitting > enumerateSetLimit then Nothing else Just (open || not (Set.null others))) fitting resultRep shape
      where
        -- Many sites have the same large set, thus the state keeps the part
        -- of the set that agrees with a layout.
        fittingClosures closures
          | closures == SomeClosures Set.empty = pure Set.empty
          | otherwise = do
              let key = (closures == AllClosures, shape, show resultRep)
              cached <- gets (Map.lookup key . enumerateFitting)
              case cached of
                Just fitting -> pure fitting
                Nothing -> do
                  let fitting = Set.filter (isJust . applicationOf resultRep shape) (membersOf closures)
                  modify' (\state -> state {enumerateFitting = Map.insert key fitting (enumerateFitting state)})
                  pure fitting

    -- A function for the large sets has no flag.
    applyFunction small fitting resultRep shape = do
      let shared = isNothing small
          key = ApplyKey ((,fitting) <$> small) shape (ApplyResult (show resultRep) resultRep)
      known <- gets (Map.lookup key . enumerateApplies)
      function <- case known of
        Just function -> pure function
        Nothing ->
          ApplyFunction
            <$> freshName "$apply"
            <*> freshVar "$function" liftedGrinRep
            <*> freshVar "$function" liftedGrinRep
            <*> mapM (mapM (freshVar "$argument")) shape
            <*> pure Set.empty
            <*> pure Map.empty
      -- An alternative can apply its result with this function, so the
      -- state has the closures before their alternatives.
      let added = fitting `Set.difference` applyMembers function
      modify' (\state -> state {enumerateApplies = Map.insert key function {applyMembers = applyMembers function <> added} (enumerateApplies state)})
      forM_ (Set.toAscList added) $ \tag -> do
        alternative <- closureAlternative shared resultRep (applyFunctionVar function) (applyGroups function) tag
        forM_ alternative $ \made ->
          modify' (\state -> state {enumerateApplies = Map.adjust (\current -> current {applyAlternatives = Map.insert tag made (applyAlternatives current)}) key (enumerateApplies state)})
      pure (applyName function)

    applyDefinition (ApplyKey members _ (ApplyResult _ resultRep)) function =
      GrinFunction
        { grinFunctionName = applyName function,
          grinFunctionParameters = applyFunctionVar function : concat (applyGroups function),
          grinFunctionResultRep = resultRep,
          grinFunctionBody =
            GrinCase
              (GrinVarValue (applyFunctionVar function))
              (applyBinder function)
              (Map.elems (applyAlternatives function) <> [GrinAlt GrinDefaultAlt [] (GrinApply resultRep (GrinVarValue (applyFunctionVar function)) (map (map GrinVarValue) (applyGroups function))) | maybe True fst members])
        }

    membersOf closures =
      case closures of
        SomeClosures tags -> tags
        AllClosures -> allClosures

    closureAlternative shared resultRep function groups tag =
      case applicationOf resultRep (map (map grinVarRuntimeRep) groups) tag of
        Nothing -> pure Nothing
        Just (Application name stored use) -> do
          fields <- mapM (freshVar "$field") stored
          let values = map (map GrinVarValue) groups
              alternative = GrinAlt (GrinTagAlt tag) fields
              call rep taken = GrinCall rep name (map GrinVarValue fields <> concat taken)
          case use of
            ApplyExact -> pure (Just (alternative (call resultRep values)))
            -- The function for the large sets lets the runtime make the
            -- larger closures, because their number is large.
            ApplyPartial remaining
              | shared -> pure Nothing
              | otherwise -> pure (Just (alternative (GrinStore (GrinNode (GrinClosure name remaining) (map GrinVarValue fields <> concat values)))))
            ApplyOver count
              | shared -> do
                  over <- overFunction count resultRep (map (map grinVarRuntimeRep) groups) tag name
                  pure (Just (alternative (GrinCall resultRep over (map GrinVarValue (function : concat groups)))))
            ApplyOver count -> do
              let (taken, rest) = splitAt count values
              result <- freshVar "$applied" liftedGrinRep
              next <- applyCall (maybe (OtherObjects Nothing) KnownSet (analysis >>= \known -> resultSet known name)) resultRep (GrinVarValue result) rest
              pure (Just (alternative (GrinBind [result] (call liftedResultRep taken) next)))

    -- An application with too many groups needs a frame for the other
    -- groups. In a function for large sets, thousands of alternatives can
    -- need the same frame, so they share a function that makes it. That
    -- function uses only functions for large sets, and they get the closure
    -- and its results here.
    overFunction count resultRep shape tag callee = do
      let (taken, rest) = splitAt count shape
          key = (count, shape, ApplyResult (show resultRep) resultRep)
      first <- applyFunction Nothing (Set.singleton tag) liftedResultRep taken
      second <- resultFunction resultRep rest callee
      existing <- gets (Map.lookup key . enumerateOvers)
      case existing of
        Just over -> pure (grinFunctionName over)
        Nothing -> do
          name <- freshName "$apply_over"
          function <- freshVar "$function" liftedGrinRep
          result <- freshVar "$applied" liftedGrinRep
          groups <- mapM (mapM (freshVar "$argument")) shape
          let (firstGroups, otherGroups) = splitAt count (map (map GrinVarValue) groups)
              over =
                GrinFunction
                  { grinFunctionName = name,
                    grinFunctionParameters = function : concat groups,
                    grinFunctionResultRep = resultRep,
                    grinFunctionBody =
                      GrinBind
                        [result]
                        (GrinCall liftedResultRep first (GrinVarValue function : concat firstGroups))
                        (GrinCall resultRep second (GrinVarValue result : concat otherGroups))
                  }
          modify' (\state -> state {enumerateOvers = Map.insert key over (enumerateOvers state)})
          pure name

    -- The function for the large sets that applies the result of a function.
    -- Thousands of functions can return the same set.
    resultFunction resultRep shape callee =
      case analysis >>= (`resultSet` callee) of
        Nothing -> make Nothing
        Just set -> do
          let key = (set, shape, ApplyResult (show resultRep) resultRep)
          known <- gets (Map.lookup key . enumerateSetOvers)
          case known of
            Just name -> pure name
            Nothing -> do
              name <- make (objectTags (KnownSet set))
              modify' (\state -> state {enumerateSetOvers = Map.insert key name (enumerateSetOvers state)})
              pure name
      where
        make tags = do
          let SiteClosures _ known others = siteClosures tags
          applyFunction Nothing (Set.filter (isJust . applicationOf resultRep shape) (known <> membersOf others)) resultRep shape

    -- What an application does with a closure, if the layouts agree. Each
    -- other closure cannot get to the application.
    applicationOf resultRep shape tag =
      case tag of
        GrinClosure name layouts@(_ : _)
          | Just (parameters, calleeResult) <- Map.lookup name signatures,
            and (zipWith sameLayout shape layouts),
            let stored = take (length parameters - sum (map length layouts)) parameters,
            Just use <- applicationUse resultRep calleeResult (length shape) layouts ->
              Just (Application name stored use)
        _ -> Nothing
    applicationUse resultRep calleeResult count layouts =
      case compare count (length layouts) of
        EQ
          | sameResult resultRep calleeResult -> Just ApplyExact
        GT
          | sameResult liftedResultRep calleeResult -> Just (ApplyOver (length layouts))
        LT
          | sameResult resultRep liftedResultRep, resultRep /= ResultForwarded -> Just (ApplyPartial (drop count layouts))
        _ -> Nothing
    sameLayout left right = map slotClass left == map slotClass right
    -- A forwarded result can have each layout.
    sameResult left right =
      fromMaybe True (sameLayout <$> resultRepComponents left <*> resultRepComponents right)

-- | A call of the function of a closure: the function, the layout of the
-- fields of the closure, and what the application does.
data Application = Application !FunctionName ![GrinRep] !ApplicationUse

data ApplicationUse
  = -- | The application gives all arguments.
    ApplyExact
  | -- | The application gives too few arguments. The layouts are the groups
    -- that the result needs.
    ApplyPartial ![[GrinRep]]
  | -- | The function takes this number of groups, and its result gets the
    -- other groups.
    ApplyOver !Int

isFunctionClosure :: GrinNodeTag -> Bool
isFunctionClosure tag =
  case tag of
    GrinClosure _ (_ : _) -> True
    _ -> False

-- | A closure and the closures that applications with too few arguments make
-- from it.
closureStages :: GrinNodeTag -> Set GrinNodeTag
closureStages tag =
  case tag of
    GrinClosure name layouts -> Set.fromList [GrinClosure name (drop taken layouts) | taken <- [0 .. length layouts - 1]]
    _ -> Set.empty

freshName :: Text -> EnumerateM FunctionName
freshName base = do
  (name, names) <- gets (claimFunctionName base . enumerateNames)
  modify' (\state -> state {enumerateNames = names})
  pure name

freshVar :: Text -> GrinRep -> EnumerateM GrinVar
freshVar name runtimeRep = do
  unique <- gets enumerateUnique
  modify' (\state -> state {enumerateUnique = unique + 1})
  pure (GrinVar name unique runtimeRep)
