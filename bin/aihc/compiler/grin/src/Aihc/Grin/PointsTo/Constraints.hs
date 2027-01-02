-- | The constraints of a GRIN program for the points-to analysis.
--
-- Each variable, parameter, result, and node field is a set node. A copy is
-- an edge between two set nodes. An @eval@, an @apply@, a @case@, and a
-- @fetch@ are triggers on the set node of their operand.
--
-- The time of the solver depends on the number of set nodes. Thus the module
-- does not make a set node that is a copy of a different one, or that is
-- always empty:
--
-- * A variable with one input is the set node of that input.
-- * A field of a stored node is the set node of the stored value.
-- * All evaluations of a variable have one result. All reads of a field of a
--   variable have one result too.
-- * A value that is not a pointer, and a field that no code uses, have
--   'emptyNode'.
module Aihc.Grin.PointsTo.Constraints
  ( Constraints (..),
    generateConstraints,
    useCounts,
  )
where

import Aihc.Grin.PointsTo.Arrays
import Aihc.Grin.PointsTo.Graph
import Aihc.Grin.PointsTo.Requests (addTrigger)
import Aihc.Grin.PointsTo.Triggers (Trigger (..))
import Aihc.Grin.Syntax
import Aihc.Util.Occurrences qualified as Occurrences
import Control.Monad (forM, forM_, unless, when, zipWithM_)
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe)
import Data.Monoid (Sum (..))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Text (Text)
import Data.Vector (Vector)
import Data.Vector qualified as Vector

-- | What the analysis needs of the constraints after the solver ends.
data Constraints = Constraints
  { -- | The tag of each number.
    constraintTags :: !(Vector GrinNodeTag),
    -- | The set node of each variable of each function.
    constraintVariables :: !(MonoidMap FunctionName (Map GrinVar Int)),
    -- | The set nodes of the results of each function that can hold a pointer.
    constraintResults :: !(Map FunctionName [Int]),
    -- | The set node of the evaluation of the thunks of each function.
    constraintEvaluations :: !(Map FunctionName Int),
    -- | The locations of the globals and of the nullary constructors.
    constraintStatics :: ![Int],
    -- | The set nodes of the fields that the program can write.
    constraintCellFields :: ![Int]
  }

-- | Whether a value slot can hold a heap pointer, and of which kind.
data PointerKind
  = NotPointer
  | LiftedPointer
  | UnliftedPointer
  deriving (Eq)

pointerKind :: GrinRep -> PointerKind
pointerKind runtimeRep =
  case runtimeRep of
    BoxedRep Lifted -> LiftedPointer
    BoxedRep Unlifted -> UnliftedPointer
    _ -> NotPointer

-- | One value position: a variable, a parameter, or a result component.
data Slot = Slot
  { slotNode :: !Int,
    slotKind :: !PointerKind
  }

-- | Where the result of an expression goes. A function with a forwarded
-- result has no layout, so all of its components share one set node.
data Results
  = ResultSlots ![Slot]
  | ResultMerged !Int

data FunctionInfo = FunctionInfo
  { infoParameters :: ![Slot],
    infoResults :: !Results,
    infoNumber :: !Int
  }

-- | The unknown location that a slot of this kind can hold.
slotUnknown :: Slot -> Int
slotUnknown slot = if slotKind slot == UnliftedPointer then unknownValueLocation else unknownLocation

resultNodes :: Results -> ResultNodes
resultNodes results =
  case results of
    ResultSlots slots -> SeparateNodes [(slotNode slot, slotUnknown slot) | slot <- slots]
    ResultMerged node -> CommonNode node

-- | The nodes of the results that can hold a pointer.
pointerResultNodes :: Results -> [Int]
pointerResultNodes results =
  case results of
    ResultSlots slots -> [slotNode slot | slot <- slots, slotKind slot /= NotPointer]
    ResultMerged node -> [node]

-- | The tag of the one node of a @MutVar#@ location. Its one field holds
-- the values of the cell. No constructor has this name: a constructor name
-- does not start with a dollar sign.
cellTag :: GrinNodeTag
cellTag = GrinConstructor "$MutVar#" 0

-- | The tag of the one node of a weak object. Its fields hold the value, the
-- Haskell finalizer, and the foreign finalizers, in the order of the fields
-- of @aihcWeakRead#@. Nothing reads the key.
weakTag :: GrinNodeTag
weakTag = GrinConstructor "$Weak#" 0

-- | What a primitive does with its pointer arguments. The analysis models
-- these primitives. Each other primitive makes its arguments escape.
data PrimitiveEffect
  = -- | Make a cell. The pointer arguments are the initial values.
    CellNew
  | -- | Give a value of the cell, which is the one pointer argument.
    CellRead
  | -- | Put the last pointer argument in the cell of the first. The pointer
    -- arguments between them are only compared.
    CellWrite
  | -- | Compare and swap: a write of the last pointer argument to the cell of
    -- the first, and a read of that cell.
    CellSwap
  | -- | Put the values of the cell of the first pointer argument in the cell
    -- of the second.
    CellCopy
  | -- | The result is the cell of the first pointer argument, or a copy of
    -- it. The other pointer arguments are new values of the cell.
    CellAlias
  | -- | Make a weak object from a key, a value, and the two finalizers.
    WeakNew
  | -- | Give the field of a weak object that the last argument selects.
    WeakRead
  | -- | Put the last pointer argument in the foreign finalizers of a weak
    -- object.
    WeakWrite
  | -- | Give a weak object of the program.
    WeakTake
  | -- | The runtime evaluates the action, applies it, and drops the result.
    RunThread
  | -- | The runtime evaluates the value, and drops the result.
    EvaluateValue
  | -- | The runtime evaluates the action, applies it, and gives the result.
    RunAction
  | -- | The runtime keeps the action, and applies it any number of times.
    KeepAction
  | -- | The runtime raises the last pointer argument.
    RaiseLast
  | -- | The primitive does not keep, enter, or give back its arguments.
    NoEffect

-- | A mutable reference, a transaction variable, and a boxed array are
-- cells. The analysis has one set of values for all elements of
-- an array. A frozen array is the same object as the mutable array, or a
-- copy of it. An @MVar#@ can be empty, but it only gives values that the
-- program put in it.
primitiveEffect :: Text -> Maybe PrimitiveEffect
primitiveEffect name = Map.lookup name primitiveEffects

primitiveEffects :: Map Text PrimitiveEffect
primitiveEffects =
  Map.fromList
    ( concat
        [ [(name, CellNew) | name <- ["newMutVar#", "newMVar#", "newTVar#", "newDelayTVar#", "newArray#", "newSmallArray#"]],
          [ (name, CellRead)
          | name <-
              ["readMutVar#", "takeMVar#", "readMVar#", "tryTakeMVar#", "tryReadMVar#", "readTVar#", "readTVarIO#"]
                <> ["readArray#", "indexArray#", "readSmallArray#", "indexSmallArray#"]
          ],
          [ (name, CellWrite)
          | name <- ["writeMutVar#", "putMVar#", "tryPutMVar#", "writeTVar#", "writeArray#", "writeSmallArray#"]
          ],
          [(name, CellSwap) | name <- ["casMutVar#", "casArray#", "casSmallArray#"]],
          [(name, CellCopy) | name <- ["copyArray#", "copyMutableArray#", "copySmallArray#", "copySmallMutableArray#"]],
          [ (name, CellAlias)
          | name <-
              ["unsafeFreezeArray#", "unsafeThawArray#", "cloneArray#", "cloneMutableArray#", "freezeArray#", "thawArray#"]
                <> ["unsafeFreezeSmallArray#", "unsafeThawSmallArray#", "cloneSmallArray#", "cloneSmallMutableArray#"]
                <> ["freezeSmallArray#", "thawSmallArray#", "resizeSmallMutableArray#"]
                -- The two conversions of an @unsafeCoerce#@ give the same
                -- pointer, and its object can be of any kind.
                <> ["aihcUnliftedToLifted#", "aihcLiftedToUnlifted#"]
          ],
          [ ("aihcWeakNew#", WeakNew),
            ("aihcWeakRead#", WeakRead),
            ("aihcWeakSetForeignFinalizers#", WeakWrite),
            ("aihcWeakTake#", WeakTake),
            ("fork#", RunThread),
            ("aihcSpark#", EvaluateValue),
            ("aihcSetSignalDispatch#", KeepAction),
            ("aihcWeakSetDispatch#", KeepAction),
            ("raise#", RaiseLast),
            ("raiseIO#", RaiseLast),
            ("killThread#", RaiseLast),
            ("aihcSetDeadlockException#", RaiseLast)
          ],
          [(name, RunAction) | name <- ["maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#"]],
          [ (name, NoEffect)
          | name <-
              ["touch#", "dataToTagSmall#", "dataToTagLarge#", "reallyUnsafePtrEquality#", "makeStableName#", "aihcInfoSource#"]
                <> ["sameMutVar#", "sameMVar#", "sameTVar#", "sameMutableArray#", "sameSmallMutableArray#", "isEmptyMVar#"]
                <> ["sizeofArray#", "sizeofMutableArray#", "sizeofSmallArray#", "sizeofSmallMutableArray#"]
                <> ["getSizeofSmallMutableArray#", "shrinkSmallMutableArray#", "aihcWeakState#", "aihcWeakKill#"]
          ]
        ]
    )

-- | The set nodes of the program and the constraints that the module made.
data Builder = Builder
  { builderGraph :: !Graph,
    builderFunctions :: !(IORef (Map FunctionName FunctionInfo)),
    builderTags :: !(IORef (Map GrinNodeTag Int)),
    builderEvalNodes :: !(IORef (Map FunctionName Int)),
    builderGlobalNodes :: !(IORef (Map Text Int)),
    builderStatics :: !(IORef (Map Text Int)),
    builderCellFields :: !(IORef [Int]),
    -- | The set node of the evaluation of each set node.
    builderEvaluations :: !Table,
    -- | A number for each pair of a set node and a tag that a fetch reads.
    builderHolders :: !Table,
    -- | The set node of each field of the nodes with a tag that a set node
    -- holds. A key has the number of the pair and the position of the field.
    builderFields :: !Table
  }

-- | Add the constraints of a program to a new graph. The argument with the
-- uses has the 'useCounts' of each function.
generateConstraints :: MonoidMap FunctionName (MonoidMap GrinVar (Sum Int)) -> GrinProgram -> Graph -> IO Constraints
generateConstraints uses program graph = do
  builder <-
    Builder graph
      <$> newIORef Map.empty
      <*> newIORef Map.empty
      <*> newIORef Map.empty
      <*> newIORef Map.empty
      <*> newIORef Map.empty
      <*> newIORef []
      <*> newTable
      <*> newTable
      <*> newTable
  addTrigger graph escapeNode TriggerEscape
  addTrigger graph largeNode TriggerLarge
  -- The parameters and the results of every function exist before any
  -- body refers to them.
  parameterVars <- fmap MonoidMap.fromList $ forM (zip [0 ..] (grinFunctions program)) $ \(number, function) -> do
    parameters <- mapM (newSlot builder . grinVarRuntimeRep) (grinFunctionParameters function)
    results <-
      case resultRepComponents (grinFunctionResultRep function) of
        Just components -> ResultSlots <$> mapM (newSlot builder) components
        Nothing -> ResultMerged <$> newNode graph
    modifyIORef' (builderFunctions builder) (Map.insert (grinFunctionName function) (FunctionInfo parameters results number))
    parameterOperands <- addOperands graph (length parameters) (map slotNode parameters <> map slotUnknown parameters)
    resultOperands <- addResults graph (resultNodes results)
    newFunction graph number parameterOperands resultOperands
    pure (grinFunctionName function, Map.fromList (zip (grinFunctionParameters function) (map slotNode parameters)))
  -- A nullary constructor has one shared object. A global of the same name
  -- takes its place, as it does in the simplifier.
  constructorStatics <- forM [c | c <- grinConstructors program, null (grinConstructorLayouts c)] $ \constructor -> do
    location <- newNodeLocation builder (GrinConstructor (grinConstructorName constructor) 0) []
    pure (grinConstructorName constructor, location)
  -- The globals can refer to each other, so each of them has a location before
  -- its fields have set nodes.
  globalStatics <- forM (grinGlobals program) $ \global -> (,) (grinGlobalName global) <$> newLocation graph noTag 0 isValue
  writeIORef (builderStatics builder) (Map.fromList (constructorStatics <> globalStatics))
  forM_ (zip (grinGlobals program) (map snd globalStatics)) $ \(global, location) -> do
    let GrinNode tag values = grinGlobalNode global
    fields <- mapM (storedNode builder Map.empty) values
    setNode builder location tag fields
    connectThunk builder tag fields
    when (grinGlobalVis global == GrinPub) (addLocation graph escapeNode location)
  -- Another unit can call an exported function with any arguments, and it
  -- gets the results.
  forM_ (grinExportedFunctions program) $ \name -> do
    known <- lookupFunction builder name
    for_ known $ \info -> do
      mapM_ (unknownSlot builder) (infoParameters info)
      escapeResults builder (infoResults info)
  variables <- fmap MonoidMap.fromList $ forM (grinFunctions program) $ \function -> do
    let name = grinFunctionName function
    info <- lookupFunction builder name
    varsRef <- newIORef (MonoidMap.get name parameterVars)
    for_ info $ \known -> generateExpr builder (MonoidMap.get name uses) varsRef (infoResults known) (grinFunctionBody function)
    (,) name <$> readIORef varsRef
  tags <- readIORef (builderTags builder)
  functions <- readIORef (builderFunctions builder)
  evaluations <- readIORef (builderEvalNodes builder)
  cellFields <- readIORef (builderCellFields builder)
  pure
    Constraints
      { constraintTags = Vector.replicate (Map.size tags) (GrinConstructor "" 0) Vector.// [(number, tag) | (tag, number) <- Map.toList tags],
        constraintVariables = variables,
        constraintResults = Map.map (pointerResultNodes . infoResults) functions,
        constraintEvaluations = evaluations,
        constraintStatics = map snd constructorStatics <> map snd globalStatics,
        constraintCellFields = cellFields
      }

-- | The number of a tag.
tagNumber :: Builder -> GrinNodeTag -> IO Int
tagNumber builder tag = do
  known <- Map.lookup tag <$> readIORef (builderTags builder)
  case known of
    Just number -> pure number
    Nothing -> do
      functions <- readIORef (builderFunctions builder)
      let graph = builderGraph builder
          function name = maybe none infoNumber (Map.lookup name functions)
      number <- case tag of
        GrinThunk name -> newTag graph thunkTag 0 (function name) none
        GrinClosure name layouts -> do
          after <- if length layouts > 1 then tagNumber builder (GrinClosure name (drop 1 layouts)) else pure none
          newTag graph closureTag (length layouts) (function name) after
        GrinConstructor name remaining
          | tag == cellTag -> newTag graph cellKindTag 0 none none
          | tag == weakTag -> newTag graph weakKindTag 0 none none
          | otherwise -> do
              after <- if remaining > 0 then tagNumber builder (GrinConstructor name (remaining - 1)) else pure none
              newTag graph constructorTag remaining none after
      number <$ modifyIORef' (builderTags builder) (Map.insert tag number)

newSlot :: Builder -> GrinRep -> IO Slot
newSlot builder runtimeRep = do
  let kind = pointerKind runtimeRep
  node <- if kind == NotPointer then pure emptyNode else newNode (builderGraph builder)
  pure (Slot node kind)

-- | The set node of the evaluation of a set node.
evaluationOf :: Builder -> Int -> IO Int
evaluationOf builder node = do
  known <- findKey (builderEvaluations builder) node
  if known /= none
    then pure known
    else do
      result <- newNode graph
      _ <- insertKey (builderEvaluations builder) node result
      result <$ addTrigger graph node (TriggerEval result)
  where
    graph = builderGraph builder

-- | The set nodes of the first fields of the nodes with a tag that a set node
-- holds. A field that is not a pointer, or that the caller does not want, has
-- 'NotPointer'.
fieldsOf :: Builder -> Int -> GrinNodeTag -> [PointerKind] -> IO [Int]
fieldsOf builder node tag wanted
  | all (== NotPointer) wanted = pure (map (const emptyNode) wanted)
  | otherwise = do
      holder <- holderOf =<< tagNumber builder tag
      found <- forM (zip [0 ..] wanted) $ \(index, kind) ->
        if kind == NotPointer
          then pure (emptyNode, Nothing)
          else do
            let key = pair holder index
            known <- findKey (builderFields builder) key
            if known /= none
              then pure (known, Nothing)
              else do
                field <- newNode (builderGraph builder)
                _ <- insertKey (builderFields builder) key field
                pure (field, Just (index, Slot field kind))
      let new = mapMaybe snd found
      unless (null new) (fetchFields builder node tag new)
      pure (map fst found)
  where
    holderOf number = do
      let key = pair node number
      known <- findKey (builderHolders builder) key
      if known /= none
        then pure known
        else do
          holder <- keyCount (builderHolders builder)
          holder <$ insertKey (builderHolders builder) key holder

-- | The fields with the given positions of the nodes with a tag that a set
-- node holds go to slots.
fetchFields :: Builder -> Int -> GrinNodeTag -> [(Int, Slot)] -> IO ()
fetchFields builder node tag fields = do
  number <- tagNumber builder tag
  operands <- addOperands graph (length fields) (concat [[index, slotNode slot, slotUnknown slot] | (index, slot) <- fields])
  addTrigger graph node (TriggerFetch number operands)
  where
    graph = builderGraph builder

-- | The values of a set node are functions that an expression applies.
applyNode :: Builder -> Int -> [[Maybe Int]] -> Results -> IO ()
applyNode builder node groups results = do
  resultOperands <- addResults graph (resultNodes results)
  site <- newSite graph (Site (map length groups) (map (fromMaybe none) (concat groups)) resultOperands)
  addTrigger graph node (TriggerApply site)
  where
    graph = builderGraph builder

lookupFunction :: Builder -> FunctionName -> IO (Maybe FunctionInfo)
lookupFunction builder name = Map.lookup name <$> readIORef (builderFunctions builder)

edgeToSlot :: Builder -> Int -> Slot -> IO ()
edgeToSlot builder from slot = addEdge (builderGraph builder) from (slotNode slot)

-- | The set node of a value that a node holds in a field.
storedNode :: Builder -> Map GrinVar Int -> GrinValue -> IO Int
storedNode builder vars value
  | pointerKind (grinValueRuntimeRep value) == NotPointer = pure emptyNode
  | otherwise = fromMaybe emptyNode <$> valueNode builder vars value

-- | A new location that holds a node with the given set nodes as its fields.
newNodeLocation :: Builder -> GrinNodeTag -> [Int] -> IO Int
newNodeLocation builder tag fields = do
  location <- newLocation (builderGraph builder) noTag 0 isValue
  location <$ setNode builder location tag fields

setNode :: Builder -> Int -> GrinNodeTag -> [Int] -> IO ()
setNode builder location tag fields = do
  number <- tagNumber builder tag
  operands <- addOperands (builderGraph builder) (length fields) fields
  result <- case tag of
    GrinThunk name -> evalNode builder name
    _ -> pure isValue
  setLocation (builderGraph builder) location number operands result

-- | The set node of the results of the evaluation of a thunk of a function.
evalNode :: Builder -> FunctionName -> IO Int
evalNode builder functionName = do
  existing <- Map.lookup functionName <$> readIORef (builderEvalNodes builder)
  case existing of
    Just node -> pure node
    Nothing -> do
      known <- lookupFunction builder functionName
      node <- case pointerResultNodes . infoResults <$> known of
        Just [only] -> evaluationOf builder only
        Just results -> do
          node <- newNode graph
          node <$ forM_ results (\result -> addTrigger graph result (TriggerEval node))
        Nothing -> do
          node <- newNode graph
          node <$ addLocation graph node unknownValueLocation
      node <$ modifyIORef' (builderEvalNodes builder) (Map.insert functionName node)
  where
    graph = builderGraph builder

unknownSlot :: Builder -> Slot -> IO ()
unknownSlot builder slot = addLocation (builderGraph builder) (slotNode slot) (slotUnknown slot)

unknownResults :: Builder -> Results -> IO ()
unknownResults builder results =
  case results of
    ResultSlots slots -> mapM_ (unknownSlot builder) slots
    ResultMerged merged -> addLocation (builderGraph builder) merged unknownLocation

escapeResults :: Builder -> Results -> IO ()
escapeResults builder results = forM_ (pointerResultNodes results) (\node -> addEdge (builderGraph builder) node escapeNode)

-- | The results of a callee go to the results of a call site.
flowResults :: Builder -> Results -> Results -> IO ()
flowResults builder source target =
  case (source, target) of
    (ResultSlots sources, ResultSlots targets) -> zipWithM_ (edgeToSlot builder . slotNode) sources targets
    (_, ResultMerged merged) -> forM_ (pointerResultNodes source) (\node -> addEdge (builderGraph builder) node merged)
    (ResultMerged merged, ResultSlots targets) -> forM_ targets (edgeToSlot builder merged)

-- | A location is the one pointer result of an expression.
addLocationResult :: Builder -> Results -> Int -> IO ()
addLocationResult builder results location = for_ (take 1 (pointerResultNodes results)) (\node -> addLocation (builderGraph builder) node location)

-- | The set node that receives the pointer result of an evaluation.
evalTarget :: Builder -> Results -> IO Int
evalTarget builder results =
  case pointerResultNodes results of
    [node] -> pure node
    nodes -> do
      node <- newNode graph
      node <$ forM_ nodes (addEdge graph node)
  where
    graph = builderGraph builder

-- | The set node of a value. A literal has none.
valueNode :: Builder -> Map GrinVar Int -> GrinValue -> IO (Maybe Int)
valueNode builder vars value =
  case value of
    GrinVarValue var ->
      case Map.lookup var vars of
        Just node -> pure (Just node)
        -- Lowering can leave a global as a free variable.
        Nothing -> Just <$> globalNode builder (grinVarName var)
    GrinGlobalValue name -> Just <$> globalNode builder name
    GrinLitValue {} -> pure Nothing

-- | One set node for each global name that the program refers to.
globalNode :: Builder -> Text -> IO Int
globalNode builder name = do
  existing <- Map.lookup name <$> readIORef (builderGlobalNodes builder)
  case existing of
    Just node -> pure node
    Nothing -> do
      node <- newNode graph
      modifyIORef' (builderGlobalNodes builder) (Map.insert name node)
      statics <- readIORef (builderStatics builder)
      addLocation graph node (Map.findWithDefault unknownLocation name statics)
      pure node
  where
    graph = builderGraph builder

flowValue :: Builder -> Map GrinVar Int -> GrinValue -> Slot -> IO ()
flowValue builder vars value slot =
  unless (slotKind slot == NotPointer) $ do
    node <- storedNode builder vars value
    edgeToSlot builder node slot

escapeValue :: Builder -> Map GrinVar Int -> GrinValue -> IO ()
escapeValue builder vars value = do
  node <- storedNode builder vars value
  addEdge (builderGraph builder) node escapeNode

-- | A thunk gives its fields to the parameters of its function. The
-- analysis does this when the thunk is made, not when it is evaluated.
connectThunk :: Builder -> GrinNodeTag -> [Int] -> IO ()
connectThunk builder tag fields =
  case tag of
    GrinThunk functionName -> do
      known <- lookupFunction builder functionName
      case known of
        Just info -> zipWithM_ (edgeToSlot builder) fields (infoParameters info)
        Nothing -> forM_ fields $ \field -> addEdge (builderGraph builder) field escapeNode
    _ -> pure ()

-- | Generate the constraints of one expression. The result goes to the
-- given results.
generateExpr :: Builder -> MonoidMap GrinVar (Sum Int) -> IORef (Map GrinVar Int) -> Results -> GrinExpr -> IO ()
generateExpr builder uses varsRef results expression =
  case expression of
    GrinConstant values -> do
      vars <- readIORef varsRef
      case results of
        ResultSlots slots -> zipWithM_ constantTo values slots
          where
            constantTo value slot
              | pointerKind (grinValueRuntimeRep value) == NotPointer = unknownSlot builder slot
              | otherwise = flowValue builder vars value slot
        ResultMerged merged -> forM_ values $ \value -> flowValue builder vars value (Slot merged LiftedPointer)
    GrinBind [] valueExpression body
      | isJust (forwardedResultUses body) -> generateExpr builder uses varsRef results valueExpression
    GrinBind vars valueExpression body -> do
      bound <- bindDirect vars valueExpression
      unless bound $ do
        slots <- mapM bindVar vars
        generateExpr builder uses varsRef (ResultSlots slots) valueExpression
      generateExpr builder uses varsRef results body
    GrinStore node -> do
      location <- storeNode node
      addLocationResult builder results location
    GrinStoreRec bindings body -> do
      slots <- mapM (bindVar . fst) bindings
      forM_ (zip slots bindings) $ \(slot, (_, node)) -> do
        location <- storeNode node
        addLocation graph (slotNode slot) location
      generateExpr builder uses varsRef results body
    GrinEval _ _ value -> do
      target <- evalTarget builder results
      withValue value (\node -> evaluationOf builder node >>= \result -> addEdge graph result target)
    GrinFetch tag value
      | ResultSlots slots <- results -> withValue value $ \node -> do
          fields <- fieldsOf builder node tag (map slotKind slots)
          zipWithM_ (edgeToSlot builder) fields slots
      | ResultMerged merged <- results -> withValue value $ \node -> do
          number <- tagNumber builder tag
          addTrigger graph node (TriggerFetchAll number merged)
    GrinCall _ functionName arguments -> do
      vars <- readIORef varsRef
      known <- lookupFunction builder functionName
      case known of
        Just info -> do
          zipWithM_ (flowValue builder vars) arguments (infoParameters info)
          flowResults builder (infoResults info) results
        Nothing -> do
          mapM_ (escapeValue builder vars) arguments
          unknownResults builder results
    GrinPrimitiveCall _ name arguments -> do
      vars <- readIORef varsRef
      argumentNodes <- mapM (valueNode builder vars) [argument | argument <- arguments, pointerKind (grinValueRuntimeRep argument) /= NotPointer]
      let known = catMaybes argumentNodes
          runAction action target = do
            evaluated <- newNode graph
            applyNode builder evaluated [[]] target
            addTrigger graph action (TriggerEval evaluated)
          newCell = do
            field <- newCellField
            forM_ known (\value -> addEdge graph value field)
            newNodeLocation builder cellTag [field] >>= addLocationResult builder results
          readCell reference = do
            target <- evalTarget builder results
            addTrigger graph reference (TriggerCellRead target)
      case (primitiveEffect name, argumentNodes) of
        (Just CellNew, _) | length known == length argumentNodes -> newCell
        (Just WeakNew, [Just _, Just value, Just finalizer, Just foreignFinalizers]) -> do
          fields <- forM [value, finalizer, foreignFinalizers] $ \stored -> do
            field <- newCellField
            field <$ addEdge graph stored field
          location <- newNodeLocation builder weakTag fields
          addLocationResult builder results location
          addLocation graph weakNode location
        (Just WeakRead, [Just weak]) -> do
          target <- evalTarget builder results
          other <- newNode graph
          let selected = case drop 1 arguments of
                [GrinLitValue (GrinLitInt _ field)] -> [toInteger field]
                _ -> [0, 1, 2]
          fetchFields builder weak weakTag [(field, Slot (if toInteger field `elem` selected then target else other) LiftedPointer) | field <- [0 .. 2]]
        (Just WeakWrite, Just weak : _ : _) -> do
          for_ (last argumentNodes) (addTrigger graph weak . TriggerCellWrite)
          unknownResults builder results
        (Just WeakTake, []) -> do
          target <- evalTarget builder results
          addEdge graph weakNode target
        (Just CellRead, [Just reference]) -> readCell reference
        (Just CellWrite, Just reference : _ : _) ->
          for_ (last argumentNodes) (addTrigger graph reference . TriggerCellWrite)
        (Just CellSwap, Just reference : _ : _) -> do
          for_ (last argumentNodes) (addTrigger graph reference . TriggerCellWrite)
          readCell reference
        (Just CellCopy, [Just source, Just target]) -> do
          values <- newNode graph
          addTrigger graph source (TriggerCellRead values)
          addTrigger graph target (TriggerCellWrite values)
        (Just CellAlias, Just reference : _) -> do
          forM_ (drop 1 known) (addTrigger graph reference . TriggerCellWrite)
          target <- evalTarget builder results
          addEdge graph reference target
        (Just RunThread, [Just action]) -> do
          dropped <- newNode graph
          runAction action (ResultMerged dropped)
          unknownResults builder results
        (Just EvaluateValue, [Just evaluated]) -> do
          dropped <- newNode graph
          addTrigger graph evaluated (TriggerEval dropped)
          unknownResults builder results
        (Just RunAction, [Just action]) -> runAction action results
        (Just KeepAction, [Just action]) -> do
          addEdge graph action keptNode
          dropped <- newNode graph
          runAction action (ResultMerged dropped)
          unknownResults builder results
        (Just RaiseLast, _ : _) -> do
          for_ (last argumentNodes) (\exception -> addEdge graph exception raisedNode)
          unless (name == "raise#" || name == "raiseIO#") (unknownResults builder results)
        (Just NoEffect, _) -> unknownResults builder results
        _ -> unknownCall arguments
    GrinApply _ function arguments -> do
      vars <- readIORef varsRef
      argumentNodes <- mapM (mapM (valueNode builder vars)) arguments
      withValue function (\node -> applyNode builder node argumentNodes results)
    GrinForward -> pure ()
    GrinExit {} -> pure ()
    GrinCase scrutinee binder alternatives -> do
      vars <- readIORef varsRef
      operand <- if pointerKind (grinValueRuntimeRep scrutinee) == NotPointer then pure Nothing else valueNode builder vars scrutinee
      let alias var
            | pointerKind (grinVarRuntimeRep var) == NotPointer = setVar var emptyNode
            | otherwise = setVar var (fromMaybe emptyNode operand)
      alias binder
      -- The binders of a default alternative are the scrutinee itself.
      forM_ alternatives $ \alternative ->
        case (grinAltCon alternative, operand) of
          (GrinDefaultAlt, _) -> mapM_ alias (grinAltBinders alternative)
          (GrinDataAlt name _, Just node) -> do
            fields <- fieldsOf builder node (GrinConstructor name 0) (map wanted (grinAltBinders alternative))
            zipWithM_ setVar (grinAltBinders alternative) fields
          _ -> mapM_ bindVar (grinAltBinders alternative)
      forM_ alternatives $ \alternative -> generateExpr builder uses varsRef results (grinAltRhs alternative)
    GrinThrow exception -> do
      vars <- readIORef varsRef
      flowValue builder vars exception (Slot raisedNode LiftedPointer)
    -- The runtime evaluates the action and applies it to the state. When
    -- the action raises, the runtime evaluates the handler and applies it
    -- to the exception and the state.
    GrinCatch _ action handler state -> do
      vars <- readIORef varsRef
      stateNodes <- mapM (valueNode builder vars) state
      forM_ [(action, stateNodes), (handler, Just raisedNode : stateNodes)] $ \(function, group) -> do
        evaluated <- newNode graph
        applyNode builder evaluated [group] results
        withValue function (\node -> addTrigger graph node (TriggerEval evaluated))
    GrinForeignCallExpr _ arguments -> unknownCall arguments
    -- 'supportedExpr' excludes the other forms.
    _ -> pure ()
  where
    graph = builderGraph builder
    setVar var node = modifyIORef' varsRef (Map.insert var node)
    wanted var = if MonoidMap.nonNullKey var uses then pointerKind (grinVarRuntimeRep var) else NotPointer
    isPointer var = pointerKind (grinVarRuntimeRep var) /= NotPointer
    -- A variable with one input is that input. The result is false for an
    -- expression with a different result.
    bindDirect vars value =
      case value of
        GrinConstant values
          | length values == length vars,
            and [pointerKind (grinValueRuntimeRep constant) /= NotPointer | (var, constant) <- zip vars values, isPointer var] -> do
              known <- readIORef varsRef
              nodes <- mapM (storedNode builder known) values
              zipWithM_ (\var node -> setVar var (if isPointer var then node else emptyNode)) vars nodes
              pure True
        GrinEval _ _ operand
          | [target] <- filter isPointer vars,
            pointerKind (grinValueRuntimeRep operand) /= NotPointer -> do
              known <- readIORef varsRef
              node <- storedNode builder known operand
              result <- evaluationOf builder node
              mapM_ (`setVar` emptyNode) (filter (not . isPointer) vars)
              setVar target result
              pure True
        GrinFetch tag operand
          | pointerKind (grinValueRuntimeRep operand) /= NotPointer -> do
              known <- readIORef varsRef
              node <- storedNode builder known operand
              fields <- fieldsOf builder node tag (map wanted vars)
              zipWithM_ setVar vars fields
              pure True
        GrinCall _ functionName arguments -> do
          known <- lookupFunction builder functionName
          case known of
            Just info
              | ResultSlots slots <- infoResults info,
                length slots == length vars,
                and [slotKind slot /= NotPointer | (var, slot) <- zip vars slots, isPointer var] -> do
                  current <- readIORef varsRef
                  zipWithM_ (flowValue builder current) arguments (infoParameters info)
                  zipWithM_ (\var slot -> setVar var (if isPointer var then slotNode slot else emptyNode)) vars slots
                  pure True
            _ -> pure False
        _ -> pure False
    -- The program can write to a field of a cell. Thus the field is not the set
    -- node of its first value.
    newCellField = do
      field <- newNode graph
      field <$ modifyIORef' (builderCellFields builder) (field :)
    bindVar var = do
      slot <- newSlot builder (grinVarRuntimeRep var)
      modifyIORef' varsRef (Map.insert var (slotNode slot))
      pure slot
    -- An address or a word that the program changes to an object with a
    -- coercion can be any object.
    withValue value action
      | pointerKind (grinValueRuntimeRep value) == NotPointer = do
          node <- newNode graph
          addLocation graph node unknownLocation
          action node
      | otherwise = do
          vars <- readIORef varsRef
          node <- valueNode builder vars value
          for_ node action
    unknownCall arguments = do
      vars <- readIORef varsRef
      mapM_ (escapeValue builder vars) arguments
      unknownResults builder results
    storeNode (GrinNode tag fields) = do
      vars <- readIORef varsRef
      fieldNodes <- mapM (storedNode builder vars) fields
      location <- newNodeLocation builder tag fieldNodes
      connectThunk builder tag fieldNodes
      pure location

-- | The number of times each variable can be used in one run of an
-- expression. Alternatives of a case add the largest count of any of them.
-- A case binder and the binders of a default alternative are other names for
-- the scrutinee, so their uses are uses of the scrutinee.
useCounts :: GrinExpr -> MonoidMap GrinVar (Sum Int)
useCounts expression =
  case expression of
    GrinBind _ valueExpression body -> useCounts valueExpression <> useCounts body
    GrinStoreRec bindings body -> valueUses (concatMap (grinNodeFields . snd) bindings) <> useCounts body
    GrinCase scrutinee binder alternatives ->
      let alternativeCounts = [(alternative, useCounts (grinAltRhs alternative)) | alternative <- alternatives]
          aliasUses (alternative, counts) =
            MonoidMap.get binder counts
              + case grinAltCon alternative of
                GrinDefaultAlt -> sum [MonoidMap.get var counts | var <- grinAltBinders alternative]
                _ -> 0
          scrutineeUses = 1 + maximum (0 : map aliasUses alternativeCounts)
          branches = List.foldl' (MonoidMap.unionWith max) MonoidMap.empty (map snd alternativeCounts)
       in valueUsesTimes scrutineeUses scrutinee <> branches
    _ -> valueUses (exprValues expression)
  where
    valueUses values = Occurrences.count [var | GrinVarValue var <- values]
    valueUsesTimes count value =
      case value of
        GrinVarValue var -> MonoidMap.singleton var count
        _ -> MonoidMap.empty

