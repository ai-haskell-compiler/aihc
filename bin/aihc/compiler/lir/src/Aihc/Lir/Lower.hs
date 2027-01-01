{-# LANGUAGE OverloadedStrings #-}

-- | Lower GC-GRIN to Lir.
--
-- Every GRIN function becomes a Lir function with the @aihc@ convention. The
-- first four parameters are the context of the running thread: the heap
-- pointer, the heap limit, the stack pointer, and the stack limit.
-- The stack chunk header gives the capability pointer before each C call.
-- A pointer representation becomes @ptr@, an
-- address becomes @ptr@, and every other scalar becomes @i64@. Floats travel
-- as their bit patterns, like in the native runtime ABI.
--
-- Control transfer is explicit: a CPS transfer is a @tailcall@, a runtime
-- helper is a @call@ of an extern C function, and dynamic entries go through
-- the @backend_entry@ field of an info table. That field has the signature
-- @(ptr, ptr, ptr, ptr, ptr, ptr, T...) -> ()@ with the context, the
-- object, the continuation, and the supplied values. The
-- runtime defines fixed helpers and common argument shapes. Other shapes
-- remain in the module.
--
-- The context lives in values, not in the capability. The capability holds a copy
-- only around a C call that can read or change it. See 'Context'.
module Aihc.Lir.Lower
  ( LowerError (..),
    LowerOptions (..),
    ModuleSettings (..),
    defaultModuleSettings,
    heapErasCArguments,
    runtimeLirUnit,
    runtimeShapeItems,
    LowerTarget (..),
    FrameWord (..),
    HostKind (..),
    UnitKind (..),
    posixTarget64,
    amd64PortableTarget,
    amd64Target,
    objectCArguments,
    appleArm64Target,
    linuxArm64Target,
    wasip3Target,
    lowerEntry,
    lowerEntryFor,
    EntryCalls (..),
    indirectEntryItems,
    indirectEntryUnit,
    lowerModule,
    lowerModuleTo,
    LowerPartUses,
    partitionedModuleSize,
    lowerModulePartsTo,
    lowerPartitionable,

    -- * Building blocks for harnesses
    LowerM,
    Typed (..),
    Context (..),
    contextOperands,
    freshContext,
    capabilityOperand,
    loadContext,
    storeContext,
    ContinuationSpec (..),
    runLower,
    lowerUnitItems,
    continuationInfoItems,
    functionSymbol,
    threadDoneContinuation,
    allocateContinuation,
    constructorInfoSymbol,
    repType,
    beginBlock,
    emit,
    terminate,
    fresh,
    finishFunction,
    requireExtern,
    Helper (..),
    loadSlot,
    storeSlot,
  )
where

import Aihc.Grin.Analysis (freeExprVars)
import Aihc.Grin.Gc (GcGrinProgram, entryGcProgram, gcGrinProgram, thunkOwnerWords)
import Aihc.Grin.Parallel (evaluateFacts, overFunctions)
import Aihc.Grin.Srt
import Aihc.Grin.Syntax
import Aihc.Lir.Inline (mergeTailCallees)
import Aihc.Lir.Lower.Options (EntryCalls (..), FrameWord (..), HostKind (..), LowerError (..), LowerOptions (..), LowerTarget (..), ModuleSettings (..), UnitKind (..), amd64PortableTarget, amd64Target, appleArm64Target, defaultModuleSettings, heapErasCArguments, libraryOptions, linuxArm64Target, objectCArguments, posixTarget64, wasip3Target)
import Aihc.Lir.Lower.Layout (constructorInfoSymbol, enterThunkSymbol, functionSymbol, repType, replayArgumentLimit)
import Aihc.Lir.Lower.Env (LowerEnv (..))
import Aihc.Lir.Lower.Program (costCentreFunction, hasExpression, hasForeignCall, inParameterOrder, programRepError)
import Aihc.Lir.Lower.Monad (Context (..), FunctionCtx (..), Helper (..), LowerM, LowerState (..), LowerUnit (..), Replay (..), Typed (..), UnitState (..), beginBlock, beginColdBlock, contextOperands, emit, emitItem, emitValue, envSettings, externItems, failWith, finishFunction, fresh, freshContext, freshLabel, modifyUnit, requireExtern, setContext, terminate, varBase)
import Aihc.Lir.Lower.BuildEnv (envSymbol, initialLowerState, lowerEnvironment)
import Aihc.Lir.Lower.Object (capabilityOperand, loadContext, loadSlot, storeContext, storeSlot)
import Aihc.Lir.Lower.Info (ContinuationSpec (..), continuationInfoItems, lowerEnterStub, lowerInfo, lowerStaticObject, lowerStaticReferenceTables)
import Aihc.Lir.Lower.Instrument (countFuzzEdge, countTickyEntry, lowerAllocationProfile, lowerCostCentres, lowerCoverageTables, lowerInfoSources, lowerTickyTable, profileContinuation, storeCostCentreEntry)
import Aihc.Lir.Lower.Allocate (allocateContinuation, maximumRoots, needsCodeSlot, needsForeignFrame)
import Aihc.Lir.Lower.Foreign (lowerCallbackPool, lowerForeignExportEntry)
import Aihc.Lir.Lower.Check (checkThunkFields, evalWith)
import Aihc.Lir.Lower.Runtime (generateHelper, runLower, runtimeLirUnit, runtimeShapeItems)
import Aihc.Lir.Lower.Entry (indirectEntryItems, indirectEntryUnit, lowerEnumerationEntries, lowerExecutableMain, lowerWasip3Entry, threadDoneContinuation)
import Aihc.Lir.Lower.Copies (Copies (..), Weighted (..), copiedContinuations, grinExprSizeOf, splitGroups, tailCallCallers, tailCallGroups)
import Aihc.Lir.Lower.Expr (compileExpr, isCompactResult)
import Aihc.Lir.Simplify (eliminateRedundantBlockParameters)
import Aihc.Lir.Syntax
import Control.Applicative ((<|>))
import Control.Monad (forM, forM_, when)
import Control.Monad.Trans.State.Strict (gets, modify', runStateT)
import Data.Functor.Const (Const (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Lower one library module with the settings of the build.
lowerModule :: LowerTarget -> ModuleSettings -> GcGrinProgram -> Either LowerError Module
lowerModule target settings =
  lowerProgramWith (libraryOptions target settings)

-- | Lower the fixed executable entry unit. With the flag, @main@ starts
-- the cost-centre profiler of the runtime. The entry has no allocation
-- counters: each unit with counters registers its own table. The list
-- holds the default RTS options of the executable,
-- one option in each element. The @main@ of a POSIX host gives them to the
-- runtime before the arguments. The WASI P3 entry does not use them: its
-- driver gives the arguments to the runtime before the entry starts.
-- The entry has no functions and allocates no heap object, so it needs no
-- era words. See 'moduleHeapEras'.
lowerEntry :: LowerTarget -> Bool -> [Text] -> Either LowerError Module
lowerEntry = lowerEntryFor IndirectEntries

lowerEntryFor :: EntryCalls -> LowerTarget -> Bool -> [Text] -> Either LowerError Module
lowerEntryFor calls target profileCostCentres runtimeOptions = do
  gcProgram <- either (Left . LowerCpsError . T.show) Right entryGcProgram
  lowerProgramWithEntry calls LowerOptions {lowerUnitKind = ExecutableUnit, lowerExposeFunctions = False, lowerTarget = target, lowerSettings = defaultModuleSettings {moduleProfileCostCentres = profileCostCentres, moduleCopyContinuations = False}} runtimeOptions gcProgram

lowerProgramWith :: LowerOptions -> GcGrinProgram -> Either LowerError Module
lowerProgramWith options = lowerProgramWithEntry IndirectEntries options []

-- | 'lowerProgramWith' with the default RTS options of an executable unit.
lowerProgramWithEntry :: EntryCalls -> LowerOptions -> [Text] -> GcGrinProgram -> Either LowerError Module
lowerProgramWithEntry calls options runtimeOptions gcProgram =
  Module . snd <$> runLower options gcProgram (lowerProgramItems calls options runtimeOptions gcProgram)

-- | Supply each complete item to the consumer before conversion proceeds.
lowerModuleTo :: (Monad m) => LowerTarget -> ModuleSettings -> (Map Symbol Signature -> Item -> m ()) -> GcGrinProgram -> m (Either LowerError ())
lowerModuleTo target settings output gcProgram =
  fmap (const ()) <$> consumeActions True env output (initialLowerState options env gcProgram) (lowerUnitActions env (gcGrinProgram gcProgram))
  where
    options = libraryOptions target settings
    env = lowerEnvironment options gcProgram

-- | Run the actions in order, and give each item to the consumer when its
-- action ends. Then generate the helpers that the actions need, and give
-- the extern declarations. The result is the final state. The flag is false
-- for a part of a module, which only records the helpers that it needs. See
-- 'lowerModulePartsTo'.
consumeActions :: (Monad m) => Bool -> LowerEnv -> (Map Symbol Signature -> Item -> m ()) -> LowerState -> [LowerM ()] -> m (Either LowerError LowerState)
consumeActions helpers env output = consume Set.empty
  where
    consume done state actions = case actions of
      action : rest -> case runStateT action state of
        Left err -> pure (Left err)
        Right ((), next) -> do
          mapM_ (output (unitCallSignatures (stateUnit next))) (reverse (stateItemsRev next))
          consume done next {stateItemsRev = []} rest
      [] ->
        let pending = if helpers then unitHelpers (stateUnit state) `Set.difference` done else Set.empty
         in if Set.null pending
              then mapM_ (output (unitCallSignatures (stateUnit state))) (externItems (stateUnit state)) >> pure (Right state)
              else consume (done <> pending) state (map (generateHelper env) (Set.toAscList pending))

-- | The items that the code of one part names and that the module emits one
-- time for all its parts: the static reference tables and the helpers. See
-- 'lowerModulePartsTo'.
data LowerPartUses = LowerPartUses !(Set Symbol) !(Set Helper)

-- | Whether 'lowerModulePartsTo' can lower a module with these settings.
-- The profiles, the ticky counters, and the info table map keep one table
-- for the whole unit, and each part would make its own table. Thus a unit
-- with one of them is lowered in one part.
lowerPartitionable :: ModuleSettings -> Bool
lowerPartitionable settings =
  not (moduleProfileAllocations settings || moduleTicky settings || moduleProfileCostCentres settings || moduleInfoTableMap settings)

-- | Lower one large module in parts that are independent of each other, thus
-- they can run at the same time. A module with less GRIN code than the given
-- size gives 'Nothing', and the consumer lowers it with 'lowerModuleTo'. See
-- 'partitionedModuleSize'.
--
-- The first list holds the parts, each with its size. Each part has its own
-- state. The first part holds the static objects, the info tables, and the
-- other items that are not functions. It takes more time than each other
-- part, so it has the largest size.
-- The function groups of the module go to the other parts in order.
-- See 'splitGroups'. Only the GRIN code sets the parts. Thus the parts, and
-- the object that a consumer makes from them, do not depend on the number
-- of capabilities that run them.
--
-- The second function lowers the static reference tables and the helpers. It
-- runs after all the parts, because it emits only the items that the parts
-- name.
--
-- A part names a function, a table, a helper, or a static object of another
-- part by its symbol. Two parts can make their own pointer bitmaps and
-- replay info tables with the same names. Thus the consumer must keep the
-- private symbols of each part apart, and must let a part name a private
-- symbol of another part. See
-- 'Aihc.Native.Object.mergeImages'.
lowerModulePartsTo :: (Monad m) => Int -> LowerTarget -> ModuleSettings -> GcGrinProgram -> Maybe ([(Int, (Map Symbol Signature -> Item -> m ()) -> m (Either LowerError LowerPartUses))], [LowerPartUses] -> (Map Symbol Signature -> Item -> m ()) -> m (Either LowerError ()))
lowerModulePartsTo leastSize target settings gcProgram
  -- The test reads only the program. The environment and the actions have a
  -- cost, and 'lowerModuleTo' makes them again for a small module.
  | sum (map (grinExprSizeOf . grinFunctionBody) (grinFunctions program)) < leastSize = Nothing
  | otherwise =
      evaluateFacts program [length groups `seq` (), stateUnit initial `seq` ()] $
        Just (map (fmap runPart) ((maxBound, unitChecks actions <> unitObjects actions <> unitLiterals actions) : groups), runTables)
  where
    program = gcGrinProgram gcProgram
    groups = splitGroups (unitGroups actions)
    options = libraryOptions target settings
    env = lowerEnvironment options gcProgram
    actions = unitActions env program
    initial = initialLowerState options env gcProgram
    runPart part output = fmap (partUses . stateUnit) <$> consumeActions False env output initial part
    partUses unit = LowerPartUses (unitSrtUses unit) (unitHelpers unit)
    runTables uses output =
      fmap (const ()) <$> consumeActions True env output initial {stateUnit = tablesUnit uses} [unitTables actions]
    tablesUnit uses =
      (stateUnit initial)
        { unitSrtUses = Set.unions [names | LowerPartUses names _ <- uses],
          unitHelpers = Set.unions [helpers | LowerPartUses _ helpers <- uses]
        }

-- | The least GRIN code of a module that is lowered in parts, as
-- 'grinExprSizeOf' counts it.
partitionedModuleSize :: Int
partitionedModuleSize = 32768

lowerProgramItems :: EntryCalls -> LowerOptions -> [Text] -> GcGrinProgram -> LowerUnit -> LowerM ()
lowerProgramItems calls options runtimeOptions gcProgram env = do
  lowerUnitItems env
  when (lowerUnitKind options == ExecutableUnit) $ do
    when (calls == IndirectEntries) indirectEntryItems
    case lowerHost (lowerTarget options) of
      PosixHost -> lowerExecutableMain runtimeOptions gcProgram
      Wasip3Host -> lowerWasip3Entry gcProgram

-- Unit lowering

-- | Lower the functions, the static objects, the info tables, the enter
-- stubs, the static reference tables, and the address literals of the
-- program.
lowerUnitItems :: LowerUnit -> LowerM ()
lowerUnitItems (LowerUnit env program) = sequence_ (lowerUnitActions env program)

-- | Each action produces one function or data item, or an info table and stub.
lowerUnitActions :: LowerEnv -> GrinProgram -> [LowerM ()]
lowerUnitActions env program =
  unitChecks actions
    <> map weightedAction (unitGroups actions)
    <> unitObjects actions
    <> [unitTables actions]
    <> unitLiterals actions
    <> [lowerAllocationProfile | moduleProfileAllocations (envSettings env), lowerUnitKind (envOptions env) == LibraryUnit]
    <> [lowerTickyTable | moduleTicky (envSettings env), lowerUnitKind (envOptions env) == LibraryUnit]
    <> [lowerCoverageTables]
    <> [lowerCostCentres | moduleProfileCostCentres (envSettings env), lowerUnitKind (envOptions env) == LibraryUnit]
    <> [lowerInfoSources | moduleInfoTableMap (envSettings env), lowerUnitKind (envOptions env) == LibraryUnit]
  where
    actions = unitActions env program

-- | The conversion actions of one unit, by kind. See 'lowerUnitActions'.
data UnitActions = UnitActions
  { unitChecks :: ![LowerM ()],
    -- | Each function group, with the size of its GRIN code.
    unitGroups :: ![Weighted],
    -- | The static objects, the info tables, the callback pools, and the
    -- entries of the foreign exports.
    unitObjects :: ![LowerM ()],
    unitTables :: !(LowerM ()),
    -- | The @Addr#@ literals.
    unitLiterals :: ![LowerM ()]
  }

unitActions :: LowerEnv -> GrinProgram -> UnitActions
unitActions env program@(GrinProgram _ _ _ _ functions _ _ _ _) =
  UnitActions
    { unitChecks = [mapM_ failWith (programRepError program)],
      unitGroups =
        [ Weighted (envSymbol env (grinFunctionName function)) size (lowerFunctionGroup env function (members function) copies)
        | (function, Copies copies size) <- zip roots (evaluateFacts program [grouped `seq` (), byName `seq` ()] (overFunctions groupCopies roots))
        ],
      unitObjects =
        map (lowerStaticObject env) (staticReferenceObjects (envStaticReferences env))
          <> map lowerInfo (envInfos env)
          <> [lowerCallbackPool call signature | call <- grinForeignCalls program, GrinForeignWrapper signature <- [grinForeignCallTarget call]]
          <> [lowerEnumerationEntries env enumeration | Just enumeration <- [envEnumeration env], lowerUnitKind (envOptions env) == LibraryUnit]
          <> [lowerForeignExportEntry call | call <- grinForeignCalls program, GrinForeignExport <- [grinForeignCallTarget call]],
      unitTables = lowerStaticReferenceTables env,
      unitLiterals = [emitItem (ItemData (DataItem symbol Internal False 1 0 [DataBytes bytes, DataInt I8 0])) | (bytes, symbol) <- Map.toAscList (envAddrLiterals env)]
    }
  where
    absorbed = tailCallCallers env program
    byName = Map.fromList [(grinFunctionName function, function) | function <- functions]
    groups = tailCallGroups absorbed [grinFunctionName function | function <- functions]
    grouped = Set.fromList (concat (Map.elems groups))
    members function = [byName Map.! member | member <- Map.findWithDefault [] (grinFunctionName function) groups]
    roots =
      [ function
      | function <- functions,
        grinFunctionName function `Set.notMember` envForwardingFunctions env,
        grinFunctionName function `Set.notMember` grouped
      ]
    groupCopies function =
      let copies = copiedContinuations env byName grouped (grinFunctionName function : map grinFunctionName (members function))
       in Copies copies (sum (map (grinExprSizeOf . grinFunctionBody) (function : members function <> copies)))

-- | Lower a function together with the functions that only it reaches by
-- tail calls, and merge their Lir functions into one. See
-- 'mergeTailCallees'. When the merge is not possible, the functions stay
-- apart. A function without such callees still gets its tail calls of
-- itself as the jump of a loop. The merged blocks pass on many values that
-- do not change, thus 'eliminateRedundantBlockParameters' removes those
-- parameters. The object writer compiles each item as the lowering emits
-- it, without 'Aihc.Lir.Inline.prepareModule', thus the pass runs here.
--
-- The merge examines only the items that this group emits. Only the group
-- names its members (see 'tailCallCallers'), so the items of other groups
-- do not change the result. A lowering of a full module keeps all of its
-- items until the end. If the merge examined all of them, the time to lower
-- a module would be quadratic in the number of its functions.
lowerFunctionGroup :: LowerEnv -> GrinFunction -> [GrinFunction] -> [GrinFunction] -> LowerM ()
lowerFunctionGroup env root members copies = do
  before <- gets stateItemsRev
  modify' (\state -> state {stateItemsRev = []})
  lowerFunctionGroupItems env root members copies
  items <- gets stateItemsRev
  modify' (\state -> state {stateItemsRev = []})
  forM_ (reverse items) $ \item -> do
    case item of
      ItemFunction function -> mapM_ (uncurry lowerEnterStub) (Map.lookup (functionName function) (envEnterStubs env))
      _ -> pure ()
    modify' (\state -> state {stateItemsRev = item : stateItemsRev state})
  modify' (\state -> state {stateItemsRev = stateItemsRev state <> before})

-- | The work of 'lowerFunctionGroup' on a state that holds only the items of
-- the group.
lowerFunctionGroupItems :: LowerEnv -> GrinFunction -> [GrinFunction] -> [GrinFunction] -> LowerM ()
lowerFunctionGroupItems env root members copies = do
  mapM_ (lowerFunction env) (root : members)
  copyFunctions <- if null copies then pure [] else lowerCopies env copies
  items <- gets stateItemsRev
  let rootSymbol = envSymbol env (grinFunctionName root)
      memberSymbols = map (envSymbol env . grinFunctionName) members
      memberSet = Set.fromList memberSymbols
      emitted = Map.fromList [(functionName function, function) | ItemFunction function <- items]
      grouped item = case item of
        ItemFunction function -> functionName function == rootSymbol || Set.member (functionName function) memberSet
        _ -> False
      namesMember item = not (Set.null (Set.intersection memberSet (itemSymbols item)))
      merged = do
        rootFunction <- Map.lookup rootSymbol emitted
        memberFunctions <- mapM (`Map.lookup` emitted) memberSymbols
        if any namesMember (filter (not . grouped) items)
          then Nothing
          else
            (if null copyFunctions then Nothing else mergeTailCallees rootFunction (memberFunctions <> copyFunctions))
              <|> mergeTailCallees rootFunction memberFunctions
  case merged of
    Nothing -> pure ()
    Just function ->
      modify' $ \state ->
        state
          { stateItemsRev =
              [ if isRoot item then ItemFunction (eliminateRedundantBlockParameters function) else item
              | item <- stateItemsRev state,
                not (isMember item)
              ]
          }
      where
        isRoot item = case item of
          ItemFunction candidate -> functionName candidate == rootSymbol
          _ -> False
        isMember item = case item of
          ItemFunction candidate -> Set.member (functionName candidate) memberSet
          _ -> False
  where
    itemSymbols item = case item of
      ItemFunction function ->
        Set.fromList
          ( concat
              [ [named | instruction <- blockInstructions block, Call named _ <- [instructionOperation instruction]]
                  <> [named | TailCall named _ <- [blockTerminator block]]
                  <> [named | OperandLiteral (LitSymbol named) <- blockOperands block]
              | block <- functionBlocks function
              ]
          )
      ItemData value -> Set.fromList [named | DataSymbol named _ <- dataFields value]
      _ -> Set.empty
    blockOperands block =
      concatMap (getConst . forOperationOperands (\value -> Const [value]) . instructionOperation) (blockInstructions block)
        <> getConst (forTerminatorOperands (\value -> Const [value]) (blockTerminator block))

-- | Lower functions that also stay apart, and return their Lir functions.
-- The items keep only the other items that the lowering emits, such as the
-- bitmaps that it emits first: the original functions are emitted by their
-- own lowering.
lowerCopies :: LowerEnv -> [GrinFunction] -> LowerM [Function]
lowerCopies env functions = do
  before <- gets stateItemsRev
  modify' (\state -> state {stateItemsRev = []})
  mapM_ (lowerFunction env) functions
  added <- gets stateItemsRev
  modify' (\state -> state {stateItemsRev = [item | item <- added, not (isFunction item)] <> before})
  pure (reverse [function | ItemFunction function <- added])
  where
    isFunction item = case item of
      ItemFunction _ -> True
      _ -> False

lowerFunction :: LowerEnv -> GrinFunction -> LowerM ()
lowerFunction env function = do
  let symbol = envSymbol env (grinFunctionName function)
  (context, contextParameters) <- freshContext
  setContext context
  originalParameters <- forM (grinFunctionParameters function) $ \var -> do
    lirVar <- fresh (varBase var)
    pure (var, lirVar, repType (grinVarRuntimeRep var))
  let direct = Map.lookup (grinFunctionName function) (envFrameEntries env)
      thunk = Map.lookup (grinFunctionName function) (envThunkEntries env)
  (entryParameters, parameters, frameReplay) <- case (direct, thunk) of
    (Nothing, Just count) -> do
      object <- fresh "thunk"
      beginBlock (Label "entry") []
      let (stored, rest) = splitAt count originalParameters
      loaded <- forM (zip [0 :: Int ..] stored) $ \(index, (var, _, ty)) -> do
        value <- loadSlot HeapRegion "stored" ty (OperandVar object) (toInteger (8 * (index + 1 + thunkOwnerWords (envThunkLayout env) count)))
        case typedOperand value of
          OperandVar name -> pure (var, name, ty)
          _ -> failWith (LowerUnsupportedExpression "thunk field has no variable")
      -- A thunk that updates itself also has its pointer as a parameter.
      let (self, supplied)
            | Map.member (grinFunctionName function) (envUpdatingThunks env),
              (var, _, ty) : others <- rest =
                ([(var, object, ty)], others)
            | otherwise = ([], rest)
      pure ((object, Ptr) : [(lirVar, ty) | (_, lirVar, ty) <- supplied], loaded <> self <> supplied, Nothing)
    (Nothing, Nothing) -> do
      beginBlock (Label "entry") []
      let ordered = inParameterOrder env (grinFunctionName function) originalParameters
      pure ([(lirVar, ty) | (_, lirVar, ty) <- ordered], ordered, Nothing)
    (Just count, _) -> do
      object <- fresh "frame"
      beginBlock (Label "entry") []
      let (stored, supplied) = splitAt count originalParameters
      loaded <- forM (zip [1 :: Int ..] stored) $ \(index, (var, _, ty)) -> do
        value <- loadSlot StackRegion "stored" ty (OperandVar object) (toInteger (8 * index))
        case typedOperand value of
          OperandVar name -> pure (var, name, ty)
          _ -> failWith (LowerUnsupportedExpression "frame field has no variable")
      let replayArguments =
            (OperandVar object, Ptr, True)
              : [(OperandVar lirVar, ty, isPointerRuntimeRep (grinVarRuntimeRep var)) | (var, lirVar, ty) <- supplied]
      pure
        ( (object, Ptr) : [(lirVar, ty) | (_, lirVar, ty) <- supplied],
          loaded <> supplied,
          Just (Replay symbol replayArguments (Just (OperandVar object, toInteger (8 * (count + 1)))))
        )
  when (moduleProfileCostCentres (envSettings env)) $
    storeCostCentreEntry (costCentreFunction (envContinuationFunctions env) (grinFunctionName function)) (profileContinuation env function [(var, lirVar) | (var, lirVar, _) <- parameters])
  let srt = maybe (OperandLiteral LitNull) (OperandLiteral . LitSymbol) (Map.lookup (grinFunctionName function) (envSrtSymbols env))
  roots <-
    case maximumRoots (grinFunctionBody function) of
      0 -> pure Nothing
      count -> Just . typedOperand <$> emitValue "roots" Ptr (StackAlloc (toInteger (8 * count)) (byteAlignment 8))
  foreignFrame <- if hasForeignCall needsForeignFrame (grinFunctionBody function) then Just . typedOperand <$> emitValue "foreign_frame" Ptr (StackAlloc 40 (byteAlignment 8)) else pure Nothing
  codeSlot <- if hasForeignCall needsCodeSlot (grinFunctionBody function) then Just . typedOperand <$> emitValue "function_pointer" Ptr (StackAlloc 8 (byteAlignment 8)) else pure Nothing
  compactResult <- if hasExpression isCompactResult (grinFunctionBody function) then Just . typedOperand <$> emitValue "compact_result" Ptr (StackAlloc 8 (byteAlignment 8)) else pure Nothing
  -- The count branches, and a backend needs each stack allocation in the
  -- entry block, so it comes after them.
  when (moduleTicky (envSettings env) && lowerUnitKind (envOptions env) == LibraryUnit) $
    countTickyEntry (grinFunctionName function)
  case (thunk, entryParameters, reverse entryParameters) of
    (Just count, (object, _) : _, (continuation, _) : _)
      | any ((`Set.member` freeExprVars (grinFunctionBody function)) . fst) (take count originalFields) ->
          checkThunkFields env (grinFunctionName function) (OperandVar object) $ do
            staleLabel <- freshLabel "thunk_stale"
            pure (staleLabel, beginColdBlock staleLabel [] >> evalWith HelperEvalSlow (OperandVar object) (OperandVar continuation))
      where
        originalFields = [(var, lirVar) | (var, lirVar, _) <- parameters]
    _ -> pure ()
  modifyUnit (\unit -> unit {unitFuzzPlaces = 0})
  countFuzzEdge env (grinFunctionName function)
  let ctx = FunctionCtx {ctxEnv = env, ctxFunctionName = grinFunctionName function, ctxSrt = srt, ctxRoots = roots, ctxCodeSlot = codeSlot, ctxCompactResult = compactResult, ctxForeignFrame = foreignFrame}
      valueEnv = Map.fromList [(var, Typed (OperandVar lirVar) ty) | (var, lirVar, ty) <- parameters]
      -- The fields of the thunk can go before the replay. An evaluation of
      -- the thunk by another capability or by the collector then gives the
      -- value.
      replay
        | Just _ <- thunk,
          isJust (envEnumeration env) =
            Replay enterThunkSymbol [(OperandVar lirVar, ty, True) | (lirVar, ty) <- entryParameters] Nothing
        | otherwise = Replay symbol [(OperandVar lirVar, ty, isPointerRuntimeRep (grinVarRuntimeRep var)) | (var, lirVar, ty) <- parameters] Nothing
      -- Without an enumeration, a body that takes its thunk directly cannot
      -- run again. See 'directThunkEntries'.
      replays = not (moduleFuzz (envSettings env)) && (isNothing thunk || isJust (envEnumeration env))
  -- A replay would count the edges of the function again, and the time of a
  -- collection would then change the counts. Thus code that counts edges
  -- continues after the collection.
  -- The capability has a limited number of slots for the arguments.
  let replayable current@(Replay _ arguments _) = if length arguments <= replayArgumentLimit then Just current else Nothing
  modify' (\state -> state {stateStackRoom = 0, stateReplay = if replays then replayable (fromMaybe replay frameReplay) else Nothing})
  compileExpr ctx valueEnv (grinFunctionBody function)
  modify' (\state -> state {stateContext = Nothing, stateReplay = Nothing, stateStackRoom = 0})
  finishFunction
    symbol
    (if lowerExposeFunctions (envOptions env) || grinFunctionName function `Set.member` envExportedFunctions env then Export else Internal)
    (contextParameters <> entryParameters)
    []
    AihcConvention
