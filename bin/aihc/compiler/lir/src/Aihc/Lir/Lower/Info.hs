{-# LANGUAGE OverloadedStrings #-}

-- | Info tables, enter stubs, static objects and static reference tables.
module Aihc.Lir.Lower.Info
  ( lowerInfo,
    lowerEnterStub,
    ContinuationSpec (..),
    continuationInfoItems,
    lowerStaticObject,
    nodeInfoSymbol,
    frameWord,
    programFrameWord,
    updateFrameWord,
    useSrt,
    lowerStaticReferenceTables,
    costCentreSymbol,
    replayInfo,
    isFrameNode,
    nodePayloadShift,
    isPartialConstructorNode,
    nodePointerTag,
    programInfosItem,
  )
where

import Aihc.Grin.Cps (ContinuationFrameKind (..), continuationFrameKindCode)
import Aihc.Grin.Gc (thunkOwnerWords, ThunkLayout (..))
import Aihc.Grin.Srt
import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (FrameWord (..), LowerError (..), LowerOptions (..), LowerTarget (..), ModuleSettings (..))
import Aihc.Lir.Lower.Layout (closurePointerTag, constructorPointerTag, enterStubSymbol, globalSymbol, headerPointerTag, infoAlignment, infoByteFieldLimit, infoConstructorIndexField, infoConstructorIndexLimit, infoFieldCountLimit, infoHasNext, normalizedLiteralInteger, objectKindNeedsEval, programInfosSymbol, replayArgumentSlot, replaySrtMarker, runtimeObjectClosure, updateFrameInfo)
import Aihc.Lir.Lower.Env (ConstructorStage (..), LowerEnv (..), RuntimeEnter (..), RuntimeInfo (..), RuntimeInfoKey (..))
import Aihc.Lir.Lower.Program (constructorStage, inPositions)
import Aihc.Lir.Lower.Monad (FunctionCtx (..), Helper (..), LowerM, Typed (..), UnitState (..), addrLiteralSymbol, beginBlock, coerce, contextOperands, contextTypes, emitItem, failWith, finishFunction, finishFunctionWith, fresh, freshContext, getsUnit, modifyUnit, pointerTagsM, referenceConstructorInfo, referenceGlobal, requireExternData, targetM, terminate, wordField)
import Aihc.Lir.Lower.BuildEnv (frameCode, updateFrameEntry)
import Aihc.Lir.Lower.Helper (helperShape, replayShapeName, requireHelper)
import Aihc.Lir.Lower.Object (loadSlot)
import Aihc.Lir.Lower.Transfer (enterParentFrame)
import Aihc.Lir.Syntax
import Control.Monad (forM, forM_, mfilter, unless, when, zipWithM)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | A data field with the pointer to the static object of a symbol. See
-- 'lowerStaticPad'.
staticPointerField :: LowerTarget -> Symbol -> DataField
staticPointerField target symbol = DataSymbol symbol (lowerStaticPad target)

-- | A pointer stored in an 8-byte slot of a static object.
slotPointerFields :: LowerTarget -> DataField -> [DataField]
slotPointerFields target field
  | lowerWordSize target == 8 = [field]
  | otherwise = [field, DataInt I32 0]

-- | The pointer bitmap one info table describes.
infoBitmap :: RuntimeInfo -> BS.ByteString
infoBitmap info = BS.pack [if isPointerRuntimeRep field then 1 else 0 | field <- infoLayout info]

-- | The array holding one pointer bitmap, emitted once per distinct bitmap.
--
-- Info tables share an array whenever their bitmaps agree, which is often:
-- the application stages of an arity-n constructor ask between them for every
-- prefix of one layout, and those prefixes repeat across every constructor
-- built the same way. Naming the arrays after the info tables that wanted
-- them would keep one array per stage, and each such name spells out the
-- mangled constructor name -- hundreds of bytes for a wide tuple, where the
-- symbol costs far more than the handful of bytes it points at.
internBitmap :: BS.ByteString -> LowerM (Maybe Symbol)
internBitmap bytes
  | BS.null bytes = pure Nothing
  | otherwise = do
      known <- getsUnit unitBitmaps
      case Map.lookup bytes known of
        Just symbol -> pure (Just symbol)
        Nothing -> do
          let symbol = Symbol ("aihc_lir_bitmap_" <> T.pack (show (Map.size known)))
          modifyUnit (\unit -> unit {unitBitmaps = Map.insert bytes symbol (unitBitmaps unit)})
          emitItem (ItemData (DataItem symbol Internal False 1 0 [DataBytes bytes]))
          pure (Just symbol)

lowerInfo :: RuntimeInfo -> LowerM ()
lowerInfo info = do
  target <- targetM
  let fields = infoFields info
      byte = DataInt I8 . toInteger
  when (length fields > infoFieldCountLimit) $
    failWith (LowerUnsupportedValue ("an object with more than 65535 fields: " <> unSymbol (infoSymbol info) <> T.pack (" (" <> show (length fields) <> " fields)") <> maybe "" ((" for " <>) . unSymbol . enterTarget) (infoEnter info)))
  when (infoRemainingArity info > infoByteFieldLimit) $
    failWith (LowerUnsupportedValue ("a function with more than 255 arguments: " <> unSymbol (infoSymbol info)))
  when (infoConstructorIndex info > infoConstructorIndexLimit) $
    failWith (LowerUnsupportedValue ("a data type with more than 65535 constructors: " <> unSymbol (infoSymbol info)))
  let hasNext = infoHasNext (infoObjectKind info) (infoRemainingArity info)
  when (maybe False (>= 2 ^ (8 * lowerWordSize target)) (infoDispatch info)) $
    failWith (LowerUnsupportedValue ("a program with too many info tables: " <> unSymbol (infoSymbol info)))
  when (isJust (infoNext info) && not hasNext) $
    failWith (LowerUnsupportedValue ("an info table with a next stage that its kind does not allow: " <> unSymbol (infoSymbol info)))
  bitmap <- internBitmap (infoBitmap info)
  entry <- case infoEnter info of
    Nothing | infoFrameKind info == Just ContinuationFrameForward, lowerFrameWord target == FrameWordCode -> Just <$> lowerForwardStub (infoSymbol info)
    enter -> traverse (enterFunction (infoSymbol info)) enter
  mapping <- getsUnit (moduleInfoTableMap . unitSettings)
  forM_ (infoSource info) $ \source ->
    when mapping $
      modifyUnit (\unit -> unit {unitInfoSources = (infoSymbol info, source) : unitInfoSources unit})
  profiling <- getsUnit (moduleProfileCostCentres . unitSettings)
  costCentre <- case infoCostCentre info of
    Just name | profiling, not hasNext -> Just <$> costCentreSymbol name
    _ -> pure Nothing
  emitItem
    ( ItemData
        DataItem
          { dataName = infoSymbol info,
            dataLinkage = infoLinkage info,
            dataMutable = False,
            dataAlignment = infoAlignment,
            dataTag = 0,
            dataFields =
              [ infoIdentity info,
                maybe DataNull (`DataSymbol` 0) bitmap,
                maybe (DataCode entry) (wordField target) (infoDispatch info),
                maybe DataNull (`DataSymbol` 0) (infoSrt info),
                DataInt I16 (toInteger (length fields)),
                byte (infoRemainingArity info),
                byte (continuationFrameKindCode (infoFrameKind info)),
                DataInt I8 (objectKindNeedsEval (infoObjectKind info)),
                byte (infoObjectKind info),
                DataInt I16 (infoConstructorIndexField (infoObjectKind info) (infoConstructorIndex info))
              ]
                <> [maybe DataNull (`DataSymbol` 0) (infoNext info) | hasNext]
                <> [DataSymbol symbol 0 | Just symbol <- [costCentre]]
          }
    )

-- | The function that enters one object: the code itself when the code
-- takes the object directly, and otherwise a stub of its own. The stub loads
-- the stored fields and calls the code directly. Thus an entry through the
-- info table is one indirect call, and each kind of object has its own
-- branch history.
enterFunction :: Symbol -> RuntimeEnter -> LowerM Symbol
enterFunction _ enter | enterDirect enter = pure (enterTarget enter)
enterFunction info enter = do
  let stub = enterStubSymbol info
  unless (enterPlaced enter) (lowerEnterStub stub enter)
  pure stub

-- | The code of a forward frame: it gives its values to the parent frame. The
-- parent is in the same stack chunk, because a chunk starts with a forward
-- frame of the runtime. See 'lowerForwardedValues'.
lowerForwardStub :: Symbol -> LowerM Symbol
lowerForwardStub info = do
  target <- targetM
  (context, contextParameters) <- freshContext
  frame <- fresh "frame"
  values <- forM (lowerForwardedValues target) $ \ty -> (`Typed` ty) . OperandVar <$> fresh "value"
  beginBlock (Label "entry") []
  parent <- loadSlot StackRegion "parent" Ptr (OperandVar frame) 8
  enterParentFrame context (typedOperand parent) values
  finishFunction stub Internal (contextParameters <> [(frame, Ptr)] <> [(var, ty) | Typed (OperandVar var) ty <- values]) [] AihcConvention
  pure stub
  where
    stub = enterStubSymbol info

-- | The dynamic entry of one enterable object. It loads the stored fields,
-- takes the supplied values as parameters, and tail-calls the code.
lowerEnterStub :: Symbol -> RuntimeEnter -> LowerM ()
lowerEnterStub stub enter = do
  (context, contextParameters) <- freshContext
  object <- fresh "object"
  continuation <- fresh "continuation"
  supplied <- forM (enterSupplied enter) $ \ty -> (,ty) <$> fresh "supplied"
  beginBlock (Label "entry") []
  stored <- forM (zip [0 :: Int ..] (enterStored enter)) $ \(index, ty) ->
    loadSlot AnyRegion "stored" ty (OperandVar object) (toInteger (8 * (index + 1 + enterStoredOffset enter)) - enterObjectTag enter)
  let values = stored <> [Typed (OperandVar object) Ptr | enterPassesObject enter] <> [Typed (OperandVar var) ty | (var, ty) <- supplied] <> [Typed (OperandVar continuation) Ptr | enterPassesContinuation enter]
      parameters = enterTargetParameters enter
  when (length parameters /= length values) $
    failWith (LowerUnsupportedExpression ("enter stub arity mismatch for " <> unSymbol (enterTarget enter) <> T.pack (": " <> show (length parameters) <> " parameters, " <> show (length (enterStored enter)) <> " stored, " <> show (length (enterSupplied enter)) <> " supplied, continuation " <> show (enterPassesContinuation enter))))
  arguments <- zipWithM coerce parameters values
  terminate (TailCall (enterTarget enter) (contextOperands context <> maybe id inPositions (enterTargetPositions enter) arguments))
  -- Frame entries need only the frame and the supplied values after the context.
  -- Without a conversion, the stub has only loads and one tail call, and the
  -- Lir passes find nothing to change.
  let finish = if parameters == map typedType values then finishFunctionWith id else finishFunction
  finish stub Internal (contextParameters <> [(object, Ptr)] <> [(continuation, Ptr) | enterPassesContinuation enter] <> supplied) [] AihcConvention

-- | A continuation object kind for an entry or a harness: the info table,
-- and the stub that enters the target function with the stored fields and
-- the supplied values. The target is always a function that the lowering
-- writes in Lir, not a GRIN function. Thus it has no 'ParameterPositions'.
data ContinuationSpec = ContinuationSpec
  { continuationInfo :: !Symbol,
    continuationTarget :: !Symbol,
    -- | Each stored field says whether it is a root.
    continuationStored :: ![(Type, Bool)],
    continuationSupplied :: ![Type],
    continuationFrame :: !ContinuationFrameKind
  }

continuationInfoItems :: ContinuationSpec -> LowerM ()
continuationInfoItems spec = do
  target <- targetM
  when (lowerFrameWord target == FrameWordCode) $
    modifyUnit (\unit -> unit {unitFrameTables = Map.insert (enterStubSymbol (continuationInfo spec)) (continuationInfo spec) (unitFrameTables unit)})
  lowerInfo info
  where
    storedTypes = map fst (continuationStored spec)
    stored = map storedRep (continuationStored spec)
    supplied = map typeRep (continuationSupplied spec)
    info =
      RuntimeInfo
        { infoSymbol = continuationInfo spec,
          infoLinkage = Internal,
          infoIdentity = DataCode (Just (continuationTarget spec)),
          infoFields = stored,
          infoLayout = stored <> supplied,
          infoRemainingArity = 1,
          infoNext = Nothing,
          infoDispatch = Nothing,
          infoEnter =
            Just
              RuntimeEnter
                { enterTarget = continuationTarget spec,
                  enterStoredOffset = 0,
                  enterStored = storedTypes,
                  enterObjectTag = 0,
                  enterSupplied = continuationSupplied spec,
                  enterTargetParameters = storedTypes <> continuationSupplied spec,
                  enterTargetPositions = Nothing,
                  enterPassesObject = False,
                  enterPassesContinuation = False,
                  enterDirect = False,
                  enterPlaced = False
                },
          infoFrameKind = Just (continuationFrame spec),
          infoObjectKind = runtimeObjectClosure,
          infoSrt = Nothing,
          infoConstructorIndex = 0,
          infoCostCentre = Nothing,
          infoSource = Nothing
        }
    -- Info tables carry pointer bitmaps, so recover a representation from
    -- the Lir type.
    typeRep ty = if ty == Ptr then BoxedRep Lifted else IntRep
    -- A stored Ptr that is not a root is an Addr#. The collector must not
    -- follow it.
    storedRep (ty, root)
      | root = BoxedRep Lifted
      | ty == Ptr = AddrRep
      | otherwise = IntRep

-- | A static object has the layout of a heap object: an 8-byte header slot
-- and 8-byte field slots. A pointer occupies the low bytes of its slot.
lowerStaticObject :: LowerEnv -> StaticObject -> LowerM ()
lowerStaticObject env object = do
  target <- targetM
  info <- nodeInfoSymbol env node
  let header = maybe (slotPointerFields target (DataSymbol info 0)) ((: []) . DataInt I64) (Map.lookup info (envHeaderWords env))
  fields <- concat <$> mapM (staticField target) (grinNodeFields node)
  tag <- nodePointerTag env node
  let applied = [DataInt I64 (toInteger (length (grinNodeFields node))) | isPartialConstructorNode node]
      -- An owner word of a static thunk starts as zero.
      owner = [DataZero (8 * toInteger ownerWords) | isThunk, let ownerWords = thunkOwnerWords (envThunkLayout env) (length (grinNodeFields node)), ownerWords /= 0]
      pad = [DataZero (lowerStaticPad target) | lowerStaticPad target /= 0]
  emitItem (ItemData (DataItem (globalSymbol (staticObjectName object)) linkage True 8 tag (pad <> header <> applied <> owner <> fields)))
  where
    node = staticObjectNode object
    -- A private object is named only from inside this object file, so give
    -- it internal linkage and let the assembler and the linker see that.
    linkage = case staticObjectVis object of
      GrinPub -> Export
      GrinPrivate -> Internal
    isThunk = case grinNodeTag node of
      GrinThunk {} -> True
      _ -> False
    staticField target value =
      case value of
        GrinVarValue var -> globalField target (grinVarName var)
        GrinGlobalValue name -> globalField target name
        GrinLitValue literal ->
          case literal of
            GrinLitAddr bytes -> do
              symbol <- addrLiteralSymbol env bytes
              pure (slotPointerFields target (DataSymbol symbol 0))
            _ -> maybe (failWith (LowerUnsupportedValue "string literal")) (pure . (: []) . DataInt I64) (normalizedLiteralInteger literal)
    globalField target name = do
      symbol <- referenceGlobal name
      pure (slotPointerFields target (staticPointerField target symbol))

nodeInfoSymbol :: LowerEnv -> GrinNode -> LowerM Symbol
nodeInfoSymbol env node =
  case grinNodeTag node of
    GrinConstructor name remaining -> lookupInfo (ConstructorRuntimeInfo name (constructorStage remaining))
    GrinClosure name _
      | name == grinUpdateFrameFunction -> updateFrameInfo <$ requireUpdateFrame
    GrinClosure name layouts -> lookupInfo (ClosureRuntimeInfo name fields layouts)
    GrinThunk name -> lookupInfo (ThunkRuntimeInfo name fields)
  where
    fields = map grinValueRuntimeRep (grinNodeFields node)
    lookupInfo key =
      case Map.lookup key (envInfoSymbols env) of
        Just symbol -> pure symbol
        Nothing ->
          case key of
            ConstructorRuntimeInfo name stage -> referenceConstructorInfo name stage
            ClosureRuntimeInfo name _ _ -> failWith (LowerMissingFunction name)
            ThunkRuntimeInfo name _ -> failWith (LowerMissingFunction name)

-- | The first word of a frame, from its info table and its code.
frameWord :: LowerTarget -> Symbol -> Symbol -> Typed
frameWord target info code = case lowerFrameWord target of
  FrameWordCode -> Typed (OperandLiteral (LitSymbol code)) Code
  FrameWordInfo -> Typed (OperandLiteral (LitSymbol info)) Ptr

-- | The first word of a frame of the program with the given info table.
programFrameWord :: LowerEnv -> Symbol -> Typed
programFrameWord env info = frameWord (lowerTarget (envOptions env)) info (frameCode env info)

-- | The first word of an update frame, which the runtime defines.
updateFrameWord :: LowerM Typed
updateFrameWord = do
  target <- targetM
  requireUpdateFrame
  pure (frameWord target updateFrameInfo updateFrameEntry)

requireUpdateFrame :: LowerM ()
requireUpdateFrame = do
  target <- targetM
  case lowerFrameWord target of
    FrameWordInfo -> requireExternData updateFrameInfo
    FrameWordCode -> modifyUnit $ \unit ->
      let signature = Signature (contextTypes <> [Ptr, Ptr]) [] AihcConvention
          add = Map.insertWith (\_ old -> old) updateFrameEntry signature
       in unit {unitExterns = add (unitExterns unit), unitCallSignatures = add (unitCallSignatures unit)}

-- | The table of the running function, which the code passes to the
-- runtime. Only a table that something names is emitted.
useSrt :: FunctionCtx -> LowerM Operand
useSrt ctx = do
  case ctxSrt ctx of
    OperandLiteral (LitSymbol symbol) -> modifyUnit (\unit -> unit {unitSrtUses = Set.insert symbol (unitSrtUses unit)})
    _ -> pure ()
  pure (ctxSrt ctx)

-- | Emit the static reference tables that the unit names: the table of an
-- info table, the table that a function passes to the runtime, and the
-- children of these tables. A function that only another unit calls, and
-- that never passes its table to the runtime, needs no table: the caller
-- names the public value of the function instead.
lowerStaticReferenceTables :: LowerEnv -> LowerM ()
lowerStaticReferenceTables env = do
  target <- targetM
  uses <- getsUnit unitSrtUses
  let tables = staticReferenceTables (envStaticReferences env)
      symbolTables = Map.fromList [(symbol, table) | (name, table) <- Map.toList tables, Just symbol <- [Map.lookup name (envSrtSymbols env)]]
      tableChildren table = [child | name' <- srtChildren table, Just child <- [Map.lookup name' (envSrtSymbols env)]]
      named = close Set.empty (Set.toList uses <> mapMaybe infoSrt (envInfos env))
      close seen pending =
        case pending of
          [] -> seen
          symbol : rest
            | Set.member symbol seen -> close seen rest
            | otherwise -> close (Set.insert symbol seen) (foldMap tableChildren (Map.lookup symbol symbolTables) <> rest)
  forM_ (Map.toList tables) $ \(name, table) ->
    forM_ (mfilter (`Set.member` named) (Map.lookup name (envSrtSymbols env))) $ \symbol -> do
      let children = [child | name' <- srtChildren table, Just child <- [Map.lookup name' (envSrtSymbols env)]]
      objects <- mapM referenceGlobal (srtObjects table)
      emitItem
        ( ItemData
            ( DataItem
                symbol
                Internal
                True
                (toInteger (lowerWordSize target))
                0
                -- The two counts are 32 bits wide, so they use one word on a
                -- 64-bit target. See struct AihcSrt in the runtime.
                ( [wordField target 0, DataInt I32 (toInteger (length objects)), DataInt I32 (toInteger (length children))]
                    <> map (staticPointerField target) objects
                    <> [DataSymbol child 0 | child <- children]
                )
            )
        )

-- | The descriptor of the cost centre of a function. The first use makes
-- the symbol, and 'lowerCostCentres' emits the data at the end of the unit.
costCentreSymbol :: FunctionName -> LowerM Symbol
costCentreSymbol name = do
  known <- getsUnit unitCostCentres
  case Map.lookup name known of
    Just symbol -> pure symbol
    Nothing -> do
      let symbol = Symbol ("aihc_cost_centre_" <> T.pack (show (Map.size known)))
      modifyUnit (\unit -> unit {unitCostCentres = Map.insert name symbol known})
      pure symbol

-- | The replay info table of an argument shape: a closure table whose fields
-- are the index of the continuation, the code, the static reference table,
-- and the arguments of the function. One table serves every function of the
-- shape in the unit. The closure keeps the code and the static objects of the
-- function alive while its thread does not run. No function owns the table, so
-- its identity is the helper that enters a function with the arguments in the
-- replay slots. The entry of the closure goes there. See
-- @aihc_lir_replay_enter@ in the runtime.
replayInfo :: [(Type, Bool)] -> LowerM Operand
replayInfo shape = do
  target <- targetM
  let symbol = Symbol ("aihc_lir_replay_info_" <> replayShapeName shape)
      byte = DataInt I8 . toInteger
  defined <- getsUnit unitDefined
  unless (Set.member symbol defined) $ do
    enter <- requireHelper (HelperReplayEntry (helperShape target (map fst shape)))
    entry <- requireHelper HelperReplayClosure
    requireExternData replaySrtMarker
    bitmap <- internBitmap (BS.pack (replicate (replayArgumentSlot - 1) 0 <> [if root then 1 else 0 | (_, root) <- shape]))
    emitItem
      ( ItemData
          DataItem
            { dataName = symbol,
              dataLinkage = Internal,
              dataMutable = False,
              dataAlignment = infoAlignment,
              dataTag = 0,
              dataFields =
                [ DataCode (Just enter),
                  maybe DataNull (`DataSymbol` 0) bitmap,
                  DataCode (Just entry),
                  DataSymbol replaySrtMarker 0,
                  DataInt I16 (toInteger (replayArgumentSlot - 1 + length shape)),
                  byte (1 :: Int),
                  byte (0 :: Int),
                  DataInt I8 (objectKindNeedsEval runtimeObjectClosure),
                  byte runtimeObjectClosure,
                  DataInt I16 (infoConstructorIndexField runtimeObjectClosure 0)
                ]
            }
      )
  pure (OperandLiteral (LitSymbol symbol))

-- | Whether a node is a continuation frame: a closure of a function that the
-- CPS pass made a continuation.
isFrameNode :: LowerEnv -> GrinNode -> Bool
isFrameNode env node =
  case grinNodeTag node of
    GrinClosure name _ -> name `Set.member` envContinuationFunctions env
    _ -> False

-- | The words before the first field of a node. An unsaturated constructor
-- spends field zero on its applied count. A thunk with an owner word spends
-- it on that word. The payload of each of them starts one slot later.
nodePayloadShift :: ThunkLayout -> GrinNodeTag -> Int -> Int
nodePayloadShift layout tag fields
  | isPartialConstructorNode (GrinNode tag []) = 1
  | GrinThunk {} <- tag = thunkOwnerWords layout fields
  | otherwise = 0

-- | An unsaturated constructor spends field zero on its applied count, so its
-- payload starts one slot later than every other object's.
isPartialConstructorNode :: GrinNode -> Bool
isPartialConstructorNode node =
  case grinNodeTag node of
    GrinConstructor _ remaining -> constructorStage remaining == PartialConstructor
    _ -> False

-- | The tag of each pointer to an object of a node. A thunk and a frame
-- have zero.
nodePointerTag :: LowerEnv -> GrinNode -> LowerM Integer
nodePointerTag env node = do
  tags <- pointerTagsM
  if not tags || isFrameNode env node
    then pure 0
    else case grinNodeTag node of
      GrinThunk {} -> pure 0
      GrinClosure (FunctionName name) [] -> failWith (LowerUnsupportedExpression ("a function closure wants no argument group: " <> name))
      GrinClosure _ layouts -> pure (closurePointerTag (length layouts))
      GrinConstructor name remaining
        | constructorStage remaining == PartialConstructor -> pure headerPointerTag
        | otherwise -> case Map.lookup name (envConstructorIndices env) of
            Just index -> pure (constructorPointerTag index)
            Nothing -> failWith (LowerUnsupportedExpression ("the unit does not know the index of the constructor " <> name))

programInfosItem :: LowerTarget -> [DataField] -> Item
programInfosItem target infos =
  ItemData (DataItem programInfosSymbol Export False (toInteger (lowerWordSize target)) 0 (wordField target (toInteger (length infos)) : infos))
