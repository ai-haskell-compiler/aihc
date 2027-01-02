{-# LANGUAGE RankNTypes #-}

-- | Shared incremental conversion and object emission for native backends.
module Aihc.Native.Emit
  ( ObjectBackend (..),
    NativeStep (..),
    NativeSteps,
    newNativeSteps,
    readNativeSteps,
    nativeStepName,
    compileLirObjectWith,
    writeLirObjectWith,
    writeGrinObjectWith,
    ModuleParts (..),
    largeModuleParts,
  )
where

import Aihc.Grin.Gc (GcGrinProgram)
import Aihc.Lir.Lint qualified as Lint
import Aihc.Lir.Lower qualified as Lower
import Aihc.Lir.Pretty (renderModule)
import Aihc.Lir.Shape (Shape (..), canonicalFunction, functionShape)
import Aihc.Lir.Syntax
import Aihc.Native.Lir
import Aihc.Native.Object (Image, Object, ObjectError, Template (..), captureTemplate, layoutObject, layoutObjectWith, mergeImages, newObject, placeTemplate, sealFunction)
import Aihc.Native.ObjectWriter (withObjectWriter, writeObjectBytes)
import Aihc.Native.ObjectWriter qualified as ObjectWriter
import Aihc.Native.Template (Compiled (..), Reference (..), TemplateCache, addTemplate, findTemplate)
import Aihc.Util.Parallel (shareCells)
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, swapMVar, takeMVar)
import Control.Exception (SomeAsyncException (..), evaluate, fromException, onException, throwIO, try)
import Control.Monad (forM, forM_, replicateM_, void, when)
import Control.Monad.ST (RealWorld, ST, runST, stToIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Array (listArray, (!))
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (mapAccumL, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Data.Word (Word64, Word8)
import System.IO (IOMode (WriteMode), withFile)

-- | The instruction encoder and object format are specific to each target.
data ObjectBackend statement register error = ObjectBackend
  { obNative :: !(NativeBackend statement register error),
    obLowerTarget :: !Lower.LowerTarget,
    -- | The number of the target. A 'TemplateCache' can hold the code of
    -- more than one target.
    obTarget :: !Word8,
    obStatement :: !(forall s. Object s -> statement -> ST s (Either ObjectError ())),
    -- | Encode the image. The flag asks for a named symbol for each private
    -- function. An object format that writes each defined symbol can ignore
    -- it.
    obImage :: !(Bool -> Image -> Either ObjectError BL.ByteString),
    obError :: !(ObjectError -> error)
  }

-- | A step of the native stage of one module. The steps of one item follow
-- each other, so the time of each step is the time between two clock reads.
-- A lazy value that a step makes and a later step reads adds its time to the
-- later step.
data NativeStep
  = -- | The conversion of GC-GRIN to Lir, with the Lir passes of the
    -- conversion. It is the time of 'Lower.lowerModuleTo' without the time
    -- of its consumer.
    StepLower
  | -- | The preparation of each Lir function, register allocation, and
    -- instruction selection.
    StepSelect
  | -- | The reload filter, and the encoding of each statement into the
    -- section buffers of the object.
    StepEncode
  | -- | The seal of each function: the relaxation of its branches and the
    -- resolution of its local labels.
    StepSeal
  | -- | The traps, the layout of the object, the join of the parts, and the
    -- write of the object file.
    StepFinish
  deriving (Eq, Ord, Enum, Bounded, Show)

nativeStepName :: NativeStep -> Text
nativeStepName step = case step of
  StepLower -> "lower"
  StepSelect -> "select"
  StepEncode -> "encode"
  StepSeal -> "seal"
  StepFinish -> "finish"

-- | The time of each native step, in the units of a clock that the caller
-- gives. The threads of 'writeGrinObjectParts' add to the same value.
data NativeSteps = NativeSteps !(IO Word64) !(IORef (Map.Map NativeStep Word64))

newNativeSteps :: IO Word64 -> IO NativeSteps
newNativeSteps clock = NativeSteps clock <$> newIORef Map.empty

readNativeSteps :: NativeSteps -> IO [(NativeStep, Word64)]
readNativeSteps (NativeSteps _ ref) = Map.toList <$> readIORef ref

-- | Run the action and add its time to the step. Without a clock, this is
-- the action.
timeStep :: Maybe NativeSteps -> NativeStep -> IO value -> IO value
timeStep Nothing _ action = action
timeStep (Just (NativeSteps clock ref)) step action = do
  started <- clock
  value <- action
  ended <- clock
  addStep ref step (ended - min ended started)
  pure value

addStep :: IORef (Map.Map NativeStep Word64) -> NativeStep -> Word64 -> IO ()
addStep ref step elapsed = atomicModifyIORef' ref (\times -> (Map.insertWith (+) step elapsed times, ()))

-- | Run the lowering and add its time to 'StepLower', without the time that
-- its consumer adds to the other steps. With parts on more than one thread,
-- the other threads also add to the other steps, so the time of the lowering
-- of a part comes from its own consumer only.
timeLowering :: Maybe NativeSteps -> IORef Word64 -> IO value -> IO value
timeLowering Nothing _ action = action
timeLowering (Just (NativeSteps clock ref)) consumed action = do
  started <- clock
  value <- action
  ended <- clock
  inner <- readIORef consumed
  let elapsed = ended - min ended started
  addStep ref StepLower (elapsed - min elapsed inner)
  pure value

-- | 'timeStep' that also adds the time to a counter of the consumer of one
-- lowering. See 'timeLowering'.
timeConsumer :: Maybe NativeSteps -> IORef Word64 -> NativeStep -> IO value -> IO value
timeConsumer Nothing _ _ action = action
timeConsumer (Just (NativeSteps clock ref)) consumed step action = do
  started <- clock
  value <- action
  ended <- clock
  let elapsed = ended - min ended started
  addStep ref step elapsed
  modifyIORef' consumed (+ elapsed)
  pure value

-- | Select one item, then encode its statements, with the time of each step.
-- The selection is evaluated before the first statement goes to the object.
--
-- With a cache, a function whose shape the build has compiled before gets a
-- copy of that machine code. The first function of a shape gets canonical
-- names, so its code depends on the shape only. Thus the object is the same
-- if the cache has the shape or not. A stub has its own fast path.
emitItem :: (Ord register, Show error) => Maybe NativeSteps -> IORef Word64 -> Maybe TemplateCache -> ObjectBackend statement register error -> Object RealWorld -> Map.Map Symbol Signature -> Item -> SelectionState statement -> IO (SelectionState statement)
{-# INLINEABLE emitItem #-}
emitItem steps consumed templates backend object signatures original current = case item of
  ItemFunction function
    | Just cache <- templates,
      not (isStub function) -> do
        shape <- timeConsumer steps consumed StepSelect (evaluate (functionShape (obTarget backend) signatures function))
        case shape of
          Nothing -> compile item
          Just known -> do
            found <- timeConsumer steps consumed StepSelect (findTemplate cache known)
            case found of
              Just compiled -> timeConsumer steps consumed StepEncode (place function (listArray (0, length (shapeSymbols known) - 1) (shapeSymbols known)) compiled)
              Nothing -> do
                next <- compile (ItemFunction (canonicalFunction known function))
                timeConsumer steps consumed StepEncode $ do
                  let references =
                        [(nbSymbol native symbol, ReferenceSymbol number) | (number, symbol) <- zip [0 ..] (shapeSymbols known)]
                          <> [(label, ReferenceTrap message) | (label, message) <- selectionTraps next]
                  stToIO (captureTemplate object (nbSymbol native (functionName function)) references) >>= mapM_ (\template -> addTemplate cache known (Compiled template (selectionTrapOrder next)))
                pure next
  _ -> compile item
  where
    native = obNative backend
    -- The shape has the replaced operations, so a template also holds the
    -- references to the functions that they call.
    item = case original of
      ItemFunction function -> ItemFunction (legalizeFunction native function)
      _ -> original
    compile selected = do
      (statements, next) <- timeConsumer steps consumed StepSelect (checked (selectNativeItem native signatures selected current))
      timeConsumer steps consumed StepEncode (mapM_ (writeStatement backend object) statements)
      case selected of
        ItemFunction _ -> timeConsumer steps consumed StepSeal (seal object)
        _ -> pure ()
      pure next
    place function symbols (Compiled template traps) = do
      mapM_ (writeStatement backend object) (functionPlace native function current)
      let numbered = foldl' (\state message -> snd (referenceTrap message state)) (releaseHeldJump current) traps
          (next, names) = mapAccumL name numbered (templateNames template)
          name state reference = case reference of
            ReferenceSymbol number -> (state, nbSymbol native (symbols ! number))
            ReferenceTrap message -> let (label, state') = referenceTrap message state in (state', label)
      stToIO (placeTemplate object template {templateNames = names}) >>= ObjectWriter.checked
      pure next

-- | Assemble a module into object bytes.
compileLirObjectWith :: (Ord register) => ObjectBackend statement register error -> Bool -> Module -> Either error BL.ByteString
{-# INLINEABLE compileLirObjectWith #-}
compileLirObjectWith backend lint lirModule = runST $ do
  object <- newObject
  result <- runExceptT (compileNativeTo lint (obNative backend) (ExceptT . obStatement backend object) (ExceptT (sealFunction object)) lirModule)
  case result of
    Left err -> pure (Left (obError backend err))
    Right (Left err) -> pure (Left err)
    Right (Right ()) -> objectResult . (>>= obImage backend False) <$> layoutObject object
  where
    objectResult = either (Left . obError backend) Right

-- | Write an object, assembling each statement as it is produced.
writeLirObjectWith :: (Ord register, Show error) => ObjectBackend statement register error -> Bool -> Module -> FilePath -> IO ()
{-# INLINEABLE writeLirObjectWith #-}
writeLirObjectWith backend lint lirModule path =
  withObjectWriter False path (obImage backend False) $ \object ->
    compileNativeTo lint (obNative backend) (writeStatement backend object) (seal object) lirModule >>= checked

-- | Write the object of a GC-GRIN program. With parts, a large module goes
-- to more than one thread. The object depends on the module only, not on
-- the threads.
writeGrinObjectWith :: (Ord register, Show error) => ObjectBackend statement register error -> Maybe ModuleParts -> Maybe NativeSteps -> Bool -> Lower.ModuleSettings -> Maybe FilePath -> GcGrinProgram -> FilePath -> IO ()
{-# INLINEABLE writeGrinObjectWith #-}
writeGrinObjectWith backend parts steps lint settings dumpPath gcProgram path =
  fromMaybe
    (writeWholeGrinObject backend (parts >>= modulePartsTemplates) steps lint settings dumpPath gcProgram path)
    (parts >>= \moduleParts -> writeGrinObjectParts backend steps lint settings moduleParts dumpPath gcProgram path)

-- | Consume each LIR item as GC-GRIN conversion completes it.
writeWholeGrinObject :: (Ord register, Show error) => ObjectBackend statement register error -> Maybe TemplateCache -> Maybe NativeSteps -> Bool -> Lower.ModuleSettings -> Maybe FilePath -> GcGrinProgram -> FilePath -> IO ()
{-# INLINEABLE writeWholeGrinObject #-}
writeWholeGrinObject backend templates steps lint settings dumpPath gcProgram path = do
  -- The optional declaration pass repeats conversion without retention of bodies.
  symbols <- if lint then declarations else pure Map.empty
  consumed <- newIORef 0
  finishStarted <- newIORef Nothing
  withDump $ \dump ->
    withObjectWriter debugSymbols path (obImage backend debugSymbols) $ \object -> do
      state <- newIORef (initialSelectionState native)
      let output signatures item = do
            when lint (checkLint (Lint.lintItem symbols item))
            dump item
            current <- readIORef state
            next <- emitItem steps consumed templates backend object signatures item current
            -- The state is evaluated before the store. See 'storeState'.
            storeState state next
      timeLowering steps consumed (lowerItems output)
      -- The finish step ends when the writer has written the object.
      forM_ steps (\(NativeSteps clock _) -> clock >>= writeIORef finishStarted . Just)
      current <- readIORef state
      finishNativeTo native (writeStatement backend object) current >>= checked
      mapM_ (writeStatement backend object) (nbAfterObject native)
  forM_ steps $ \(NativeSteps clock ref) ->
    readIORef finishStarted >>= mapM_ (\started -> clock >>= \ended -> addStep ref StepFinish (ended - min ended started))
  where
    native = obNative backend
    debugSymbols = Lower.moduleDebugSymbols settings
    -- The modules of a build compile in parallel, so each module lowers
    -- and emits its items on one thread. A producer thread and a consumer
    -- thread for each module moved each item between capabilities, and
    -- the shared object buffers became global objects.
    lowerItems output = Lower.lowerModuleTo (obLowerTarget backend) settings output gcProgram >>= checkedIn
    -- A lowering error names the object file, because the error itself
    -- does not name the module.
    checkedIn = either (\err -> ioError (userError (path <> ": " <> show err))) pure
    declarations = do
      items <- newIORef []
      references <- newIORef Set.empty
      let declaration item = case item of
            ItemFunction function -> ItemExternFunction (ExternFunction (functionName function) (functionSignature function))
            ItemData value -> ItemData value {dataFields = []}
            _ -> item
      let retain _ item =
            let value = declaration item
             in value `seq` modifyIORef' items (value :) >> modifyIORef' references (Set.union (Lint.itemDataReferences item))
      Lower.lowerModuleTo (obLowerTarget backend) settings retain gcProgram >>= checked
      declared <- reverse <$> readIORef items
      let (symbols, errors) = Lint.moduleSymbols (Module declared)
      checkLint errors
      readIORef references >>= checkLint . Lint.unreferencedDataErrors declared
      pure symbols
    checkLint [] = pure ()
    checkLint errors = checked (Left (nbLintErrors native errors))
    withDump action = case dumpPath of
      Nothing -> action (const (pure ()))
      Just dump -> withFile dump WriteMode $ \handle -> action (TIO.hPutStrLn handle . renderModule . Module . pure)

-- | How to write one module in parts.
data ModuleParts = ModuleParts
  { -- | The least GRIN code of a module that has parts.
    modulePartsLeastSize :: !Int,
    -- | The threads that write the parts. The calling thread is one of them.
    modulePartsThreads :: !Int,
    -- | Each additional thread writes a part in this action. The action can
    -- wait until the processor has no other work. The calling thread does
    -- not wait, so it can write all the parts alone.
    modulePartsSlot :: !(IO () -> IO ()),
    -- | The machine code of the functions that the build has compiled. The
    -- modules without parts use it too.
    modulePartsTemplates :: !(Maybe TemplateCache)
  }

-- | Write only a large module in parts.
largeModuleParts :: Int -> (IO () -> IO ()) -> Maybe TemplateCache -> ModuleParts
largeModuleParts = ModuleParts Lower.partitionedModuleSize

-- | 'writeWholeGrinObject' for a large module, on more than one thread. The
-- lowering divides the module into parts (see
-- 'Lower.lowerModulePartsTo'). Each part goes to its own object in memory,
-- on the next free thread. Then the images of the parts join into one
-- object, in the order of the parts (see 'mergeImages'). Only the module
-- sets the parts, and the join keeps their order. Thus the object does not
-- depend on the number of threads.
--
-- The Lir dump holds the items of each part, in the order of the parts.
-- For a small module, with a Lir lint, or with settings that
-- 'Lower.lowerPartitionable' refuses, there is no action, and the caller
-- uses 'writeWholeGrinObject'. These conditions do not depend on the number
-- of threads either.
writeGrinObjectParts :: (Ord register, Show error) => ObjectBackend statement register error -> Maybe NativeSteps -> Bool -> Lower.ModuleSettings -> ModuleParts -> Maybe FilePath -> GcGrinProgram -> FilePath -> Maybe (IO ())
{-# INLINEABLE writeGrinObjectParts #-}
writeGrinObjectParts backend steps lint settings moduleParts dumpPath gcProgram path
  | not lint,
    Lower.lowerPartitionable settings,
    Just (parts, tables) <- Lower.lowerModulePartsTo (modulePartsLeastSize moduleParts) (obLowerTarget backend) settings gcProgram = Just $ do
      results <- runConcurrently moduleParts [(size, writePart (fmap (fmap Just) . part . output)) | (size, part) <- parts]
      (tableImage, _, tableDump) <- writePart (fmap (fmap (const Nothing)) . tables [uses | (_, Just uses, _) <- results] . output)
      forM_ dumpPath $ \dump ->
        withFile dump WriteMode $ \handle ->
          mapM_ (mapM_ (TIO.hPutStrLn handle . renderModule . Module . pure)) ([partDump | (_, _, partDump) <- results] <> [tableDump])
      -- The join is evaluated in full, so the images of the parts are free
      -- before the object is written. The writer makes the bytes of the
      -- object as it writes them to the file.
      timeStep steps StepFinish $ do
        image <- either (ioError . userError . (path <>) . (": " <>) . show) pure (mergeImages debugSymbols ([partImage | (partImage, _, _) <- results] <> [tableImage]))
        bytes <- ObjectWriter.checked (obImage backend debugSymbols image)
        writeObjectBytes path bytes
  | otherwise = Nothing
  where
    native = obNative backend
    templates = modulePartsTemplates moduleParts
    debugSymbols = Lower.moduleDebugSymbols settings
    -- One part: lower it into a new object, then lay the object out with
    -- the text of each private name, so that the join can find the names.
    -- With a dump, the part also keeps its items.
    writePart lowerPart = do
      object <- stToIO newObject
      state <- newIORef (initialSelectionState native)
      dumped <- newIORef []
      consumed <- newIORef 0
      value <- timeLowering steps consumed (lowerPart (object, state, dumped, consumed)) >>= either (\err -> ioError (userError (path <> ": " <> show err))) pure
      timeStep steps StepFinish $ do
        current <- readIORef state
        finishNativeTo native (writeStatement backend object) current >>= checked
        mapM_ (writeStatement backend object) (nbAfterObject native)
        image <- stToIO (layoutObjectWith True object) >>= ObjectWriter.checked
        items <- reverse <$> readIORef dumped
        pure (image, value, items)
    output (object, state, dumped, consumed) signatures item = do
      when (isJust dumpPath) (modifyIORef' dumped (item :))
      current <- readIORef state
      next <- emitItem steps consumed templates backend object signatures item current
      storeState state next

-- | Run the actions on the threads of the parts, each action on the next
-- free thread. The action with the largest size starts first. Thus the
-- last actions are short, and the threads end at almost the same time.
-- The results keep the order of the actions. If an action
-- fails, the first failure in the order of the actions goes to the caller,
-- after all the actions end. An additional thread can still wait for its
-- slot then. It ends when it gets the slot, because no action is left.
--
-- An asynchronous exception of the calling thread, for example from a
-- cancelled build, is not a failure of the action that it interrupts. It
-- goes to the caller at once, and the additional threads start no more
-- actions.
runConcurrently :: ModuleParts -> [(Int, IO value)] -> IO [value]
runConcurrently moduleParts actions = do
  results <- forM actions (const newEmptyMVar)
  queue <- newMVar []
  shareCells (void (readMVar queue) >> mapM_ readMVar results)
  _ <- swapMVar queue [(action, result) | ((_, action), result) <- sortOn (Down . fst . fst) (zip actions results)]
  let runNext keep = do
        next <- modifyMVar queue (\pending -> pure (drop 1 pending, take 1 pending))
        forM_ next $ \(action, result) -> try action >>= keep >>= putMVar result
        pure (not (null next))
      worker = runNext rethrowAsync >>= \more -> when more worker
      helper = do
        more <- newIORef False
        modulePartsSlot moduleParts (runNext pure >>= writeIORef more)
        readIORef more >>= \again -> when again helper
  outcomes <-
    ( do
        replicateM_ (min (modulePartsThreads moduleParts) (length actions) - 1) (forkIO helper)
        worker
        mapM takeMVar results
      )
      `onException` modifyMVar_ queue (const (pure []))
  mapM (either throwIO pure) outcomes
  where
    rethrowAsync outcome = case outcome of
      Left err | Just (SomeAsyncException _) <- fromException err -> throwIO err
      _ -> pure outcome

-- | Store the object state of the next item. The state is evaluated first.
-- A long compile of a module can find the reference in the shared heap of
-- the runtime. Then a store of a young thunk into it is an escape that the
-- runtime cannot copy. It stops all the capabilities for an escape
-- collection. With one such collection for each function of a large
-- module, the native stage of a module took minutes instead of seconds
-- with many capabilities.
storeState :: IORef (SelectionState statement) -> SelectionState statement -> IO ()
storeState state next = writeIORef state $! next

writeStatement :: ObjectBackend statement register error -> Object RealWorld -> statement -> IO ()
{-# INLINEABLE writeStatement #-}
writeStatement backend object statement = stToIO (obStatement backend object statement) >>= ObjectWriter.checked

seal :: Object RealWorld -> IO ()
seal object = stToIO (sealFunction object) >>= ObjectWriter.checked

checked :: (Show error) => Either error value -> IO value
checked = either (ioError . userError . show) pure
