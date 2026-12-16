{-# LANGUAGE RankNTypes #-}

-- | Shared incremental conversion and object emission for native backends.
module Aihc.Native.Emit
  ( ObjectBackend (..),
    compileLirObjectWith,
    writeLirObjectWith,
    writeGrinObjectWith,
    writeGrinObjectPartsWith,
  )
where

import Aihc.Grin.Gc (GcGrinProgram)
import Aihc.Lir.Lint qualified as Lint
import Aihc.Lir.Lower qualified as Lower
import Aihc.Lir.Pretty (renderModule)
import Aihc.Lir.Syntax
import Aihc.Native.Lir
import Aihc.Native.Object (Image, Object, ObjectError, layoutObject, layoutObjectWith, mergeImages, newObject, sealFunction)
import Aihc.Native.ObjectWriter (withObjectWriter, writeObjectBytes)
import Aihc.Native.ObjectWriter qualified as ObjectWriter
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (modifyMVar, newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (forM, forM_, replicateM_, when)
import Control.Monad.ST (RealWorld, ST, runST, stToIO)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text.IO qualified as TIO
import System.IO (IOMode (WriteMode), withFile)

-- | The instruction encoder and object format are specific to each target.
data ObjectBackend statement register error = ObjectBackend
  { obNative :: !(NativeBackend statement register error),
    obLowerTarget :: !Lower.LowerTarget,
    obStatement :: !(forall s. Object s -> statement -> ST s (Either ObjectError ())),
    -- | Encode the image. The flag asks for a named symbol for each private
    -- function. An object format that writes each defined symbol can ignore
    -- it.
    obImage :: !(Bool -> Image -> Either ObjectError BL.ByteString),
    obError :: !(ObjectError -> error)
  }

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

-- | Consume each LIR item as GC-GRIN conversion completes it.
writeGrinObjectWith :: (Ord register, Show error) => ObjectBackend statement register error -> Bool -> Lower.ModuleSettings -> Maybe FilePath -> GcGrinProgram -> FilePath -> IO ()
{-# INLINEABLE writeGrinObjectWith #-}
writeGrinObjectWith backend lint settings dumpPath gcProgram path = do
  -- The optional declaration pass repeats conversion without retention of bodies.
  symbols <- if lint then declarations else pure Map.empty
  withDump $ \dump ->
    withObjectWriter debugSymbols path (obImage backend debugSymbols) $ \object -> do
      state <- newIORef (initialObjectState native)
      let output signatures item = do
            when lint (checkLint (Lint.lintItem symbols item))
            dump item
            current <- readIORef state
            next <- compileNativeItemTo native (writeStatement backend object) signatures item current >>= checked
            -- The state is evaluated before the store. See 'storeState'.
            storeState state next
            case item of
              ItemFunction _ -> seal object
              _ -> pure ()
      lowerItems output
      current <- readIORef state
      finishNativeTo native (writeStatement backend object) current >>= checked
      mapM_ (writeStatement backend object) (nbAfterObject native)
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

-- | 'writeGrinObjectWith' for a large module, on the given number of
-- threads. The lowering divides the module into parts (see
-- 'Lower.lowerModulePartsTo'). Each part goes to its own object in memory,
-- on the next free thread. Then the images of the parts join into one
-- object, in the order of the parts (see 'mergeImages'). Only the module
-- sets the parts, and the join keeps their order. Thus the object does not
-- depend on the number of threads.
--
-- The Lir dump holds the items of each part, in the order of the parts.
-- With a Lir lint, or with settings that 'Lower.lowerPartitionable'
-- refuses, this is 'writeGrinObjectWith'. These settings do not depend on
-- the number of threads either.
writeGrinObjectPartsWith :: (Ord register, Show error) => ObjectBackend statement register error -> Bool -> Lower.ModuleSettings -> Int -> Maybe FilePath -> GcGrinProgram -> FilePath -> IO ()
{-# INLINEABLE writeGrinObjectPartsWith #-}
writeGrinObjectPartsWith backend lint settings threads dumpPath gcProgram path
  | lint || not (Lower.lowerPartitionable settings) =
      writeGrinObjectWith backend lint settings dumpPath gcProgram path
  | otherwise = do
      let (parts, tables) = Lower.lowerModulePartsTo (obLowerTarget backend) settings gcProgram
      results <- runConcurrently threads [writePart (fmap (fmap Just) . part . output) | part <- parts]
      (tableImage, _, tableDump) <- writePart (fmap (fmap (const Nothing)) . tables [uses | (_, Just uses, _) <- results] . output)
      forM_ dumpPath $ \dump ->
        withFile dump WriteMode $ \handle ->
          mapM_ (mapM_ (TIO.hPutStrLn handle . renderModule . Module . pure)) ([partDump | (_, _, partDump) <- results] <> [tableDump])
      -- The join is evaluated in full, so the images of the parts are free
      -- before the object is written. The writer makes the bytes of the
      -- object as it writes them to the file.
      image <- either (ioError . userError . (path <>) . (": " <>) . show) pure (mergeImages debugSymbols ([partImage | (partImage, _, _) <- results] <> [tableImage]))
      bytes <- ObjectWriter.checked (obImage backend debugSymbols image)
      writeObjectBytes path bytes
  where
    native = obNative backend
    debugSymbols = Lower.moduleDebugSymbols settings
    -- One part: lower it into a new object, then lay the object out with
    -- the text of each private name, so that the join can find the names.
    -- With a dump, the part also keeps its items.
    writePart lowerPart = do
      object <- stToIO newObject
      state <- newIORef (initialObjectState native)
      dumped <- newIORef []
      value <- lowerPart (object, state, dumped) >>= either (\err -> ioError (userError (path <> ": " <> show err))) pure
      current <- readIORef state
      finishNativeTo native (writeStatement backend object) current >>= checked
      mapM_ (writeStatement backend object) (nbAfterObject native)
      image <- stToIO (layoutObjectWith True object) >>= ObjectWriter.checked
      items <- reverse <$> readIORef dumped
      pure (image, value, items)
    output (object, state, dumped) signatures item = do
      when (isJust dumpPath) (modifyIORef' dumped (item :))
      current <- readIORef state
      next <- compileNativeItemTo native (writeStatement backend object) signatures item current >>= checked
      storeState state next
      case item of
        ItemFunction _ -> seal object
        _ -> pure ()

-- | Run the actions on the given number of threads, each action on the
-- next free thread. The results keep the order of the actions. If an action
-- fails, the first failure in the order of the actions goes to the caller,
-- after all the actions end.
runConcurrently :: Int -> [IO value] -> IO [value]
runConcurrently threads actions = do
  results <- forM actions (const newEmptyMVar)
  queue <- newMVar (zip actions results)
  let worker = do
        next <- modifyMVar queue (\pending -> pure (drop 1 pending, take 1 pending))
        case next of
          [(action, result)] -> (try action >>= putMVar result) >> worker
          _ -> pure ()
  replicateM_ (max 1 (min threads (length actions))) (forkIO worker)
  outcomes <- mapM takeMVar results
  mapM (either (\err -> throwIO (err :: SomeException)) pure) outcomes

-- | Store the object state of the next item. The state is evaluated first.
-- A long compile of a module can find the reference in the shared heap of
-- the runtime. Then a store of a young thunk into it is an escape that the
-- runtime cannot copy. It stops all the capabilities for an escape
-- collection. With one such collection for each function of a large
-- module, the native stage of a module took minutes instead of seconds
-- with many capabilities.
storeState :: IORef ObjectState -> ObjectState -> IO ()
storeState state next = writeIORef state $! next

writeStatement :: ObjectBackend statement register error -> Object RealWorld -> statement -> IO ()
{-# INLINEABLE writeStatement #-}
writeStatement backend object statement = stToIO (obStatement backend object statement) >>= ObjectWriter.checked

seal :: Object RealWorld -> IO ()
seal object = stToIO (sealFunction object) >>= ObjectWriter.checked

checked :: (Show error) => Either error value -> IO value
checked = either (ioError . userError . show) pure
