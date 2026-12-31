-- | Run WebAssembly code in an instance that can take more code while it
-- lives.
--
-- An image is a core module that exports its memory, its function table,
-- and each symbol. A shared module is a position-independent module, which
-- "Aihc.Wasm.Lir" makes with the 'Aihc.Wasm.Lir.PositionIndependent' code
-- model. An engine has one instance of an image. It loads shared modules
-- into that instance, and each shared module can use the symbols of the
-- image and of the shared modules before it.
--
-- An engine sends commands as lines of text and reads the replies as lines
-- of text. 'lineEngine' makes an engine from two functions that send and
-- read the lines. 'withEngine' makes an engine that is a Node.js process
-- that runs @driver.mjs@. The instance has
-- no access to the host: the driver denies each import of the image, apart
-- from a clock that gives a fixed time. As an option, the instance can read
-- the files of one directory. It cannot write to that directory. As a
-- second option, the instance can write to its standard output and to its
-- standard error, and the engine gives the bytes to a function of the
-- caller.
--
-- A native engine is a native program that speaks the same protocol. It
-- runs the closures of a list, by index, and it has no sandbox. See
-- 'withNativeEngine'.
--
-- The native engine of the repl is a native program that loads code while
-- it lives. The compiler writes a native object for each input, and
-- 'loadNativeObject' puts the code of the object into the memory of the
-- program. No linker runs for an input. See 'withNativeReplEngine'.
module Aihc.Wasm.Engine
  ( Engine,
    EngineStream (..),
    EngineValue (..),
    lineEngine,
    engineGuestPath,
    nativeGuestPaths,
    nativeLoaderPath,
    nativeSpliceImagePath,
    engineNodeCommand,
    linkImage,
    linkSharedModule,
    withEngine,
    withOutputEngine,
    withNativeEngine,
    withNativeReplEngine,
    NativeLoader,
    newNativeLoader,
    findsProgramSymbols,
    loadNativeObject,
    loadNativeObjects,
    tryRunNativeClosure,
    loadSharedModule,
    callFunction,
    startGuest,
    guestIsRunning,
    runClosure,
    tryRunClosure,
    runIndexedClosure,
  )
where

import Aihc.DataFiles (getDataFileName)
import Aihc.Lir.Lower (LowerTarget (..), amd64Target, appleArm64Target, linuxArm64Target)
import Aihc.Native (readWasmClangProcessWithExitCode, renderLinkedGlobalSymbol, wasmClangCommand, wasmSysroot, wasmSysrootArchives)
import Aihc.Native.ChildOutput (forwardLines)
import Aihc.Native.Load (LinkedObject (..), LoadArchitecture (..), LoadFormat (..), LoadLayout (..), LoadObject (..), SectionAccess (..), layoutLoadObject, linkLoadObject, loadGlobalAddresses, loadUndefinedNames, readLoadObject)
import Aihc.Wasm.Engine.Protocol
import Control.Exception (bracket, onException)
import Control.Monad (forM, forM_, unless, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import Numeric (readHex, showHex)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (BufferMode (..), Handle, hClose, hFlush, hIsEOF, hSetBuffering)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, proc, readProcessWithExitCode, waitForProcess)

-- | The driver script that the Node.js process runs.
engineDriverPath :: IO FilePath
engineDriverPath = getDataFileName "wasm/driver.mjs"

-- | The source of the guest: the main module of an image that runs
-- closures. Build it with the image link to get such an image.
engineGuestPath :: IO FilePath
engineGuestPath = getDataFileName "wasm/Guest.hs"

-- | The source files of the native engine of the repl: the main module
-- and the C file of the protocol. Build them and 'nativeLoaderPath' as one
-- executable with the image link of a native target.
nativeGuestPaths :: IO (FilePath, FilePath)
nativeGuestPaths = (,) <$> getDataFileName "native/Guest.hs" <*> getDataFileName "native/aihc_repl_engine.c"

-- | The C file of the commands that load objects into a native engine.
-- The engine of the repl and the image of native splices have it.
nativeLoaderPath :: IO FilePath
nativeLoaderPath = getDataFileName "native/aihc_native_loader.c"

-- | The main module of the image of native splices. Build it and
-- 'nativeLoaderPath' as one executable with the image link of a native
-- target. The image runs the closures of loaded objects with the protocol
-- of @Aihc.TH.NativeEngine@.
nativeSpliceImagePath :: IO FilePath
nativeSpliceImagePath = getDataFileName "native/SpliceImage.hs"

-- | The Node.js command. @AIHC_NODE@ replaces the default command.
engineNodeCommand :: IO FilePath
engineNodeCommand = fromMaybe "node" <$> lookupEnv "AIHC_NODE"

-- | Link an image from objects and archives. The image contains each member
-- of each archive and exports each symbol, because a shared module can
-- refer to any of them. An undefined function becomes an import, which the
-- driver denies when the instance calls it. The arguments for the system
-- libraries of the packages follow the archives.
--
-- The image also gets the globals of 'taskGlobalsAssembly'.
linkImage :: FilePath -> [FilePath] -> [FilePath] -> [String] -> IO ()
linkImage output objects archives libraries = do
  sysroot <- wasmSysroot
  let globals = output <> ".globals.o"
  assembleTaskGlobals globals
  runLinker
    ( ["-m", "wasm32", "--no-entry", "--export-all", "--export=__stack_pointer", "--export-table", "--growable-table", "--import-undefined", "--extra-features=atomics"]
        <> objects
        <> [globals]
        <> ["--whole-archive"]
        <> archives
        <> ["--no-whole-archive"]
        <> libraries
        <> wasmSysrootArchives sysroot
        <> ["-o", output]
    )

-- | The globals that the task hook of the libc reads.
--
-- The libc of the sysroot keeps the thread-local storage and the stack of
-- each component model task. Its task hook reads @__tls_size@,
-- @__tls_align@, and @__init_stack_pointer@. Only a link with shared memory
-- or with cooperative threads makes these globals, and the image link uses
-- neither. An executable link removes the hook, because nothing calls it.
-- The image link exports each symbol, so it keeps the hook, and the link
-- fails with an undefined symbol. The linker takes the hook from the libc
-- when an object uses a thread function, such as @pthread_self@.
--
-- The engine has one task and never calls the hook. Thus, each global is
-- zero. Each definition is weak, so a global that the linker makes replaces
-- it. The hook also calls @__wasm_init_tls@ and @__wasm_set_tls_base@,
-- which become imports that the driver denies.
taskGlobalsAssembly :: String
taskGlobalsAssembly =
  unlines
    ( concat
        [ ["\t.globaltype\t" <> name <> ", i32, immutable", "\t.hidden\t" <> name, "\t.weak\t" <> name, name <> ":"]
        | name <- ["__tls_size", "__tls_align", "__init_stack_pointer"]
        ]
    )

-- | Assemble 'taskGlobalsAssembly' into an object at the path.
assembleTaskGlobals :: FilePath -> IO ()
assembleTaskGlobals object = do
  override <- lookupEnv "AIHC_WASM_CLANG"
  let (clang, targetArguments) = wasmClangCommand override
      source = object <> ".s"
  writeFile source taskGlobalsAssembly
  (exitCode, out, err) <- readWasmClangProcessWithExitCode clang (targetArguments <> ["-c", source, "-o", object])
  case exitCode of
    ExitSuccess -> pure ()
    ExitFailure _ -> ioError (userError ("clang failed (" <> show exitCode <> "): " <> if null err then out else err))

-- | Link position-independent objects and each member of the archives
-- into a shared module. Each symbol
-- that the objects do not define becomes an import, which the driver
-- supplies when it loads the module.
linkSharedModule :: FilePath -> [FilePath] -> [FilePath] -> IO ()
linkSharedModule output objects archives =
  runLinker (["-m", "wasm32", "-shared", "--experimental-pic", "--unresolved-symbols=import-dynamic", "--extra-features=atomics", "--no-entry"] <> objects <> ["--whole-archive"] <> archives <> ["--no-whole-archive", "-o", output])

runLinker :: [String] -> IO ()
runLinker arguments = do
  (exitCode, out, err) <- readProcessWithExitCode "wasm-ld" arguments ""
  case exitCode of
    ExitSuccess -> pure ()
    ExitFailure _ -> ioError (userError ("wasm-ld failed (" <> show exitCode <> "): " <> if null err then out else err))

-- | Start an engine with an instance of the image, run the action, and stop
-- the engine. If the second argument has a directory, the instance can read
-- the files in that directory, and a relative path starts at it.
--
-- The first argument gets each line that the process writes to its standard
-- error.
withEngine :: (String -> IO ()) -> Maybe FilePath -> FilePath -> (Engine -> IO value) -> IO value
withEngine = withEngineStreams Nothing . Just

-- | 'withEngine' for an instance that can write to its standard output and
-- to its standard error. The function gets the bytes of each write, in the
-- order of the writes, before the command that made them completes.
withOutputEngine :: (EngineStream -> ByteString -> IO ()) -> Maybe FilePath -> FilePath -> (Engine -> IO value) -> IO value
withOutputEngine write = withEngineStreams (Just write) Nothing

withEngineStreams :: Maybe (EngineStream -> ByteString -> IO ()) -> Maybe (String -> IO ()) -> Maybe FilePath -> FilePath -> (Engine -> IO value) -> IO value
withEngineStreams engineStreams writeError readable image action = do
  node <- engineNodeCommand
  driver <- engineDriverPath
  withEngineProcess engineStreams writeError (proc node ([driver, image] <> maybe [] pure readable <> ["--output" | isJust engineStreams])) action

-- | Start a native engine, run the action, and stop the engine. The
-- engine is a native program that gives the protocol of the driver to a
-- list of closures, such as a program that calls
-- @Aihc.TH.NativeEngine.serveSplices@. Run its closures with
-- 'runIndexedClosure'. The engine can also be an image that loads objects,
-- such as a program that calls @Aihc.TH.NativeEngine.serveLoaded@. Load
-- its objects with 'loadNativeObjects', and run its closures with
-- 'tryRunNativeClosure'. If the second argument has a directory, the program
-- runs in that directory.
--
-- The program has no sandbox: it has all the access of the user. The
-- function gets each line that the program writes to its standard error. A
-- splice program also writes its standard output there.
withNativeEngine :: (String -> IO ()) -> Maybe FilePath -> FilePath -> (Engine -> IO value) -> IO value
withNativeEngine writeError directory program = withEngineProcess Nothing (Just writeError) (proc program []) {cwd = directory}

-- | Start the native engine of the repl, run the action, and stop the
-- engine. The program is an image of the native guest of
-- 'nativeGuestPaths'. The function gets the bytes that the program writes
-- to its standard output and to its standard error. The program runs in
-- the current directory, and it has no sandbox.
withNativeReplEngine :: (EngineStream -> ByteString -> IO ()) -> FilePath -> (Engine -> IO value) -> IO value
withNativeReplEngine write program = withEngineProcess (Just write) Nothing (proc program [])

-- | The objects that a native engine loaded, and the addresses of their
-- global symbols.
data NativeLoader = NativeLoader
  { loaderEngine :: !Engine,
    loaderSymbols :: !(IORef (Map Text Word64)),
    -- | The distance from the symbol of a static object to the object. See
    -- 'lowerStaticPad'.
    loaderStaticPad :: !(IORef Word64)
  }

newNativeLoader :: Engine -> IO NativeLoader
newNativeLoader engine = NativeLoader engine <$> newIORef Map.empty <*> newIORef 0

-- | Whether a native engine finds the symbols of its program. The engine
-- finds them with @dlsym@, which reads the dynamic symbol table. A static
-- executable has no such table, so @dlsym@ finds no symbol there. The
-- function asks for a function that each engine with a loader has.
findsProgramSymbols :: Engine -> IO Bool
findsProgramSymbols engine = all (/= 0) <$> lookupSymbols engine ["aihc_native_loader_command"]

-- | Load the code of an object into the memory of a native engine. An
-- undefined symbol of the object is a global symbol of an object that the
-- engine loaded before, or a symbol of the program of the engine.
loadNativeObject :: NativeLoader -> FilePath -> IO ()
loadNativeObject loader path = loadNativeObjects loader [path]

-- | Load the code of a group of objects into the memory of a native
-- engine. An undefined symbol of an object is a global symbol of an object
-- of the group, a global symbol of an object that the engine loaded
-- before, or a symbol of the program of the engine. Thus the objects of the
-- group can refer to each other, also in a cycle, and their order has no
-- effect. A global symbol of the group replaces an earlier symbol with the
-- same name.
loadNativeObjects :: NativeLoader -> [FilePath] -> IO ()
loadNativeObjects loader paths = do
  placed <- forM paths $ \path -> do
    object <- either (failWith path . T.unpack) pure . readLoadObject =<< BS.readFile path
    let layout = layoutLoadObject object
    base <- readAddress =<< engineCommand engine ("allocate " <> BS8.pack (showHex (layoutSize layout) ""))
    pure (path, object, layout, base)
  known <- readIORef (loaderSymbols loader)
  let defined = Map.fromList [global | (_, object, layout, base) <- placed, global <- loadGlobalAddresses object layout base]
      visible = Map.union defined known
      missing = Set.toList (Set.fromList [name | (_, object, _, _) <- placed, name <- loadUndefinedNames object, Map.notMember name visible])
  found <- fmap concat (mapM (lookupSymbols engine) (chunks 256 missing))
  let program = Map.fromList [(name, address) | (name, address) <- zip missing found, address /= 0]
      symbols = Map.union visible program
  forM_ placed $ \(path, object, layout, base) -> do
    linked <- either (failWith path . T.unpack) pure (linkLoadObject object layout base (`Map.lookup` symbols))
    -- A line of the protocol has at most 64 KB of the block, as 128 KB of
    -- text.
    forM_ (zip [0 :: Int, 65536 ..] (chunkBytes 65536 (linkedBytes linked))) $ \(offset, bytes) ->
      unless (BS.all (== 0) bytes) $
        void (engineCommand engine ("write " <> BS8.pack (showHex (base + fromIntegral offset) "") <> " " <> encodeHexadecimal bytes))
    forM_ (layoutParts layout) $ \(offset, size, access) ->
      void (engineCommand engine (BS8.pack (unwords ["protect", showHex (base + offset) "", showHex size "", accessName access])))
  writeIORef (loaderSymbols loader) symbols
  forM_ placed $ \(_, object, _, _) -> writeIORef (loaderStaticPad loader) (staticPad (loadFormat object) (loadArchitecture object))
  where
    staticPad format architecture =
      fromInteger . lowerStaticPad $ case (format, architecture) of
        (LoadMachO, _) -> appleArm64Target
        (LoadElf, LoadArm64) -> linuxArm64Target
        (LoadElf, LoadAmd64) -> amd64Target
    engine = loaderEngine loader
    failWith path message = ioError (userError ("cannot load the object " <> path <> ": " <> message))
    accessName access =
      case access of
        AccessCode -> "rx"
        AccessReadOnly -> "r"
        AccessData -> "rw"
    chunks size items
      | null items = []
      | otherwise = take size items : chunks size (drop size items)
    chunkBytes size bytes
      | BS.null bytes = []
      | otherwise = BS.take size bytes : chunkBytes size (BS.drop size bytes)

-- | The address of each symbol of the program of the engine, or zero for a
-- symbol that the program does not have.
lookupSymbols :: Engine -> [Text] -> IO [Word64]
lookupSymbols _ [] = pure []
lookupSymbols engine names = do
  reply <- engineCommand engine ("symbols " <> BS8.unwords (map (encodeHexadecimal . TE.encodeUtf8) names))
  addresses <- mapM readAddress (BS8.words reply)
  unless (length addresses == length names) (ioError (userError "the engine gave a wrong number of symbol addresses"))
  pure addresses

readAddress :: ByteString -> IO Word64
readAddress text =
  case readHex (BS8.unpack (BS8.strip text)) of
    [(address, "")] -> pure address
    _ -> ioError (userError ("the engine gave the address " <> BS8.unpack text))

-- | Run a closure that a loaded object defines. The closure is the static
-- value of the type @IO ()@ that the package, the module, and the name
-- identify. The result has each message of the closure, or the text of
-- the exception of the closure.
--
-- The closure can send a request. The function gets the bytes of each
-- request and gives the bytes of the reply, as with 'tryRunClosure'.
tryRunNativeClosure :: NativeLoader -> (ByteString -> IO ByteString) -> Text -> Text -> Text -> IO (Either String [ByteString])
tryRunNativeClosure loader answer package moduleName name = do
  symbols <- readIORef (loaderSymbols loader)
  pad <- readIORef (loaderStaticPad loader)
  let symbol = renderLinkedGlobalSymbol (T.intercalate "\0" [package, moduleName, name])
  case Map.lookup symbol symbols of
    Just address -> tryRunAddress (loaderEngine loader) answer (address + pad)
    Nothing -> pure (Left ("unknown closure " <> T.unpack symbol))

-- | Start a process that speaks the protocol of the driver, run the
-- action, and stop the process. The process writes one reply when it is
-- ready.
--
-- The second argument gets each line of the standard error of the process.
-- Without it, the process has the standard error of the caller.
withEngineProcess :: Maybe (EngineStream -> ByteString -> IO ()) -> Maybe (String -> IO ()) -> CreateProcess -> (Engine -> IO value) -> IO value
withEngineProcess engineStreams writeError command action = bracket start stop (\(_, engine, _, _) -> action engine)
  where
    start = do
      (input, output, errors, process) <-
        createProcess command {std_in = CreatePipe, std_out = CreatePipe, std_err = maybe Inherit (const CreatePipe) writeError}
      waitErrors <- fromMaybe (pure (pure ())) (forwardLines <$> writeError <*> errors)
      case (input, output) of
        (Just input', Just output') -> do
          hSetBuffering input' LineBuffering
          let engine = byteLineEngine (sendLine input') (readLine output') engineStreams
          -- The driver writes one reply after it makes the instance.
          void (readReply engine) `onException` finish input' output' process waitErrors
          pure ((input', output'), engine, process, waitErrors)
        _ -> ioError (userError "the engine process has no pipes")
    stop :: ((Handle, Handle), Engine, ProcessHandle, IO ()) -> IO ()
    stop ((input', output'), _, process, waitErrors) = finish input' output' process waitErrors
    -- After an exception, the process can be in a write of a long reply
    -- that no one reads. Thus close its output before the wait. If not, the
    -- wait does not end.
    finish input' output' process waitErrors = do
      hClose input'
      hClose output'
      void (waitForProcess process)
      waitErrors
    readLine handle = do
      end <- hIsEOF handle
      if end then pure Nothing else Just <$> BS8.hGetLine handle
    -- The line and its line break go to the engine at once.
    sendLine handle line = BS8.hPut handle (line <> "\n") >> hFlush handle
