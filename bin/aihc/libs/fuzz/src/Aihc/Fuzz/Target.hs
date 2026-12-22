-- | A program that the fuzzer runs many times.
--
-- The program has a fork server in its runtime. See @aihc_fuzz.c@. The
-- fuzzer writes the input to a file, asks the server for one run, and reads
-- the wait status of the run. The counters of the run are in shared memory.
module Aihc.Fuzz.Target
  ( TargetSpec (..),
    Target,
    withTarget,
    runTarget,
    targetCounters,
    targetRuns,
    RunStatus (..),
    Failure (..),
    FailureKind (..),
    failureSignature,
    failureHasMessage,
    renderFailureKind,
  )
where

import Aihc.Fuzz.Coverage (mapBytes)
import Control.Exception (bracket, bracketOnError)
import Control.Monad (forM_, unless, void, when)
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Char (isDigit)
import Data.Int (Int32)
import Data.IORef (IORef, modifyIORef', newIORef)
import Data.List (group)
import Data.Word (Word8)
import Foreign.C.Error (throwErrnoIf)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, sizeOf)
import System.Directory (doesDirectoryExist, getFileSize, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (getEnvironment)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (ReadMode), SeekMode (AbsoluteSeek), hClose, hFlush, hGetBuf, hPutChar, hSetBinaryMode, withBinaryFile)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFdSize, setFileSize, unionFileModes)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, fdSeek, fdToHandle, fdWriteBuf, openFd)
import System.Posix.Signals (sigKILL, signalProcessGroup)
import System.Posix.Temp (mkdtemp)
import System.Posix.Types (COff (..), Fd (..))
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getPid, proc, waitForProcess)

data TargetSpec = TargetSpec
  { targetProgram :: !FilePath,
    -- | The environment variables that a run of the program adds.
    targetEnvironment :: ![(String, String)],
    -- | The limit of the CPU time of one run, in milliseconds.
    targetTimeout :: !Int,
    -- | The limit of the heap of one run, in MiB.
    targetMemory :: !Int
  }

data Target = Target
  { targetSpec :: !TargetSpec,
    -- | The shared counters of the last run.
    targetCounters :: !(Ptr Word8),
    targetInput :: !Fd,
    targetErrors :: !FilePath,
    targetRequests :: !Handle,
    targetReplies :: !Handle,
    -- | The number of runs up to now.
    targetRuns :: !(IORef Int)
  }

data RunStatus
  = -- | The program stopped with exit code 0.
    RunPassed
  | RunFailed !Failure
  deriving (Eq, Show)

data Failure = Failure
  { failureKind :: !FailureKind,
    -- | The text that the program wrote to its standard error.
    failureErrors :: !ByteString
  }
  deriving (Eq, Show)

data FailureKind
  = FailureTimeout
  | FailureExit !Int
  | FailureSignal !Int
  deriving (Eq, Show)

renderFailureKind :: FailureKind -> String
renderFailureKind kind =
  case kind of
    FailureTimeout -> "timeout"
    FailureExit code -> "exit code " <> show code
    FailureSignal number -> "signal " <> show number

-- | The text that is the same for two failures of one defect: the kind and
-- the text of the standard error, with one mark for each number. A number
-- is often a position in the input.
failureSignature :: Failure -> String
failureSignature failure =
  renderFailureKind (failureKind failure) <> "\n" <> concatMap digits (group (map mark (BS8.unpack (failureErrors failure))))
  where
    mark character = if isDigit character then '#' else character
    digits text = if take 1 text == "#" then "#" else text

-- | Whether the text of the failure can identify its defect. A signal
-- usually gives no text. The text of a timeout is only what the program wrote
-- before the endless loop.
failureHasMessage :: Failure -> Bool
failureHasMessage failure = failureKind failure /= FailureTimeout && not (BS.null (failureErrors failure))

-- | Start the program and stop it after the action.
withTarget :: TargetSpec -> (Target -> IO a) -> IO a
withTarget spec action =
  bracket makeDirectory removeDirectoryRecursive $ \directory -> do
    -- The program appends to the file, so the fuzzer can empty it after a
    -- run. The new process closes the handle of this process.
    errors <- createFile WriteOnly (directory </> "stderr")
    closeFd errors
    bracket (createFile ReadWrite (directory </> "map") >>= mapCounters) (\counters -> munmap counters (fromIntegral mapBytes)) $ \counters ->
      bracket (createFile WriteOnly (directory </> "input")) closeFd $ \input ->
        bracket (startServer spec directory) stopServer $ \(requests, replies, _) -> do
          target <- Target spec counters input (directory </> "stderr") requests replies <$> newIORef 0
          hello <- readReply target
          when (hello /= helloWord) $
            serverError target "The program did not start the fork server"
          action target

-- | A new directory. On Linux, the memory file system keeps the counters
-- and the inputs away from the disk.
makeDirectory :: IO FilePath
makeDirectory = do
  shared <- doesDirectoryExist "/dev/shm"
  parent <- if shared then pure "/dev/shm" else getTemporaryDirectory
  mkdtemp (parent </> "aihc-fuzz-")

createFile :: OpenMode -> FilePath -> IO Fd
createFile mode path =
  openFd path mode defaultFileFlags {creat = Just (ownerReadMode `unionFileModes` ownerWriteMode), cloexec = True}

-- | Map the file of the counters, and close it.
mapCounters :: Fd -> IO (Ptr Word8)
mapCounters fd =
  bracket (pure fd) closeFd $ \(Fd descriptor) -> do
    setFdSize fd (fromIntegral mapBytes)
    throwErrnoIf (== nullPtr `plusPtr` (-1)) "mmap" (mmap nullPtr (fromIntegral mapBytes) protection mapShared descriptor 0)
  where
    -- PROT_READ and PROT_WRITE, and MAP_SHARED. They have these values on
    -- Linux and on macOS.
    protection = 3
    mapShared = 1

foreign import ccall unsafe "mmap"
  mmap :: Ptr Word8 -> CSize -> CInt -> CInt -> CInt -> COff -> IO (Ptr Word8)

foreign import ccall unsafe "munmap"
  munmap :: Ptr Word8 -> CSize -> IO CInt

type Server = (Handle, Handle, ProcessHandle)

-- | Start the program with its server. The program is not in the process
-- group of the terminal, so the interrupt key stops only the fuzzer. The
-- fuzzer then stops the program.
--
-- One capability makes the order of the edges the same in each run.
startServer :: TargetSpec -> FilePath -> IO Server
startServer spec directory = do
  inherited <- getEnvironment
  let added =
        [("AIHC_FUZZ_DIRECTORY", directory), ("AIHC_FUZZ_TIMEOUT_MS", show (targetTimeout spec))]
          <> targetEnvironment spec
      environment = added <> [entry | entry@(name, _) <- inherited, name `notElem` map fst added]
      arguments = ["+RTS", "-N1", "-M" <> show (targetMemory spec) <> "m", "-RTS"]
  bracketOnError (openFd (directory </> "stderr") WriteOnly defaultFileFlags {append = True, cloexec = True} >>= fdToHandle) hClose $ \errors -> do
    (requests, replies, _, process) <-
      createProcess
        (proc (targetProgram spec) arguments)
          { std_in = CreatePipe,
            std_out = CreatePipe,
            std_err = UseHandle errors,
            env = Just environment,
            create_group = True
          }
    case (requests, replies) of
      (Just requestHandle, Just replyHandle) -> do
        mapM_ (`hSetBinaryMode` True) [requestHandle, replyHandle]
        pure (requestHandle, replyHandle, process)
      _ -> ioError (userError "The process of the fork server has no pipes")

-- | Stop the server and its current run. The server is the leader of their
-- process group. The process has no number after it stopped.
stopServer :: Server -> IO ()
stopServer (requests, replies, process) = do
  leader <- getPid process
  forM_ leader (signalProcessGroup sigKILL)
  void (waitForProcess process)
  hClose requests
  hClose replies

-- | Run the program one time with the input. After the run, the counters
-- of the target are the counters of this run.
runTarget :: Target -> ByteString -> IO RunStatus
runTarget target input = do
  modifyIORef' (targetRuns target) (+ 1)
  _ <- fdSeek (targetInput target) AbsoluteSeek 0
  writeAll (targetInput target) input
  setFdSize (targetInput target) (fromIntegral (BS.length input))
  fillBytes (targetCounters target) 0 mapBytes
  hPutChar (targetRequests target) 'r'
  hFlush (targetRequests target)
  status <- readReply target
  errors <- takeErrors target
  pure $ case decodeStatus status of
    FailureExit 0 -> RunPassed
    kind -> RunFailed (Failure kind errors)

writeAll :: Fd -> ByteString -> IO ()
writeAll fd bytes =
  unless (BS.null bytes) $ do
    count <- unsafeUseAsCStringLen bytes (\(start, size) -> fdWriteBuf fd (castPtr start) (fromIntegral size))
    writeAll fd (BS.drop (fromIntegral count) bytes)

-- | The start of the standard error of the last run. The function empties
-- the file for the next run. A round keeps the text of each new failure, so
-- the text has a limit.
takeErrors :: Target -> IO ByteString
takeErrors target = do
  size <- getFileSize (targetErrors target)
  if size == 0
    then pure BS.empty
    else do
      errors <- withBinaryFile (targetErrors target) ReadMode (`BS.hGet` errorLimit)
      setFileSize (targetErrors target) 0
      pure errors

-- | The largest number of bytes of the standard error that a failure keeps.
errorLimit :: Int
errorLimit = 65536

-- | One word of the server.
readReply :: Target -> IO Int32
readReply target =
  alloca $ \buffer -> do
    let size = sizeOf (0 :: Int32)
    count <- hGetBuf (targetReplies target) buffer size
    if count == size
      then peek buffer
      else serverError target "The fork server of the program stopped"

serverError :: Target -> String -> IO a
serverError target message = do
  errors <- takeErrors target
  ioError (userError (message <> ": " <> targetProgram (targetSpec target) <> (if BS.null errors then "" else "\n" <> BS8.unpack errors)))

-- | @AIHC_FUZZ_HELLO@ of the runtime.
helloWord :: Int32
helloWord = 0x66757a7a

-- | The meaning of a wait status. The two timers of the server send SIGPROF
-- and SIGALRM. Linux and macOS have the same layout of the status and the
-- same numbers of the signals.
decodeStatus :: Int32 -> FailureKind
decodeStatus status
  | signal == 0 = FailureExit (fromIntegral ((status `shiftR` 8) .&. 255))
  | signal `elem` [14, 27] = FailureTimeout
  | otherwise = FailureSignal (fromIntegral signal)
  where
    signal = status .&. 127
