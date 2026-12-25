-- | The standard handles and the file open operations.
module GHC.Internal.IO.StdHandles
  ( stdin,
    stdout,
    stderr,
    openFile,
    openBinaryFile,
    openFileBlocking,
    withFile,
    withBinaryFile,
    withFileBlocking,
  )
where

import GHC.Internal.Base (Monad (..), String)
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Maybe (Maybe (..))
import GHC.Internal.Exception.Type (ExceptionWithContext (..))
import GHC.Internal.IO (FilePath, IO, bracket)
import GHC.Internal.IO.Encoding (utf8)
import GHC.Internal.IO.FD qualified as FD
import GHC.Internal.IO.Handle.Internals (hClose_help, mkFileHandle, mkHandle, withHandle', withHandle__')
import GHC.Internal.IO.IOMode (IOMode (..))
import GHC.Internal.IO.Throw (catchNoPropagate, rethrowIO)
import GHC.Internal.IO.Types (BufferMode (..), Handle (..), HandleType (..), Handle__ (..), nativeNewlineMode, noNewlineTranslation)
import GHC.Internal.IO.Types (IOException (..), ioe_unsupportedOperation)
import GHC.Internal.IO.Unsafe (unsafePerformIO)
import GHC.Internal.MVar (MVar)

-- The three standard handles are CAFs, so each one owns one MVar. GHC
-- gives a terminal line buffering. Here, stdout is always line buffered
-- and stderr is unbuffered.
-- | The standard input handle. It reads text in UTF-8.
stdin :: Handle
stdin = unsafePerformIO (mkHandle FD.stdin "<stdin>" ReadHandle True (Just utf8) nativeNewlineMode Nothing Nothing)
{-# NOINLINE stdin #-}

-- | The standard output handle. It writes text in UTF-8 and is line buffered.
stdout :: Handle
stdout =
  unsafePerformIO
    ( do
        handle <- mkHandle FD.stdout "<stdout>" WriteHandle True (Just utf8) nativeNewlineMode Nothing Nothing
        withHandle__' "stdout" handle (handleState handle) (\handle_ -> return handle_ {haBufferMode = LineBuffering})
        return handle
    )
{-# NOINLINE stdout #-}

handleState :: Handle -> MVar Handle__
handleState (FileHandle _ state) = state
handleState (DuplexHandle _ _ state) = state

-- | The standard error handle. It writes text in UTF-8 and is not buffered.
stderr :: Handle
stderr = unsafePerformIO (mkHandle FD.stderr "<stderr>" WriteHandle False (Just utf8) nativeNewlineMode Nothing Nothing)
{-# NOINLINE stderr #-}

-- | Open the file in the given mode as a text handle in UTF-8.
-- If the open fails, the error gets the file path and the name 'openFile'.
openFile :: FilePath -> IOMode -> IO Handle
openFile path mode = labelOpenError "openFile" path (openTextFile path mode)

-- | Open the file in the given mode as a binary handle.
-- The handle has no encoding and no newline translation.
openBinaryFile :: FilePath -> IOMode -> IO Handle
openBinaryFile path mode = labelOpenError "openBinaryFile" path (openByteFile path mode)

-- | Open the file as a text handle in UTF-8.
-- The flag that it gives to the open step has no effect in this runtime.
-- Thus it behaves like 'openFile', but it names itself in an error.
openFileBlocking :: FilePath -> IOMode -> IO Handle
openFileBlocking path mode = labelOpenError "openFileBlocking" path (openBlockingFile path mode)

-- GHC labels an error from the open step with the name of the function
-- that the program called. An error from the action is not labeled.
-- | Open the file as a text handle, run the function on it, and close it.
-- The handle closes also if the function raises an exception.
withFile :: FilePath -> IOMode -> (Handle -> IO r) -> IO r
withFile path mode = bracket (labelOpenError "withFile" path (openTextFile path mode)) closeHandle

-- | Open the file as a binary handle, run the function on it, and close it.
-- The handle closes also if the function raises an exception.
withBinaryFile :: FilePath -> IOMode -> (Handle -> IO r) -> IO r
withBinaryFile path mode = bracket (labelOpenError "withBinaryFile" path (openByteFile path mode)) closeHandle

-- | Like 'withFile', but it opens the file as 'openFileBlocking' does.
withFileBlocking :: FilePath -> IOMode -> (Handle -> IO r) -> IO r
withFileBlocking path mode = bracket (labelOpenError "withFileBlocking" path (openBlockingFile path mode)) closeHandle

openTextFile :: FilePath -> IOMode -> IO Handle
openTextFile path mode = do
  (fd, _) <- FD.openFile path mode True
  mkFileHandle fd path mode (Just utf8) nativeNewlineMode

openByteFile :: FilePath -> IOMode -> IO Handle
openByteFile path mode = do
  (fd, _) <- FD.openFile path mode True
  mkFileHandle fd path mode Nothing noNewlineTranslation

openBlockingFile :: FilePath -> IOMode -> IO Handle
openBlockingFile path mode = do
  (fd, _) <- FD.openFile path mode False
  mkFileHandle fd path mode (Just utf8) nativeNewlineMode

-- | Put the function name and the path into an IO error, as the GHC
-- function addFilePathToIOError does. The error keeps its context, thus
-- its backtrace stays the backtrace of the open step.
labelOpenError :: String -> FilePath -> IO Handle -> IO Handle
labelOpenError location path open =
  catchNoPropagate open (\(ExceptionWithContext context exception) -> rethrowIO (ExceptionWithContext context (exception {ioe_location = location, ioe_filename = Just path} :: IOException)))

-- | Close a file handle. "GHC.IO.Handle" imports this module, so the
-- close lives here.
closeHandle :: Handle -> IO ()
closeHandle handle@(FileHandle _ state) = do
  _ <- withHandle' "hClose" handle state hClose_help
  return ()
closeHandle DuplexHandle {} = ioe_unsupportedOperation
