-- | The standard handles and the file open operations.
module GHC.IO.StdHandles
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

import Data.Bool (Bool (..))
import Data.Maybe (Maybe (..))
import GHC.IO (FilePath, IO, bracket, catchException)
import GHC.IO.Encoding (utf8)
import GHC.IO.FD qualified as FD
import GHC.IO.Handle.Internals (hClose_help, mkFileHandle, mkHandle, withHandle', withHandle__')
import GHC.IO.Handle.Types (BufferMode (..), Handle (..), HandleType (..), Handle__ (..), nativeNewlineMode, noNewlineTranslation)
import GHC.IO.IOMode (IOMode (..))
import GHC.IO.Unsafe (unsafePerformIO)
import GHC.Internal.Base (Monad (..), String, ($))
import GHC.Internal.IO.Types (IOException (..), ioError, ioe_unsupportedOperation)
import GHC.MVar (MVar)

-- The three standard handles are CAFs, so each one owns one MVar. GHC
-- gives a terminal line buffering. Here, stdout is always line buffered
-- and stderr is unbuffered.
stdin :: Handle
stdin = unsafePerformIO (mkHandle FD.stdin "<stdin>" ReadHandle True (Just utf8) nativeNewlineMode Nothing Nothing)
{-# NOINLINE stdin #-}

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

stderr :: Handle
stderr = unsafePerformIO (mkHandle FD.stderr "<stderr>" WriteHandle False (Just utf8) nativeNewlineMode Nothing Nothing)
{-# NOINLINE stderr #-}

openFile :: FilePath -> IOMode -> IO Handle
openFile path mode =
  renameOpen "openFile" path $ do
    (fd, _) <- FD.openFile path mode True
    mkFileHandle fd path mode (Just utf8) nativeNewlineMode

openBinaryFile :: FilePath -> IOMode -> IO Handle
openBinaryFile path mode =
  renameOpen "openBinaryFile" path $ do
    (fd, _) <- FD.openFile path mode True
    mkFileHandle fd path mode Nothing noNewlineTranslation

openFileBlocking :: FilePath -> IOMode -> IO Handle
openFileBlocking path mode =
  renameOpen "openFileBlocking" path $ do
    (fd, _) <- FD.openFile path mode False
    mkFileHandle fd path mode (Just utf8) nativeNewlineMode

-- | As in GHC, an error of the open names the function that the program
-- called, and the file. An error of the action does not change.
withFile :: FilePath -> IOMode -> (Handle -> IO r) -> IO r
withFile path mode = bracket (renameOpen "withFile" path (openFile path mode)) closeHandle

withBinaryFile :: FilePath -> IOMode -> (Handle -> IO r) -> IO r
withBinaryFile path mode = bracket (renameOpen "withBinaryFile" path (openBinaryFile path mode)) closeHandle

withFileBlocking :: FilePath -> IOMode -> (Handle -> IO r) -> IO r
withFileBlocking path mode = bracket (renameOpen "withFileBlocking" path (openFileBlocking path mode)) closeHandle

-- | Give an IO error of an open the name of the open function and the
-- file, as the GHC @addFilePathToIOError@ does.
renameOpen :: String -> FilePath -> IO a -> IO a
renameOpen function path action =
  catchException action (\exception -> ioError (exception {ioe_location = function, ioe_filename = Just path}))

-- | Close a file handle. "GHC.IO.Handle" imports this module, so the
-- close lives here.
closeHandle :: Handle -> IO ()
closeHandle handle@(FileHandle _ state) = do
  _ <- withHandle' "hClose" handle state hClose_help
  return ()
closeHandle DuplexHandle {} = ioe_unsupportedOperation
