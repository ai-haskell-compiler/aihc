{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The standard IO interface.
module GHC.Internal.System.IO
  ( IO,
    fixIO,
    FilePath,
    Handle,
    stdin,
    stdout,
    stderr,
    withFile,
    openFile,
    IOMode (..),
    hClose,
    readFile,
    readFile',
    writeFile,
    appendFile,
    hFileSize,
    hSetFileSize,
    hIsEOF,
    isEOF,
    BufferMode (..),
    hSetBuffering,
    hGetBuffering,
    hFlush,
    hGetPosn,
    hSetPosn,
    HandlePosn,
    hSeek,
    SeekMode (..),
    hTell,
    hIsOpen,
    hIsClosed,
    hIsReadable,
    hIsWritable,
    hIsSeekable,
    hIsTerminalDevice,
    hSetEcho,
    hGetEcho,
    hShow,
    hWaitForInput,
    hReady,
    hGetChar,
    hGetLine,
    hLookAhead,
    hGetContents,
    hGetContents',
    hPutChar,
    hPutStr,
    hPutStrLn,
    hPrint,
    interact,
    putChar,
    putStr,
    putStrLn,
    print,
    getChar,
    getLine,
    getContents,
    getContents',
    readIO,
    readLn,
    withBinaryFile,
    openBinaryFile,
    openTempFile,
    openBinaryTempFile,
    openTempFileWithDefaultPermissions,
    openBinaryTempFileWithDefaultPermissions,
    hSetBinaryMode,
    hPutBuf,
    hGetBuf,
    hGetBufSome,
    hPutBufNonBlocking,
    hGetBufNonBlocking,
    hSetEncoding,
    hGetEncoding,
    TextEncoding,
    latin1,
    utf8,
    utf8_bom,
    utf16,
    utf16le,
    utf16be,
    utf32,
    utf32le,
    utf32be,
    localeEncoding,
    char8,
    mkTextEncoding,
    hSetNewlineMode,
    Newline (..),
    nativeNewline,
    NewlineMode (..),
    noNewlineTranslation,
    universalNewlineMode,
    nativeNewlineMode,
  )
where

import GHC.Internal.Control.Monad.Fix (MonadFix (mfix))
import GHC.Internal.Data.Bits ((.|.))
import GHC.Internal.Data.IORef (IORef, atomicModifyIORef', newIORef)
import GHC.Internal.Data.List (break, elem, reverse)
import GHC.Internal.Data.Maybe (Maybe (..))
import GHC.Internal.Foreign.C.Error (eEXIST, eINTR, errnoToIOError, getErrno)
import GHC.Internal.Foreign.C.String (CString)
import GHC.Internal.Foreign.C.Types (CInt (..))
import GHC.Internal.IO (catch, mask_, onException, unsafePerformIO)
import GHC.Internal.IO.Encoding
  ( TextEncoding,
    char8,
    latin1,
    mkTextEncoding,
    utf16,
    utf16be,
    utf16le,
    utf32,
    utf32be,
    utf32le,
    utf8,
    utf8_bom,
  )
import GHC.Internal.Base (Monad (..), String, pure, (++))
import GHC.Internal.Char (Char (..))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (Bool (..), otherwise, (||))
import GHC.Internal.IO (FilePath, IO (..))
import GHC.Internal.IO.Handle
import GHC.Internal.IO.Handle.FD (fdToHandle')
import GHC.Internal.IO.Handle.Text (hGetBuf, hGetBufNonBlocking, hGetBufSome, hGetChar, hGetContents, hGetContents', hGetLine, hPutBuf, hPutBufNonBlocking, hPutChar, hPutStr, hPutStrLn, hWaitForInput)
import GHC.Internal.IO.Handle.Text (hGetChar, hGetContents, hGetLine, hPutStr)
import GHC.Internal.IO.IOMode (IOMode (..))
import GHC.Internal.IO.StdHandles (openBinaryFile, openFile, stderr, stdin, stdout, withBinaryFile, withFile)
import GHC.Internal.IO.Types (IOErrorType (..), IOException (..), ioError)
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Show (Show (..))
import GHC.Internal.System.Posix.Internals (c_getpid, c_unlink, o_CREAT, o_EXCL, o_RDWR, withFilePath)
import GHC.Internal.System.Posix.Types (CMode (..))
import GHC.Internal.Text.Read (read)

-- | Create a private temporary file with a read-write handle.
openTempFile :: FilePath -> String -> IO (FilePath, Handle)
openTempFile = openTempFile' "openTempFile" False 0o600

-- | Create a private temporary file in binary mode with a read-write handle.
openBinaryTempFile :: FilePath -> String -> IO (FilePath, Handle)
openBinaryTempFile = openTempFile' "openBinaryTempFile" True 0o600

-- | Apply the process umask to the default file permissions.
openTempFileWithDefaultPermissions :: FilePath -> String -> IO (FilePath, Handle)
openTempFileWithDefaultPermissions = openTempFile' "openTempFileWithDefaultPermissions" False 0o666

-- | Create a temporary file in binary mode with a read-write handle.
-- The process umask applies to the default file permissions.
openBinaryTempFileWithDefaultPermissions :: FilePath -> String -> IO (FilePath, Handle)
openBinaryTempFileWithDefaultPermissions = openTempFile' "openBinaryTempFileWithDefaultPermissions" True 0o666

openTempFile' :: String -> Bool -> CMode -> FilePath -> String -> IO (FilePath, Handle)
openTempFile' location binary permissions directory template
  | '/' `elem` template =
      ioError (IOError Nothing InvalidArgument location "template contains a path separator" Nothing (Just template))
  | otherwise = do
      process <- processName
      attempt process
  where
    (prefix, suffix) =
      case break (== '.') (reverse template) of
        (_, []) -> (template, "")
        (extension, '.' : rest) -> (reverse rest, '.' : reverse extension)
        _ -> (template, "")
    -- As GHC, add a separator only when the directory does not end with one.
    base = case reverse directory of
      [] -> ""
      '/' : _ -> directory
      _ -> directory ++ "/"
    -- Each attempt takes a new number from a counter of the process, as in
    -- GHC. Two threads thus do not try the same names in the same sequence.
    -- When a caller removes the file, a different caller cannot get its name.
    attempt :: String -> IO (FilePath, Handle)
    attempt process = do
      number <- atomicModifyIORef' tempCounter (\current -> (current + 1, current))
      let path = base ++ prefix ++ process ++ show number ++ suffix
      withFilePath path (create path process)
    create path process encoded =
      mask_
        ( do
            descriptor <- openTemporaryFile encoded (o_RDWR .|. o_CREAT .|. o_EXCL) permissions
            if descriptor < 0
              then do
                errno <- getErrno
                if errno == eEXIST || errno == eINTR
                  then attempt process
                  else ioError (errnoToIOError location errno Nothing (Just path))
              else do
                handle <-
                  fdToHandle' descriptor Nothing False path ReadWriteMode binary
                    `onException` ( do
                                      _ <- closeTemporaryFile descriptor
                                      _ <- c_unlink encoded
                                      pure ()
                                  )
                pure (path, handle)
        )

-- | The process identifier and a separator, as GHC puts in a temporary file
-- name. Two processes thus do not try the same names. A target without a
-- process identifier gives an empty name.
processName :: IO String
processName =
  (c_getpid >>= \pid -> pure (show pid ++ "-"))
    `catch` \(_ :: IOException) -> pure ""

-- | The number of the next temporary file name of the process.
tempCounter :: IORef Integer
tempCounter = unsafePerformIO (newIORef 0)
{-# NOINLINE tempCounter #-}

foreign import capi unsafe "fcntl.h open"
  openTemporaryFile :: CString -> CInt -> CMode -> IO CInt

foreign import capi unsafe "unistd.h close"
  closeTemporaryFile :: CInt -> IO CInt

-- | Check if the handle has input available.
-- It is 'hWaitForInput' with a wait time of 0.
hReady :: Handle -> IO Bool
hReady handle = hWaitForInput handle 0

-- | Write the 'show' text of the value and a newline to the handle.
hPrint :: (Show a) => Handle -> a -> IO ()
hPrint handle value = hPutStrLn handle (show value)

-- | Read the contents of 'stdin' as a string with 'hGetContents''.
getContents' :: IO String
getContents' = hGetContents' stdin

-- | Open the file for reading and read all of its contents as a string.
-- It reads the whole file before it returns.
readFile' :: FilePath -> IO String
readFile' path = withFile path ReadMode hGetContents'

-- | Run an 'IO' action that receives its own result.
-- It is 'mfix' for 'IO'.
fixIO :: (a -> IO a) -> IO a
fixIO = mfix

-- The runtime only has UTF-8, so the locale encoding is UTF-8.
-- | The text encoding of the locale.
-- It is always 'utf8'.
localeEncoding :: TextEncoding
localeEncoding = utf8

-- | Write one character to standard output.
putChar :: Char -> IO ()
putChar character = putStr [character]

-- | Write a string to standard output.
-- It does not add a newline.
putStr :: String -> IO ()
putStr = hPutStr stdout

-- | Write a string to standard output, then write a newline.
putStrLn :: String -> IO ()
putStrLn characters = do
  putStr characters
  putChar '\n'

-- | Write the 'show' text of a value to standard output, then write a newline.
print :: (Show a) => a -> IO ()
print value = putStrLn (show value)

-- | Read one character from standard input.
-- It fails with an IO error at the end of the input.
getChar :: IO Char
getChar = hGetChar stdin

-- | Read one line from standard input.
-- The result does not include the newline.
-- It fails with an IO error at the end of the input.
getLine :: IO String
getLine = hGetLine stdin

-- | Read all of standard input as a string.
-- The string is lazy, so the program reads the input when it needs it.
getContents :: IO String
getContents = hGetContents stdin

-- | Give all of standard input to a function and write the result to standard output.
-- The input is lazy.
interact :: (String -> String) -> IO ()
interact function = do
  input <- getContents
  putStr (function input)

-- | Read the contents of a file as a string.
-- It fails with an IO error if the file cannot be opened.
readFile :: FilePath -> IO String
readFile path = openFile path ReadMode >>= hGetContents

-- | Write a string to a file.
-- This replaces the old contents of the file.
-- It makes the file if the file does not exist.
writeFile :: FilePath -> String -> IO ()
writeFile path text = withFile path WriteMode (`hPutStr` text)

-- | Write a string at the end of a file.
-- It makes the file if the file does not exist.
appendFile :: FilePath -> String -> IO ()
appendFile path text = withFile path AppendMode (`hPutStr` text)

-- | Parse a value from a string with 'read'.
-- If the string does not parse, the program fails with an error when it uses the value.
readIO :: (Read a) => String -> IO a
readIO text = return (read text)

-- | Read one line from standard input and parse a value from it.
readLn :: (Read a) => IO a
readLn = getLine >>= readIO
