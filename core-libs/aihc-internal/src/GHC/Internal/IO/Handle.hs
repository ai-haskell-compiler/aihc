{-# LANGUAGE NamedFieldPuns #-}

-- | Handle operations.
module GHC.Internal.IO.Handle
  ( Handle,
    BufferMode (..),
    mkFileHandle,
    mkDuplexHandle,
    hFileSize,
    hSetFileSize,
    hIsEOF,
    isEOF,
    hLookAhead,
    hSetBuffering,
    hSetBinaryMode,
    hSetEncoding,
    hGetEncoding,
    hFlush,
    hFlushAll,
    hDuplicate,
    hDuplicateTo,
    hClose,
    hClose_help,
    LockMode (..),
    hLock,
    hTryLock,
    HandlePosition,
    HandlePosn (..),
    hGetPosn,
    hSetPosn,
    SeekMode (..),
    hSeek,
    hTell,
    hIsOpen,
    hIsClosed,
    hIsReadable,
    hIsWritable,
    hGetBuffering,
    hIsSeekable,
    hSetEcho,
    hIsTerminalDevice,
    hGetEcho,
    hWaitForInput,
    hGetChar,
    hGetLine,
    hGetContents,
    hGetContents',
    hPutChar,
    hPutStr,
    hGetBuf,
    hGetBufNonBlocking,
    hPutBuf,
    hPutBufNonBlocking,
    hShow,
    hSetNewlineMode,
    Newline (..),
    NewlineMode (..),
    nativeNewline,
    noNewlineTranslation,
    universalNewlineMode,
    nativeNewlineMode,
  )
where

import Data.Typeable.Internal (Typeable, cast)
import GHC.Internal.Base (Monad (..), String, ($), ($!), (++), (.))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (Bool (..), not)
import GHC.Internal.Data.Maybe (Maybe (..))
import GHC.Internal.Exception.Type (SomeException)
import GHC.Internal.IO (FilePath, IO, catchException, throwIO)
import GHC.Internal.IO.Buffer (Buffer (..), BufferState (..), newCharBuffer)
import GHC.Internal.IO.Encoding.Types (TextEncoding)
import GHC.Internal.IO.Encoding.UTF8 (utf8)
import GHC.Internal.IO.Handle.Internals
import GHC.Internal.IO.Handle.Read (fillIfEmpty)
import GHC.Internal.IO.Handle.Text (hGetBuf, hGetBufNonBlocking, hGetChar, hGetContents, hGetContents', hGetLine, hPutBuf, hPutBufNonBlocking, hPutChar, hPutStr, hWaitForInput)
import GHC.Internal.IO.StdHandles (stdin)
import GHC.Internal.IO.Types (BufferedIO, IODevice (..), IOErrorType (..), IOException (..), RawIO, SeekMode (..), ioException)
import GHC.Internal.IO.Types (Handle (..), Handle__ (..), HandleType (..), isReadableHandleType, isWritableHandleType, BufferMode (..), Newline (..), NewlineMode (..), nativeNewline, universalNewlineMode, noNewlineTranslation, nativeNewlineMode)
import GHC.Internal.IORef (readIORef, writeIORef)
import GHC.Internal.Integer (Integer)
import GHC.Internal.MVar (MVar, putMVar, takeMVar)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Show (Show (..), showString, shows)
import GHC.Types (Char)

-- ---------------------------------------------------------------------
-- Closing

-- | Flush and close the handle. A closed handle stays closed. A close
-- error reaches the caller with the handle in it.
hClose :: Handle -> IO ()
hClose handle@(FileHandle _ state) = do
  exception <- hClose' handle state
  maybeThrow exception
hClose handle@(DuplexHandle _ readSide writeSide) = do
  readException <- hClose' handle readSide
  writeException <- hClose' handle writeSide
  maybeThrow readException
  maybeThrow writeException

maybeThrow :: Maybe SomeException -> IO ()
maybeThrow Nothing = return ()
maybeThrow (Just exception) = throwIO exception

hClose' :: Handle -> MVar Handle__ -> IO (Maybe SomeException)
hClose' handle state = withHandle' "hClose" handle state hClose_help

-- ---------------------------------------------------------------------
-- Sizes and positions

-- | Flush the write buffer and return the size of the file of the handle.
-- It raises an error if the handle is closed or semi-closed.
hFileSize :: Handle -> IO Integer
hFileSize handle =
  withHandle_ "hFileSize" handle $ \handle_@Handle__ {haType, haDevice} ->
    case haType of
      ClosedHandle -> ioe_closedHandle
      SemiClosedHandle -> ioe_semiclosedHandle
      _ -> do
        flushWriteBuffer handle_
        getSize haDevice

-- | Flush the write buffer and set the size of the file of the handle.
-- It raises an error if the handle is closed or semi-closed.
hSetFileSize :: Handle -> Integer -> IO ()
hSetFileSize handle size =
  withHandle_ "hSetFileSize" handle $ \handle_@Handle__ {haType, haDevice} ->
    case haType of
      ClosedHandle -> ioe_closedHandle
      SemiClosedHandle -> ioe_semiclosedHandle
      _ -> do
        flushWriteBuffer handle_
        setSize haDevice size

-- | Return 'True' if the handle has no more input.
-- If the input buffer is empty, it reads from the device and can wait.
-- The handle must be readable.
hIsEOF :: Handle -> IO Bool
hIsEOF handle =
  wantReadableHandle_ "hIsEOF" handle $ \handle_ -> do
    flushCharReadBuffer handle_
    -- fillIfEmpty starts the fill at the start of the buffer. A fill at
    -- the end of a full buffer reads zero bytes, and zero is not the end
    -- of the input.
    filled <- fillIfEmpty handle_
    return (not filled)

-- | Do 'hIsEOF' on 'stdin'.
isEOF :: IO Bool
isEOF = hIsEOF stdin

-- | A position in the file of a handle.
type HandlePosition = Integer

-- | A handle with a position in its file.
-- Two values are equal if their positions are equal.
data HandlePosn = HandlePosn Handle HandlePosition

instance Eq HandlePosn where
  HandlePosn _ left == HandlePosn _ right = left == right

instance Show HandlePosn where
  showsPrec precedence (HandlePosn handle position) =
    showsPrec precedence handle . showString " at position " . shows position

-- | Get the current position of the handle, as given by 'hTell'.
hGetPosn :: Handle -> IO HandlePosn
hGetPosn handle = do
  position <- hTell handle
  return (HandlePosn handle position)

-- | Seek the handle of the value to the position of the value.
hSetPosn :: HandlePosn -> IO ()
hSetPosn (HandlePosn handle position) = hSeek handle AbsoluteSeek position

-- | Flush the buffer of the handle and move its position.
-- The mode tells what the offset is relative to.
-- The handle must be seekable.
hSeek :: Handle -> SeekMode -> Integer -> IO ()
hSeek handle mode offset =
  wantSeekableHandle "hSeek" handle $ \handle_@Handle__ {haDevice} -> do
    flushBuffer handle_
    _ <- seek haDevice mode offset
    return ()

-- | Get the current position of the handle in its file.
-- The position includes the bytes that are in the buffer.
-- The handle must be seekable.
hTell :: Handle -> IO Integer
hTell handle =
  wantSeekableHandle "hTell" handle $ \handle_@Handle__ {haDevice, haByteBuffer} -> do
    position <- tell haDevice
    buffer <- readIORef haByteBuffer
    let buffered = fromIntegral (bufR buffer - bufL buffer)
    return
      ( case bufState buffer of
          WriteBuffer -> position + buffered
          ReadBuffer -> position - buffered
      )

-- ---------------------------------------------------------------------
-- Buffering

-- | Set the buffer mode of the handle.
-- It raises an error if the handle is closed.
-- It also raises an error for a block size that is zero or less.
-- If the mode changes, it flushes the character buffer first.
hSetBuffering :: Handle -> BufferMode -> IO ()
hSetBuffering handle mode =
  withAllHandles__ "hSetBuffering" handle $ \handle_@Handle__ {haType, haBufferMode, haCharBuffer} ->
    case haType of
      ClosedHandle -> ioe_closedHandle
      _ ->
        case mode == haBufferMode of
          True -> return handle_
          False -> do
            case mode of
              BlockBuffering (Just size) | size <= 0 -> ioe_bufsiz size
              _ -> return ()
            flushCharBuffer handle_
            let state = initBufferState haType
            newBuffer <- newCharBuffer dEFAULT_CHAR_BUFFER_SIZE state
            writeIORef haCharBuffer $! newBuffer
            return handle_ {haBufferMode = mode}

-- | Get the buffer mode of the handle.
-- It raises an error if the handle is closed.
hGetBuffering :: Handle -> IO BufferMode
hGetBuffering handle =
  withHandle_ "hGetBuffering" handle $ \Handle__ {haType, haBufferMode} ->
    case haType of
      ClosedHandle -> ioe_closedHandle
      _ -> return haBufferMode

-- | As in GHC, binary mode removes the codec and the newline translation.
-- Then each byte is one character. Text mode gives back the locale
-- encoding, which is UTF-8, and the native newline mode.
hSetBinaryMode :: Handle -> Bool -> IO ()
hSetBinaryMode handle binary =
  withAllHandles__ "hSetBinaryMode" handle $ \handle_@Handle__ {haType} ->
    case haType of
      ClosedHandle -> ioe_closedHandle
      _ -> do
        flushCharBuffer handle_
        let (codec, NewlineMode input output) =
              case binary of
                True -> (Nothing, noNewlineTranslation)
                False -> (Just utf8, nativeNewlineMode)
        return handle_ {haCodec = codec, haInputNL = input, haOutputNL = output}

-- | Set the text encoding of the handle.
-- It flushes the character buffer first.
-- It raises an error if the handle is closed.
hSetEncoding :: Handle -> TextEncoding -> IO ()
hSetEncoding handle encoding =
  withAllHandles__ "hSetEncoding" handle $ \handle_@Handle__ {haType} ->
    case haType of
      ClosedHandle -> ioe_closedHandle
      _ -> do
        flushCharBuffer handle_
        return handle_ {haCodec = Just encoding}

-- | Get the text encoding of the handle.
-- The result is 'Nothing' if the handle is in binary mode.
-- It raises an error if the handle is closed.
hGetEncoding :: Handle -> IO (Maybe TextEncoding)
hGetEncoding handle =
  withHandle_ "hGetEncoding" handle $ \Handle__ {haType, haCodec} ->
    case haType of
      ClosedHandle -> ioe_closedHandle
      _ -> return haCodec

-- | Set the newline translation of the handle for input and for output.
-- It raises an error if the handle is closed.
hSetNewlineMode :: Handle -> NewlineMode -> IO ()
hSetNewlineMode handle (NewlineMode input output) =
  withAllHandles__ "hSetNewlineMode" handle $ \handle_@Handle__ {haType} ->
    case haType of
      ClosedHandle -> ioe_closedHandle
      _ -> return handle_ {haInputNL = input, haOutputNL = output}

-- | Write the buffered output of the handle to its device.
-- The handle must be writable.
hFlush :: Handle -> IO ()
hFlush handle = wantWritableHandle "hFlush" handle flushWriteBuffer

-- | Flush the buffers of the handle.
hFlushAll :: Handle -> IO ()
hFlushAll handle = withHandle_ "hFlushAll" handle flushBuffer

-- ---------------------------------------------------------------------
-- Duplication and locks

-- | Give a new handle for the open file of the handle. The new handle has
-- its own buffer and its own descriptor. The two handles share the file
-- position. Close the two handles independently.
hDuplicate :: Handle -> IO Handle
hDuplicate handle@(FileHandle path state) =
  withHandle_' "hDuplicate" handle state $ \handle_ ->
    dupHandle path Nothing handle_
hDuplicate handle@(DuplexHandle path readState writeState) = do
  writeVar <- withHandle_' "hDuplicate" handle writeState $ \handle_ -> do
    duplicate <- dupHandle path Nothing handle_
    return (handleState duplicate)
  readVar <- withHandle_' "hDuplicate" handle readState $ \handle_ -> do
    duplicate <- dupHandle path (Just writeVar) handle_
    return (handleState duplicate)
  return (DuplexHandle path readVar writeVar)

-- | The state of a handle with one side, or the read side of a duplex handle.
handleState :: Handle -> MVar Handle__
handleState (FileHandle _ state) = state
handleState (DuplexHandle _ state _) = state

-- | Flush the handle and make a new handle for a duplicate of its device.
-- The read side of a duplex handle uses the new device of the write side.
dupHandle :: FilePath -> Maybe (MVar Handle__) -> Handle__ -> IO Handle
dupHandle path otherSide handle_@Handle__ {haDevice, haType} =
  case haType of
    ClosedHandle -> ioe_closedHandle
    _ -> do
      flushBuffer handle_
      case otherSide of
        Nothing -> do
          device <- dup haDevice
          dupHandle_ device path otherSide handle_
        Just writeVar -> do
          writeSide <- takeMVar writeVar
          putMVar writeVar writeSide
          case writeSide of
            Handle__ {haDevice = device} -> dupHandle_ device path otherSide handle_

-- | Make a handle for the device with the type, the encoding, and the
-- newline mode of an existing handle.
dupHandle_ ::
  (RawIO dev, IODevice dev, BufferedIO dev, Typeable dev) =>
  dev ->
  FilePath ->
  Maybe (MVar Handle__) ->
  Handle__ ->
  IO Handle
dupHandle_ device path otherSide Handle__ {haType, haCodec, haInputNL, haOutputNL} =
  mkHandle device path haType True haCodec NewlineMode {inputNL = haInputNL, outputNL = haOutputNL} (Just handleFinalizer) otherSide

-- | Make the second handle refer to the open file of the first handle. The
-- second handle is flushed first, and the system closes its file.
hDuplicateTo :: Handle -> Handle -> IO ()
hDuplicateTo source@(FileHandle path sourceState) target@(FileHandle _ targetState) =
  withHandle__' "hDuplicateTo" target targetState $ \target_ -> do
    catchException (flushWriteBuffer target_) ignoreException
    withHandle_' "hDuplicateTo" source sourceState $ \source_ ->
      dupHandleTo path source Nothing target_ source_
hDuplicateTo source@(DuplexHandle path sourceRead sourceWrite) target@(DuplexHandle _ targetRead targetWrite) = do
  withHandle__' "hDuplicateTo" target targetWrite $ \target_ -> do
    catchException (flushWriteBuffer target_) ignoreException
    withHandle_' "hDuplicateTo" source sourceWrite $ \source_ ->
      dupHandleTo path source Nothing target_ source_
  withHandle__' "hDuplicateTo" target targetRead $ \target_ ->
    withHandle_' "hDuplicateTo" source sourceRead $ \source_ ->
      dupHandleTo path source (Just targetWrite) target_ source_
hDuplicateTo source _ = ioe_dupHandlesNotCompatible source

-- | A flush error of the target does not stop the duplication.
ignoreException :: SomeException -> IO ()
ignoreException _ = return ()

ioe_dupHandlesNotCompatible :: Handle -> IO a
ioe_dupHandlesNotCompatible handle =
  ioException (IOError (Just handle) IllegalOperation "hDuplicateTo" "handles are incompatible" Nothing Nothing)

-- | Give the new state of the target handle. The device of the target gets
-- the open file of the source device.
dupHandleTo :: FilePath -> Handle -> Maybe (MVar Handle__) -> Handle__ -> Handle__ -> IO Handle__
dupHandleTo path source otherSide Handle__ {haDevice = targetDevice} source_@Handle__ {haDevice = sourceDevice, haType} =
  case haType of
    ClosedHandle -> ioe_closedHandle
    _ -> do
      flushBuffer source_
      case cast targetDevice of
        Nothing -> ioe_dupHandlesNotCompatible source
        Just compatible -> do
          device <- dup2 sourceDevice compatible
          duplicate <- dupHandle_ device path otherSide source_
          takeMVar (handleState duplicate)

-- | The kind of a file lock.
data LockMode = SharedLock | ExclusiveLock

-- | Lock the file of the handle.
-- File locks are not available. This action always raises an
-- 'IOError' of type 'UnsupportedOperation'.
hLock :: Handle -> LockMode -> IO ()
hLock handle _ =
  withHandle_ "hLock" handle $ \_ ->
    ioException (IOError (Just handle) UnsupportedOperation "hLock" "file locks are not available" Nothing Nothing)

-- | Try to lock the file of the handle.
-- File locks are not available. This action always raises an
-- 'IOError' of type 'UnsupportedOperation'.
hTryLock :: Handle -> LockMode -> IO Bool
hTryLock handle _ =
  withHandle_ "hTryLock" handle $ \_ ->
    ioException (IOError (Just handle) UnsupportedOperation "hTryLock" "file locks are not available" Nothing Nothing)

-- ---------------------------------------------------------------------
-- Queries

-- | Return 'True' if the handle is neither closed nor semi-closed.
hIsOpen :: Handle -> IO Bool
hIsOpen handle =
  withHandle_ "hIsOpen" handle $ \Handle__ {haType} ->
    case haType of
      ClosedHandle -> return False
      SemiClosedHandle -> return False
      _ -> return True

-- | Return 'True' if the handle is closed.
hIsClosed :: Handle -> IO Bool
hIsClosed handle =
  withHandle_ "hIsClosed" handle $ \Handle__ {haType} ->
    case haType of
      ClosedHandle -> return True
      _ -> return False

-- | Return 'True' if the handle can read.
-- It raises an error if the handle is closed or semi-closed.
hIsReadable :: Handle -> IO Bool
hIsReadable DuplexHandle {} = return True
hIsReadable handle =
  withHandle_ "hIsReadable" handle $ \Handle__ {haType} ->
    case haType of
      ClosedHandle -> ioe_closedHandle
      SemiClosedHandle -> ioe_semiclosedHandle
      _ -> return (isReadableHandleType haType)

-- | Return 'True' if the handle can write.
-- It raises an error if the handle is closed or semi-closed.
hIsWritable :: Handle -> IO Bool
hIsWritable DuplexHandle {} = return True
hIsWritable handle =
  withHandle_ "hIsWritable" handle $ \Handle__ {haType} ->
    case haType of
      ClosedHandle -> ioe_closedHandle
      SemiClosedHandle -> ioe_semiclosedHandle
      _ -> return (isWritableHandleType haType)

-- | Return 'True' if the handle can seek.
-- An append handle always gives 'False'.
-- It raises an error if the handle is closed or semi-closed.
hIsSeekable :: Handle -> IO Bool
hIsSeekable handle =
  withHandle_ "hIsSeekable" handle $ \Handle__ {haType, haDevice} ->
    case haType of
      ClosedHandle -> ioe_closedHandle
      SemiClosedHandle -> ioe_semiclosedHandle
      AppendHandle -> return False
      _ -> isSeekable haDevice

-- | Turn the echo of input on or off for a handle on a terminal.
-- For a handle that is not on a terminal, it does nothing.
hSetEcho :: Handle -> Bool -> IO ()
hSetEcho handle on = do
  terminal <- hIsTerminalDevice handle
  case terminal of
    False -> return ()
    True ->
      withHandle_ "hSetEcho" handle $ \Handle__ {haType, haDevice} ->
        case haType of
          ClosedHandle -> ioe_closedHandle
          _ -> setEcho haDevice on

-- | Return 'True' if the echo of input is on for the handle.
-- For a handle that is not on a terminal, it returns 'False'.
hGetEcho :: Handle -> IO Bool
hGetEcho handle = do
  terminal <- hIsTerminalDevice handle
  case terminal of
    False -> return False
    True ->
      withHandle_ "hGetEcho" handle $ \Handle__ {haType, haDevice} ->
        case haType of
          ClosedHandle -> ioe_closedHandle
          _ -> getEcho haDevice

-- | Return 'True' if the handle is on a terminal.
-- It raises an error if the handle is closed.
hIsTerminalDevice :: Handle -> IO Bool
hIsTerminalDevice handle =
  withHandle_ "hIsTerminalDevice" handle $ \Handle__ {haType, haDevice} ->
    case haType of
      ClosedHandle -> ioe_closedHandle
      _ -> isTerminal haDevice

-- | A description of the handle state.
hShow :: Handle -> IO String
hShow handle@(FileHandle path state) = showHandle' path False handle state
hShow handle@(DuplexHandle path _ state) = showHandle' path True handle state

showHandle' :: String -> Bool -> Handle -> MVar Handle__ -> IO String
showHandle' path duplex handle state =
  withHandle_' "showHandle" handle state $ \Handle__ {haType, haBufferMode, haByteBuffer} -> do
    buffer <- readIORef haByteBuffer
    return
      ( "{loc="
          ++ path
          ++ ",type="
          ++ show haType
          ++ (case duplex of True -> ",duplex"; False -> "")
          ++ ",buffering="
          ++ show haBufferMode
          ++ ",bytes="
          ++ show (bufR buffer - bufL buffer)
          ++ "}"
      )

-- | The next character of a handle without consuming it.
hLookAhead :: Handle -> IO Char
hLookAhead handle = wantReadableHandle_ "hLookAhead" handle hLookAhead_
