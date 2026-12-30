{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NamedFieldPuns #-}

-- | The handle operations that the public handle modules share: the
-- locking wrappers, the buffer flushes, the handle constructors, and the
-- IO errors of the handle layer.
module GHC.Internal.IO.Handle.Internals
  ( withHandle,
    withHandle',
    withHandle_,
    withHandle_',
    withHandle__',
    withAllHandles__,
    wantWritableHandle,
    wantReadableHandle,
    wantReadableHandle_,
    wantSeekableHandle,
    mkHandle,
    mkFileHandle,
    mkFileHandleNoFinalizer,
    mkDuplexHandle,
    openTextEncoding,
    closeTextCodecs,
    initBufferState,
    dEFAULT_CHAR_BUFFER_SIZE,
    flushBuffer,
    flushWriteBuffer,
    flushCharReadBuffer,
    flushCharBuffer,
    flushByteReadBuffer,
    flushByteWriteBuffer,
    augmentIOError,
    ioe_closedHandle,
    ioe_semiclosedHandle,
    ioe_EOF,
    ioe_notReadable,
    ioe_notWritable,
    ioe_finalizedHandle,
    ioe_bufsiz,
    hClose_help,
    closeHandle,
    hLookAhead_,
    readTextDevice,
    HandleFinalizer,
    handleFinalizer,
    addHandleFinalizer,
    debugIO,
    traceIO,
  )
where

import Data.Typeable.Internal (Typeable)
import GHC.Internal.Char (chr)
import GHC.Internal.Data.Bool (Bool (..), (||))
import GHC.Internal.Data.Maybe (Maybe (..), isJust)
import GHC.Internal.Exception.Type (SomeException, someExceptionContext)
import GHC.Internal.IO (FilePath, IO, catchException, onException)
import GHC.Internal.IO.Buffer
  ( Buffer (..),
    BufferState (..),
    CharBuffer,
    RawBuffer,
    bufferElems,
    isEmptyBuffer,
    isFullCharBuffer,
    isWriteBuffer,
    newByteBuffer,
    RawCharBuffer,
    newCharBuffer,
    readCharBuf,
    readWord8Buf,
    writeCharBuf,
    writeWord8Buf,
  )
import GHC.Internal.Base (Monad (..), String, ($), ($!), (++))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Exception.Type (ExceptionWithContext (..))
import GHC.Internal.IO.Encoding.Types (TextEncoding)
import GHC.Internal.IO.Handle.Read (byteMode, characterBytes, fillIfEmpty, readChar)
import GHC.Internal.IO.IOMode (IOMode (..))
import GHC.Internal.IO.Throw (catchNoPropagate, rethrowIO)
import GHC.Internal.IO.Types qualified as Buffered (emptyWriteBuffer, flushWriteBuffer, newBuffer)
import GHC.Internal.IO.Types hiding (flushWriteBuffer)
import GHC.Internal.IO.Unsafe (unsafePerformIO)
import GHC.Internal.IORef (IORef, newIORef, readIORef, writeIORef)
import GHC.Internal.Int (Int)
import GHC.Internal.MVar (MVar, addMVarFinalizer, newMVar, putMVar, takeMVar)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Show (Show (..))
import GHC.Internal.Word (Word8)
import GHC.Types (Char)

-- ---------------------------------------------------------------------
-- Handle locking

-- | Run an action with the state of a handle. The action gives the new
-- state. An exception in the action restores the old state and gets the
-- handle and the operation name.
withHandle :: String -> Handle -> (Handle__ -> IO (Handle__, a)) -> IO a
withHandle function handle@(FileHandle _ state) action = withHandle' function handle state action
withHandle function handle@(DuplexHandle _ state _) action = withHandle' function handle state action

-- | Like 'withHandle', but the state variable is an argument.
-- The action gives the new state and a result.
-- If the action raises an exception, it puts the old state back.
withHandle' :: String -> Handle -> MVar Handle__ -> (Handle__ -> IO (Handle__, a)) -> IO a
withHandle' function handle state action = do
  old <- takeMVar state
  (new, result) <-
    catchNoPropagate
      (action old `onException` putMVar state old)
      (rethrowAugmented function handle)
  checkHandleInvariants new
  putMVar state new
  return result

-- | Run an action with the state of a handle.
-- The state does not change.
withHandle_ :: String -> Handle -> (Handle__ -> IO a) -> IO a
withHandle_ function handle@(FileHandle _ state) action = withHandle_' function handle state action
withHandle_ function handle@(DuplexHandle _ state _) action = withHandle_' function handle state action

-- | Like 'withHandle_', but the state variable is an argument.
withHandle_' :: String -> Handle -> MVar Handle__ -> (Handle__ -> IO a) -> IO a
withHandle_' function handle state action =
  withHandle' function handle state $ \handle_ -> do
    result <- action handle_
    return (handle_, result)

-- | Change the state of a handle with an action.
-- A duplex handle has two states. The action runs on the read state first
-- and then on the write state.
withAllHandles__ :: String -> Handle -> (Handle__ -> IO Handle__) -> IO ()
withAllHandles__ function handle@(FileHandle _ state) action = withHandle__' function handle state action
withAllHandles__ function handle@(DuplexHandle _ readSide writeSide) action = do
  withHandle__' function handle readSide action
  withHandle__' function handle writeSide action

-- | Like 'withAllHandles__' for one state variable that is an argument.
withHandle__' :: String -> Handle -> MVar Handle__ -> (Handle__ -> IO Handle__) -> IO ()
withHandle__' function handle state action =
  withHandle' function handle state $ \handle_ -> do
    new <- action handle_
    return (new, ())

-- | As in GHC 9.12, the error keeps its context, and it gets no new
-- backtrace.
rethrowAugmented :: String -> Handle -> ExceptionWithContext IOException -> IO a
rethrowAugmented function handle (ExceptionWithContext context exception) =
  rethrowIO (ExceptionWithContext context (augmentIOError exception function handle))

-- | Put the handle and the operation name into an IO error.
augmentIOError :: IOException -> String -> Handle -> IOException
augmentIOError exception function handle =
  exception {ioe_handle = Just handle, ioe_location = function, ioe_filename = Just (handlePath handle)}

handlePath :: Handle -> FilePath
handlePath (FileHandle path _) = path
handlePath (DuplexHandle path _ _) = path

-- ---------------------------------------------------------------------
-- Access checks

-- | Run an action with the state of a writable handle.
-- It raises an error if the handle is closed, semi-closed, or read only.
-- For a read-write handle, it first changes the buffers to write mode.
wantWritableHandle :: String -> Handle -> (Handle__ -> IO a) -> IO a
wantWritableHandle function handle@(FileHandle _ state) action = wantWritableHandle' function handle state action
wantWritableHandle function handle@(DuplexHandle _ _ state) action = wantWritableHandle' function handle state action

wantWritableHandle' :: String -> Handle -> MVar Handle__ -> (Handle__ -> IO a) -> IO a
wantWritableHandle' function handle state action =
  withHandle_' function handle state (checkWritableHandle action)

checkWritableHandle :: (Handle__ -> IO a) -> Handle__ -> IO a
checkWritableHandle action handle_@Handle__ {haType, haByteBuffer, haCharBuffer, haDevice} =
  case haType of
    ClosedHandle -> ioe_closedHandle
    SemiClosedHandle -> ioe_semiclosedHandle
    ReadHandle -> ioe_notWritable
    ReadWriteHandle -> do
      charBuffer <- readIORef haCharBuffer
      case isWriteBuffer charBuffer of
        True -> return ()
        False -> do
          flushCharReadBuffer handle_
          flushByteReadBuffer handle_
          charBuffer' <- readIORef haCharBuffer
          writeIORef haCharBuffer $! charBuffer' {bufState = WriteBuffer}
          byteBuffer <- readIORef haByteBuffer
          byteBuffer' <- Buffered.emptyWriteBuffer haDevice byteBuffer
          writeIORef haByteBuffer $! byteBuffer'
      action handle_
    _ -> action handle_

-- | Run an action with the state of a readable handle.
-- The action gives the new state and a result.
-- It raises an error if the handle is closed, semi-closed, or not readable.
wantReadableHandle :: String -> Handle -> (Handle__ -> IO (Handle__, a)) -> IO a
wantReadableHandle function handle action = withHandle function handle (checkReadableHandle action)

-- | Run an action with the state of a readable handle.
-- The state does not change.
-- It raises an error if the handle is closed, semi-closed, or not readable.
-- For a read-write handle, it first writes pending output and changes the
-- buffers to read mode.
wantReadableHandle_ :: String -> Handle -> (Handle__ -> IO a) -> IO a
wantReadableHandle_ function handle@(FileHandle _ state) action = wantReadableHandle' function handle state action
wantReadableHandle_ function handle@(DuplexHandle _ state _) action = wantReadableHandle' function handle state action

wantReadableHandle' :: String -> Handle -> MVar Handle__ -> (Handle__ -> IO a) -> IO a
wantReadableHandle' function handle state action =
  withHandle_' function handle state (checkReadableHandle action)

checkReadableHandle :: (Handle__ -> IO a) -> Handle__ -> IO a
checkReadableHandle action handle_@Handle__ {haType, haByteBuffer, haCharBuffer} =
  case haType of
    ClosedHandle -> ioe_closedHandle
    SemiClosedHandle -> ioe_semiclosedHandle
    AppendHandle -> ioe_notReadable
    WriteHandle -> ioe_notReadable
    ReadWriteHandle -> do
      byteBuffer <- readIORef haByteBuffer
      case isWriteBuffer byteBuffer of
        False -> return ()
        True -> do
          case bufR byteBuffer > bufL byteBuffer of
            True -> flushWriteBuffer handle_
            False -> return ()
          charBuffer <- readIORef haCharBuffer
          writeIORef haCharBuffer $! charBuffer {bufState = ReadBuffer}
          byteBuffer' <- readIORef haByteBuffer
          writeIORef haByteBuffer $! byteBuffer' {bufState = ReadBuffer}
      action handle_
    _ -> action handle_

-- | Run an action with the state of a seekable handle.
-- It raises an error if the handle is a duplex handle, closed, semi-closed,
-- or an append handle. It also raises an error if the device cannot seek.
wantSeekableHandle :: String -> Handle -> (Handle__ -> IO a) -> IO a
wantSeekableHandle function handle@DuplexHandle {} _ =
  ioException (IOError (Just handle) IllegalOperation function "handle is not seekable" Nothing Nothing)
wantSeekableHandle function handle@(FileHandle _ state) action =
  withHandle_' function handle state (checkSeekableHandle action)

checkSeekableHandle :: (Handle__ -> IO a) -> Handle__ -> IO a
checkSeekableHandle action handle_@Handle__ {haType, haDevice} =
  case haType of
    ClosedHandle -> ioe_closedHandle
    SemiClosedHandle -> ioe_semiclosedHandle
    AppendHandle -> ioe_notSeekable
    _ -> do
      seekable <- isSeekable haDevice
      case seekable of
        True -> action handle_
        False -> ioe_notSeekable

-- ---------------------------------------------------------------------
-- Errors

-- | Each of these actions raises an 'IOException' with no handle.
-- The type is 'EOF' for 'ioe_EOF'. It is 'IllegalOperation' for the others.
ioe_closedHandle, ioe_semiclosedHandle, ioe_EOF, ioe_notReadable, ioe_notWritable, ioe_notSeekable, ioe_finalizedHandle :: IO a
ioe_closedHandle = ioException (IOError Nothing IllegalOperation "" "handle is closed" Nothing Nothing)
ioe_semiclosedHandle = ioException (IOError Nothing IllegalOperation "" "handle is semi-closed" Nothing Nothing)
ioe_EOF = ioException (IOError Nothing EOF "" "" Nothing Nothing)
ioe_notReadable = ioException (IOError Nothing IllegalOperation "" "handle is not open for reading" Nothing Nothing)
ioe_notWritable = ioException (IOError Nothing IllegalOperation "" "handle is not open for writing" Nothing Nothing)
ioe_notSeekable = ioException (IOError Nothing IllegalOperation "" "handle is not seekable" Nothing Nothing)
ioe_finalizedHandle = ioException (IOError Nothing IllegalOperation "" "handle is finalized" Nothing Nothing)

-- | Raise an 'InvalidArgument' error for 'hSetBuffering' that gives the illegal buffer size.
ioe_bufsiz :: Int -> IO a
ioe_bufsiz size =
  ioException (IOError Nothing InvalidArgument "hSetBuffering" ("illegal buffer size " ++ show size) Nothing Nothing)

-- ---------------------------------------------------------------------
-- Buffers

-- | Write the buffered bytes to the device and drop the buffered
-- characters.
flushBuffer :: Handle__ -> IO ()
flushBuffer handle_@Handle__ {haCharBuffer} = do
  charBuffer <- readIORef haCharBuffer
  case bufState charBuffer of
    ReadBuffer -> do
      flushCharReadBuffer handle_
      flushByteReadBuffer handle_
    WriteBuffer -> flushByteWriteBuffer handle_

-- | Write the buffered bytes of a write handle to the device.
flushWriteBuffer :: Handle__ -> IO ()
flushWriteBuffer handle_@Handle__ {haByteBuffer} = do
  byteBuffer <- readIORef haByteBuffer
  case isWriteBuffer byteBuffer of
    True -> flushByteWriteBuffer handle_
    False -> return ()

-- | Write the bytes of the byte buffer to the device.
-- It does nothing if the buffer is empty.
flushByteWriteBuffer :: Handle__ -> IO ()
flushByteWriteBuffer Handle__ {haByteBuffer, haDevice} = do
  byteBuffer <- readIORef haByteBuffer
  case isEmptyBuffer byteBuffer of
    True -> return ()
    False -> do
      byteBuffer' <- Buffered.flushWriteBuffer haDevice byteBuffer
      writeIORef haByteBuffer $! byteBuffer'

-- | Text goes to the byte buffer at once, so the character buffer of a
-- write handle is always empty.
flushCharBuffer :: Handle__ -> IO ()
flushCharBuffer handle_@Handle__ {haCharBuffer} = do
  charBuffer <- readIORef haCharBuffer
  case bufState charBuffer of
    ReadBuffer -> flushCharReadBuffer handle_
    WriteBuffer -> writeIORef haCharBuffer $! charBuffer {bufL = 0, bufR = 0}

-- | Give the unread characters of the character buffer back to the byte
-- buffer, and empty the character buffer. The text reads of base take
-- their bytes from the byte buffer, and do not use the character buffer.
-- But 'readTextDevice' decodes into the character buffer, and the text
-- package uses it. The bytes of the unread characters go again in front
-- of the byte buffer, so the next read decodes the same characters.
flushCharReadBuffer :: Handle__ -> IO ()
flushCharReadBuffer handle_@Handle__ {haCharBuffer, haByteBuffer} = do
  charBuffer <- readIORef haCharBuffer
  case isEmptyBuffer charBuffer of
    True -> return ()
    False -> do
      bytes <- unreadBytes (characterBytes (byteMode handle_)) (bufRaw charBuffer) (bufL charBuffer) (bufR charBuffer)
      byteBuffer <- readIORef haByteBuffer
      restored <- prependBytes bytes byteBuffer
      writeIORef haByteBuffer $! restored
  writeIORef haCharBuffer $! charBuffer {bufL = 0, bufR = 0}

-- | The bytes of the characters from the first index up to the last index.
unreadBytes :: (Char -> [Word8]) -> RawCharBuffer -> Int -> Int -> IO [Word8]
unreadBytes encode raw index end =
  case index >= end of
    True -> return []
    False -> do
      (character, next) <- readCharBuf raw index
      rest <- unreadBytes encode raw next end
      return (encode character ++ rest)

-- | Put bytes in front of the unread bytes of a byte buffer. The bytes go
-- into the space before 'bufL' when they fit. Otherwise a new buffer
-- holds the bytes and then the unread bytes.
prependBytes :: [Word8] -> Buffer Word8 -> IO (Buffer Word8)
prependBytes bytes buffer =
  case count <= bufL buffer of
    True -> do
      writeBytes (bufRaw buffer) start bytes
      return buffer {bufL = start}
    False -> do
      let elements = bufferElems buffer
      fresh <- newByteBuffer (max (bufSize buffer) (count + elements)) ReadBuffer
      writeBytes (bufRaw fresh) 0 bytes
      copyElements (bufRaw buffer) (bufL buffer) (bufRaw fresh) count elements
      let position = bufOffset buffer + fromIntegral (bufL buffer)
          offset = case position >= fromIntegral count of
            True -> position - fromIntegral count
            False -> 0
      return fresh {bufOffset = offset, bufL = 0, bufR = count + elements}
  where
    count = byteCount bytes
    start = bufL buffer - count
    byteCount [] = 0
    byteCount (_ : rest) = 1 + byteCount rest
    writeBytes _ _ [] = return ()
    writeBytes raw index (byte : rest) = do
      writeWord8Buf raw index byte
      writeBytes raw (index + 1) rest
    copyElements source from target to remaining =
      case remaining <= 0 of
        True -> return ()
        False -> do
          byte <- readWord8Buf source from
          writeWord8Buf target to byte
          copyElements source (from + 1) target (to + 1) (remaining - 1)

-- | Drop the unread bytes. A seekable device moves back by the same
-- count.
flushByteReadBuffer :: Handle__ -> IO ()
flushByteReadBuffer Handle__ {haByteBuffer, haDevice} = do
  byteBuffer <- readIORef haByteBuffer
  case isEmptyBuffer byteBuffer of
    True -> return ()
    False -> do
      seekable <- isSeekable haDevice
      case seekable of
        True -> do
          _ <- seek haDevice RelativeSeek (negate (fromIntegral (bufferElems byteBuffer)))
          return ()
        False -> return ()
      writeIORef haByteBuffer $! byteBuffer {bufL = 0, bufR = 0}

-- ---------------------------------------------------------------------
-- Handle construction

-- | An action for a handle that takes the file path and the state variable.
type HandleFinalizer = FilePath -> MVar Handle__ -> IO ()

-- | Close the handle. GHC runs this function when the garbage collector
-- drops a handle. This runtime has no finalizers.
handleFinalizer :: HandleFinalizer
handleFinalizer _ state = do
  handle_ <- takeMVar state
  (closed, _) <- hClose_help handle_
  putMVar state closed

-- | Attach the finalizer to the handle. A duplex handle gets it on its
-- write side, as in GHC.
addHandleFinalizer :: Handle -> HandleFinalizer -> IO ()
addHandleFinalizer handle finalizer =
  case handle of
    FileHandle file state -> addMVarFinalizer state (finalizer file state)
    DuplexHandle file _ state -> addMVarFinalizer state (finalizer file state)

-- | Make a handle for the device.
-- The arguments are the device, the file path, the type of the handle, and
-- a flag for buffering. Then they are the encoding, the newline mode, a
-- finalizer, and the state of the other side of a duplex handle.
-- This runtime ignores the finalizer.
-- If the flag is 'True', a terminal gets line buffering and other devices
-- get block buffering. Otherwise the handle has no buffering.
mkHandle ::
  (RawIO dev, IODevice dev, BufferedIO dev, Typeable dev) =>
  dev ->
  FilePath ->
  HandleType ->
  Bool ->
  Maybe TextEncoding ->
  NewlineMode ->
  Maybe HandleFinalizer ->
  Maybe (MVar Handle__) ->
  IO Handle
mkHandle device path handleType buffered codec newlines _finalizer otherSide = do
  let state = initBufferState handleType
  byteBuffer <- Buffered.newBuffer device state
  byteBufferRef <- newIORef byteBuffer
  (charBufferRef, mode) <-
    case buffered of
      True -> getCharBuffer device state
      False -> mkUnBuffer state
  spares <- newIORef BufferListNil
  let handle_ =
        Handle__
          { haDevice = device,
            haType = handleType,
            haByteBuffer = byteBufferRef,
            haBufferMode = mode,
            haCharBuffer = charBufferRef,
            haBuffers = spares,
            haCodec = codec,
            haInputNL = inputNL newlines,
            haOutputNL = outputNL newlines,
            haOtherSide = otherSide
          }
  stateVar <- newMVar handle_
  return (FileHandle path stateVar)

-- | Make a handle for the device that opens with the 'IOMode'.
-- The handle has buffering and no finalizer.
mkFileHandle ::
  (RawIO dev, IODevice dev, BufferedIO dev, Typeable dev) =>
  dev ->
  FilePath ->
  IOMode ->
  Maybe TextEncoding ->
  NewlineMode ->
  IO Handle
mkFileHandle device path mode codec newlines =
  mkHandle device path (ioModeToHandleType mode) True codec newlines Nothing Nothing

-- | Create a handle without a finalizer. The caller must close the handle.
mkFileHandleNoFinalizer ::
  (RawIO dev, IODevice dev, BufferedIO dev, Typeable dev) =>
  dev ->
  FilePath ->
  IOMode ->
  Maybe TextEncoding ->
  NewlineMode ->
  IO Handle
mkFileHandleNoFinalizer = mkFileHandle

-- | Make a duplex handle for the device.
-- The read side and the write side have separate states.
-- Closing the read side does not close the device.
mkDuplexHandle ::
  (RawIO dev, IODevice dev, BufferedIO dev, Typeable dev) =>
  dev ->
  FilePath ->
  Maybe TextEncoding ->
  NewlineMode ->
  IO Handle
mkDuplexHandle device path codec newlines = do
  writeSide <- mkHandle device path WriteHandle True codec newlines Nothing Nothing
  writeVar <-
    case writeSide of
      FileHandle _ var -> return var
      DuplexHandle _ _ var -> return var
  readSide <- mkHandle device path ReadHandle True codec newlines Nothing (Just writeVar)
  readVar <-
    case readSide of
      FileHandle _ var -> return var
      DuplexHandle _ var _ -> return var
  return (DuplexHandle path readVar writeVar)

ioModeToHandleType :: IOMode -> HandleType
ioModeToHandleType ReadMode = ReadHandle
ioModeToHandleType WriteMode = WriteHandle
ioModeToHandleType ReadWriteMode = ReadWriteHandle
ioModeToHandleType AppendMode = AppendHandle

-- | The first buffer state for a type of handle.
-- A read handle gets 'ReadBuffer' and each other type gets 'WriteBuffer'.
initBufferState :: HandleType -> BufferState
initBufferState ReadHandle = ReadBuffer
initBufferState _ = WriteBuffer

-- | Text encodings have no state in this runtime.
openTextEncoding :: Maybe TextEncoding -> HandleType -> (Maybe TextEncoding -> IO a) -> IO a
openTextEncoding codec _ action = action codec

-- | Close the text codecs of a handle.
-- Text codecs have no state in this runtime, so it does nothing.
closeTextCodecs :: Handle__ -> IO ()
closeTextCodecs _ = return ()

-- | The default size of the character buffer.
-- It is 2048 characters.
dEFAULT_CHAR_BUFFER_SIZE :: Int
dEFAULT_CHAR_BUFFER_SIZE = 2048

getCharBuffer :: (IODevice dev) => dev -> BufferState -> IO (IORef CharBuffer, BufferMode)
getCharBuffer device state = do
  buffer <- newCharBuffer dEFAULT_CHAR_BUFFER_SIZE state
  ref <- newIORef buffer
  terminal <- isTerminal device
  let mode =
        case terminal of
          True -> LineBuffering
          False -> BlockBuffering Nothing
  return (ref, mode)

mkUnBuffer :: BufferState -> IO (IORef CharBuffer, BufferMode)
mkUnBuffer state = do
  buffer <- newCharBuffer dEFAULT_CHAR_BUFFER_SIZE state
  ref <- newIORef buffer
  return (ref, NoBuffering)

-- ---------------------------------------------------------------------
-- Closing

-- | Flush and close the handle. A closed handle stays closed. A duplex
-- handle closes both sides. An error of the flush or of the close reaches
-- the caller, with the handle and the operation name in it. The device
-- closes also after an error.
closeHandle :: String -> Handle -> IO ()
closeHandle function handle@(FileHandle _ state) = do
  exception <- closeHandle' function handle state
  maybeThrowAugmented function handle exception
closeHandle function handle@(DuplexHandle _ readSide writeSide) = do
  readException <- closeHandle' function handle readSide
  writeException <- closeHandle' function handle writeSide
  maybeThrowAugmented function handle readException
  maybeThrowAugmented function handle writeException

closeHandle' :: String -> Handle -> MVar Handle__ -> IO (Maybe SomeException)
closeHandle' function handle state = withHandle' function handle state hClose_help

-- | Raise the exception that 'hClose_help' kept.
maybeThrowAugmented :: String -> Handle -> Maybe SomeException -> IO ()
maybeThrowAugmented _ _ Nothing = return ()
maybeThrowAugmented function handle (Just exception) =
  catchNoPropagate
    (rethrowIO (ExceptionWithContext (someExceptionContext exception) exception))
    (rethrowAugmented function handle)

-- | Flush and close a handle. The result carries the first exception.
hClose_help :: Handle__ -> IO (Handle__, Maybe SomeException)
hClose_help handle_ =
  case haType handle_ of
    ClosedHandle -> return (handle_, Nothing)
    _ -> do
      flushException <- trymaybe (flushWriteBuffer handle_)
      (closed, closeException) <- hClose_handle_ handle_
      return
        ( closed,
          case isJust flushException of
            True -> flushException
            False -> closeException
        )

hClose_handle_ :: Handle__ -> IO (Handle__, Maybe SomeException)
hClose_handle_ handle_@Handle__ {haDevice, haOtherSide, haBuffers, haCharBuffer, haByteBuffer} = do
  closeException <-
    case haOtherSide of
      Nothing -> trymaybe (close haDevice)
      Just _ -> return Nothing
  writeIORef haBuffers BufferListNil
  writeIORef haCharBuffer $! noCharBuffer
  writeIORef haByteBuffer $! noByteBuffer
  return (handle_ {haType = ClosedHandle}, closeException)

noCharBuffer :: CharBuffer
noCharBuffer = unsafePerformIO (newCharBuffer 1 ReadBuffer)
{-# NOINLINE noCharBuffer #-}

noByteBuffer :: Buffer Word8
noByteBuffer = unsafePerformIO (newByteBuffer 1 ReadBuffer)
{-# NOINLINE noByteBuffer #-}

trymaybe :: IO () -> IO (Maybe SomeException)
trymaybe action =
  catchException
    ( do
        action
        return Nothing
    )
    keepException

keepException :: SomeException -> IO (Maybe SomeException)
keepException exception = return (Just exception)

-- ---------------------------------------------------------------------
-- Debug output

-- | Write a debug message. In this runtime it does nothing.
debugIO :: String -> IO ()
debugIO _ = return ()

-- | Write a trace message. In this runtime it does nothing.
traceIO :: String -> IO ()
traceIO _ = return ()

-- | The next character of a readable handle, left in the buffer.
hLookAhead_ :: Handle__ -> IO Char
hLookAhead_ handle_@Handle__ {haByteBuffer} = do
  flushCharReadBuffer handle_
  filled <- fillIfEmpty handle_
  case filled of
    False -> ioe_EOF
    True -> do
      buffer <- readIORef haByteBuffer
      result <- readChar handle_
      case result of
        Nothing -> ioe_EOF
        Just character -> do
          writeIORef haByteBuffer $! buffer
          return character

-- | Decode characters from the byte buffer of a readable handle into the
-- character buffer, and give the character buffer back. The call reads
-- from the device until at least one character arrives, then takes every
-- further character that is already buffered. It raises the end-of-file
-- error when the device has nothing left.
readTextDevice :: Handle__ -> CharBuffer -> IO CharBuffer
readTextDevice handle_@Handle__ {haByteBuffer} buffer = do
  character <- readChar handle_
  case character of
    Nothing -> ioe_EOF
    Just first -> do
      index <- writeCharBuf (bufRaw buffer) (bufR buffer) first
      takeBuffered buffer {bufR = index}
  where
    takeBuffered filled = do
      bytes <- readIORef haByteBuffer
      (left, index) <-
        copyAscii (bufRaw bytes) (bufR bytes) (bufRaw filled) (bufSize filled) (bufL bytes) (bufR filled)
      writeIORef haByteBuffer $! bytes {bufL = left}
      let filled' = filled {bufR = index}
      case left == bufR bytes || isFullCharBuffer filled' of
        True -> return filled'
        False -> do
          character <- readChar handle_
          case character of
            Nothing -> return filled'
            Just next -> do
              index' <- writeCharBuf (bufRaw filled') (bufR filled') next
              takeBuffered filled' {bufR = index'}

-- | Copy a run of ASCII bytes to a character buffer, and give the two
-- indices after the run. The run stops at a byte that is not ASCII, at the
-- end of the bytes, or when the character buffer is full. The runtime
-- decodes only Latin-1 and UTF-8 (see 'byteMode'), and the two give an
-- ASCII byte the same character.
copyAscii :: RawBuffer Word8 -> Int -> RawCharBuffer -> Int -> Int -> Int -> IO (Int, Int)
copyAscii source sourceEnd target targetEnd = go
  where
    go !left !index =
      case left >= sourceEnd || index >= targetEnd of
        True -> return (left, index)
        False -> do
          byte <- readWord8Buf source left
          case byte < 0x80 of
            False -> return (left, index)
            True -> do
              index' <- writeCharBuf target index (chr (fromIntegral byte))
              go (left + 1) index'
