{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Raw IO over runtime-owned IO resources. 'FD' wraps one runtime
-- resource and gives it the device classes that the handle layer uses.
module GHC.Internal.IO.FD
  ( FD (FD, fdFD, fdIsNonBlocking),
    mkFD,
    setNonBlockingMode,
    stdin,
    stdout,
    stderr,
    openFile,
    release,
    readRawBufferPtr,
    writeRawBufferPtr,
  )
where

import GHC.Internal.Bits (complement, (.&.), (.|.))
import GHC.Internal.Data.Bool (Bool (..), (||))
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Data.Maybe (Maybe (..))
import GHC.Internal.Enum (Bounded (..))
import GHC.Internal.Foreign.C.Error (Errno (..), eINVAL, eIO, errnoToIOError, throwErrnoIfMinus1Retry, throwErrnoIfMinus1Retry_)
import GHC.Internal.Foreign.C.Types (CInt (..))
import GHC.Internal.IO (FilePath, IO (..))
import GHC.Internal.IO.Buffer (newByteBuffer)
import GHC.Internal.IO.BufferedIO (readBuf, readBufNonBlocking, writeBuf, writeBufNonBlocking)
import GHC.Internal.IO.FD.Duplicate (descriptorDup, descriptorDup2)
import GHC.Internal.IO.FD.Position (descriptorSeek, descriptorSeekable, descriptorSetSize, descriptorSize)
import GHC.Internal.IO.IOMode (IOMode (..))
import GHC.Internal.IO.Runtime
  ( IOHandle,
    IORequest,
    adoptIOHandle,
    awaitIO,
    closeIOHandle,
    decodeError,
    descriptorMode,
    ioHandleDescriptor,
    ioHandlePosition,
    ioHandleSetPosition,
    ioHandleSize,
    openResultError,
    stderrHandle,
    stdinHandle,
    stdoutHandle,
    submitRead,
    submitWait,
    submitWrite,
    takeResult,
  )
import GHC.Internal.Base (Monad (..), String)
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.IO.Runtime.Open (openUtf8FilePath)
import GHC.Internal.IO.Types (BufferedIO (..), IODevice (..), IODeviceType (..), IOErrorType (..), IOException (..), RawIO (..), SeekMode (..), ioError, ioe_unsupportedOperation)
import GHC.Internal.IO.Unsafe (unsafePerformIO)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Num (Num (..))
import GHC.Internal.Ptr (Ptr (..))
import GHC.Internal.Real (fromIntegral, toInteger)
import GHC.Internal.Show (Show (..), showString)
import GHC.Internal.System.Posix.Types (CDev, CIno)
import GHC.Internal.Word (Word8)
import GHC.Prim (Addr#)

-- | A runtime IO resource. The flag records an explicit non-blocking mode request.
-- The runtime can also set the OS flag before an IO request.
data FD = RuntimeFD
  { descriptorNumber :: !CInt,
    nonBlockingFlag :: !Int,
    fdHandle :: !IOHandle
  }

-- | The constructor of GHC, which has only the descriptor and the flag.
-- Packages such as @streamly@ make an 'FD' with it.
--
-- The evaluation of the 'FD' makes a runtime resource for the descriptor.
-- The open mode of the descriptor tells which operations the resource has.
-- For a bad descriptor, each operation gives an IO error.
pattern FD :: CInt -> Int -> FD
pattern FD {fdFD, fdIsNonBlocking} <- RuntimeFD fdFD fdIsNonBlocking _
  where
    FD descriptor flag = RuntimeFD descriptor flag (unsafePerformIO (adoptDescriptor descriptor))

{-# COMPLETE FD #-}

adoptDescriptor :: CInt -> IO IOHandle
adoptDescriptor descriptor = do
  mode <- descriptorMode (fromIntegral descriptor)
  -- With a valid mode, the resource keeps the error of the descriptor.
  adoptIOHandle (fromIntegral descriptor) (if mode < 0 then ioModeNumber ReadMode else mode)

instance Show FD where
  showsPrec _ _ = showString "<fd>"

-- | The default byte buffer size of a handle.
dEFAULT_BUFFER_SIZE :: Int
dEFAULT_BUFFER_SIZE = 8192

-- | The 'FD' for standard input, descriptor 0.
stdin :: FD
stdin = RuntimeFD 0 0 (unsafePerformIO stdinHandle)

-- | The 'FD' for standard output, descriptor 1.
stdout :: FD
stdout = RuntimeFD 1 0 (unsafePerformIO stdoutHandle)

-- | The 'FD' for standard error, descriptor 2.
stderr :: FD
stderr = RuntimeFD 2 0 (unsafePerformIO stderrHandle)

-- | The mode number of the runtime open request.
ioModeNumber :: IOMode -> Int
ioModeNumber mode =
  case mode of
    ReadMode -> 0
    WriteMode -> 1
    AppendMode -> 2
    ReadWriteMode -> 3

-- | Open a file. The runtime opens every file as a byte stream. As in
-- GHC, a directory is an error of the open and not of the first read.
openFile :: FilePath -> IOMode -> Bool -> IO (FD, IODeviceType)
openFile path mode _nonBlocking = do
  result <- openUtf8FilePath path (ioModeNumber mode)
  case result of
    Left errno -> ioError (errnoToIOError "openFile" (Errno (fromIntegral errno)) Nothing (Just path))
    Right rawHandle -> do
      descriptor <- ioHandleDescriptor rawHandle
      directory <- c_fd_is_directory (fromIntegral descriptor)
      case directory == 0 of
        True -> return (RuntimeFD (fromIntegral descriptor) 0 rawHandle, Stream)
        False -> do
          _ <- closeIOHandle rawHandle
          ioError (IOError Nothing InappropriateType "openFile" "is a directory" Nothing (Just path))

foreign import capi unsafe "aihc_stat.h aihc_fd_is_directory"
  c_fd_is_directory :: CInt -> IO CInt

-- | A raw file descriptor the program already has, as an 'FD'.
--
-- The stat result, the socket flag and the non-blocking flag are what GHC
-- learns about a descriptor before wrapping it. The runtime learns them for
-- itself -- it has no non-blocking mode of its own and treats every resource
-- as a stream -- so the three are accepted and ignored, and the device type
-- is the 'Stream' that 'openFile' also reports.
mkFD :: CInt -> IOMode -> Maybe (IODeviceType, CDev, CIno) -> Bool -> Bool -> IO (FD, IODeviceType)
mkFD descriptor mode _stat _isSocket _isNonBlocking = do
  rawHandle <- adoptIOHandle (fromIntegral descriptor) (ioModeNumber mode)
  errno <- openResultError rawHandle
  case errno == 0 of
    True -> return (RuntimeFD descriptor 0 rawHandle, Stream)
    False -> ioError (errnoToIOError "GHC.IO.FD.mkFD" (Errno (fromIntegral errno)) Nothing Nothing)

-- | Change the descriptor flags before transfer to a child process.
-- The runtime treats every resource as a stream. Its IO requests do not
-- change the flags of a descriptor that the runtime did not open.
setNonBlockingMode :: FD -> Bool -> IO FD
setNonBlockingMode fd enabled = do
  flags <- throwErrnoIfMinus1Retry location (c_fcntl_read (descriptorNumber fd) f_GETFL)
  let updated = case enabled of
        True -> flags .|. o_NONBLOCK
        False -> flags .&. complement o_NONBLOCK
      mode = case enabled of
        True -> 1
        False -> 0
  throwErrnoIfMinus1Retry_ location (c_fcntl_write (descriptorNumber fd) f_SETFL updated)
  return fd {nonBlockingFlag = mode}
  where
    location = "GHC.IO.FD.setNonBlockingMode"

foreign import capi unsafe "fcntl.h value F_GETFL" f_GETFL :: CInt

foreign import capi unsafe "fcntl.h value F_SETFL" f_SETFL :: CInt

foreign import capi unsafe "fcntl.h value O_NONBLOCK" o_NONBLOCK :: CInt

-- | These declarations keep the descriptor layer independent of 'Prelude'.
foreign import capi unsafe "fcntl.h fcntl"
  c_fcntl_read :: CInt -> CInt -> IO CInt

foreign import capi unsafe "fcntl.h fcntl"
  c_fcntl_write :: CInt -> CInt -> CInt -> IO CInt

foreign import capi unsafe "unistd.h isatty"
  c_isatty :: CInt -> IO CInt

-- | Release descriptor ownership without a close. The runtime has no file locks.
release :: FD -> IO ()
release _ = return ()

instance RawIO FD where
  read fd buffer _ = readRawBufferPtr "GHC.IO.FD.read" fd buffer 0
  readNonBlocking fd buffer _ count = do
    transferred <- readRawBufferPtr "GHC.IO.FD.readNonBlocking" fd buffer 0 count
    return (Just transferred)
  write fd buffer _ = writeAll "GHC.IO.FD.write" fd buffer 0
  writeNonBlocking fd buffer _ = writeRawBufferPtr "GHC.IO.FD.writeNonBlocking" fd buffer 0

instance BufferedIO FD where
  newBuffer _ = newByteBuffer dEFAULT_BUFFER_SIZE
  fillReadBuffer = readBuf
  fillReadBuffer0 = readBufNonBlocking
  flushWriteBuffer = writeBuf
  flushWriteBuffer0 = writeBufNonBlocking

instance IODevice FD where
  -- The runtime waits for the descriptor and runs the other green threads
  -- meanwhile. Zero milliseconds only examines the descriptor.
  ready fd output milliseconds = do
    result <- awaitRequest (submitWait (fdHandle fd) output milliseconds)
    case result < 0 of
      True -> ioError (errnoToIOError "GHC.IO.FD.ready" (Errno (fromIntegral (decodeError result))) Nothing Nothing)
      False -> return (result /= 0)
  close fd = do
    result <- closeIOHandle (fdHandle fd)
    case result < 0 of
      True -> ioError (errnoToIOError "GHC.IO.FD.close" (Errno (fromIntegral (decodeError result))) Nothing Nothing)
      False -> return ()
  devType _ = return Stream
  isTerminal fd = do
    descriptor <- ioHandleDescriptor (fdHandle fd)
    case descriptor < 0 of
      True -> return False
      False -> do
        result <- c_isatty (fromIntegral descriptor)
        return (result == 1)

  -- The runtime has no termios layer. Thus the echo state stays as it is.
  setEcho _ _ = return ()
  getEcho _ = return False
  isSeekable fd = do
    descriptor <- ioHandleDescriptor (fdHandle fd)
    case descriptor < 0 of
      True -> do
        position <- ioHandlePosition (fdHandle fd)
        return (position >= 0)
      False -> descriptorSeekable (fromIntegral descriptor)
  seek fd mode offset = do
    descriptor <- ioHandleDescriptor (fdHandle fd)
    case descriptor < 0 of
      True -> seekRuntimePosition fd mode offset
      False -> descriptorSeek "GHC.IO.FD.seek" (fromIntegral descriptor) mode offset
  tell fd = do
    descriptor <- ioHandleDescriptor (fdHandle fd)
    case descriptor < 0 of
      True -> do
        position <- runtimePosition fd
        return (toInteger position)
      False -> descriptorSeek "GHC.IO.FD.tell" (fromIntegral descriptor) RelativeSeek 0
  getSize fd = do
    descriptor <- ioHandleDescriptor (fdHandle fd)
    case descriptor < 0 of
      True -> do
        size <- runtimeSize "GHC.IO.FD.getSize" fd
        return (toInteger size)
      False -> descriptorSize "GHC.IO.FD.getSize" (fromIntegral descriptor)

  -- A resource without a descriptor, such as a WASI stream, has no size to set.
  setSize fd size = do
    descriptor <- ioHandleDescriptor (fdHandle fd)
    case descriptor < 0 of
      True -> ioe_unsupportedOperation
      False -> descriptorSetSize "GHC.IO.FD.setSize" (fromIntegral descriptor) size

  -- The new descriptor is a new runtime resource for the same open file.
  -- A resource without a descriptor has no duplicate.
  dup fd = do
    descriptor <- ioHandleDescriptor (fdHandle fd)
    case descriptor < 0 of
      True -> ioe_unsupportedOperation
      False -> do
        duplicate <- descriptorDup location (fromIntegral descriptor)
        mode <- descriptorMode (fromIntegral duplicate)
        case mode < 0 of
          True -> ioError (errnoToIOError location (Errno (fromIntegral (decodeError mode))) Nothing Nothing)
          False -> do
            rawHandle <- adoptIOHandle (fromIntegral duplicate) mode
            errno <- openResultError rawHandle
            case errno == 0 of
              True -> return fd {descriptorNumber = duplicate, fdHandle = rawHandle}
              False -> ioError (errnoToIOError location (Errno (fromIntegral errno)) Nothing Nothing)
    where
      location = "GHC.IO.FD.dup"

  -- The descriptor number of the target stays the same. Thus, the runtime
  -- resource of the target stays valid and refers to the new open file.
  dup2 fd target = do
    source <- ioHandleDescriptor (fdHandle fd)
    destination <- ioHandleDescriptor (fdHandle target)
    case source < 0 || destination < 0 of
      True -> ioe_unsupportedOperation
      False -> do
        descriptorDup2 "GHC.IO.FD.dup2" (fromIntegral source) (fromIntegral destination)
        return target

-- | Read up to @count@ bytes. The result is zero at the end of the input.
readRawBufferPtr :: String -> FD -> Ptr Word8 -> Int -> Int -> IO Int
readRawBufferPtr location fd buffer offset count = do
  result <- readIntoPtr (fdHandle fd) buffer offset count
  case result < 0 of
    True -> ioError (errnoToIOError location (Errno (fromIntegral (decodeError result))) Nothing Nothing)
    False -> return result

-- | Write up to @count@ bytes and give the number of bytes written.
writeRawBufferPtr :: String -> FD -> Ptr Word8 -> Int -> Int -> IO Int
writeRawBufferPtr location fd buffer offset count = do
  result <- writeFromPtr (fdHandle fd) buffer offset count
  case result < 0 of
    True -> ioError (errnoToIOError location (Errno (fromIntegral (decodeError result))) Nothing Nothing)
    False -> return result

writeAll :: String -> FD -> Ptr Word8 -> Int -> Int -> IO ()
writeAll location fd buffer offset count =
  case count <= 0 of
    True -> return ()
    False -> do
      written <- writeRawBufferPtr location fd buffer offset count
      case written == 0 of
        True -> ioError (errnoToIOError location eIO Nothing Nothing)
        False -> writeAll location fd buffer (offset + written) (count - written)

readIntoPtr :: IOHandle -> Ptr a -> Int -> Int -> IO Int
readIntoPtr handle (Ptr address) = readIntoAddress handle address

writeFromPtr :: IOHandle -> Ptr a -> Int -> Int -> IO Int
writeFromPtr handle (Ptr address) = writeFromAddress handle address

readIntoAddress :: IOHandle -> Addr# -> Int -> Int -> IO Int
readIntoAddress handle address offset length =
  awaitRequest (submitRead handle address offset length)

writeFromAddress :: IOHandle -> Addr# -> Int -> Int -> IO Int
writeFromAddress handle address offset length =
  awaitRequest (submitWrite handle address offset length)

awaitRequest :: IO IORequest -> IO Int
awaitRequest submission = do
  request <- submission
  awaitIO request
  takeResult request

-- | The position that the runtime keeps for a file it opened itself, which
-- is where the next read or write starts. A resource with no position, such
-- as a WASI stream, cannot seek.
runtimePosition :: FD -> IO Int
runtimePosition fd = do
  position <- ioHandlePosition (fdHandle fd)
  case position < 0 of
    True -> ioe_unsupportedOperation
    False -> return position

-- | The size of a file that the runtime opened itself. A resource with no
-- size, such as a WASI stream, has an unsupported size.
runtimeSize :: String -> FD -> IO Int
runtimeSize location fd = do
  size <- ioHandleSize (fdHandle fd)
  case size < -1 of
    True -> ioError (errnoToIOError location (Errno (fromIntegral (decodeError size))) Nothing Nothing)
    False -> case size < 0 of
      True -> ioe_unsupportedOperation
      False -> return size

-- | Move that position. A seek from the end starts at the size of the file.
seekRuntimePosition :: FD -> SeekMode -> Integer -> IO Integer
seekRuntimePosition fd mode offset = do
  current <- runtimePosition fd
  target <- case mode of
    AbsoluteSeek -> return offset
    RelativeSeek -> return (toInteger current + offset)
    SeekFromEnd -> do
      size <- runtimeSize "GHC.IO.FD.seek" fd
      return (toInteger size + offset)
  case target < 0 || target > toInteger (maxBound :: Int) of
    True -> ioError (errnoToIOError "GHC.IO.FD.seek" eINVAL Nothing Nothing)
    False -> do
      _ <- ioHandleSetPosition (fdHandle fd) (fromIntegral target)
      return target
