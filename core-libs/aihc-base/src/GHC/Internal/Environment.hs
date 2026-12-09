{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE GHCForeignImportPrim #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Access to the runtime-owned complete program argument vector and to the
-- process environment the host handed the runtime. Both ABIs use one UTF-8
-- byte string per entry, terminated by a zero byte.
module GHC.Internal.Environment
  ( getFullArgs,
    getFullEnvironment,
    modifyFullEnvironment,
    setFullArgs,
    setFullEnvironment,
  )
where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Data.Foldable (any, elem)
import GHC.Char (chr)
import GHC.IO (IO (..))
import GHC.IO.Exception (IOErrorType (..), ioError)
import GHC.IO.Runtime (readMemoryByte, writeMemoryByte)
import GHC.Int (Int (..))
import GHC.Internal.Environment.Host (hostSetEnv, hostUnsetEnv)
import GHC.Internal.Utf8 (decodeUtf8, encodeUtf8)
import GHC.Prim (Addr#, ByteArray#, Int#, MutableByteArray#, RealWorld, State#, keepAlive#, mutableByteArrayContents#, newPinnedByteArray#, unsafeFreezeByteArray#)
import System.IO.Error (mkIOError)
import System.IO.Unsafe (unsafePerformIO)
import Prelude

data ArgumentBuffer = ArgumentBuffer (MutableByteArray# RealWorld)

foreign import ccall unsafe "aihc_program_arguments_size"
  argumentSize :: IO Int

foreign import ccall unsafe "aihc_program_arguments_copy"
  copyArguments :: Addr# -> Int -> IO Int

foreign import prim setProgramArguments# :: ByteArray# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)

foreign import ccall unsafe "aihc_program_environment_size"
  environmentSize :: IO Int

foreign import ccall unsafe "aihc_program_environment_copy"
  copyEnvironment :: Addr# -> Int -> IO Int

foreign import prim setProgramEnvironment# :: ByteArray# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)

getFullArgs :: IO [String]
getFullArgs = do
  required <- argumentSize
  readSnapshot copyArguments required

-- | Every environment entry of the process, as @NAME=VALUE@ strings. The
-- runtime keeps one copy of the environment that the host handed it before
-- the machine started. Only 'setFullEnvironment' changes this copy.
getFullEnvironment :: IO [String]
getFullEnvironment = do
  required <- environmentSize
  readSnapshot copyEnvironment required

-- | Read the runtime's string buffer. The store may grow between the size
-- query and the copy, so a short copy reports the size it needed and the read
-- starts over with it.
readSnapshot :: (Addr# -> Int -> IO Int) -> Int -> IO [String]
readSnapshot copy requested = do
  buffer <- newArgumentBuffer (atLeastOne requested)
  actual <- copyBuffer copy buffer requested
  case actual > requested of
    True -> readSnapshot copy actual
    False -> do
      bytes <- readBytes buffer 0 actual
      return (decodeArguments bytes)

setFullArgs :: [String] -> IO ()
setFullArgs = replaceStrings "setArgs" setProgramArguments#

-- | Replace every environment entry of the process with @NAME=VALUE@
-- strings. The copy in the runtime changes, and then the C environment gets
-- the same changes. A child process thus sees the new environment, as in GHC.
setFullEnvironment :: [String] -> IO ()
setFullEnvironment entries = modifyFullEnvironment (const entries)

-- | Apply a function to the environment entries of the process, and replace
-- them with its result. One lock makes each change atomic. Without it, two
-- threads can read the same entries, and the second write then removes the
-- change of the first thread.
modifyFullEnvironment :: ([String] -> [String]) -> IO ()
modifyFullEnvironment change =
  withMVar environmentLock $ \() -> do
    previous <- getFullEnvironment
    replaceEnvironment previous (change previous)

-- | The lock of each change to the environment of the process.
environmentLock :: MVar ()
environmentLock = unsafePerformIO (newMVar ())
{-# NOINLINE environmentLock #-}

replaceEnvironment :: [String] -> [String] -> IO ()
replaceEnvironment previous entries = do
  replaceStrings "setEnv" setProgramEnvironment# entries
  let previousPairs = map splitEntry previous
      pairs = map splitEntry entries
  mapM_ hostUnsetEnv [name | (name, _) <- previousPairs, lookup name pairs == Nothing]
  mapM_ (\(name, value) -> hostSetEnv name value) [pair | pair@(name, value) <- pairs, lookup name previousPairs /= Just value]

-- | Split a @NAME=VALUE@ entry at its first equals sign.
splitEntry :: String -> (String, String)
splitEntry entry =
  case break (== '=') entry of
    (name, '=' : value) -> (name, value)
    (name, _) -> (name, "")

replaceStrings ::
  String ->
  (ByteArray# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)) ->
  [String] ->
  IO ()
replaceStrings location replace strings =
  case anyContainsNul strings of
    True -> ioError (mkIOError InvalidArgument location Nothing Nothing)
    False -> do
      let bytes = encodeArguments strings
          size = byteCount bytes
      buffer <- newArgumentBuffer (atLeastOne size)
      writeBytes location buffer 0 bytes
      result <- replaceArgumentBuffer replace buffer size
      case result == 0 of
        True -> return ()
        False -> ioError (mkIOError InvalidArgument location Nothing Nothing)

newArgumentBuffer :: Int -> IO ArgumentBuffer
newArgumentBuffer (I# size) =
  IO
    ( \state ->
        case newPinnedByteArray# size state of
          (# nextState, buffer #) -> (# nextState, ArgumentBuffer buffer #)
    )

atLeastOne :: Int -> Int
atLeastOne size =
  case size < 1 of
    True -> 1
    False -> size

copyBuffer :: (Addr# -> Int -> IO Int) -> ArgumentBuffer -> Int -> IO Int
copyBuffer copy (ArgumentBuffer buffer) size =
  withArgumentBuffer buffer (copy (mutableByteArrayContents# buffer) size)

replaceArgumentBuffer ::
  (ByteArray# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)) ->
  ArgumentBuffer ->
  Int ->
  IO Int
replaceArgumentBuffer replace (ArgumentBuffer buffer) (I# size) =
  IO
    ( \state -> case unsafeFreezeByteArray# buffer state of
        (# frozen, array #) -> case replace array size frozen of
          (# next, result #) -> (# next, I# result #)
    )

readArgumentByte :: ArgumentBuffer -> Int -> IO Int
readArgumentByte (ArgumentBuffer buffer) offset =
  withArgumentBuffer buffer (readMemoryByte (mutableByteArrayContents# buffer) offset)

writeArgumentByte :: ArgumentBuffer -> Int -> Int -> IO Int
writeArgumentByte (ArgumentBuffer buffer) offset value =
  withArgumentBuffer buffer (writeMemoryByte (mutableByteArrayContents# buffer) offset value)

-- | Retain the argument buffer while its raw address is in use.
withArgumentBuffer :: MutableByteArray# RealWorld -> IO a -> IO a
withArgumentBuffer buffer (IO action) = IO (\state -> keepAlive# buffer state action)

readBytes :: ArgumentBuffer -> Int -> Int -> IO [Int]
readBytes buffer offset length =
  case offset == length of
    True -> return []
    False -> do
      byte <- readArgumentByte buffer offset
      rest <- readBytes buffer (offset + 1) length
      return (byte : rest)

writeBytes :: String -> ArgumentBuffer -> Int -> [Int] -> IO ()
writeBytes _ _ _ [] = return ()
writeBytes location buffer offset (byte : rest) = do
  result <- writeArgumentByte buffer offset byte
  case result == 0 of
    True -> writeBytes location buffer (offset + 1) rest
    False -> ioError (mkIOError InvalidArgument location Nothing Nothing)

encodeArguments :: [String] -> [Int]
encodeArguments [] = []
encodeArguments (argument : rest) = encodeUtf8 argument ++ (0 : encodeArguments rest)

decodeArguments :: [Int] -> [String]
decodeArguments [] = []
decodeArguments bytes =
  case takeArgumentBytes bytes of
    (argument, rest) -> decodeUtf8 argument : decodeArguments rest

takeArgumentBytes :: [Int] -> ([Int], [Int])
takeArgumentBytes [] = ([], [])
takeArgumentBytes (byte : rest) =
  case byte == 0 of
    True -> ([], rest)
    False ->
      case takeArgumentBytes rest of
        (argument, remaining) -> (byte : argument, remaining)

byteCount :: [a] -> Int
byteCount [] = 0
byteCount (_ : rest) = 1 + byteCount rest

anyContainsNul :: [String] -> Bool
anyContainsNul = any containsNul

containsNul :: String -> Bool
containsNul = elem (chr 0)
