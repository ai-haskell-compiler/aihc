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
    lookupFullEnvironment,
    modifyFullEnvironment,
    setFullArgs,
    setFullEnvironment,
  )
where

import GHC.Internal.IO.Runtime (readMemoryByte, writeMemoryByte)
import GHC.Internal.Base (Maybe (..), Monad (..))
import GHC.Internal.Base (Maybe (..), Monad (..), String, const, map, ($), (++))
import GHC.Internal.Char (chr)
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Control.Concurrent.MVar (MVar, newMVar, withMVar)
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Bool (Bool (..), (||))
import GHC.Internal.Data.Foldable (Foldable (..), any, mapM_)
import GHC.Internal.Data.Foldable (any, mapM_)
import GHC.Internal.Environment.Host (hostSetEnv, hostUnsetEnv)
import GHC.Internal.Foldable (Foldable (..))
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO (IO)
import GHC.Internal.IO.Exception (IOErrorType (..), ioError)
import GHC.Internal.IO.Exception (ioError)
import GHC.Internal.IO.Unsafe (unsafePerformIO)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.List (break, lookup)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Utf8 (decodeUtf8, encodeUtf8)
import GHC.Prim (Addr#, ByteArray#, Int#, MutableByteArray#, RealWorld, State#, keepAlive#, mutableByteArrayContents#, newPinnedByteArray#, readWord8OffAddr#, unsafeFreezeByteArray#, word2Int#, word8ToWord#)
import GHC.Internal.System.IO.Error (mkIOError)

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

-- | The value of one environment entry, or 'Nothing' when no entry has the
-- name. The search compares the UTF-8 bytes of the name with the copy of the
-- environment, and it decodes only the value that it finds. A name with an
-- equals sign or a NUL character names no entry.
--
-- 'getFullEnvironment' decodes each entry. With a large environment, a
-- program that reads many variables then allocates megabytes for each
-- variable. The test frameworks read one variable for each option.
lookupFullEnvironment :: String -> IO (Maybe String)
lookupFullEnvironment name =
  case any (\character -> character == '=' || character == '\NUL') name of
    True -> return Nothing
    False -> do
      required <- environmentSize
      lookupSnapshot (encodeUtf8 name) required

-- | Copy the environment and search the copy. A short copy starts over with
-- the size that it needed, as in 'readSnapshot'.
lookupSnapshot :: [Int] -> Int -> IO (Maybe String)
lookupSnapshot key requested = do
  buffer <- newArgumentBuffer (atLeastOne requested)
  actual <- copyBuffer copyEnvironment buffer requested
  case actual > requested of
    True -> lookupSnapshot key actual
    False -> findEntry key buffer actual

-- | Find the entry whose name has the given bytes. Each entry is
-- @NAME=VALUE@ and a zero byte ends it.
findEntry :: [Int] -> ArgumentBuffer -> Int -> IO (Maybe String)
findEntry key (ArgumentBuffer buffer) size = withArgumentBuffer buffer (search 0)
  where
    search start =
      case start >= size of
        True -> return Nothing
        False -> do
          found <- matchName key start
          case found of
            Just valueStart -> do
              value <- valueBytes valueStart
              return (Just (decodeUtf8 value))
            Nothing -> nextEntry start >>= search
    matchName [] offset =
      case offset >= size of
        True -> return Nothing
        False -> do
          byte <- bufferByte buffer offset
          return (if byte == 61 then Just (offset + 1) else Nothing)
    matchName (expected : rest) offset =
      case offset >= size of
        True -> return Nothing
        False -> do
          byte <- bufferByte buffer offset
          case byte == expected of
            True -> matchName rest (offset + 1)
            False -> return Nothing
    nextEntry offset =
      case offset >= size of
        True -> return size
        False -> do
          byte <- bufferByte buffer offset
          case byte == 0 of
            True -> return (offset + 1)
            False -> nextEntry (offset + 1)
    valueBytes offset =
      case offset >= size of
        True -> return []
        False -> do
          byte <- bufferByte buffer offset
          case byte == 0 of
            True -> return []
            False -> do
              rest <- valueBytes (offset + 1)
              return (byte : rest)

-- | One byte of a pinned buffer. The caller keeps the buffer alive.
bufferByte :: MutableByteArray# RealWorld -> Int -> IO Int
bufferByte buffer (I# offset) =
  IO
    ( \state -> case readWord8OffAddr# (mutableByteArrayContents# buffer) offset state of
        (# next, byte #) -> (# next, I# (word2Int# (word8ToWord# byte)) #)
    )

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
readBytes buffer offset count =
  case offset == count of
    True -> return []
    False -> do
      byte <- readArgumentByte buffer offset
      rest <- readBytes buffer (offset + 1) count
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
