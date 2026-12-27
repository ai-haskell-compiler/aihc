{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Text and block transfers on handles. Text goes through the byte
-- buffer as UTF-8, or as one byte for each character on a binary or
-- Latin-1 handle.
module GHC.Internal.IO.Handle.Text
  ( hPutChar,
    hPutStr,
    hPutStrLn,
    hGetBuf,
    hGetBufSome,
    hGetBufNonBlocking,
    hPutBuf,
    hPutBufNonBlocking,
    hGetChar,
    hGetLine,
    hGetContents,
    hGetContents',
    hWaitForInput,
    commitBuffer',
  )
where

import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Maybe (Maybe (..), maybe)
import GHC.Internal.Foreign.Marshal.Utils (copyBytes)
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO.Buffer
  ( Buffer (..),
    BufferState (..),
    CharBuffer,
    RawBuffer,
    RawCharBuffer,
    bufferAvailable,
    emptyBuffer,
    isEmptyBuffer,
    readCharBuf,
    withRawBuffer,
  )
import GHC.Internal.IO.Handle.Internals
  ( flushByteWriteBuffer,
    flushCharReadBuffer,
    flushWriteBuffer,
    hClose_help,
    ioe_EOF,
    wantReadableHandle,
    wantReadableHandle_,
    wantWritableHandle,
    withHandle,
  )
import GHC.Internal.IO.Unsafe (unsafeInterleaveIO)
import GHC.Internal.IORef (readIORef, writeIORef)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Base (Monad (..), String, otherwise, ($), ($!), (++))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.IO.Handle.Read (byteMode, fillIfEmpty, readChar)
import GHC.Internal.IO.Types
  ( BufferMode (..),
    Handle (..),
    HandleType (..),
    Handle__ (..),
    IOErrorType (..),
    IOException (..),
    ioException,
  )
import GHC.Internal.IO.Types qualified as Buffered (fillReadBuffer, flushWriteBuffer)
import GHC.Internal.IO.Types qualified as IODevice (ready)
import GHC.Internal.IO.Types qualified as RawIO (read, write)
import GHC.Internal.MVar (MVar, readMVar)
import GHC.Internal.Num (Num (..))
import GHC.Prim
  ( Addr#,
    Int#,
    RealWorld,
    State#,
    andI#,
    chr#,
    int2Word#,
    orI#,
    ord#,
    readWord8OffAddr#,
    uncheckedIShiftRA#,
    word2Int#,
    word8ToWord#,
    wordToWord8#,
    writeWord8OffAddr#,
    (*#),
    (+#),
    (-#),
    (<#),
    (==#),
    (>#),
    (>=#),
  )
import GHC.Internal.Ptr (Ptr (..), castPtr, plusPtr)
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Show (Show (..))
import GHC.Types (Char (..), isTrue#)
import GHC.Internal.Word (Word8)

-- ---------------------------------------------------------------------
-- Text output

-- | Write one character to the handle.
-- The handle must be writable.
-- With no buffering, it flushes the output.
-- With line buffering, it flushes the output after a newline.
hPutChar :: Handle -> Char -> IO ()
hPutChar handle !character =
  wantWritableHandle "hPutChar" handle $ \handle_ -> do
    writeChars handle_ 1 [character]
    flushForMode handle_ (character == '\n')

-- | Write the string to the handle.
-- The handle must be writable.
-- With no buffering, it flushes the output after each line and after the string.
-- With line buffering, it flushes the output after each newline.
hPutStr :: Handle -> String -> IO ()
hPutStr handle text = hPutStr' handle text False

-- | Write the string and a newline to the handle.
-- The handle must be writable.
-- With no buffering or line buffering, it flushes the output after the newline.
hPutStrLn :: Handle -> String -> IO ()
hPutStrLn handle text = hPutStr' handle text True

-- | Write the text in chunks. The evaluation of the text can use the same
-- handle or can wait for input. Thus, each chunk is evaluated before the
-- write operation locks the handle.
hPutStr' :: Handle -> String -> Bool -> IO ()
hPutStr' handle text0 addNewline = do
  handle0 <- readMVar (writeState handle)
  bufferMode <- case haType handle0 of
    WriteHandle -> return (haBufferMode handle0)
    AppendHandle -> return (haBufferMode handle0)
    _ -> wantWritableHandle "hPutStr" handle (\handle_ -> return (haBufferMode handle_))
  let stopAtNewline = case bufferMode of
        BlockBuffering _ -> False
        _ -> True
  let writeChunks text = do
        Chunk count sawNewline isLast rest <- evaluateChunk stopAtNewline text
        case isLast of
          True ->
            wantWritableHandle "hPutStr" handle $ \handle_ -> do
              writeChars handle_ count text
              case addNewline of
                True -> do
                  writeChars handle_ 1 "\n"
                  flushForMode handle_ True
                False -> flushForMode handle_ sawNewline
          False -> do
            wantWritableHandle "hPutStr" handle $ \handle_ -> do
              writeChars handle_ count text
              flushForMode handle_ sawNewline
            writeChunks rest
  writeChunks text0

writeState :: Handle -> MVar Handle__
writeState (FileHandle _ state) = state
writeState (DuplexHandle _ _ state) = state

-- | Flush the byte buffer when the buffer mode asks for it.
flushForMode :: Handle__ -> Bool -> IO ()
flushForMode handle_@Handle__ {haBufferMode} sawNewline =
  case haBufferMode of
    NoBuffering -> flushByteWriteBuffer handle_
    LineBuffering ->
      case sawNewline of
        True -> flushByteWriteBuffer handle_
        False -> return ()
    BlockBuffering _ -> return ()

-- | The evaluated start of a text: the number of its characters, whether it
-- has a newline, whether the text ends after it, and the remaining text.
data Chunk = Chunk !Int !Bool !Bool String

-- | Evaluate the start of the text, to a maximum of 2048 characters.
-- When the first argument is true, the chunk also ends after a newline.
evaluateChunk :: Bool -> String -> IO Chunk
evaluateChunk stopAtNewline text =
  IO
    ( \state -> case evaluateChunk# stop 0# 0# text state of
        (# state', count, newline, end, rest #) ->
          (# state', Chunk (I# count) (isTrue# newline) (isTrue# end) rest #)
    )
  where
    stop = case stopAtNewline of
      True -> 1#
      False -> 0#

evaluateChunk# :: Int# -> Int# -> Int# -> String -> State# RealWorld -> (# State# RealWorld, Int#, Int#, Int#, String #)
evaluateChunk# stop count newline text state =
  case (count >=# 2048#) `orI#` (stop `andI#` newline) of
    1# -> (# state, count, newline, 0#, text #)
    _ -> case text of
      [] -> (# state, count, newline, 1#, [] #)
      C# character : rest ->
        evaluateChunk# stop (count +# 1#) (newline `orI#` (ord# character ==# 10#)) rest state

-- | Encode the first characters of the text as UTF-8 into the byte buffer.
-- The count gives the number of characters. The text must have that number
-- of characters, and the caller must evaluate them before it locks the
-- handle. The loop writes the buffer record back only before a flush and
-- at the end.
writeChars :: Handle__ -> Int -> String -> IO ()
writeChars handle_@Handle__ {haByteBuffer} = fill
  where
    fill 0 _ = return ()
    fill count text = do
      buffer <- readIORef haByteBuffer
      buffer' <-
        case bufferAvailable buffer < 4 of
          True -> do
            flushByteWriteBuffer handle_
            readIORef haByteBuffer
          False -> return buffer
      Encoded rest offset count' <-
        withRawBuffer (bufRaw buffer') $ \pointer ->
          encodeChars (byteMode handle_) pointer (bufSize buffer' - 4) (bufR buffer') count text
      writeIORef haByteBuffer $! buffer' {bufR = offset}
      fill count' rest

-- | The result of 'encodeChars': the text after the encoded characters, the
-- next offset, and the number of characters that did not fit.
data Encoded = Encoded String !Int !Int

-- | Encode @count@ characters at @offset@ until the count is zero or the
-- offset is past @limit@. One character needs at most four bytes, so the
-- buffer must have four bytes after @limit@. In byte mode, each character is
-- the byte of its low eight bits, as in a GHC binary handle. Otherwise, the
-- bytes are UTF-8.
encodeChars :: Bool -> Ptr Word8 -> Int -> Int -> Int -> String -> IO Encoded
encodeChars bytes (Ptr address) (I# limit) (I# offset) (I# count) text =
  IO
    ( \state -> case encodeChars# (flag bytes) address limit offset count text state of
        (# state', rest, offset', count' #) -> (# state', Encoded rest (I# offset') (I# count') #)
    )
  where
    flag True = 1#
    flag False = 0#

encodeChars# :: Int# -> Addr# -> Int# -> Int# -> Int# -> String -> State# RealWorld -> (# State# RealWorld, String, Int#, Int# #)
encodeChars# bytes address limit offset count text state =
  case (count ==# 0#) `orI#` (offset ># limit) of
    1# -> (# state, text, offset, count #)
    _ -> case text of
      [] -> (# state, [], offset, 0# #)
      C# character : rest ->
        case encodeOne# bytes address offset (ord# character) state of
          (# state', offset' #) -> encodeChars# bytes address limit offset' (count -# 1#) rest state'

-- | Write one character and give the next offset.
encodeOne# :: Int# -> Addr# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
encodeOne# bytes address offset code state =
  case bytes of
    1# -> case writeWord8OffAddr# address offset (wordToWord8# (int2Word# (code `andI#` 0xFF#))) state of
      state' -> (# state', offset +# 1# #)
    _ -> encodeUtf8# address offset code state

-- | Write one code point as UTF-8 and give the next offset.
encodeUtf8# :: Addr# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
encodeUtf8# address offset code state0 =
  case code <# 0x80# of
    1# -> case byte 0# code state0 of
      state1 -> (# state1, offset +# 1# #)
    _ -> case code <# 0x800# of
      1# -> case byte 0# (0xC0# +# shifted 6#) state0 of
        state1 -> case byte 1# (continuation 0#) state1 of
          state2 -> (# state2, offset +# 2# #)
      _ -> case code <# 0x10000# of
        1# -> case byte 0# (0xE0# +# shifted 12#) state0 of
          state1 -> case byte 1# (continuation 6#) state1 of
            state2 -> case byte 2# (continuation 0#) state2 of
              state3 -> (# state3, offset +# 3# #)
        _ -> case byte 0# (0xF0# +# shifted 18#) state0 of
          state1 -> case byte 1# (continuation 12#) state1 of
            state2 -> case byte 2# (continuation 6#) state2 of
              state3 -> case byte 3# (continuation 0#) state3 of
                state4 -> (# state4, offset +# 4# #)
  where
    shifted count = code `uncheckedIShiftRA#` count
    continuation count = 0x80# +# (shifted count `andI#` 63#)
    byte index value = writeWord8OffAddr# address (offset +# index) (wordToWord8# (int2Word# value))

-- | Encode the characters that a raw character buffer holds and hand the
-- buffer back for reuse. @sz@ is the size of the raw buffer and @count@
-- the number of characters in it; @flush@ asks for the byte buffer to
-- reach the device, and @release@ says the caller is done with the raw
-- buffer. The handle must be writable.
commitBuffer' :: RawCharBuffer -> Int -> Int -> Bool -> Bool -> Handle__ -> IO CharBuffer
commitBuffer' raw size count flush _release handle_ = do
  writeRawChars handle_ raw 0 count
  case flush of
    True -> flushByteWriteBuffer handle_
    False -> return ()
  return (emptyBuffer raw size WriteBuffer)

-- | Encode the first @count@ characters of a raw character buffer into
-- the byte buffer of a handle.
writeRawChars :: Handle__ -> RawCharBuffer -> Int -> Int -> IO ()
writeRawChars handle_ raw index count =
  case index >= count of
    True -> return ()
    False -> do
      (character, next) <- readCharBuf raw index
      writeChars handle_ 1 [character]
      writeRawChars handle_ raw next count

-- ---------------------------------------------------------------------
-- Text input

-- | Read one character with the encoding of the handle.
hGetChar :: Handle -> IO Char
hGetChar handle =
  wantReadableHandle_ "hGetChar" handle $ \handle_ -> do
    flushCharReadBuffer handle_
    result <- readChar handle_
    maybe ioe_EOF return result

-- | Read a line. The line decodes the bytes of the byte buffer up to the
-- newline in one step, and it stores the buffer once for each step, as
-- 'lazyReadBuffer' does. A store for each character made a promotion for
-- each character when the handle was global.
hGetLine :: Handle -> IO String
hGetLine handle =
  wantReadableHandle_ "hGetLine" handle $ \handle_ -> do
    flushCharReadBuffer handle_
    line <- readLine handle_ []
    case line of
      Nothing -> ioe_EOF
      Just text -> return text

-- | One step of a line: the last part, a part before the newline, or one
-- character that 'readChar' read across a refill.
data LineStep = LineEnd String | LinePart String | LineCharacter (Maybe Char)

-- | Read the rest of a line. A step decodes the bytes of the byte buffer up
-- to the newline, or up to the end of the buffer. The parts of the line are
-- in reverse order. The result is 'Nothing' when the input ends before the
-- first character.
readLine :: Handle__ -> [String] -> IO (Maybe String)
readLine handle_@Handle__ {haByteBuffer} parts = do
  filled <- fillIfEmpty handle_
  case filled of
    False -> case parts of
      [] -> return Nothing
      _ -> return (Just (joinParts parts))
    True -> do
      buffer@Buffer {bufRaw, bufL, bufR} <- readIORef haByteBuffer
      step <- withRawBuffer bufRaw $ \pointer -> do
        newline <- findNewline pointer bufL bufR
        case newline < bufR of
          -- A newline byte is never part of a UTF-8 sequence, so the bytes
          -- before it end at a character boundary.
          True -> do
            writeIORef haByteBuffer $! buffer {bufL = newline + 1}
            part <- decodePart pointer bufL newline
            return (LineEnd part)
          False -> do
            stop <- case byteMode handle_ of
              True -> return bufR
              False -> completeUtf8 pointer bufL bufR
            case stop == bufL of
              -- The bytes of the first character are not all in the buffer.
              -- 'readChar' reads them across the refill.
              True -> do
                next <- readChar handle_
                return (LineCharacter next)
              False -> do
                writeIORef haByteBuffer $! buffer {bufL = stop}
                part <- decodePart pointer bufL stop
                return (LinePart part)
      case step of
        LineEnd part -> return (Just (joinParts (part : parts)))
        LinePart part -> readLine handle_ (part : parts)
        LineCharacter Nothing -> readLine handle_ parts
        LineCharacter (Just '\n') -> return (Just (joinParts parts))
        LineCharacter (Just character) -> readLine handle_ ([character] : parts)
  where
    decodePart pointer from to =
      case byteMode handle_ of
        True -> decodeBytes pointer from to []
        False -> decodeUtf8 pointer from to []

-- | The parts of a line in reverse order, joined.
joinParts :: [String] -> String
joinParts = go []
  where
    go line [] = line
    go line (part : parts) = go (part ++ line) parts

-- | The offset of the first newline byte from @index@ to @end@, or @end@.
findNewline :: Ptr Word8 -> Int -> Int -> IO Int
findNewline (Ptr address) (I# index) (I# end) =
  IO
    ( \state -> case findNewline# address index end state of
        (# state', offset #) -> (# state', I# offset #)
    )

findNewline# :: Addr# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
findNewline# address index end state =
  case index >=# end of
    1# -> (# state, end #)
    _ -> case readUtf8Byte# address index state of
      (# state1, byte #) -> case byte ==# 10# of
        1# -> (# state1, index #)
        _ -> findNewline# address (index +# 1#) end state1

-- | Read the rest of the input lazily and semi-close the handle.
hGetContents :: Handle -> IO String
hGetContents handle =
  wantReadableHandle "hGetContents" handle $ \handle_ -> do
    flushCharReadBuffer handle_
    text <- lazyRead handle
    return (handle_ {haType = SemiClosedHandle}, text)

-- | Each step decodes all the complete characters in the byte buffer, as
-- the GHC 'hGetContents' does. Thus a step, and its 'unsafeInterleaveIO',
-- is for one buffer and not for one character.
--
-- Each step takes the state of the handle again. Thus a step sees a close
-- of the handle, and then the text stops, as in GHC.
lazyRead :: Handle -> IO String
lazyRead handle =
  unsafeInterleaveIO $
    withHandle "hGetContents" handle $ \handle_ ->
      case haType handle_ of
        SemiClosedHandle -> lazyReadBuffer handle handle_
        ClosedHandle -> return (handle_, [])
        _ -> ioException (IOError (Just handle) IllegalOperation "hGetContents" "illegal handle type" Nothing Nothing)

-- | Read one buffer. At the end of the input, close the handle, as GHC
-- does. If not, each lazy read to the end keeps its file descriptor open.
lazyReadBuffer :: Handle -> Handle__ -> IO (Handle__, String)
lazyReadBuffer handle handle_@Handle__ {haByteBuffer} = do
  filled <- fillIfEmpty handle_
  case filled of
    False -> lazyReadEnd handle_
    True -> do
      buffer@Buffer {bufRaw, bufL, bufR} <- readIORef haByteBuffer
      rest <- lazyRead handle
      withRawBuffer bufRaw $ \pointer -> case byteMode handle_ of
        -- Each byte is one character.
        True -> do
          writeIORef haByteBuffer $! buffer {bufL = bufR}
          text <- decodeBytes pointer bufL bufR rest
          return (handle_, text)
        False -> do
          stop <- completeUtf8 pointer bufL bufR
          case stop == bufL of
            -- The bytes of the first character are not all in the buffer.
            -- 'readChar' reads them across the refill.
            True -> do
              next <- readChar handle_
              case next of
                Nothing -> lazyReadEnd handle_
                Just char -> return (handle_, char : rest)
            False -> do
              writeIORef haByteBuffer $! buffer {bufL = stop}
              text <- decodeUtf8 pointer bufL stop rest
              return (handle_, text)

-- | The end of a lazy read: close the handle and give no more text.
lazyReadEnd :: Handle__ -> IO (Handle__, String)
lazyReadEnd handle_ = do
  (closed, _) <- hClose_help handle_
  return (closed, [])

-- | The characters of the bytes from @index@ to @stop@ in front of @rest@,
-- one character for each byte.
decodeBytes :: Ptr Word8 -> Int -> Int -> String -> IO String
decodeBytes (Ptr address) (I# index) (I# stop) rest = IO (decodeBytes# address index stop rest)

decodeBytes# :: Addr# -> Int# -> Int# -> String -> State# RealWorld -> (# State# RealWorld, String #)
decodeBytes# address index stop rest state =
  case index >=# stop of
    1# -> (# state, rest #)
    _ -> case readUtf8Byte# address index state of
      (# state1, code #) -> case decodeBytes# address (index +# 1#) stop rest state1 of
        (# state2, text #) -> (# state2, C# (chr# code) : text #)

-- | The offset after the last complete UTF-8 character that starts at or
-- after @index@ and ends before @end@.
completeUtf8 :: Ptr Word8 -> Int -> Int -> IO Int
completeUtf8 (Ptr address) (I# index) (I# end) =
  IO
    ( \state -> case completeUtf8# address index end state of
        (# state', stop #) -> (# state', I# stop #)
    )

completeUtf8# :: Addr# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
completeUtf8# address index end state =
  case index >=# end of
    1# -> (# state, index #)
    _ -> case readUtf8Byte# address index state of
      (# state1, leading #) -> case (index +# utf8Length# leading) ># end of
        1# -> (# state1, index #)
        _ -> case readUtf8# address index leading state1 of
          (# state2, _, next #) -> completeUtf8# address next end state2

-- | Decode the UTF-8 characters from @index@ to @stop@ in front of @rest@.
-- All the bytes of each character must be before @stop@. The decoding is
-- the one of 'GHC.Internal.IO.Handle.Read.readUtf8Char'.
decodeUtf8 :: Ptr Word8 -> Int -> Int -> String -> IO String
decodeUtf8 (Ptr address) (I# index) (I# stop) rest = IO (decodeUtf8# address index stop rest)

decodeUtf8# :: Addr# -> Int# -> Int# -> String -> State# RealWorld -> (# State# RealWorld, String #)
decodeUtf8# address index stop rest state =
  case index >=# stop of
    1# -> (# state, rest #)
    _ -> case readUtf8Byte# address index state of
      (# state1, leading #) -> case readUtf8# address index leading state1 of
        (# state2, code, next #) -> case decodeUtf8# address next stop rest state2 of
          (# state3, text #) -> (# state3, C# (chr# code) : text #)

readUtf8Byte# :: Addr# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
readUtf8Byte# address index state =
  case readWord8OffAddr# address index state of
    (# state', value #) -> (# state', word2Int# (word8ToWord# value) #)

-- | The number of bytes that a leading byte asks for.
utf8Length# :: Int# -> Int#
utf8Length# leading =
  case leading <# 0xC0# of
    1# -> 1#
    _ -> case leading <# 0xE0# of
      1# -> 2#
      _ -> case leading <# 0xF0# of
        1# -> 3#
        _ -> 4#

-- | The code point of the character at @index@ and the offset after it. A
-- bad sequence gives the replacement character, and a bad continuation
-- byte ends the character, as in 'GHC.Internal.IO.Handle.Read.readUtf8Char'.
readUtf8# :: Addr# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int#, Int# #)
readUtf8# address index leading state =
  case leading <# 0x80# of
    1# -> (# state, leading, index +# 1# #)
    _ -> case leading <# 0xC0# of
      1# -> (# state, 0xFFFD#, index +# 1# #)
      _ -> case leading <# 0xE0# of
        1# -> continuation (leading -# 0xC0#) (index +# 1#) 1# state
        _ -> case leading <# 0xF0# of
          1# -> continuation (leading -# 0xE0#) (index +# 1#) 2# state
          _ -> continuation (leading -# 0xF0#) (index +# 1#) 3# state
  where
    continuation code next count state0 =
      case count of
        0# -> (# state0, code, next #)
        _ -> case readUtf8Byte# address next state0 of
          (# state1, byte #) -> case (byte >=# 0x80#) `andI#` (byte <# 0xC0#) of
            1# -> continuation ((code *# 64#) +# (byte -# 0x80#)) (next +# 1#) (count -# 1#) state1
            _ -> (# state1, 0xFFFD#, next +# 1# #)

-- | Read the rest of the input strictly.
hGetContents' :: Handle -> IO String
hGetContents' handle =
  wantReadableHandle_ "hGetContents'" handle $ \handle_ -> do
    flushCharReadBuffer handle_
    strictRead handle_

strictRead :: Handle__ -> IO String
strictRead handle_ = do
  next <- readChar handle_
  case next of
    Nothing -> return []
    Just character -> do
      rest <- strictRead handle_
      return (character : rest)

-- | Wait until input is available, for at most the given number of
-- milliseconds. A negative number gives no limit. As in GHC, the result is
-- 'True' when input is available and 'False' at the time limit. At the end
-- of the input, the call raises an EOF error.
hWaitForInput :: Handle -> Int -> IO Bool
hWaitForInput handle milliseconds =
  wantReadableHandle_ "hWaitForInput" handle $ \handle_@Handle__ {haByteBuffer, haDevice} -> do
    flushCharReadBuffer handle_
    buffer <- readIORef haByteBuffer
    case isEmptyBuffer buffer of
      False -> return True
      True -> do
        available <- IODevice.ready haDevice False milliseconds
        case available of
          False -> return False
          True -> do
            filled <- fillIfEmpty handle_
            case filled of
              True -> return True
              False -> ioe_EOF

-- ---------------------------------------------------------------------
-- Block input

-- | Read bytes from the handle into the memory at the pointer.
-- It reads until it has the given number of bytes or the input ends.
-- It returns the number of bytes that it read.
-- A count of zero returns 0.
-- A negative count raises an 'IOError' of type 'InvalidArgument'.
hGetBuf :: Handle -> Ptr a -> Int -> IO Int
hGetBuf handle pointer count
  | count == 0 = return 0
  | count < 0 = illegalBufferSize handle "hGetBuf" count
  | otherwise =
      wantReadableHandle_ "hGetBuf" handle $ \handle_@Handle__ {haByteBuffer} -> do
        flushCharReadBuffer handle_
        buffer <- readIORef haByteBuffer
        case isEmptyBuffer buffer of
          True -> bufReadEmpty handle_ buffer (castPtr pointer) 0 count
          False -> bufReadNonEmpty handle_ buffer (castPtr pointer) 0 count

bufReadNonEmpty :: Handle__ -> Buffer Word8 -> Ptr Word8 -> Int -> Int -> IO Int
bufReadNonEmpty handle_@Handle__ {haByteBuffer} buffer@Buffer {bufRaw, bufR, bufL} pointer soFar count = do
  let available = bufR - bufL
  case count < available of
    True -> do
      copyFromRawBuffer pointer bufRaw bufL count
      writeIORef haByteBuffer $! buffer {bufL = bufL + count}
      return (soFar + count)
    False -> do
      copyFromRawBuffer pointer bufRaw bufL available
      let buffer' = buffer {bufR = 0, bufL = 0}
      writeIORef haByteBuffer $! buffer'
      let remaining = count - available
          soFar' = soFar + available
          pointer' = pointer `plusPtr` available
      case remaining == 0 of
        True -> return soFar'
        False -> bufReadEmpty handle_ buffer' pointer' soFar' remaining

bufReadEmpty :: Handle__ -> Buffer Word8 -> Ptr Word8 -> Int -> Int -> IO Int
bufReadEmpty handle_@Handle__ {haByteBuffer, haDevice} buffer pointer soFar count
  -- A read of at least the size of the buffer goes to the device
  -- directly, as GHC does it. The device fills as much of the request as
  -- it can in one read; the loop asks again for the rest until the
  -- request is complete or the input ends.
  | count >= bufSize buffer = do
      transferred <- RawIO.read haDevice pointer 0 count
      case transferred == 0 of
        True -> return soFar
        False ->
          case transferred == count of
            True -> return (soFar + count)
            False -> bufReadEmpty handle_ buffer (pointer `plusPtr` transferred) (soFar + transferred) (count - transferred)
  | otherwise = do
      (transferred, buffer') <- Buffered.fillReadBuffer haDevice buffer
      case transferred == 0 of
        True -> return soFar
        False -> do
          writeIORef haByteBuffer $! buffer'
          bufReadNonEmpty handle_ buffer' pointer soFar count

-- | Read bytes from the handle into the memory at the pointer.
-- It reads at most the given number of bytes.
-- If the handle has no input in its buffer, it waits for the device.
-- It returns the number of bytes that it read, and 0 at the end of the input.
-- A negative count raises an 'IOError' of type 'InvalidArgument'.
hGetBufSome :: Handle -> Ptr a -> Int -> IO Int
hGetBufSome handle pointer count
  | count == 0 = return 0
  | count < 0 = illegalBufferSize handle "hGetBufSome" count
  | otherwise =
      wantReadableHandle_ "hGetBufSome" handle $ \handle_@Handle__ {haByteBuffer, haDevice} -> do
        flushCharReadBuffer handle_
        buffer <- readIORef haByteBuffer
        case isEmptyBuffer buffer of
          True -> do
            (transferred, buffer') <- Buffered.fillReadBuffer haDevice buffer
            case transferred == 0 of
              True -> return 0
              False -> do
                writeIORef haByteBuffer $! buffer'
                bufReadNBNonEmpty handle_ buffer' (castPtr pointer) 0 count
          False -> bufReadNBNonEmpty handle_ buffer (castPtr pointer) 0 count

-- | The runtime has no non-blocking reads, so this is 'hGetBufSome'.
hGetBufNonBlocking :: Handle -> Ptr a -> Int -> IO Int
hGetBufNonBlocking = hGetBufSome

bufReadNBNonEmpty :: Handle__ -> Buffer Word8 -> Ptr Word8 -> Int -> Int -> IO Int
bufReadNBNonEmpty Handle__ {haByteBuffer} buffer@Buffer {bufRaw, bufR, bufL} pointer soFar count = do
  let available = bufR - bufL
  case count < available of
    True -> do
      copyFromRawBuffer pointer bufRaw bufL count
      writeIORef haByteBuffer $! buffer {bufL = bufL + count}
      return (soFar + count)
    False -> do
      copyFromRawBuffer pointer bufRaw bufL available
      writeIORef haByteBuffer $! buffer {bufR = 0, bufL = 0}
      return (soFar + available)

-- | Copy @count@ bytes from the raw buffer at @offset@ to the pointer.
copyFromRawBuffer :: Ptr Word8 -> RawBuffer Word8 -> Int -> Int -> IO ()
copyFromRawBuffer pointer raw offset count =
  withRawBuffer raw $ \source -> copyBytes pointer (source `plusPtr` offset) count

-- | Copy @count@ bytes from the pointer into the raw buffer at @offset@.
copyToRawBuffer :: RawBuffer Word8 -> Int -> Ptr Word8 -> Int -> IO ()
copyToRawBuffer raw offset pointer count =
  withRawBuffer raw $ \target -> copyBytes (target `plusPtr` offset) pointer count

-- ---------------------------------------------------------------------
-- Block output

-- | Write the given number of bytes from the memory at the pointer to the handle.
-- The handle must be writable.
-- Unless the handle uses block buffering, it flushes the output.
-- A count of zero writes nothing.
-- A negative count raises an 'IOError' of type 'InvalidArgument'.
hPutBuf :: Handle -> Ptr a -> Int -> IO ()
hPutBuf handle pointer count = do
  _ <- hPutBuf' handle pointer count True
  return ()

-- | Write bytes from the memory at the pointer to the handle.
-- It returns the number of bytes that it wrote.
-- In this runtime it writes all the bytes, so the result is the given count.
-- A negative count raises an 'IOError' of type 'InvalidArgument'.
hPutBufNonBlocking :: Handle -> Ptr a -> Int -> IO Int
hPutBufNonBlocking handle pointer count = hPutBuf' handle pointer count False

hPutBuf' :: Handle -> Ptr a -> Int -> Bool -> IO Int
hPutBuf' handle pointer count canBlock
  | count == 0 = return 0
  | count < 0 = illegalBufferSize handle "hPutBuf" count
  | otherwise =
      wantWritableHandle "hPutBuf" handle $ \handle_@Handle__ {haBufferMode} -> do
        written <- bufWrite handle_ (castPtr pointer) count canBlock
        -- A handle without block buffering flushes after each write.
        case haBufferMode of
          BlockBuffering _ -> return ()
          _ -> flushWriteBuffer handle_
        return written

bufWrite :: Handle__ -> Ptr Word8 -> Int -> Bool -> IO Int
bufWrite handle_@Handle__ {haByteBuffer, haDevice} pointer count canBlock = do
  old@Buffer {bufRaw, bufR, bufSize} <- readIORef haByteBuffer
  case bufSize - bufR > count of
    True -> do
      -- The data fits in the buffer.
      copyToRawBuffer bufRaw bufR pointer count
      writeIORef haByteBuffer $! old {bufR = bufR + count}
      return count
    False -> do
      -- Flush the buffer. Data that fits in the empty buffer goes into
      -- it. Larger data goes to the device at once.
      old' <- Buffered.flushWriteBuffer haDevice old
      writeIORef haByteBuffer $! old'
      case count < bufSize of
        True -> bufWrite handle_ pointer count canBlock
        False -> do
          RawIO.write haDevice pointer (bufOffset old') count
          writeIORef haByteBuffer $! old' {bufOffset = bufOffset old' + fromIntegral count}
          return count

illegalBufferSize :: Handle -> String -> Int -> IO a
illegalBufferSize handle function size =
  ioException (IOError (Just handle) InvalidArgument function ("illegal buffer size " ++ show size) Nothing Nothing)
