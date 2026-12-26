{-# LANGUAGE NamedFieldPuns #-}

-- | Byte and character buffers for the handle layer. The layout follows
-- the GHC module of the same name.
module GHC.Internal.IO.Buffer
  ( Buffer (..),
    BufferState (..),
    CharBuffer,
    CharBufElem,
    newByteBuffer,
    newCharBuffer,
    newBuffer,
    emptyBuffer,
    bufferRemove,
    bufferAdd,
    slideContents,
    bufferAdjustL,
    bufferAddOffset,
    bufferAdjustOffset,
    isEmptyBuffer,
    isFullBuffer,
    isFullCharBuffer,
    isWriteBuffer,
    bufferElems,
    bufferAvailable,
    summaryBuffer,
    withBuffer,
    withRawBuffer,
    checkBuffer,
    RawBuffer,
    readWord8Buf,
    writeWord8Buf,
    RawCharBuffer,
    peekCharBuf,
    readCharBuf,
    writeCharBuf,
    readCharBufPtr,
    writeCharBufPtr,
    charSize,
  )
where

import GHC.Internal.Data.Bool (Bool (..), (&&))
import GHC.Internal.Foreign.Storable (Storable (..))
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.ForeignPtr (ForeignPtr, castForeignPtr, mallocForeignPtrBytes, unsafeWithForeignPtr, withForeignPtr)
import GHC.Internal.IO (IO)
import GHC.Internal.Int (Int)
import GHC.Internal.Base (Monad (..), String, ($), (++))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Num (Num (..))
import GHC.Internal.Ptr (Ptr, castPtr)
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Show (Show (..))
import GHC.Types (Char)
import GHC.Internal.Word (Word64, Word8)

-- | A mutable array of bytes that a foreign pointer owns.
type RawBuffer e = ForeignPtr e

-- | Read the byte at an offset of a raw buffer.
readWord8Buf :: RawBuffer Word8 -> Int -> IO Word8
readWord8Buf raw index = unsafeWithForeignPtr raw (`peekByteOff` index)

-- | Write a byte at an offset of a raw buffer.
writeWord8Buf :: RawBuffer Word8 -> Int -> Word8 -> IO ()
writeWord8Buf raw index value = unsafeWithForeignPtr raw (\pointer -> pokeByteOff pointer index value)

-- | The element type of a character buffer.
type CharBufElem = Char

-- | A raw buffer of characters. Each character takes 'charSize' bytes.
type RawCharBuffer = RawBuffer CharBufElem

-- | Read the character at an element index of a raw character buffer.
peekCharBuf :: RawCharBuffer -> Int -> IO Char
peekCharBuf raw index =
  withForeignPtr raw $ \pointer -> do
    (character, _) <- readCharBufPtr pointer index
    return character

-- | Read the character at an element index of a raw character buffer.
-- Return the character and the next index.
readCharBuf :: RawCharBuffer -> Int -> IO (Char, Int)
readCharBuf raw index = unsafeWithForeignPtr raw (`readCharBufPtr` index)

-- | Write a character at an element index of a raw character buffer.
-- Return the next index.
writeCharBuf :: RawCharBuffer -> Int -> Char -> IO Int
writeCharBuf raw index character = unsafeWithForeignPtr raw (\pointer -> writeCharBufPtr pointer index character)

-- | Read the character at an element index from a pointer.
-- Return the character and the next index.
readCharBufPtr :: Ptr CharBufElem -> Int -> IO (Char, Int)
readCharBufPtr pointer index = do
  character <- peekElemOff (castPtr pointer) index
  return (character, index + 1)

-- | Write a character at an element index through a pointer.
-- Return the next index.
writeCharBufPtr :: Ptr CharBufElem -> Int -> Char -> IO Int
writeCharBufPtr pointer index character = do
  pokeElemOff (castPtr pointer) index character
  return (index + 1)

-- | The byte size of one character buffer element.
charSize :: Int
charSize = 4

-- | Tell if a buffer is for reading or for writing.
data BufferState = ReadBuffer | WriteBuffer

instance Eq BufferState where
  ReadBuffer == ReadBuffer = True
  WriteBuffer == WriteBuffer = True
  _ == _ = False

-- | A region of a raw buffer. The elements between 'bufL' and 'bufR' are
-- live. 'bufOffset' is the device offset of the first element.
data Buffer e = Buffer
  { bufRaw :: !(RawBuffer e),
    -- | Tell if the buffer is for reading or for writing.
    bufState :: BufferState,
    -- | The number of elements that the buffer can hold.
    bufSize :: !Int,
    -- | The device offset of the first element.
    bufOffset :: !Word64,
    -- | The index of the first live element.
    bufL :: !Int,
    -- | The index after the last live element.
    bufR :: !Int
  }

-- | A buffer of characters.
type CharBuffer = Buffer Char

-- | Run an action with a pointer to the start of the raw buffer of a buffer.
withBuffer :: Buffer e -> (Ptr e -> IO a) -> IO a
withBuffer Buffer {bufRaw = raw} = withForeignPtr (castForeignPtr raw)

-- | Run an action with a pointer to the start of a raw buffer.
withRawBuffer :: RawBuffer e -> (Ptr e -> IO a) -> IO a
withRawBuffer raw = withForeignPtr (castForeignPtr raw)

-- | Test if a buffer has no live elements.
isEmptyBuffer :: Buffer e -> Bool
isEmptyBuffer Buffer {bufL, bufR} = bufL == bufR

-- | Test if a buffer has no free space after its last live element.
isFullBuffer :: Buffer e -> Bool
isFullBuffer Buffer {bufR, bufSize} = bufSize == bufR

-- | Test if a character buffer has no free space after its last live element.
isFullCharBuffer :: Buffer e -> Bool
isFullCharBuffer = isFullBuffer

-- | Test if a buffer is for writing.
isWriteBuffer :: Buffer e -> Bool
isWriteBuffer buffer =
  case bufState buffer of
    WriteBuffer -> True
    ReadBuffer -> False

-- | Get the number of live elements of a buffer.
bufferElems :: Buffer e -> Int
bufferElems Buffer {bufR, bufL} = bufR - bufL

-- | Get the number of free elements after the last live element.
bufferAvailable :: Buffer e -> Int
bufferAvailable Buffer {bufR, bufSize} = bufSize - bufR

-- | Remove elements from the front of a buffer.
-- If the buffer is then empty, both indices go back to zero.
bufferRemove :: Int -> Buffer e -> Buffer e
bufferRemove count buffer@Buffer {bufL} = bufferAdjustL (bufL + count) buffer

-- | Set the index of the first live element.
-- If it is then equal to the index of the end, both indices go back to zero.
bufferAdjustL :: Int -> Buffer e -> Buffer e
bufferAdjustL left buffer@Buffer {bufR} =
  case left == bufR of
    True -> buffer {bufL = 0, bufR = 0}
    False -> buffer {bufL = left, bufR = bufR}

-- | Add elements at the end of a buffer. This moves the end index forward.
bufferAdd :: Int -> Buffer e -> Buffer e
bufferAdd count buffer@Buffer {bufR} = buffer {bufR = bufR + count}

-- | Make an empty buffer on a raw buffer. The arguments are the raw buffer,
-- the number of elements, and the state. The device offset is zero.
emptyBuffer :: RawBuffer e -> Int -> BufferState -> Buffer e
emptyBuffer raw size state =
  Buffer {bufRaw = raw, bufState = state, bufOffset = 0, bufR = 0, bufL = 0, bufSize = size}

-- | Make an empty byte buffer for a number of bytes.
newByteBuffer :: Int -> BufferState -> IO (Buffer Word8)
newByteBuffer count = newBuffer count count

-- | Make an empty character buffer for a number of characters.
newCharBuffer :: Int -> BufferState -> IO CharBuffer
newCharBuffer count = newBuffer (count * charSize) count

-- | Make an empty buffer. The arguments are the size of the raw buffer in
-- bytes, the number of elements, and the state.
newBuffer :: Int -> Int -> BufferState -> IO (Buffer e)
newBuffer bytes size state = do
  raw <- mallocForeignPtrBytes bytes
  return (emptyBuffer raw size state)

-- | Add a number to the device offset of a buffer.
bufferAddOffset :: Int -> Buffer e -> Buffer e
bufferAddOffset offset buffer = buffer {bufOffset = bufOffset buffer + fromIntegral offset}

-- | Set the device offset of a buffer.
bufferAdjustOffset :: Word64 -> Buffer e -> Buffer e
bufferAdjustOffset offset buffer = buffer {bufOffset = offset}

-- | Move the live bytes to the start of the raw buffer.
slideContents :: Buffer Word8 -> IO (Buffer Word8)
slideContents buffer@Buffer {bufL, bufR, bufRaw} = do
  let count = bufR - bufL
  withRawBuffer bufRaw $ \pointer -> moveDown pointer bufL 0 count
  return buffer {bufL = 0, bufR = count}

-- | Copy @count@ bytes from a higher offset to a lower offset. The copy
-- goes upward, so the regions can overlap.
moveDown :: Ptr Word8 -> Int -> Int -> Int -> IO ()
moveDown pointer source target count =
  case count <= 0 of
    True -> return ()
    False -> do
      byte <- peekByteOff pointer source :: IO Word8
      pokeByteOff pointer target byte
      moveDown pointer (source + 1) (target + 1) (count - 1)

-- | Show the size and the live range of a buffer, as @buf<size>(<left>-<right>)@.
summaryBuffer :: Buffer a -> String
summaryBuffer buffer =
  "buf" ++ show (bufSize buffer) ++ "(" ++ show (bufL buffer) ++ "-" ++ show (bufR buffer) ++ ")"

-- | Stop the program when the buffer bounds are inconsistent.
checkBuffer :: Buffer a -> IO ()
checkBuffer buffer@Buffer {bufL, bufR, bufSize} =
  case 0 <= bufL && bufL <= bufR && bufR <= bufSize of
    True -> return ()
    False -> errorWithoutStackTrace ("checkBuffer: " ++ summaryBuffer buffer)
