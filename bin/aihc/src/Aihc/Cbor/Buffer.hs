-- | A buffer of CBOR items that grows.
--
-- An encoder that writes many small items puts them directly in a buffer.
-- A builder makes some heap objects for each item, and a buffer makes none.
-- The bytes are the same as the bytes of "Aihc.Cbor".
--
-- The buffer is in 'ST'. Thus an encoder is a pure function that uses
-- 'Control.Monad.ST.runST', and the type checker proves that it is pure.
module Aihc.Cbor.Buffer
  ( ByteBuffer,
    newByteBuffer,
    newByteBufferOf,
    takeByteBuffer,
    byteBufferSize,
    putWord,
    putInt,
    putInteger,
    putBytes,
    putText,
    putTexts,
    putArray,
    appendAtMost,

    -- * Items without a CBOR form
    putRaw,
    putRawText,
    putWord32,
    putVariableWord,
  )
where

import Aihc.Cbor (cborInteger)
import Control.Monad (when)
import Control.Monad.ST (ST)
import Data.Bits (shiftR, (.&.), (.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short qualified as SBS
import Data.List (foldl')
import Data.Primitive.ByteArray (ByteArray, MutableByteArray, copyByteArray, copyMutableByteArray, newByteArray, readByteArray, shrinkMutableByteArray, sizeofByteArray, unsafeFreezeByteArray, writeByteArray)
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import Data.Text.Internal (Text (..))
import Data.Text.Unsafe (lengthWord8)
import Data.Word (Word32, Word64, Word8)

-- | The memory, and two counts outside the heap objects: the number of
-- bytes in use, and the number of bytes in the memory.
data ByteBuffer s = ByteBuffer !(STRef s (MutableByteArray s)) !(MutableByteArray s)

newByteBuffer :: ST s (ByteBuffer s)
newByteBuffer = newByteBufferOf 256

-- | A buffer with memory for the given number of bytes.
newByteBufferOf :: Int -> ST s (ByteBuffer s)
newByteBufferOf capacity = do
  memory <- newByteArray capacity >>= newSTRef
  -- Each count has eight bytes.
  counts <- newByteArray 16
  writeByteArray counts 0 (0 :: Int)
  writeByteArray counts 1 capacity
  pure (ByteBuffer memory counts)

-- | The bytes in the buffer. After this function, do not use the buffer.
takeByteBuffer :: ByteBuffer s -> ST s BS.ByteString
takeByteBuffer buffer@(ByteBuffer memory _) = do
  used <- byteBufferSize buffer
  bytes <- readSTRef memory
  shrinkMutableByteArray bytes used
  SBS.fromShort . SBS.ShortByteString <$> unsafeFreezeByteArray bytes

-- | The number of bytes in the buffer.
byteBufferSize :: ByteBuffer s -> ST s Int
byteBufferSize (ByteBuffer _ counts) = readByteArray counts 0

-- | Give the action the memory, and the position in it for a number of new
-- bytes. The action must write all of them.
append :: ByteBuffer s -> Int -> (MutableByteArray s -> Int -> ST s ()) -> ST s ()
append buffer size write =
  appendAtMost buffer size (\target start -> (start + size) <$ write target start)
{-# INLINE append #-}

-- | Give the action the memory, and the position in it for at most the given
-- number of new bytes. The action gives the position after the last byte that
-- it wrote.
appendAtMost :: ByteBuffer s -> Int -> (MutableByteArray s -> Int -> ST s Int) -> ST s ()
appendAtMost (ByteBuffer memory counts) size write = do
  used <- readByteArray counts 0
  capacity <- readByteArray counts 1
  let end = used + size
  when (end > capacity) $ do
    let larger = max end (2 * capacity)
    old <- readSTRef memory
    new <- newByteArray larger
    copyMutableByteArray new 0 old 0 used
    writeSTRef memory new
    writeByteArray counts 1 larger
  bytes <- readSTRef memory
  written <- write bytes used
  writeByteArray counts 0 written
{-# INLINE appendAtMost #-}

-- | Write one byte.
putByte :: ByteBuffer s -> Word8 -> ST s ()
putByte buffer value = append buffer 1 $ \target start -> writeByteArray target start value

-- | Write the major type and the value of an item, in the shortest form.
putMajor :: ByteBuffer s -> Word8 -> Word64 -> ST s ()
putMajor buffer major value
  | value < 24 = putByte buffer (major * 32 + fromIntegral value)
  -- Most of the larger numbers have one byte or two bytes.
  | value <= 255 = append buffer 2 $ \target start -> do
      writeByteArray target start (major * 32 + 24)
      writeByteArray target (start + 1) (fromIntegral value :: Word8)
  | value <= 65535 = append buffer 3 $ \target start -> do
      writeByteArray target start (major * 32 + 25)
      writeByteArray target (start + 1) (fromIntegral (value `shiftR` 8) :: Word8)
      writeByteArray target (start + 2) (fromIntegral value :: Word8)
  | value <= 4294967295 = sized 26 4
  | otherwise = sized 27 8
  where
    sized form count =
      append buffer (count + 1) $ \target start -> do
        writeByteArray target start (major * 32 + form)
        bigEndian target start count
    bigEndian :: MutableByteArray s -> Int -> Int -> ST s ()
    bigEndian target start count = go 1
      where
        go offset =
          when (offset <= count) $ do
            writeByteArray target (start + offset) (fromIntegral (value `shiftR` (8 * (count - offset))) :: Word8)
            go (offset + 1)

putWord :: ByteBuffer s -> Word64 -> ST s ()
putWord buffer = putMajor buffer 0

putInt :: ByteBuffer s -> Int -> ST s ()
putInt buffer value
  | value >= 0 = putMajor buffer 0 (fromIntegral value)
  | otherwise = putMajor buffer 1 (fromIntegral (-1 - value))

putInteger :: ByteBuffer s -> Integer -> ST s ()
putInteger buffer value = putRaw buffer (BL.toStrict (Builder.toLazyByteString (cborInteger value)))

putBytes :: ByteBuffer s -> BS.ByteString -> ST s ()
putBytes buffer bytes = putMajor buffer 2 (fromIntegral (BS.length bytes)) *> putRaw buffer bytes

putText :: ByteBuffer s -> Text -> ST s ()
putText buffer text = putMajor buffer 3 (fromIntegral (lengthWord8 text)) *> putRawText buffer text

-- | Write one text string that has all the texts, one after the other.
putTexts :: ByteBuffer s -> [Text] -> ST s ()
putTexts buffer texts = do
  putMajor buffer 3 (fromIntegral size)
  append buffer size (copy texts)
  where
    size = foldl' (\total text -> total + lengthWord8 text) 0 texts
    copy rest target start = case rest of
      [] -> pure ()
      Text array offset count : others -> do
        copyByteArray target start array offset count
        copy others target (start + count)

-- | Write the UTF-8 bytes of a text alone, without their number.
putRawText :: ByteBuffer s -> Text -> ST s ()
putRawText buffer (Text array offset count) = putSlice buffer array offset count

-- | Write the start of an array with the given number of items.
putArray :: ByteBuffer s -> Word64 -> ST s ()
putArray buffer = putMajor buffer 4

-- | Write the bytes alone, without their number.
putRaw :: ByteBuffer s -> BS.ByteString -> ST s ()
putRaw buffer bytes = case SBS.toShort bytes of
  SBS.ShortByteString array -> putSlice buffer array 0 (sizeofByteArray array)

-- | Write a number of bytes of an array, from an offset.
putSlice :: ByteBuffer s -> ByteArray -> Int -> Int -> ST s ()
putSlice buffer array offset count =
  append buffer count $ \target start -> copyByteArray target start array offset count

-- | Write a number in four bytes, the least significant byte first.
putWord32 :: ByteBuffer s -> Word32 -> ST s ()
putWord32 buffer value =
  append buffer 4 $ \target start -> do
    writeByteArray target start (fromIntegral value :: Word8)
    writeByteArray target (start + 1) (fromIntegral (value `shiftR` 8) :: Word8)
    writeByteArray target (start + 2) (fromIntegral (value `shiftR` 16) :: Word8)
    writeByteArray target (start + 3) (fromIntegral (value `shiftR` 24) :: Word8)

-- | Write a number with seven bits in each byte, the least significant
-- bits first. The highest bit of a byte tells that one more byte follows.
putVariableWord :: ByteBuffer s -> Word64 -> ST s ()
putVariableWord buffer value
  | value < 128 = putByte buffer (fromIntegral value)
  | otherwise = do
      putByte buffer (fromIntegral (value .&. 127 .|. 128))
      putVariableWord buffer (value `shiftR` 7)
