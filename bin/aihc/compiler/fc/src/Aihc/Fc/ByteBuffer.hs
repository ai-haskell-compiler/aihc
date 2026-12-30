-- | A buffer of CBOR items that grows.
--
-- An encoder that writes many small items puts them directly in a buffer.
-- A builder makes some heap objects for each item, and a buffer makes none.
-- The bytes are the same as the bytes of "Aihc.Cbor".
module Aihc.Fc.ByteBuffer
  ( ByteBuffer,
    newByteBuffer,
    newByteBufferOf,
    byteBufferBytes,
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
import Control.Monad.ST (stToIO)
import Data.Bits (shiftR, (.&.), (.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe qualified as BSU
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (foldl')
import Data.Text.Array qualified as TA
import Data.Text.Encoding qualified as TE
import Data.Text.Internal (Text (..))
import Data.Text.Unsafe (lengthWord8)
import Data.Word (Word32, Word64, Word8, byteSwap32)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrArray)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, minusPtr, plusPtr)
import Foreign.Storable (peekElemOff, pokeByteOff, pokeElemOff)
import GHC.ByteOrder (ByteOrder (..), targetByteOrder)
import GHC.ForeignPtr (unsafeWithForeignPtr)

-- | The memory, and two counts outside the heap objects: the number of
-- bytes in use, and the number of bytes in the memory.
--
-- The functions use 'unsafeWithForeignPtr', because each of their actions
-- ends. The safe function makes a heap object for each item.
data ByteBuffer = ByteBuffer !(IORef (ForeignPtr Word8)) !(ForeignPtr Int)

newByteBuffer :: IO ByteBuffer
newByteBuffer = newByteBufferOf 256

-- | A buffer with memory for the given number of bytes.
newByteBufferOf :: Int -> IO ByteBuffer
newByteBufferOf capacity = do
  memory <- BSI.mallocByteString capacity >>= newIORef
  counts <- mallocForeignPtrArray 2
  unsafeWithForeignPtr counts $ \pointer -> do
    pokeElemOff pointer 0 0
    pokeElemOff pointer 1 capacity
  pure (ByteBuffer memory counts)

-- | A copy of the bytes in the buffer.
byteBufferBytes :: ByteBuffer -> IO BS.ByteString
byteBufferBytes (ByteBuffer memory counts) = do
  used <- unsafeWithForeignPtr counts (`peekElemOff` 0)
  bytes <- readIORef memory
  BSI.create used $ \target -> unsafeWithForeignPtr bytes $ \source -> copyBytes target source used

-- | The bytes in the buffer without a copy. The result keeps all the memory
-- of the buffer. After this function, write nothing to the buffer.
takeByteBuffer :: ByteBuffer -> IO BS.ByteString
takeByteBuffer buffer@(ByteBuffer memory _) = do
  used <- byteBufferSize buffer
  (`BSI.BS` used) <$> readIORef memory

-- | The number of bytes in the buffer.
byteBufferSize :: ByteBuffer -> IO Int
byteBufferSize (ByteBuffer _ counts) = unsafeWithForeignPtr counts (`peekElemOff` 0)

-- | Give the action the place for a number of new bytes. The action must
-- write all of them.
append :: ByteBuffer -> Int -> (Ptr Word8 -> IO ()) -> IO ()
append buffer size write =
  appendAtMost buffer size (\target -> (target `plusPtr` size) <$ write target)
{-# INLINE append #-}

-- | Give the action the place for at most the given number of new bytes. The
-- action gives the place after the last byte that it wrote.
appendAtMost :: ByteBuffer -> Int -> (Ptr Word8 -> IO (Ptr Word8)) -> IO ()
appendAtMost (ByteBuffer memory counts) size write =
  unsafeWithForeignPtr counts $ \pointer -> do
    used <- peekElemOff pointer 0
    capacity <- peekElemOff pointer 1
    let end = used + size
    when (end > capacity) $ do
      let larger = max end (2 * capacity)
      old <- readIORef memory
      new <- BSI.mallocByteString larger
      unsafeWithForeignPtr old $ \source -> unsafeWithForeignPtr new $ \target -> copyBytes target source used
      writeIORef memory new
      pokeElemOff pointer 1 larger
    bytes <- readIORef memory
    written <- unsafeWithForeignPtr bytes $ \target -> (`minusPtr` target) <$> write (target `plusPtr` used)
    pokeElemOff pointer 0 written
{-# INLINE appendAtMost #-}

-- | Write the major type and the value of an item, in the shortest form.
putMajor :: ByteBuffer -> Word8 -> Word64 -> IO ()
putMajor buffer major value
  | value < 24 = append buffer 1 $ \target -> pokeByteOff target 0 (major * 32 + fromIntegral value)
  -- Most of the larger numbers have one byte or two bytes.
  | value <= 255 = append buffer 2 $ \target -> do
      pokeByteOff target 0 (major * 32 + 24)
      pokeByteOff target 1 (fromIntegral value :: Word8)
  | value <= 65535 = append buffer 3 $ \target -> do
      pokeByteOff target 0 (major * 32 + 25)
      pokeByteOff target 1 (fromIntegral (value `shiftR` 8) :: Word8)
      pokeByteOff target 2 (fromIntegral value :: Word8)
  | value <= 4294967295 = sized 26 4
  | otherwise = sized 27 8
  where
    sized form count =
      append buffer (count + 1) $ \target -> do
        pokeByteOff target 0 (major * 32 + form)
        bigEndian target count
    bigEndian :: Ptr Word8 -> Int -> IO ()
    bigEndian target count = go 1
      where
        go offset =
          when (offset <= count) $ do
            pokeByteOff target offset (fromIntegral (value `shiftR` (8 * (count - offset))) :: Word8)
            go (offset + 1)

putWord :: ByteBuffer -> Word64 -> IO ()
putWord buffer = putMajor buffer 0

putInt :: ByteBuffer -> Int -> IO ()
putInt buffer value
  | value >= 0 = putMajor buffer 0 (fromIntegral value)
  | otherwise = putMajor buffer 1 (fromIntegral (-1 - value))

putInteger :: ByteBuffer -> Integer -> IO ()
putInteger buffer value = putRaw buffer (BL.toStrict (Builder.toLazyByteString (cborInteger value)))

putBytes :: ByteBuffer -> BS.ByteString -> IO ()
putBytes buffer bytes = putMajor buffer 2 (fromIntegral (BS.length bytes)) *> putRaw buffer bytes

putText :: ByteBuffer -> Text -> IO ()
putText buffer text = putMajor buffer 3 (fromIntegral (BS.length bytes)) *> putRaw buffer bytes
  where
    bytes = TE.encodeUtf8 text

-- | Write one text string that has all the texts, one after the other.
putTexts :: ByteBuffer -> [Text] -> IO ()
putTexts buffer texts = do
  putMajor buffer 3 (fromIntegral size)
  append buffer size (copy texts)
  where
    size = foldl' (\total text -> total + lengthWord8 text) 0 texts
    copy rest target = case rest of
      [] -> pure ()
      Text array start count : others -> do
        stToIO (TA.copyToPointer array start target count)
        copy others (target `plusPtr` count)

-- | Write the UTF-8 bytes of a text alone, without their number.
putRawText :: ByteBuffer -> Text -> IO ()
putRawText buffer (Text array start count) =
  append buffer count $ \target -> stToIO (TA.copyToPointer array start target count)

-- | Write the start of an array with the given number of items.
putArray :: ByteBuffer -> Word64 -> IO ()
putArray buffer = putMajor buffer 4

-- | Write the bytes alone, without their number.
putRaw :: ByteBuffer -> BS.ByteString -> IO ()
putRaw buffer bytes =
  BSU.unsafeUseAsCStringLen bytes $ \(source, size) ->
    append buffer size $ \target -> copyBytes target (castPtr source) size

-- | Write a number in four bytes, the least significant byte first.
putWord32 :: ByteBuffer -> Word32 -> IO ()
putWord32 buffer value =
  append buffer 4 $ \target -> pokeByteOff target 0 ordered
  where
    ordered = case targetByteOrder of
      LittleEndian -> value
      BigEndian -> byteSwap32 value

-- | Write a number with seven bits in each byte, the least significant
-- bits first. The highest bit of a byte tells that one more byte follows.
putVariableWord :: ByteBuffer -> Word64 -> IO ()
putVariableWord buffer value
  | value < 128 = append buffer 1 $ \target -> pokeByteOff target 0 (fromIntegral value :: Word8)
  | otherwise = do
      append buffer 1 $ \target -> pokeByteOff target 0 (fromIntegral (value .&. 127 .|. 128) :: Word8)
      putVariableWord buffer (value `shiftR` 7)
