{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | A UTF-8 codec for complete strings in memory.
--
-- As in GHC, this is modified UTF-8. The codec encodes the character U+0000
-- as the two bytes C0 80. Thus, an encoded string has no zero byte.
--
-- The decoder gives the character U+0000 for a malformed sequence. It does not
-- examine the size of the buffer inside a sequence. Thus, the last sequence of
-- the buffer must be complete.
module GHC.Internal.Encoding.UTF8
  ( utf8DecodeCharAddr#,
    utf8DecodeCharPtr,
    utf8DecodeCharByteArray#,
    utf8DecodeByteArray#,
    utf8DecodeForeignPtr,
    utf8CountCharsByteArray#,
    utf8CompareByteArray#,
    utf8EncodePtr,
    utf8EncodeByteArray#,
    utf8EncodedLength,
  )
where

import GHC.Internal.Exts
import GHC.Internal.ForeignPtr (ForeignPtr, touchForeignPtr, unsafeForeignPtrToPtr)
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO.Unsafe (unsafeDupableInterleaveIO, unsafeDupablePerformIO)
import GHC.Internal.Base (Applicative (..), Functor (..), Monad (..), String)
import GHC.Internal.Char (Char (..))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Data.Bool (otherwise)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Ptr (plusPtr)
import GHC.Internal.Word (Word8)

-- | Decode one character. The function gives the byte at an offset from the
-- first byte of the character. The result has the number of bytes of the
-- character, or the number of bytes to skip for a malformed sequence.
decodeChar :: (Int# -> Word8#) -> (# Char#, Int# #)
decodeChar byteAt
  | isTrue# (first <# 0x80#) = (# chr# first, 1# #)
  | isTrue# (first <# 0xC0#) = malformed 1#
  | isTrue# (first <# 0xE0#) =
      case continuation 1# of
        second
          | isTrue# (second <# 0#) -> malformed 1#
          | otherwise -> (# chr# (shifted (first -# 0xC0#) 6# +# second), 2# #)
  | isTrue# (first <# 0xF0#) =
      case continuation 1# of
        second
          | isTrue# (second <# 0#) -> malformed 1#
          | otherwise -> case continuation 2# of
              third
                | isTrue# (third <# 0#) -> malformed 2#
                | otherwise -> (# chr# (shifted (first -# 0xE0#) 12# +# shifted second 6# +# third), 3# #)
  | isTrue# (first <=# 0xF8#) =
      case continuation 1# of
        second
          | isTrue# (second <# 0#) -> malformed 1#
          | otherwise -> case continuation 2# of
              third
                | isTrue# (third <# 0#) -> malformed 2#
                | otherwise -> case continuation 3# of
                    fourth
                      | isTrue# (fourth <# 0#) -> malformed 3#
                      | otherwise ->
                          (# chr# (shifted (first -# 0xF0#) 18# +# shifted second 12# +# shifted third 6# +# fourth), 4# #)
  | otherwise = malformed 1#
  where
    !first = byte 0#
    byte offset = word2Int# (word8ToWord# (byteAt offset))
    -- The six bits of a continuation byte, or a negative number.
    continuation offset =
      case byte offset of
        value
          | isTrue# (value <# 0xC0#) -> value -# 0x80#
          | otherwise -> -1#
    shifted value count = uncheckedIShiftL# value count
    malformed :: Int# -> (# Char#, Int# #)
    malformed size = (# '\0'#, size #)
{-# INLINE decodeChar #-}

-- | Decode the character at an offset from an address.
utf8DecodeCharAddr# :: Addr# -> Int# -> (# Char#, Int# #)
utf8DecodeCharAddr# address start = decodeChar (\offset -> indexWord8OffAddr# address (start +# offset))

-- | Decode the character at a pointer.
utf8DecodeCharPtr :: Ptr Word8 -> (Char, Int)
utf8DecodeCharPtr (Ptr address) =
  case utf8DecodeCharAddr# address 0# of
    (# character, size #) -> (C# character, I# size)

-- | Decode the character at an offset into a byte array.
utf8DecodeCharByteArray# :: ByteArray# -> Int# -> (# Char#, Int# #)
utf8DecodeCharByteArray# bytes start = decodeChar (\offset -> indexWord8Array# bytes (start +# offset))

-- | Decode a byte array. The result is lazy.
utf8DecodeByteArray# :: ByteArray# -> [Char]
utf8DecodeByteArray# bytes = go 0#
  where
    size = sizeofByteArray# bytes
    go offset
      | isTrue# (offset >=# size) = []
      | otherwise = case utf8DecodeCharByteArray# bytes offset of
          (# character, count #) -> C# character : go (offset +# count)

-- | Decode the bytes at an offset from a foreign pointer. The last argument is
-- the number of bytes. The result is lazy, and it keeps the memory alive.
utf8DecodeForeignPtr :: ForeignPtr Word8 -> Int -> Int -> [Char]
utf8DecodeForeignPtr pointer start (I# size) =
  case unsafeForeignPtrToPtr pointer `plusPtr` start of
    Ptr address ->
      let go offset
            | isTrue# (offset >=# size) = [] <$ touchForeignPtr pointer
            | otherwise = case utf8DecodeCharAddr# address offset of
                (# character, count #) -> do
                  rest <- unsafeDupableInterleaveIO (go (offset +# count))
                  pure (C# character : rest)
       in unsafeDupablePerformIO (go 0#)

-- | The number of characters of a byte array.
utf8CountCharsByteArray# :: ByteArray# -> Int
utf8CountCharsByteArray# bytes = go 0# 0#
  where
    size = sizeofByteArray# bytes
    go offset count
      | isTrue# (offset >=# size) = I# count
      | otherwise = case utf8DecodeCharByteArray# bytes offset of
          (# _, step #) -> go (offset +# step) (count +# 1#)

-- | Compare two byte arrays in the order of their characters.
--
-- The order of the bytes is the order of the characters, but not for U+0000.
-- Only U+0000 has the byte C0. Thus, that byte is less than each other byte.
utf8CompareByteArray# :: ByteArray# -> ByteArray# -> Ordering
utf8CompareByteArray# left right = go 0#
  where
    leftSize = sizeofByteArray# left
    rightSize = sizeofByteArray# right
    go offset
      | isTrue# (offset >=# leftSize) = if isTrue# (offset >=# rightSize) then EQ else LT
      | isTrue# (offset >=# rightSize) = GT
      | otherwise = case rank (indexWord8Array# left offset) of
          leftRank -> case rank (indexWord8Array# right offset) of
            rightRank
              | isTrue# (leftRank <# rightRank) -> LT
              | isTrue# (leftRank ># rightRank) -> GT
              | otherwise -> go (offset +# 1#)
    rank byte =
      case word2Int# (word8ToWord# byte) of
        0xC0# -> -1#
        value -> value

-- | Encode one character. The first argument writes a byte at an offset from
-- the first byte of the character. The result is the number of bytes.
encodeChar :: (Int# -> Word8# -> State# s -> State# s) -> Char -> State# s -> (# State# s, Int# #)
encodeChar writeByte (C# character) state0 =
  case charSize (C# character) of
    1# -> (# write 0# code state0, 1# #)
    2# -> case write 0# (0xC0# +# bits 6#) state0 of
      state1 -> (# write 1# (continuation 0#) state1, 2# #)
    3# -> case write 0# (0xE0# +# bits 12#) state0 of
      state1 -> case write 1# (continuation 6#) state1 of
        state2 -> (# write 2# (continuation 0#) state2, 3# #)
    _ -> case write 0# (0xF0# +# bits 18#) state0 of
      state1 -> case write 1# (continuation 12#) state1 of
        state2 -> case write 2# (continuation 6#) state2 of
          state3 -> (# write 3# (continuation 0#) state3, 4# #)
  where
    code = ord# character
    bits count = uncheckedIShiftRL# code count
    continuation count = 0x80# +# andI# (bits count) 0x3F#
    write offset value = writeByte offset (wordToWord8# (int2Word# value))
{-# INLINE encodeChar #-}

-- | The number of bytes of an encoded character.
charSize :: Char -> Int#
charSize character
  | character == '\0' = 2#
  | character <= '\x7F' = 1#
  | character <= '\x7FF' = 2#
  | character <= '\xFFFF' = 3#
  | otherwise = 4#

-- | Encode a string into the memory at a pointer. The memory must have
-- 'utf8EncodedLength' bytes. The function does not write a terminator.
utf8EncodePtr :: Ptr Word8 -> String -> IO ()
utf8EncodePtr (Ptr start) string = IO (\state -> (# go start string state, () #))
  where
    go _ [] state = state
    go address (character : rest) state =
      case encodeChar (writeWord8OffAddr# address) character state of
        (# nextState, size #) -> go (plusAddr# address size) rest nextState

-- | Encode a string into a new byte array.
utf8EncodeByteArray# :: String -> ByteArray#
utf8EncodeByteArray# string =
  case utf8EncodedLength string of
    I# length# ->
      case runRW#
        ( \state0 -> case newByteArray# length# state0 of
            (# state1, bytes #) -> unsafeFreezeByteArray# bytes (go bytes 0# string state1)
        ) of
        (# _, frozen #) -> frozen
  where
    go _ _ [] state = state
    go bytes offset (character : rest) state =
      case encodeChar (\index -> writeWord8Array# bytes (offset +# index)) character state of
        (# nextState, size #) -> go bytes (offset +# size) rest nextState

-- | The number of bytes of an encoded string.
utf8EncodedLength :: String -> Int
utf8EncodedLength = go 0#
  where
    go total [] = I# total
    go total (character : rest) = go (total +# charSize character) rest
