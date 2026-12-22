{-# LANGUAGE MagicHash #-}

-- | Numbers for the value names of one function.
--
-- A pass that works on arrays needs a number for each name. A 'Data.Map.Map'
-- compares many texts for each lookup, and the names of a function often
-- start with the same bytes. This table is a hash table with open
-- addresses, so a lookup compares about one name.
--
-- The table keeps the first 16 bytes of each name in two words. Most names
-- are not longer, so the words decide the equality and the order of most
-- names without a walk of the text.
module Aihc.Lir.Names
  ( Names,
    newNames,
    nameNumber,
    namesInOrder,
  )
where

import Aihc.Lir.Flat
import Aihc.Lir.Syntax (Var (..))
import Control.Monad (void, when)
import Control.Monad.ST (ST)
import Data.Array.ST (STUArray)
import Data.Array.Unboxed (Array, UArray)
import Data.Bits (unsafeShiftL, unsafeShiftR, xor, (.&.))
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import Data.Text.Array qualified as TA
import Data.Text.Internal (Text (..))
import GHC.Arr (STArray)
import GHC.Arr qualified as Arr
import GHC.Exts (Int (..), byteSwap#, indexWord8ArrayAsInt#, int2Word#, uncheckedIShiftRL#, word2Int#)

-- | The table, and the count of the names in it.
data Names s = Names !(STRef s (Slots s)) {-# UNPACK #-} !(STUArray s Int Int)

-- | The slots of the table.
data Slots s = Slots
  { -- | The number of a name, or -1, for each slot. The count of the slots
    -- is a power of two and two times the capacity.
    slotNumbers :: {-# UNPACK #-} !(STUArray s Int Int),
    -- | The count of the names that the two other arrays can hold.
    slotCapacity :: !Int,
    -- | The two key words of each name.
    slotKeys :: {-# UNPACK #-} !(STUArray s Int Int),
    slotVars :: !(STArray s Int Var)
  }

-- | An empty table. The table grows when it gets more names than expected.
newNames :: Int -> ST s (Names s)
newNames expected = do
  !slots <- newSlots (powerFrom 16)
  Names <$> newSTRef slots <*> newInts 1 0
  where
    powerFrom size
      | size >= expected = size
      | otherwise = powerFrom (2 * size)

newSlots :: Int -> ST s (Slots s)
newSlots capacity = do
  !numbers <- newInts (2 * capacity) (-1)
  !keys <- newInts (2 * capacity) 0
  vars <- Arr.newSTArray (0, capacity - 1) unusedVar
  pure (Slots numbers capacity keys vars)

unusedVar :: Var
unusedVar = Var (Text TA.empty 0 0)

-- | The number of a name. A new name gets the next number.
nameNumber :: Names s -> Var -> ST s Int
nameNumber table@(Names slotsRef _) var@(Var name@(Text _ _ size)) = do
  Slots !numbers !capacity !keys !vars <- readSTRef slotsRef
  let !first = keyWord name 0
      !second = keyWord name 8
      !mask = 2 * capacity - 1
      probe !at = do
        !number <- readInt numbers at
        if number < 0
          then addName table var at first second
          else do
            !otherFirst <- readInt keys (2 * number)
            !otherSecond <- readInt keys (2 * number + 1)
            if otherFirst == first && otherSecond == second
              then do
                Var other@(Text _ _ otherSize) <- Arr.unsafeReadSTArray vars number
                if size == otherSize && (size <= 16 || name == other) then pure number else probe ((at + 1) .&. mask)
              else probe ((at + 1) .&. mask)
  probe (nameHash name first second .&. mask)

-- | Put a new name in an empty slot, or make the table larger first.
{-# NOINLINE addName #-}
addName :: Names s -> Var -> Int -> Int -> Int -> ST s Int
addName table@(Names slotsRef counter) var at first second = do
  !slots <- readSTRef slotsRef
  !number <- readInt counter 0
  if number < slotCapacity slots
    then do
      writeInt (slotNumbers slots) at number
      writeInt (slotKeys slots) (2 * number) first
      writeInt (slotKeys slots) (2 * number + 1) second
      Arr.unsafeWriteSTArray (slotVars slots) number var
      writeInt counter 0 (number + 1)
      pure number
    else do
      newSlots (2 * slotCapacity slots) >>= writeSTRef slotsRef
      writeInt counter 0 0
      -- The names get the same numbers again.
      forUpTo number (\old -> void (Arr.unsafeReadSTArray (slotVars slots) old >>= nameNumber table))
      nameNumber table var

-- | The names often differ only in the number at the end. So the hash of a
-- name that is longer than the two key words also uses its last 8 bytes.
-- The last bytes of a name are in the high bits of a key word. Thus the
-- hash moves the high bits down before each multiplication.
{-# INLINE nameHash #-}
nameHash :: Text -> Int -> Int -> Int
nameHash name@(Text _ _ size) !first !second = mix (mix first `xor` second `xor` (if size <= 16 then 0 else keyWord name (size - 8)))
  where
    mix value = let !product' = (value `xor` (value `unsafeShiftR` 32)) * 0x2545F4914F6CDD1D in product' `xor` (product' `unsafeShiftR` 32)

-- | The 8 bytes of a name from a position. The first byte is the least
-- significant byte, and a zero is in the place of each byte after the end.
{-# INLINE keyWord #-}
keyWord :: Text -> Int -> Int
keyWord (Text (TA.ByteArray bytes) offset size) from
  | count <= 0 = 0
  | count >= 8 = load (offset + from)
  -- The first load ends at the last byte of the name, and the shift removes
  -- the bytes before the position. The array has whole words, so the second
  -- load is correct for an array of fewer than 8 bytes.
  | end >= 8 = load (end - 8) `unsafeShiftRL` (64 - 8 * count)
  | otherwise = (load 0 `unsafeShiftL` (64 - 8 * end)) `unsafeShiftRL` (64 - 8 * count)
  where
    count = size - from
    end = offset + size
    load (I# at) = I# (indexWord8ArrayAsInt# bytes at)
    unsafeShiftRL (I# value) (I# by) = I# (uncheckedIShiftRL# value by)

-- | The order of two key words is the order of the bytes from the first
-- byte. Reverse the bytes and compare the words without a sign.
{-# INLINE orderWord #-}
orderWord :: Int -> Int
orderWord (I# value) = I# (word2Int# (byteSwap# (int2Word# value))) `xor` minBound

-- | The names in the order of their bytes, which is the order of 'Var', and
-- the rank of each number in this order. This is the last operation on a
-- table, because it changes the key words.
namesInOrder :: Names s -> ST s (Array Int Var, UArray Int Int)
namesInOrder (Names slotsRef counter) = do
  !slots <- readSTRef slotsRef
  !count <- readInt counter 0
  !order <- newInts count 0
  forUpTo count (\number -> writeInt order number number)
  forUpTo (2 * count) (\at -> readInt (slotKeys slots) at >>= writeInt (slotKeys slots) at . orderWord)
  !spare <- newInts count 0
  sorted <- sortNumbers (slotKeys slots) (slotVars slots) count 1 order spare
  !ranks <- newInts count 0
  names <- Arr.newSTArray (0, count - 1) unusedVar
  forUpTo count $ \rank -> do
    !number <- readInt sorted rank
    writeInt ranks number rank
    Arr.unsafeReadSTArray (slotVars slots) number >>= Arr.unsafeWriteSTArray names rank
  (,) <$> Arr.unsafeFreezeSTArray names <*> freezeInts ranks

-- | A merge sort from sorted runs of the given length. The result is one of
-- the two arrays.
sortNumbers :: STUArray s Int Int -> STArray s Int Var -> Int -> Int -> STUArray s Int Int -> STUArray s Int Int -> ST s (STUArray s Int Int)
sortNumbers !keys !vars !count = rounds
  where
    rounds !run !from !to
      | run >= count = pure from
      | otherwise = runs run from to 0 >> rounds (2 * run) to from
    runs !run !from !to !low =
      when (low < count) $ do
        let !middle = min count (low + run)
            !high = min count (low + 2 * run)
        merge from to low middle middle high low
        runs run from to high
    merge !from !to !left !leftEnd !right !rightEnd !out
      | left >= leftEnd = copy from to right rightEnd out
      | right >= rightEnd = copy from to left leftEnd out
      | otherwise = do
          !leftNumber <- readInt from left
          !rightNumber <- readInt from right
          !leftFirst <- readInt keys (2 * leftNumber)
          !rightFirst <- readInt keys (2 * rightNumber)
          mergeFrom from to left leftEnd right rightEnd out leftNumber leftFirst rightNumber rightFirst
    -- The next number of each run, with its first key word.
    mergeFrom !from !to !left !leftEnd !right !rightEnd !out !leftNumber !leftFirst !rightNumber !rightFirst
      | leftFirst < rightFirst = takeLeft
      | leftFirst > rightFirst = takeRight
      | otherwise = do
          !leftSecond <- readInt keys (2 * leftNumber + 1)
          !rightSecond <- readInt keys (2 * rightNumber + 1)
          if leftSecond < rightSecond
            then takeLeft
            else
              if leftSecond > rightSecond
                then takeRight
                else do
                  leftVar <- Arr.unsafeReadSTArray vars leftNumber
                  rightVar <- Arr.unsafeReadSTArray vars rightNumber
                  if leftVar < rightVar then takeLeft else takeRight
      where
        takeLeft = do
          writeInt to out leftNumber
          if left + 1 >= leftEnd
            then copy from to right rightEnd (out + 1)
            else do
              !number <- readInt from (left + 1)
              !key <- readInt keys (2 * number)
              mergeFrom from to (left + 1) leftEnd right rightEnd (out + 1) number key rightNumber rightFirst
        takeRight = do
          writeInt to out rightNumber
          if right + 1 >= rightEnd
            then copy from to left leftEnd (out + 1)
            else do
              !number <- readInt from (right + 1)
              !key <- readInt keys (2 * number)
              mergeFrom from to left leftEnd (right + 1) rightEnd (out + 1) leftNumber leftFirst number key
    copy !from !to !at !end !out =
      when (at < end) (readInt from at >>= writeInt to out >> copy from to (at + 1) end (out + 1))
