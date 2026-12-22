-- | The mutations of the fuzzer. They are the havoc stage and the splice
-- stage of AFL: a random number of small changes, one after the other.
module Aihc.Fuzz.Mutate
  ( MutateSettings (..),
    mutate,
  )
where

import Aihc.Fuzz.Random (Draw, below, between, chance, oneOf)
import Control.Monad (foldM)
import Data.Bits (complementBit, shiftL, shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)

data MutateSettings = MutateSettings
  { -- | The tokens that a mutation can put into an input.
    mutateDictionary :: ![ByteString],
    -- | The largest number of bytes of a result.
    mutateMaxLength :: !Int
  }

-- | Change the first input. The second input, when there is one, gives the
-- end of the result in some cases.
mutate :: MutateSettings -> Maybe ByteString -> ByteString -> Draw ByteString
mutate settings partner input = do
  spliced <- maybe (pure input) (splice input) partner
  -- Many changes to a short input leave nothing of it. Thus a short input
  -- gets fewer changes: at most two for an empty input, and at most 32 for
  -- an input of 256 bytes or more.
  exponent' <- between 0 (length (takeWhile (<= BS.length spliced) [4, 16, 64, 256]) + 1)
  steps <- between 1 (2 ^ exponent')
  limit <$> foldM (\bytes _ -> limit <$> change bytes) spliced [1 .. steps]
  where
    limit = BS.take (mutateMaxLength settings)
    tokens = mutateDictionary settings
    change bytes = do
      operation <- oneOf (if null tokens then operations else operations <> replicate 5 (insertToken tokens) <> replicate 2 (writeToken tokens))
      operation bytes

-- | Put the start of the first input before the end of the second input.
-- Most of the inputs stay as they are.
splice :: ByteString -> ByteString -> Draw ByteString
splice left right = do
  doSplice <- chance 15
  if doSplice
    then do
      start <- between 0 (BS.length left)
      end <- between 0 (BS.length right)
      pure (BS.take start left <> BS.drop end right)
    else pure left

-- | The changes. A change that occurs two times in the list has twice the
-- probability.
operations :: [ByteString -> Draw ByteString]
operations =
  [ flipBit,
    writeInteresting,
    addToNumber,
    addToNumber,
    writeByte,
    deleteBlock,
    deleteBlock,
    deleteBlock,
    insertCopy,
    insertCopy,
    insertByte,
    insertBytes,
    writeCopy,
    writeBytes
  ]

flipBit :: ByteString -> Draw ByteString
flipBit = atPosition 1 $ \position bytes -> do
  bit <- below 8
  pure (write position (BS.singleton (BS.index bytes position `complementBit` bit)) bytes)

writeByte :: ByteString -> Draw ByteString
writeByte = atPosition 1 $ \position bytes -> do
  byte <- randomByte
  pure (write position (BS.singleton byte) bytes)

-- | Write a number that is often at the limit of a type or of a buffer.
writeInteresting :: ByteString -> Draw ByteString
writeInteresting input = do
  (size, numbers) <- oneOf [(1, small), (2, small <> medium), (4, small <> medium <> large)]
  number <- oneOf numbers
  encoded <- encodeNumber size number
  atPosition size (\position bytes -> pure (write position encoded bytes)) input
  where
    small = [-128, -1, 0, 1, 16, 32, 64, 100, 127]
    medium = [-32768, -129, 128, 255, 256, 512, 1000, 1024, 4096, 32767]
    large = [-2147483648, -100663046, -32769, 32768, 65535, 65536, 100663045, 2147483647]

-- | Add a small number to a number of one, two, or four bytes.
addToNumber :: ByteString -> Draw ByteString
addToNumber input = do
  size <- oneOf [1, 2, 4]
  amount <- between 1 35
  sign <- oneOf [1, -1]
  bigEndian <- chance 50
  atPosition
    size
    ( \position bytes -> do
        let order = if bigEndian then id else BS.reverse
            old = BS.foldl' (\total byte -> 256 * total + toInteger byte) 0 (order (BS.take size (BS.drop position bytes)))
        pure (write position (order (bigEndianBytes size (old + sign * toInteger amount))) bytes)
    )
    input

deleteBlock :: ByteString -> Draw ByteString
deleteBlock bytes
  | BS.length bytes < 2 = pure bytes
  | otherwise = do
      size <- blockSize (BS.length bytes - 1)
      position <- between 0 (BS.length bytes - size)
      pure (BS.take position bytes <> BS.drop (position + size) bytes)

-- | Insert a copy of a block of the input.
insertCopy :: ByteString -> Draw ByteString
insertCopy = withBlock insertAnywhere

-- | Write a copy of a block of the input over other bytes.
writeCopy :: ByteString -> Draw ByteString
writeCopy = withBlock writeAnywhere

insertByte :: ByteString -> Draw ByteString
insertByte bytes = do
  byte <- randomByte
  insertAnywhere (BS.singleton byte) bytes

-- | Insert a block with copies of one byte.
insertBytes :: ByteString -> Draw ByteString
insertBytes bytes = do
  size <- blockSize 1500
  byte <- fillByte bytes
  insertAnywhere (BS.replicate size byte) bytes

writeBytes :: ByteString -> Draw ByteString
writeBytes bytes
  | BS.null bytes = pure bytes
  | otherwise = do
      size <- blockSize (BS.length bytes)
      byte <- fillByte bytes
      writeAnywhere (BS.replicate size byte) bytes

insertToken :: [ByteString] -> ByteString -> Draw ByteString
insertToken tokens bytes = do
  token <- oneOf tokens
  insertAnywhere token bytes

writeToken :: [ByteString] -> ByteString -> Draw ByteString
writeToken tokens bytes = do
  token <- oneOf tokens
  writeAnywhere token bytes

-- | Apply a change to a position that has the given number of bytes after
-- it. An input without such a position does not change.
atPosition :: Int -> (Int -> ByteString -> Draw ByteString) -> ByteString -> Draw ByteString
atPosition size change bytes
  | BS.length bytes < size = pure bytes
  | otherwise = do
      position <- between 0 (BS.length bytes - size)
      change position bytes

withBlock :: (ByteString -> ByteString -> Draw ByteString) -> ByteString -> Draw ByteString
withBlock use bytes
  | BS.null bytes = pure bytes
  | otherwise = do
      size <- blockSize (BS.length bytes)
      position <- between 0 (BS.length bytes - size)
      use (BS.take size (BS.drop position bytes)) bytes

insertAnywhere :: ByteString -> ByteString -> Draw ByteString
insertAnywhere block bytes = do
  position <- between 0 (BS.length bytes)
  pure (BS.take position bytes <> block <> BS.drop position bytes)

writeAnywhere :: ByteString -> ByteString -> Draw ByteString
writeAnywhere block = atPosition (BS.length block) (\position bytes -> pure (write position block bytes))

-- | Write a block over the bytes at a position.
write :: Int -> ByteString -> ByteString -> ByteString
write position block bytes = BS.take position bytes <> block <> BS.drop (position + BS.length block) bytes

-- | The size of a block, from 1 to the limit. Small blocks are frequent, as
-- in AFL.
blockSize :: Int -> Draw Int
blockSize limit = do
  largest <- oneOf [8, 32, 32, 128, 1500]
  between 1 (max 1 (min largest limit))

-- | A random byte, or a byte of the input.
fillByte :: ByteString -> Draw Word8
fillByte bytes = do
  fresh <- chance 50
  if fresh || BS.null bytes then randomByte else BS.index bytes <$> below (BS.length bytes)

-- | A byte of the full range, or a printable ASCII character. Many programs
-- read text, and most bytes of the full range are not valid there.
randomByte :: Draw Word8
randomByte = do
  printable <- chance 50
  fromIntegral <$> if printable then between 32 126 else below 256

encodeNumber :: Int -> Integer -> Draw ByteString
encodeNumber size number = do
  bigEndian <- chance 50
  let bytes = bigEndianBytes size number
  pure (if bigEndian then bytes else BS.reverse bytes)

-- | The low bytes of a number, with the high byte first.
bigEndianBytes :: Int -> Integer -> ByteString
bigEndianBytes size number =
  BS.pack [fromIntegral (wrapped `shiftR` (8 * position)) | position <- [size - 1, size - 2 .. 0]]
  where
    wrapped = number `mod` (1 `shiftL` (8 * size))
