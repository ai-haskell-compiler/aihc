{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Tables of bytes that a reader decodes on request.
--
-- A section holds a fixed number of tables. Each table is a list of
-- entries, and the section holds the offset of each entry. Thus a reader
-- goes directly to one entry, and it does not read the entries before it.
-- An entry that no consumer needs costs nothing.
--
-- The bytes of a section are:
--
-- 1. The number of entries of each table, and last the number of texts.
-- 2. The offset of each entry, in the order of the tables, and last the
--    offset of the end. The first byte after these numbers has offset 0.
-- 3. The bytes of the entries.
--
-- Each of these numbers has 32 bits, and its least significant byte is the
-- first. The numbers in an entry have a variable length: a byte holds
-- seven bits, the least significant bits first, and its highest bit tells
-- that one more byte follows.
--
-- The last table has the texts. Each distinct text is there one time, and
-- an entry refers to it by its number.
module Aihc.Cli.InterfaceBytes
  ( -- * Write
    Put,
    encodeSection,
    SectionTable (..),
    encodeSectionWith,
    Entries,
    appendEntry,
    putNumberOf,
    putWord,
    putInt,
    putBool,
    putText,
    putRepeatedText,
    putList,
    putMaybe,

    -- * Read
    Section,
    openSection,
    sectionBytes,
    sectionEnd,
    readEntry,
    tableList,
    tableMap,
    tableLookup,
    keyedEntry,
    EntryArray,
    tableArray,
    arrayEntry,
    Reader,
    getWord,
    getInt,
    getBool,
    getText,
    getList,
    getMaybe,
    Later (..),
    later,
    corrupt,
  )
where

import Aihc.Cbor.Buffer (ByteBuffer, byteBufferSize, newByteBuffer, putRawText, putVariableWord, putWord32, takeByteBuffer)
import Control.Monad (forM_)
import Control.Monad.ST (ST, runST)
import Data.Array.Byte (ByteArray (..))
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Primitive.Array (Array, createArray, indexArray, writeArray)
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Internal qualified as TI
import Data.Text.Internal.Validate (isValidUtf8ByteArray)
import Data.Word (Word64)
import GHC.Exts (ByteArray#, Int (I#), Int#, Word (W#), indexWord8Array#, isTrue#, sizeofByteArray#, word8ToWord#, (+#), (<#), (>=#))

-- * Write

-- | The buffer of the entries, the texts with their numbers, and the last
-- text of 'putRepeatedText' with its number.
data Output s = Output !(ByteBuffer s) !(STRef s (Map Text Int)) !(STRef s RepeatedText)

data RepeatedText = RepeatedText !Text !Int

-- | An action that writes a part of an entry.
newtype Put s = Put (Output s -> ST s ())

instance Semigroup (Put s) where
  Put left <> Put right = Put (\output -> left output *> right output)
  {-# INLINE (<>) #-}

instance Monoid (Put s) where
  mempty = Put (\_ -> pure ())

putWord :: Word64 -> Put s
putWord value = Put (\(Output buffer _ _) -> putVariableWord buffer value)

-- | A signed number. The least significant bit is the sign, so a small
-- negative number is as short as a small positive number.
putInt :: Int -> Put s
putInt value = putWord (fromIntegral ((value `shiftL` 1) `xor` (value `shiftR` 63)))

putBool :: Bool -> Put s
putBool value = putWord (if value then 1 else 0)

putText :: Text -> Put s
putText text = Put $ \(Output buffer texts _) -> textNumber texts text >>= putVariableWord buffer . fromIntegral

-- | Write a text that is frequently the same as the text of the previous
-- call, such as the package of an origin. The bytes are the bytes of
-- 'putText'. The equal text needs no search in the table of texts.
putRepeatedText :: Text -> Put s
putRepeatedText text = Put $ \(Output buffer texts repeated) -> do
  RepeatedText previous previousNumber <- readSTRef repeated
  number <-
    if previousNumber >= 0 && previous == text
      then pure previousNumber
      else do
        number <- textNumber texts text
        writeSTRef repeated (RepeatedText text number)
        pure number
  putVariableWord buffer (fromIntegral number)

-- | The number of a text. A new text gets the next number.
textNumber :: STRef s (Map Text Int) -> Text -> ST s Int
textNumber texts text = do
  known <- readSTRef texts
  case Map.lookup text known of
    Just number -> pure number
    Nothing -> do
      let number = Map.size known
      writeSTRef texts $! Map.insert text number known
      pure number

putList :: (value -> Put s) -> [value] -> Put s
putList put values = Put $ \output@(Output buffer _ _) -> do
  putVariableWord buffer (fromIntegral (length values))
  forM_ values $ \value -> case put value of Put write -> write output

putMaybe :: (value -> Put s) -> Maybe value -> Put s
putMaybe put value = case value of
  Nothing -> putWord 0
  Just item -> putWord 1 <> put item

-- | The entries of a table that grows while the writer writes the other
-- tables. An entry refers to a value by number. When the writer first meets
-- the value, it appends the entry of the value.
--
-- The entries have a buffer of their own, because the writer appends an entry
-- while it writes an entry of a different table.
data Entries s = Entries !(Output s) !(STRef s [Int]) !(STRef s Int)

-- | Append an entry, and give its number. The action must not append an entry
-- to the same table. Thus the caller first gets the numbers of the values that
-- the entry refers to.
appendEntry :: Entries s -> Put s -> ST s Int
appendEntry (Entries output@(Output buffer _ _) offsets count) (Put write) = do
  offset <- byteBufferSize buffer
  number <- readSTRef count
  before <- readSTRef offsets
  writeSTRef offsets (offset : before)
  writeSTRef count $! number + 1
  write output
  pure number

-- | Write the number that an action gives.
putNumberOf :: ST s Int -> Put s
putNumberOf number = Put (\(Output buffer _ _) -> number >>= putVariableWord buffer . fromIntegral)
{-# INLINE putNumberOf #-}

-- | A table of 'encodeSectionWith'.
data SectionTable s
  = -- | The entries of a table.
    TableOf [Put s]
  | -- | The entries of a table that are complete only after the writer wrote
    -- all tables of the first form.
    TableAfter (ST s [Put s])
  | -- | The table with the entries of 'appendEntry'.
    TableAppended

-- | The bytes of a section with the given tables.
encodeSection :: (forall s. [[Put s]]) -> BS.ByteString
encodeSection tables = encodeSectionWith (\_ -> pure (map TableOf tables))

-- | The bytes of a section. The tables can refer to the appended entries.
--
-- The offsets are in the order of the tables, and the entries are in the
-- order in which the writer writes them. The texts are last.
encodeSectionWith :: (forall s. Entries s -> ST s [SectionTable s]) -> BS.ByteString
encodeSectionWith makeTables = runST $ do
  entries <- newByteBuffer
  appended <- newByteBuffer
  textBytes <- newByteBuffer
  directory <- newByteBuffer
  offsets <- newByteBuffer
  texts <- newSTRef Map.empty
  repeated <- newSTRef (RepeatedText T.empty (-1))
  appendedOffsets <- newSTRef []
  tables <- Entries (Output appended texts repeated) appendedOffsets <$> newSTRef 0 >>= makeTables
  let output = Output entries texts repeated
      writeEntry (Put write) = byteBufferSize entries <* write output
      writeNow table = case table of
        TableOf puts -> Left <$> mapM writeEntry puts
        _ -> pure (Right table)
      writeAfter table = case table of
        Left written -> pure (Left written)
        Right (TableAfter makePuts) -> Left <$> (makePuts >>= mapM writeEntry)
        Right other -> pure (Right other)
  written <- mapM writeNow tables >>= mapM writeAfter
  appendedStart <- byteBufferSize entries
  appendedEntries <- reverse <$> readSTRef appendedOffsets
  textStart <- (appendedStart +) <$> byteBufferSize appended
  forM_ written $ \table -> do
    let positions = either id (const (map (appendedStart +) appendedEntries)) table
    putWord32 directory (fromIntegral (length positions))
    forM_ positions (putWord32 offsets . fromIntegral)
  known <- readSTRef texts
  putWord32 directory (fromIntegral (Map.size known))
  let markText = byteBufferSize textBytes >>= putWord32 offsets . fromIntegral . (textStart +)
  forM_ (IntMap.elems (IntMap.fromList [(number, text) | (text, number) <- Map.toList known])) $ \text ->
    markText *> putRawText textBytes text
  markText
  BS.concat <$> mapM takeByteBuffer [directory, offsets, entries, appended, textBytes]

-- * Read

-- | A section in memory: the bytes, the number of tables without the
-- texts, the place of the directory, the place of the entries, and the
-- place of the texts.
data Section = Section
  { sectionArray :: !ByteArray,
    -- | The position of the first number of the directory.
    sectionStart :: !Int,
    sectionTables :: !Int,
    -- | The position of the first offset.
    sectionOffsets :: !Int,
    -- | The position of the first entry.
    sectionEntries :: !Int,
    -- | The number of the entries before the texts.
    sectionFirstText :: !Int,
    -- | The number of the texts.
    sectionTextCount :: !Int,
    -- | The position of the first byte of the texts.
    sectionTextStart :: !Int,
    -- | The position after the last byte of the section.
    sectionEnd :: !Int
  }

-- | The bytes of a file as one object. The texts of its sections are
-- slices of this object.
sectionBytes :: BS.ByteString -> ByteArray
sectionBytes bytes = case SBS.toShort bytes of
  SBS.ShortByteString array -> array

-- | The section with the given number of tables at a position. The function
-- finds a section that is not complete, and texts that are not valid UTF-8.
-- It does not read the entries. The caller must compare 'sectionEnd' with
-- the end that it expects.
openSection :: Int -> ByteArray -> Int -> Either String Section
openSection tables array start
  | start < 0 || offsets > size || entries > size = Left "a section is not complete"
  | textStart < entries || end < textStart || end > size = Left "a section has invalid offsets"
  | not (isValidUtf8ByteArray array textStart (end - textStart)) = Left "the texts of a section are not valid"
  | otherwise =
      Right
        Section
          { sectionArray = array,
            sectionStart = start,
            sectionTables = tables,
            sectionOffsets = offsets,
            sectionEntries = entries,
            sectionFirstText = firstText,
            sectionTextCount = textCount,
            sectionTextStart = textStart,
            sectionEnd = end
          }
  where
    size = byteCount array
    entries = offsets + 4 * (firstText + textCount + 1)
    textStart = entries + word32At array (offsets + 4 * firstText)
    end = entries + word32At array (offsets + 4 * (firstText + textCount))
    count table = word32At array (start + 4 * table)
    offsets = start + 4 * (tables + 1)
    firstText = sum [count table | table <- [0 .. tables - 1]]
    textCount = count tables

-- | A text of a section, as a slice of the bytes.
sectionText :: Section -> Int -> Text
sectionText section number
  | number < 0 || number >= sectionTextCount section = corrupt "a number refers to no text"
  | from < sectionTextStart section || to < from || to > sectionEnd section || not (characterStart from && characterStart to) = corrupt "a text has invalid offsets"
  | otherwise = TI.text array from (to - from)
  where
    array = sectionArray section
    from = entryPosition section (sectionFirstText section + number)
    to = entryPosition section (sectionFirstText section + number + 1)
    -- The texts together are valid UTF-8. Thus a text is valid if a
    -- character starts at its first byte and at the byte after it.
    characterStart position = position == sectionEnd section || sectionByte array position .&. 0xC0 /= 0x80

tableSize :: Section -> Int -> Int
tableSize section table = word32At (sectionArray section) (sectionStart section + 4 * table)

-- | The number of entries in the tables before a table.
tableFirst :: Section -> Int -> Int
tableFirst section table = sum [tableSize section before | before <- [0 .. table - 1]]

entryPosition :: Section -> Int -> Int
entryPosition section entry = sectionEntries section + word32At (sectionArray section) (sectionOffsets section + 4 * entry)

-- | Read one entry of a table.
readEntry :: Section -> Int -> Reader value -> Int -> value
readEntry section table reader =
  let first = tableFirst section table
   in \number -> runReader section reader (entryPosition section (first + number))

-- | The entries of a table by their numbers. Each entry is a lazy value
-- that all consumers share.
--
-- The entries are in groups, and the first use of an entry makes the thunks
-- of its group only. A consumer uses a few entries of a large table.
data EntryArray value = EntryArray !Int !(Array (Array value))

-- | The number of entries in a group is 2 to the power of this number.
groupBits :: Int
groupBits = 4

-- | A table as an array. The reader decodes an entry when a consumer
-- first needs it.
tableArray :: Section -> Int -> Reader value -> EntryArray value
tableArray section table reader =
  EntryArray size (buildArray ((size + groupSize - 1) `shiftR` groupBits) group)
  where
    size = tableSize section table
    groupSize = 1 `shiftL` groupBits
    entry = readEntry section table reader
    group number =
      let first = number `shiftL` groupBits
       in buildArray (min groupSize (size - first)) (\position -> entry (first + position))

buildArray :: Int -> (Int -> value) -> Array value
buildArray size value =
  createArray size (corrupt "an array has no value") $ \array ->
    let fill position
          | position >= size = pure ()
          | otherwise = writeArray array position (value position) *> fill (position + 1)
     in fill 0

-- | The entry of an array that a number in the bytes refers to.
arrayEntry :: EntryArray value -> Int -> value
arrayEntry (EntryArray size groups) number
  | number >= 0 && number < size = indexArray (indexArray groups (number `shiftR` groupBits)) (number .&. (1 `shiftL` groupBits - 1))
  | otherwise = corrupt "a number refers to no entry"
{-# INLINE arrayEntry #-}

byteCount :: ByteArray -> Int
byteCount (ByteArray array) = I# (sizeofByteArray# array)

-- | The byte at a position. The position must be in the array.
sectionByte :: ByteArray -> Int -> Word
sectionByte (ByteArray array) (I# position) = W# (word8ToWord# (indexWord8Array# array position))

word32At :: ByteArray -> Int -> Int
word32At (ByteArray array) position@(I# start)
  | position < 0 || position + 4 > I# (sizeofByteArray# array) = corrupt "a number is after the end"
  | otherwise = byte start .|. (byte (start +# 1#) `shiftL` 8) .|. (byte (start +# 2#) `shiftL` 16) .|. (byte (start +# 3#) `shiftL` 24)
  where
    byte offset = fromIntegral (W# (word8ToWord# (indexWord8Array# array offset))) :: Int

-- | Stop on bytes that no writer makes.
corrupt :: String -> value
corrupt message = error ("corrupt interface artifact: " <> message)

-- | A reader of the parts of an entry. It gives the position after the
-- part, and the value in weak head normal form.
newtype Reader value = Reader (Section -> Int# -> (# Int#, value #))

runReader :: Section -> Reader value -> Int -> value
runReader section (Reader reader) (I# position) = case reader section position of
  (# _, value #) -> value

instance Functor Reader where
  fmap f (Reader reader) = Reader $ \section position -> case reader section position of
    (# next, value #) -> let !result = f value in (# next, result #)
  {-# INLINE fmap #-}

instance Applicative Reader where
  pure value = Reader (\_ position -> (# position, value #))
  {-# INLINE pure #-}
  Reader getFunction <*> Reader getArgument = Reader $ \section position -> case getFunction section position of
    (# next, function #) -> case getArgument section next of
      (# end, argument #) -> let !result = function argument in (# end, result #)
  {-# INLINE (<*>) #-}

instance Monad Reader where
  Reader reader >>= continue = Reader $ \section position -> case reader section position of
    (# next, value #) -> case continue value of
      Reader rest -> rest section next
  {-# INLINE (>>=) #-}

-- | The section of the entry.
getSection :: Reader Section
getSection = Reader (\section position -> (# position, section #))
{-# INLINE getSection #-}

getWord :: Reader Int
getWord = Reader $ \section position -> case sectionArray section of
  ByteArray array -> variableWord array position
{-# INLINE getWord #-}

-- | Most numbers have one byte.
variableWord :: ByteArray# -> Int# -> (# Int#, Int #)
variableWord array position
  | isTrue# (position >=# sizeofByteArray# array) = (# position, corrupt "a number is after the end" #)
  | byte < 128 = (# position +# 1#, byte #)
  | otherwise = more (byte .&. 127) 7 (position +# 1#)
  where
    byte = byteAt position
    byteAt offset = fromIntegral (W# (word8ToWord# (indexWord8Array# array offset))) :: Int
    more :: Int -> Int -> Int# -> (# Int#, Int #)
    more !total !shift offset
      | isTrue# (offset <# sizeofByteArray# array) && shift < 64 =
          let next = byteAt offset
              total' = total .|. ((next .&. 127) `shiftL` shift)
           in if next < 128 then (# offset +# 1#, total' #) else more total' (shift + 7) (offset +# 1#)
      | otherwise = (# offset, corrupt "a number has no end" #)

getInt :: Reader Int
getInt = decode <$> getWord
  where
    -- The shift must not copy the sign bit.
    decode value = fromIntegral ((fromIntegral value :: Word64) `shiftR` 1) `xor` negate (value .&. 1)

getBool :: Reader Bool
getBool = (/= 0) <$> getWord

getText :: Reader Text
getText = do
  number <- getWord
  section <- getSection
  pure $! sectionText section number

getList :: Reader value -> Reader [value]
getList (Reader reader) = Reader $ \section position -> case getWord of
  Reader word -> case word section position of
    (# start, count #) ->
      let go remaining offset
            | remaining <= (0 :: Int) = (# offset, [] #)
            | otherwise = case reader section offset of
                (# next, !value #) -> case go (remaining - 1) next of
                  (# end, values #) -> (# end, value : values #)
       in go count start

getMaybe :: Reader value -> Reader (Maybe value)
getMaybe reader = do
  tag <- getWord
  if tag == 0 then pure Nothing else Just <$> reader

-- | A value that the reader decodes when a consumer first needs it.
data Later value = Later value

-- | Decode the rest of an entry on request. The reader must be the last
-- part of the entry, because it gives no position.
later :: Reader value -> Reader (Later value)
later reader = Reader $ \section position -> (# position, Later (runReader section reader (I# position)) #)

-- | The key of an entry, and its value on request.
keyedEntry :: Reader key -> (key -> Reader value) -> Reader (key, value)
keyedEntry getKey getValue = do
  key <- getKey
  Later value <- later (getValue key)
  pure (key, value)
{-# INLINE keyedEntry #-}

-- | A table as a map. The writer puts the entries in the order of the keys.
tableMap :: Section -> Int -> Reader (key, value) -> Map key value
tableMap section number reader = LazyMap.fromDistinctAscList (tableList section number reader)
{-# INLINE tableMap #-}

-- | Find the value of a key in a table. The writer puts the entries in the
-- order of the keys. The function reads only the entries that the search
-- compares, thus a few searches cost less than a map of the table.
tableLookup :: (Ord key) => Section -> Int -> Reader (key, value) -> key -> Maybe value
tableLookup section number reader key = search 0 (tableSize section number)
  where
    entry = readEntry section number reader
    search low high
      | low >= high = Nothing
      | otherwise =
          let middle = (low + high) `div` 2
              (found, value) = entry middle
           in case compare key found of
                LT -> search low middle
                EQ -> Just value
                GT -> search (middle + 1) high
{-# INLINE tableLookup #-}

-- | The entries of a table.
tableList :: Section -> Int -> Reader value -> [value]
tableList section number reader = map (readEntry section number reader) [0 .. tableSize section number - 1]
{-# INLINE tableList #-}
