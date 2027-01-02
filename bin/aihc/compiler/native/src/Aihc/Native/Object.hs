{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Direct native object generation into mutable section buffers.
--
-- An 'Object' owns one buffer per section: a run of 64 KB pinned chunks
-- that the assembler writes machine words into as it walks the instruction
-- stream, together with unboxed columns of the labels it defined and the
-- fixups it still owes. Nothing is allocated per instruction beyond the
-- bytes themselves: a word is a store, a label is a column write, and a
-- fixup is a row. Symbols are interned to numbers as they arrive, so the
-- layout that turns the buffers into an 'Image' indexes arrays rather than
-- comparing names, and a fixup this object resolves on its own is patched
-- into the buffer in place rather than copied through a patch list.
--
-- Everything lives in 'ST', so an object assembled from a list of
-- statements is a pure function of that list, and a chunk becomes the
-- payload of its section without a copy once the buffer is frozen.
module Aihc.Native.Object
  ( Object,
    newObject,
    assembleObject,
    applyAll,
    currentSectionRole,
    selectSection,
    addGlobal,
    Item (..),
    Fixup (..),
    emitItem,
    emitItems,
    emitAlign,
    sealFunction,
    Template (..),
    captureTemplate,
    placeTemplate,
    layoutObject,
    layoutObjectWith,
    mergeImages,
    FixupKind (..),
    Image (..),
    ImageSection (..),
    imageMetadata,
    Name (..),
    nameText,
    ObjectError (..),
    Relocation (..),
    Relocations,
    relocationCount,
    relocationAt,
    relocationList,
    relocationOffsetAt,
    relocationKindAt,
    relocationSymbolAt,
    relocationAddendAt,
    sliceRelocations,
    ascendingRelocations,
    SectionRole (..),
    Symbol (..),
    pokeWord32,
    pokeWord64,
  )
where

import Control.Monad (filterM, when)
import Control.Monad.ST (runST)
import Data.Array (Array, listArray, (!))
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short (toShort)
import Data.ByteString.Short.Internal (ShortByteString (SBS), fromShort)
import Data.Int (Int32, Int64, Int8)
import Data.IntMap.Strict qualified as IntMap
import Data.List (mapAccumL, sortBy, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Primitive.ByteArray (ByteArray (..), MutableByteArray (..), copyByteArray, copyMutableByteArray, moveByteArray, newByteArray, newPinnedByteArray, readByteArray, sizeofByteArray, unsafeFreezeByteArray, writeByteArray)
import Data.Primitive.MutVar (MutVar, modifyMutVar', newMutVar, readMutVar, writeMutVar)
import Data.Ord (comparing)
import Data.Primitive.PrimArray (MutablePrimArray, newPrimArray, readPrimArray, setPrimArray, writePrimArray)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Vector.Generic.Mutable qualified as MG
import Data.Vector.Mutable qualified as MV
import Data.Vector.Unboxed qualified as U
import Data.Vector.Unboxed.Mutable qualified as MU
import Data.Word (Word8)
import GHC.Exts (Int (..), readWord8ArrayAsWord32#, writeWord8ArrayAsWord32#, writeWord8ArrayAsWord64#)
import GHC.ST (ST (..))
import GHC.Word (Word32 (..), Word64 (..))

data SectionRole
  = TextSection
  | TextConstantsSection
  | ReadOnlySection
  | -- | Data that the program does not change, but that holds the address
    -- of a symbol. In a position-independent executable, the dynamic loader
    -- writes these addresses at load time and then makes the pages
    -- read-only (RELRO). Thus the data must not be in the read-only
    -- segment, or the executable needs text relocations.
    RelocatedReadOnlySection
  | DataSection
  | -- | The registry of info table sources. Each unit built with an info
    -- table map puts the address of its table here. The linker joins the
    -- sections of all objects into one array, and keeps it, also when no
    -- code names it. The runtime reads the array between the start and the
    -- end symbols that the linker gives for the section.
    InfoSourcesSection
  | NoExecuteStackSection
  deriving (Enum, Eq, Ord, Show)

data FixupKind
  = Arm64Branch26
  | -- | A long bit branch: an inverse bit test skips this unconditional
    -- branch. Relaxation replaces the pair when the bit test reaches.
    Arm64BitBranch26
  | -- | A long conditional branch: an inverse @b.cond@, @cbz@, or @cbnz@
    -- skips this unconditional branch. Relaxation replaces the pair when
    -- the conditional branch reaches.
    Arm64CondBranch26
  | Arm64Branch19
  | Arm64Adr21
  | Arm64Page21
  | Arm64PageOffset12
  | -- | The page of the Global Offset Table entry of a symbol, and the
    -- offset of that entry in its page. The linker gives a symbol from a
    -- shared library an entry, and it relaxes the pair to a direct page
    -- address for a symbol in the executable.
    Arm64GotPage21
  | Arm64GotPageOffset12
  | -- | The 32-bit distance between two symbols. Mach-O has two records for
    -- one word: one adds the address of a symbol, and one subtracts the
    -- address of the base symbol. Give the fixup that adds first, with a width
    -- of zero, and then the base with the word.
    Arm64Distance32
  | Arm64DistanceBase32
  | -- | The 32-bit distance from the word to a symbol, for ELF. The addend
    -- moves the start of the distance.
    Arm64Pc32
  | Absolute64
  | X86Pc32
  | X86Plt32
  | -- | The 32-bit displacement of a @jmp@ (@e9@) or a @jcc@ (@0f 8x@) to a
    -- private label. When the object seals the function, it changes the
    -- instruction to the 2-byte form if the label is near.
    X86Branch32
  | -- | A RIP-relative load from the Global Offset Table entry of a symbol
    -- (@R_X86_64_REX_GOTPCRELX@). The linker relaxes the load to @lea@ for
    -- a symbol in the executable.
    X86GotPcRelX
  deriving (Enum, Eq, Show)

-- | What a label or a fixup names: a symbol, by its text, or a label private
-- to the object, by a number. A private label carries its text only for
-- rendering; the assembler never compares or stores it.
data Name
  = SymbolName !Text
  | LocalName !Int Text

instance Eq Name where
  SymbolName left == SymbolName right = left == right
  LocalName left _ == LocalName right _ = left == right
  _ == _ = False

instance Ord Name where
  compare (LocalName left _) (LocalName right _) = compare left right
  compare (LocalName _ _) (SymbolName _) = LT
  compare (SymbolName _) (LocalName _ _) = GT
  compare (SymbolName left) (SymbolName right) = compare left right

instance Show Name where
  showsPrec precedence name = showsPrec precedence (nameText name)

nameText :: Name -> Text
nameText name =
  case name of
    SymbolName text -> text
    LocalName _ text -> text

-- | A place in a section whose bytes depend on the address of a symbol. The
-- width is the number of bytes the fixup occupies and the word is the value
-- written there before the address is known: the encoded instruction for a
-- branch, and zero for an absolute slot.
data Fixup = Fixup
  { fixupKind :: !FixupKind,
    fixupTarget :: !Name,
    fixupAddend :: !Int64,
    fixupWidth :: !Int,
    fixupWord :: !Word64
  }
  deriving (Eq, Show)

-- | One thing an encoder adds to the current section.
data Item
  = Bytes !ByteString
  | -- | A little-endian word of the given byte width.
    Word !Int !Word64
  | Label !Name
  | -- | A label that is the given number of bytes after this position.
    LabelAfter !Int !Name
  | -- | A symbol at a point that the code before it runs into. It starts no
    -- atom, so a linker keeps the code before and after it together.
    InnerLabel !Text
  | Apply !Fixup
  deriving (Eq, Show)

data Symbol = Symbol
  { symbolName :: !Text,
    symbolGlobal :: !Bool,
    symbolSection :: !(Maybe SectionRole),
    symbolOffset :: !Word64,
    -- | The distance of the symbol from the start of its atom. The symbol of
    -- a static object with a pointer tag is not at the start of the object.
    symbolTag :: !Word64,
    -- | The symbol is inside the atom of the symbol before it. See
    -- 'InnerLabel'.
    symbolInner :: !Bool
  }
  deriving (Eq, Show)

-- | A place whose bytes the linker fills in. The symbol is a position in
-- 'imageSymbols', so an object writer never looks a name up again.
data Relocation = Relocation
  { relocationOffset :: !Word64,
    relocationKind :: !FixupKind,
    relocationSymbol :: !Int,
    relocationAddend :: !Int64
  }
  deriving (Eq, Show)

-- | The relocations of a section, in four unboxed columns. A large object
-- has millions of relocations. A list of 'Relocation' values uses
-- approximately 110 bytes for each relocation, because each field is a
-- separate heap object. The columns use 21 bytes for each relocation.
data Relocations = Relocations
  { relocationOffsets :: !(U.Vector Word64),
    relocationKinds :: !(U.Vector Word8),
    relocationSymbols :: !(U.Vector Int32),
    relocationAddends :: !(U.Vector Int64)
  }
  deriving (Eq)

instance Show Relocations where
  showsPrec precedence = showsPrec precedence . relocationList

relocationCount :: Relocations -> Int
relocationCount = U.length . relocationOffsets
{-# INLINE relocationCount #-}

relocationOffsetAt :: Relocations -> Int -> Word64
relocationOffsetAt relocations = U.unsafeIndex (relocationOffsets relocations)
{-# INLINE relocationOffsetAt #-}

relocationKindAt :: Relocations -> Int -> FixupKind
relocationKindAt relocations index = toEnum (fromIntegral (U.unsafeIndex (relocationKinds relocations) index))
{-# INLINE relocationKindAt #-}

relocationSymbolAt :: Relocations -> Int -> Int
relocationSymbolAt relocations index = fromIntegral (U.unsafeIndex (relocationSymbols relocations) index)
{-# INLINE relocationSymbolAt #-}

relocationAddendAt :: Relocations -> Int -> Int64
relocationAddendAt relocations = U.unsafeIndex (relocationAddends relocations)
{-# INLINE relocationAddendAt #-}

-- | One relocation, by its position.
relocationAt :: Relocations -> Int -> Relocation
relocationAt relocations index =
  Relocation
    { relocationOffset = relocationOffsetAt relocations index,
      relocationKind = relocationKindAt relocations index,
      relocationSymbol = relocationSymbolAt relocations index,
      relocationAddend = relocationAddendAt relocations index
    }

-- | The relocations, made one at a time as the list is read.
relocationList :: Relocations -> [Relocation]
relocationList relocations = map (relocationAt relocations) [0 .. relocationCount relocations - 1]

-- | The relocations from a position, for a count. The result shares the
-- columns.
sliceRelocations :: Int -> Int -> Relocations -> Relocations
sliceRelocations start count (Relocations offsets kinds symbols addends) =
  Relocations (U.slice start count offsets) (U.slice start count kinds) (U.slice start count symbols) (U.slice start count addends)

-- | The relocations in ascending offset order. Relocations at the same
-- offset keep their order. Relocations that already ascend stay as they
-- are, without a copy.
ascendingRelocations :: Relocations -> Relocations
ascendingRelocations relocations
  | and [relocationOffsetAt relocations index <= relocationOffsetAt relocations (index + 1) | index <- [0 .. relocationCount relocations - 2]] = relocations
  | otherwise = relocationsFromList (sortOn relocationOffset (relocationList relocations))

relocationsFromList :: [Relocation] -> Relocations
relocationsFromList relocations =
  Relocations
    (U.fromList (map relocationOffset relocations))
    (U.fromList (map (fromIntegral . fromEnum . relocationKind) relocations))
    (U.fromList (map (fromIntegral . relocationSymbol) relocations))
    (U.fromList (map relocationAddend relocations))

-- | The relocations ascend by offset.
data ImageSection = ImageSection
  { imageSectionRole :: !SectionRole,
    imageSectionAlignment :: !Int,
    imageSectionSize :: !Word64,
    imageSectionBytes :: !BL.ByteString,
    imageSectionRelocations :: !Relocations
  }
  deriving (Eq, Show)

-- | The symbols are in ascending name order, and every 'relocationSymbol' is
-- a position in that list.
data Image = Image
  { imageSections :: ![ImageSection],
    imageSymbols :: ![Symbol]
  }
  deriving (Eq, Show)

-- | Remove payload references from metadata used after section output.
imageMetadata :: Image -> Image
imageMetadata image = image {imageSections = map (\section -> section {imageSectionBytes = BL.empty}) (imageSections image)}

data ObjectError
  = ObjectNoSection
  | ObjectDuplicateSymbol !Text
  | ObjectMissingSymbol !Text
  | ObjectInvalidAlignment !Int
  | ObjectDisplacementOutOfRange !Text
  | ObjectInvalidFixup !FixupKind
  | ObjectInvalidInput !Text
  | ObjectSizeOverflow !Text
  deriving (Eq, Show)

ok :: Either ObjectError ()
ok = Right ()

-- | Run actions until the first that fails.
applyAll :: (value -> ST s (Either err ())) -> [value] -> ST s (Either err ())
applyAll action = go
  where
    go values =
      case values of
        [] -> pure (Right ())
        value : rest -> do
          result <- action value
          case result of
            Left err -> pure (Left err)
            Right () -> go rest
{-# INLINE applyAll #-}

-- Columns

-- | A growable vector whose cells past the end read as a default.
data Column v s value = Column !value !(MutVar s (v s value))

newColumn :: (MG.MVector v value) => value -> Int -> ST s (Column v s value)
newColumn fallback capacity = Column fallback <$> (MG.replicate capacity fallback >>= newMutVar)
{-# INLINE newColumn #-}

readColumn :: (MG.MVector v value) => Column v s value -> Int -> ST s value
readColumn (Column fallback ref) index = do
  vector <- readMutVar ref
  if index < MG.length vector
    then MG.unsafeRead vector index
    else pure fallback
{-# INLINE readColumn #-}

writeColumn :: (MG.MVector v value) => Column v s value -> Int -> value -> ST s ()
writeColumn (Column fallback ref) index value = do
  vector <- readMutVar ref
  let size = MG.length vector
  grown <-
    if index < size
      then pure vector
      else do
        let size' = max (index + 1) (2 * size)
        larger <- MG.unsafeGrow vector (size' - size)
        MG.set (MG.unsafeSlice size (size' - size) larger) fallback
        writeMutVar ref larger
        pure larger
  MG.unsafeWrite grown index value
{-# INLINE writeColumn #-}

type Unboxed = Column MU.MVector

type Boxed = Column MV.MVector

undefinedSection :: Int8
undefinedSection = -1

-- Sections

chunkBytes :: Int
chunkBytes = 65536

chunkShift :: Int
chunkShift = 16

chunkMask :: Int
chunkMask = chunkBytes - 1

-- | The bytes of one section and the fixups recorded over them. A fixup
-- row names its target by symbol number, or by @-1 - local@ for a private
-- label.
--
-- The events are the things that 'relaxBranches' must move when it makes a
-- branch shorter: the branch fixups, and the labels and alignments
-- after the first of them. Nothing before the first such branch moves, so
-- the section records no event until it has one. An event code is
-- @payload * 4 + tag@ (see 'eventLocal').
data Section s = Section
  { sectionRole :: !SectionRole,
    -- | The size, the alignment power, the chunk count, the fixup count,
    -- the number of leading fixups that 'sealFunction' has already
    -- examined, and the event count.
    sectionCounters :: !(MutablePrimArray s Int),
    sectionChunks :: !(Boxed s (MutableByteArray s)),
    fixupOffsets :: !(Unboxed s Int),
    fixupAddends :: !(Unboxed s Int64),
    fixupTargets :: !(Unboxed s Int),
    fixupKinds :: !(Unboxed s Word8),
    eventOffsets :: !(Unboxed s Int),
    eventCodes :: !(Unboxed s Int),
    -- | The fill of each alignment event, latest first.
    eventFills :: !(MutVar s [ByteString])
  }

counterSize, counterAlignment, counterChunks, counterFixups, counterSealed, counterEvents :: Int
counterSize = 0
counterAlignment = 1
counterChunks = 2
counterFixups = 3
counterSealed = 4
counterEvents = 5

-- | The event tags: a private label (payload: its number), a symbol (its
-- number), a relaxable branch fixup (its row), and an alignment (its power).
eventLocal, eventSymbol, eventBranch, eventAlign :: Int
eventLocal = 0
eventSymbol = 1
eventBranch = 2
eventAlign = 3

newSection :: SectionRole -> ST s (Section s)
newSection role = do
  counters <- newPrimArray 6
  setPrimArray counters 0 6 0
  -- The chunk column is never read past its count, so its default is
  -- never observed; the first chunk stands in for it.
  first <- newPinnedByteArray chunkBytes
  Section role counters
    <$> newColumn first 4
    <*> newColumn 0 64
    <*> newColumn 0 64
    <*> newColumn 0 64
    <*> newColumn 0 64
    <*> newColumn 0 0
    <*> newColumn 0 0
    <*> newMutVar []

-- | Record an event at an offset.
recordEvent :: Section s -> Int -> Int -> Int -> ST s ()
recordEvent section offset tag payload = do
  count <- readPrimArray (sectionCounters section) counterEvents
  writeColumn (eventOffsets section) count offset
  writeColumn (eventCodes section) count (payload * 4 + tag)
  writePrimArray (sectionCounters section) counterEvents (count + 1)

-- | Record a label or an alignment event, if a branch event comes before it.
recordLaterEvent :: Section s -> Int -> Int -> Int -> ST s ()
recordLaterEvent section offset tag payload = do
  count <- readPrimArray (sectionCounters section) counterEvents
  when (count > 0) (recordEvent section offset tag payload)

sectionSize :: Section s -> ST s Int
sectionSize section = readPrimArray (sectionCounters section) counterSize
{-# INLINE sectionSize #-}

-- | The chunk with the given index, allocated when it is the next one.
chunkAt :: Section s -> Int -> ST s (MutableByteArray s)
chunkAt section index = do
  count <- readPrimArray (sectionCounters section) counterChunks
  if index < count
    then readColumn (sectionChunks section) index
    else do
      chunk <- newPinnedByteArray chunkBytes
      writeColumn (sectionChunks section) count chunk
      writePrimArray (sectionCounters section) counterChunks (count + 1)
      pure chunk

-- | Store a word at a byte offset that can have any alignment. Each host of
-- the compiler is little-endian, so the bytes are in the order of the object.
pokeWord64 :: MutableByteArray s -> Int -> Word64 -> ST s ()
pokeWord64 (MutableByteArray array) (I# offset) (W64# value) =
  ST $ \state -> case writeWord8ArrayAsWord64# array offset value state of
    state' -> (# state', () #)
{-# INLINE pokeWord64 #-}

pokeWord32 :: MutableByteArray s -> Int -> Word32 -> ST s ()
pokeWord32 (MutableByteArray array) (I# offset) (W32# value) =
  ST $ \state -> case writeWord8ArrayAsWord32# array offset value state of
    state' -> (# state', () #)
{-# INLINE pokeWord32 #-}

peekWord32 :: MutableByteArray s -> Int -> ST s Word32
peekWord32 (MutableByteArray array) (I# offset) =
  ST $ \state -> case readWord8ArrayAsWord32# array offset state of
    (# state', value #) -> (# state', W32# value #)
{-# INLINE peekWord32 #-}

-- | Store a little-endian word inside one chunk.
pokeWord :: MutableByteArray s -> Int -> Int -> Word64 -> ST s ()
pokeWord chunk offset width value
  | width == 4 = pokeWord32 chunk offset (fromIntegral value)
  | otherwise = go 0
  where
    go index =
      when (index < width) $ do
        writeByteArray chunk (offset + index) (fromIntegral (value `shiftR` (8 * index)) :: Word8)
        go (index + 1)

readByte :: MutableByteArray s -> Int -> ST s Word8
readByte = readByteArray
{-# INLINE readByte #-}

-- | Load a little-endian word from inside one chunk.
peekWord :: MutableByteArray s -> Int -> Int -> ST s Word64
peekWord chunk offset width
  | width == 4 = fromIntegral <$> peekWord32 chunk offset
  | otherwise = go 0 0
  where
    go index !value
      | index < width = do
          byte <- readByte chunk (offset + index)
          go (index + 1) (value .|. (fromIntegral byte `shiftL` (8 * index)))
      | otherwise = pure value

-- | Append one byte.
emitByte :: Section s -> Word8 -> ST s ()
emitByte section value = do
  size <- sectionSize section
  chunk <- chunkAt section (size `shiftR` chunkShift)
  writeByteArray chunk (size .&. chunkMask) value
  writePrimArray (sectionCounters section) counterSize (size + 1)

-- | Append a little-endian word of at most eight bytes. The store always
-- writes eight bytes when the chunk has the space. The bytes past the new
-- end have no meaning: the next append writes over them, and
-- 'freezeSection' cuts them off.
emitWord :: Section s -> Int -> Word64 -> ST s ()
emitWord section width value = do
  size <- sectionSize section
  let within = size .&. chunkMask
  if within + 8 <= chunkBytes
    then do
      chunk <- chunkAt section (size `shiftR` chunkShift)
      pokeWord64 chunk within value
      writePrimArray (sectionCounters section) counterSize (size + width)
    else mapM_ (\index -> emitByte section (fromIntegral (value `shiftR` (8 * index)))) [0 .. width - 1]

-- | Append bytes.
emitBytes :: Section s -> ByteString -> ST s ()
emitBytes section value = emitByteArray section (case toShort value of SBS array -> ByteArray array) (BS.length value)

-- | Append the given count of bytes from the start of an array.
emitByteArray :: Section s -> ByteArray -> Int -> ST s ()
emitByteArray section source total = go 0
  where
    go done =
      when (done < total) $ do
        size <- sectionSize section
        let within = size .&. chunkMask
            count = min (total - done) (chunkBytes - within)
        chunk <- chunkAt section (size `shiftR` chunkShift)
        copyByteArray chunk within source done count
        writePrimArray (sectionCounters section) counterSize (size + count)
        go (done + count)

-- | Read a little-endian word at an offset.
readWordAt :: Section s -> Int -> Int -> ST s Word64
readWordAt section offset width = do
  let within = offset .&. chunkMask
  if within + width <= chunkBytes
    then do
      chunk <- chunkAt section (offset `shiftR` chunkShift)
      peekWord chunk within width
    else do
      bytes <-
        mapM
          ( \index -> do
              chunk <- chunkAt section ((offset + index) `shiftR` chunkShift)
              readByte chunk ((offset + index) .&. chunkMask)
          )
          [0 .. width - 1]
      pure (foldr (\byte value -> (value `shiftL` 8) .|. fromIntegral byte) 0 bytes)

-- | Write a little-endian word at an offset.
writeWordAt :: Section s -> Int -> Int -> Word64 -> ST s ()
writeWordAt section offset width value = do
  let within = offset .&. chunkMask
  if within + width <= chunkBytes
    then do
      chunk <- chunkAt section (offset `shiftR` chunkShift)
      pokeWord chunk within width value
    else
      mapM_
        ( \index -> do
            chunk <- chunkAt section ((offset + index) `shiftR` chunkShift)
            writeByteArray chunk ((offset + index) .&. chunkMask) (fromIntegral (value `shiftR` (8 * index)) :: Word8)
        )
        [0 .. width - 1]

-- | Every byte of the section, sharing the chunk memory. Nothing writes to
-- the section afterwards.
freezeSection :: Section s -> ST s BL.ByteString
freezeSection section = do
  size <- sectionSize section
  count <- readPrimArray (sectionCounters section) counterChunks
  pieces <-
    mapM
      ( \index -> do
          ByteArray frozen <- readColumn (sectionChunks section) index >>= unsafeFreezeByteArray
          -- 'relaxBranches' can make the section shorter, so a chunk can
          -- be partly or fully past the end.
          let width = max 0 (min chunkBytes (size - index * chunkBytes))
          -- The chunk is pinned, so this shares it rather than copying.
          pure (BS.take width (fromShort (SBS frozen)))
      )
      [0 .. count - 1]
  pure (BL.fromChunks pieces)

-- | A fixup row, read back for resolution.
data FixupRow = FixupRow
  { fixupRowOffset :: !Int,
    fixupRowAddend :: !Int64,
    fixupRowTarget :: !Int,
    fixupRowKind :: !FixupKind
  }

readFixup :: Section s -> Int -> ST s FixupRow
readFixup section row =
  FixupRow
    <$> readColumn (fixupOffsets section) row
    <*> readColumn (fixupAddends section) row
    <*> readColumn (fixupTargets section) row
    <*> (toEnum . fromIntegral <$> readColumn (fixupKinds section) row)

writeFixup :: Section s -> Int -> FixupRow -> ST s ()
writeFixup section row fixup = do
  writeColumn (fixupOffsets section) row (fixupRowOffset fixup)
  writeColumn (fixupAddends section) row (fixupRowAddend fixup)
  writeColumn (fixupTargets section) row (fixupRowTarget fixup)
  writeColumn (fixupKinds section) row (fromIntegral (fromEnum (fixupRowKind fixup)))

-- Objects

-- | An object under construction.
data Object s = Object
  { objectCurrent :: !(MutVar s (Maybe (Section s))),
    objectSections :: !(MutVar s (Map SectionRole (Section s))),
    -- | The sections in the order they were first selected, latest first.
    objectOrder :: !(MutVar s [SectionRole]),
    objectSymbolIds :: !(MutVar s (Map Text Int)),
    -- | The text of every symbol, latest first.
    objectSymbolNames :: !(MutVar s [Text]),
    objectSymbolCount :: !(MutablePrimArray s Int),
    objectSymbolOffsets :: !(Unboxed s Int),
    -- | The section a symbol is defined in, or -1.
    objectSymbolSections :: !(Unboxed s Int8),
    objectSymbolGlobals :: !(Unboxed s Bool),
    -- | The distance of a symbol from the start of its atom.
    objectSymbolTags :: !(Unboxed s Int),
    -- | Whether a symbol starts no atom. See 'InnerLabel'.
    objectSymbolInners :: !(Unboxed s Bool),
    -- | Private labels, by number.
    objectLocalOffsets :: !(Unboxed s Int),
    objectLocalSections :: !(Unboxed s Int8)
  }

newObject :: ST s (Object s)
newObject = do
  count <- newPrimArray 1
  writePrimArray count 0 0
  Object
    <$> newMutVar Nothing
    <*> newMutVar Map.empty
    <*> newMutVar []
    <*> newMutVar Map.empty
    <*> newMutVar []
    <*> pure count
    <*> newColumn 0 256
    <*> newColumn undefinedSection 256
    <*> newColumn False 256
    <*> newColumn 0 256
    <*> newColumn False 256
    <*> newColumn 0 256
    <*> newColumn undefinedSection 256

-- | Build an object, lay it out, and encode it. The object exists only
-- inside the call, so the result is a pure function of the builder.
assembleObject :: (ObjectError -> err) -> (Image -> Either ObjectError BL.ByteString) -> (forall s. Object s -> ST s (Either err ())) -> Either err BL.ByteString
assembleObject wrap encode build = runST $ do
  object <- newObject
  result <- build object
  case result of
    Left err -> pure (Left err)
    Right () -> either (Left . wrap) (either (Left . wrap) Right . encode) <$> layoutObject object

currentSectionRole :: Object s -> ST s (Maybe SectionRole)
currentSectionRole object = fmap sectionRole <$> readMutVar (objectCurrent object)

selectSection :: SectionRole -> Object s -> ST s ()
selectSection role object = do
  current <- readMutVar (objectCurrent object)
  case current of
    Just section | sectionRole section == role -> pure ()
    _ -> do
      sections <- readMutVar (objectSections object)
      section <- case Map.lookup role sections of
        Just section -> pure section
        Nothing -> do
          section <- newSection role
          writeMutVar (objectSections object) $! Map.insert role section sections
          modifyMutVar' (objectOrder object) (role :)
          pure section
      writeMutVar (objectCurrent object) (Just section)

-- | The number of a symbol, assigned on first sight.
internSymbol :: Object s -> Text -> ST s Int
internSymbol object name = do
  ids <- readMutVar (objectSymbolIds object)
  case Map.lookup name ids of
    Just identifier -> pure identifier
    Nothing -> do
      identifier <- readPrimArray (objectSymbolCount object) 0
      writePrimArray (objectSymbolCount object) 0 (identifier + 1)
      writeColumn (objectSymbolSections object) identifier undefinedSection
      -- The map is evaluated before the store. The object can be in the
      -- shared heap of the runtime, and a store of a young thunk into it
      -- stops all the capabilities for an escape collection.
      writeMutVar (objectSymbolIds object) $! Map.insert name identifier ids
      modifyMutVar' (objectSymbolNames object) (name :)
      pure identifier

addGlobal :: Text -> Object s -> ST s ()
addGlobal name object = do
  identifier <- internSymbol object name
  writeColumn (objectSymbolGlobals object) identifier True

localText :: Int -> Text
localText identifier = ".L" <> T.show identifier

defineLabel :: Object s -> Section s -> Int -> Name -> ST s (Either ObjectError ())
defineLabel object section offset name = do
  size <- (+ offset) <$> sectionSize section
  let role = fromIntegral (fromEnum (sectionRole section)) :: Int8
  case name of
    SymbolName text -> do
      identifier <- internSymbol object text
      defined <- readColumn (objectSymbolSections object) identifier
      if defined /= undefinedSection
        then pure (Left (ObjectDuplicateSymbol text))
        else do
          writeColumn (objectSymbolOffsets object) identifier size
          writeColumn (objectSymbolTags object) identifier offset
          writeColumn (objectSymbolSections object) identifier role
          recordLaterEvent section size eventSymbol identifier
          pure ok
    LocalName identifier _ -> do
      defined <- readColumn (objectLocalSections object) identifier
      if defined /= undefinedSection
        then pure (Left (ObjectDuplicateSymbol (localText identifier)))
        else do
          writeColumn (objectLocalOffsets object) identifier size
          writeColumn (objectLocalSections object) identifier role
          recordLaterEvent section size eventLocal identifier
          pure ok

-- | Append one item to the current section.
emitItem :: Object s -> Item -> ST s (Either ObjectError ())
emitItem object item = do
  current <- readMutVar (objectCurrent object)
  case current of
    Nothing -> pure (Left ObjectNoSection)
    Just section ->
      case item of
        Word width value -> emitWord section width value >> pure ok
        Bytes value -> emitBytes section value >> pure ok
        Label name -> defineLabel object section 0 name
        LabelAfter offset name -> defineLabel object section offset name
        InnerLabel name -> do
          identifier <- internSymbol object name
          writeColumn (objectSymbolInners object) identifier True
          defineLabel object section 0 (SymbolName name)
        Apply fixup -> do
          size <- sectionSize section
          target <- case fixupTarget fixup of
            SymbolName text -> internSymbol object text
            LocalName identifier _ -> pure (-1 - identifier)
          emitWord section (fixupWidth fixup) (fixupWord fixup)
          row <- readPrimArray (sectionCounters section) counterFixups
          writePrimArray (sectionCounters section) counterFixups (row + 1)
          writeFixup section row (FixupRow size (fixupAddend fixup) target (fixupKind fixup))
          when (relaxableBranch (fixupKind fixup)) (recordEvent section size eventBranch row)
          pure ok

-- | Append a run of items to the current section.
emitItems :: Object s -> [Item] -> ST s (Either ObjectError ())
emitItems object = applyAll (emitItem object)

-- | Pad the current section to a power-of-two boundary with copies of the
-- fill, and record the alignment.
emitAlign :: Object s -> Int -> ByteString -> ST s (Either ObjectError ())
emitAlign object alignmentPower fill = do
  current <- readMutVar (objectCurrent object)
  case current of
    Nothing -> pure (Left ObjectNoSection)
    Just section
      | alignmentPower < 0 || alignmentPower > 30 -> pure (Left (ObjectInvalidAlignment alignmentPower))
      | BS.null fill -> pure (Left (ObjectInvalidInput "empty alignment fill"))
      | otherwise -> do
          size <- sectionSize section
          alignment <- readPrimArray (sectionCounters section) counterAlignment
          writePrimArray (sectionCounters section) counterAlignment (max alignment alignmentPower)
          events <- readPrimArray (sectionCounters section) counterEvents
          when (events > 0) $ do
            recordEvent section size eventAlign alignmentPower
            modifyMutVar' (eventFills section) (fill :)
          emitPadding section (alignmentPadding alignmentPower size) fill
          pure ok

-- | The number of bytes from an offset to the next boundary.
alignmentPadding :: Int -> Int -> Int
alignmentPadding alignmentPower offset =
  let boundary = 1 `shiftL` alignmentPower
   in (boundary - offset `mod` boundary) `mod` boundary

-- | Append padding made of copies of the fill.
emitPadding :: Section s -> Int -> ByteString -> ST s ()
emitPadding section padding fill = go padding
  where
    -- A block of whole fills, bounded so that a large alignment pads in
    -- pieces.
    block = BS.concat (replicate (max 1 (min padding 4096 `div` BS.length fill)) fill)
    go remaining =
      when (remaining > 0) $ do
        let count = min remaining (BS.length block)
        emitBytes section (BS.take count block)
        go (remaining - count)

-- | Resolve the fixups of the function just emitted that name its private
-- labels, patching the section in place, and keep the rest for layout.
sealFunction :: Object s -> ST s (Either ObjectError ())
sealFunction object = do
  current <- readMutVar (objectCurrent object)
  case current of
    Nothing -> pure ok
    Just section -> do
      relaxBranches object section
      sealed <- readPrimArray (sectionCounters section) counterSealed
      count <- readPrimArray (sectionCounters section) counterFixups
      let go source target
            | source == count = do
                writePrimArray (sectionCounters section) counterFixups target
                writePrimArray (sectionCounters section) counterSealed target
                pure ok
            | otherwise = do
                fixup <- readFixup section source
                if fixupRowTarget fixup < 0
                  then do
                    result <- resolveLocal object section fixup
                    case result of
                      Left err -> pure (Left err)
                      Right () -> go (source + 1) target
                  else do
                    when (source /= target) (writeFixup section target fixup)
                    go (source + 1) (target + 1)
      go sealed sealed

-- | Patch a fixup that names a private label of this section.
resolveLocal :: Object s -> Section s -> FixupRow -> ST s (Either ObjectError ())
resolveLocal object section fixup = do
  let identifier = -1 - fixupRowTarget fixup
  defined <- readColumn (objectLocalSections object) identifier
  if defined == undefinedSection
    then pure (Left (ObjectMissingSymbol (localText identifier)))
    else
      if fromIntegral defined /= fromEnum (sectionRole section) || not (canResolve (fixupRowKind fixup))
        then pure (Left (ObjectInvalidFixup (fixupRowKind fixup)))
        else do
          target <- readColumn (objectLocalOffsets object) identifier
          patchLocal section (localText identifier) target fixup

-- Templates

-- | The machine code of a function that 'sealFunction' has finished. The
-- code does not depend on its position. The names stand for the symbols
-- that its fixups name, and each fixup gives the position of its name.
data Template name = Template
  { templateBytes :: !ByteArray,
    templateOffsets :: !(U.Vector Int),
    templateAddends :: !(U.Vector Int64),
    templateKinds :: !(U.Vector Word8),
    templateTargets :: !(U.Vector Int),
    templateNames :: ![name]
  }

-- | The template of the last function of the text section, from its symbol
-- to the end of the section. The list gives a name for each symbol that the
-- function can refer to. When a fixup has a different target, there is no
-- template.
captureTemplate :: Object s -> Text -> [(Text, name)] -> ST s (Maybe (Template name))
captureTemplate object symbol candidates = do
  ids <- readMutVar (objectSymbolIds object)
  current <- readMutVar (objectCurrent object)
  case (current, Map.lookup symbol ids) of
    (Just section, Just identifier) | sectionRole section == TextSection -> do
      start <- readColumn (objectSymbolOffsets object) identifier
      size <- sectionSize section
      count <- readPrimArray (sectionCounters section) counterFixups
      let known = IntMap.fromList [(number, name) | (text, name) <- candidates, Just number <- [Map.lookup text ids]]
          collect row rows
            | row < 0 = pure rows
            | otherwise = do
                fixup <- readFixup section row
                if fixupRowOffset fixup < start then pure rows else collect (row - 1) (fixup : rows)
      rows <- collect (count - 1) []
      let used = IntMap.fromList (zip (map fixupRowTarget rows) (repeat ()))
          positions = IntMap.fromList (zip (IntMap.keys used) [0 ..])
      case mapM (`IntMap.lookup` known) (IntMap.keys used) of
        Nothing -> pure Nothing
        Just names -> do
          bytes <- newByteArray (size - start)
          readBytes section start size bytes
          frozen <- unsafeFreezeByteArray bytes
          pure $!
            Just
              Template
                { templateBytes = frozen,
                  templateOffsets = U.fromList [fixupRowOffset fixup - start | fixup <- rows],
                  templateAddends = U.fromList (map fixupRowAddend rows),
                  templateKinds = U.fromList (map (fromIntegral . fromEnum . fixupRowKind) rows),
                  templateTargets = U.fromList [positions IntMap.! fixupRowTarget fixup | fixup <- rows],
                  templateNames = names
                }
    _ -> pure Nothing

-- | Copy the bytes of a section from an offset to a second offset.
readBytes :: Section s -> Int -> Int -> MutableByteArray s -> ST s ()
readBytes section start end destination = go start
  where
    go from =
      when (from < end) $ do
        let within = from .&. chunkMask
            count = min (end - from) (chunkBytes - within)
        chunk <- chunkAt section (from `shiftR` chunkShift)
        copyMutableByteArray destination (from - start) chunk within count
        go (from + count)

-- | Append a function to the current section. The template has the text of
-- each symbol. The function has no private labels, so it needs no
-- 'sealFunction'.
placeTemplate :: Object s -> Template Text -> ST s (Either ObjectError ())
placeTemplate object template = do
  current <- readMutVar (objectCurrent object)
  case current of
    Nothing -> pure (Left ObjectNoSection)
    Just section -> do
      identifiers <- U.fromList <$> mapM (internSymbol object) (templateNames template)
      start <- sectionSize section
      emitByteArray section (templateBytes template) (sizeofByteArray (templateBytes template))
      row <- readPrimArray (sectionCounters section) counterFixups
      let count = U.length (templateOffsets template)
          go index =
            when (index < count) $ do
              writeColumn (fixupOffsets section) (row + index) (start + U.unsafeIndex (templateOffsets template) index)
              writeColumn (fixupAddends section) (row + index) (U.unsafeIndex (templateAddends template) index)
              writeColumn (fixupTargets section) (row + index) (U.unsafeIndex identifiers (U.unsafeIndex (templateTargets template) index))
              writeColumn (fixupKinds section) (row + index) (U.unsafeIndex (templateKinds template) index)
              go (index + 1)
      go 0
      writePrimArray (sectionCounters section) counterFixups (row + count)
      writePrimArray (sectionCounters section) counterSealed (row + count)
      pure ok

-- | Whether 'relaxBranches' can make a branch fixup shorter.
relaxableBranch :: FixupKind -> Bool
relaxableBranch kind =
  case kind of
    X86Branch32 -> True
    Arm64BitBranch26 -> True
    Arm64CondBranch26 -> True
    _ -> False

-- | Shorten branches when their private labels are in range. An x86 jump
-- has a signed byte displacement. An ARM64 bit branch has a signed
-- 14-bit word displacement. An ARM64 conditional branch has a signed
-- 19-bit word displacement. Move the code after each shorter branch.
--
-- Each jump that can be short starts short. A pass places the events with
-- the jumps as they are, and each short jump that does not reach its label
-- becomes long again. A jump never becomes short again, so the passes stop,
-- and in the last pass each short jump reaches. A jump to a label that is
-- not defined in this section stays long. The new layout is never longer at
-- any offset, also with the alignments in it, so the bytes move to lower
-- offsets in place.
relaxBranches :: Object s -> Section s -> ST s ()
relaxBranches object section = do
  let counters = sectionCounters section
  count <- readPrimArray counters counterEvents
  when (count > 0) $ do
    size <- sectionSize section
    let role = fromIntegral (fromEnum (sectionRole section)) :: Int8
    -- The start of each event, the long length of a jump or the padding of
    -- an alignment, the private label of a jump, and whether a jump is
    -- short.
    starts <- MU.new count
    codes <- MU.new count
    lengths <- MU.replicate count 0
    targets <- MU.replicate count 0
    shorts <- MU.replicate count False
    -- The largest forward displacement of each short ARM64 branch, and
    -- zero for an x86 jump.
    armLimits <- MU.replicate count 0
    -- The new start of each event, and the distance that the bytes after
    -- it move down.
    placed <- MU.new count
    shifts <- MU.new count
    let prepare index =
          when (index < count) $ do
            offset <- readColumn (eventOffsets section) index
            code <- readColumn (eventCodes section) index
            MU.unsafeWrite codes index code
            let payload = code `shiftR` 2
            case code .&. 3 of
              tag
                | tag == eventBranch -> do
                    fixup <- readFixup section payload
                    let armLimit = case fixupRowKind fixup of
                          Arm64BitBranch26 -> 32768
                          Arm64CondBranch26 -> 1048576
                          _ -> 0
                        armBit = armLimit > 0
                    MU.unsafeWrite armLimits index armLimit
                    opcode <- readWordAt section (offset - 1) 1
                    let long
                          | armBit = 8
                          | opcode == 0xe9 = 5
                          | otherwise = 6
                    MU.unsafeWrite starts index (offset + 4 - long)
                    MU.unsafeWrite lengths index long
                    target <- readColumn (fixupTargets section) payload
                    when (target < 0) $ do
                      let identifier = -1 - target
                      defined <- readColumn (objectLocalSections object) identifier
                      MU.unsafeWrite targets index identifier
                      MU.unsafeWrite shorts index (defined == role)
                | tag == eventAlign -> do
                    MU.unsafeWrite starts index offset
                    MU.unsafeWrite lengths index (alignmentPadding payload offset)
                | otherwise -> MU.unsafeWrite starts index offset
            prepare (index + 1)
        place index shift =
          when (index < count) $ do
            start <- MU.unsafeRead starts index
            code <- MU.unsafeRead codes index
            let new = start - shift
                payload = code `shiftR` 2
            MU.unsafeWrite placed index new
            shift' <- case code .&. 3 of
              tag
                | tag == eventLocal -> writeColumn (objectLocalOffsets object) payload new >> pure shift
                | tag == eventSymbol -> writeColumn (objectSymbolOffsets object) payload new >> pure shift
                | tag == eventBranch -> do
                    short <- MU.unsafeRead shorts index
                    long <- MU.unsafeRead lengths index
                    armBit <- (> 0) <$> MU.unsafeRead armLimits index
                    pure (if short then shift + long - (if armBit then 4 else 2) else shift)
                | otherwise -> do
                    padding <- MU.unsafeRead lengths index
                    pure (start + padding - (new + alignmentPadding payload new))
            MU.unsafeWrite shifts index shift'
            place (index + 1) shift'
        grow index changed
          | index == count = pure changed
          | otherwise = do
              short <- MU.unsafeRead shorts index
              if not short
                then grow (index + 1) changed
                else do
                  displacement <- branchDisplacement index
                  armLimit <- MU.unsafeRead armLimits index
                  if if armLimit > 0 then displacement `mod` 4 == 0 && displacement >= negate armLimit && displacement < armLimit else displacement >= -128 && displacement < 128
                    then grow (index + 1) changed
                    else MU.unsafeWrite shorts index False >> grow (index + 1) True
        branchDisplacement index = do
          new <- MU.unsafeRead placed index
          target <- MU.unsafeRead targets index >>= readColumn (objectLocalOffsets object)
          armBit <- (> 0) <$> MU.unsafeRead armLimits index
          pure (target - (new + if armBit then 0 else 2))
        relax = do
          place 0 0
          changed <- grow 0 False
          when changed relax
        -- Move the bytes down, and write each short jump and each new
        -- padding.
        compact index source destination fills
          | index == count = do
              moveWithin section destination source (size - source)
              writePrimArray counters counterSize (destination + size - source)
          | otherwise = do
              start <- MU.unsafeRead starts index
              code <- MU.unsafeRead codes index
              new <- MU.unsafeRead placed index
              short <- MU.unsafeRead shorts index
              case code .&. 3 of
                tag
                  | tag == eventBranch && short -> do
                      moveWithin section destination source (start - source)
                      long <- MU.unsafeRead lengths index
                      armLimit <- MU.unsafeRead armLimits index
                      displacement <- branchDisplacement index
                      if armLimit > 0
                        then do
                          opcode <- readWordAt section start 4
                          let displacementWords = fromIntegral displacement `shiftR` 2
                              short'
                                | armLimit == 32768 = (opcode `xor` 0x01000000) .&. 0xfff8001f .|. (displacementWords .&. 0x3fff) `shiftL` 5
                                -- A @b.cond@ inverts the low bit of its
                                -- condition, and a @cbz@ or @cbnz@ inverts
                                -- bit 24.
                                | opcode `shiftR` 24 == 0x54 = ((opcode .&. 0xff00001f) `xor` 1) .|. (displacementWords .&. 0x7ffff) `shiftL` 5
                                | otherwise = ((opcode `xor` 0x01000000) .&. 0xff00001f) .|. (displacementWords .&. 0x7ffff) `shiftL` 5
                          writeWordAt section new 4 short'
                          compact (index + 1) (start + long) (new + 4) fills
                        else do
                          opcode <- readWordAt section (start + long - 5) 1
                          let short' = if long == 5 then 0xeb else 0x70 .|. (opcode .&. 0x0f)
                          writeWordAt section new 2 (short' .|. (fromIntegral displacement .&. 0xff) `shiftL` 8)
                          compact (index + 1) (start + long) (new + 2) fills
                  | tag == eventAlign -> do
                      moveWithin section destination source (start - source)
                      padding <- MU.unsafeRead lengths index
                      let (fill, rest) = case fills of
                            first : others -> (first, others)
                            [] -> (BS.singleton 0, [])
                          padding' = alignmentPadding (code `shiftR` 2) new
                      mapM_ (\at -> writeWordAt section (new + at) 1 (fromIntegral (BS.index fill (at `mod` BS.length fill)))) [0 .. padding' - 1]
                      compact (index + 1) (start + padding) (new + padding') rest
                  | otherwise -> compact (index + 1) source destination fills
        -- Move the fixups in the region, and drop those of the short jumps.
        fixups row kept event shift total
          | row == total = writePrimArray counters counterFixups kept
          | otherwise = do
              fixup <- readFixup section row
              let offset = fixupRowOffset fixup
                  advance index current
                    | index < count = do
                        start <- MU.unsafeRead starts index
                        -- An alignment can gain padding at this offset.
                        -- The relocation follows that padding, like its label.
                        if start <= offset
                          then MU.unsafeRead shifts index >>= advance (index + 1)
                          else pure (index, current)
                    | otherwise = pure (index, current)
              (event', shift') <- advance event shift
              dropped <-
                if relaxableBranch (fixupRowKind fixup) && event' > 0
                  then do
                    code <- MU.unsafeRead codes (event' - 1)
                    short <- MU.unsafeRead shorts (event' - 1)
                    pure (short && code == row * 4 + eventBranch)
                  else pure False
              if dropped
                then fixups (row + 1) kept event' shift' total
                else do
                  writeFixup section kept fixup {fixupRowOffset = offset - shift'}
                  fixups (row + 1) (kept + 1) event' shift' total
    prepare 0
    relax
    anyShort <- MU.foldr (||) False shorts
    when anyShort $ do
      first <- MU.unsafeRead starts 0
      fills <- reverse <$> readMutVar (eventFills section)
      compact 0 first first fills
      sealed <- readPrimArray counters counterSealed
      total <- readPrimArray counters counterFixups
      fixups sealed sealed 0 0 total
    writePrimArray counters counterEvents 0
    writeMutVar (eventFills section) []

-- | Move bytes of a section to a lower offset.
moveWithin :: Section s -> Int -> Int -> Int -> ST s ()
moveWithin section destination source count =
  when (count > 0 && destination /= source) $ do
    let from = source .&. chunkMask
        to = destination .&. chunkMask
        piece = minimum [count, chunkBytes - from, chunkBytes - to]
    sourceChunk <- chunkAt section (source `shiftR` chunkShift)
    destinationChunk <- chunkAt section (destination `shiftR` chunkShift)
    moveByteArray destinationChunk to sourceChunk from piece
    moveWithin section (destination + piece) (source + piece) (count - piece)

-- | Whether this object can fill a fixup in without the linker.
canResolve :: FixupKind -> Bool
canResolve kind =
  case kind of
    Arm64Branch26 -> True
    Arm64BitBranch26 -> True
    Arm64CondBranch26 -> True
    Arm64Branch19 -> True
    Arm64Adr21 -> True
    X86Pc32 -> True
    X86Plt32 -> True
    X86Branch32 -> True
    _ -> False

-- | Fill a fixup in with the displacement to a target in the same section.
patchLocal :: Section s -> Text -> Int -> FixupRow -> ST s (Either ObjectError ())
patchLocal section name target fixup = do
  word <- readWordAt section offset 4
  let instruction = fromIntegral word :: Word32
  case fixupRowKind fixup of
    kind
      | kind `elem` [Arm64Branch26, Arm64BitBranch26, Arm64CondBranch26], displacement `mod` 4 /= 0 || not (fitsSigned 28 displacement) -> outOfRange
      | kind `elem` [Arm64Branch26, Arm64BitBranch26, Arm64CondBranch26] -> write (instruction .|. fromIntegral ((displacement `shiftR` 2) .&. 0x03ffffff))
    Arm64Branch19
      | displacement `mod` 4 /= 0 || not (fitsSigned 21 displacement) -> outOfRange
      | otherwise -> write (instruction .|. fromIntegral (((displacement `shiftR` 2) .&. 0x7ffff) `shiftL` 5))
    Arm64Adr21
      | not (fitsSigned 21 displacement) -> outOfRange
      | otherwise ->
          let immediate = displacement .&. 0x1fffff
              low = fromIntegral ((immediate .&. 3) `shiftL` 29)
              high = fromIntegral (((immediate `shiftR` 2) .&. 0x7ffff) `shiftL` 5)
           in write (instruction .|. low .|. high)
    X86Pc32 -> patchX86
    X86Plt32 -> patchX86
    X86Branch32 -> patchX86
    kind -> pure (Left (ObjectInvalidFixup kind))
  where
    offset = fixupRowOffset fixup
    displacement = fromIntegral target - fromIntegral offset + fixupRowAddend fixup :: Int64
    outOfRange = pure (Left (ObjectDisplacementOutOfRange name))
    write value = writeWordAt section offset 4 (fromIntegral (value :: Word32)) >> pure ok
    patchX86
      | fitsSigned 32 displacement = write (fromIntegral displacement)
      | otherwise = outOfRange

fitsSigned :: Int -> Int64 -> Bool
fitsSigned bits value = value >= negate (1 `shiftL` (bits - 1)) && value < (1 `shiftL` (bits - 1))

-- Layout

-- | Resolve every fixup left, patching the ones this object can fill in and
-- turning the rest into relocations, and choose the symbols.
--
-- Each defined symbol starts an atom: the function, the table, or the
-- constant that the symbol names, up to the next symbol of its section. A
-- linker keeps or discards an object one atom at a time, so it can remove a
-- function that nothing reaches. A reference from one atom to another is
-- therefore always a relocation, also when this object could patch it: the
-- linker can move the target or remove an atom between them. A label that
-- is private to one function, such as a branch target, starts no atom and
-- needs no symbol.
--
-- A name that this object defines and does not export is read by nothing:
-- only the relocations beside it name it, and they name it by position. The
-- text it was given upstream is dead weight, and generated code has one
-- such name per entry function, per info table, and per enter stub, which
-- is most of the string table of a library object. Those are numbered
-- instead, with the prefix @l@. A Mach-O linker reads that prefix as a name
-- private to the object and does not copy it to the executable. The ELF
-- writer writes no such names. An exported or undefined name keeps its
-- text, because that is what another object matches against.
layoutObject :: Object s -> ST s (Either ObjectError Image)
layoutObject = layoutObjectWith False

-- | 'layoutObject'. With the flag, each private name keeps its text, so that
-- a profiler such as @perf@ can name the private functions.
layoutObjectWith :: Bool -> Object s -> ST s (Either ObjectError Image)
layoutObjectWith keepNames object = do
  order <- reverse <$> readMutVar (objectOrder object)
  sections <- readMutVar (objectSections object)
  symbolCount <- readPrimArray (objectSymbolCount object) 0
  names <- listArray (0, symbolCount - 1) . reverse <$> readMutVar (objectSymbolNames object)
  mapM_ (relaxBranches object) (Map.elems sections)
  starts <- atomStarts object symbolCount
  relocated <- MU.replicate symbolCount False
  resolved <- resolveSections object (names !) starts relocated [sections Map.! role | role <- order]
  case resolved of
    Left err -> pure (Left err)
    Right sectionRelocations -> do
      ids <- Map.toAscList <$> readMutVar (objectSymbolIds object)
      candidates <- mapM (\named@(_, identifier) -> (,) named <$> readSymbol identifier) ids
      let defined row = symbolRowSection row /= undefinedSection
      needed <- filterM (\((_, identifier), row) -> if symbolRowGlobal row || defined row then pure True else MU.unsafeRead relocated identifier) candidates
      let privateLabels =
            if keepNames
              then IntMap.empty
              else
                IntMap.fromList
                  ( zip
                      [identifier | ((_, identifier), row) <- needed, not (symbolRowGlobal row), defined row]
                      ["l" <> T.show index | index <- [0 :: Int ..]]
                  )
          emitted (name, identifier) = IntMap.findWithDefault name identifier privateLabels
          ordered = sortOn fst [(emitted named, (named, row)) | (named, row) <- needed]
          symbols =
            [ if defined row
                then Symbol label (symbolRowGlobal row) (Just (toEnum (fromIntegral (symbolRowSection row)))) (fromIntegral (symbolRowOffset row)) (fromIntegral (symbolRowTag row)) (symbolRowInner row)
                else Symbol label True Nothing 0 0 False
            | (label, (_, row)) <- ordered
            ]
      positions <- MU.replicate symbolCount (-1 :: Int)
      mapM_ (\(position, (_, ((_, identifier), _))) -> MU.unsafeWrite positions identifier position) (zip [0 ..] ordered)
      final <- U.unsafeFreeze positions
      imageSections <-
        mapM
          ( \(section, relocations) -> do
              size <- sectionSize section
              alignment <- readPrimArray (sectionCounters section) counterAlignment
              bytes <- freezeSection section
              let placed = relocations {relocationSymbols = U.map (\identifier -> fromIntegral (U.unsafeIndex final (fromIntegral identifier))) (relocationSymbols relocations)}
              pure
                ImageSection
                  { imageSectionRole = sectionRole section,
                    imageSectionAlignment = alignment,
                    imageSectionSize = fromIntegral size,
                    imageSectionBytes = bytes,
                    imageSectionRelocations = placed
                  }
          )
          sectionRelocations
      -- Evaluate the symbols now, so that the image does not keep the
      -- rows that the object read to make them.
      mapM_ (\symbol -> symbol `seq` pure ()) symbols
      pure (Right Image {imageSections = imageSections, imageSymbols = symbols})
  where
    readSymbol identifier =
      SymbolRow
        <$> readColumn (objectSymbolOffsets object) identifier
        <*> readColumn (objectSymbolSections object) identifier
        <*> readColumn (objectSymbolGlobals object) identifier
        <*> readColumn (objectSymbolTags object) identifier
        <*> readColumn (objectSymbolInners object) identifier

-- | A symbol row, read back for layout.
data SymbolRow = SymbolRow
  { symbolRowOffset :: !Int,
    symbolRowSection :: !Int8,
    symbolRowGlobal :: !Bool,
    symbolRowTag :: !Int,
    symbolRowInner :: !Bool
  }

-- | The start offset of each atom, in ascending order, for each section
-- role. An atom starts at each defined symbol that is not an 'InnerLabel',
-- less the tag of the symbol.
atomStarts :: Object s -> Int -> ST s (Map Int8 (U.Vector Int))
atomStarts object symbolCount = do
  rows <-
    mapM
      ( \identifier -> do
          offset <- readColumn (objectSymbolOffsets object) identifier
          tag <- readColumn (objectSymbolTags object) identifier
          role <- readColumn (objectSymbolSections object) identifier
          pure (role, offset - tag)
      )
      =<< filterM (fmap not . readColumn (objectSymbolInners object)) [0 .. symbolCount - 1]
  pure (Map.map (U.fromList . Set.toAscList) (Map.fromListWith Set.union [(role, Set.singleton offset) | (role, offset) <- rows, role /= undefinedSection]))

-- | The atom that holds an offset: the number of atom starts at or before
-- it.
atomOf :: U.Vector Int -> Int -> Int
atomOf starts offset = go 0 (U.length starts)
  where
    go low high
      | low >= high = low
      | U.unsafeIndex starts middle <= offset = go (middle + 1) high
      | otherwise = go low middle
      where
        middle = (low + high) `div` 2

-- | The relocations of every section, in offset order, after patching the
-- fixups the object resolves itself. A relocation names its symbol by the
-- number of the symbol in the object. The relocations go into unboxed
-- columns as they are found, so no list of relocations is made.
resolveSections :: Object s -> (Int -> Text) -> Map Int8 (U.Vector Int) -> MU.MVector s Bool -> [Section s] -> ST s (Either ObjectError [(Section s, Relocations)])
resolveSections object nameOf starts relocated = go []
  where
    go done sections =
      case sections of
        [] -> pure (Right (reverse done))
        section : rest -> do
          count <- readPrimArray (sectionCounters section) counterFixups
          offsets <- MU.new count
          kinds <- MU.new count
          symbols <- MU.new count
          addends <- MU.new count
          let columns = (offsets, kinds, symbols, addends)
          result <- resolveFrom section columns 0 count 0
          case result of
            Left err -> pure (Left err)
            Right kept -> do
              relocations <-
                Relocations
                  <$> U.freeze (MU.take kept offsets)
                  <*> U.freeze (MU.take kept kinds)
                  <*> U.freeze (MU.take kept symbols)
                  <*> U.freeze (MU.take kept addends)
              go ((section, relocations) : done) rest
    resolveFrom section columns@(offsets, kinds, symbols, addends) index count !kept
      | index == count = pure (Right kept)
      | otherwise = do
          fixup <- readFixup section index
          result <-
            if fixupRowTarget fixup < 0
              then fmap (const False) <$> resolveLocal object section fixup
              else do
                let identifier = fixupRowTarget fixup
                definedIn <- readColumn (objectSymbolSections object) identifier
                global <- readColumn (objectSymbolGlobals object) identifier
                target <- readColumn (objectSymbolOffsets object) identifier
                let role = fromIntegral (fromEnum (sectionRole section)) :: Int8
                    sameSection = definedIn == role
                    atoms = Map.findWithDefault U.empty role starts
                    sameAtom = atomOf atoms (fixupRowOffset fixup) == atomOf atoms target
                if canResolve (fixupRowKind fixup) && not global && sameSection && sameAtom
                  then fmap (const False) <$> patchLocal section (nameOf identifier) target fixup
                  else do
                    MU.unsafeWrite relocated identifier True
                    MU.unsafeWrite offsets kept (fromIntegral (fixupRowOffset fixup))
                    MU.unsafeWrite kinds kept (fromIntegral (fromEnum (fixupRowKind fixup)))
                    MU.unsafeWrite symbols kept (fromIntegral identifier)
                    MU.unsafeWrite addends kept (fixupRowAddend fixup)
                    pure (Right True)
          case result of
            Left err -> pure (Left err)
            Right False -> resolveFrom section columns (index + 1) count kept
            Right True -> resolveFrom section columns (index + 1) count (kept + 1)

-- | The numbers below a count, in the order of their decimal texts.
decimalOrder :: Int -> [Int]
decimalOrder count = concatMap from [0 .. 9]
  where
    from number
      | number >= count = []
      | number == 0 = [0]
      | otherwise = number : concatMap from [10 * number .. 10 * number + 9]

-- | Join the images of the parts of one object into one image, in the
-- order of the list. Each part must come from 'layoutObjectWith' with the
-- flag, so that each private name keeps its text.
--
-- The sections of one role follow each other, and each part keeps its
-- alignment. A relocation that names a symbol of its own part names the
-- same symbol after the join. A part can name a symbol that another part
-- defines, also a private symbol. Thus the parts of one module can name the
-- private functions and tables of each other. Two parts can each define a
-- private symbol with the same name, such as a shared helper. Each part
-- then keeps its own copy, but no other part can name such a symbol.
--
-- Without the flag, each private name becomes a number, as in
-- 'layoutObjectWith'.
mergeImages :: Bool -> [Image] -> Either ObjectError Image
mergeImages keepNames images = do
  -- The global definitions, and the private definitions, by name.
  globals <- foldl addGlobalDefinition (Right Map.empty) [(name', entry) | (entry, symbol) <- zip [0 ..] definitions, symbolGlobal symbol, let name' = symbolName symbol]
  -- The private definitions, in the order of their names, then of their
  -- entries. The names of each part ascend, so the sort only joins the
  -- parts.
  let privates = V.fromList (sortBy (comparing (symbolName . snd)) [(entry, symbol) | (entry, symbol) <- zip [0 :: Int ..] definitions, not (symbolGlobal symbol)])
      privateName = symbolName . snd . V.unsafeIndex privates
      resolve name' = case Map.lookup name' globals of
        Just entry -> Right (Just entry)
        Nothing
          | not (isPrivateAt first) -> Right Nothing
          | isPrivateAt (first + 1) -> Left (ObjectDuplicateSymbol name')
          | otherwise -> Right (Just (fst (V.unsafeIndex privates first)))
          where
            first = firstPrivate name' 0 (V.length privates)
            isPrivateAt index = index < V.length privates && privateName index == name'
      -- The first private definition whose name is not before a name.
      firstPrivate name' lower upper
        | lower >= upper = lower
        | privateName middle < name' = firstPrivate name' (middle + 1) upper
        | otherwise = firstPrivate name' lower middle
        where
          middle = (lower + upper) `div` 2
  -- The entry of each symbol of each part: a definition, or an undefined
  -- symbol of the join, by its name. The definitions of a part follow the
  -- definitions of the parts before it, in the order of its symbols.
  resolved <-
    sequence
      ( snd
          ( mapAccumL
              ( \first image ->
                  let (next, entries') =
                        mapAccumL
                          ( \entry symbol -> case symbolSection symbol of
                              Just _ -> (entry + 1, Right (Left entry))
                              Nothing -> (entry, maybe (Right (symbolName symbol)) Left <$> resolve (symbolName symbol))
                          )
                          first
                          (imageSymbols image)
                   in (next, sequence entries')
              )
              0
              images
          )
      )
  let undefinedNames = Set.toAscList (Set.fromList [name' | entries' <- resolved, Right name' <- entries'])
      undefinedEntries = Map.fromList (zip undefinedNames [length definitions ..])
      entryOf = either id (undefinedEntries Map.!)
      byName = sortBy (comparing (symbolName . snd) <> comparing fst)
      publicSymbols =
        byName
          ( [(entry, symbol) | (entry, symbol) <- zip [0 ..] definitions, symbolGlobal symbol]
              <> zip [length definitions ..] [Symbol name' True Nothing 0 0 False | name' <- undefinedNames]
          )
      -- The private symbols, in the order of the names that they get.
      privateSymbols
        | keepNames = V.toList privates
        | otherwise =
            [ (entry, symbol {symbolName = "l" <> T.show index})
            | index <- decimalOrder (V.length privates),
              let (entry, symbol) = V.unsafeIndex privates index
            ]
      -- Both lists ascend, so the sort only joins them.
      ordered = byName (publicSymbols <> privateSymbols)
      positions = U.create $ do
        vector <- MU.new (length definitions + length undefinedNames)
        mapM_ (\(position, (entry, _)) -> MU.unsafeWrite vector entry position) (zip [0 :: Int ..] ordered)
        pure vector
      -- The position in the join of each symbol of each part.
      partPositions = listArray (0, length images - 1) [U.fromList [fromIntegral (U.unsafeIndex positions (entryOf entry)) | entry <- entries'] | entries' <- resolved] :: Array Int (U.Vector Int32)
      joinSection role =
        let pieces =
              [ (part, start, piece)
              | (part, byRole, starts) <- zip3 [0 ..] partSections bases,
                Just start <- [Map.lookup role starts],
                Just piece <- [Map.lookup role byRole]
              ]
            (end, alignment) = sizes Map.! role
            chunks = snd (mapAccumL (\offset (_, start, piece) -> (start + imageSectionSize piece, [BL.fromStrict (BS.replicate (fromIntegral (start - offset)) 0), imageSectionBytes piece])) 0 pieces)
            column field = U.concat [field part start (imageSectionRelocations piece) | (part, start, piece) <- pieces]
         in ImageSection
              { imageSectionRole = role,
                imageSectionAlignment = alignment,
                imageSectionSize = end,
                imageSectionBytes = BL.concat (concat chunks),
                imageSectionRelocations =
                  Relocations
                    { relocationOffsets = column (\_ start relocations -> U.map (+ start) (relocationOffsets relocations)),
                      relocationKinds = column (\_ _ relocations -> relocationKinds relocations),
                      relocationSymbols = column (\part _ relocations -> let placed = partPositions ! part in U.map (U.unsafeIndex placed . fromIntegral) (relocationSymbols relocations)),
                      relocationAddends = column (\_ _ relocations -> relocationAddends relocations)
                    }
              }
      joined = map joinSection roles
      symbols = map snd ordered
  -- Evaluate the join now, so that it does not keep the images of the
  -- parts.
  mapM_ (\section -> section `seq` Right ()) joined
  mapM_ (\symbol -> symbol `seq` Right ()) symbols
  pure Image {imageSections = joined, imageSymbols = symbols}
  where
    -- The roles in the order the parts first name them.
    roles = foldl (\seen role -> if role `elem` seen then seen else seen <> [role]) [] [imageSectionRole section | image <- images, section <- imageSections image]
    -- The start of the section of each role of each part, and the size and
    -- the alignment of each section of the join.
    (sizes, bases) = mapAccumL place Map.empty images
    place ends image =
      foldl
        ( \(ends', starts) section ->
            let role = imageSectionRole section
                (end, alignment) = Map.findWithDefault (0, 0) role ends'
                boundary = (1 :: Word64) `shiftL` imageSectionAlignment section
                start = (end + boundary - 1) `div` boundary * boundary
             in (Map.insert role (start + imageSectionSize section, max alignment (imageSectionAlignment section)) ends', Map.insert role start starts)
        )
        (ends, Map.empty)
        (imageSections image)
    partSections = map (\image -> Map.fromList [(imageSectionRole section, section) | section <- imageSections image]) images
    -- Each defined symbol of each part, at its offset in the join.
    definitionList =
      [ ((part, index), symbol {symbolOffset = symbolOffset symbol + starts Map.! role})
      | (part, image, starts) <- zip3 [0 :: Int ..] images bases,
        (index, symbol) <- zip [0 :: Int ..] (imageSymbols image),
        Just role <- [symbolSection symbol]
      ]
    definitions = map snd definitionList
    addGlobalDefinition found (name', entry) = do
      known <- found
      if Map.member name' known then Left (ObjectDuplicateSymbol name') else Right (Map.insert name' entry known)
