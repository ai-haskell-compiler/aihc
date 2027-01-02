{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | Write AMD64 and AArch64 ELF relocatable objects.
module Aihc.Native.Elf
  ( writeAmd64Elf,
    writeAmd64ElfWith,
    writeArm64Elf,
    writeArm64ElfWith,
  )
where

import Aihc.Native.Object
import Control.Monad (foldM, when, zipWithM_)
import Control.Monad.ST (ST, runST)
import Data.Bits (countTrailingZeros, shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short.Internal (ShortByteString (SBS), fromShort)
import Data.ByteString.Unsafe qualified as BU
import Data.Int (Int64)
import Data.IntSet qualified as IntSet
import Data.List (foldl', mapAccumL, scanl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Primitive.ByteArray (ByteArray (..), MutableByteArray, newPinnedByteArray, setByteArray, unsafeFreezeByteArray, writeByteArray)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as Text
import Data.Text.Unsafe (lengthWord8)
import Data.Vector.Unboxed qualified as U
import Data.Vector.Unboxed.Mutable qualified as MU
import Data.Word (Word32, Word64, Word8)

-- | Write an object without the debug symbols.
writeAmd64Elf :: Image -> Either ObjectError BL.ByteString
writeAmd64Elf = writeAmd64ElfWith False

-- | Write an object. With the flag, the object also holds a named local
-- function symbol for each private function. See 'writeImage'.
writeAmd64ElfWith :: Bool -> Image -> Either ObjectError BL.ByteString
writeAmd64ElfWith = writeElfWith amd64Machine

-- | Write an AArch64 object without the debug symbols.
writeArm64Elf :: Image -> Either ObjectError BL.ByteString
writeArm64Elf = writeArm64ElfWith False

-- | 'writeAmd64ElfWith' for AArch64.
writeArm64ElfWith :: Bool -> Image -> Either ObjectError BL.ByteString
writeArm64ElfWith = writeElfWith arm64Machine

-- | What the ELF format of one architecture defines.
data ElfMachine = ElfMachine
  { -- | The @e_machine@ field of the header.
    machineNumber :: !Word64,
    -- | The relocation type of a fixup, if the architecture has one.
    machineRelocation :: FixupKind -> Maybe Word64
  }

amd64Machine :: ElfMachine
amd64Machine =
  ElfMachine
    { machineNumber = 62,
      machineRelocation = \kind -> case kind of
        Absolute64 -> Just 1
        X86Pc32 -> Just 2
        X86Plt32 -> Just 4
        X86GotPcRelX -> Just 42
        _ -> Nothing
    }

arm64Machine :: ElfMachine
arm64Machine =
  ElfMachine
    { machineNumber = 183,
      machineRelocation = \kind -> case kind of
        Absolute64 -> Just 257
        Arm64Pc32 -> Just 261
        Arm64Page21 -> Just 275
        -- The producer uses this fixup only for an @add@.
        Arm64PageOffset12 -> Just 277
        -- A linker handles a call (@R_AARCH64_CALL26@) and a jump
        -- (@R_AARCH64_JUMP26@) the same way. The fixup is for both.
        Arm64Branch26 -> Just 283
        Arm64BitBranch26 -> Just 282
        Arm64CondBranch26 -> Just 282
        Arm64GotPage21 -> Just 311
        Arm64GotPageOffset12 -> Just 312
        _ -> Nothing
    }

writeElfWith :: ElfMachine -> Bool -> Image -> Either ObjectError BL.ByteString
writeElfWith machine debugSymbols image = writeImage machine debugSymbols (imageMetadata image) (map imageSectionBytes (imageSections image))

-- | Each atom of the image, a defined symbol up to the next symbol of its
-- section, becomes one ELF section. A linker keeps or discards an object
-- one section at a time, so @--gc-sections@ can then remove a function
-- that nothing reaches. The pieces of one image section share its name.
--
-- A relocation that names a symbol private to the object names the section
-- symbol of the piece that holds it instead, with the distance into the
-- piece added to the addend. So the object writes no name that only this
-- object reads, and the symbol table holds only the section symbols and the
-- global names.
--
-- A Global Offset Table relocation is different: the linker adds its addend
-- to the address of the table entry, not to the symbol. When neighbouring
-- atoms share one piece, such a relocation to a symbol inside the piece
-- names a nameless local symbol at that point instead.
--
-- With the debug flag, the symbol table also holds a named local function
-- symbol, with its size, for each private function. A profiler such as
-- @perf@ then gives the names of these functions. No relocation names these
-- symbols. Without the flag, the objects and the executables are smaller.
writeImage :: ElfMachine -> Bool -> Image -> [BL.ByteString] -> Either ObjectError BL.ByteString
writeImage machine debugSymbols image payloads = do
  mapM_ (validateRelocations machine) (imageSections image)
  let symbolCount = length (imageSymbols image)
      sectionPieces = splitSections image payloads
      pieces = concat sectionPieces
      pieceIndexes = zip [1 :: Word32 ..] pieces
      -- The index of the first piece of each section role, and the starts of
      -- the pieces of the role.
      pieceStarts =
        Map.fromList
          [ (pieceRole piece, (first, U.fromList (map pieceStart same)))
          | (first, same@(piece : _)) <- zip (scanl' (+) 1 (map length sectionPieces)) sectionPieces
          ]
      -- The start and the index of the piece of a section role that holds an
      -- offset: the last one that starts at or before it.
      pieceAt role offset = do
        (first, starts) <- Map.lookup role pieceStarts
        let after = firstAfter offset starts
        if after == 0
          then Nothing
          else Just (U.unsafeIndex starts (after - 1), fromIntegral (first + after - 1))
      -- For each private defined symbol, the piece that holds it and the
      -- distance into the piece. The piece is zero for each other symbol.
      -- A relocation finds its target here, without a lookup.
      (symbolPieces, symbolDistances) = runST $ do
        pieceColumn <- MU.replicate symbolCount (0 :: Word32)
        distanceColumn <- MU.replicate symbolCount (0 :: Word64)
        mapM_
          ( \(index, symbol) -> case symbolSection symbol of
              Just role
                | not (symbolGlobal symbol),
                  Just (start, piece) <- pieceAt role (symbolOffset symbol) -> do
                    MU.unsafeWrite pieceColumn index piece
                    MU.unsafeWrite distanceColumn index (symbolOffset symbol - start)
              _ -> pure ()
          )
          (zip [0 ..] (imageSymbols image))
        (,) <$> U.unsafeFreeze pieceColumn <*> U.unsafeFreeze distanceColumn
      target relocations index =
        let symbol = relocationSymbolAt relocations index
            piece = U.unsafeIndex symbolPieces symbol
            distance = U.unsafeIndex symbolDistances symbol
         in if piece == 0
              then NamedTarget symbol
              else
                if distance /= 0 && not (addendOffsetsSymbol (relocationKindAt relocations index))
                  then PointTarget piece distance
                  else PieceTarget piece (fromIntegral distance)
      -- The section symbols and the point symbols that the relocations
      -- name. One pass over the relocations finds them, and the pass keeps
      -- no relocation.
      (namedPieces, pointSymbolSet) = runST $ do
        named <- MU.replicate (pieceCount + 1) False
        let walk relocations points index
              | index >= relocationCount relocations = pure points
              | otherwise = case target relocations index of
                  PieceTarget targetPiece _ -> MU.unsafeWrite named (fromIntegral targetPiece) True >> walk relocations points (index + 1)
                  PointTarget targetPiece distance -> walk relocations (Set.insert (targetPiece, distance) points) (index + 1)
                  NamedTarget _ -> walk relocations points (index + 1)
        points <- foldM (\points section -> walk (imageSectionRelocations section) points 0) Set.empty (imageSections image)
        frozen <- U.unsafeFreeze named
        pure (frozen, points)
      sectionSymbols = map fromIntegral (U.toList (U.findIndices id namedPieces)) :: [Word32]
      pointSymbols = Set.toAscList pointSymbolSet
      namedSymbols = [(index, symbol) | (index, symbol) <- zip [0 ..] (imageSymbols image), symbolGlobal symbol]
      debugFunctions
        | debugSymbols = privateFunctions image
        | otherwise = []
      -- Index zero is the null symbol, so the table starts at one. ELF puts
      -- the local symbols before the global ones.
      localSymbolCount = 1 + length sectionSymbols + length pointSymbols + length debugFunctions
      sectionSymbolIndexes = U.replicate (pieceCount + 1) (0 :: Word32) U.// zip (map fromIntegral sectionSymbols) [1 ..]
      pointSymbolIndexes = Map.fromList (zip pointSymbols [fromIntegral (1 + length sectionSymbols) :: Word32 ..])
      namedIndexes = U.replicate symbolCount (0 :: Word32) U.// zip (map fst namedSymbols) [fromIntegral localSymbolCount ..]
      relocationEntry relocations index =
        case target relocations index of
          PieceTarget piece distance -> RelocationEntry (U.unsafeIndex sectionSymbolIndexes (fromIntegral piece)) (relocationAddendAt relocations index + distance)
          PointTarget piece distance -> RelocationEntry (pointSymbolIndexes Map.! (piece, distance)) (relocationAddendAt relocations index)
          NamedTarget symbol -> RelocationEntry (U.unsafeIndex namedIndexes symbol) (relocationAddendAt relocations index)
      symbolStrings = buildStringTable (map (symbolName . fst) debugFunctions <> map (symbolName . snd) namedSymbols)
      relocationSections =
        [ RelocationDescription
            { relocationName = ".rela" <> pieceName piece,
              relocationTargetIndex = index,
              relocationPiece = piece
            }
        | (index, piece) <- pieceIndexes,
          relocationCount (pieceRelocations piece) > 0
        ]
      pieceCount = length pieces
      relocationSectionCount = length relocationSections
      symbolTableIndex = fromIntegral (1 + pieceCount + relocationSectionCount)
      stringTableIndex = symbolTableIndex + 1
      sectionStringTableIndex = stringTableIndex + 1
      sectionNames =
        map pieceName pieces
          <> map relocationName relocationSections
          <> [".symtab", ".strtab", ".shstrtab"]
      sectionStrings = buildStringTable sectionNames
      (baseEnd, placedPieces) = mapAccumL placePiece 64 pieces
      (relocationEnd, placedRelocations) = mapAccumL placeRelocationSection baseEnd relocationSections
      symbolOffset' = alignUp 8 relocationEnd
      symbolSize = fromIntegral ((localSymbolCount + length namedSymbols) * 24)
      stringOffset = symbolOffset' + symbolSize
      sectionStringOffset = stringOffset + fromIntegral (BS.length (snd symbolStrings))
      sectionHeaderOffset = alignUp 8 (sectionStringOffset + fromIntegral (BS.length (snd sectionStrings)))
      sectionCount = 1 + length sectionNames
      pieceOf role offset = maybe (0, 0) (\(start, index) -> (index, offset - start)) (pieceAt role offset)
  -- A piece with a reserved index would give its symbols a wrong section.
  when (pieceCount > maximumPieces) (Left (ObjectSizeOverflow "ELF piece count"))
  -- The bytes of the pieces go to the output as they are. The bytes of
  -- each relocation section are made only when the output reaches them, so
  -- the output never holds all the relocations at one time. The header and
  -- the tail, from the symbol table to the section headers, are written
  -- into buffers of their known size. A buffer starts as zeros, so the
  -- padding needs no writes.
  let fileEnd = sectionHeaderOffset + fromIntegral sectionCount * 64
      header = fillBytes 64 (\buffer -> writeHeader buffer (machineNumber machine) sectionHeaderOffset sectionCount sectionStringTableIndex)
      relocationChunks = relocationSectionChunks machine relocationEntry baseEnd placedRelocations
      tailBytes = fillBytes (fromIntegral (fileEnd - symbolOffset')) (\buffer -> do
        let at offset = fromIntegral (offset - symbolOffset')
            symbolAt index = at (symbolOffset' + 24 * index)
            headerAt index = at (sectionHeaderOffset + 64 * index)
            sectionStringIndexes = fst sectionStrings
            symbolStringIndexes = fst symbolStrings
            localStart = 1 + fromIntegral (length sectionSymbols + length pointSymbols)
            namedStart = localStart + fromIntegral (length debugFunctions)
        -- Index zero is the null symbol, which is all zeros.
        zipWithM_ (\index symbol -> writeSectionSymbol buffer (symbolAt index) symbol) [1 ..] sectionSymbols
        zipWithM_ (\index symbol -> writePointSymbol buffer (symbolAt index) symbol) [1 + fromIntegral (length sectionSymbols) ..] pointSymbols
        zipWithM_ (\index function -> writeFunctionSymbol buffer (symbolAt index) pieceOf symbolStringIndexes function) [localStart ..] debugFunctions
        zipWithM_ (\index (_, symbol) -> writeNamedSymbol buffer (symbolAt index) pieceOf symbolStringIndexes symbol) [namedStart ..] namedSymbols
        writeBytes buffer (at stringOffset) (snd symbolStrings)
        writeBytes buffer (at sectionStringOffset) (snd sectionStrings)
        writeNullSectionHeader buffer (headerAt 0) sectionCount sectionStringTableIndex
        zipWithM_ (\index placed -> writePieceSectionHeader buffer (headerAt index) sectionStringIndexes placed) [1 ..] placedPieces
        zipWithM_ (\index section -> writeRelocationSectionHeader buffer (headerAt index) sectionStringIndexes symbolTableIndex section) [fromIntegral (1 + pieceCount) ..] placedRelocations
        let tableAt = headerAt (fromIntegral (1 + pieceCount + relocationSectionCount))
        writeTableSectionHeader buffer tableAt (sectionStringIndexes Map.! ".symtab") 2 symbolOffset' symbolSize stringTableIndex (fromIntegral localSymbolCount) 8 24
        writeTableSectionHeader buffer (tableAt + 64) (sectionStringIndexes Map.! ".strtab") 3 stringOffset (fromIntegral (BS.length (snd symbolStrings))) 0 0 1 0
        writeTableSectionHeader buffer (tableAt + 128) (sectionStringIndexes Map.! ".shstrtab") 3 sectionStringOffset (fromIntegral (BS.length (snd sectionStrings))) 0 0 1 0
        )
  pure (BL.fromChunks (header : pieceChunks 64 placedPieces (relocationChunks <> [padding (symbolOffset' - relocationEnd), tailBytes])))

-- | The bytes of the relocation sections, one chunk for each section, from
-- the end of the pieces. Each chunk is made only when the output reaches
-- it.
relocationSectionChunks :: ElfMachine -> (Relocations -> Int -> RelocationEntry) -> Word64 -> [PlacedRelocationSection] -> [ByteString]
relocationSectionChunks machine entry = go
  where
    go offset sections =
      case sections of
        [] -> []
        placed : rest ->
          let description = placedRelocationDescription placed
              piece = relocationPiece description
              relocations = pieceRelocations piece
              count = relocationCount relocations
              write :: MutableByteArray s -> Int -> ST s ()
              write buffer index
                | index >= count = pure ()
                | otherwise = do
                    writeRelocation machine buffer (24 * index) (relocationOffsetAt relocations index - pieceStart piece) (relocationKindAt relocations index) (entry relocations index)
                    write buffer (index + 1)
              bytes = fillBytes (24 * count) (`write` 0)
           in padding (placedRelocationOffset placed - offset) : bytes : go (placedRelocationOffset placed + fromIntegral (24 * count)) rest

-- | Each private function of the text section, with its size: the distance
-- to the next defined symbol of the section, or to the end of the section.
privateFunctions :: Image -> [(Symbol, Word64)]
privateFunctions image =
  [ (symbol, end - symbolOffset symbol)
  | symbol <- imageSymbols image,
    not (symbolGlobal symbol),
    symbolSection symbol == Just TextSection,
    let end = fromMaybe sectionEnd (Set.lookupGT (symbolOffset symbol) starts)
  ]
  where
    starts = Set.fromList [symbolOffset symbol | symbol <- imageSymbols image, symbolSection symbol == Just TextSection]
    sectionEnd = sum [imageSectionSize section | section <- imageSections image, imageSectionRole section == TextSection]

-- | What a relocation names in the symbol table.
data RelocationTarget
  = -- | The section symbol of a piece. The distance into the piece goes
    -- into the addend.
    PieceTarget !Word32 !Int64
  | -- | A nameless local symbol at a distance into a piece.
    PointTarget !Word32 !Word64
  | -- | A global symbol, by its index in the image.
    NamedTarget !Int

-- | The symbol table index and the addend of a relocation in the object.
data RelocationEntry = RelocationEntry !Word32 !Int64

-- | Whether the linker adds the addend of a relocation to the address of its
-- symbol. A Global Offset Table load adds it to the address of the table
-- entry, so a distance in the addend would read the entry of another symbol.
addendOffsetsSymbol :: FixupKind -> Bool
addendOffsetsSymbol kind =
  case kind of
    X86GotPcRelX -> False
    Arm64GotPage21 -> False
    Arm64GotPageOffset12 -> False
    _ -> True

-- | One atom, or a run of atoms, of an image section.
data Piece = Piece
  { pieceRole :: !SectionRole,
    pieceName :: !Text,
    pieceType :: !Word32,
    pieceFlags :: !Word64,
    -- | The alignment power.
    pieceAlignment :: !Int,
    pieceStart :: !Word64,
    pieceSize :: !Word64,
    pieceBytes :: !BL.ByteString,
    -- | The relocations inside the piece, at their offsets in the image
    -- section. These share the columns of the image section.
    pieceRelocations :: !Relocations
  }

-- | The most pieces that an object holds. Past this count, neighbouring
-- atoms share one piece. A linker then keeps an atom that nothing reaches
-- when it keeps the neighbour. One such atom can be a dictionary that
-- reaches most of a package, so the count must be more than the atoms of a
-- usual large module.
--
-- A symbol gives the index of its section in 16 bits, and the indexes from
-- 'reservedSectionIndex' have a special meaning. The pieces come first in
-- the section table, and only pieces hold symbols. Thus this count is the
-- only limit. The header uses the extended numbering for the other
-- sections. See 'writeHeader'.
maximumPieces :: Int
maximumPieces = reservedSectionIndex - 1

-- | The first section index that a 16-bit field cannot name
-- (@SHN_LORESERVE@).
reservedSectionIndex :: Int
reservedSectionIndex = 0xff00

-- | Divide each image section at the atoms of its defined symbols. An inner
-- symbol starts no atom. The result has one list for each image section.
splitSections :: Image -> [BL.ByteString] -> [[Piece]]
splitSections image payloads =
  [ zipWith3 (piece section relocations) bounds ends (slices bytes bounds)
  | (section, bytes) <- zip (imageSections image) payloads,
    let bounds = boundaries section
        ends = drop 1 bounds <> [imageSectionSize section]
        relocations = ascendingRelocations (imageSectionRelocations section)
  ]
  where
    starts =
      foldl'
        ( \found symbol -> case symbolSection symbol of
            Just role | not (symbolInner symbol) -> Map.insertWith IntSet.union role (IntSet.singleton (fromIntegral (symbolOffset symbol - symbolTag symbol))) found
            _ -> found
        )
        Map.empty
        (imageSymbols image)
    total = sum (map IntSet.size (Map.elems starts))
    -- Each image section can add one start at its offset zero. Each image
    -- section also rounds its count of pieces up. The limit leaves space
    -- for both.
    sectionTotal = length (imageSections image)
    limit = maximumPieces - sectionTotal
    stride = max 1 ((total + sectionTotal + limit - 1) `div` limit)
    boundaries section =
      let size = imageSectionSize section
          offsets = map fromIntegral (IntSet.toAscList (IntSet.insert 0 (IntSet.filter (< fromIntegral size) (Map.findWithDefault IntSet.empty (imageSectionRole section) starts))))
       in [offset | (index, offset) <- zip [0 :: Int ..] offsets, index `mod` stride == 0]
    -- The bytes from each bound to the next one. The first bound is zero.
    slices bytes bounds = case bounds of
      start : rest@(end : _) -> let (slice, others) = BL.splitAt (fromIntegral (end - start)) bytes in slice : slices others rest
      _ -> [bytes]
    piece section relocations start end bytes =
      let (name, sectionType, flags) = sectionKind (imageSectionRole section)
          alignment = imageSectionAlignment section
       in Piece
            { pieceRole = imageSectionRole section,
              pieceName = name,
              pieceType = sectionType,
              pieceFlags = flags,
              pieceAlignment = if start == 0 then alignment else min alignment (countTrailingZeros start),
              pieceStart = start,
              pieceSize = end - start,
              pieceBytes = bytes,
              pieceRelocations = relocationsBetween start end relocations
            }

-- | The relocations at the offsets from the start up to the end. The
-- relocations must ascend by offset, so they are one slice of the columns.
relocationsBetween :: Word64 -> Word64 -> Relocations -> Relocations
relocationsBetween start end relocations =
  sliceRelocations low (high - low) relocations
  where
    low = firstAtOrAfter start
    high = firstAtOrAfter end
    -- The first position whose offset is at or after a value.
    firstAtOrAfter value = go 0 (relocationCount relocations)
      where
        go lower upper
          | lower >= upper = lower
          | relocationOffsetAt relocations middle < value = go (middle + 1) upper
          | otherwise = go lower middle
          where
            middle = (lower + upper) `div` 2

-- | The count of the starts that are not after an offset. The starts
-- ascend.
firstAfter :: Word64 -> U.Vector Word64 -> Int
firstAfter offset starts = go 0 (U.length starts)
  where
    go lower upper
      | lower >= upper = lower
      | U.unsafeIndex starts middle <= offset = go (middle + 1) upper
      | otherwise = go lower middle
      where
        middle = (lower + upper) `div` 2

data PlacedPiece = PlacedPiece
  { placedPiece :: !Piece,
    placedPieceOffset :: !Word64
  }

-- | The relocation section of one piece.
data RelocationDescription = RelocationDescription
  { relocationName :: !Text,
    relocationTargetIndex :: !Word32,
    relocationPiece :: !Piece
  }

data PlacedRelocationSection = PlacedRelocationSection
  { placedRelocationDescription :: !RelocationDescription,
    placedRelocationOffset :: !Word64
  }

-- | The name, the type, and the flags of the ELF sections of a role.
sectionKind :: SectionRole -> (Text, Word32, Word64)
sectionKind role =
  case role of
    TextSection -> (".text", 1, 0x6)
    TextConstantsSection -> (".rodata", 1, 0x2)
    ReadOnlySection -> (".rodata", 1, 0x2)
    RelocatedReadOnlySection -> (".data.rel.ro", 1, 0x3)
    DataSection -> (".data", 1, 0x3)
    -- The name is a C identifier, so the linker defines
    -- @__start_aihc_info_sources@ and @__stop_aihc_info_sources@. The flags
    -- are SHF_WRITE, SHF_ALLOC, and SHF_GNU_RETAIN: @--gc-sections@ keeps
    -- the section, also when no code names it.
    InfoSourcesSection -> ("aihc_info_sources", 1, 0x200003)
    NoExecuteStackSection -> (".note.GNU-stack", 1, 0)

validateRelocations :: ElfMachine -> ImageSection -> Either ObjectError ()
validateRelocations machine section = validate 0
  where
    relocations = imageSectionRelocations section
    validate index
      | index >= relocationCount relocations = Right ()
      | isNothing (machineRelocation machine kind) = Left (ObjectInvalidFixup kind)
      | otherwise = validate (index + 1)
      where
        kind = relocationKindAt relocations index

placePiece :: Word64 -> Piece -> (Word64, PlacedPiece)
placePiece offset piece =
  let alignment = 1 `shiftL` pieceAlignment piece
      placed = alignUp alignment offset
   in (placed + pieceSize piece, PlacedPiece piece placed)

placeRelocationSection :: Word64 -> RelocationDescription -> (Word64, PlacedRelocationSection)
placeRelocationSection offset description =
  let placed = alignUp 8 offset
      size = fromIntegral (relocationCount (pieceRelocations (relocationPiece description)) * 24)
   in (placed + size, PlacedRelocationSection description placed)

-- | The bytes of a buffer of a size, after a write into it. The buffer
-- starts as zeros.
fillBytes :: Int -> (forall s. MutableByteArray s -> ST s ()) -> ByteString
fillBytes size write = runST $ do
  buffer <- newPinnedByteArray size
  setByteArray buffer 0 size (0 :: Word8)
  write buffer
  ByteArray frozen <- unsafeFreezeByteArray buffer
  -- The buffer is pinned, so this shares it rather than copying.
  pure (fromShort (SBS frozen))

write8 :: MutableByteArray s -> Int -> Word8 -> ST s ()
write8 = writeByteArray

write16 :: MutableByteArray s -> Int -> Word64 -> ST s ()
write16 buffer offset value = do
  write8 buffer offset (fromIntegral value)
  write8 buffer (offset + 1) (fromIntegral (value `shiftR` 8))

write32 :: MutableByteArray s -> Int -> Word32 -> ST s ()
write32 = pokeWord32

write64 :: MutableByteArray s -> Int -> Word64 -> ST s ()
write64 = pokeWord64

writeBytes :: MutableByteArray s -> Int -> ByteString -> ST s ()
writeBytes buffer offset bytes = go 0
  where
    size = BS.length bytes
    go index
      | index >= size = pure ()
      | otherwise = do
          write8 buffer (offset + index) (BU.unsafeIndex bytes index)
          go (index + 1)

-- | The bytes of the pieces, each at its offset, with zeros between them.
pieceChunks :: Word64 -> [PlacedPiece] -> [ByteString] -> [ByteString]
pieceChunks offset pieces rest =
  case pieces of
    [] -> rest
    placed : others ->
      let piece = placedPiece placed
       in padding (placedPieceOffset placed - offset)
            : BL.foldrChunks (:) (pieceChunks (placedPieceOffset placed + pieceSize piece) others rest) (pieceBytes piece)

-- | A count of zero bytes.
padding :: Word64 -> ByteString
padding count
  | size <= BS.length zeros = BU.unsafeTake size zeros
  | otherwise = BS.replicate size 0
  where
    size = fromIntegral count

zeros :: ByteString
zeros = BS.replicate 4096 0
{-# NOINLINE zeros #-}

-- | The file header. A section count or an index of the section names that
-- is too large for its 16-bit field is in the null section header. The
-- field then has the value that says so: zero for the count, and
-- @SHN_XINDEX@ for the index.
writeHeader :: MutableByteArray s -> Word64 -> Word64 -> Int -> Word32 -> ST s ()
writeHeader buffer machine sectionHeaderOffset sectionCount sectionStringIndex = do
  writeBytes buffer 0 (BS.pack [0x7f, 0x45, 0x4c, 0x46, 2, 1, 1, 0])
  write16 buffer 16 1
  write16 buffer 18 machine
  write32 buffer 20 1
  write64 buffer 40 sectionHeaderOffset
  write16 buffer 52 64
  write16 buffer 58 64
  write16 buffer 60 (if sectionCount >= reservedSectionIndex then 0 else fromIntegral sectionCount)
  write16 buffer 62 (if fromIntegral sectionStringIndex >= reservedSectionIndex then 0xffff else fromIntegral sectionStringIndex)

-- | The null section header. It is all zeros, but it holds the section
-- count and the index of the section names that the file header cannot
-- hold.
writeNullSectionHeader :: MutableByteArray s -> Int -> Int -> Word32 -> ST s ()
writeNullSectionHeader buffer offset sectionCount sectionStringIndex = do
  when (sectionCount >= reservedSectionIndex) (write64 buffer (offset + 32) (fromIntegral sectionCount))
  when (fromIntegral sectionStringIndex >= reservedSectionIndex) (write32 buffer (offset + 40) sectionStringIndex)

writeRelocation :: ElfMachine -> MutableByteArray s -> Int -> Word64 -> FixupKind -> RelocationEntry -> ST s ()
writeRelocation machine buffer offset relocationOffset' kind (RelocationEntry symbolIndex addend) = do
  -- 'validateRelocations' rejects a kind without a type.
  let relocationType = fromMaybe 0 (machineRelocation machine kind)
  write64 buffer offset relocationOffset'
  write64 buffer (offset + 8) (fromIntegral symbolIndex `shiftL` 32 .|. relocationType)
  write64 buffer (offset + 16) (fromIntegral addend)

-- | The local symbol that stands for the start of one piece.
writeSectionSymbol :: MutableByteArray s -> Int -> Word32 -> ST s ()
writeSectionSymbol buffer offset index = do
  write8 buffer (offset + 4) 3
  write16 buffer (offset + 6) (fromIntegral index)

-- | A nameless local symbol at a distance into one piece.
writePointSymbol :: MutableByteArray s -> Int -> (Word32, Word64) -> ST s ()
writePointSymbol buffer offset (index, distance) = do
  write16 buffer (offset + 6) (fromIntegral index)
  write64 buffer (offset + 8) distance

-- | A named local function symbol at its offset in its piece.
writeFunctionSymbol :: MutableByteArray s -> Int -> (SectionRole -> Word64 -> (Word32, Word64)) -> Map Text Word32 -> (Symbol, Word64) -> ST s ()
writeFunctionSymbol buffer offset pieceOf stringIndexes (symbol, size) = do
  let (index, distance) = pieceOf TextSection (symbolOffset symbol)
  write32 buffer offset (stringIndexes Map.! symbolName symbol)
  -- STB_LOCAL and STT_FUNC.
  write8 buffer (offset + 4) 2
  write16 buffer (offset + 6) (fromIntegral index)
  write64 buffer (offset + 8) distance
  write64 buffer (offset + 16) size

-- | A global symbol: defined in a piece, at its offset in the piece, or
-- undefined.
writeNamedSymbol :: MutableByteArray s -> Int -> (SectionRole -> Word64 -> (Word32, Word64)) -> Map Text Word32 -> Symbol -> ST s ()
writeNamedSymbol buffer offset pieceOf stringIndexes symbol = do
  write32 buffer offset (stringIndexes Map.! symbolName symbol)
  write8 buffer (offset + 4) 0x10
  case symbolSection symbol of
    Nothing -> pure ()
    Just role -> do
      let (index, distance) = pieceOf role (symbolOffset symbol)
      write16 buffer (offset + 6) (fromIntegral index)
      write64 buffer (offset + 8) distance

writePieceSectionHeader :: MutableByteArray s -> Int -> Map Text Word32 -> PlacedPiece -> ST s ()
writePieceSectionHeader buffer offset names placed = do
  let piece = placedPiece placed
  write32 buffer offset (names Map.! pieceName piece)
  write32 buffer (offset + 4) (pieceType piece)
  write64 buffer (offset + 8) (pieceFlags piece)
  write64 buffer (offset + 24) (placedPieceOffset placed)
  write64 buffer (offset + 32) (pieceSize piece)
  write64 buffer (offset + 48) (1 `shiftL` pieceAlignment piece)

writeRelocationSectionHeader :: MutableByteArray s -> Int -> Map Text Word32 -> Word32 -> PlacedRelocationSection -> ST s ()
writeRelocationSectionHeader buffer offset names symbolTableIndex section = do
  let description = placedRelocationDescription section
  write32 buffer offset (names Map.! relocationName description)
  write32 buffer (offset + 4) 4
  write64 buffer (offset + 24) (placedRelocationOffset section)
  write64 buffer (offset + 32) (fromIntegral (relocationCount (pieceRelocations (relocationPiece description)) * 24))
  write32 buffer (offset + 40) symbolTableIndex
  write32 buffer (offset + 44) (relocationTargetIndex description)
  write64 buffer (offset + 48) 8
  write64 buffer (offset + 56) 24

writeTableSectionHeader :: MutableByteArray s -> Int -> Word32 -> Word32 -> Word64 -> Word64 -> Word32 -> Word32 -> Word64 -> Word64 -> ST s ()
writeTableSectionHeader buffer offset name sectionType tableOffset size link info alignment entrySize = do
  write32 buffer offset name
  write32 buffer (offset + 4) sectionType
  write64 buffer (offset + 24) tableOffset
  write64 buffer (offset + 32) size
  write32 buffer (offset + 40) link
  write32 buffer (offset + 44) info
  write64 buffer (offset + 48) alignment
  write64 buffer (offset + 56) entrySize

buildStringTable :: [Text] -> (Map Text Word32, ByteString)
buildStringTable names =
  let uniqueNames = Set.toAscList (Set.fromList names)
      offsets = scanl' (\offset name -> offset + fromIntegral (lengthWord8 name) + 1) 1 uniqueNames
      table = Text.encodeUtf8 (T.concat ("\0" : concatMap (\name -> [name, "\0"]) uniqueNames))
   in (Map.fromDistinctAscList (zip uniqueNames offsets), table)

alignUp :: Word64 -> Word64 -> Word64
alignUp alignment value = (value + alignment - 1) .&. (maxBound - (alignment - 1))
