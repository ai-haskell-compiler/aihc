{-# LANGUAGE OverloadedStrings #-}

-- | Write ARM64 Mach-O relocatable objects.
module Aihc.Native.MachO
  ( writeArm64MachO,
  )
where

import Aihc.Native.Object
import Control.Monad (forM_, replicateM_, when, zipWithM_)
import Data.Binary.Put
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Int (Int64)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (mapAccumL)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Text.Encoding qualified as Text
import Data.Word (Word32, Word64)

writeArm64MachO :: Image -> Either ObjectError BL.ByteString
writeArm64MachO image =
  writeImage (imageMetadata image) (map imageSectionBytes (imageSections image))

writeImage :: Image -> [BL.ByteString] -> Either ObjectError BL.ByteString
writeImage image payloads = do
  mapM_ (checkTaggedSymbols (imageSymbols image)) (imageSections image)
  sectionDescriptions <- mapM describeSection (imageSections image)
  let sectionCount = length sectionDescriptions
      segmentCommandSize = 72 + 80 * sectionCount
      commandsSize = segmentCommandSize + 24 + 24 + 80
      headerSize = 32 + commandsSize
      (contentEnd, placedSections) = mapAccumL placeSection (fromIntegral headerSize, 0) sectionDescriptions
      relocationStart = alignUp 8 (fst contentEnd)
  (relocationEnd, sectionsWithRelocations) <- placeRelocations relocationStart placedSections
  -- Every defined symbol is written, because each one starts an atom, and
  -- every relocation names its target symbol.
  let placedSymbols = orderSymbols (zip [0 ..] (imageSymbols image) <> atomStartSymbols (imageSymbols image))
      orderedSymbols = map snd placedSymbols
      symbolIndexes = IntMap.fromList [(source, index) | (index, (source, _)) <- zip [0 :: Word32 ..] placedSymbols]
      symbolTableOffset = alignUp 8 relocationEnd
      (stringOffsets, stringTable) = buildStringTable orderedSymbols
      stringOffset = symbolTableOffset + fromIntegral (length orderedSymbols * 16)
      stringSize = BS.length stringTable
      locals = length (filter (not . symbolGlobal) orderedSymbols)
      definitions = length (filter isExternalDefinition orderedSymbols)
      undefinedCount = length orderedSymbols - locals - definitions
      segmentFileOffset = case sectionsWithRelocations of
        [] -> 0
        section : _ -> placedFileOffset section
      segmentFileSize = fst contentEnd - segmentFileOffset
      segmentVmSize = snd contentEnd
  pure . runPut $ do
    putHeader commandsSize
    putSegment segmentCommandSize segmentFileOffset segmentFileSize segmentVmSize sectionsWithRelocations
    putBuildVersion
    putSymbolCommand symbolTableOffset (length orderedSymbols) stringOffset stringSize
    putDynamicSymbolCommand locals definitions undefinedCount
    _ <- putSectionContents (fromIntegral headerSize) (zip sectionsWithRelocations payloads)
    putPadding (relocationStart - fst contentEnd)
    mapM_ (putSectionRelocations symbolIndexes) sectionsWithRelocations
    putPadding (symbolTableOffset - relocationEnd)
    zipWithM_ (putSymbol placedSections) stringOffsets orderedSymbols
    putByteString stringTable

-- | Refuse a symbol with a pointer tag in a word that the linker fills in.
-- The linker divides the section at the symbol. The Apple linker @ld64@ then
-- writes the original bytes of the second part over the address in the word.
checkTaggedSymbols :: [Symbol] -> ImageSection -> Either ObjectError ()
checkTaggedSymbols symbols section
  | IntSet.null words' = pure ()
  | otherwise =
      forM_ [0 .. relocationCount relocations - 1] $ \index ->
        when (relocationKindAt relocations index == Absolute64 && IntSet.member (fromIntegral (relocationOffsetAt relocations index)) words') $
          Left (ObjectInvalidInput "Mach-O symbol with a pointer tag in a relocated word")
  where
    relocations = imageSectionRelocations section
    words' = IntSet.fromList [fromIntegral (symbolOffset symbol - symbolTag symbol) | symbol <- symbols, symbolTag symbol /= 0, symbolSection symbol == Just (imageSectionRole section)]

data SectionDescription = SectionDescription
  { descriptionImageSection :: !ImageSection,
    descriptionSegmentName :: !ByteString,
    descriptionSectionName :: !ByteString,
    descriptionFlags :: !Word32
  }

data PlacedSection = PlacedSection
  { placedDescription :: !SectionDescription,
    placedFileOffset :: !Word64,
    placedAddress :: !Word64,
    placedRelocationOffset :: !Word64
  }

placedImageSection :: PlacedSection -> ImageSection
placedImageSection = descriptionImageSection . placedDescription

describeSection :: ImageSection -> Either ObjectError SectionDescription
describeSection section =
  case imageSectionRole section of
    TextSection -> description "__TEXT" "__text" 0x80000400
    TextConstantsSection -> description "__TEXT" "__const" 0
    ReadOnlySection -> description "__DATA" "__const" 0
    RelocatedReadOnlySection -> Left (ObjectInvalidInput "Mach-O relocated read-only section: use the read-only section")
    DataSection -> description "__DATA" "__data" 0
    -- S_ATTR_NO_DEAD_STRIP: @-dead_strip@ keeps the section, also when no
    -- code names it. The runtime reads it between the symbols
    -- @section$start$__DATA$__aihc_info_src@ and
    -- @section$end$__DATA$__aihc_info_src@.
    InfoSourcesSection -> description "__DATA" "__aihc_info_src" 0x10000000
    NoExecuteStackSection -> Left (ObjectInvalidInput "Mach-O stack section")
  where
    description segment name flags = pure (SectionDescription section segment name flags)

placeSection :: (Word64, Word64) -> SectionDescription -> ((Word64, Word64), PlacedSection)
placeSection (fileOffset, address) description =
  let section = descriptionImageSection description
      alignment = 1 `shiftL` imageSectionAlignment section
      placedFile = alignUp alignment fileOffset
      placedAddress' = alignUp alignment address
      size = imageSectionSize section
   in ( (placedFile + size, placedAddress' + size),
        PlacedSection description placedFile placedAddress' 0
      )

placeRelocations :: Word64 -> [PlacedSection] -> Either ObjectError (Word64, [PlacedSection])
placeRelocations = mapAccumM place
  where
    place offset section = do
      count <- relocationRecordCount (imageSectionRelocations (placedImageSection section))
      let relocationOffset = if count == 0 then 0 else offset
      pure (offset + fromIntegral (count * 8), section {placedRelocationOffset = relocationOffset})

relocationRecordCount :: Relocations -> Either ObjectError Int
relocationRecordCount = fmap sum . mapM count . relocationList
  where
    count relocation =
      case relocationKind relocation of
        Absolute64 -> pure 1
        Arm64Branch26 -> pure (if relocationAddend relocation == 0 then 1 else 2)
        Arm64BitBranch26 -> pure (if relocationAddend relocation == 0 then 1 else 2)
        Arm64CondBranch26 -> pure (if relocationAddend relocation == 0 then 1 else 2)
        Arm64Page21 -> pure (if relocationAddend relocation == 0 then 1 else 2)
        Arm64PageOffset12 -> pure (if relocationAddend relocation == 0 then 1 else 2)
        Arm64GotPage21 -> pure 1
        Arm64GotPageOffset12 -> pure 1
        Arm64Distance32 -> pure 1
        Arm64DistanceBase32 -> pure 1
        kind -> Left (ObjectInvalidFixup kind)

-- | The header sets @MH_SUBSECTIONS_VIA_SYMBOLS@: the linker can then
-- divide each section at its symbols and, with @-dead_strip@, discard the
-- parts that nothing reaches.
putHeader :: Int -> Put
putHeader commandsSize = do
  putWord32le 0xfeedfacf
  putWord32le 0x0100000c
  putWord32le 0
  putWord32le 1
  putWord32le 4
  putWord32le (fromIntegral commandsSize)
  putWord32le 0x2000
  putWord32le 0

putSegment :: Int -> Word64 -> Word64 -> Word64 -> [PlacedSection] -> Put
putSegment commandSize fileOffset fileSize vmSize sections = do
  putWord32le 0x19
  putWord32le (fromIntegral commandSize)
  putFixedName ""
  putWord64le 0
  putWord64le vmSize
  putWord64le fileOffset
  putWord64le fileSize
  putWord32le 7
  putWord32le 7
  putWord32le (fromIntegral (length sections))
  putWord32le 0
  mapM_ putSection sections

putSection :: PlacedSection -> Put
putSection section = do
  let description = placedDescription section
      imageSection = descriptionImageSection description
      relocations = imageSectionRelocations imageSection
  putFixedName (descriptionSectionName description)
  putFixedName (descriptionSegmentName description)
  putWord64le (placedAddress section)
  putWord64le (imageSectionSize imageSection)
  putWord32le (fromIntegral (placedFileOffset section))
  putWord32le (fromIntegral (imageSectionAlignment imageSection))
  putWord32le (fromIntegral (placedRelocationOffset section))
  putWord32le (fromIntegral (sum (map relocationEntries (relocationList relocations)) :: Int))
  putWord32le (descriptionFlags description)
  putWord32le 0
  putWord32le 0
  putWord32le 0
  where
    relocationEntries relocation
      | relocationKind relocation `elem` [Arm64Branch26, Arm64BitBranch26, Arm64CondBranch26, Arm64Page21, Arm64PageOffset12], relocationAddend relocation /= 0 = 2
      | otherwise = 1

putBuildVersion :: Put
putBuildVersion = do
  putWord32le 0x32
  putWord32le 24
  putWord32le 1
  putWord32le 0x000b0000
  putWord32le 0
  putWord32le 0

putSymbolCommand :: Word64 -> Int -> Word64 -> Int -> Put
putSymbolCommand symbolOffset symbolCount stringOffset stringSize = do
  putWord32le 0x2
  putWord32le 24
  putWord32le (fromIntegral symbolOffset)
  putWord32le (fromIntegral symbolCount)
  putWord32le (fromIntegral stringOffset)
  putWord32le (fromIntegral stringSize)

putDynamicSymbolCommand :: Int -> Int -> Int -> Put
putDynamicSymbolCommand locals definitions undefinedCount = do
  putWord32le 0xb
  putWord32le 80
  putWord32le 0
  putWord32le (fromIntegral locals)
  putWord32le (fromIntegral locals)
  putWord32le (fromIntegral definitions)
  putWord32le (fromIntegral (locals + definitions))
  putWord32le (fromIntegral undefinedCount)
  replicateM_ 12 (putWord32le 0)

putSectionRelocations :: IntMap Word32 -> PlacedSection -> Put
-- Mach-O lists the relocations of a section from the highest offset down,
-- and the image lists them ascending.
putSectionRelocations indexes section =
  mapM_ (putRelocation . relocationAt relocations) [relocationCount relocations - 1, relocationCount relocations - 2 .. 0]
  where
    relocations = imageSectionRelocations (placedImageSection section)
    putRelocation relocation = do
      let symbolIndex = indexes IntMap.! relocationSymbol relocation
          addend = relocationAddend relocation
      case relocationKind relocation of
        Absolute64 -> putRecord relocation symbolIndex True False 3 0
        Arm64Branch26 -> putArmInstruction relocation symbolIndex True 2 2 addend
        Arm64BitBranch26 -> putArmInstruction relocation symbolIndex True 2 2 addend
        Arm64CondBranch26 -> putArmInstruction relocation symbolIndex True 2 2 addend
        Arm64Page21 -> putArmInstruction relocation symbolIndex True 2 3 addend
        Arm64PageOffset12 -> putArmInstruction relocation symbolIndex False 2 4 addend
        Arm64GotPage21 -> putRecord relocation symbolIndex True True 2 5
        Arm64GotPageOffset12 -> putRecord relocation symbolIndex True False 2 6
        -- The rows go from the last to the first, so the base comes first, as
        -- Mach-O wants it.
        Arm64DistanceBase32 -> putRecord relocation symbolIndex True False 2 1
        Arm64Distance32 -> putRecord relocation symbolIndex True False 2 0
        _ -> pure ()
    putArmInstruction :: Relocation -> Word32 -> Bool -> Word32 -> Word32 -> Int64 -> Put
    putArmInstruction relocation symbolIndex pcRelative lengthValue typeValue addend = do
      if addend == 0
        then pure ()
        else putRecord relocation (fromIntegral addend .&. 0x00ffffff) True False 2 10
      putRecord relocation symbolIndex True pcRelative lengthValue typeValue
    putRecord :: Relocation -> Word32 -> Bool -> Bool -> Word32 -> Word32 -> Put
    putRecord relocation symbolIndex external pcRelative lengthValue typeValue = do
      putWord32le (fromIntegral (relocationOffset relocation))
      putWord32le
        ( (symbolIndex .&. 0x00ffffff)
            .|. (if pcRelative then 1 `shiftL` 24 else 0)
            .|. lengthValue `shiftL` 25
            .|. (if external then 1 `shiftL` 27 else 0)
            .|. typeValue `shiftL` 28
        )

putSymbol :: [PlacedSection] -> Word32 -> Symbol -> Put
putSymbol sections stringOffset symbol = do
  putWord32le stringOffset
  case symbolSection symbol of
    Nothing -> do
      putWord8 0x01
      putWord8 0
      putWord16le 0
      putWord64le 0
    Just role -> do
      case findSection role sections of
        Just (ordinal, section) -> do
          putWord8 (if symbolGlobal symbol then 0x0f else 0x0e)
          putWord8 (fromIntegral ordinal)
          -- N_ALT_ENTRY: the symbol starts no atom of its own.
          putWord16le (if symbolInner symbol || symbolTag symbol /= 0 then 0x0200 else 0)
          putWord64le (placedAddress section + symbolOffset symbol)
        Nothing -> do
          putWord8 0x01
          putWord8 0
          putWord16le 0
          putWord64le 0

findSection :: SectionRole -> [PlacedSection] -> Maybe (Int, PlacedSection)
findSection role sections =
  case [ (index, section)
       | (index, section) <- zip [1 :: Int ..] sections,
         imageSectionRole (placedImageSection section) == role
       ] of
    value : _ -> Just value
    [] -> Nothing

-- | Mach-O wants the local symbols, then the external definitions, then the
-- undefined ones, each group in name order. 'imageSymbols' already ascends by
-- name, so a partition keeps every group in order. Each symbol carries the
-- position it had, which is what a relocation names.
orderSymbols :: [(Int, Symbol)] -> [(Int, Symbol)]
orderSymbols placed =
  filter (not . symbolGlobal . snd) placed
    <> filter (isExternalDefinition . snd) placed
    <> filter ((== Nothing) . symbolSection . snd) placed

-- | A private symbol at the start of each atom whose own symbol has a
-- pointer tag. A Mach-O linker divides a section only at the address of a
-- symbol. Without this symbol, the first bytes of the pad of the object are
-- a part of the atom before it. No relocation names the symbol, so its
-- position is not a position of an image symbol.
atomStartSymbols :: [Symbol] -> [(Int, Symbol)]
atomStartSymbols symbols =
  [ (-1 - index, Symbol ("lt" <> T.pack (show index)) False (symbolSection symbol) (symbolOffset symbol - symbolTag symbol) 0 False)
  | (index, symbol) <- zip [0 :: Int ..] (filter ((/= 0) . symbolTag) symbols)
  ]

isExternalDefinition :: Symbol -> Bool
isExternalDefinition symbol = symbolGlobal symbol && isJust (symbolSection symbol)

-- | The string table, and the offset of the name of each symbol in the order
-- the symbols are written.
buildStringTable :: [Symbol] -> ([Word32], ByteString)
buildStringTable symbols =
  let (size, entries) = mapAccumL add 1 symbols
      table = BS.cons 0 (BS.concat [bytes <> BS.singleton 0 | (_, bytes) <- entries])
      paddedSize = fromIntegral (alignUp 4 (fromIntegral size))
   in (map fst entries, table <> BS.replicate (paddedSize - BS.length table) 0)
  where
    add offset symbol =
      let bytes = Text.encodeUtf8 (symbolName symbol)
       in (offset + BS.length bytes + 1, (fromIntegral offset, bytes))

putFixedName :: ByteString -> Put
putFixedName name = putByteString (BS.take 16 name) >> replicateM_ (16 - min 16 (BS.length name)) (putWord8 0)

putSectionContents :: Word64 -> [(PlacedSection, BL.ByteString)] -> PutM Word64
putSectionContents offset sections =
  case sections of
    [] -> pure offset
    (section, bytes) : rest -> do
      putPadding (placedFileOffset section - offset)
      putLazyByteString bytes
      putSectionContents (placedFileOffset section + imageSectionSize (placedImageSection section)) rest

putPadding :: Word64 -> Put
putPadding count = replicateM_ (fromIntegral count) (putWord8 0)

alignUp :: Word64 -> Word64 -> Word64
alignUp alignment value = (value + alignment - 1) .&. complementMask
  where
    complementMask = maxBound - (alignment - 1)

mapAccumM :: (state -> value -> Either error (state, result)) -> state -> [value] -> Either error (state, [result])
mapAccumM function = go
  where
    go state values =
      case values of
        [] -> pure (state, [])
        value : rest -> do
          (next, result) <- function state value
          (final, results) <- go next rest
          pure (final, result : results)
