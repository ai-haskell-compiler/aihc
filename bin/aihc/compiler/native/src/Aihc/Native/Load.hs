{-# LANGUAGE OverloadedStrings #-}

-- | Load a relocatable object into the memory of a running program.
--
-- The native engine of the repl does not link a library or an executable
-- for each input. The compiler writes the object of the input, and this
-- module puts the sections of the object into one block of memory of the
-- engine and applies the relocations. The engine then runs the code of
-- the block.
--
-- The module reads the objects that the object writers of aihc make: ARM64
-- Mach-O objects ("Aihc.Native.MachO") and ARM64 and AMD64 ELF objects
-- ("Aihc.Native.Elf"). It accepts only the relocation kinds of these
-- writers. The functions are pure: the caller gets the addresses of the
-- undefined symbols from the engine, and gives the bytes of the block to
-- the engine.
--
-- The block has three parts, each on its own pages:
--
-- 1. The code: the code sections and a stub for each undefined function
--    that a branch calls. A stub jumps to an absolute address, so a branch
--    reaches a function at each distance.
-- 2. The read-only data: the read-only sections and a slot for each symbol
--    that a Global Offset Table relocation names. A slot holds the address
--    of its symbol.
-- 3. The data: the sections that the program can change.
module Aihc.Native.Load
  ( LoadArchitecture (..),
    LoadFormat (..),
    LoadObject (..),
    LoadSection (..),
    SectionAccess (..),
    LoadSymbol (..),
    LoadRelocation (..),
    LoadRelocationKind (..),
    readLoadObject,
    loadUndefinedNames,
    LoadLayout (..),
    layoutLoadObject,
    loadGlobalAddresses,
    LinkedObject (..),
    linkLoadObject,
    loadPageSize,
  )
where

import Control.Monad (foldM, forM, forM_, mfilter, unless, when)
import Data.Bits (shiftL, shiftR, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Unsafe qualified as BSU
import Data.Int (Int32, Int64)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (foldl', mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word16, Word32, Word64, Word8)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)

-- | The instruction set of an object.
data LoadArchitecture
  = LoadArm64
  | LoadAmd64
  deriving (Eq, Show)

-- | The file format of an object.
data LoadFormat
  = LoadMachO
  | LoadElf
  deriving (Eq, Show)

-- | The parts of an object that the loader uses.
data LoadObject = LoadObject
  { loadFormat :: !LoadFormat,
    loadArchitecture :: !LoadArchitecture,
    -- | The sections that the program uses at run time. The relocations
    -- name a section by its position in this list.
    loadSections :: ![LoadSection],
    -- | The symbols. The relocations name a symbol by its position in this
    -- list.
    loadSymbols :: ![LoadSymbol]
  }
  deriving (Eq, Show)

-- | What the program can do with the memory of a section.
data SectionAccess
  = -- | Read and run.
    AccessCode
  | -- | Read only.
    AccessReadOnly
  | -- | Read and write.
    AccessData
  deriving (Eq, Ord, Show)

data LoadSection = LoadSection
  { loadSectionName :: !Text,
    loadSectionAccess :: !SectionAccess,
    -- | The alignment in bytes. It is a power of two.
    loadSectionAlignment :: !Word64,
    loadSectionSize :: !Word64,
    -- | The contents. A section of zeros has no bytes.
    loadSectionBytes :: !ByteString,
    loadSectionRelocations :: ![LoadRelocation]
  }
  deriving (Eq, Show)

data LoadSymbol = LoadSymbol
  { -- | The name as C code and @dlsym@ give it. The loader removes the
    -- underscore that Mach-O adds to each name.
    loadSymbolName :: !Text,
    -- | The section of a defined symbol, and the offset of the symbol in
    -- the section. An undefined symbol has no section.
    loadSymbolPlace :: !(Maybe (Int, Word64)),
    loadSymbolGlobal :: !Bool,
    -- | An undefined weak symbol has the address zero when the program has
    -- no definition.
    loadSymbolWeak :: !Bool
  }
  deriving (Eq, Show)

data LoadRelocationKind
  = -- | A 64-bit address.
    RelocationAbsolute64
  | -- | The 26-bit offset of an ARM64 branch.
    RelocationArm64Branch26
  | -- | The page of an ARM64 @adrp@.
    RelocationArm64Page21
  | -- | The offset in its page of an address, in an ARM64 @add@ or in a
    -- load or a store.
    RelocationArm64PageOffset12
  | -- | 'RelocationArm64Page21' for the slot of a symbol.
    RelocationArm64GotPage21
  | -- | 'RelocationArm64PageOffset12' for the slot of a symbol.
    RelocationArm64GotPageOffset12
  | -- | A 32-bit offset from the place.
    RelocationArm64Offset32
  | -- | A 32-bit offset from the place.
    RelocationAmd64Pc32
  | -- | A 32-bit offset from the place to a function.
    RelocationAmd64Plt32
  | -- | A 32-bit offset from the place to the slot of a symbol.
    RelocationAmd64GotPc32
  deriving (Eq, Show)

data LoadRelocation = LoadRelocation
  { -- | The offset of the place in its section.
    loadRelocationOffset :: !Word64,
    loadRelocationKind :: !LoadRelocationKind,
    -- | The position of the symbol in 'loadSymbols'.
    loadRelocationSymbol :: !Int,
    loadRelocationAddend :: !Int64
  }
  deriving (Eq, Show)

-- | The size of a page. The loader puts each part of a block on its own
-- pages, so each part can have its own access. The pages of macOS on ARM64
-- have 16 KB, and a page of 16 KB is also correct for 4 KB pages.
loadPageSize :: Word64
loadPageSize = 16384

-- | Read a Mach-O ARM64 object or an ELF AMD64 object.
readLoadObject :: ByteString -> Either Text LoadObject
readLoadObject bytes
  | BS.take 4 bytes == BS.pack [0xcf, 0xfa, 0xed, 0xfe] = readMachO bytes
  | BS.take 4 bytes == BS.pack [0x7f, 0x45, 0x4c, 0x46] = readElf bytes
  | otherwise = Left "The object is not a 64-bit Mach-O object or a 64-bit ELF object."

-- | The names of the undefined symbols that the relocations name, without
-- repeats.
loadUndefinedNames :: LoadObject -> [Text]
loadUndefinedNames object =
  Map.keys . Map.fromList $
    [ (loadSymbolName symbol, ())
    | index <- distinct [loadRelocationSymbol relocation | section <- loadSections object, relocation <- loadSectionRelocations section],
      Just symbol <- [IntMap.lookup index symbols],
      loadSymbolPlace symbol == Nothing
    ]
  where
    symbols = symbolPositions object

-- | The symbols of an object by their position. An object can have many
-- thousands of symbols and relocations. Thus, a function that looks up the
-- symbol of each relocation makes this map one time.
symbolPositions :: LoadObject -> IntMap LoadSymbol
symbolPositions object = IntMap.fromDistinctAscList (zip [0 ..] (loadSymbols object))

-- | The numbers without repeats, in the order of their first position.
distinct :: [Int] -> [Int]
distinct = go IntSet.empty
  where
    go _ [] = []
    go seen (number : rest)
      | IntSet.member number seen = go seen rest
      | otherwise = number : go (IntSet.insert number seen) rest

-- | Where each part of an object goes in its block.
data LoadLayout = LoadLayout
  { -- | The size of the block. It is a multiple of 'loadPageSize'.
    layoutSize :: !Word64,
    -- | The offset of each section in the block, by the position of the
    -- section.
    layoutSections :: !(IntMap Word64),
    -- | The offset of the stub of each undefined function that a branch
    -- calls, by the position of the symbol.
    layoutStubs :: !(IntMap Word64),
    -- | The offset of the slot of each symbol that a Global Offset Table
    -- relocation names, by the position of the symbol.
    layoutSlots :: !(IntMap Word64),
    -- | The offset, the size, and the access of each part of the block. A
    -- part has whole pages.
    layoutParts :: ![(Word64, Word64, SectionAccess)]
  }
  deriving (Eq, Show)

-- | Put the sections, the stubs, and the slots of an object in a block.
layoutLoadObject :: LoadObject -> LoadLayout
layoutLoadObject object =
  LoadLayout
    { layoutSize = dataEnd,
      layoutSections = IntMap.fromList (codeSections <> readOnlySections <> dataSections),
      layoutStubs = IntMap.fromList stubs,
      layoutSlots = IntMap.fromList slots,
      layoutParts = filter (\(_, size, _) -> size > 0) [(0, codeEnd, AccessCode), (codeEnd, readOnlyEnd - codeEnd, AccessReadOnly), (readOnlyEnd, dataEnd - readOnlyEnd, AccessData)]
    }
  where
    indexed = zip [0 ..] (loadSections object)
    placeSections start access =
      mapAccumL
        ( \offset (index, section) ->
            let placed = alignTo (loadSectionAlignment section) offset
             in (placed + loadSectionSize section, (index, placed))
        )
        start
        [entry | entry@(_, section) <- indexed, loadSectionAccess section == access]
    (codeSectionsEnd, codeSections) = placeSections 0 AccessCode
    stubSymbols = distinct [loadRelocationSymbol relocation | (_, section) <- indexed, relocation <- loadSectionRelocations section, loadRelocationKind relocation `elem` [RelocationArm64Branch26, RelocationAmd64Plt32], isUndefined (loadRelocationSymbol relocation)]
    stubStart = alignTo 16 codeSectionsEnd
    stubs = [(symbol, stubStart + 16 * fromIntegral position) | (position, symbol) <- zip [0 :: Int ..] stubSymbols]
    codeEnd = alignTo loadPageSize (stubStart + 16 * fromIntegral (length stubSymbols))
    (readOnlySectionsEnd, readOnlySections) = placeSections codeEnd AccessReadOnly
    slotSymbols = distinct [loadRelocationSymbol relocation | (_, section) <- indexed, relocation <- loadSectionRelocations section, loadRelocationKind relocation `elem` [RelocationArm64GotPage21, RelocationArm64GotPageOffset12, RelocationAmd64GotPc32]]
    slotStart = alignTo 8 readOnlySectionsEnd
    slots = [(symbol, slotStart + 8 * fromIntegral position) | (position, symbol) <- zip [0 :: Int ..] slotSymbols]
    readOnlyEnd = alignTo loadPageSize (slotStart + 8 * fromIntegral (length slotSymbols))
    (dataSectionsEnd, dataSections) = placeSections readOnlyEnd AccessData
    dataEnd = alignTo loadPageSize dataSectionsEnd
    isUndefined index = maybe False ((== Nothing) . loadSymbolPlace) (IntMap.lookup index symbols)
    symbols = symbolPositions object

alignTo :: Word64 -> Word64 -> Word64
alignTo alignment value
  | alignment <= 1 = value
  | otherwise = (value + alignment - 1) `div` alignment * alignment

-- | The address of each global symbol that an object defines, for a block
-- at the address. A group of objects that refer to each other needs these
-- addresses before the link of each object.
loadGlobalAddresses :: LoadObject -> LoadLayout -> Word64 -> [(Text, Word64)]
loadGlobalAddresses object layout base =
  [ (loadSymbolName symbol, base + start + offset)
  | symbol <- loadSymbols object,
    loadSymbolGlobal symbol,
    Just (section, offset) <- [loadSymbolPlace symbol],
    Just start <- [IntMap.lookup section (layoutSections layout)]
  ]

-- | An object at its address in the engine.
data LinkedObject = LinkedObject
  { -- | The bytes of the block, with the relocations applied.
    linkedBytes :: !ByteString,
    -- | The address of each global symbol that the object defines.
    linkedGlobals :: ![(Text, Word64)]
  }
  deriving (Eq, Show)

-- | Apply the relocations of an object for a block at the address. The
-- function gives the address of an undefined symbol. The address must be
-- a multiple of 'loadPageSize'.
linkLoadObject :: LoadObject -> LoadLayout -> Word64 -> (Text -> Maybe Word64) -> Either Text LinkedObject
linkLoadObject object layout base lookupSymbol = do
  when (base `mod` loadPageSize /= 0) (Left "The address of the block is not at the start of a page.")
  addresses <- forM (zip [0 :: Int ..] (loadSymbols object)) $ \(index, symbol) ->
    case loadSymbolPlace symbol of
      Just (section, offset) ->
        case IntMap.lookup section (layoutSections layout) of
          Just start -> pure (index, base + start + offset)
          Nothing -> Left ("The symbol " <> loadSymbolName symbol <> " is in a section that the object does not have.")
      Nothing ->
        case lookupSymbol (loadSymbolName symbol) of
          Just address -> pure (index, address)
          Nothing
            | loadSymbolWeak symbol || not (used index) -> pure (index, 0)
            | otherwise -> Left ("The program has no definition of the symbol " <> loadSymbolName symbol <> ".")
  let addressOf = IntMap.fromList addresses
      symbolAddress index = IntMap.findWithDefault 0 index addressOf
  sectionPatches <- fmap concat . forM (zip [0 :: Int ..] (loadSections object)) $ \(index, section) -> do
    start <- maybe (Left "The layout has no place for a section.") pure (IntMap.lookup index (layoutSections layout))
    forM (loadSectionRelocations section) $ \relocation -> do
      let place = base + start + loadRelocationOffset relocation
          target = symbolAddress (loadRelocationSymbol relocation)
          stub = (base +) <$> IntMap.lookup (loadRelocationSymbol relocation) (layoutStubs layout)
          slot = (base +) <$> IntMap.lookup (loadRelocationSymbol relocation) (layoutSlots layout)
          addend = loadRelocationAddend relocation
          name = maybe "?" loadSymbolName (IntMap.lookup (loadRelocationSymbol relocation) symbols)
      original <- instructionAt section (loadRelocationOffset relocation) (loadRelocationKind relocation)
      patch <- either (\message -> Left ("The relocation to " <> name <> " in " <> loadSectionName section <> ": " <> message)) pure (relocate (loadRelocationKind relocation) place target addend stub slot original)
      pure (start + loadRelocationOffset relocation, patch)
  let stubPatches =
        [ (offset, stubBytes (loadArchitecture object) (symbolAddress symbol))
        | (symbol, offset) <- IntMap.toList (layoutStubs layout)
        ]
      slotPatches = [(offset, word64Bytes (symbolAddress symbol)) | (symbol, offset) <- IntMap.toList (layoutSlots layout)]
      contents = [(start, loadSectionBytes section) | (index, section) <- zip [0 ..] (loadSections object), Just start <- [IntMap.lookup index (layoutSections layout)]]
      bytes = fillBlock (fromIntegral (layoutSize layout)) (contents <> stubPatches <> slotPatches <> sectionPatches)
      globals =
        [ (loadSymbolName symbol, symbolAddress index)
        | (index, symbol) <- zip [0 ..] (loadSymbols object),
          loadSymbolGlobal symbol,
          loadSymbolPlace symbol /= Nothing
        ]
  pure LinkedObject {linkedBytes = bytes, linkedGlobals = globals}
  where
    symbols = symbolPositions object
    usedSymbols = IntMap.fromList [(loadRelocationSymbol relocation, ()) | section <- loadSections object, relocation <- loadSectionRelocations section]
    used index = IntMap.member index usedSymbols

-- | The bytes of a block: zeros, and then each piece at its offset, in
-- the order of the list.
fillBlock :: Int -> [(Word64, ByteString)] -> ByteString
fillBlock size pieces =
  BSI.unsafeCreate size $ \pointer -> do
    fillBytes pointer 0 size
    forM_ pieces $ \(offset, piece) -> copyPiece pointer (fromIntegral offset) piece

copyPiece :: Ptr Word8 -> Int -> ByteString -> IO ()
copyPiece pointer offset piece =
  BSU.unsafeUseAsCStringLen piece $ \(source, size) ->
    copyBytes (pointer `plusPtr` offset) (castPtr source) size

-- | The 32-bit instruction at a place, for the relocations that change an
-- instruction. The other relocations replace the bytes of the place.
instructionAt :: LoadSection -> Word64 -> LoadRelocationKind -> Either Text Word32
instructionAt section offset kind
  | kind `elem` [RelocationArm64Branch26, RelocationArm64Page21, RelocationArm64PageOffset12, RelocationArm64GotPage21, RelocationArm64GotPageOffset12] =
      maybe (Left ("A relocation of " <> loadSectionName section <> " is outside the section.")) Right (word32At (loadSectionBytes section) (fromIntegral offset))
  | otherwise = pure 0

-- | The new bytes of a place.
relocate :: LoadRelocationKind -> Word64 -> Word64 -> Int64 -> Maybe Word64 -> Maybe Word64 -> Word32 -> Either Text ByteString
relocate kind place target addend stub slot original =
  case kind of
    RelocationAbsolute64 -> pure (word64Bytes (target + fromIntegral addend))
    RelocationArm64Branch26 -> do
      let direct = distance (target + fromIntegral addend) place
      destination <-
        if fitsSigned 28 direct
          then pure (target + fromIntegral addend)
          else case stub of
            Just address | addend == 0 -> pure address
            _ -> Left "the branch cannot reach its target"
      let offset = distance destination place
      unless (fitsSigned 28 offset && offset .&. 3 == 0) (Left "the branch cannot reach its stub")
      pure (word32Bytes ((original .&. 0xfc000000) .|. (fromIntegral (offset `shiftR` 2) .&. 0x03ffffff)))
    RelocationArm64Page21 -> page (target + fromIntegral addend)
    RelocationArm64GotPage21 -> withSlot page
    RelocationArm64PageOffset12 -> pageOffset (target + fromIntegral addend)
    RelocationArm64GotPageOffset12 -> withSlot pageOffset
    RelocationArm64Offset32 -> pc32 (target + fromIntegral addend)
    RelocationAmd64Pc32 -> pc32 (target + fromIntegral addend)
    RelocationAmd64Plt32
      | fitsSigned 32 (distance (target + fromIntegral addend) place) -> pc32 (target + fromIntegral addend)
      | otherwise ->
          case stub of
            Just address -> pc32 (address + fromIntegral addend)
            Nothing -> Left "the call cannot reach its target"
    RelocationAmd64GotPc32 ->
      case slot of
        Just address -> pc32 (address + fromIntegral addend)
        Nothing -> Left "the symbol has no slot"
  where
    withSlot function =
      case slot of
        Just address | addend == 0 -> function address
        _ -> Left "the symbol has no slot"
    page address = do
      let pages = fromIntegral (address `shiftR` 12) - fromIntegral (place `shiftR` 12) :: Integer
      unless (pages >= -(2 ^ (20 :: Int)) && pages < 2 ^ (20 :: Int)) (Left "the page is too far from the instruction")
      let immediate = fromIntegral pages .&. 0x1fffff :: Word32
      pure (word32Bytes ((original .&. 0x9f00001f) .|. ((immediate .&. 3) `shiftL` 29) .|. ((immediate `shiftR` 2) `shiftL` 5)))
    pageOffset address = do
      let low = fromIntegral (address .&. 0xfff) :: Word32
          scale = accessScale original
      unless (low .&. ((1 `shiftL` scale) - 1) == 0) (Left "the address does not have the alignment of the access")
      pure (word32Bytes ((original .&. 0xffc003ff) .|. ((low `shiftR` scale) `shiftL` 10)))
    pc32 address = do
      let offset = distance address place
      unless (fitsSigned 32 offset) (Left "the target is too far from the place")
      pure (word32Bytes (fromIntegral offset))

-- | The scale of the 12-bit offset of an ARM64 instruction: zero for an
-- @add@, and the log of the access size for a load or a store.
accessScale :: Word32 -> Int
accessScale instruction
  | instruction .&. 0x3b000000 == 0x39000000 =
      let size = fromIntegral (instruction `shiftR` 30)
       in if testBit instruction 26 && testBit instruction 23 && size == 0 then 4 else size
  | otherwise = 0

-- | The signed distance from the place to the address.
distance :: Word64 -> Word64 -> Integer
distance address place = toInteger (fromIntegral address :: Int64) - toInteger (fromIntegral place :: Int64)

fitsSigned :: Int -> Integer -> Bool
fitsSigned bits value = value >= -(2 ^ (bits - 1)) && value < 2 ^ (bits - 1)

-- | A stub that jumps to an address.
stubBytes :: LoadArchitecture -> Word64 -> ByteString
stubBytes architecture address =
  case architecture of
    -- ldr x16, #8; br x16; .quad address
    LoadArm64 -> word32Bytes 0x58000050 <> word32Bytes 0xd61f0200 <> word64Bytes address
    -- jmp *0(%rip); .quad address
    LoadAmd64 -> BS.pack [0xff, 0x25, 0, 0, 0, 0] <> word64Bytes address

word32Bytes :: Word32 -> ByteString
word32Bytes value = BS.pack [fromIntegral (value `shiftR` (8 * index)) | index <- [0 .. 3]]

word64Bytes :: Word64 -> ByteString
word64Bytes value = BS.pack [fromIntegral (value `shiftR` (8 * index)) | index <- [0 .. 7]]

-- Readers of little-endian numbers. A reader gives 'Nothing' when the
-- number is not in the bytes.

word8At :: ByteString -> Int -> Maybe Word8
word8At bytes offset
  | offset >= 0 && offset < BS.length bytes = Just (BSU.unsafeIndex bytes offset)
  | otherwise = Nothing

wordAt :: Int -> ByteString -> Int -> Maybe Word64
wordAt size bytes offset
  | offset >= 0 && offset <= BS.length bytes - size =
      Just (foldl' (\value index -> value .|. (fromIntegral (BSU.unsafeIndex bytes (offset + index)) `shiftL` (8 * index))) 0 [0 .. size - 1])
  | otherwise = Nothing

word16At :: ByteString -> Int -> Maybe Word16
word16At bytes offset = fromIntegral <$> wordAt 2 bytes offset

word32At :: ByteString -> Int -> Maybe Word32
word32At bytes offset = fromIntegral <$> wordAt 4 bytes offset

word64At :: ByteString -> Int -> Maybe Word64
word64At = wordAt 8

-- | A number of the object, or an error that names what is missing.
required :: Text -> Maybe value -> Either Text value
required what = maybe (Left ("The object is truncated at the " <> what <> ".")) Right

-- | The bytes of a range of the object.
sliceOf :: Text -> ByteString -> Word64 -> Word64 -> Either Text ByteString
sliceOf what bytes offset size
  | offset + size <= fromIntegral (BS.length bytes) = pure (BS.take (fromIntegral size) (BS.drop (fromIntegral offset) bytes))
  | otherwise = Left ("The object is truncated at the " <> what <> ".")

-- | The name that starts at an offset of a string table.
nameAt :: ByteString -> Word64 -> Text
nameAt table offset = TE.decodeUtf8Lenient (BS.takeWhile (/= 0) (BS.drop (fromIntegral offset) table))

-- Mach-O

-- | A section of a Mach-O object, as its header gives it.
data MachOSection = MachOSection
  { machOSegment :: !Text,
    machOName :: !Text,
    machOAddress :: !Word64,
    machOSize :: !Word64,
    machOOffset :: !Word64,
    machOAlignment :: !Word64,
    machORelocationOffset :: !Word64,
    machORelocationCount :: !Word64,
    machOFlags :: !Word32
  }

readMachO :: ByteString -> Either Text LoadObject
readMachO bytes = do
  cpu <- required "header" (word32At bytes 4)
  unless (cpu == 0x0100000c) (Left "The Mach-O object is not for ARM64.")
  fileType <- required "header" (word32At bytes 12)
  unless (fileType == 1) (Left "The Mach-O file is not a relocatable object.")
  commandCount <- required "header" (word32At bytes 16)
  (sections, symbolTable) <- foldM command ([], Nothing) . take (fromIntegral commandCount) =<< commandOffsets 32 (fromIntegral commandCount)
  let allSections = reverse sections
      -- The sections that the program does not use at run time: the
      -- debug information and the unwind tables. No code names them.
      kept = [(ordinal, section) | (ordinal, section) <- zip [1 :: Int ..] allSections, keepSection section]
      positions = IntMap.fromList [(ordinal, position) | (position, (ordinal, _)) <- zip [0 ..] kept]
  rawSymbols <- maybe (pure []) (readMachOSymbols bytes) symbolTable
  let symbols =
        [ LoadSymbol
            { loadSymbolName = name,
              loadSymbolPlace =
                if kind == 0x0e
                  then case (IntMap.lookup (fromIntegral sectionOrdinal) positions, drop (fromIntegral sectionOrdinal - 1) allSections) of
                    (Just position, section : _) -> Just (position, value - machOAddress section)
                    _ -> Nothing
                  else Nothing,
              loadSymbolGlobal = symbolType .&. 1 /= 0,
              loadSymbolWeak = description .&. 0x40 /= 0
            }
        | (name, symbolType, sectionOrdinal, description, value) <- rawSymbols,
          let kind = symbolType .&. 0x0e
        ]
  loaded <- forM (zip [0 ..] kept) $ \(position, (_, section)) -> do
    contents <-
      if machOFlags section .&. 0xff == 1
        then pure BS.empty
        else sliceOf "section contents" bytes (machOOffset section) (machOSize section)
    relocations <- readMachORelocations bytes contents section [offset | symbol <- symbols, let offset = snd <$> mfilter ((== position) . fst) (loadSymbolPlace symbol)]
    pure
      LoadSection
        { loadSectionName = machOSegment section <> "," <> machOName section,
          loadSectionAccess = machOAccess section,
          loadSectionAlignment = 1 `shiftL` fromIntegral (machOAlignment section),
          loadSectionSize = machOSize section,
          loadSectionBytes = contents,
          loadSectionRelocations = relocations
        }
  pure LoadObject {loadFormat = LoadMachO, loadArchitecture = LoadArm64, loadSections = loaded, loadSymbols = symbols}
  where
    commandOffsets offset count
      | count <= (0 :: Int) = pure []
      | otherwise = do
          size <- required "load commands" (word32At bytes (offset + 4))
          when (size < 8) (Left "A Mach-O load command has a size that is not correct.")
          (offset :) <$> commandOffsets (offset + fromIntegral size) (count - 1)
    command (sections, symbolTable) offset = do
      kind <- required "load commands" (word32At bytes offset)
      case kind of
        0x19 -> do
          count <- required "segment" (word32At bytes (offset + 64))
          found <- forM [0 .. fromIntegral count - 1] (machOSectionAt (offset + 72))
          pure (reverse found <> sections, symbolTable)
        0x2 -> do
          symbolOffset <- required "symbol table command" (word32At bytes (offset + 8))
          symbolCount <- required "symbol table command" (word32At bytes (offset + 12))
          stringOffset <- required "symbol table command" (word32At bytes (offset + 16))
          stringSize <- required "symbol table command" (word32At bytes (offset + 20))
          pure (sections, Just (symbolOffset, symbolCount, stringOffset, stringSize))
        _ -> pure (sections, symbolTable)
    machOSectionAt start index = do
      let offset = start + 80 * index
          name at = nameAt (BS.take 16 (BS.drop at bytes)) 0
      address <- required "section header" (word64At bytes (offset + 32))
      size <- required "section header" (word64At bytes (offset + 40))
      fileOffset <- required "section header" (word32At bytes (offset + 48))
      alignment <- required "section header" (word32At bytes (offset + 52))
      relocationOffset <- required "section header" (word32At bytes (offset + 56))
      relocationCount <- required "section header" (word32At bytes (offset + 60))
      flags <- required "section header" (word32At bytes (offset + 64))
      pure
        MachOSection
          { machOName = name offset,
            machOSegment = name (offset + 16),
            machOAddress = address,
            machOSize = size,
            machOOffset = fromIntegral fileOffset,
            machOAlignment = fromIntegral alignment,
            machORelocationOffset = fromIntegral relocationOffset,
            machORelocationCount = fromIntegral relocationCount,
            machOFlags = flags
          }
    keepSection section =
      machOSegment section `notElem` ["__DWARF", "__LD"]
        && machOName section `notElem` ["__eh_frame", "__compact_unwind"]
        && machOFlags section .&. 0x02000000 == 0

-- | The access of a Mach-O section.
machOAccess :: MachOSection -> SectionAccess
machOAccess section
  | machOFlags section .&. 0x80000400 /= 0 = AccessCode
  | machOSegment section == "__TEXT" = AccessReadOnly
  | machOSegment section == "__DATA" && machOName section == "__const" = AccessReadOnly
  | otherwise = AccessData

-- | The name, the type, the section, the description, and the value of
-- each symbol of a Mach-O object.
readMachOSymbols :: ByteString -> (Word32, Word32, Word32, Word32) -> Either Text [(Text, Word8, Word8, Word16, Word64)]
readMachOSymbols bytes (symbolOffset, symbolCount, stringOffset, stringSize) = do
  table <- sliceOf "string table" bytes (fromIntegral stringOffset) (fromIntegral stringSize)
  forM [0 .. fromIntegral symbolCount - 1] $ \index -> do
    let offset = fromIntegral symbolOffset + 16 * index
    nameOffset <- required "symbol table" (word32At bytes offset)
    symbolType <- required "symbol table" (word8At bytes (offset + 4))
    section <- required "symbol table" (word8At bytes (offset + 5))
    description <- required "symbol table" (word16At bytes (offset + 6))
    value <- required "symbol table" (word64At bytes (offset + 8))
    let name = nameAt table (fromIntegral nameOffset)
    pure (maybe name snd (T.uncons name >>= \(first, rest) -> if first == '_' then Just (first, rest) else Nothing), symbolType, section, description, value)

-- | The relocations of a Mach-O section. An @ARM64_RELOC_ADDEND@ record
-- gives the addend of the next record. A 64-bit address has its addend in
-- the bytes of the place. An @ARM64_RELOC_SUBTRACTOR@ record gives the base of
-- the distance that the next record names. The base is in the same section, so
-- the distance is an offset from the place. The last argument gives the offset
-- in the section of each symbol of the section.
readMachORelocations :: ByteString -> ByteString -> MachOSection -> [Maybe Word64] -> Either Text [LoadRelocation]
readMachORelocations bytes contents section offsets = go 0 Nothing Nothing []
  where
    bases = IntMap.fromList [(index, offset) | (index, Just offset) <- zip [0 ..] offsets]
    count = fromIntegral (machORelocationCount section) :: Int
    go index pending base found
      | index >= count = pure (reverse found)
      | otherwise = do
          let offset = fromIntegral (machORelocationOffset section) + 8 * index
          address <- required "relocations" (word32At bytes offset)
          info <- required "relocations" (word32At bytes (offset + 4))
          let symbol = fromIntegral (info .&. 0x00ffffff) :: Int
              external = testBit info 27
              size = (info `shiftR` 25) .&. 3
              kind = info `shiftR` 28
              addend = fromMaybe 0 pending
              place = fromIntegral address
              relocation relocationKind relocationAddend = LoadRelocation place relocationKind symbol relocationAddend
          case kind of
            10 -> go (index + 1) (Just (signed24 (fromIntegral symbol))) base found
            1 -> do
              offset' <- maybe (Left ("A distance in " <> machOName section <> " has a base in another section.")) pure (IntMap.lookup symbol bases)
              go (index + 1) pending (Just offset') found
            _ -> do
              unless external (Left ("A relocation of " <> machOName section <> " names a section and not a symbol."))
              loaded <- case kind of
                0
                  | size == 3, isNothing base -> do
                      stored <- required "relocated data" (word64At contents (fromIntegral address))
                      pure (relocation RelocationAbsolute64 (fromIntegral stored))
                  | size == 2, Just start <- base -> do
                      stored <- required "relocated data" (word32At contents (fromIntegral address))
                      pure (relocation RelocationArm64Offset32 (fromIntegral (fromIntegral stored :: Int32) + fromIntegral place - fromIntegral start))
                  | otherwise -> Left "A 32-bit address relocation is not supported."
                2 -> pure (relocation RelocationArm64Branch26 addend)
                3 -> pure (relocation RelocationArm64Page21 addend)
                4 -> pure (relocation RelocationArm64PageOffset12 addend)
                5 -> pure (relocation RelocationArm64GotPage21 addend)
                6 -> pure (relocation RelocationArm64GotPageOffset12 addend)
                _ -> Left ("The Mach-O relocation type " <> T.pack (show kind) <> " is not supported.")
              go (index + 1) Nothing Nothing (loaded : found)
    signed24 :: Int64 -> Int64
    signed24 value = if value >= 0x800000 then value - 0x1000000 else value

-- ELF

-- | A section of an ELF object, as its header gives it.
data ElfSection = ElfSection
  { elfName :: !Text,
    elfType :: !Word32,
    elfFlags :: !Word64,
    elfOffset :: !Word64,
    elfSize :: !Word64,
    elfLink :: !Word32,
    elfInfo :: !Word32,
    elfAlignment :: !Word64
  }

readElf :: ByteString -> Either Text LoadObject
readElf bytes = do
  unless (word8At bytes 4 == Just 2 && word8At bytes 5 == Just 1) (Left "The ELF object is not a 64-bit little-endian object.")
  machine <- required "header" (word16At bytes 18)
  architecture <- case machine of
    62 -> pure LoadAmd64
    183 -> pure LoadArm64
    _ -> Left "The ELF object is not for AMD64 or ARM64."
  fileType <- required "header" (word16At bytes 16)
  unless (fileType == 1) (Left "The ELF file is not a relocatable object.")
  headerOffset <- required "header" (word64At bytes 40)
  -- A section count or an index of the section names that is too large for
  -- the header is in the null section header.
  shortCount <- required "header" (word16At bytes 60)
  shortNamesIndex <- required "header" (word16At bytes 62)
  headerCount <- if shortCount == 0 then required "section header" (word64At bytes (fromIntegral headerOffset + 32)) else pure (fromIntegral shortCount)
  namesIndex <- if shortNamesIndex == 0xffff then required "section header" (word32At bytes (fromIntegral headerOffset + 40)) else pure (fromIntegral shortNamesIndex)
  rawSections <- forM [0 .. fromIntegral headerCount - 1] $ \index -> do
    let offset = fromIntegral headerOffset + 64 * index
    name <- required "section header" (word32At bytes offset)
    sectionType <- required "section header" (word32At bytes (offset + 4))
    flags <- required "section header" (word64At bytes (offset + 8))
    fileOffset <- required "section header" (word64At bytes (offset + 24))
    size <- required "section header" (word64At bytes (offset + 32))
    link <- required "section header" (word32At bytes (offset + 40))
    info <- required "section header" (word32At bytes (offset + 44))
    alignment <- required "section header" (word64At bytes (offset + 48))
    pure (name, ElfSection "" sectionType flags fileOffset size link info alignment)
  nameTable <- case drop (fromIntegral namesIndex) rawSections of
    (_, section) : _ -> sliceOf "section names" bytes (elfOffset section) (elfSize section)
    [] -> Left "The ELF object has no section names."
  let sections = [section {elfName = nameAt nameTable (fromIntegral name)} | (name, section) <- rawSections]
      -- The sections that the program uses at run time.
      kept = [(index, section) | (index, section) <- zip [0 :: Int ..] sections, elfFlags section .&. 2 /= 0, elfType section /= 0]
      positions = IntMap.fromList [(index, position) | (position, (index, _)) <- zip [0 ..] kept]
  symbols <- case [section | section <- sections, elfType section == 2] of
    [table] -> readElfSymbols bytes sections positions table
    [] -> pure []
    _ -> Left "The ELF object has more than one symbol table."
  let relocationSections = Map.fromListWith (<>) [(fromIntegral (elfInfo section), [section]) | section <- sections, elfType section == 4]
  loaded <- forM kept $ \(index, section) -> do
    contents <-
      if elfType section == 8
        then pure BS.empty
        else sliceOf "section contents" bytes (elfOffset section) (elfSize section)
    relocations <- concat <$> mapM (readElfRelocations architecture bytes) (Map.findWithDefault [] index relocationSections)
    pure
      LoadSection
        { loadSectionName = elfName section,
          loadSectionAccess = elfAccess section,
          loadSectionAlignment = max 1 (elfAlignment section),
          loadSectionSize = elfSize section,
          loadSectionBytes = contents,
          loadSectionRelocations = relocations
        }
  pure LoadObject {loadFormat = LoadElf, loadArchitecture = architecture, loadSections = loaded, loadSymbols = symbols}

elfAccess :: ElfSection -> SectionAccess
elfAccess section
  | elfFlags section .&. 4 /= 0 = AccessCode
  | elfFlags section .&. 1 /= 0 = AccessData
  | otherwise = AccessReadOnly

readElfSymbols :: ByteString -> [ElfSection] -> IntMap Int -> ElfSection -> Either Text [LoadSymbol]
readElfSymbols bytes sections positions table = do
  strings <- case drop (fromIntegral (elfLink table)) sections of
    section : _ -> sliceOf "symbol names" bytes (elfOffset section) (elfSize section)
    [] -> Left "The ELF symbol table has no names."
  forM [0 .. fromIntegral (elfSize table `div` 24) - 1] $ \index -> do
    let offset = fromIntegral (elfOffset table) + 24 * index
    name <- required "symbol table" (word32At bytes offset)
    info <- required "symbol table" (word8At bytes (offset + 4))
    sectionIndex <- required "symbol table" (word16At bytes (offset + 6))
    value <- required "symbol table" (word64At bytes (offset + 8))
    let binding = info `shiftR` 4
    place <-
      if sectionIndex == 0
        then pure Nothing
        else
          if sectionIndex >= 0xff00
            then
              if sectionIndex == 0xfff1
                then Left "An absolute ELF symbol is not supported."
                else Left "A common ELF symbol is not supported."
            else pure ((\position -> (position, value)) <$> IntMap.lookup (fromIntegral sectionIndex) positions)
    pure
      LoadSymbol
        { loadSymbolName = nameAt strings (fromIntegral name),
          loadSymbolPlace = place,
          loadSymbolGlobal = binding == 1 || binding == 2,
          loadSymbolWeak = binding == 2
        }

readElfRelocations :: LoadArchitecture -> ByteString -> ElfSection -> Either Text [LoadRelocation]
readElfRelocations architecture bytes section =
  fmap catMaybes . forM [0 .. fromIntegral (elfSize section `div` 24) - 1] $ \index -> do
    let offset = fromIntegral (elfOffset section) + 24 * index
    place <- required "relocations" (word64At bytes offset)
    info <- required "relocations" (word64At bytes (offset + 8))
    addend <- required "relocations" (word64At bytes (offset + 16))
    let symbol = fromIntegral (info `shiftR` 32)
        relocation kind = pure (Just (LoadRelocation place kind symbol (fromIntegral addend)))
    case (architecture, info .&. 0xffffffff) of
      (_, 0) -> pure Nothing
      (LoadAmd64, 1) -> relocation RelocationAbsolute64
      (LoadAmd64, 2) -> relocation RelocationAmd64Pc32
      (LoadAmd64, 4) -> relocation RelocationAmd64Plt32
      (LoadAmd64, 9) -> relocation RelocationAmd64GotPc32
      (LoadAmd64, 41) -> relocation RelocationAmd64GotPc32
      (LoadAmd64, 42) -> relocation RelocationAmd64GotPc32
      (LoadArm64, 257) -> relocation RelocationAbsolute64
      (LoadArm64, 261) -> relocation RelocationArm64Offset32
      (LoadArm64, 275) -> relocation RelocationArm64Page21
      (LoadArm64, 277) -> relocation RelocationArm64PageOffset12
      (LoadArm64, 282) -> relocation RelocationArm64Branch26
      (LoadArm64, 283) -> relocation RelocationArm64Branch26
      (LoadArm64, 311) -> relocation RelocationArm64GotPage21
      (LoadArm64, 312) -> relocation RelocationArm64GotPageOffset12
      (_, kind) -> Left ("The ELF relocation type " <> T.pack (show kind) <> " is not supported.")
