-- | The data, the globals, and the information sources of a program.
module Aihc.Native.Lir.Data
  ( compileData,
    compileInfoSources,
    compileGlobal,
    log2,
    wordBytes,
    typeBytes,
  )
where

import Aihc.Lir.Resolve (unresolvedConstant)
import Aihc.Lir.Syntax
import Aihc.Native.Lir.Backend (NativeBackend (..))
import Aihc.Native.Object (Name (..), SectionRole (..))
import Data.ByteString qualified as BS
import GHC.Float (castDoubleToWord64, castFloatToWord32, double2Float)

-- Data

compileData :: NativeBackend statement register error -> DataItem -> [statement]
compileData backend dataItem =
  [ nbSection backend role,
    nbAlign backend (log2 (dataAlignment dataItem))
  ]
    <> [nbGlobal backend symbol | dataLinkage dataItem == Export]
    <> [if dataTag dataItem == 0 then nbLabel backend (SymbolName symbol) else nbLabelAfter backend (fromInteger (dataTag dataItem)) (SymbolName symbol)]
    <> concatMap field (dataFields dataItem)
  where
    symbol = nbSymbol backend (dataName dataItem)
    -- Constant data with an absolute address goes in the relocated
    -- read-only section. Other constant data stays read-only.
    role
      | dataMutable dataItem = DataSection
      | any holdsAddress (dataFields dataItem) = RelocatedReadOnlySection
      | otherwise = ReadOnlySection
    holdsAddress dataField =
      case dataField of
        DataSymbol {} -> True
        DataCode (Just _) -> True
        _ -> False
    field dataField =
      case dataField of
        DataIntConstant _ constant -> unresolvedConstant constant
        DataInt ty value -> [nbWord backend (typeBytes ty) (fromInteger value)]
        DataFloat F32 value -> [nbWord backend 4 (fromIntegral (castFloatToWord32 (double2Float value)))]
        DataFloat _ value -> [nbWord backend 8 (castDoubleToWord64 value)]
        DataSymbol target 0 -> [nbQuadSymbol backend (nbSymbol backend target)]
        DataSymbol target addend -> [nbQuadSymbolAddend backend (nbSymbol backend target) (fromInteger addend)]
        DataNull -> [nbQuad backend 0]
        DataWordConstant constant -> unresolvedConstant constant
        DataWord value -> [nbWord backend 8 (fromInteger value)]
        DataCode Nothing -> [nbQuad backend 0]
        DataCode (Just target) -> [nbQuadSymbol backend (nbSymbol backend target)]
        DataBytes bytes -> [nbBytes backend bytes]
        DataZero count -> zeroBytes count
    zeroBytes count
      | count <= 0 = []
      | otherwise = nbBytes backend (BS.replicate (fromInteger (min 65536 count)) 0) : zeroBytes (count - 65536)

-- | The address of the table of info table sources of a unit, as one word
-- of the registry section. The word has no label: only the runtime reads
-- it, through the start and the end of the section.
compileInfoSources :: NativeBackend statement register error -> Symbol -> [statement]
compileInfoSources backend symbol =
  [ nbSection backend InfoSourcesSection,
    nbAlign backend 3,
    nbQuadSymbol backend (nbSymbol backend symbol)
  ]

-- | A global is one word in the data section of its module.
compileGlobal :: NativeBackend statement register error -> Global -> [statement]
compileGlobal backend global =
  [ nbSection backend DataSection,
    nbAlign backend 3,
    nbLabel backend (SymbolName (nbSymbol backend (globalName global))),
    nbQuad backend 0
  ]

log2 :: Integer -> Int
log2 value = length (takeWhile (< value) (iterate (* 2) 1))

-- | The native targets are 64-bit, so a word-scaled address offset counts
-- eight bytes.
wordBytes :: Integer
wordBytes = 8

typeBytes :: Type -> Int
typeBytes ty = max 1 (typeBits ty `div` 8)
