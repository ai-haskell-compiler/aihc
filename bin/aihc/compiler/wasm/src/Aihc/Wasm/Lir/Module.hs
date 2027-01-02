{-# LANGUAGE OverloadedStrings #-}

-- | The header, the data, and the globals of a module.
module Aihc.Wasm.Lir.Module
  ( moduleContext,
    initialModuleState,
    hidesExports,
    header,
    renderData,
    renderBytes,
    renderGlobal,
  )
where

import Aihc.Lir.Resolve (unresolvedConstant)
import Aihc.Lir.Syntax
import Aihc.Wasm.Lir.Monad (CodeModel (..), Ctx (..), ModuleState (..), floatMulAddSymbol, linkedName, stackPointer, symbolText, trapSymbol)
import Aihc.Wasm.Lir.Type (log2, renderInteger, renderSignature, typeBytes, wasmType)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word8)
import GHC.Float (castDoubleToWord64, castFloatToWord32, double2Float)

moduleContext :: CodeModel -> [Item] -> Ctx
moduleContext model items =
  Ctx
    { ctxCodeModel = model,
      ctxSymbols = Map.fromList (mapMaybe symbolName items),
      ctxSignatures =
        Map.fromList
          ( [(functionName function, functionSignature function) | ItemFunction function <- items]
              <> [(externFunctionName external, externFunctionSignature external) | ItemExternFunction external <- items]
          ),
      ctxGlobals = Map.fromList [(globalName global, globalType global) | ItemGlobal global <- items]
    }
  where
    symbolName item =
      case item of
        ItemFunction function -> Just (functionName function, linkedName (functionLinkage function) (functionName function))
        ItemExternFunction external -> Just (externFunctionName external, unSymbol (externFunctionName external))
        ItemGlobal global -> Just (globalName global, linkedName Internal (globalName global))
        ItemData dataItem -> Just (dataName dataItem, linkedName (dataLinkage dataItem) (dataName dataItem))
        ItemExternData symbol -> Just (symbol, unSymbol symbol)
        ItemConstant _ -> Nothing
        ItemInfoSources _ -> Nothing
        ItemInclude _ -> Nothing

initialModuleState :: CodeModel -> ModuleState
initialModuleState model = ModuleState {moduleTraps = Map.empty, moduleUsesStack = False, moduleCodeModel = model}

-- | Whether the assembly hides an exported symbol from the modules that a
-- host loads. A static module hides it, because the executable is complete.
hidesExports :: Ctx -> Bool
hidesExports ctx = ctxCodeModel ctx == Static

-- Module header

header :: Ctx -> [Item] -> Bool -> Bool -> [Text]
header ctx items usesStack mulAdd =
  [ "# Lir module compiled by Aihc.Wasm.Lir.",
    "\t.text",
    "\t.functype\t" <> trapSymbol <> " (i32, i64) -> ()"
  ]
    <> concat [["\t.functype\t" <> floatMulAddSymbol F32 <> " (f32, f32, f32) -> (f32)", "\t.functype\t" <> floatMulAddSymbol F64 <> " (f64, f64, f64) -> (f64)"] | mulAdd]
    <> ["\t.functype\t" <> symbolText ctx (externFunctionName external) <> " " <> renderSignature (externFunctionSignature external) | ItemExternFunction external <- items]
    <> ["\t.functype\t" <> symbolText ctx (functionName function) <> " " <> renderSignature (functionSignature function) | ItemFunction function <- items]
    <> ["\t.globaltype\t" <> stackPointer <> ", i32" | usesStack]
    <> ["\t.globaltype\t" <> symbolText ctx (globalName global) <> ", " <> wasmType (globalType global) | ItemGlobal global <- items]
    <> ["\t.tabletype\t__indirect_function_table, funcref", ""]

-- Data

renderData :: Ctx -> DataItem -> [Text]
renderData ctx dataItem =
  [ "\t.type\t" <> name <> ",@object",
    "\t.section\t" <> (if dataMutable dataItem then ".data." else ".rodata.") <> name <> ",\"\",@"
  ]
    <> ["\t.hidden\t" <> name | dataLinkage dataItem == Export, hidesExports ctx]
    <> ["\t.globl\t" <> name | dataLinkage dataItem == Export]
    <> ["\t.p2align\t" <> T.show (log2 (dataAlignment dataItem)) <> ", 0x0" | dataAlignment dataItem > 1]
    <> [name <> ":"]
    <> concatMap (fst . field) (dataFields dataItem)
    <> ["\t.size\t" <> name <> ", " <> T.show (sum (map (snd . field) (dataFields dataItem))), ""]
  where
    name = symbolText ctx (dataName dataItem)
    field :: DataField -> ([Text], Int)
    field dataField =
      case dataField of
        DataIntConstant _ constant -> unresolvedConstant constant
        DataInt ty value -> (["\t.int" <> T.show (8 * typeBytes ty) <> "\t" <> renderInteger (typeBytes ty) value], typeBytes ty)
        DataFloat F32 value -> (["\t.int32\t" <> T.show (castFloatToWord32 (double2Float value))], 4)
        DataFloat _ value -> (["\t.int64\t" <> T.show (castDoubleToWord64 value)], 8)
        DataSymbol target 0 -> (["\t.int32\t" <> symbolText ctx target], 4)
        DataSymbol target addend -> (["\t.int32\t" <> symbolText ctx target <> (if addend < 0 then "-" <> T.show (negate addend) else "+" <> T.show addend)], 4)
        DataNull -> (["\t.int32\t0"], 4)
        DataWordConstant constant -> unresolvedConstant constant
        DataWord value -> (["\t.int32\t" <> renderInteger 4 value], 4)
        DataCode Nothing -> (["\t.int32\t0"], 4)
        DataCode (Just target) -> (["\t.int32\t" <> symbolText ctx target], 4)
        DataBytes bytes -> (["\t.ascii\t\"" <> escapeBytes bytes <> "\"" | not (BS.null bytes)], BS.length bytes)
        DataZero count -> (["\t.skip\t" <> T.show count | count > 0], fromInteger count)

-- | A read-only byte object with a local symbol.
renderBytes :: Text -> BS.ByteString -> [Text]
renderBytes name bytes =
  [ "\t.type\t" <> name <> ",@object",
    "\t.section\t.rodata." <> name <> ",\"\",@",
    name <> ":",
    "\t.ascii\t\"" <> escapeBytes bytes <> "\"",
    "\t.size\t" <> name <> ", " <> T.show (BS.length bytes),
    ""
  ]

renderGlobal :: Ctx -> Global -> [Text]
renderGlobal ctx global =
  [ "\t.globaltype\t" <> name <> ", " <> wasmType (globalType global),
    name <> ":",
    ""
  ]
  where
    name = symbolText ctx (globalName global)

escapeBytes :: BS.ByteString -> Text
escapeBytes = T.concat . map escapeByte . BS.unpack
  where
    escapeByte :: Word8 -> Text
    escapeByte byte
      | byte >= 0x20 && byte < 0x7f && byte /= 0x22 && byte /= 0x5c = T.singleton (toEnum (fromIntegral byte))
      | otherwise = "\\" <> T.pack (octal byte)
    octal byte = [digit (byte `div` 64), digit ((byte `div` 8) `mod` 8), digit (byte `mod` 8)]
    digit value = toEnum (fromIntegral value + 48)
