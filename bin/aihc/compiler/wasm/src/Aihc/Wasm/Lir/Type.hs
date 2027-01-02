{-# LANGUAGE OverloadedStrings #-}

-- | The value types of WebAssembly, and the sizes of the LIR types.
module Aihc.Wasm.Lir.Type
  ( wasmType,
    is64,
    prefix,
    renderSignature,
    log2,
    wordBytes,
    typeBytes,
    renderInteger,
  )
where

import Aihc.Lir.Syntax
import Data.Text (Text)
import Data.Text qualified as T

-- Types

wasmType :: Type -> Text
wasmType ty =
  case ty of
    I64 -> "i64"
    F32 -> "f32"
    F64 -> "f64"
    _ -> "i32"

-- | Whether a value type is @i32@ or @i64@.
is64 :: Type -> Bool
is64 ty = ty == I64

-- | The instruction prefix of the integer type.
prefix :: Type -> Text
prefix ty = if is64 ty then "i64" else "i32"

renderSignature :: Signature -> Text
renderSignature signature =
  "(" <> T.intercalate ", " (map wasmType (signatureParameters signature)) <> ") -> (" <> T.intercalate ", " (map wasmType (signatureResults signature)) <> ")"

log2 :: Integer -> Int
log2 value = length (takeWhile (< value) (iterate (* 2) 1))

-- | wasm32 has four-byte words, so a word-scaled address offset counts
-- four bytes.
wordBytes :: Integer
wordBytes = 4

typeBytes :: Type -> Int
typeBytes ty = max 1 (typeBits ty `div` 8)

-- | An integer in the signed range of its width, as the assembler expects.
renderInteger :: Int -> Integer -> Text
renderInteger bytes value =
  let bits = 8 * bytes
      wrapped = value `mod` (2 ^ bits)
   in T.show (if wrapped >= 2 ^ (bits - 1) then wrapped - 2 ^ bits else wrapped)
