{-# LANGUAGE OverloadedStrings #-}

-- | The operations that the x86-64 baseline has no short code for, as other
-- Lir operations.
--
-- The portable AMD64 target rewrites each function before register
-- allocation. A bit deposit, a bit extract, and a fused multiply-add become
-- C calls, so the allocator knows which registers they change. A population
-- count becomes arithmetic. Instruction selection has the portable forms of
-- the other operations, because they need no more registers. See
-- 'Aihc.Native.Amd64Level'.
module Aihc.Amd64.Portable
  ( portableFunction,
    portableHelpers,
  )
where

import Aihc.Lir.Syntax
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

-- | The C functions that 'portableFunction' calls. The runtime defines the
-- bit operations, and libm defines the others.
portableHelpers :: Map Symbol Signature
portableHelpers =
  Map.fromList
    [ (depositSymbol, Signature [I64, I64] [I64] CConvention),
      (extractSymbol, Signature [I64, I64] [I64] CConvention),
      (mulAddSymbol F64, Signature [F64, F64, F64] [F64] CConvention),
      (mulAddSymbol F32, Signature [F32, F32, F32] [F32] CConvention)
    ]

depositSymbol, extractSymbol :: Symbol
depositSymbol = Symbol "aihc_bit_deposit"
extractSymbol = Symbol "aihc_bit_extract"

mulAddSymbol :: Type -> Symbol
mulAddSymbol ty = Symbol (if ty == F32 then "fmaf" else "fma")

-- | Replace the operations of one function.
portableFunction :: Function -> Function
portableFunction function = function {functionBlocks = map block (functionBlocks function)}
  where
    block input = input {blockInstructions = concatMap portableInstruction (blockInstructions input)}

portableInstruction :: Instruction -> [Instruction]
portableInstruction instruction@(Instruction results operation) =
  case (results, operation) of
    ([result], Binary Pdep ty source mask) -> bitCall depositSymbol result ty source mask
    ([result], Binary Pext ty source mask) -> bitCall extractSymbol result ty source mask
    ([result], Unary Popcount ty value) -> populationCount result ty value
    (_, FloatMulAdd ty left right addend) -> [Instruction results (Call (mulAddSymbol ty) [left, right, addend])]
    _ -> [instruction]

-- | A narrow mask has no set bit above its width, so the 64-bit function
-- gives the result of each narrower width.
bitCall :: Symbol -> Var -> Type -> Operand -> Operand -> [Instruction]
bitCall symbol result ty source mask =
  widened result "source" ty source $ \wideSource ->
    widened result "mask" ty mask $ \wideMask ->
      narrowed result ty (Call symbol [wideSource, wideMask])

-- | The count adds the bits in groups of two, four, and eight. The
-- multiplication adds the bytes in the highest byte.
populationCount :: Var -> Type -> Operand -> [Instruction]
populationCount result ty value =
  widened result "value" ty value $ \wide ->
    [ step "half" (Binary ShrU I64 wide (literal 1)),
      step "odd" (Binary And I64 (local "half") (literal 0x5555555555555555)),
      step "pairs" (Binary Sub I64 wide (local "odd")),
      step "low_pairs" (Binary And I64 (local "pairs") (literal 0x3333333333333333)),
      step "shifted_pairs" (Binary ShrU I64 (local "pairs") (literal 2)),
      step "high_pairs" (Binary And I64 (local "shifted_pairs") (literal 0x3333333333333333)),
      step "nibbles" (Binary Add I64 (local "low_pairs") (local "high_pairs")),
      step "high_nibbles" (Binary ShrU I64 (local "nibbles") (literal 4)),
      step "nibble_sums" (Binary Add I64 (local "nibbles") (local "high_nibbles")),
      step "bytes" (Binary And I64 (local "nibble_sums") (literal 0x0f0f0f0f0f0f0f0f)),
      step "total" (Binary Mul I64 (local "bytes") (literal 0x0101010101010101))
    ]
      <> narrowed result ty (Binary ShrU I64 (local "total") (literal 56))
  where
    step name = Instruction [temporary result name]
    local = OperandVar . temporary result
    literal = OperandLiteral . LitInt

widened :: Var -> Text -> Type -> Operand -> (Operand -> [Instruction]) -> [Instruction]
widened result name ty operand next
  | typeBits ty == 64 = next operand
  | otherwise = Instruction [variable] (Convert ZExt ty operand I64) : next (OperandVar variable)
  where
    variable = temporary result name

narrowed :: Var -> Type -> Operation -> [Instruction]
narrowed result ty operation
  | typeBits ty == 64 = [Instruction [result] operation]
  | otherwise = [Instruction [variable] operation, Instruction [result] (Convert Trunc I64 (OperandVar variable) ty)]
  where
    variable = temporary result "wide"

-- | A variable that one replacement defines. A function defines its result
-- one time, and no other pass makes a name of this form, so the name is
-- unique.
temporary :: Var -> Text -> Var
temporary (Var result) name = Var (result <> "$" <> name)
