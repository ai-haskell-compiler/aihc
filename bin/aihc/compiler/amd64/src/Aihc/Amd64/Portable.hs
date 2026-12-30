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
  )
where

import Aihc.Lir.Syntax
import Data.Text (Text)
import Data.Text qualified as T

-- | Call a C function. The runtime defines the bit operations, and libm
-- defines the others. The call goes through the address of the function and
-- has its own signature. A foreign import can declare @fma@ with a different
-- type, and a direct call uses the signature of the declaration.
helperCall :: Text -> [Type] -> Type -> [Operand] -> Operation
helperCall name parameters result arguments =
  CallIndirect (OperandLiteral (LitSymbol (Symbol name))) arguments (Signature parameters [result] CConvention)

-- | Replace the operations of one function.
portableFunction :: Function -> Function
portableFunction function = function {functionBlocks = map block (functionBlocks function)}
  where
    block input = input {blockInstructions = concatMap (portableInstruction temporary) (blockInstructions input)}
    -- A variable that one replacement defines. No variable of the function
    -- has the separator in its name, so the name is unique.
    temporary (Var result) name = Var (result <> separator <> name)
    separator = until (\candidate -> not (any (T.isInfixOf candidate) names)) (<> "$") "$"
    names =
      [ name
      | (Var name) <-
          map fst (functionParameters function)
            <> concat [map fst (blockParameters input) <> concat [results | Instruction results _ <- blockInstructions input] | input <- functionBlocks function]
      ]

-- | The name of a variable of a replacement, from the result of the
-- replaced instruction and the purpose of the variable.
type Temporary = Var -> Text -> Var

portableInstruction :: Temporary -> Instruction -> [Instruction]
portableInstruction temporary instruction@(Instruction results operation) =
  case (results, operation) of
    ([result], Binary Pdep ty source mask) -> bitCall temporary "aihc_bit_deposit" result ty source mask
    ([result], Binary Pext ty source mask) -> bitCall temporary "aihc_bit_extract" result ty source mask
    ([result], Unary Popcount ty value) -> populationCount temporary result ty value
    (_, FloatMulAdd ty left right addend) -> [Instruction results (helperCall (if ty == F32 then "fmaf" else "fma") [ty, ty, ty] ty [left, right, addend])]
    _ -> [instruction]

-- | A narrow mask has no set bit above its width, so the 64-bit function
-- gives the result of each narrower width.
bitCall :: Temporary -> Text -> Var -> Type -> Operand -> Operand -> [Instruction]
bitCall temporary name result ty source mask =
  widened temporary result "source" ty source $ \wideSource ->
    widened temporary result "mask" ty mask $ \wideMask ->
      narrowed temporary result ty (helperCall name [I64, I64] I64 [wideSource, wideMask])

-- | The count adds the bits in groups of two, four, and eight. The
-- multiplication adds the bytes in the highest byte.
populationCount :: Temporary -> Var -> Type -> Operand -> [Instruction]
populationCount temporary result ty value =
  widened temporary result "value" ty value $ \wide ->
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
      <> narrowed temporary result ty (Binary ShrU I64 (local "total") (literal 56))
  where
    step name = Instruction [temporary result name]
    local = OperandVar . temporary result
    literal = OperandLiteral . LitInt

widened :: Temporary -> Var -> Text -> Type -> Operand -> (Operand -> [Instruction]) -> [Instruction]
widened temporary result name ty operand next
  | typeBits ty == 64 = next operand
  | otherwise = Instruction [variable] (Convert ZExt ty operand I64) : next (OperandVar variable)
  where
    variable = temporary result name

narrowed :: Temporary -> Var -> Type -> Operation -> [Instruction]
narrowed temporary result ty operation
  | typeBits ty == 64 = [Instruction [result] operation]
  | otherwise = [Instruction [variable] operation, Instruction [result] (Convert Trunc I64 (OperandVar variable) ty)]
  where
    variable = temporary result "wide"
