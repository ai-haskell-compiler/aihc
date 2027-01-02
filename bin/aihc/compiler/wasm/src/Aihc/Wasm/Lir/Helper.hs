{-# LANGUAGE OverloadedStrings #-}

-- | The helper functions that a module contains only when it uses them.
module Aihc.Wasm.Lir.Helper
  ( usesWideMultiply,
    usesFloatMulAdd,
    usesBitScatter,
    wideHelpers,
    bitScatterHelpers,
  )
where

import Aihc.Lir.Syntax

-- | Whether a function uses the wide 64-bit multiplication helpers.
usesWideMultiply :: Function -> Bool
usesWideMultiply function =
  or
    [ True
    | block <- functionBlocks function,
      Instruction _ (Wide op I64 _ _) <- blockInstructions block,
      op `elem` [MulWideU, MulWideS]
    ]

-- | Whether a function uses a fused multiply-add, which calls the runtime.
usesFloatMulAdd :: Function -> Bool
usesFloatMulAdd function =
  or
    [ True
    | block <- functionBlocks function,
      Instruction _ FloatMulAdd {} <- blockInstructions block
    ]

-- | Whether a function uses the bit deposit or extract helpers.
usesBitScatter :: Function -> Bool
usesBitScatter function =
  or
    [ True
    | block <- functionBlocks function,
      Instruction _ (Binary op _ _ _) <- blockInstructions block,
      op `elem` [Pdep, Pext]
    ]

-- Wide multiplication helpers

-- | The full 64-bit multiplication in 32-bit limbs, as Lir. The signed form
-- corrects the unsigned high half by the operands that are negative.
wideHelpers :: [Function]
wideHelpers = [unsignedHelper, signedHelper]
  where
    a = Var "a"
    b = Var "b"
    var = OperandVar . Var
    int = OperandLiteral . LitInt
    op name = Instruction [Var name]
    limbs =
      [ op "al" (Binary And I64 (var "a") (int 0xffffffff)),
        op "ah" (Binary ShrU I64 (var "a") (int 32)),
        op "bl" (Binary And I64 (var "b") (int 0xffffffff)),
        op "bh" (Binary ShrU I64 (var "b") (int 32)),
        op "p00" (Binary Mul I64 (var "al") (var "bl")),
        op "p01" (Binary Mul I64 (var "al") (var "bh")),
        op "p10" (Binary Mul I64 (var "ah") (var "bl")),
        op "p11" (Binary Mul I64 (var "ah") (var "bh")),
        op "p00h" (Binary ShrU I64 (var "p00") (int 32)),
        op "p01l" (Binary And I64 (var "p01") (int 0xffffffff)),
        op "p10l" (Binary And I64 (var "p10") (int 0xffffffff)),
        op "t0" (Binary Add I64 (var "p00h") (var "p01l")),
        op "t" (Binary Add I64 (var "t0") (var "p10l")),
        op "p00l" (Binary And I64 (var "p00") (int 0xffffffff)),
        op "tl" (Binary Shl I64 (var "t") (int 32)),
        op "low" (Binary Or I64 (var "p00l") (var "tl")),
        op "p01h" (Binary ShrU I64 (var "p01") (int 32)),
        op "p10h" (Binary ShrU I64 (var "p10") (int 32)),
        op "th" (Binary ShrU I64 (var "t") (int 32)),
        op "h0" (Binary Add I64 (var "p11") (var "p01h")),
        op "h1" (Binary Add I64 (var "h0") (var "p10h")),
        op "high" (Binary Add I64 (var "h1") (var "th"))
      ]
    helper name instructions =
      Function
        { functionName = Symbol name,
          functionLinkage = Internal,
          functionParameters = [(a, I64), (b, I64)],
          functionResults = [I64, I64],
          functionConvention = AihcConvention,
          functionInfo = Nothing,
          functionBlocks = [Block (Label "entry") [] instructions (Return [var "low", var "result_high"]) False]
        }
    unsignedHelper = helper "aihc_lir_wasm_mul_wide_u64" (limbs <> [op "result_high" (Binary Add I64 (var "high") (int 0))])
    signedHelper =
      helper
        "aihc_lir_wasm_mul_wide_s64"
        ( limbs
            <> [ op "a_sign" (Binary ShrS I64 (var "a") (int 63)),
                 op "b_sign" (Binary ShrS I64 (var "b") (int 63)),
                 op "a_correction" (Binary And I64 (var "a_sign") (var "b")),
                 op "b_correction" (Binary And I64 (var "b_sign") (var "a")),
                 op "high_a" (Binary Sub I64 (var "high") (var "a_correction")),
                 op "result_high" (Binary Sub I64 (var "high_a") (var "b_correction"))
               ]
        )

-- Bit deposit and extract helpers

-- | The parallel bit deposit and extract of 64-bit values, as Lir loops
-- over the set bits of the mask. The deposit walks the mask from its
-- lowest set bit and takes the source bits from the low end. The extract
-- walks the mask from its highest set bit, which a leading-zero count
-- finds, and shifts each source bit into the result from the low end.
bitScatterHelpers :: [Function]
bitScatterHelpers = [depositHelper, extractHelper]
  where
    var = OperandVar . Var
    int = OperandLiteral . LitInt
    op name = Instruction [Var name]
    loop = Label "loop"
    entry = Block (Label "entry") [] [] (Jump (Target loop [var "a", var "b", int 0])) False
    test =
      Block
        loop
        [(Var "source", I64), (Var "mask", I64), (Var "result", I64)]
        [op "done" (Compare Eq I64 (var "mask") (int 0))]
        (Branch (var "done") (Target (Label "exit") [var "result"]) (Target (Label "body") []))
        False
    exit = Block (Label "exit") [(Var "value", I64)] [] (Return [var "value"]) False
    helper name body =
      Function
        { functionName = Symbol name,
          functionLinkage = Internal,
          functionParameters = [(Var "a", I64), (Var "b", I64)],
          functionResults = [I64],
          functionConvention = AihcConvention,
          functionInfo = Nothing,
          functionBlocks = [entry, test, body, exit]
        }
    depositHelper =
      helper
        "aihc_lir_wasm_pdep64"
        ( Block
            (Label "body")
            []
            [ op "negated" (Binary Sub I64 (int 0) (var "mask")),
              op "lowest" (Binary And I64 (var "mask") (var "negated")),
              op "rest" (Binary Xor I64 (var "mask") (var "lowest")),
              op "bit" (Binary And I64 (var "source") (int 1)),
              op "keep" (Binary Sub I64 (int 0) (var "bit")),
              op "placed" (Binary And I64 (var "lowest") (var "keep")),
              op "next" (Binary Or I64 (var "result") (var "placed")),
              op "shifted" (Binary ShrU I64 (var "source") (int 1))
            ]
            (Jump (Target loop [var "shifted", var "rest", var "next"]))
            False
        )
    extractHelper =
      helper
        "aihc_lir_wasm_pext64"
        ( Block
            (Label "body")
            []
            [ op "leading" (Unary Clz I64 (var "mask")),
              op "aligned_mask" (Binary Shl I64 (var "mask") (var "leading")),
              op "aligned_source" (Binary Shl I64 (var "source") (var "leading")),
              op "grown" (Binary Shl I64 (var "result") (int 1)),
              op "top" (Binary ShrU I64 (var "aligned_source") (int 63)),
              op "next" (Binary Or I64 (var "grown") (var "top")),
              op "rest" (Binary Shl I64 (var "aligned_mask") (int 1)),
              op "shifted" (Binary Shl I64 (var "aligned_source") (int 1))
            ]
            (Jump (Target loop [var "shifted", var "rest", var "next"]))
            False
        )
