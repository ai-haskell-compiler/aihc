{-# LANGUAGE OverloadedStrings #-}

-- | The selection of instructions.
module Aihc.Wasm.Lir.Instruction
  ( leadingOperands,
    push,
    allocationAddress,
    guardCallee,
    compileInstruction,
  )
where

import Aihc.Lir.Convert (integerConversionBounds)
import Aihc.Lir.Syntax
import Aihc.Wasm.Lir.Monad
  ( Ctx (..),
    Fn (..),
    Frame (..),
    FunctionState (..),
    LocalOp (..),
    M,
    Slot (..),
    define,
    emit,
    emitLocal,
    floatMulAddSymbol,
    getVar,
    linkedName,
    setVar,
    symbolAddress,
    symbolText,
    trapIf,
    unsupported,
    withOperands,
  )
import Aihc.Wasm.Lir.Type (is64, prefix, renderInteger, renderSignature, wasmType, wordBytes)
import Control.Monad (forM_, unless, when)
import Control.Monad.Trans.State.Strict (get, modify', put)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Float (castDoubleToWord64, castFloatToWord32, double2Float)

-- | The operands that the code of an operation pushes first, in order and
-- with no other code between them.
leadingOperands :: Operation -> [Operand]
leadingOperands operation =
  case operation of
    Binary op ty left right
      | op `elem` [DivS, DivU, RemS, RemU] -> [right]
      | op == ShrS -> left : [right | not (extends ty)]
      | op `elem` [Pdep, Pext] -> left : [right | is64 ty]
      | op `elem` [RotL, RotR] && ty == I1 -> [left]
      | otherwise -> [left, right]
    QuotRemWide {} -> []
    Wide op ty left right
      | op `elem` [MulWideU, MulWideS] && not (is64 ty) -> [left]
      | otherwise -> [left, right]
    Unary _ _ value -> [value]
    Compare op ty left right
      | op `elem` [LtS, LeS, GtS, GeS] && not (isFloatType ty) && extends ty -> [left]
      | otherwise -> [left, right]
    FloatBinary _ _ left right -> [left, right]
    FloatUnary _ _ value -> [value]
    FloatMulAdd _ left right addend -> [left, right, addend]
    Convert op _ value _
      | op `elem` [FToIS, FToIU] -> [value, value]
      | otherwise -> [value]
    PtrToInt value -> [value]
    PtrFromInt value -> [value]
    Select _ condition left right -> [left, right, condition]
    Load _ address _ -> [addressBase address]
    Store _ value address _ -> storeOperands value address
    LoadAtomic _ _ address -> [addressBase address]
    StoreAtomic _ _ value address -> storeOperands value address
    LoadDependent _ address -> [addressBase address]
    LoadInvariant _ address _ -> [addressBase address]
    CompareSwap _ _ _ _ address -> [addressBase address]
    AtomicRmw _ _ _ _ address -> [addressBase address]
    Fence _ -> []
    PtrAdd base offset -> [base, offset]
    StackAlloc _ _ -> []
    GlobalGet _ -> []
    GlobalSet _ value -> [value]
    Call _ arguments -> arguments
    CallIndirect target _ _ -> [target]
  where
    storeOperands value address =
      addressBase address : [value | addressByteOffset wordBytes address >= 0]

-- | Whether 'signExtend' emits code for a type.
extends :: Type -> Bool
extends ty = ty `elem` [I1, I8, I16]

-- | Push an operand with the encoding of its type.
push :: Fn -> Type -> Operand -> M ()
push fn ty operand =
  case operand of
    OperandVar var -> do
      state <- get
      case functionSkip state of
        next : rest | next == var -> put state {functionSkip = rest, functionClean = False}
        _
          | Just instruction <- Map.lookup var (fnDeferred fn),
            not (Set.member var (functionConsumed state)) ->
              pushDeferred fn var instruction
          | otherwise -> getVar fn var
    OperandLiteral literal ->
      case literal of
        LitInt value
          | ty == F64 -> pushDouble (fromInteger value)
          | ty == F32 -> pushFloat (fromInteger value)
          | is64 ty -> emit ("i64.const\t" <> renderInteger 8 value)
          | otherwise -> emit ("i32.const\t" <> renderInteger 4 (canonicalInteger ty value))
        LitFloat value
          | ty == F32 -> pushFloat value
          | otherwise -> pushDouble value
        LitNull -> emit "i32.const\t0"
        LitSymbol symbol -> emit (symbolAddress (ctxCodeModel (fnCtx fn)) (symbolText (fnCtx fn) symbol))
  where
    pushDouble value = do
      emit ("i64.const\t" <> renderInteger 8 (toInteger (castDoubleToWord64 value)))
      emit "f64.reinterpret_i64"
    pushFloat value = do
      emit ("i32.const\t" <> renderInteger 4 (toInteger (castFloatToWord32 (double2Float value))))
      emit "f32.reinterpret_i32"

-- | Push the value of a deferred instruction: compute it here.
pushDeferred :: Fn -> Var -> Instruction -> M ()
pushDeferred fn var instruction@(Instruction _ operation) = do
  withOperands (leadingOperands operation) (compileInstruction fn instruction)
  state <- get
  case functionPending state of
    top : rest
      | top == var ->
          put state {functionPending = rest, functionConsumed = Set.insert var (functionConsumed state), functionClean = False}
    _ -> unsupported ("the deferred value " <> unVar var <> " is not on the stack")

-- | Push the low 32 bits of an @i64@ operand as an @i32@. The low bits of a
-- literal, of a load from little-endian memory, and of an addition, a
-- subtraction, a multiplication, or a bitwise operation do not need the
-- high bits. Thus such a deferred operand is computed in @i32@ when that
-- needs at most one @i32.wrap_i64@.
pushLow :: Fn -> Operand -> M ()
pushLow fn operand = do
  state <- get
  case operand of
    OperandLiteral (LitInt value) -> emit ("i32.const\t" <> renderInteger 4 value)
    OperandVar var
      | take 1 (functionSkip state) /= [var],
        not (Set.member var (functionConsumed state)),
        Just instruction <- Map.lookup var (fnDeferred fn),
        Just low <- lowInstruction instruction,
        either (const True) (\(_, left, right) -> lowCost fn left + lowCost fn right <= 1) low ->
          case low of
            Left narrowed -> pushDeferred fn var narrowed
            Right (op, left, right) -> do
              modify' $ \state' -> state' {functionConsumed = Set.insert var (functionConsumed state')}
              withOperands [left, right] $ do
                pushLow fn left
                pushLow fn right
              emit ("i32." <> lowOperation op)
              modify' $ \state' -> state' {functionClean = False}
    _ -> push fn I64 operand >> emit "i32.wrap_i64"

-- | The @i32@ form of an @i64@ instruction: a narrower load, or a binary
-- operation on the low bits of its operands.
lowInstruction :: Instruction -> Maybe (Either Instruction (BinaryOp, Operand, Operand))
lowInstruction (Instruction results operation) =
  case operation of
    Load I64 address alignment -> Just (Left (Instruction results (Load I32 address alignment)))
    LoadInvariant I64 address alignment -> Just (Left (Instruction results (LoadInvariant I32 address alignment)))
    LoadDependent I64 address -> Just (Left (Instruction results (LoadDependent I32 address)))
    Binary op I64 left right | op `elem` [Add, Sub, Mul, And, Or, Xor] -> Just (Right (op, left, right))
    _ -> Nothing

-- | The number of @i32.wrap_i64@ instructions that 'pushLow' emits.
lowCost :: Fn -> Operand -> Int
lowCost fn operand =
  case operand of
    OperandLiteral (LitInt _) -> 0
    OperandVar var
      | Just instruction <- Map.lookup var (fnDeferred fn),
        Just low <- lowInstruction instruction ->
          case low of
            Left _ -> 0
            Right (_, left, right) -> min 1 (lowCost fn left + lowCost fn right)
    -- An operand that 'pushLow' cannot narrow costs one wrap.
    _ -> 1

lowOperation :: BinaryOp -> Text
lowOperation op =
  case op of
    Add -> "add"
    Sub -> "sub"
    Mul -> "mul"
    And -> "and"
    Or -> "or"
    _ -> "xor"

canonicalInteger :: Type -> Integer -> Integer
canonicalInteger ty value = value `mod` (2 ^ min 64 (typeBits ty))

-- | Mask the value on the stack to the width of a narrow type.
narrow :: Type -> M ()
narrow ty =
  case ty of
    I1 -> emit "i32.const\t1" >> emit "i32.and"
    I8 -> emit "i32.const\t255" >> emit "i32.and"
    I16 -> emit "i32.const\t65535" >> emit "i32.and"
    _ -> pure ()

-- | Sign-extend the canonical value on the stack within its value type.
signExtend :: Type -> M ()
signExtend ty =
  case ty of
    I1 -> emit "i32.const\t31" >> emit "i32.shl" >> emit "i32.const\t31" >> emit "i32.shr_s"
    I8 -> emit "i32.extend8_s"
    I16 -> emit "i32.extend16_s"
    _ -> pure ()

-- | Push the address of a stack allocation in the frame.
allocationAddress :: Int -> M ()
allocationAddress offset = do
  emitLocal LocalGet SlotFrame
  when (offset /= 0) $ do
    emit ("i32.const\t" <> T.show offset)
    emit "i32.add"

-- | Trap when a callee is null.
guardCallee :: Fn -> Operand -> M ()
guardCallee fn target = do
  push fn Code target
  emit "i32.eqz"
  trapIf "indirect call to a non-function"

compileInstruction :: Fn -> Instruction -> M ()
compileInstruction fn (Instruction results operation) =
  case operation of
    Binary op ty left right -> do
      let p = prefix ty
      case op of
        Add -> operands ty left right >> emit (p <> ".add") >> narrow ty >> single
        Sub -> operands ty left right >> emit (p <> ".sub") >> narrow ty >> single
        Mul -> operands ty left right >> emit (p <> ".mul") >> narrow ty >> single
        And -> operands ty left right >> emit (p <> ".and") >> single
        Or -> operands ty left right >> emit (p <> ".or") >> single
        Xor -> operands ty left right >> emit (p <> ".xor") >> single
        Shl -> push fn ty left >> shiftCount ty right >> emit (p <> ".shl") >> narrow ty >> single
        ShrU -> push fn ty left >> shiftCount ty right >> emit (p <> ".shr_u") >> single
        RotL -> rotateBits True ty left right >> single
        RotR -> rotateBits False ty left right >> single
        ShrS -> push fn ty left >> signExtend ty >> shiftCount ty right >> emit (p <> ".shr_s") >> narrow ty >> single
        DivS -> do
          zeroCheck ty right
          overflowCheck ty left right
          signedOperands ty left right
          emit (p <> ".div_s") >> narrow ty >> single
        DivU -> zeroCheck ty right >> operands ty left right >> emit (p <> ".div_u") >> single
        RemS -> do
          zeroCheck ty right
          signedOperands ty left right
          emit (p <> ".rem_s") >> narrow ty >> single
        RemU -> zeroCheck ty right >> operands ty left right >> emit (p <> ".rem_u") >> single
        -- WebAssembly has no bit deposit or extract. Both call a helper on
        -- 64-bit operands; a narrow mask keeps the result in the width.
        Pdep -> bitScatterCall "aihc_lir_wasm_pdep64"
        Pext -> bitScatterCall "aihc_lir_wasm_pext64"
      where
        bitScatterCall helper = do
          push fn ty left
          unless (is64 ty) (emit "i64.extend_i32_u")
          push fn ty right
          unless (is64 ty) (emit "i64.extend_i32_u")
          emit ("call\t" <> linkedName Internal (Symbol helper))
          unless (is64 ty) (emit "i32.wrap_i64")
          single
    QuotRemWide {} -> unsupported "wide division reached instruction selection"
    Wide op ty left right ->
      case results of
        [first, second] ->
          case op of
            MulWideU
              | is64 ty -> wideCall "aihc_lir_wasm_mul_wide_u64" first second
              | otherwise -> narrowWide "extend_i32_u" "shr_u" first second
            MulWideS
              | is64 ty -> wideCall "aihc_lir_wasm_mul_wide_s64" first second
              | otherwise -> narrowWide "extend_i32_s" "shr_s" first second
            AddCarry -> do
              operands ty left right
              emit (prefix ty <> ".add")
              narrow ty
              setVar fn first
              -- The sum is below the left operand exactly when it wrapped.
              getVar fn first
              push fn ty left
              emit (prefix ty <> ".lt_u")
              setVar fn second
            SubBorrow -> do
              push fn ty left
              push fn ty right
              emit (prefix ty <> ".lt_u")
              setVar fn second
              operands ty left right
              emit (prefix ty <> ".sub")
              narrow ty
              setVar fn first
          where
            wideCall helper first' second' = do
              operands ty left right
              emit ("call\t" <> linkedName Internal (Symbol helper))
              setVar fn second'
              setVar fn first'
            -- A narrow product fits an i64.
            narrowWide extend shift first' second' = do
              let bits = typeBits ty
                  scratch = SlotScratch "i64"
              push fn ty left >> signOrZero extend
              emit ("i64." <> extend)
              push fn ty right >> signOrZero extend
              emit ("i64." <> extend)
              emit "i64.mul"
              emitLocal LocalTee scratch
              emit "i32.wrap_i64"
              narrow ty
              setVar fn first'
              emitLocal LocalGet scratch
              emit ("i64.const\t" <> T.show bits)
              emit ("i64." <> shift)
              emit "i32.wrap_i64"
              narrow ty
              setVar fn second'
            signOrZero extend = when (extend == "extend_i32_s") (signExtend ty)
        _ -> unsupported "wide operation result count"
    -- WebAssembly counts the bits of the whole container. A narrow type
    -- lives zero-extended in an i32, so a leading-zero count subtracts the
    -- bits above the type, and a trailing-zero count sets the first bit above
    -- it so that a zero operand counts the width of the type instead of 32.
    Unary op ty value -> do
      let bits = typeBits ty
          narrowContainer = bits < 32
      push fn ty value
      case op of
        Clz -> do
          emit (prefix ty <> ".clz")
          when narrowContainer $ do
            emit ("i32.const\t" <> T.show (32 - bits))
            emit "i32.sub"
        Ctz -> do
          when narrowContainer $ do
            emit ("i32.const\t" <> T.show ((2 :: Integer) ^ bits))
            emit "i32.or"
          emit (prefix ty <> ".ctz")
        Popcount -> emit (prefix ty <> ".popcnt")
      single
    Compare op ty left right -> do
      let p = if isFloatType ty then wasmType ty else prefix ty
      if op `elem` [LtS, LeS, GtS, GeS] && not (isFloatType ty)
        then signedOperands ty left right
        else operands ty left right
      emit (p <> "." <> comparison op ty)
      single
    FloatBinary op ty left right -> do
      operands ty left right
      emit (wasmType ty <> "." <> floatBinary op)
      single
    FloatUnary op ty value -> do
      push fn ty value
      emit (wasmType ty <> "." <> floatUnary op)
      single
    -- WebAssembly has no fused multiply-add, thus the runtime does it.
    FloatMulAdd ty left right addend -> do
      operands ty left right
      push fn ty addend
      emit ("call\t" <> floatMulAddSymbol ty)
      single
    Convert op from value to ->
      case op of
        SExt -> do
          push fn from value
          signExtend from
          when (is64 to) (emit "i64.extend_i32_s")
          narrow to
          single
        ZExt
          | is64 to,
            OperandLiteral (LitInt literal) <- value -> do
              push fn to (OperandLiteral (LitInt (canonicalInteger from literal)))
              single
          | otherwise -> do
              push fn from value
              when (is64 to) (emit "i64.extend_i32_u")
              single
        Trunc -> do
          if is64 from then pushLow fn value else push fn from value
          narrow to
          single
        IToFS -> do
          push fn from value
          signExtend from
          emit (wasmType to <> ".convert_" <> prefix from <> "_s")
          single
        IToFU -> do
          push fn from value
          emit (wasmType to <> ".convert_" <> prefix from <> "_u")
          single
        FToIS -> floatToInteger True from value to
        FToIU -> floatToInteger False from value to
        FpExt -> push fn from value >> emit "f64.promote_f32" >> single
        FpTrunc -> push fn from value >> emit "f32.demote_f64" >> single
        Bitcast -> do
          push fn from value
          emit (wasmType to <> ".reinterpret_" <> wasmType from)
          single
    PtrToInt value -> push fn Ptr value >> emit "i64.extend_i32_u" >> single
    PtrFromInt value -> pushLow fn value >> single
    Select ty condition left right -> do
      push fn ty left
      push fn ty right
      push fn I1 condition
      emit (wasmType ty <> ".select")
      single
    Load ty address _ -> do
      offset <- effectiveAddress address
      emit (loadInstruction ty <> "\t" <> T.show offset)
      when (ty == I1) (narrow I1)
      single
    Store ty value address _ -> do
      offset <- effectiveAddress address
      push fn ty value
      emit (storeInstruction ty <> "\t" <> T.show offset)
    -- A module without shared memory runs one thread, so each atomic
    -- operation is a plain access.
    LoadAtomic _ ty address -> plainLoad ty address
    LoadDependent ty address -> plainLoad ty address
    LoadInvariant ty address _ -> plainLoad ty address
    StoreAtomic _ ty value address -> do
      offset <- effectiveAddress address
      push fn ty value
      emit (storeInstruction ty <> "\t" <> T.show offset)
    CompareSwap _ ty expected replacement address ->
      case results of
        [old] -> do
          plainLoad ty address
          offset <- effectiveAddress address
          push fn ty replacement
          push fn ty (OperandVar old)
          push fn ty (OperandVar old)
          push fn ty expected
          emit (prefix ty <> ".eq")
          emit (wasmType ty <> ".select")
          emit (storeInstruction ty <> "\t" <> T.show offset)
        _ -> unsupported "cas result count"
    AtomicRmw op _ ty value address ->
      case results of
        [old] -> do
          plainLoad ty address
          offset <- effectiveAddress address
          case op of
            AtomicXchg -> push fn ty value
            AtomicAdd -> do
              push fn ty (OperandVar old)
              push fn ty value
              emit (prefix ty <> ".add")
              narrow ty
            AtomicOr -> do
              push fn ty (OperandVar old)
              push fn ty value
              emit (prefix ty <> ".or")
          emit (storeInstruction ty <> "\t" <> T.show offset)
        _ -> unsupported "atomic operation result count"
    Fence _ -> pure ()
    PtrAdd base offset -> do
      push fn Ptr base
      pushLow fn offset
      emit "i32.add"
      single
    StackAlloc _ _ ->
      case (results, fnFrame fn) of
        -- Each block frame computes the address when it starts.
        (_, Just Frame {frameBlocks = Just _}) -> pure ()
        ([var], Just _) | Just offset <- Map.lookup var (fnAllocs fn) -> do
          allocationAddress offset
          single
        _ -> unsupported "stack.alloc without a placed result"
    GlobalGet symbol -> emit ("global.get\t" <> symbolText (fnCtx fn) symbol) >> single
    GlobalSet symbol value -> do
      push fn (Map.findWithDefault I64 symbol (ctxGlobals (fnCtx fn))) value
      emit ("global.set\t" <> symbolText (fnCtx fn) symbol)
    Call symbol arguments -> do
      let original = Map.findWithDefault (Signature [] [] AihcConvention) symbol (ctxSignatures (fnCtx fn))
      forM_ (zip (signatureParameters original) arguments) (uncurry (push fn))
      emit ("call\t" <> symbolText (fnCtx fn) symbol)
      storeResults
    CallIndirect target arguments signature -> do
      guardCallee fn target
      forM_ (zip (signatureParameters signature) arguments) (uncurry (push fn))
      push fn Code target
      emit ("call_indirect\t__indirect_function_table, " <> renderSignature signature)
      storeResults
  where
    single =
      case results of
        [var] -> define fn var
        _ -> unsupported "instruction result count"
    storeResults =
      case results of
        [var] -> define fn var
        _ -> forM_ (reverse results) (setVar fn)
    operands ty left right = push fn ty left >> push fn ty right
    signedOperands ty left right = do
      push fn ty left
      signExtend ty
      push fn ty right
      signExtend ty

    rotateBits leftward ty value count
      | typeBits ty >= 32 = operands ty value count >> emit (prefix ty <> if leftward then ".rotl" else ".rotr")
      | ty == I1 = push fn ty value
      | otherwise = do
          push fn ty value
          shiftCount ty count
          emit (if leftward then "i32.shl" else "i32.shr_u")
          push fn ty value
          emit ("i32.const\t" <> T.show (typeBits ty))
          shiftCount ty count
          emit "i32.sub"
          emit (if leftward then "i32.shr_u" else "i32.shl")
          emit "i32.or"
          narrow ty

    shiftCount ty count = do
      push fn ty count
      unless (typeBits ty `elem` [32, 64]) $ do
        emit ("i32.const\t" <> T.show (typeBits ty - 1))
        emit "i32.and"

    zeroCheck ty divisor = do
      push fn ty divisor
      emit (prefix ty <> ".eqz")
      trapIf "integer division by zero"

    overflowCheck ty left right = do
      push fn ty left
      push fn ty (OperandLiteral (LitInt (negate (2 ^ (typeBits ty - 1)))))
      emit (prefix ty <> ".eq")
      push fn ty right
      push fn ty (OperandLiteral (LitInt (-1)))
      emit (prefix ty <> ".eq")
      emit "i32.and"
      trapIf "integer overflow"

    -- Reject NaN and values whose truncation is outside the integer range.
    floatToInteger signed from value to = do
      let bits = typeBits to
          (lower, excludeLower, upper) = integerConversionBounds signed from to
          f = wasmType from
          target = if bits > 32 then I64 else I32
          suffix = if signed then "_s" else "_u"
      push fn from value
      push fn from value
      emit (f <> ".ne")
      trapIf "invalid float to integer conversion"
      push fn from value
      push fn from (OperandLiteral (LitFloat lower))
      emit (f <> (if excludeLower then ".le" else ".lt"))
      trapIf "invalid float to integer conversion"
      push fn from value
      push fn from (OperandLiteral (LitFloat upper))
      emit (f <> ".ge")
      trapIf "invalid float to integer conversion"
      push fn from value
      emit (prefix target <> ".trunc_" <> f <> suffix)
      narrow to
      single

    plainLoad ty address = do
      offset <- effectiveAddress address
      emit (loadInstruction ty <> "\t" <> T.show offset)
      single

    effectiveAddress address = do
      let offset = addressByteOffset wordBytes address
      push fn Ptr (addressBase address)
      if offset >= 0
        then pure offset
        else do
          emit ("i32.const\t" <> T.show offset)
          emit "i32.add"
          pure 0

loadInstruction :: Type -> Text
loadInstruction ty =
  case ty of
    I1 -> "i32.load8_u"
    I8 -> "i32.load8_u"
    I16 -> "i32.load16_u"
    I64 -> "i64.load"
    F32 -> "f32.load"
    F64 -> "f64.load"
    _ -> "i32.load"

storeInstruction :: Type -> Text
storeInstruction ty =
  case ty of
    I1 -> "i32.store8"
    I8 -> "i32.store8"
    I16 -> "i32.store16"
    I64 -> "i64.store"
    F32 -> "f32.store"
    F64 -> "f64.store"
    _ -> "i32.store"

comparison :: CompareOp -> Type -> Text
comparison op ty
  | isFloatType ty =
      case op of
        Eq -> "eq"
        Ne -> "ne"
        FLt -> "lt"
        FLe -> "le"
        FGt -> "gt"
        FGe -> "ge"
        _ -> "eq"
  | otherwise =
      case op of
        Eq -> "eq"
        Ne -> "ne"
        LtS -> "lt_s"
        LtU -> "lt_u"
        LeS -> "le_s"
        LeU -> "le_u"
        GtS -> "gt_s"
        GtU -> "gt_u"
        GeS -> "ge_s"
        GeU -> "ge_u"
        FLt -> "lt_u"
        FLe -> "le_u"
        FGt -> "gt_u"
        FGe -> "ge_u"

floatBinary :: FloatBinaryOp -> Text
floatBinary op =
  case op of
    FAdd -> "add"
    FSub -> "sub"
    FMul -> "mul"
    FDiv -> "div"

floatUnary :: FloatUnaryOp -> Text
floatUnary op =
  case op of
    FNeg -> "neg"
    FAbs -> "abs"
    FSqrt -> "sqrt"
