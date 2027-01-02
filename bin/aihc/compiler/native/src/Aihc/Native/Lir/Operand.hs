{-# LANGUAGE OverloadedStrings #-}

-- | The selection of operands and moves.
module Aihc.Native.Lir.Operand
  ( home,
    operandSource,
    operandIn,
    operandTo,
    leftOperand,
    resultIn,
    literalBits,
    canonicalInteger,
    parallelMove,
    cArgumentLayoutWith,
    displaceSource,
    blockArgumentMoves,
    calleeSignature,
    minimumSigned,
  )
where

import Aihc.Lir.Syntax
import Aihc.Native.Lir.Backend (CArgumentLocation (..), Ctx (..), Layout (..), Location (..), MoveSource (..), NativeBackend (..), NativeM)
import Aihc.Native.Move (orderMoves)
import Data.Bits qualified as Bits
import Data.Map.Strict qualified as Map
import Data.MonoidMap qualified as MonoidMap
import Data.Text qualified as T
import GHC.Float (castDoubleToWord64, castFloatToWord32, double2Float)

home :: Ctx register -> Var -> Location register
home ctx var =
  case Map.lookup var (layoutRegisters (ctxLayout ctx)) of
    Just register -> LocRegister register
    Nothing ->
      case Map.lookup var (layoutSlots (ctxLayout ctx)) of
        Just offset -> LocSlot (offset + ctxSlotBias ctx)
        Nothing -> error ("Aihc.Native.Lir: unknown value " <> T.unpack (unVar var))

operandSource :: Ctx register -> Type -> Operand -> MoveSource register
operandSource ctx ty operand =
  case operand of
    OperandVar var -> SourceLocation (home ctx var)
    OperandLiteral literal -> SourceLiteral ty literal

operandIn :: NativeBackend statement register error -> Ctx register -> Int -> Type -> register -> Operand -> ([statement], register)
operandIn backend ctx displacement ty scratch operand =
  case operand of
    OperandVar var ->
      case home ctx var of
        LocRegister register -> ([], register)
        LocSlot offset -> ([nbLoadSlot backend scratch (offset + displacement)], scratch)
    OperandLiteral literal -> (nbLiteralInto backend ty scratch literal, scratch)

operandTo :: (Eq register) => NativeBackend statement register error -> Ctx register -> Type -> register -> Operand -> [statement]
operandTo backend ctx ty destination operand =
  case operand of
    OperandVar var ->
      case home ctx var of
        LocRegister register -> nbMove backend destination register
        LocSlot offset -> [nbLoadSlot backend destination offset]
    OperandLiteral literal -> nbLiteralInto backend ty destination literal

-- | The left operand of an instruction with the given result register and
-- other operands. See 'nbTwoAddress'. The operand goes to the result
-- register only when no other operand is in that register.
leftOperand :: (Eq register) => NativeBackend statement register error -> Ctx register -> Type -> register -> Operand -> [Operand] -> ([statement], register)
leftOperand backend ctx ty dst operand others
  | nbTwoAddress backend,
    notInRegister operand,
    not (any inDestination others) =
      (operandTo backend ctx ty dst operand, dst)
  | otherwise = operandIn backend ctx 0 ty (nbScratchLeft backend) operand
  where
    notInRegister value = case value of
      OperandVar var -> case home ctx var of
        LocRegister _ -> False
        LocSlot _ -> True
      OperandLiteral _ -> True
    inDestination value = case value of
      OperandVar var -> home ctx var == LocRegister dst
      OperandLiteral _ -> False

resultIn :: NativeBackend statement register error -> Ctx register -> register -> Var -> (register, [statement])
resultIn backend ctx scratch var =
  case home ctx var of
    LocRegister register -> (register, [])
    LocSlot offset -> (scratch, [nbStoreSlot backend scratch offset])

literalBits :: Type -> Literal -> Maybe Integer
literalBits ty literal =
  case (ty, literal) of
    (F32, LitFloat value) -> Just (toInteger (castFloatToWord32 (double2Float value)))
    (F32, LitInt value) -> Just (toInteger (castFloatToWord32 (fromInteger value)))
    (F64, LitInt value) -> Just (toInteger (castDoubleToWord64 (fromInteger value)))
    (_, LitFloat value) -> Just (toInteger (castDoubleToWord64 value))
    (_, LitInt value) -> Just (canonicalInteger ty value)
    (_, LitNull) -> Just 0
    (_, LitSymbol _) -> Nothing

canonicalInteger :: Type -> Integer -> Integer
canonicalInteger ty value
  | typeBits ty >= 64 = value `mod` Bits.bit 64
  | otherwise = value `mod` Bits.bit (typeBits ty)

-- Parallel moves

parallelMove :: (Eq register) => NativeBackend statement register error -> [(Location register, MoveSource register)] -> [statement]
parallelMove backend = concatMap emit . orderMoves locationOf SourceLocation (LocRegister (nbCycleScratch backend))
  where
    locationOf source =
      case source of
        SourceLocation location -> Just location
        SourceLiteral _ _ -> Nothing
    emit (destination, source) =
      case (destination, source) of
        (LocRegister target, SourceLocation (LocRegister register)) -> nbMove backend target register
        (LocRegister target, SourceLocation (LocSlot offset)) -> [nbLoadSlot backend target offset]
        (LocRegister target, SourceLiteral ty literal) -> nbLiteralInto backend ty target literal
        (LocSlot offset, SourceLocation (LocRegister register)) -> [nbStoreSlot backend register offset]
        (LocSlot offset, SourceLocation (LocSlot from)) ->
          [nbLoadSlot backend (nbSlotMoveScratch backend) from, nbStoreSlot backend (nbSlotMoveScratch backend) offset]
        (LocSlot offset, SourceLiteral ty literal) ->
          case literalBits ty literal >>= nbStoreSlotImmediate backend offset of
            Just statement -> [statement]
            Nothing -> nbLiteralInto backend ty (nbSlotMoveScratch backend) literal <> [nbStoreSlot backend (nbSlotMoveScratch backend) offset]

-- | The index, the type and the place of each scalar argument of a C call, and
-- the bytes of the stack area. The first argument gives the bytes that a stack
-- argument of a type uses, which are also its alignment. The second argument
-- gives the general registers for arguments. Integer and float arguments use
-- independent counters, and the first eight float arguments use registers.
cArgumentLayoutWith :: (Type -> Int) -> [register] -> [Type] -> ([(Int, Type, CArgumentLocation register)], Int)
cArgumentLayoutWith stackBytes = go 0 0 0
  where
    go _ _ offset _ [] = ([], roundUp 16 offset)
    go index floating offset registers (ty : rest)
      | isFloatType ty, floating < 8 = next (CFloat floating) (floating + 1) offset registers
      | not (isFloatType ty), register : registers' <- registers = next (CGeneral register) floating offset registers'
      | otherwise =
          let size = stackBytes ty
              start = roundUp size offset
           in next (CStack start) floating (start + size) registers
      where
        next location floating' offset' registers' =
          let (locations, bytes) = go (index + 1) floating' offset' registers' rest
           in ((index, ty, location) : locations, bytes)
    roundUp alignment bytes = ((bytes + alignment - 1) `div` alignment) * alignment

displaceSource :: Int -> MoveSource register -> MoveSource register
displaceSource displacement source =
  case source of
    SourceLocation (LocSlot offset) -> SourceLocation (LocSlot (offset + displacement))
    _ -> source

blockArgumentMoves :: (Eq register) => NativeBackend statement register error -> Ctx register -> Target -> NativeM error [statement]
blockArgumentMoves backend ctx (Target label arguments) = do
  let parameters = MonoidMap.get label (ctxBlockParameters ctx)
  pure
    ( parallelMove
        backend
        [ (home ctx var, operandSource ctx ty argument)
        | ((var, ty), argument) <- zip parameters arguments
        ]
    )

calleeSignature :: Ctx register -> Either Symbol Signature -> (CallingConvention, [Type], [Type])
calleeSignature ctx callee =
  case callee of
    Left symbol ->
      case Map.lookup symbol (ctxSignatures ctx) of
        Just signature -> (signatureConvention signature, signatureResults signature, signatureParameters signature)
        Nothing -> (AihcConvention, [], [])
    Right signature -> (signatureConvention signature, signatureResults signature, signatureParameters signature)

-- | The least value of a signed integer type.
minimumSigned :: Type -> Integer
minimumSigned ty = negate (2 ^ (typeBits ty - 1))
