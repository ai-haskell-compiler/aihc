{-# LANGUAGE MagicHash #-}

-- | The shape of a function: all that decides its machine code, except the
-- names of its values, its blocks, and its symbols.
--
-- Most functions of a program repeat the shape of another function. An
-- example is the entry of a thunk that loads two fields and calls a
-- function. The object writer compiles one function of each shape, and it
-- copies the machine code for the others. See "Aihc.Native.Template".
module Aihc.Lir.Shape
  ( Shape (..),
    functionShape,
    canonicalFunction,
  )
where

import Aihc.Lir.Names (Names, nameNumber, newNames)
import Aihc.Lir.Syntax
import Control.Monad (when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftL, shiftR, unsafeShiftR, xor, (.&.), (.|.))
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Primitive.ByteArray (ByteArray (..), MutableByteArray, copyMutableByteArray, getSizeofMutableByteArray, newByteArray, shrinkMutableByteArray, sizeofByteArray, unsafeFreezeByteArray, writeByteArray)
import Data.STRef (STRef, modifySTRef', newSTRef, readSTRef, writeSTRef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64, Word8)
import GHC.Exts (Int (..), indexWord8ArrayAsInt#)
import GHC.Float (castDoubleToWord64)

data Shape = Shape
  { -- | The function as bytes. A number stands for each name, in the order
    -- of the first use. Two functions have the same bytes only if they
    -- differ in nothing but names and linkage.
    shapeKey :: !ByteArray,
    -- | A hash of the key.
    shapeHash :: !Int,
    -- | The symbols that the function names, in the order of the numbers.
    shapeSymbols :: ![Symbol],
    -- | The values and the blocks, in the order of the numbers.
    shapeVars :: ![Var],
    shapeLabels :: ![Label]
  }

-- | A larger function has no shape. Such a function is seldom equal to
-- another function, and its key and its code use much memory.
shapeInstructionLimit :: Int
shapeInstructionLimit = 1000

-- | The key while the walk of the function makes it.
data Writer s = Writer
  { writerBuffer :: !(STRef s (MutableByteArray s)),
    writerSize :: !(STRef s Int),
    -- | Whether each name of a constant is resolved.
    writerResolved :: !(STRef s Bool),
    writerVars :: !(Numbers s),
    writerLabels :: !(Numbers s),
    writerSymbols :: !(Numbers s)
  }

-- | The numbers of the names of one kind, the count of the names, and the
-- names, latest first.
data Numbers s = Numbers !(Names s) !(STRef s Int) !(STRef s [Text])

newNumbers :: Int -> ST s (Numbers s)
newNumbers expected = Numbers <$> newNames expected <*> newSTRef 0 <*> newSTRef []

-- | The number of a name. A new name gets the next number.
numberOf :: Numbers s -> Text -> ST s Int
numberOf (Numbers table count names) name = do
  !number <- nameNumber table (Var name)
  !seen <- readSTRef count
  when (number == seen) $ do
    writeSTRef count (seen + 1)
    modifySTRef' names (name :)
  pure number

namesOf :: Numbers s -> ST s [Text]
namesOf (Numbers _ _ names) = reverse <$> readSTRef names

-- | The shape of a function. The machine code also depends on the signature
-- of each function that it calls, thus the shape contains these signatures.
-- The first argument is the first byte of the key. It separates the
-- functions of different targets.
--
-- There is no shape for a large function, or for a function with a named
-- constant that is not resolved.
functionShape :: Word8 -> Map Symbol Signature -> Function -> Maybe Shape
functionShape target signatures function
  | sum (map (length . blockInstructions) (functionBlocks function)) > shapeInstructionLimit = Nothing
  | otherwise = runST $ do
      buffer <- newByteArray 1024 >>= newSTRef
      size <- newSTRef 0
      resolved <- newSTRef True
      writer <- Writer buffer size resolved <$> newNumbers 64 <*> newNumbers 16 <*> newNumbers 16
      putByte writer target
      putParameters writer (functionParameters function)
      putList (putEnum writer) writer (functionResults function)
      putEnum writer (conventionNumber (functionConvention function))
      -- The code of a frame has more bytes at its start.
      putByte writer (maybe 0 (const 1) (functionInfo function))
      putList (putBlock writer signatures) writer (functionBlocks function)
      isResolved <- readSTRef resolved
      if not isResolved
        then pure Nothing
        else do
          bytes <- readSTRef buffer
          readSTRef size >>= shrinkMutableByteArray bytes
          key <- unsafeFreezeByteArray bytes
          symbols <- namesOf (writerSymbols writer)
          vars <- namesOf (writerVars writer)
          labels <- namesOf (writerLabels writer)
          pure $
            Just
              Shape
                { shapeKey = key,
                  shapeHash = hashBytes key,
                  shapeSymbols = map Symbol symbols,
                  shapeVars = map Var vars,
                  shapeLabels = map Label labels
                }

-- | The function with a new name for each value and each block. The new
-- names depend on the shape only. The register allocator compares names,
-- so the machine code of this function is the same for each function of the
-- shape.
canonicalFunction :: Shape -> Function -> Function
canonicalFunction shape function =
  function
    { functionParameters = map parameter (functionParameters function),
      functionBlocks = map block (functionBlocks function)
    }
  where
    vars = Map.fromList (zip (shapeVars shape) (map (Var . canonicalName "v") [0 ..]))
    labels = Map.fromList (zip (shapeLabels shape) (map (Label . canonicalName "b") [0 ..]))
    var name = Map.findWithDefault name name vars
    label name = Map.findWithDefault name name labels
    parameter (name, ty) = (var name, ty)
    operand value = case value of
      OperandVar name -> OperandVar (var name)
      OperandLiteral _ -> value
    block original =
      original
        { blockLabel = label (blockLabel original),
          blockParameters = map parameter (blockParameters original),
          blockInstructions = [Instruction (map var results) (mapOperation operand operation) | Instruction results operation <- blockInstructions original],
          blockTerminator = mapTerminator operand label Return (blockTerminator original)
        }

-- | A name of 8 bytes, so the order of the names is the order of the
-- numbers.
canonicalName :: Text -> Int -> Text
canonicalName prefix number = prefix <> T.justifyRight 7 '0' (T.pack (show number))

-- The key. Each value starts with its size or its constructor, so the key
-- has one reading only.

putByte :: Writer s -> Word8 -> ST s ()
putByte writer value = do
  !size <- readSTRef (writerSize writer)
  !buffer <- readSTRef (writerBuffer writer)
  !capacity <- getSizeofMutableByteArray buffer
  if size < capacity
    then writeByteArray buffer size value
    else do
      larger <- newByteArray (2 * capacity)
      copyMutableByteArray larger 0 buffer 0 size
      writeSTRef (writerBuffer writer) larger
      writeByteArray larger size value
  writeSTRef (writerSize writer) $! size + 1

-- | A number that is not negative, in groups of 7 bits.
putNumber :: Writer s -> Int -> ST s ()
putNumber writer !value
  | value < 128 = putByte writer (fromIntegral value)
  | otherwise = putByte writer (fromIntegral (value .&. 127 .|. 128)) >> putNumber writer (value `shiftR` 7)

putInteger :: Writer s -> Integer -> ST s ()
putInteger writer value = go (if value >= 0 then 2 * value else -2 * value - 1)
  where
    go !rest
      | rest < 128 = putByte writer (fromInteger rest)
      | otherwise = putByte writer (fromInteger (rest `mod` 128) .|. 128) >> go (rest `div` 128)

putWord64 :: Writer s -> Word64 -> ST s ()
putWord64 writer value = traverse_ (\index -> putByte writer (fromIntegral (value `shiftR` (8 * index)))) [0 .. 7]

putEnum :: (Enum value) => Writer s -> value -> ST s ()
putEnum writer value = putByte writer (fromIntegral (fromEnum value))
{-# INLINE putEnum #-}

putList :: (value -> ST s ()) -> Writer s -> [value] -> ST s ()
putList put writer values = putNumber writer (length values) >> traverse_ put values
{-# INLINE putList #-}

putText :: Writer s -> Text -> ST s ()
putText writer text = putList (putNumber writer . fromEnum) writer (T.unpack text)

putVar :: Writer s -> Var -> ST s ()
putVar writer (Var name) = numberOf (writerVars writer) name >>= putNumber writer

putLabel :: Writer s -> Label -> ST s ()
putLabel writer (Label name) = numberOf (writerLabels writer) name >>= putNumber writer

putSymbol :: Writer s -> Symbol -> ST s ()
putSymbol writer (Symbol name) = numberOf (writerSymbols writer) name >>= putNumber writer

putParameters :: Writer s -> [(Var, Type)] -> ST s ()
putParameters writer = putList (\(var, ty) -> putVar writer var >> putEnum writer ty) writer

conventionNumber :: CallingConvention -> Int
conventionNumber convention = case convention of
  AihcConvention -> 0
  CConvention -> 1

putSignature :: Writer s -> Signature -> ST s ()
putSignature writer signature = do
  putList (putEnum writer) writer (signatureParameters signature)
  putList (putEnum writer) writer (signatureResults signature)
  putEnum writer (conventionNumber (signatureConvention signature))

-- | A function that a call names, with its signature when it is known.
putCallee :: Writer s -> Map Symbol Signature -> Symbol -> ST s ()
putCallee writer signatures symbol = do
  putSymbol writer symbol
  case Map.lookup symbol signatures of
    Nothing -> putByte writer 0
    Just signature -> putByte writer 1 >> putSignature writer signature

putOperand :: Writer s -> Operand -> ST s ()
putOperand writer operand = case operand of
  OperandVar (Var name) -> numberOf (writerVars writer) name >>= \number -> putNumber writer (number `shiftL` 1)
  OperandLiteral literal -> case literal of
    LitNull -> putByte writer 1
    LitInt value -> putByte writer 3 >> putInteger writer value
    LitFloat value -> putByte writer 5 >> putWord64 writer (castDoubleToWord64 value)
    LitSymbol symbol -> putByte writer 7 >> putSymbol writer symbol

putAddress :: Writer s -> Address -> ST s ()
putAddress writer address = do
  putOperand writer (addressBase address)
  putInteger writer (addressOffset address)
  putInteger writer (addressWordOffset address)
  putEnum writer (addressRegion address)
  when (not (null (addressConstants address))) (writeSTRef (writerResolved writer) False)

putAlignment :: Writer s -> Alignment -> ST s ()
putAlignment writer alignment = case alignment of
  AlignBytes value -> putByte writer 0 >> putInteger writer value
  AlignWords count -> putByte writer 1 >> putInteger writer count

putBlock :: Writer s -> Map Symbol Signature -> Block -> ST s ()
putBlock writer signatures block = do
  putLabel writer (blockLabel block)
  putEnum writer (blockCold block)
  putParameters writer (blockParameters block)
  putList (putInstruction writer signatures) writer (blockInstructions block)
  putTerminator writer signatures (blockTerminator block)

putInstruction :: Writer s -> Map Symbol Signature -> Instruction -> ST s ()
putInstruction writer signatures (Instruction results operation) = do
  putList (putVar writer) writer results
  case operation of
    Binary op ty left right -> tag 0 >> enum op >> enum ty >> operand left >> operand right
    Unary op ty value -> tag 1 >> enum op >> enum ty >> operand value
    Wide op ty left right -> tag 2 >> enum op >> enum ty >> operand left >> operand right
    QuotRemWide ty high low divisor -> tag 3 >> enum ty >> operand high >> operand low >> operand divisor
    Compare op ty left right -> tag 4 >> enum op >> enum ty >> operand left >> operand right
    FloatBinary op ty left right -> tag 5 >> enum op >> enum ty >> operand left >> operand right
    FloatUnary op ty value -> tag 6 >> enum op >> enum ty >> operand value
    FloatMulAdd ty left right addend -> tag 7 >> enum ty >> operand left >> operand right >> operand addend
    Convert op from value to -> tag 8 >> enum op >> enum from >> operand value >> enum to
    PtrToInt value -> tag 9 >> operand value
    PtrFromInt value -> tag 10 >> operand value
    Select ty condition whenTrue whenFalse -> tag 11 >> enum ty >> operand condition >> operand whenTrue >> operand whenFalse
    Load ty address alignment -> tag 12 >> enum ty >> putAddress writer address >> putAlignment writer alignment
    LoadInvariant ty address alignment -> tag 13 >> enum ty >> putAddress writer address >> putAlignment writer alignment
    Store ty value address alignment -> tag 14 >> enum ty >> operand value >> putAddress writer address >> putAlignment writer alignment
    LoadAtomic order ty address -> tag 15 >> enum order >> enum ty >> putAddress writer address
    StoreAtomic order ty value address -> tag 16 >> enum order >> enum ty >> operand value >> putAddress writer address
    LoadDependent ty address -> tag 17 >> enum ty >> putAddress writer address
    CompareSwap order ty expected replacement address -> tag 18 >> enum order >> enum ty >> operand expected >> operand replacement >> putAddress writer address
    AtomicRmw op order ty value address -> tag 19 >> enum op >> enum order >> enum ty >> operand value >> putAddress writer address
    Fence order -> tag 20 >> enum order
    PtrAdd base offset -> tag 21 >> operand base >> operand offset
    StackAlloc size alignment -> tag 22 >> putInteger writer size >> putAlignment writer alignment
    GlobalGet symbol -> tag 23 >> putSymbol writer symbol
    GlobalSet symbol value -> tag 24 >> putSymbol writer symbol >> operand value
    Call symbol arguments -> tag 25 >> putCallee writer signatures symbol >> putList operand writer arguments
    CallIndirect callee arguments signature -> tag 26 >> operand callee >> putList operand writer arguments >> putSignature writer signature
  where
    tag = putByte writer
    operand = putOperand writer
    enum value = putEnum writer value

putTerminator :: Writer s -> Map Symbol Signature -> Terminator -> ST s ()
putTerminator writer signatures terminator = case terminator of
  Jump goal -> tag 0 >> target goal
  Branch condition whenTrue whenFalse -> tag 1 >> operand condition >> target whenTrue >> target whenFalse
  Switch ty scrutinee cases fallback -> do
    tag (if null fallback then 2 else 3)
    putEnum writer ty
    operand scrutinee
    putList switchCase writer cases
    traverse_ target fallback
  Return values -> tag 4 >> putList operand writer values
  TailCall symbol arguments -> tag 5 >> putCallee writer signatures symbol >> putList operand writer arguments
  TailCallIndirect callee arguments signature -> tag 6 >> operand callee >> putList operand writer arguments >> putSignature writer signature
  Trap message -> tag 7 >> putText writer message
  where
    tag = putByte writer
    operand = putOperand writer
    target goal = putLabel writer (targetLabel goal) >> putList operand writer (targetArguments goal)
    switchCase choice = case choice of
      SwitchCase value goal -> putInteger writer value >> target goal
      SwitchCaseConstant _ _ -> writeSTRef (writerResolved writer) False

-- | A hash of the bytes, 8 bytes at a time.
hashBytes :: ByteArray -> Int
hashBytes key@(ByteArray bytes) = go 0 (sizeofByteArray key)
  where
    size = sizeofByteArray key
    go !at !hash
      | at + 8 <= size = go (at + 8) (mix (hash `xor` word at))
      -- The last word can start before the end of the word before it.
      | at < size && size >= 8 = mix (hash `xor` word (size - 8))
      | otherwise = hash
    word (I# at) = I# (indexWord8ArrayAsInt# bytes at)
    mix value =
      let !product' = (value `xor` ((value `unsafeShiftR` 32) .&. 0xffffffff)) * 0x2545F4914F6CDD1D
       in product' `xor` ((product' `unsafeShiftR` 32) .&. 0xffffffff)
