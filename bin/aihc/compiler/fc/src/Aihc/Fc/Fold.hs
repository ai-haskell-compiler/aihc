{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | Fold a primitive applied to literals.
--
-- 'foldForeignCall' also removes two kinds of call that give back an
-- operand: a conversion of a value that the inverse conversion made, and
-- an operation whose other operand is its identity, such as
-- @plusAddr# a 0#@. It also makes some calls simpler: two
-- @unsafeCoerce#@ calls become one, @0# -# x@ becomes @negateInt# x@, and
-- the length of a C string literal becomes a literal.
--
-- The inliner substitutes trivial bindings and reduces known cases, which
-- leaves primitive calls whose every operand is a literal: @int2Word# 0#@
-- in a constructor field, or @x <# 10#@ after @x@ became a literal. This
-- module computes such a call at compile time. A folded comparison is a
-- literal scrutinee, so the case that consumed it reduces next.
--
-- Only a total primitive with one result is folded. A division by zero
-- and a shift by the width or more stay as calls, since the machine
-- decides what those give. The value of every folded primitive is defined
-- by the GRIN interpreter; the property test holds this table to it.
--
-- 'foldPrimitive' knows nothing about System FC: a literal is its
-- runtime representation, named as GHC names it, and its value. The
-- representations are the same names that the interpreter and the
-- lowering read, so a mismatch between a literal and the primitive it
-- reaches is a refusal to fold rather than a wrong result.
module Aihc.Fc.Fold
  ( PrimLiteral (..),
    foldPrimitive,
    foldedPrimitives,
    foldForeignCall,
    hasLiteralPrimitiveCall,
    isCheapPrimitive,
    depositBits,
    extractBits,
    reverseBits,
  )
where

import Aihc.Fc.Name (Sort (..), nameSort, nameText)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), reduceType)
import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Bits (complement, countLeadingZeros, countTrailingZeros, popCount, setBit, shiftL, shiftR, testBit, xor, (.&.), (.|.))
import Data.ByteString qualified as ByteString
import Data.Char qualified as Char
import Data.List (elemIndex)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Word (Word64)

-- | A literal operand or result of a primitive: an integer of a named
-- runtime representation, or a character.
data PrimLiteral
  = PrimInt !Text !Integer
  | PrimChar !Char
  deriving (Eq, Show)

-- | The representations of the arguments a primitive takes. 'Nothing'
-- stands for a character.
type Signature = [Maybe Text]

-- | Every primitive this module folds, with the representation of each
-- argument. The test suite draws literals of these representations.
foldedPrimitives :: [(Text, Signature)]
foldedPrimitives = [(name, signature) | (name, (signature, _)) <- Map.toList table]

-- | Fold a primitive applied to literal operands. 'Nothing' when the
-- primitive is not folded, the operands do not fit its signature, or the
-- operation is not defined on them.
foldPrimitive :: Text -> [PrimLiteral] -> Maybe PrimLiteral
foldPrimitive name arguments = do
  (signature, operation) <- Map.lookup name table
  if length signature == length arguments && and (zipWith fits signature arguments)
    then operation (map normalizeLiteral arguments)
    else Nothing
  where
    normalizeLiteral literal =
      case literal of
        PrimInt rep value -> PrimInt rep (normalize rep value)
        PrimChar _ -> literal
    fits expected argument =
      case (expected, argument) of
        (Just rep, PrimInt actual _) -> rep == actual
        (Nothing, PrimChar _) -> True
        _ -> False

-- | Whether a primitive is one machine operation that cannot fail, has
-- no side effect, and does not allocate. Such a call may be repeated at
-- each entry to a lambda, which is GHC's @primOpIsCheap@. The folded
-- primitives are all of this kind, except a division, which can fail.
isCheapPrimitive :: Text -> Bool
isCheapPrimitive name =
  Map.member name table
    && name `notElem` ["quotInt#", "remInt#", "divInt#", "quotWord#", "remWord#"]

table :: Map Text (Signature, [PrimLiteral] -> Maybe PrimLiteral)
table =
  Map.fromList $
    concat
      [ [ (name, ([Just intRep, Just intRep], intBinary operation))
        | (name, operation) <- [("+#", (+)), ("-#", (-)), ("*#", (*))]
        ],
        [ (name, ([Just intRep, Just intRep], intDivision operation))
        | (name, operation) <- [("quotInt#", quot), ("remInt#", rem), ("divInt#", div)]
        ],
        [ (name, ([Just intRep, Just intRep], intBinary (fromBool operation)))
        | (name, operation) <- [("<#", (<)), ("<=#", (<=)), ("==#", (==)), ("/=#", (/=)), (">#", (>)), (">=#", (>=))]
        ],
        [("compareInt#", ([Just intRep, Just intRep], intBinary compareInts))],
        [ (name, ([Just wordRep, Just wordRep], wordBinary operation))
        | (name, operation) <- [("plusWord#", (+)), ("minusWord#", (-)), ("timesWord#", (*)), ("and#", (.&.)), ("or#", (.|.)), ("xor#", xor)]
        ],
        [ (name, ([Just wordRep, Just wordRep], wordDivision operation))
        | (name, operation) <- [("quotWord#", quot), ("remWord#", rem)]
        ],
        [("not#", ([Just wordRep], unary wordRep (Just . complement)))],
        [ (name, ([Just intRep, Just intRep], intBinary operation))
        | (name, operation) <- [("andI#", (.&.)), ("orI#", (.|.)), ("xorI#", xor)]
        ],
        [("notI#", ([Just intRep], unary intRep (Just . complement)))],
        [("bitReverse#", ([Just wordRep], unary wordRep (Just . reverseBits)))],
        [ (name, ([Just wordRep, Just wordRep], wordBinary operation))
        | (name, operation) <- [("pdep#", depositBits), ("pext#", extractBits)]
        ],
        [("negateInt#", ([Just intRep], unary intRep (Just . negate)))],
        [ (name, ([Just wordRep, Just intRep], shift wordRep 64 operation))
        | (name, operation) <- [("uncheckedShiftL#", shiftL), ("uncheckedShiftRL#", shiftR)]
        ],
        [ (name, ([Just intRep, Just intRep], shift intRep 64 operation))
        | (name, operation) <- [("uncheckedIShiftL#", shiftL), ("uncheckedIShiftRA#", shiftR)]
        ],
        [("uncheckedIShiftRL#", ([Just intRep, Just intRep], shift intRep 64 logicalShiftR))],
        [ (name, ([Just word64Rep, Just intRep], shift word64Rep 64 operation))
        | (name, operation) <- [("uncheckedShiftL64#", shiftL), ("uncheckedShiftRL64#", shiftR)]
        ],
        [ (name, ([Just word32Rep, Just intRep], shift word32Rep 32 operation))
        | (name, operation) <- [("uncheckedShiftLWord32#", shiftL), ("uncheckedShiftRLWord32#", shiftR)]
        ],
        [ (name, ([Just word16Rep, Just intRep], shift word16Rep 16 operation))
        | (name, operation) <- [("uncheckedShiftLWord16#", shiftL), ("uncheckedShiftRLWord16#", shiftR)]
        ],
        [ (prefix <> "Word" <> width <> "#", ([Just rep, Just rep], sizedBinary rep operation))
        | (width, rep) <- [("8", word8Rep), ("16", word16Rep), ("32", word32Rep)],
          (prefix, operation) <- [("and", (.&.)), ("or", (.|.)), ("xor", xor), ("plus", (+)), ("sub", (-)), ("times", (*))]
        ],
        [ (prefix <> "Word64#", ([Just word64Rep, Just word64Rep], sizedBinary word64Rep operation))
        | (prefix, operation) <- [("plus", (+)), ("sub", (-)), ("times", (*))]
        ],
        [ (name, ([Just word64Rep, Just word64Rep], sizedBinary word64Rep operation))
        | (name, operation) <- [("and64#", (.&.)), ("or64#", (.|.)), ("xor64#", xor)]
        ],
        [("not64#", ([Just word64Rep], unary word64Rep (Just . complement)))],
        [ (name, ([Just rep], unary rep (Just . xor (shiftL 1 bits - 1))))
        | (name, bits, rep) <- [("notWord8#", 8, word8Rep), ("notWord16#", 16, word16Rep), ("notWord32#", 32, word32Rep)]
        ],
        [ (name, ([Just word8Rep, Just intRep], shift word8Rep 8 operation))
        | (name, operation) <- [("uncheckedShiftLWord8#", shiftL), ("uncheckedShiftRLWord8#", shiftR)]
        ],
        [ (prefix <> "Word" <> width <> "#", ([Just rep, Just rep], comparison operation))
        | (width, rep) <- [("8", word8Rep), ("16", word16Rep), ("32", word32Rep)],
          (prefix, operation) <- [("eq", (==)), ("ne", (/=)), ("lt", (<)), ("le", (<=)), ("gt", (>)), ("ge", (>=))]
        ],
        [ (prefix <> "Int" <> width <> "#", ([Just rep, Just rep], sizedBinary rep operation))
        | (width, rep) <- [("8", int8Rep), ("16", int16Rep), ("32", int32Rep)],
          (prefix, operation) <- [("plus", (+)), ("sub", (-)), ("times", (*))]
        ],
        [ (name, ([Just wordRep, Just wordRep], comparison operation))
        | (name, operation) <- [("eqWord#", (==)), ("neWord#", (/=)), ("ltWord#", (<)), ("leWord#", (<=)), ("gtWord#", (>)), ("geWord#", (>=))]
        ],
        [ (name, ([Just word64Rep, Just word64Rep], comparison operation))
        | (name, operation) <- [("eqWord64#", (==)), ("neWord64#", (/=)), ("ltWord64#", (<)), ("leWord64#", (<=)), ("gtWord64#", (>)), ("geWord64#", (>=))]
        ],
        [ (name, ([Nothing, Nothing], charComparison operation))
        | (name, operation) <- [("eqChar#", (==)), ("neChar#", (/=)), ("ltChar#", (<)), ("leChar#", (<=)), ("gtChar#", (>)), ("geChar#", (>=))]
        ],
        [ ("ord#", ([Nothing], ord)),
          ("chr#", ([Just intRep], chr))
        ],
        [ (name, ([Just from], unary to Just))
        | (name, from, to) <-
            [ ("int2Word#", intRep, wordRep),
              ("word2Int#", wordRep, intRep),
              ("intToInt8#", intRep, int8Rep),
              ("intToInt16#", intRep, int16Rep),
              ("intToInt32#", intRep, int32Rep),
              ("intToInt64#", intRep, int64Rep),
              ("int8ToInt#", int8Rep, intRep),
              ("int16ToInt#", int16Rep, intRep),
              ("int32ToInt#", int32Rep, intRep),
              ("int64ToInt#", int64Rep, intRep),
              ("wordToWord8#", wordRep, word8Rep),
              ("wordToWord16#", wordRep, word16Rep),
              ("wordToWord32#", wordRep, word32Rep),
              ("wordToWord64#", wordRep, word64Rep),
              ("word8ToWord#", word8Rep, wordRep),
              ("word16ToWord#", word16Rep, wordRep),
              ("word32ToWord#", word32Rep, wordRep),
              ("word64ToWord#", word64Rep, wordRep),
              ("word8ToInt8#", word8Rep, int8Rep),
              ("int8ToWord8#", int8Rep, word8Rep),
              ("word16ToInt16#", word16Rep, int16Rep),
              ("int16ToWord16#", int16Rep, word16Rep),
              ("word32ToInt32#", word32Rep, int32Rep),
              ("int32ToWord32#", int32Rep, word32Rep),
              ("word64ToInt64#", word64Rep, int64Rep),
              ("int64ToWord64#", int64Rep, word64Rep)
            ]
        ],
        [ (name, ([Just wordRep], unary wordRep (Just . toInteger . operation . word64)))
        | (name, operation) <- [("popCnt#", popCount), ("clz#", countLeadingZeros), ("ctz#", countTrailingZeros)]
        ],
        [ (name <> width <> "#", ([Just rep], unary wordRep (Just . toInteger . operation bits . word64 . normalize "WordRep")))
        | (width, bits, rep) <- [("8", 8, wordRep), ("16", 16, wordRep), ("32", 32, wordRep), ("64", 64, word64Rep)],
          (name, operation) <- [("popCnt", sizedPopCount), ("clz", sizedLeadingZeros), ("ctz", sizedTrailingZeros)]
        ]
      ]
  where
    intBinary operation [PrimInt _ left, PrimInt _ right] = Just (PrimInt intRep (normalize intRep (operation left right)))
    intBinary _ _ = Nothing
    intDivision operation [PrimInt _ left, PrimInt _ right]
      | right /= 0 = Just (PrimInt intRep (normalize intRep (operation left right)))
    intDivision _ _ = Nothing
    wordBinary operation [PrimInt _ left, PrimInt _ right] = Just (PrimInt wordRep (normalize wordRep (operation left right)))
    wordBinary _ _ = Nothing
    sizedBinary rep operation [PrimInt _ left, PrimInt _ right] = Just (PrimInt rep (normalize rep (operation left right)))
    sizedBinary _ _ _ = Nothing
    wordDivision operation [PrimInt _ left, PrimInt _ right]
      | right /= 0 = Just (PrimInt wordRep (normalize wordRep (operation left right)))
    wordDivision _ _ = Nothing
    unary rep operation [PrimInt _ value] = PrimInt rep . normalize rep <$> operation value
    unary _ _ _ = Nothing
    -- A shift by the width or more is undefined, and stays a call.
    shift rep width operation [PrimInt _ value, PrimInt _ amount]
      | amount >= 0 && amount < width = Just (PrimInt rep (normalize rep (operation value (fromInteger amount))))
    shift _ _ _ _ = Nothing
    -- A logical right shift of an @Int#@ fills with zeros, so it runs on the
    -- unsigned bit pattern and @normalize@ gives the result its sign back.
    logicalShiftR value amount = normalize wordRep value `shiftR` amount
    comparison operation [PrimInt _ left, PrimInt _ right] = Just (PrimInt intRep (fromBool operation left right))
    comparison _ _ = Nothing
    charComparison operation [PrimChar left, PrimChar right] = Just (PrimInt intRep (fromBool operation left right))
    charComparison _ _ = Nothing
    ord [PrimChar value] = Just (PrimInt intRep (toInteger (Char.ord value)))
    ord _ = Nothing
    chr [PrimInt _ value]
      | value >= 0 && value <= 0x10ffff = Just (PrimChar (Char.chr (fromInteger value)))
    chr _ = Nothing
    fromBool operation left right = if operation left right then 1 else 0
    word64 :: Integer -> Word64
    word64 = fromInteger
    -- The bit counts of the low @bits@ bits of a word.
    sizedPopCount :: Int -> Word64 -> Int
    sizedPopCount bits value = popCount (lowBits bits value)
    sizedLeadingZeros :: Int -> Word64 -> Int
    sizedLeadingZeros bits value = countLeadingZeros (lowBits bits value) - (64 - bits)
    sizedTrailingZeros :: Int -> Word64 -> Int
    sizedTrailingZeros bits value = min bits (countTrailingZeros (lowBits bits value))
    lowBits :: Int -> Word64 -> Word64
    lowBits bits value = if bits == 64 then value else value .&. (shiftL 1 bits - 1)

-- | The 64 bits of a word in the opposite order, the @bitReverse#@
-- primitive.
reverseBits :: Integer -> Integer
reverseBits value = foldl (\accumulated index -> shiftL accumulated 1 .|. (shiftR value index .&. 1)) 0 [0 .. 63]

-- | The low bits of the source scattered to the set bits of the mask, the
-- @pdep#@ primitive.
depositBits :: Integer -> Integer -> Integer
depositBits source mask = go 0 0 [index | index <- [0 .. 63], testBit mask index]
  where
    go result _ [] = result
    go result sourceIndex (index : rest)
      | testBit source sourceIndex = go (setBit result index) (sourceIndex + 1) rest
      | otherwise = go result (sourceIndex + 1) rest

-- | The set bits of the mask gathered into the low bits, the @pext#@
-- primitive.
extractBits :: Integer -> Integer -> Integer
extractBits source mask = go 0 0 [index | index <- [0 .. 63], testBit mask index]
  where
    go result _ [] = result
    go result resultIndex (index : rest)
      | testBit source index = go (setBit result resultIndex) (resultIndex + 1) rest
      | otherwise = go result (resultIndex + 1) rest

compareInts :: Integer -> Integer -> Integer
compareInts left right =
  case compare left right of
    LT -> -1
    EQ -> 0
    GT -> 1

intRep, int8Rep, int16Rep, int32Rep, int64Rep, wordRep, word8Rep, word16Rep, word32Rep, word64Rep :: Text
intRep = "IntRep"
int8Rep = "Int8Rep"
int16Rep = "Int16Rep"
int32Rep = "Int32Rep"
int64Rep = "Int64Rep"
wordRep = "WordRep"
word8Rep = "Word8Rep"
word16Rep = "Word16Rep"
word32Rep = "Word32Rep"
word64Rep = "Word64Rep"

-- | The value a representation stores: the low bits of the integer, read
-- as signed for an integer representation and as unsigned for a word.
normalize :: Text -> Integer -> Integer
normalize rep value =
  case rep of
    "IntRep" -> signed 64
    "Int8Rep" -> signed 8
    "Int16Rep" -> signed 16
    "Int32Rep" -> signed 32
    "Int64Rep" -> signed 64
    "WordRep" -> unsigned 64
    "Word8Rep" -> unsigned 8
    "Word16Rep" -> unsigned 16
    "Word32Rep" -> unsigned 32
    "Word64Rep" -> unsigned 64
    _ -> value
  where
    unsigned :: Int -> Integer
    unsigned bits = value .&. (shiftL 1 bits - 1)
    signed bits =
      let low = unsigned bits
       in if low >= shiftL 1 (bits - 1) then low - shiftL 1 bits else low

-- | Fold a System FC primitive call: remove a conversion that its
-- argument undoes, or compute a call whose arguments are literals.
foldForeignCall :: TypeEnv -> ForeignCall -> [Type] -> [Expr] -> Maybe Expr
foldForeignCall env call types arguments =
  cancelConversion call types arguments
    <|> cancelCoercionPair env call types arguments
    <|> dropNarrowingMask call types arguments
    <|> dropWideningNarrow call types arguments
    <|> dropIdentityOperand call types arguments
    <|> foldLiteralCall env call types arguments
    <|> foldStringLength env call types arguments
    <|> negateBySubtraction env call types arguments
    <|> combineLiteralOffsets call types arguments
    <|> foldQuotRem env call types arguments
    <|> foldConstructorIndex env call types arguments

-- | Fold the constructor index of a known constructor to a literal:
-- @dataToTagLarge# True@ is @1#@. The type argument names the data type,
-- and the type environment gives its constructors in declaration order.
foldConstructorIndex :: TypeEnv -> ForeignCall -> [Type] -> [Expr] -> Maybe Expr
foldConstructorIndex env call types arguments = do
  Prim <- Just (foreignCallConvention call)
  guard (nameText (foreignCallName call) `elem` ["dataToTagSmall#", "dataToTagLarge#"])
  [_, dataType] <- Just types
  [argument] <- Just arguments
  ExVar constructor <- Just (applicationHead argument)
  guard (nameSort constructor == SortDataConstructor)
  TyCon typeName <- Just (typeHead (reduceType env dataType))
  constructors <- Map.lookup typeName (teDataCons env)
  index <- elemIndex constructor constructors
  (resultRep, literalType) <- resultRepresentation 1 (dropForAlls (foreignCallType call))
  Just (ExLit (LitInt resultRep (toInteger index)) literalType)
  where
    applicationHead expr =
      case expr of
        ExApp function _ -> applicationHead function
        ExTyApp function _ -> applicationHead function
        _ -> expr
    typeHead ty =
      case ty of
        TyApp function _ -> typeHead function
        _ -> ty
    dropForAlls ty =
      case ty of
        TyForAll _ body -> dropForAlls body
        _ -> ty

-- | Fold a quotient and remainder of two literals to the unboxed pair of
-- the two literals: @quotRemWord# 7## 2##@ is @(# 3##, 1## #)@. A
-- division by zero stays a call.
foldQuotRem :: TypeEnv -> ForeignCall -> [Type] -> [Expr] -> Maybe Expr
foldQuotRem env call types arguments = do
  Prim <- Just (foreignCallConvention call)
  [] <- Just types
  [ExLit (LitInt _ left) _, ExLit (LitInt _ right) _] <- Just arguments
  "quotRemWord#" <- Just (nameText (foreignCallName call))
  let rep = wordRep
      dividend = normalize rep left
      divisor = normalize rep right
  guard (divisor /= 0)
  (_, resultType) <- resultRepresentation 2 (foreignCallType call)
  (TyCon tuple, typeArguments@[firstRep, secondRep, firstType, secondType]) <- Just (spine [] (reduceType env resultType))
  [constructor] <- Map.lookup tuple (teDataCons env)
  guard (all (representedAs rep) [firstRep, secondRep])
  let literal value litRep = ExLit (LitInt litRep (normalize rep value))
      applied = foldl ExTyApp (ExVar constructor) typeArguments
  Just (ExApp (ExApp applied (literal (dividend `quot` divisor) firstRep firstType)) (literal (dividend `rem` divisor) secondRep secondType))
  where
    spine args ty =
      case ty of
        TyApp function argument -> spine (argument : args) function
        _ -> (ty, args)
    representedAs rep ty =
      case reduceType env ty of
        TyCon name -> nameText name == rep
        _ -> False

-- | Combine two additions or subtractions of literals into one:
-- @(z +# 1#) +# 1#@ is @z +# 2#@, and @(z -# 1#) +# 3#@ is @z +# 2#@.
-- The arithmetic wraps, so the combined literal is the sum modulo the word
-- size, and the result is the same for every value of @z@. The same holds
-- for @plusWord#@ and @minusWord#@.
combineLiteralOffsets :: ForeignCall -> [Type] -> [Expr] -> Maybe Expr
combineLiteralOffsets call types arguments = do
  Prim <- Just (foreignCallConvention call)
  [] <- Just types
  [ExForeignCall inner [] [value, ExLit (LitInt _ innerAmount) _], ExLit (LitInt literalRep outerAmount) literalType] <- Just arguments
  Prim <- Just (foreignCallConvention inner)
  (plus, minus, rep) <- lookup (nameText (foreignCallName call)) families
  innerSign <- sign plus minus (nameText (foreignCallName inner))
  outerSign <- sign plus minus (nameText (foreignCallName call))
  let total = normalize rep (innerSign * innerAmount + outerSign * outerAmount)
      offset amount name = ExForeignCall call {foreignCallName = (foreignCallName call) {nameText = name}} [] [value, ExLit (LitInt literalRep amount) literalType]
  Just $
    if total == 0
      then value
      else
        if total < 0 && total /= negate (shiftL 1 63)
          then offset (negate total) minus
          else offset total plus
  where
    families =
      [ ("+#", ("+#", "-#", intRep)),
        ("-#", ("+#", "-#", intRep)),
        ("plusWord#", ("plusWord#", "minusWord#", wordRep)),
        ("minusWord#", ("plusWord#", "minusWord#", wordRep))
      ]
    sign plus minus name
      | name == plus = Just 1
      | name == minus = Just (-1)
      | otherwise = Nothing

-- | Remove a conversion that undoes the conversion of its argument:
-- @int2Word# (word2Int# x)@ is @x@. Each pair keeps every bit of @x@, so
-- the result is @x@ for every value. A narrowing conversion of a widened
-- value is such a pair, but a widening of a narrowed value is not, since
-- the narrowing drops bits.
cancelConversion :: ForeignCall -> [Type] -> [Expr] -> Maybe Expr
cancelConversion call types arguments = do
  Prim <- Just (foreignCallConvention call)
  [] <- Just types
  [ExForeignCall inner [] [value]] <- Just arguments
  Prim <- Just (foreignCallConvention inner)
  outer <- Map.lookup (nameText (foreignCallName call)) inverseConversions
  if outer == nameText (foreignCallName inner) then Just value else Nothing

-- | The width in bits of the sized word that each narrowing conversion
-- from a @Word#@ makes.
narrowingWidths :: Map Text Int
narrowingWidths =
  Map.fromList
    [("wordToWord8#", 8), ("wordToWord16#", 16), ("wordToWord32#", 32), ("wordToWord64#", 64)]

-- | The width in bits of the sized word that each widening conversion to a
-- @Word#@ reads.
wideningWidths :: Map Text Int
wideningWidths =
  Map.fromList
    [("word8ToWord#", 8), ("word16ToWord#", 16), ("word32ToWord#", 32), ("word64ToWord#", 64)]

-- | Remove a mask that a narrowing conversion makes useless: the narrowing
-- of @and# e m@ is the narrowing of @e@ when @m@ keeps every bit of the
-- width.
dropNarrowingMask :: ForeignCall -> [Type] -> [Expr] -> Maybe Expr
dropNarrowingMask call types arguments = do
  Prim <- Just (foreignCallConvention call)
  [] <- Just types
  [ExForeignCall inner [] [left, right]] <- Just arguments
  Prim <- Just (foreignCallConvention inner)
  width <- Map.lookup (nameText (foreignCallName call)) narrowingWidths
  if nameText (foreignCallName inner) /= "and#"
    then Nothing
    else
      if keepsWidth width right
        then Just (ExForeignCall call [] [left])
        else if keepsWidth width left then Just (ExForeignCall call [] [right]) else Nothing
  where
    keepsWidth width operand =
      case operand of
        ExLit (LitInt _ mask) _ -> mask .&. (shiftL 1 width - 1) == shiftL 1 width - 1
        _ -> False

-- | Remove a narrowing that a widening conversion undoes: the widening of
-- @wordToWord8# e@ is @e@ when @e@ has no bit above the width.
dropWideningNarrow :: ForeignCall -> [Type] -> [Expr] -> Maybe Expr
dropWideningNarrow call types arguments = do
  Prim <- Just (foreignCallConvention call)
  [] <- Just types
  [ExForeignCall inner [] [value]] <- Just arguments
  Prim <- Just (foreignCallConvention inner)
  width <- Map.lookup (nameText (foreignCallName call)) wideningWidths
  innerWidth <- Map.lookup (nameText (foreignCallName inner)) narrowingWidths
  if width == innerWidth && fitsInWidth width value then Just value else Nothing

-- | Whether a @Word#@ expression has no bit set at or above the given
-- width, for every value of its variables.
fitsInWidth :: Int -> Expr -> Bool
fitsInWidth width expr =
  case expr of
    ExLit (LitInt _ value) _ -> value >= 0 && value < shiftL 1 width
    ExForeignCall call [] arguments
      | Prim <- foreignCallConvention call ->
          case (nameText (foreignCallName call), arguments) of
            ("and#", [left, right]) -> fitsInWidth width left || fitsInWidth width right
            ("or#", [left, right]) -> fitsInWidth width left && fitsInWidth width right
            ("xor#", [left, right]) -> fitsInWidth width left && fitsInWidth width right
            ("uncheckedShiftRL#", [value, amount]) -> fitsInWidth width value || shiftsOutBits amount
            ("quotWord#", [left, _]) -> fitsInWidth width left
            ("remWord#", [left, right]) -> fitsInWidth width left || fitsInWidth width right
            (name, [_]) -> maybe False (<= width) (Map.lookup name wideningWidths)
            _ -> False
    _ -> False
  where
    -- A logical shift to the right by @k@ leaves @64 - k@ bits.
    shiftsOutBits amount =
      case amount of
        ExLit (LitInt _ count) _ -> count >= 0 && 64 - count <= toInteger width
        _ -> False

-- | Remove an operation whose literal operand leaves the other operand as
-- it is: @plusAddr# a 0#@ is @a@. Only an operation that cannot fail and
-- that gives the other operand back for every value is here.
dropIdentityOperand :: ForeignCall -> [Type] -> [Expr] -> Maybe Expr
dropIdentityOperand call types arguments = do
  Prim <- Just (foreignCallConvention call)
  [] <- Just types
  [left, right] <- Just arguments
  (rightIdentity, leftIdentity) <- Map.lookup (nameText (foreignCallName call)) identityOperands
  case (left, right) of
    (_, ExLit (LitInt _ value) _) | sameBits rightIdentity value -> Just left
    (ExLit (LitInt _ value) _, _) | sameBits leftIdentity value -> Just right
    _ -> Nothing
  where
    -- The literals are 64-bit patterns, so an all-ones word can be written
    -- as -1 or as 2^64 - 1.
    sameBits identity value = fmap low64 identity == Just (low64 value)
    low64 value = value .&. (shiftL 1 64 - 1)

-- | The operations that 'dropIdentityOperand' removes, with the literal
-- that leaves the left operand unchanged when it is on the right, and the
-- literal that leaves the right operand unchanged when it is on the left.
identityOperands :: Map Text (Maybe Integer, Maybe Integer)
identityOperands =
  Map.fromList
    [ ("plusAddr#", (Just 0, Nothing)),
      ("+#", (Just 0, Just 0)),
      ("-#", (Just 0, Nothing)),
      ("*#", (Just 1, Just 1)),
      ("plusWord#", (Just 0, Just 0)),
      ("minusWord#", (Just 0, Nothing)),
      ("timesWord#", (Just 1, Just 1)),
      ("or#", (Just 0, Just 0)),
      ("xor#", (Just 0, Just 0)),
      ("orI#", (Just 0, Just 0)),
      ("xorI#", (Just 0, Just 0)),
      ("and#", (Just allOnes, Just allOnes)),
      ("andI#", (Just allOnes, Just allOnes)),
      ("and64#", (Just allOnes, Just allOnes)),
      ("or64#", (Just 0, Just 0)),
      ("xor64#", (Just 0, Just 0))
    ]
  where
    allOnes = shiftL 1 64 - 1

-- | Remove a pair of 'unsafeCoerce#' calls: @unsafeCoerce# (unsafeCoerce# x)@
-- is one 'unsafeCoerce#' from the type of @x@ to the result type. When the
-- two types are the same, the pair is @x@.
cancelCoercionPair :: TypeEnv -> ForeignCall -> [Type] -> [Expr] -> Maybe Expr
cancelCoercionPair env call types arguments = do
  Prim <- Just (foreignCallConvention call)
  "unsafeCoerce#" <- Just (nameText (foreignCallName call))
  [ExForeignCall inner innerTypes [value]] <- Just arguments
  Prim <- Just (foreignCallConvention inner)
  "unsafeCoerce#" <- Just (nameText (foreignCallName inner))
  [middleRep', resultRep, _, resultType] <- Just types
  [sourceRep, middleRep, sourceType, _] <- Just innerTypes
  -- Only a pair that keeps one runtime representation is removed, so the
  -- rewrite never changes how the value is stored.
  guard (all ((== reduceType env sourceRep) . reduceType env) [middleRep, middleRep', resultRep])
  if reduceType env sourceType == reduceType env resultType
    then Just value
    else Just (ExForeignCall call [sourceRep, resultRep, sourceType, resultType] [value])

-- | Fold the length of a C string literal: @cstringLength# "abc"#@ is
-- @3#@. The length counts the bytes before the first zero byte, as the C
-- function @strlen@ does.
foldStringLength :: TypeEnv -> ForeignCall -> [Type] -> [Expr] -> Maybe Expr
foldStringLength env call types arguments = do
  Prim <- Just (foreignCallConvention call)
  "cstringLength#" <- Just (nameText (foreignCallName call))
  [] <- Just types
  [ExLit (LitAddr _ bytes) _] <- Just arguments
  (resultRep, literalType) <- resultRepresentation 1 (foreignCallType call)
  TyCon rep <- Just (reduceType env resultRep)
  if nameText rep == intRep
    then Just (ExLit (LitInt resultRep (toInteger (ByteString.length (ByteString.takeWhile (/= 0) bytes)))) literalType)
    else Nothing

-- | Write a subtraction from zero as a negation: @0# -# x@ is
-- @negateInt# x@, and @minusWord# 0## (int2Word# x)@ is
-- @int2Word# (negateInt# x)@. Both forms give the same bits for every
-- value, since the arithmetic wraps. The type of @negateInt#@ comes from
-- the call that the rewrite replaces, so the rewrite needs no lookup.
negateBySubtraction :: TypeEnv -> ForeignCall -> [Type] -> [Expr] -> Maybe Expr
negateBySubtraction env call types arguments = do
  Prim <- Just (foreignCallConvention call)
  [] <- Just types
  [ExLit (LitInt _ 0) _, operand] <- Just arguments
  case nameText (foreignCallName call) of
    "-#" -> do
      TyFun _ _ _ unaryType <- Just (foreignCallType call)
      Just (negateInt unaryType operand)
    "minusWord#" -> do
      ExForeignCall conversion [] [value] <- Just operand
      Prim <- Just (foreignCallConvention conversion)
      "int2Word#" <- Just (nameText (foreignCallName conversion))
      TyFun intRepType _ intType _ <- Just (foreignCallType conversion)
      Just (ExForeignCall conversion [] [negateInt (TyFun intRepType intRepType intType intType) value])
    _ -> Nothing
  where
    negateInt unaryType value =
      let negation = call {foreignCallName = (foreignCallName call) {nameText = "negateInt#"}, foreignCallType = unaryType}
       in fromMaybe (ExForeignCall negation [] [value]) (foldForeignCall env negation [] [value])

-- | Each conversion, with the conversion whose result it takes back to the
-- original value.
inverseConversions :: Map Text Text
inverseConversions =
  Map.fromList
    [ ("int2Word#", "word2Int#"),
      ("word2Int#", "int2Word#"),
      ("word8ToInt8#", "int8ToWord8#"),
      ("int8ToWord8#", "word8ToInt8#"),
      ("word16ToInt16#", "int16ToWord16#"),
      ("int16ToWord16#", "word16ToInt16#"),
      ("word32ToInt32#", "int32ToWord32#"),
      ("int32ToWord32#", "word32ToInt32#"),
      ("word64ToInt64#", "int64ToWord64#"),
      ("int64ToWord64#", "word64ToInt64#"),
      ("wordToWord64#", "word64ToWord#"),
      ("word64ToWord#", "wordToWord64#"),
      ("intToInt64#", "int64ToInt#"),
      ("int64ToInt#", "intToInt64#"),
      ("wordToWord8#", "word8ToWord#"),
      ("wordToWord16#", "word16ToWord#"),
      ("wordToWord32#", "word32ToWord#"),
      ("intToInt8#", "int8ToInt#"),
      ("intToInt16#", "int16ToInt#"),
      ("intToInt32#", "int32ToInt#"),
      ("ord#", "chr#"),
      ("chr#", "ord#"),
      ("negateInt#", "negateInt#")
    ]

-- | Fold a System FC primitive call whose arguments are literals. The
-- literal that comes back carries the result representation the call's
-- type names, which has to be the representation the fold produced.
foldLiteralCall :: TypeEnv -> ForeignCall -> [Type] -> [Expr] -> Maybe Expr
foldLiteralCall env call types arguments = do
  Prim <- Just (foreignCallConvention call)
  [] <- Just types
  operands <- mapM literalOperand arguments
  result <- foldPrimitive (nameText (foreignCallName call)) operands
  (resultRep, literalType) <- resultRepresentation (length arguments) (foreignCallType call)
  case result of
    PrimInt rep value -> do
      TyCon name <- Just (reduceType env resultRep)
      if nameText name == rep then Just (ExLit (LitInt resultRep value) literalType) else Nothing
    PrimChar value -> Just (ExLit (LitChar resultRep value) literalType)
  where
    literalOperand expr =
      case expr of
        ExLit (LitInt rep value) _ -> do
          TyCon name <- Just (reduceType env rep)
          Just (PrimInt (nameText name) value)
        ExLit (LitChar _ value) _ -> Just (PrimChar value)
        _ -> Nothing

-- | Whether an expression holds a primitive call whose every argument is
-- a literal. The inliner skips a body that has nothing to inline; this
-- tells it that the body has something to fold.
hasLiteralPrimitiveCall :: Expr -> Bool
hasLiteralPrimitiveCall expr =
  case expr of
    ExVar {} -> False
    ExLit {} -> False
    ExCoercion {} -> False
    ExApp function argument -> hasLiteralPrimitiveCall function || hasLiteralPrimitiveCall argument
    ExTyApp function _ -> hasLiteralPrimitiveCall function
    ExLam _ body -> hasLiteralPrimitiveCall body
    ExTyLam _ body -> hasLiteralPrimitiveCall body
    ExLet bind body -> hasLiteralPrimitiveCall (bindRhs bind) || hasLiteralPrimitiveCall body
    ExRec binds body -> any (hasLiteralPrimitiveCall . bindRhs) binds || hasLiteralPrimitiveCall body
    ExCase scrutinee _ (NE.toList -> alternatives) -> hasLiteralPrimitiveCall scrutinee || any (hasLiteralPrimitiveCall . altRhs) alternatives
    ExAbsurd scrutinee _ -> hasLiteralPrimitiveCall scrutinee
    ExCast body _ -> hasLiteralPrimitiveCall body
    ExPack _ _ payload -> hasLiteralPrimitiveCall payload
    ExUnpack _ _ package body -> hasLiteralPrimitiveCall package || hasLiteralPrimitiveCall body
    ExForeignCall call _ arguments ->
      (foreignCallConvention call == Prim && not (null arguments) && all isLiteral arguments)
        || any hasLiteralPrimitiveCall arguments
  where
    isLiteral argument =
      case argument of
        ExLit {} -> True
        _ -> False

-- | The result representation of a function type applied to the given
-- number of arguments: the result representation of the last arrow.
resultRepresentation :: Int -> Type -> Maybe (Type, Type)
resultRepresentation arity ty =
  case ty of
    TyFun _ resultRep _ result
      | arity == 1 -> Just (resultRep, result)
      | arity > 1 -> resultRepresentation (arity - 1) result
    _ -> Nothing
