{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- wordToInteger keeps its argument: the arity pass reads the arity from the
-- body, and an eta-reduced alias is not inlined after phase 1.

module GHC.Prim.Integer
  ( Integer (..),
    compareInteger#,
    eqInteger#,
    integerAbs,
    integerAdd,
    integerAnd,
    integerBit#,
    integerComplement,
    integerFromLimbs#,
    integerFromMagnitude#,
    integerFromTwoWords#,
    integerFromWord#,
    integerLog2#,
    integerLogBase#,
    integerMul,
    integerNegate,
    integerQuotRem,
    integerRem,
    integerOr,
    integerPopCount#,
    integerQuotRemWord#,
    integerShiftL#,
    integerShiftR#,
    integerSignum,
    integerSub,
    integerTestBit#,
    integerToInt#,
    integerXor,
    magnitudeRemWord#,
    wordLog2#,
    wordToInteger,
  )
where

import GHC.Classes (compareInt#)
import GHC.Prim
  ( Addr#,
    ByteArray#,
    Int#,
    MutableByteArray#,
    RealWorld,
    State#,
    Word#,
    addIntC#,
    addWordC#,
    and#,
    clz#,
    copyAddrToByteArray#,
    copyByteArray#,
    eqWord#,
    indexWordArray#,
    int2Word#,
    ltWord#,
    minusWord#,
    newByteArray#,
    not#,
    or#,
    plusWord#,
    popCnt#,
    quotRemWord2#,
    quotWord#,
    readWordArray#,
    realWorld#,
    reallyUnsafePtrEquality#,
    remWord#,
    shrinkMutableByteArray#,
    sizeofByteArray#,
    subIntC#,
    subWordC#,
    timesWord#,
    timesWord2#,
    uncheckedIShiftRA#,
    uncheckedShiftL#,
    uncheckedShiftRL#,
    unsafeFreezeByteArray#,
    word2Int#,
    writeWordArray#,
    xor#,
    (*#),
    (+#),
    (-#),
    (<#),
    (==#),
  )

-- Magnitudes use canonical, little-endian 64-bit limbs.  Small values stay
-- allocation-free in IS; IP and IN never contain a value representable by IS.
-- | The type of integers with no limit on size. Arithmetic on an @Integer@
-- never wraps around.
data Integer
  = -- | A small integer. The value fits in an @Int#@.
    IS Int#
  | -- | A large positive integer. The array holds its magnitude.
    IP ByteArray#
  | -- | A large negative integer. The array holds its magnitude.
    IN ByteArray#

-- | Add two integers. Two small values add with no array.
integerAdd :: Integer -> Integer -> Integer
integerAdd left@(IS leftInt) right@(IS rightInt) =
  case addIntC# leftInt rightInt of
    (# result, 0# #) -> IS result
    _ -> addLargeIntegers left right
integerAdd left right = addLargeIntegers left right

-- | Subtract the second integer from the first integer. Two small values subtract with no array.
integerSub :: Integer -> Integer -> Integer
integerSub left@(IS leftInt) right@(IS rightInt) =
  case subIntC# leftInt rightInt of
    (# result, 0# #) -> IS result
    _ -> subtractLargeIntegers left right
integerSub left right = subtractLargeIntegers left right

-- | A sum with a large operand or a large result. Operands with
-- magnitudes less than 2^126 add as signed 128-bit values without an
-- array loop.
addLargeIntegers :: Integer -> Integer -> Integer
addLargeIntegers left right =
  case signedLimbs# left of
    (# 1#, leftHigh, leftLow #) ->
      case signedLimbs# right of
        (# 1#, rightHigh, rightLow #) ->
          case addWordC# leftLow rightLow of
            (# low, carry #) -> integerFromSignedLimbs# (plusWord# (plusWord# leftHigh rightHigh) (int2Word# carry)) low
        _ -> addMagnitudeIntegers left right
    _ -> addMagnitudeIntegers left right
{-# NOINLINE addLargeIntegers #-}

-- | A difference with a large operand or a large result. It uses the same
-- signed 128-bit values as 'addLargeIntegers'.
subtractLargeIntegers :: Integer -> Integer -> Integer
subtractLargeIntegers left right =
  case signedLimbs# left of
    (# 1#, leftHigh, leftLow #) ->
      case signedLimbs# right of
        (# 1#, rightHigh, rightLow #) ->
          case subWordC# leftLow rightLow of
            (# low, borrow #) -> integerFromSignedLimbs# (minusWord# (minusWord# leftHigh rightHigh) (int2Word# borrow)) low
        _ -> addMagnitudeIntegers left (integerNegate right)
    _ -> addMagnitudeIntegers left (integerNegate right)
{-# NOINLINE subtractLargeIntegers #-}

addMagnitudeIntegers :: Integer -> Integer -> Integer
addMagnitudeIntegers (IP left) (IP right) = IP (addByteArrays# left right)
addMagnitudeIntegers (IN left) (IN right) = IN (addByteArrays# left right)
addMagnitudeIntegers left right = addMagnitudesWithSigns left right

-- | A value as a signed 128-bit number: a flag, the high limb, and the low
-- limb. The flag is 1 if the magnitude is less than 2^126, and 0 if not.
-- With the flag 1, the sum or the difference of two values does not
-- overflow 128 bits.
signedLimbs# :: Integer -> (# Int#, Word#, Word# #)
signedLimbs# (IS value) = (# 1#, int2Word# (uncheckedIShiftRA# value 63#), int2Word# value #)
signedLimbs# (IP magnitude) = magnitudeLimbs# magnitude
signedLimbs# (IN magnitude) =
  case magnitudeLimbs# magnitude of
    (# fits, high, low #) ->
      case eqWord# low (int2Word# 0#) of
        1# -> (# fits, minusWord# (int2Word# 0#) high, low #)
        _ -> (# fits, not# high, minusWord# (int2Word# 0#) low #)

magnitudeLimbs# :: ByteArray# -> (# Int#, Word#, Word# #)
magnitudeLimbs# magnitude =
  case wordCount# magnitude of
    1# -> (# 1#, int2Word# 0#, indexWordArray# magnitude 0# #)
    2# ->
      let high = indexWordArray# magnitude 1#
       in (# ltWord# high (uncheckedShiftL# (int2Word# 1#) 62#), high, indexWordArray# magnitude 0# #)
    _ -> (# 0#, int2Word# 0#, int2Word# 0# #)

-- | The canonical 'Integer' of a signed 128-bit number.
integerFromSignedLimbs# :: Word# -> Word# -> Integer
integerFromSignedLimbs# high low =
  case eqWord# high (int2Word# (uncheckedIShiftRA# (word2Int# low) 63#)) of
    1# -> IS (word2Int# low)
    _ ->
      case word2Int# high <# 0# of
        0# -> integerFromLimbPair# 1# high low
        _ ->
          case eqWord# low (int2Word# 0#) of
            1# -> integerFromLimbPair# (0# -# 1#) (minusWord# (int2Word# 0#) high) low
            _ -> integerFromLimbPair# (0# -# 1#) (not# high) (minusWord# (int2Word# 0#) low)

-- | A large 'Integer' from a sign and a magnitude of one or two limbs. The
-- caller makes sure that the value is not an 'IS' value.
integerFromLimbPair# :: Int# -> Word# -> Word# -> Integer
integerFromLimbPair# sign high low =
  case eqWord# high (int2Word# 0#) of
    1# -> allocateWordInteger# sign low
    _ -> allocateTwoWordInteger# sign high low

-- | Multiply two integers.
integerMul :: Integer -> Integer -> Integer
integerMul (IS left) (IS right) = multiplySmall# left right
integerMul left right = multiplyLarge left right

multiplySmall# :: Int# -> Int# -> Integer
multiplySmall# 0# _ = IS 0#
multiplySmall# _ 0# = IS 0#
multiplySmall# left right =
  case timesWord2# (absoluteIntWord# left) (absoluteIntWord# right) of
    (# high, low #) ->
      case (left <# 0#) ==# (right <# 0#) of
        1# -> integerFromTwoWords# 1# high low
        _ -> integerFromTwoWords# (0# -# 1#) high low

multiplyLarge :: Integer -> Integer -> Integer
multiplyLarge (IS factor) value = multiplyByInt# value factor
multiplyLarge value (IS factor) = multiplyByInt# value factor
multiplyLarge left right =
  integerFromMagnitude# (signInteger# left *# signInteger# right) (multiplyMagnitudes# (magnitudeBytes# left) (magnitudeBytes# right))

multiplyByInt# :: Integer -> Int# -> Integer
multiplyByInt# _ 0# = IS 0#
multiplyByInt# value 1# = value
multiplyByInt# value factor =
  case factor ==# (0# -# 1#) of
    1# -> integerNegate value
    _ ->
      case factor <# 0# of
        1# -> integerFromMagnitude# (0# -# signInteger# value) (multiplyMagnitudeByWord# (magnitudeBytes# value) (absoluteIntWord# factor))
        _ -> integerFromMagnitude# (signInteger# value) (multiplyMagnitudeByWord# (magnitudeBytes# value) (int2Word# factor))

-- | The product of a magnitude and a factor that is not zero. The top limb
-- has a bits and the factor has b bits. The top limb of the product is
-- less than 2^(a + b), because the carry into it is less than the factor.
-- Thus the product has no carry limb when a + b is 64 or less, and the
-- result needs no trim.
multiplyMagnitudeByWord# :: ByteArray# -> Word# -> ByteArray#
multiplyMagnitudeByWord# magnitude factor =
  let count = wordCount# magnitude
      spareBits = word2Int# (clz# (indexWordArray# magnitude (count -# 1#))) +# word2Int# (clz# factor)
   in case spareBits <# 64# of
        0# ->
          case newByteArray# (count *# 8#) realWorld# of
            (# state, mutable #) ->
              case aihcLimbsMul# mutable 0# magnitude 0# count factor state of
                (# state1, _ #) ->
                  case unsafeFreezeByteArray# mutable state1 of
                    (# _, product #) -> product
        _ ->
          case newByteArray# ((count +# 1#) *# 8#) realWorld# of
            (# state, mutable #) ->
              case aihcLimbsMul# mutable 0# magnitude 0# count factor state of
                (# state1, carry #) ->
                  case eqWord# carry 0## of
                    1# -> freezeTrimmed# mutable count state1
                    _ ->
                      case writeWordArray# mutable count carry state1 of
                        state2 -> freezeTrimmed# mutable (count +# 1#) state2

-- | The limb kernels of the runtime (aihc_limbs.c). Each kernel takes the
-- destination array and its limb index, the source array and its limb
-- index, the limb count, and the multiplier limb. It gives the limb that
-- does not fit in the destination range. aihcLimbsMul# sets the range to
-- the product, and aihcLimbsMulAdd# adds the product to it.
foreign import prim aihcLimbsMul# :: MutableByteArray# s -> Int# -> ByteArray# -> Int# -> Int# -> Word# -> State# s -> (# State# s, Word# #)

foreign import prim aihcLimbsMulAdd# :: MutableByteArray# s -> Int# -> ByteArray# -> Int# -> Int# -> Word# -> State# s -> (# State# s, Word# #)

-- | Negate an integer. The result has the canonical form.
integerNegate :: Integer -> Integer
integerNegate (IP magnitude) = negatePositiveMagnitude# magnitude
integerNegate (IN magnitude) = IP magnitude
integerNegate (IS value) =
  case subIntC# 0# value of
    (# result, 0# #) -> IS result
    _ -> negatedMinimumInt

-- | The negation of an 'IP' magnitude. The magnitude 2^63 becomes the
-- minimum 'Int#', because the canonical form of that value is 'IS'.
negatePositiveMagnitude# :: ByteArray# -> Integer
negatePositiveMagnitude# magnitude =
  case wordCount# magnitude of
    1# ->
      let word = indexWordArray# magnitude 0#
       in case eqWord# word (uncheckedShiftL# (int2Word# 1#) 63#) of
            1# -> IS (word2Int# word)
            _ -> IN magnitude
    _ -> IN magnitude
{-# NOINLINE negatePositiveMagnitude# #-}

-- | The negation of the minimum 'Int#'. It is the only 'IS' value whose
-- negation is not an 'IS' value. A constant keeps the inlined negation small.
negatedMinimumInt :: Integer
negatedMinimumInt = allocateWordInteger# 1# (uncheckedShiftL# (int2Word# 1#) 63#)
{-# NOINLINE negatedMinimumInt #-}

-- | Get the absolute value of an integer.
integerAbs :: Integer -> Integer
integerAbs (IN magnitude) = IP magnitude
integerAbs value@(IS small) =
  case small <# 0# of
    0# -> value
    _ -> integerNegate value
integerAbs value = value

-- | Get the sign of an integer as an integer.
-- The result is -1, 0 or 1.
integerSignum :: Integer -> Integer
integerSignum value = IS (signInteger# value)

-- | Do a bitwise AND of two integers.
-- A negative value acts as an infinite two's complement number.
integerAnd :: Integer -> Integer -> Integer
integerAnd (IS 0#) _ = IS 0#
integerAnd (IS left) (IS right) = IS (word2Int# (and# (int2Word# left) (int2Word# right)))
integerAnd left right = integerAndLarge left right

integerAndLarge :: Integer -> Integer -> Integer
integerAndLarge left right =
  case signInteger# left of
    1# ->
      case signInteger# right of
        1# -> positiveBitwise# 0# left right
        0# -> IS 0#
        _ -> positiveAndNot left (integerPredecessorMagnitude right)
    0# -> IS 0#
    _ ->
      case signInteger# right of
        1# -> positiveAndNot right (integerPredecessorMagnitude left)
        0# -> IS 0#
        _ -> negativeFromComplement (positiveBitwise# 1# (integerPredecessorMagnitude left) (integerPredecessorMagnitude right))

-- | Do a bitwise OR of two integers.
-- A negative value acts as an infinite two's complement number.
integerOr :: Integer -> Integer -> Integer
integerOr (IS left) (IS right) = IS (word2Int# (or# (int2Word# left) (int2Word# right)))
integerOr left right =
  case signInteger# left of
    1# ->
      case signInteger# right of
        1# -> positiveBitwise# 1# left right
        0# -> left
        _ -> negativeFromComplement (positiveAndNot (integerPredecessorMagnitude right) left)
    0# -> right
    _ ->
      case signInteger# right of
        1# -> negativeFromComplement (positiveAndNot (integerPredecessorMagnitude left) right)
        0# -> left
        _ -> negativeFromComplement (positiveBitwise# 0# (integerPredecessorMagnitude left) (integerPredecessorMagnitude right))

-- | Do a bitwise exclusive OR of two integers.
-- A negative value acts as an infinite two's complement number.
integerXor :: Integer -> Integer -> Integer
integerXor (IS left) (IS right) = IS (word2Int# (xor# (int2Word# left) (int2Word# right)))
integerXor left right =
  case signInteger# left of
    1# ->
      case signInteger# right of
        1# -> positiveBitwise# 2# left right
        0# -> left
        _ -> negativeFromComplement (positiveBitwise# 2# left (integerPredecessorMagnitude right))
    0# -> right
    _ ->
      case signInteger# right of
        1# -> negativeFromComplement (positiveBitwise# 2# (integerPredecessorMagnitude left) right)
        0# -> left
        _ -> positiveBitwise# 2# (integerPredecessorMagnitude left) (integerPredecessorMagnitude right)

-- | Do a bitwise complement of an integer.
-- The result is the negation of the value, minus 1.
integerComplement :: Integer -> Integer
integerComplement (IS value) = IS (word2Int# (not# (int2Word# value)))
integerComplement value = integerSub (integerNegate value) (IS 1#)

-- | Make the integer with only the given bit set.
-- A negative bit number gives 0.
integerBit# :: Int# -> Integer
integerBit# amount =
  case amount <# 0# of
    1# -> IS 0#
    _ -> integerShiftL# (IS 1#) amount

-- | Test one bit of an integer. The result is 1 if the bit is set.
-- Otherwise, it is 0. A negative bit number gives 0.
integerTestBit# :: Integer -> Int# -> Int#
integerTestBit# value amount =
  case amount <# 0# of
    1# -> 0#
    _ ->
      case signInteger# value <# 0# of
        1# ->
          case testMagnitudeBit# (integerPredecessorMagnitude value) amount of
            0# -> 1#
            _ -> 0#
        _ -> testMagnitudeBit# value amount

-- | Shift an integer left by a number of bits.
-- A negative amount shifts right by the negated amount.
integerShiftL# :: Integer -> Int# -> Integer
integerShiftL# value 0# = value
integerShiftL# value amount =
  case amount <# 0# of
    1# -> integerShiftR# value (negatedShiftAmount# amount)
    _ ->
      case signInteger# value of
        0# -> IS 0#
        sign -> integerFromMagnitude# sign (shiftMagnitudeL# value amount)

-- | Shift an integer right by a number of bits.
-- The shift keeps the sign and rounds toward negative infinity.
-- A negative amount shifts left by the negated amount.
integerShiftR# :: Integer -> Int# -> Integer
integerShiftR# value 0# = value
integerShiftR# value@(IS small) amount =
  case amount <# 0# of
    1# -> integerShiftL# value (negatedShiftAmount# amount)
    _ ->
      case amount <# 64# of
        1# -> IS (uncheckedIShiftRA# small amount)
        _ ->
          case small <# 0# of
            1# -> IS (0# -# 1#)
            _ -> IS 0#
integerShiftR# value amount =
  case amount <# 0# of
    1# -> integerShiftL# value (negatedShiftAmount# amount)
    _ ->
      case signInteger# value of
        0# -> IS 0#
        1# -> integerFromMagnitude# 1# (shiftMagnitudeR# value amount)
        _ -> negativeFromComplement (integerFromMagnitude# 1# (shiftMagnitudeR# (integerPredecessorMagnitude value) amount))

-- | Negate a negative shift amount. The negation of the smallest 'Int#' does
-- not fit, so the result is the largest 'Int#'. A shift right by that amount
-- gives the same result as a shift right by the negation.
negatedShiftAmount# :: Int# -> Int#
negatedShiftAmount# amount =
  case 0# -# amount of
    negated ->
      case negated <# 0# of
        1# -> 9223372036854775807#
        _ -> negated

-- | Count the set bits of an integer.
-- For a negative value, the result is the negated count of the set bits of its magnitude.
integerPopCount# :: Integer -> Int#
integerPopCount# (IS small) =
  let count = word2Int# (popCnt# (absoluteIntWord# small))
   in case small <# 0# of
        1# -> 0# -# count
        _ -> count
integerPopCount# (IP magnitude) = popCountMagnitude# magnitude (wordCount# magnitude) 0# 0#
integerPopCount# (IN magnitude) = 0# -# popCountMagnitude# magnitude (wordCount# magnitude) 0# 0#

integerPredecessorMagnitude :: Integer -> Integer
integerPredecessorMagnitude value = integerSub (integerAbs value) (IS 1#)

negativeFromComplement :: Integer -> Integer
negativeFromComplement value = integerNegate (integerAdd value (IS 1#))

positiveBitwise# :: Int# -> Integer -> Integer -> Integer
positiveBitwise# operation left right =
  let leftBytes = magnitudeBytes# left
      rightBytes = magnitudeBytes# right
      leftSize = wordCount# leftBytes
      rightSize = wordCount# rightBytes
      count = bitwiseSize# operation leftSize rightSize
   in case newByteArray# (count *# 8#) realWorld# of
        (# state, mutable #) ->
          case writeBitwiseWords# operation leftBytes rightBytes leftSize rightSize mutable count 0# state of
            (# state1, _ #) ->
              case trimMagnitudeWords# mutable (count -# 1#) state1 of
                (# state2, used #) -> integerFromMagnitude# 1# (freezeTrimmed# mutable used state2)

bitwiseSize# :: Int# -> Int# -> Int# -> Int#
bitwiseSize# 0# leftSize rightSize = minInt# leftSize rightSize
bitwiseSize# _ leftSize rightSize = maxInt# leftSize rightSize

positiveAndNot :: Integer -> Integer -> Integer
positiveAndNot left right =
  let leftBytes = magnitudeBytes# left
      rightBytes = magnitudeBytes# right
      count = wordCount# leftBytes
      rightSize = wordCount# rightBytes
   in case newByteArray# (count *# 8#) realWorld# of
        (# state, mutable #) ->
          case writeAndNotWords# leftBytes rightBytes rightSize mutable count 0# state of
            (# state1, _ #) ->
              case trimMagnitudeWords# mutable (count -# 1#) state1 of
                (# state2, used #) -> integerFromMagnitude# 1# (freezeTrimmed# mutable used state2)

writeBitwiseWords# :: Int# -> ByteArray# -> ByteArray# -> Int# -> Int# -> MutableByteArray# RealWorld -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
writeBitwiseWords# operation left right leftSize rightSize mutable count index state =
  case index ==# count of
    1# -> (# state, index #)
    _ ->
      let result = bitwiseWord# operation (byteArrayWordOrZero# left leftSize index) (byteArrayWordOrZero# right rightSize index)
       in case writeWordArray# mutable index result state of
            state1 -> writeBitwiseWords# operation left right leftSize rightSize mutable count (index +# 1#) state1

writeAndNotWords# :: ByteArray# -> ByteArray# -> Int# -> MutableByteArray# RealWorld -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
writeAndNotWords# left right rightSize mutable count index state =
  case index ==# count of
    1# -> (# state, index #)
    _ ->
      let result = and# (indexWordArray# left index) (not# (byteArrayWordOrZero# right rightSize index))
       in case writeWordArray# mutable index result state of
            state1 -> writeAndNotWords# left right rightSize mutable count (index +# 1#) state1

bitwiseWord# :: Int# -> Word# -> Word# -> Word#
bitwiseWord# 0# left right = and# left right
bitwiseWord# 1# left right = or# left right
bitwiseWord# _ left right = xor# left right

splitBitIndex# :: Int# -> (# Int#, Int# #)
splitBitIndex# amount =
  (# word2Int# (uncheckedShiftRL# (int2Word# amount) 6#), word2Int# (and# (int2Word# amount) (int2Word# 63#)) #)

testMagnitudeBit# :: Integer -> Int# -> Int#
testMagnitudeBit# value amount =
  case splitBitIndex# amount of
    (# wordIndex, bitIndex #) ->
      case wordIndex <# magnitudeSize# value of
        1# ->
          case eqWord# (and# (magnitudeWord# value wordIndex) (uncheckedShiftL# (int2Word# 1#) bitIndex)) (int2Word# 0#) of
            1# -> 0#
            _ -> 1#
        _ -> 0#

shiftMagnitudeL# :: Integer -> Int# -> ByteArray#
shiftMagnitudeL# value amount =
  let magnitude = magnitudeBytes# value
      count = wordCount# magnitude
   in case splitBitIndex# amount of
        (# wordShift, bitShift #) ->
          let resultSize = ((count +# wordShift) +# 1#)
           in case newByteArray# (resultSize *# 8#) realWorld# of
                (# state, mutable #) ->
                  case zeroMagnitudeWords# mutable wordShift 0# state of
                    (# state1, _ #) ->
                      case writeShiftedLeftWords# magnitude count mutable wordShift bitShift 0# (int2Word# 0#) state1 of
                        (# state2, used #) -> freezeTrimmed# mutable used state2

writeShiftedLeftWords# :: ByteArray# -> Int# -> MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> Word# -> State# RealWorld -> (# State# RealWorld, Int# #)
writeShiftedLeftWords# magnitude count mutable wordShift bitShift index carry state =
  case index ==# count of
    1# ->
      case eqWord# carry (int2Word# 0#) of
        1# -> (# state, wordShift +# index #)
        _ ->
          case writeWordArray# mutable (wordShift +# index) carry state of
            state1 -> (# state1, (wordShift +# index) +# 1# #)
    _ ->
      case shiftedLeftWord# (indexWordArray# magnitude index) bitShift carry of
        (# result, nextCarry #) ->
          case writeWordArray# mutable (wordShift +# index) result state of
            state1 -> writeShiftedLeftWords# magnitude count mutable wordShift bitShift (index +# 1#) nextCarry state1

shiftedLeftWord# :: Word# -> Int# -> Word# -> (# Word#, Word# #)
shiftedLeftWord# word 0# _ = (# word, int2Word# 0# #)
shiftedLeftWord# word bitShift carry =
  (# or# (uncheckedShiftL# word bitShift) carry, uncheckedShiftRL# word (64# -# bitShift) #)

shiftMagnitudeR# :: Integer -> Int# -> ByteArray#
shiftMagnitudeR# value amount =
  let magnitude = magnitudeBytes# value
      count = wordCount# magnitude
   in case splitBitIndex# amount of
        (# wordShift, bitShift #) ->
          case wordShift <# count of
            0# -> emptyMagnitude# 0#
            _ ->
              let resultSize = (count -# wordShift)
               in case newByteArray# (resultSize *# 8#) realWorld# of
                    (# state, mutable #) ->
                      case writeShiftedRightWords# magnitude count mutable wordShift bitShift resultSize 0# state of
                        (# state1, _ #) ->
                          case trimMagnitudeWords# mutable (resultSize -# 1#) state1 of
                            (# state2, used #) -> freezeTrimmed# mutable used state2

writeShiftedRightWords# :: ByteArray# -> Int# -> MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
writeShiftedRightWords# magnitude count mutable wordShift bitShift resultSize index state =
  case index ==# resultSize of
    1# -> (# state, index #)
    _ ->
      let result = shiftedRightWord# magnitude count (wordShift +# index) bitShift
       in case writeWordArray# mutable index result state of
            state1 -> writeShiftedRightWords# magnitude count mutable wordShift bitShift resultSize (index +# 1#) state1

shiftedRightWord# :: ByteArray# -> Int# -> Int# -> Int# -> Word#
shiftedRightWord# magnitude _ sourceIndex 0# = indexWordArray# magnitude sourceIndex
shiftedRightWord# magnitude count sourceIndex bitShift =
  or#
    (uncheckedShiftRL# (indexWordArray# magnitude sourceIndex) bitShift)
    (uncheckedShiftL# (byteArrayWordOrZero# magnitude count (sourceIndex +# 1#)) (64# -# bitShift))

emptyMagnitude# :: Int# -> ByteArray#
emptyMagnitude# size =
  case newByteArray# size realWorld# of
    (# state, mutable #) ->
      case unsafeFreezeByteArray# mutable state of
        (# _, magnitude #) -> magnitude

popCountMagnitude# :: ByteArray# -> Int# -> Int# -> Int# -> Int#
popCountMagnitude# magnitude count index total =
  case index ==# count of
    1# -> total
    _ -> popCountMagnitude# magnitude count (index +# 1#) (total +# word2Int# (popCnt# (indexWordArray# magnitude index)))

-- | Convert an integer to an Int#.
-- A value that is too large keeps only its low 64 bits.
integerToInt# :: Integer -> Int#
integerToInt# (IS value) = value
integerToInt# (IP magnitude) = word2Int# (indexWordArray# magnitude 0#)
integerToInt# (IN magnitude) = 0# -# word2Int# (indexWordArray# magnitude 0#)
-- GHC keeps integerToInt# as a call, thus the conversion rules can match it.
-- For example, the rule for wordToInteger removes the large Integer
-- branch from fromIntegral :: Word64 -> Word8. The rule below is GHC's
-- "Int# -> Integer -> Int#" rule. It removes a small Integer before phase 1.
{-# NOINLINE [0] integerToInt# #-}

{-# RULES
"integerToInt#/IS" forall x. integerToInt# (IS x) = x
  #-}

-- The low word of an 'Integer' that a sign and a magnitude make. A large
-- literal is such an 'Integer', thus @fromInteger@ of a large literal at a
-- word type needs no allocation.
{-# RULES
"integerToInt#/integerFromWord#" forall sign word. integerToInt# (integerFromWord# sign word) = signedWordToInt# sign word
"integerToInt#/integerFromLargeWord#" forall sign word. integerToInt# (integerFromLargeWord# sign word) = signedWordToInt# sign word
  #-}

-- | The low word of the 'Integer' with a sign and a magnitude. The sign 1
-- is positive, and each other sign is negative.
signedWordToInt# :: Int# -> Word# -> Int#
signedWordToInt# sign word =
  case sign of
    1# -> word2Int# word
    _ -> 0# -# word2Int# word

-- | The 'Integer' of a word. The small-value path is inline, and the large
-- Integer allocation is a call.
wordToInteger :: Word# -> Integer
wordToInteger value = integerFromWord# 1# value
-- The rule is GHC's "Word# -> Integer -> Int#" rule. It removes the large
-- Integer branch from a conversion such as fromIntegral :: Word64 -> Word8.
-- The rule cannot match after the inliner copies the body, thus the inliner
-- must keep the call until phase 1. GHC.Num.Natural has a rule for the
-- conversion to 'Natural' too.
{-# NOINLINE [0] wordToInteger #-}

{-# RULES
"integerToInt#/wordToInteger" forall x. integerToInt# (wordToInteger x) = word2Int# x
  #-}

-- | The base 2 logarithm of a 'Word#', rounded down.  @wordLog2# 0##@ is
-- @-1@ read as an 'Int#'.
wordLog2# :: Word# -> Word#
wordLog2# value = minusWord# (int2Word# 63#) (clz# value)

-- | The base 2 logarithm of a positive 'Integer', rounded down.  The
-- magnitude is canonical, so only its most significant limb matters.
integerLog2# :: Integer -> Word#
integerLog2# value =
  case magnitudeSize# value of
    0# -> wordLog2# (int2Word# 0#)
    wordCount ->
      let top = (wordCount -# 1#)
       in plusWord#
            (wordLog2# (magnitudeWord# value top))
            (int2Word# (top *# 64#))

-- | The logarithm of a positive 'Integer' to a base greater than one,
-- rounded down.  Other arguments give a meaningless result.
integerLogBase# :: Integer -> Integer -> Word#
integerLogBase# base value =
  case eqInteger# base (IS 2#) of
    1# -> integerLog2# value
    _ ->
      case logBaseStep# value base of
        (# _, exponent #) -> exponent

-- | @logBaseStep# m pw@ divides @m@ by the largest power of @pw@ below it,
-- returning the remaining quotient and how many times @pw@ went into @m@.
logBaseStep# :: Integer -> Integer -> (# Integer, Word# #)
logBaseStep# value power =
  case compareInteger# value power <# 0# of
    1# -> (# value, int2Word# 0# #)
    _ ->
      case logBaseStep# value (integerMul power power) of
        (# rest, exponent #) ->
          let doubled = timesWord# exponent (int2Word# 2#)
           in case compareInteger# rest power <# 0# of
                1# -> (# rest, doubled #)
                _ ->
                  case integerQuotRem rest power of
                    (quotient, _) -> (# quotient, plusWord# doubled (int2Word# 1#) #)

-- | Divide the first integer by the second integer.
-- Return the quotient and the remainder. The quotient rounds toward zero.
-- The remainder has the sign of the numerator.
integerQuotRem :: Integer -> Integer -> (Integer, Integer)
integerQuotRem numerator denominator =
  case signInteger# denominator of
    0# -> integerDivisionByZero
    denominatorSign ->
      case signInteger# numerator of
        0# -> (IS 0#, IS 0#)
        numeratorSign ->
          case positiveQuotRem (integerAbs numerator) (integerAbs denominator) of
            (quotient, remainder) ->
              case numeratorSign ==# denominatorSign of
                1# -> (quotient, signedRemainder numeratorSign remainder)
                _ -> (integerNegate quotient, signedRemainder numeratorSign remainder)

signedRemainder :: Int# -> Integer -> Integer
signedRemainder 1# remainder = remainder
signedRemainder _ remainder = integerNegate remainder

positiveQuotRem :: Integer -> Integer -> (Integer, Integer)
positiveQuotRem dividend divisor =
  case compareMagnitudes# dividend divisor of
    0# -> (IS 1#, IS 0#)
    1# ->
      case magnitudeSize# divisor of
        1# ->
          case integerQuotRemWord# dividend (magnitudeWord# divisor 0#) of
            (# quotient, remainder #) -> (quotient, integerFromWord# 1# remainder)
        _ ->
          case divideByteArrays# (magnitudeBytes# dividend) (magnitudeBytes# divisor) 1# of
            (# quotient, remainder #) -> (integerFromMagnitude# 1# quotient, integerFromMagnitude# 1# remainder)
    _ -> (IS 0#, dividend)

-- | Get the remainder of the division of two integers.
-- The quotient rounds toward zero.
integerRem :: Integer -> Integer -> Integer
integerRem (IP magnitude) (IS denominator) =
  case denominator of
    0# -> integerDivisionByZero
    _ -> IS (word2Int# (magnitudeRemWord# magnitude (absoluteIntWord# denominator)))
integerRem (IN magnitude) (IS denominator) =
  case denominator of
    0# -> integerDivisionByZero
    _ -> IS (0# -# word2Int# (magnitudeRemWord# magnitude (absoluteIntWord# denominator)))
integerRem numerator denominator =
  case signInteger# denominator of
    0# -> integerDivisionByZero
    _ ->
      case compareMagnitudes# numerator denominator of
        0# -> IS 0#
        1# -> signedRemainder (signInteger# numerator) (positiveRemainder numerator denominator)
        _ -> numerator

-- | Divide the magnitudes of two integers without a quotient array.
-- The result is the remainder of the magnitudes. It is not negative.
positiveRemainder :: Integer -> Integer -> Integer
positiveRemainder dividend divisor =
  case magnitudeSize# divisor of
    1# -> integerFromWord# 1# (integerRemWord# dividend (magnitudeWord# divisor 0#))
    _ ->
      case divideByteArrays# (magnitudeBytes# dividend) (magnitudeBytes# divisor) 0# of
        (# _, remainder #) -> integerFromMagnitude# 1# remainder

integerRemWord# :: Integer -> Word# -> Word#
integerRemWord# (IS small) divisor =
  case quotRemWord2# 0## (absoluteIntWord# small) divisor of
    (# _, remainder #) -> remainder
integerRemWord# (IP magnitude) divisor = magnitudeRemWord# magnitude divisor
integerRemWord# (IN magnitude) divisor = magnitudeRemWord# magnitude divisor

-- | The remainder of a magnitude and a nonzero divisor word. One or two
-- limbs use division instructions. More limbs use one reciprocal of the
-- normalized divisor and no division in the loop.
magnitudeRemWord# :: ByteArray# -> Word# -> Word#
magnitudeRemWord# magnitude divisor =
  case wordCount# magnitude of
    1# -> remWord# (indexWordArray# magnitude 0#) divisor
    2# ->
      case quotRemWord2# (remWord# (indexWordArray# magnitude 1#) divisor) (indexWordArray# magnitude 0#) divisor of
        (# _, remainder #) -> remainder
    size ->
      let shift = word2Int# (clz# divisor)
          normalized = uncheckedShiftL# divisor shift
       in case quotRemWord2# (not# normalized) (not# 0##) normalized of
            (# inverse, _ #) ->
              let top = size -# 1#
               in uncheckedShiftRL# (remainderWords# magnitude shift normalized inverse top (shiftedOutBits# shift (indexWordArray# magnitude top))) shift

-- | Divide the magnitude shifted left by shift. The limb at index gets
-- the high bits of the limb below it. The remainder is less than the
-- normalized divisor.
remainderWords# :: ByteArray# -> Int# -> Word# -> Word# -> Int# -> Word# -> Word#
remainderWords# magnitude shift normalized inverse index remainder =
  let limb = uncheckedShiftL# (indexWordArray# magnitude index) shift
   in case index of
        0# -> remainderTwoByOne# normalized inverse remainder limb
        _ ->
          let next = or# limb (shiftedOutBits# shift (indexWordArray# magnitude (index -# 1#)))
           in remainderWords# magnitude shift normalized inverse (index -# 1#) (remainderTwoByOne# normalized inverse remainder next)

-- | The bits that a left shift by shift moves out of the word. Two
-- shifts make a zero shift give zero.
shiftedOutBits# :: Int# -> Word# -> Word#
shiftedOutBits# shift word = uncheckedShiftRL# (uncheckedShiftRL# word 1#) (63# -# shift)

-- | The remainder of (high, low) and a normalized divisor with its
-- reciprocal (Moller and Granlund, 2011). The caller makes sure that
-- high is less than the divisor.
remainderTwoByOne# :: Word# -> Word# -> Word# -> Word# -> Word#
remainderTwoByOne# normalized inverse high low =
  case timesWord2# inverse high of
    (# productHigh, productLow #) ->
      case addWordC# productLow low of
        (# fraction, carry #) ->
          let estimate = plusWord# (plusWord# productHigh high) (plusWord# 1## (int2Word# carry))
              remainder = minusWord# low (timesWord# estimate normalized)
              -- The first correction occurs for about half of the
              -- inputs. A mask in place of a branch prevents a
              -- misprediction of the branch.
              mask = minusWord# 0## (int2Word# (ltWord# fraction remainder))
              adjusted = plusWord# remainder (and# mask normalized)
           in case ltWord# adjusted normalized of
                1# -> adjusted
                _ -> minusWord# adjusted normalized

-- | Normalize the divisor, then divide one limb at a time. Each step
-- changes the dividend scratch array in place. A remainder needs no
-- quotient array. The first result is unused when wantQuotient is zero.
divideByteArrays# :: ByteArray# -> ByteArray# -> Int# -> (# ByteArray#, ByteArray# #)
divideByteArrays# dividend divisor wantQuotient =
  let dividendSize = wordCount# dividend
      divisorSize = wordCount# divisor
      shift = word2Int# (clz# (indexWordArray# divisor (divisorSize -# 1#)))
   in case newByteArray# (divisorSize *# 8#) realWorld# of
        (# state, divisorScratch #) ->
          case normalizeDivisionWords# divisor divisorScratch divisorSize shift state of
            (# state1, _ #) ->
              case unsafeFreezeByteArray# divisorScratch state1 of
                (# state2, normalizedDivisor #) ->
                  case newByteArray# ((dividendSize +# 1#) *# 8#) state2 of
                    (# state3, dividendScratch #) ->
                      case normalizeDivisionWords# dividend dividendScratch dividendSize shift state3 of
                        (# state4, high #) ->
                          case writeWordArray# dividendScratch dividendSize high state4 of
                            state5 ->
                              case wantQuotient of
                                0# -> finishLimbDivision# normalizedDivisor dividendScratch dividendScratch dividendSize divisorSize shift 0# state5
                                _ ->
                                  case newByteArray# ((dividendSize -# divisorSize +# 1#) *# 8#) state5 of
                                    (# state6, quotient #) -> finishLimbDivision# normalizedDivisor dividendScratch quotient dividendSize divisorSize shift 1# state6

normalizeDivisionWords# :: ByteArray# -> MutableByteArray# RealWorld -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Word# #)
normalizeDivisionWords# source target count shift state =
  case shift of
    0# ->
      case copyByteArray# source 0# target 0# (count *# 8#) state of
        state1 -> (# state1, 0## #)
    _ -> shiftDivisionWords# source target count shift 0# 0## state

shiftDivisionWords# :: ByteArray# -> MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> Word# -> State# RealWorld -> (# State# RealWorld, Word# #)
shiftDivisionWords# source target count shift index carry state =
  case index ==# count of
    1# -> (# state, carry #)
    _ ->
      let word = indexWordArray# source index
          result = or# (uncheckedShiftL# word shift) carry
          next = uncheckedShiftRL# word (64# -# shift)
       in case writeWordArray# target index result state of
            state1 -> shiftDivisionWords# source target count shift (index +# 1#) next state1

finishLimbDivision# :: ByteArray# -> MutableByteArray# RealWorld -> MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> Int# -> State# RealWorld -> (# ByteArray#, ByteArray# #)
finishLimbDivision# divisor dividend quotient dividendSize divisorSize shift wantQuotient state =
  let top = indexWordArray# divisor (divisorSize -# 1#)
      second = indexWordArray# divisor (divisorSize -# 2#)
   in case aihcLimbsDivide# quotient dividend (dividendSize -# divisorSize) divisor divisorSize (reciprocalTwoLimbs# top second) wantQuotient state of
        state1 ->
          case unnormalizeRemainder# dividend divisorSize shift 0# state1 of
            state2 ->
              case trimMagnitudeWords# dividend (divisorSize -# 1#) state2 of
                (# state3, used #) ->
                  case shrinkMutableByteArray# dividend (used *# 8#) state3 of
                    state4 ->
                      case unsafeFreezeByteArray# dividend state4 of
                        (# state5, remainder #) ->
                          case wantQuotient of
                            0# -> (# divisor, remainder #)
                            _ ->
                              case trimMagnitudeWords# quotient (dividendSize -# divisorSize) state5 of
                                (# state6, quotientUsed #) -> (# freezeTrimmed# quotient quotientUsed state6, remainder #)

-- | The schoolbook division of the runtime (aihc_limbs_divide). It takes
-- the quotient array, the normalized dividend, the index of the highest
-- quotient limb, the normalized divisor, the divisor size, the reciprocal
-- of the two top divisor limbs, and the quotient flag. The dividend has
-- the size of the divisor plus the quotient limbs. The highest limbs of
-- the dividend must be less than the divisor. At the end, the low limbs of
-- the dividend are the remainder and the limbs above it are zero. If the
-- flag is not zero, the kernel writes the quotient limbs.
foreign import prim aihcLimbsDivide# :: MutableByteArray# s -> MutableByteArray# s -> Int# -> ByteArray# -> Int# -> Word# -> Int# -> State# s -> State# s

-- | The reciprocal of a normalized two-limb divisor: the floor of
-- (2^192 - 1) / (top * 2^64 + second), minus 2^64.
reciprocalTwoLimbs# :: Word# -> Word# -> Word#
reciprocalTwoLimbs# top second =
  case quotRemWord2# (not# top) (not# 0##) top of
    (# inverse, _ #) ->
      let product = plusWord# (timesWord# top inverse) second
       in case ltWord# product second of
            0# -> adjustReciprocal# top second inverse product
            _ ->
              case ltWord# product top of
                0# -> adjustReciprocal# top second (minusWord# inverse 2##) (minusWord# (minusWord# product top) top)
                _ -> adjustReciprocal# top second (minusWord# inverse 1##) (minusWord# product top)

adjustReciprocal# :: Word# -> Word# -> Word# -> Word# -> Word#
adjustReciprocal# top second inverse product =
  case timesWord2# inverse second of
    (# high, low #) ->
      let sum = plusWord# product high
       in case ltWord# sum high of
            0# -> inverse
            _ ->
              case ltWord# sum top of
                1# -> minusWord# inverse 1##
                _ ->
                  case ltWord# top sum of
                    1# -> minusWord# inverse 2##
                    _ ->
                      case ltWord# low second of
                        1# -> minusWord# inverse 1##
                        _ -> minusWord# inverse 2##

unnormalizeRemainder# :: MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
unnormalizeRemainder# magnitude count shift index state =
  case shift of
    0# -> state
    _ ->
      case index ==# count of
        1# -> state
        _ ->
          case readWordArray# magnitude index state of
            (# state1, low #) ->
              case readWordArray# magnitude (index +# 1#) state1 of
                (# state2, high #) ->
                  let result = or# (uncheckedShiftRL# low shift) (uncheckedShiftL# high (64# -# shift))
                   in case writeWordArray# magnitude index result state2 of
                        state3 -> unnormalizeRemainder# magnitude count shift (index +# 1#) state3

integerDivisionByZero :: a
integerDivisionByZero = integerDivisionByZero

-- | Divide an integer by a word.
-- Return the quotient as an integer and the remainder as a word.
-- The quotient rounds toward zero.
integerQuotRemWord# :: Integer -> Word# -> (# Integer, Word# #)
integerQuotRemWord# (IS 0#) _ = (# IS 0#, int2Word# 0# #)
integerQuotRemWord# value@(IS small) divisor =
  case quotRemWord2# (int2Word# 0#) (absoluteIntWord# small) divisor of
    (# quotient, remainder #) -> (# integerFromWord# (signInteger# value) quotient, remainder #)
integerQuotRemWord# (IP magnitude) divisor = divideByteArrayByWord# 1# magnitude divisor
integerQuotRemWord# (IN magnitude) divisor = divideByteArrayByWord# (0# -# 1#) magnitude divisor

divideByteArrayByWord# :: Int# -> ByteArray# -> Word# -> (# Integer, Word# #)
divideByteArrayByWord# sign magnitude divisor =
  let count = wordCount# magnitude
   in case newByteArray# (count *# 8#) realWorld# of
        (# state, mutable #) ->
          case divideMagnitudeByWord# magnitude divisor mutable (count -# 1#) (int2Word# 0#) state of
            (# state1, remainder #) ->
              case trimMagnitudeWords# mutable (count -# 1#) state1 of
                (# state2, used #) -> (# integerFromMagnitude# sign (freezeTrimmed# mutable used state2), remainder #)

divideMagnitudeByWord# :: ByteArray# -> Word# -> MutableByteArray# RealWorld -> Int# -> Word# -> State# RealWorld -> (# State# RealWorld, Word# #)
divideMagnitudeByWord# magnitude divisor mutable index remainder state =
  case index <# 0# of
    1# -> (# state, remainder #)
    _ ->
      case quotRemWord2# remainder (indexWordArray# magnitude index) divisor of
        (# quotientWord, nextRemainder #) ->
          case writeWordArray# mutable index quotientWord state of
            state1 -> divideMagnitudeByWord# magnitude divisor mutable (index -# 1#) nextRemainder state1

-- | The order of two values as -1, 0 or 1. Two 'IS' values are one
-- comparison of their fields. The other values go to a call.
compareInteger# :: Integer -> Integer -> Int#
compareInteger# (IS left) (IS right) = compareInt# left right
compareInteger# left right = compareLargeInteger# left right

compareLargeInteger# :: Integer -> Integer -> Int#
compareLargeInteger# left right =
  let leftSign = signInteger# left
      rightSign = signInteger# right
   in case leftSign <# rightSign of
        1# -> 0# -# 1#
        _ ->
          case rightSign <# leftSign of
            1# -> 1#
            _ ->
              case leftSign of
                0# -> 0#
                1# -> compareMagnitudes# left right
                _ -> 0# -# compareMagnitudes# left right
-- A call keeps each inlined comparison small.
{-# NOINLINE compareLargeInteger# #-}

-- | Equality without an ordering. The representation is canonical, thus
-- values with different constructors are not equal. A test against a small
-- literal becomes one comparison of the 'IS' field.
eqInteger# :: Integer -> Integer -> Int#
eqInteger# (IS left) (IS right) = left ==# right
eqInteger# (IP left) (IP right) = eqMagnitudes# left right
eqInteger# (IN left) (IN right) = eqMagnitudes# left right
eqInteger# _ _ = 0#

-- | Equality of two canonical magnitudes.
eqMagnitudes# :: ByteArray# -> ByteArray# -> Int#
eqMagnitudes# left right =
  let count = wordCount# left
   in case count ==# wordCount# right of
        1# -> compareMagnitudeWords# left right (count -# 1#) ==# 0#
        _ -> 0#
{-# NOINLINE eqMagnitudes# #-}

addMagnitudesWithSigns :: Integer -> Integer -> Integer
addMagnitudesWithSigns left right =
  case signInteger# left of
    0# -> right
    leftSign ->
      case signInteger# right of
        0# -> left
        rightSign ->
          case leftSign ==# rightSign of
            1# -> integerFromMagnitude# leftSign (addMagnitudes# left right)
            _ ->
              case compareMagnitudes# left right of
                0# -> IS 0#
                1# -> integerFromMagnitude# leftSign (subtractMagnitudes# left right)
                _ -> integerFromMagnitude# rightSign (subtractMagnitudes# right left)

signInteger# :: Integer -> Int#
signInteger# (IP _) = 1#
signInteger# (IN _) = 0# -# 1#
signInteger# (IS 0#) = 0#
signInteger# (IS value) =
  case value <# 0# of
    1# -> 0# -# 1#
    _ -> 1#

magnitudeSize# :: Integer -> Int#
magnitudeSize# (IS 0#) = 0#
magnitudeSize# (IS _) = 1#
magnitudeSize# (IP magnitude) = wordCount# magnitude
magnitudeSize# (IN magnitude) = wordCount# magnitude

magnitudeWord# :: Integer -> Int# -> Word#
magnitudeWord# (IS value) _ = absoluteIntWord# value
magnitudeWord# (IP magnitude) index = indexWordArray# magnitude index
magnitudeWord# (IN magnitude) index = indexWordArray# magnitude index

absoluteIntWord# :: Int# -> Word#
absoluteIntWord# value =
  case value <# 0# of
    0# -> int2Word# value
    _ -> int2Word# (0# -# value)

wordCount# :: ByteArray# -> Int#
wordCount# magnitude = word2Int# (quotWord# (int2Word# (sizeofByteArray# magnitude)) (int2Word# 8#))

compareMagnitudes# :: Integer -> Integer -> Int#
compareMagnitudes# left right =
  let leftSize = magnitudeSize# left
      rightSize = magnitudeSize# right
   in case leftSize <# rightSize of
        1# -> 0# -# 1#
        _ ->
          case rightSize <# leftSize of
            1# -> 1#
            _ ->
              case leftSize of
                0# -> 0#
                1# -> compareWords# (magnitudeWord# left 0#) (magnitudeWord# right 0#)
                _ -> compareMagnitudeWords# (magnitudeBytes# left) (magnitudeBytes# right) (leftSize -# 1#)

compareWords# :: Word# -> Word# -> Int#
compareWords# left right =
  case ltWord# left right of
    1# -> 0# -# 1#
    _ ->
      case ltWord# right left of
        1# -> 1#
        _ -> 0#

compareMagnitudeWords# :: ByteArray# -> ByteArray# -> Int# -> Int#
compareMagnitudeWords# left right index =
  case index <# 0# of
    1# -> 0#
    _ ->
      case compareWords# (indexWordArray# left index) (indexWordArray# right index) of
        0# -> compareMagnitudeWords# left right (index -# 1#)
        result -> result

-- Extract operands once. Word loops use arrays and unboxed sizes.
magnitudeBytes# :: Integer -> ByteArray#
magnitudeBytes# (IP magnitude) = magnitude
magnitudeBytes# (IN magnitude) = magnitude
magnitudeBytes# (IS value) =
  case newByteArray# 8# realWorld# of
    (# state, mutable #) ->
      case writeWordArray# mutable 0# (absoluteIntWord# value) state of
        state1 ->
          case unsafeFreezeByteArray# mutable state1 of
            (# _, magnitude #) -> magnitude

byteArrayWordOrZero# :: ByteArray# -> Int# -> Int# -> Word#
byteArrayWordOrZero# magnitude count index =
  case index <# count of
    1# -> indexWordArray# magnitude index
    _ -> int2Word# 0#

addMagnitudes# :: Integer -> Integer -> ByteArray#
addMagnitudes# (IS value) right = addByteArrayWord# (magnitudeBytes# right) (absoluteIntWord# value)
addMagnitudes# left (IS value) = addByteArrayWord# (magnitudeBytes# left) (absoluteIntWord# value)
addMagnitudes# left right = addByteArrays# (magnitudeBytes# left) (magnitudeBytes# right)

addByteArrayWord# :: ByteArray# -> Word# -> ByteArray#
addByteArrayWord# magnitude word =
  let count = wordCount# magnitude
   in case newByteArray# ((count +# sumCarryLimbs# magnitude count 1#) *# 8#) realWorld# of
        (# state, mutable #) ->
          case addRemainingWords# magnitude mutable count 0# word state of
            (# state1, used #) -> freezeTrimmed# mutable used state1

addByteArrays# :: ByteArray# -> ByteArray# -> ByteArray#
addByteArrays# left right =
  let leftSize = wordCount# left
      rightSize = wordCount# right
   in case leftSize <# rightSize of
        1# -> addSizedByteArrays# right left rightSize leftSize
        _ -> addSizedByteArrays# left right leftSize rightSize

-- | The limbs that a sum can have above the limbs of its larger operand:
-- zero or one. If the larger operand has more limbs than the smaller one,
-- the carry into its top limb is zero or one. Then the sum has a carry
-- limb only if each bit of that top limb is one.
sumCarryLimbs# :: ByteArray# -> Int# -> Int# -> Int#
sumCarryLimbs# larger largerSize smallerSize =
  case smallerSize <# largerSize of
    1# -> eqWord# (indexWordArray# larger (largerSize -# 1#)) (not# 0##)
    _ -> 1#

addSizedByteArrays# :: ByteArray# -> ByteArray# -> Int# -> Int# -> ByteArray#
addSizedByteArrays# larger smaller largerSize smallerSize =
  case newByteArray# ((largerSize +# sumCarryLimbs# larger largerSize smallerSize) *# 8#) realWorld# of
    (# state, mutable #) ->
      case addMagnitudeWords# larger smaller mutable smallerSize 0# 0# state of
        (# state1, carry #) ->
          case addRemainingWords# larger mutable largerSize smallerSize (int2Word# carry) state1 of
            (# state2, used #) -> freezeTrimmed# mutable used state2

addMagnitudeWords# :: ByteArray# -> ByteArray# -> MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
addMagnitudeWords# left right mutable count index carry state =
  case index ==# count of
    1# -> (# state, carry #)
    _ ->
      case addWordC# (indexWordArray# left index) (indexWordArray# right index) of
        (# partial, carry0 #) ->
          case addWordC# partial (int2Word# carry) of
            (# result, carry1 #) ->
              case writeWordArray# mutable index result state of
                state1 -> addMagnitudeWords# left right mutable count (index +# 1#) (carry0 +# carry1) state1

addRemainingWords# :: ByteArray# -> MutableByteArray# RealWorld -> Int# -> Int# -> Word# -> State# RealWorld -> (# State# RealWorld, Int# #)
addRemainingWords# magnitude mutable count index carry state =
  case index ==# count of
    1# ->
      case eqWord# carry (int2Word# 0#) of
        1# -> (# state, count #)
        _ ->
          case writeWordArray# mutable index carry state of
            state1 -> (# state1, count +# 1# #)
    _ ->
      case eqWord# carry (int2Word# 0#) of
        1# ->
          case copyMagnitudeTail# magnitude mutable count index state of
            state1 -> (# state1, count #)
        _ ->
          case addWordC# (indexWordArray# magnitude index) carry of
            (# result, nextCarry #) ->
              case writeWordArray# mutable index result state of
                state1 -> addRemainingWords# magnitude mutable count (index +# 1#) (int2Word# nextCarry) state1

subtractMagnitudes# :: Integer -> Integer -> ByteArray#
subtractMagnitudes# larger (IS smaller) = subtractByteArrayWord# (magnitudeBytes# larger) (absoluteIntWord# smaller)
subtractMagnitudes# larger smaller =
  let largerBytes = magnitudeBytes# larger
      smallerBytes = magnitudeBytes# smaller
      count = wordCount# largerBytes
      smallerSize = wordCount# smallerBytes
   in case newByteArray# (count *# 8#) realWorld# of
        (# state, mutable #) ->
          case subtractMagnitudeWords# largerBytes smallerBytes mutable smallerSize 0# 0# state of
            (# state1, borrow #) ->
              case subtractRemainingWords# largerBytes mutable count smallerSize (int2Word# borrow) state1 of
                (# state2, _ #) ->
                  case trimMagnitudeWords# mutable (count -# 1#) state2 of
                    (# state3, used #) -> freezeTrimmed# mutable used state3

subtractByteArrayWord# :: ByteArray# -> Word# -> ByteArray#
subtractByteArrayWord# magnitude word =
  let count = wordCount# magnitude
   in case newByteArray# (count *# 8#) realWorld# of
        (# state, mutable #) ->
          case subtractRemainingWords# magnitude mutable count 0# word state of
            (# state1, _ #) ->
              case trimMagnitudeWords# mutable (count -# 1#) state1 of
                (# state2, used #) -> freezeTrimmed# mutable used state2

subtractMagnitudeWords# :: ByteArray# -> ByteArray# -> MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
subtractMagnitudeWords# larger smaller mutable count index borrow state =
  case index ==# count of
    1# -> (# state, borrow #)
    _ ->
      case subWordC# (indexWordArray# larger index) (indexWordArray# smaller index) of
        (# partial, borrow0 #) ->
          case subWordC# partial (int2Word# borrow) of
            (# result, borrow1 #) ->
              case writeWordArray# mutable index result state of
                state1 -> subtractMagnitudeWords# larger smaller mutable count (index +# 1#) (borrow0 +# borrow1) state1

subtractRemainingWords# :: ByteArray# -> MutableByteArray# RealWorld -> Int# -> Int# -> Word# -> State# RealWorld -> (# State# RealWorld, Word# #)
subtractRemainingWords# magnitude mutable count index borrow state =
  case index ==# count of
    1# -> (# state, borrow #)
    _ ->
      case eqWord# borrow (int2Word# 0#) of
        1# ->
          case copyMagnitudeTail# magnitude mutable count index state of
            state1 -> (# state1, int2Word# 0# #)
        _ ->
          case subWordC# (indexWordArray# magnitude index) borrow of
            (# result, nextBorrow #) ->
              case writeWordArray# mutable index result state of
                state1 -> subtractRemainingWords# magnitude mutable count (index +# 1#) (int2Word# nextBorrow) state1

copyMagnitudeTail# :: ByteArray# -> MutableByteArray# RealWorld -> Int# -> Int# -> State# RealWorld -> State# RealWorld
copyMagnitudeTail# magnitude mutable count index =
  copyByteArray# magnitude (index *# 8#) mutable (index *# 8#) ((count -# index) *# 8#)

-- | A square computes each product of two different limbs one time.
-- Thus it does about half of the limb products of a general product.
multiplyMagnitudes# :: ByteArray# -> ByteArray# -> ByteArray#
multiplyMagnitudes# left right =
  let leftSize = wordCount# left
      rightSize = wordCount# right
      resultSize = leftSize +# rightSize
   in case sameMagnitude# left right leftSize rightSize of
        1# -> squareMagnitude# left leftSize
        _ ->
          case newByteArray# (resultSize *# 8#) realWorld# of
            (# state, mutable #) ->
              case zeroMagnitudeWords# mutable resultSize 0# state of
                (# state1, _ #) ->
                  case multiplyOuter# left right mutable leftSize rightSize 0# state1 of
                    (# state2, _ #) ->
                      case trimMagnitudeWords# mutable (resultSize -# 1#) state2 of
                        (# state3, used #) -> freezeTrimmed# mutable used state3

sameMagnitude# :: ByteArray# -> ByteArray# -> Int# -> Int# -> Int#
sameMagnitude# left right leftSize rightSize =
  case leftSize ==# rightSize of
    1# ->
      case reallyUnsafePtrEquality# left right of
        1# -> 1#
        _ -> compareMagnitudeWords# left right (leftSize -# 1#) ==# 0#
    _ -> 0#

-- | The square of a magnitude, by the square kernel of the runtime.
squareMagnitude# :: ByteArray# -> Int# -> ByteArray#
squareMagnitude# magnitude size =
  let resultSize = size +# size
   in case newByteArray# (resultSize *# 8#) realWorld# of
        (# state, mutable #) ->
          case aihcLimbsSquare# mutable magnitude size state of
            state1 ->
              case trimMagnitudeWords# mutable (resultSize -# 1#) state1 of
                (# state2, used #) -> freezeTrimmed# mutable used state2

-- | The square kernel of the runtime (aihc_limbs_square). It takes the
-- result array, the source array, and the limb count of the source, which
-- is one or more. It writes the square of the source limbs to the result,
-- which has two times the limbs of the source. A square computes each
-- product of two different limbs one time. Thus it does about half of the
-- limb products of a general product.
foreign import prim aihcLimbsSquare# :: MutableByteArray# s -> ByteArray# -> Int# -> State# s -> State# s

zeroMagnitudeWords# :: MutableByteArray# RealWorld -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
zeroMagnitudeWords# mutable wordCount index state =
  case index ==# wordCount of
    1# -> (# state, index #)
    _ ->
      case writeWordArray# mutable index (int2Word# 0#) state of
        state1 -> zeroMagnitudeWords# mutable wordCount (index +# 1#) state1

multiplyOuter# :: ByteArray# -> ByteArray# -> MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
multiplyOuter# left right mutable leftSize rightSize rightIndex state =
  case rightIndex ==# rightSize of
    1# -> (# state, rightIndex #)
    _ ->
      case multiplyInner# left mutable leftSize (indexWordArray# right rightIndex) rightIndex 0# state of
        state1 -> multiplyOuter# left right mutable leftSize rightSize (rightIndex +# 1#) state1

-- | Add the limbs of left from leftIndex, times rightWord, at the position
-- leftIndex + rightIndex. The carry limb goes to the position
-- leftSize + rightIndex, which the caller has not written yet.
multiplyInner# :: ByteArray# -> MutableByteArray# RealWorld -> Int# -> Word# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
multiplyInner# left mutable leftSize rightWord rightIndex leftIndex state =
  case aihcLimbsMulAdd# mutable (leftIndex +# rightIndex) left leftIndex (leftSize -# leftIndex) rightWord state of
    (# state1, carry #) -> writeWordArray# mutable (leftSize +# rightIndex) carry state1

trimMagnitudeWords# :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
trimMagnitudeWords# mutable index state =
  case index <# 0# of
    1# -> (# state, 0# #)
    _ ->
      case readWordArray# mutable index state of
        (# state1, word #) ->
          case eqWord# word (int2Word# 0#) of
            1# -> trimMagnitudeWords# mutable (index -# 1#) state1
            _ -> (# state1, index +# 1# #)

freezeTrimmed# :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> ByteArray#
freezeTrimmed# mutable usedWords state =
  case shrinkMutableByteArray# mutable (usedWords *# 8#) state of
    state1 ->
      case unsafeFreezeByteArray# mutable state1 of
        (# _, magnitude #) -> magnitude

-- | Make an integer from a sign and a magnitude array.
-- The sign 1 is positive, and each other sign is negative.
-- The result has the canonical form.
integerFromMagnitude# :: Int# -> ByteArray# -> Integer
integerFromMagnitude# sign magnitude =
  case wordCount# magnitude of
    0# -> IS 0#
    1# -> integerFromWord# sign (indexWordArray# magnitude 0#)
    _ ->
      case sign of
        1# -> IP magnitude
        _ -> IN magnitude
-- Each caller has just allocated the magnitude, thus a call costs little.
-- An inlined copy adds about 20 lines to each large Integer operation.
{-# NOINLINE integerFromMagnitude# #-}

-- | The 'Integer' of a large literal. The address holds a canonical
-- magnitude of little-endian 64-bit limbs. The limb count is two or more.
-- The sign 1 is positive, and each other sign is negative.
integerFromLimbs# :: Int# -> Addr# -> Int# -> Integer
integerFromLimbs# sign limbs count =
  let byteCount = count *# 8#
   in case newByteArray# byteCount realWorld# of
        (# state0, mutable #) ->
          case copyAddrToByteArray# limbs mutable 0# byteCount state0 of
            state1 ->
              case unsafeFreezeByteArray# mutable state1 of
                (# _, magnitude #) ->
                  case sign of
                    1# -> IP magnitude
                    _ -> IN magnitude
-- Each large literal is one call. An inlined copy repeats this body at
-- each literal.
{-# NOINLINE integerFromLimbs# #-}

-- | Make an integer from a sign and two limbs.
-- The sign 1 is positive, and each other sign is negative.
-- The first limb is the high limb. The result has the canonical form.
integerFromTwoWords# :: Int# -> Word# -> Word# -> Integer
integerFromTwoWords# sign high low =
  case eqWord# high (int2Word# 0#) of
    1# -> integerFromWord# sign low
    _ -> allocateTwoWordInteger# sign high low

-- | The 'Integer' of two limbs. The high limb is not zero.
allocateTwoWordInteger# :: Int# -> Word# -> Word# -> Integer
allocateTwoWordInteger# sign high low =
  case newByteArray# 16# realWorld# of
    (# state0, mutable #) ->
      case writeWordArray# mutable 0# low state0 of
        state1 ->
          case writeWordArray# mutable 1# high state1 of
            state2 ->
              case unsafeFreezeByteArray# mutable state2 of
                (# _, magnitude #) ->
                  case sign of
                    1# -> IP magnitude
                    _ -> IN magnitude
{-# NOINLINE allocateTwoWordInteger# #-}

-- | The 'Integer' with a sign and a magnitude. The sign 1 is positive, and
-- each other sign is negative. A magnitude below 2^63 is the inlined fast
-- path. The larger magnitudes go to a call.
integerFromWord# :: Int# -> Word# -> Integer
integerFromWord# sign word =
  let intValue = word2Int# word
   in case intValue <# 0# of
        0# ->
          case sign of
            1# -> IS intValue
            _ -> IS (0# -# intValue)
        _ -> integerFromLargeWord# sign word

-- | The 'Integer' with a sign and a magnitude of 2^63 or more. Only the
-- negative magnitude 2^63 fits in 'IS'.
integerFromLargeWord# :: Int# -> Word# -> Integer
integerFromLargeWord# sign word =
  case sign of
    1# -> allocateWordInteger# sign word
    _ ->
      let intValue = word2Int# word
       in case intValue ==# (0# -# intValue) of
            1# -> IS intValue
            _ -> allocateWordInteger# sign word
{-# NOINLINE integerFromLargeWord# #-}

allocateWordInteger# :: Int# -> Word# -> Integer
allocateWordInteger# sign word =
  case newByteArray# 8# realWorld# of
    (# state0, mutable #) ->
      case writeWordArray# mutable 0# word state0 of
        state1 ->
          case unsafeFreezeByteArray# mutable state1 of
            (# _, magnitude #) ->
              case sign of
                1# -> IP magnitude
                _ -> IN magnitude
-- The allocation is the slow path of each conversion from a word. A call
-- keeps the inlined conversions small.
{-# NOINLINE allocateWordInteger# #-}

maxInt# :: Int# -> Int# -> Int#
maxInt# left right =
  case left <# right of
    1# -> right
    _ -> left

minInt# :: Int# -> Int# -> Int#
minInt# left right =
  case left <# right of
    1# -> left
    _ -> right
