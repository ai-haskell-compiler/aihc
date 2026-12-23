{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Arrays of machine words, as in @ghc-bignum@.  A 'BigNat#' is a word
-- array.  Only the part that packages use is here.  A word has 8 bytes,
-- because the limbs of a 'BigNat#' are 64 bits on each target.
module GHC.Internal.Bignum.WordArray
  ( WordArray#,
    MutableWordArray#,
    WordArray (..),
    MutableWordArray (..),
    newWordArray#,
    withNewWordArray#,
    withNewWordArray2#,
    withNewWordArrayTrimmed#,
    wordArrayFromWord#,
    wordArrayFromWord2#,
    wordArraySize#,
    wordArrayLast#,
    mwaSize#,
    mwaRead#,
    mwaWrite#,
    mwaFill#,
    mwaShrink#,
    mwaSetSize#,
    mwaArrayCopy#,
    mwaInitCopyShrink#,
    mwaTrimZeroes#,
    mwaWriteMostSignificant,
  )
where

import GHC.Prim
  ( ByteArray#,
    Int#,
    MutableByteArray#,
    RealWorld,
    State#,
    Word#,
    copyByteArray#,
    eqWord#,
    getSizeofMutableByteArray#,
    indexWordArray#,
    int2Word#,
    newByteArray#,
    quotInt#,
    readWordArray#,
    realWorld#,
    shrinkMutableByteArray#,
    sizeofByteArray#,
    unsafeFreezeByteArray#,
    word2Int#,
    writeWordArray#,
    (*#),
    (+#),
    (-#),
    (<#),
    (==#),
  )

-- | An array of words.  The bytes of the array are whole words.
type WordArray# = ByteArray#

-- | A mutable array of words.
type MutableWordArray# = MutableByteArray#

-- | A lifted wrapper for a 'WordArray#'.
data WordArray = WordArray WordArray#

-- | A lifted wrapper for a 'MutableWordArray#'.
data MutableWordArray s = MutableWordArray (MutableWordArray# s)

-- | A new mutable array with a number of words.  The words are not set.
newWordArray# :: Int# -> State# s -> (# State# s, MutableWordArray# s #)
newWordArray# size = newByteArray# (size *# 8#)

-- | Make an array with a number of words, set them with a function, and
-- freeze the array.
withNewWordArray# ::
  Int# ->
  (MutableWordArray# RealWorld -> State# RealWorld -> State# RealWorld) ->
  WordArray#
withNewWordArray# size action =
  case newWordArray# size realWorld# of
    (# state, mutable #) ->
      case action mutable state of
        state1 ->
          case unsafeFreezeByteArray# mutable state1 of
            (# _, array #) -> array

-- | Make two arrays, set them with a function, and freeze them.
withNewWordArray2# ::
  Int# ->
  Int# ->
  (MutableWordArray# RealWorld -> MutableWordArray# RealWorld -> State# RealWorld -> State# RealWorld) ->
  (# WordArray#, WordArray# #)
withNewWordArray2# size1 size2 action =
  case newWordArray# size1 realWorld# of
    (# state, mutable1 #) ->
      case newWordArray# size2 state of
        (# state1, mutable2 #) ->
          case action mutable1 mutable2 state1 of
            state2 ->
              case unsafeFreezeByteArray# mutable1 state2 of
                (# state3, array1 #) ->
                  case unsafeFreezeByteArray# mutable2 state3 of
                    (# _, array2 #) -> (# array1, array2 #)

-- | As 'withNewWordArray#', but remove the most significant zero words
-- before the array is frozen.
withNewWordArrayTrimmed# ::
  Int# ->
  (MutableWordArray# RealWorld -> State# RealWorld -> State# RealWorld) ->
  WordArray#
withNewWordArrayTrimmed# size action =
  withNewWordArray# size (\mutable state -> mwaTrimZeroes# mutable (action mutable state))

-- | An array with one word.  The array is empty when the word is zero.
wordArrayFromWord# :: Word# -> WordArray#
wordArrayFromWord# word =
  case eqWord# word (int2Word# 0#) of
    1# -> withNewWordArray# 0# (\_ state -> state)
    _ -> withNewWordArray# 1# (\mutable -> writeWordArray# mutable 0# word)

-- | An array with two words, the most significant word first.  The array
-- has no most significant zero word.
wordArrayFromWord2# :: Word# -> Word# -> WordArray#
wordArrayFromWord2# high low =
  case eqWord# high (int2Word# 0#) of
    1# -> wordArrayFromWord# low
    _ ->
      withNewWordArray#
        2#
        (\mutable state -> writeWordArray# mutable 1# high (writeWordArray# mutable 0# low state))

-- | The number of words in an array.
wordArraySize# :: WordArray# -> Int#
wordArraySize# array = quotInt# (sizeofByteArray# array) 8#

-- | The most significant word of an array that is not empty.
wordArrayLast# :: WordArray# -> Word#
wordArrayLast# array = indexWordArray# array (wordArraySize# array -# 1#)

-- | The number of words in a mutable array.
mwaSize# :: MutableWordArray# s -> State# s -> (# State# s, Int# #)
mwaSize# mutable state =
  case getSizeofMutableByteArray# mutable state of
    (# state1, bytes #) -> (# state1, quotInt# bytes 8# #)

-- | Read a word of a mutable array.
mwaRead# :: MutableWordArray# s -> Int# -> State# s -> (# State# s, Word# #)
mwaRead# = readWordArray#

-- | Write a word of a mutable array.
mwaWrite# :: MutableWordArray# s -> Int# -> Word# -> State# s -> State# s
mwaWrite# = writeWordArray#

-- | Write a word to a number of words, from an offset.
mwaFill# :: MutableWordArray# s -> Word# -> Word# -> Word# -> State# s -> State# s
mwaFill# mutable value offset count = fill (word2Int# offset) (word2Int# offset +# word2Int# count)
  where
    fill index end state =
      case index <# end of
        0# -> state
        _ -> fill (index +# 1#) end (writeWordArray# mutable index value state)

-- | Remove a number of most significant words from a mutable array.
mwaShrink# :: MutableWordArray# s -> Int# -> State# s -> State# s
mwaShrink# _ 0# state = state
mwaShrink# mutable count state =
  case mwaSize# mutable state of
    (# state1, size #) -> mwaSetSize# mutable (size -# count) state1

-- | Set the number of words of a mutable array.  The number must not be
-- more than the current number.
mwaSetSize# :: MutableWordArray# s -> Int# -> State# s -> State# s
mwaSetSize# mutable size = shrinkMutableByteArray# mutable (size *# 8#)

-- | Copy a number of words from an array offset to a mutable array offset.
mwaArrayCopy# :: MutableWordArray# s -> Int# -> WordArray# -> Int# -> Int# -> State# s -> State# s
mwaArrayCopy# target targetOffset source sourceOffset count state =
  case count <# 1# of
    1# -> state
    _ -> copyByteArray# source (sourceOffset *# 8#) target (targetOffset *# 8#) (count *# 8#) state

-- | Copy an array to the start of a mutable array.  Then, set the number of
-- words of the mutable array to the number of words of the array.
mwaInitCopyShrink# :: MutableWordArray# s -> WordArray# -> State# s -> State# s
mwaInitCopyShrink# target source state =
  let size = wordArraySize# source
   in mwaSetSize# target size (mwaArrayCopy# target 0# source 0# size state)

-- | Remove the most significant zero words of a mutable array.
mwaTrimZeroes# :: MutableWordArray# s -> State# s -> State# s
mwaTrimZeroes# mutable state =
  case mwaSize# mutable state of
    (# state1, size #) -> trim size state1
  where
    trim size state1 =
      case size ==# 0# of
        1# -> mwaSetSize# mutable 0# state1
        _ ->
          case readWordArray# mutable (size -# 1#) state1 of
            (# state2, word #) ->
              case eqWord# word (int2Word# 0#) of
                1# -> trim (size -# 1#) state2
                _ -> mwaSetSize# mutable size state2

-- | Write a word to the most significant position of a mutable array.  If
-- the word is zero, remove that position.
mwaWriteMostSignificant :: MutableWordArray# s -> Word# -> State# s -> State# s
mwaWriteMostSignificant mutable word state =
  case mwaSize# mutable state of
    (# state1, size #) ->
      case eqWord# word (int2Word# 0#) of
        1# -> mwaSetSize# mutable (size -# 1#) state1
        _ -> writeWordArray# mutable (size -# 1#) word state1
