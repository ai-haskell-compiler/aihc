module GHC.Ix
  ( Ix (..),
    indexError,
  )
where

import GHC.Int (Int16, Int32, Int64, Int8)
import GHC.Tuple (Solo (..))
import GHC.Word (Word16, Word32, Word64, Word8)
import Prelude

class (Ord a) => Ix a where
  range :: (a, a) -> [a]
  index :: (a, a) -> a -> Int
  unsafeIndex :: (a, a) -> a -> Int
  inRange :: (a, a) -> a -> Bool
  rangeSize :: (a, a) -> Int
  unsafeRangeSize :: (a, a) -> Int

  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> hopelessIndexError

  unsafeIndex = index

  rangeSize bounds@(_, upper) =
    case inRange bounds upper of
      True -> unsafeIndex bounds upper + 1
      False -> 0

  unsafeRangeSize bounds@(_, upper) = unsafeIndex bounds upper + 1

-- | Report an index that is out of range, with the message of GHC.
indexError :: (Show a) => (a, a) -> a -> String -> b
indexError bounds index typeName =
  errorWithoutStackTrace
    ( showString "Ix{"
        . showString typeName
        . showString "}.index: Index "
        . showParen True (shows index)
        . showString " out of range "
        $ showParen True (shows bounds) ""
    )

hopelessIndexError :: Int
hopelessIndexError = errorWithoutStackTrace "Error in array index"

instance Ix Bool where
  range = enumBounds
  unsafeIndex (lower, _) value = fromEnum value - fromEnum lower
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Bool"
  inRange = enumInRange

instance Ix Ordering where
  range = orderingRange
  unsafeIndex (lower, _) value = orderingIndex value - orderingIndex lower
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Ordering"
  inRange = enumInRangeBy orderingIndex

instance Ix Int where
  range = enumBounds
  unsafeIndex (lower, _) value = value - lower
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Int"
  inRange (lower, upper) value = lower <= value && value <= upper

instance Ix Integer where
  range = enumBounds
  unsafeIndex (lower, _) value = fromInteger (value - lower)
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Integer"
  inRange (lower, upper) value = lower <= value && value <= upper

instance (Ix a, Ix b) => Ix (a, b) where
  range ((lowerA, lowerB), (upperA, upperB)) =
    [(a, b) | a <- range (lowerA, upperA), b <- range (lowerB, upperB)]
  unsafeIndex ((lowerA, lowerB), (upperA, upperB)) (a, b) =
    unsafeIndex (lowerA, upperA) a * rangeSize (lowerB, upperB) + unsafeIndex (lowerB, upperB) b
  inRange ((lowerA, lowerB), (upperA, upperB)) (a, b) =
    inRange (lowerA, upperA) a && inRange (lowerB, upperB) b
  unsafeRangeSize ((lowerA, lowerB), (upperA, upperB)) =
    rangeSize (lowerA, upperA) * rangeSize (lowerB, upperB)

instance Ix Int8 where
  range = enumBounds
  unsafeIndex (lower, _) value = fromIntegral (value - lower)
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Int8"
  inRange (lower, upper) value = lower <= value && value <= upper

instance Ix Int16 where
  range = enumBounds
  unsafeIndex (lower, _) value = fromIntegral (value - lower)
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Int16"
  inRange (lower, upper) value = lower <= value && value <= upper

instance Ix Int32 where
  range = enumBounds
  unsafeIndex (lower, _) value = fromIntegral (value - lower)
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Int32"
  inRange (lower, upper) value = lower <= value && value <= upper

instance Ix Int64 where
  range = enumBounds
  unsafeIndex (lower, _) value = fromIntegral (value - lower)
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Int64"
  inRange (lower, upper) value = lower <= value && value <= upper

instance Ix Word where
  range = enumBounds
  unsafeIndex (lower, _) value = fromIntegral (value - lower)
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Word"
  inRange (lower, upper) value = lower <= value && value <= upper

instance Ix Word8 where
  range = enumBounds
  unsafeIndex (lower, _) value = fromIntegral (value - lower)
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Word8"
  inRange (lower, upper) value = lower <= value && value <= upper

instance Ix Word16 where
  range = enumBounds
  unsafeIndex (lower, _) value = fromIntegral (value - lower)
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Word16"
  inRange (lower, upper) value = lower <= value && value <= upper

instance Ix Word32 where
  range = enumBounds
  unsafeIndex (lower, _) value = fromIntegral (value - lower)
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Word32"
  inRange (lower, upper) value = lower <= value && value <= upper

instance Ix Word64 where
  range = enumBounds
  unsafeIndex (lower, _) value = fromIntegral (value - lower)
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Word64"
  inRange (lower, upper) value = lower <= value && value <= upper

instance Ix Char where
  range = enumBounds
  unsafeIndex (lower, _) value = fromEnum value - fromEnum lower
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Char"
  inRange (lower, upper) value = lower <= value && value <= upper

instance Ix () where
  range _ = [()]
  unsafeIndex _ _ = 0
  inRange _ _ = True
  index _ _ = 0

instance (Ix a) => Ix (Solo a) where
  range (MkSolo lower, MkSolo upper) = [MkSolo value | value <- range (lower, upper)]
  unsafeIndex (MkSolo lower, MkSolo upper) (MkSolo value) = unsafeIndex (lower, upper) value
  inRange (MkSolo lower, MkSolo upper) (MkSolo value) = inRange (lower, upper) value

instance (Ix a, Ix b, Ix c) => Ix (a, b, c) where
  range ((lowerA, lowerB, lowerC), (upperA, upperB, upperC)) =
    [(a, b, c) | a <- range (lowerA, upperA), b <- range (lowerB, upperB), c <- range (lowerC, upperC)]
  unsafeIndex ((lowerA, lowerB, lowerC), (upperA, upperB, upperC)) (a, b, c) =
    (unsafeIndex (lowerA, upperA) a * rangeSize (lowerB, upperB) + unsafeIndex (lowerB, upperB) b)
      * rangeSize (lowerC, upperC)
      + unsafeIndex (lowerC, upperC) c
  inRange ((lowerA, lowerB, lowerC), (upperA, upperB, upperC)) (a, b, c) =
    inRange (lowerA, upperA) a && inRange (lowerB, upperB) b && inRange (lowerC, upperC) c
  unsafeRangeSize ((lowerA, lowerB, lowerC), (upperA, upperB, upperC)) =
    rangeSize (lowerA, upperA) * rangeSize (lowerB, upperB) * rangeSize (lowerC, upperC)

instance (Ix a, Ix b, Ix c, Ix d) => Ix (a, b, c, d) where
  range ((lowerA, lowerB, lowerC, lowerD), (upperA, upperB, upperC, upperD)) =
    [(a, b, c, d) | a <- range (lowerA, upperA), b <- range (lowerB, upperB), c <- range (lowerC, upperC), d <- range (lowerD, upperD)]
  unsafeIndex ((lowerA, lowerB, lowerC, lowerD), (upperA, upperB, upperC, upperD)) (a, b, c, d) =
    indexStep (lowerD, upperD) d
      . indexStep (lowerC, upperC) c
      . indexStep (lowerB, upperB) b
      $ unsafeIndex (lowerA, upperA) a
  inRange ((lowerA, lowerB, lowerC, lowerD), (upperA, upperB, upperC, upperD)) (a, b, c, d) =
    inRange (lowerA, upperA) a
      && inRange (lowerB, upperB) b
      && inRange (lowerC, upperC) c
      && inRange (lowerD, upperD) d
  unsafeRangeSize ((lowerA, lowerB, lowerC, lowerD), (upperA, upperB, upperC, upperD)) =
    rangeSize (lowerA, upperA)
      * rangeSize (lowerB, upperB)
      * rangeSize (lowerC, upperC)
      * rangeSize (lowerD, upperD)

instance (Ix a, Ix b, Ix c, Ix d, Ix e) => Ix (a, b, c, d, e) where
  range ((lowerA, lowerB, lowerC, lowerD, lowerE), (upperA, upperB, upperC, upperD, upperE)) =
    [(a, b, c, d, e) | a <- range (lowerA, upperA), b <- range (lowerB, upperB), c <- range (lowerC, upperC), d <- range (lowerD, upperD), e <- range (lowerE, upperE)]
  unsafeIndex ((lowerA, lowerB, lowerC, lowerD, lowerE), (upperA, upperB, upperC, upperD, upperE)) (a, b, c, d, e) =
    indexStep (lowerE, upperE) e
      . indexStep (lowerD, upperD) d
      . indexStep (lowerC, upperC) c
      . indexStep (lowerB, upperB) b
      $ unsafeIndex (lowerA, upperA) a
  inRange ((lowerA, lowerB, lowerC, lowerD, lowerE), (upperA, upperB, upperC, upperD, upperE)) (a, b, c, d, e) =
    inRange (lowerA, upperA) a
      && inRange (lowerB, upperB) b
      && inRange (lowerC, upperC) c
      && inRange (lowerD, upperD) d
      && inRange (lowerE, upperE) e
  unsafeRangeSize ((lowerA, lowerB, lowerC, lowerD, lowerE), (upperA, upperB, upperC, upperD, upperE)) =
    rangeSize (lowerA, upperA)
      * rangeSize (lowerB, upperB)
      * rangeSize (lowerC, upperC)
      * rangeSize (lowerD, upperD)
      * rangeSize (lowerE, upperE)

instance (Ix a, Ix b, Ix c, Ix d, Ix e, Ix f) => Ix (a, b, c, d, e, f) where
  range ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF), (upperA, upperB, upperC, upperD, upperE, upperF)) =
    [(a, b, c, d, e, f) | a <- range (lowerA, upperA), b <- range (lowerB, upperB), c <- range (lowerC, upperC), d <- range (lowerD, upperD), e <- range (lowerE, upperE), f <- range (lowerF, upperF)]
  unsafeIndex ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF), (upperA, upperB, upperC, upperD, upperE, upperF)) (a, b, c, d, e, f) =
    indexStep (lowerF, upperF) f
      . indexStep (lowerE, upperE) e
      . indexStep (lowerD, upperD) d
      . indexStep (lowerC, upperC) c
      . indexStep (lowerB, upperB) b
      $ unsafeIndex (lowerA, upperA) a
  inRange ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF), (upperA, upperB, upperC, upperD, upperE, upperF)) (a, b, c, d, e, f) =
    inRange (lowerA, upperA) a
      && inRange (lowerB, upperB) b
      && inRange (lowerC, upperC) c
      && inRange (lowerD, upperD) d
      && inRange (lowerE, upperE) e
      && inRange (lowerF, upperF) f
  unsafeRangeSize ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF), (upperA, upperB, upperC, upperD, upperE, upperF)) =
    rangeSize (lowerA, upperA)
      * rangeSize (lowerB, upperB)
      * rangeSize (lowerC, upperC)
      * rangeSize (lowerD, upperD)
      * rangeSize (lowerE, upperE)
      * rangeSize (lowerF, upperF)

instance (Ix a, Ix b, Ix c, Ix d, Ix e, Ix f, Ix g) => Ix (a, b, c, d, e, f, g) where
  range ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG), (upperA, upperB, upperC, upperD, upperE, upperF, upperG)) =
    [(a, b, c, d, e, f, g) | a <- range (lowerA, upperA), b <- range (lowerB, upperB), c <- range (lowerC, upperC), d <- range (lowerD, upperD), e <- range (lowerE, upperE), f <- range (lowerF, upperF), g <- range (lowerG, upperG)]
  unsafeIndex ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG), (upperA, upperB, upperC, upperD, upperE, upperF, upperG)) (a, b, c, d, e, f, g) =
    indexStep (lowerG, upperG) g
      . indexStep (lowerF, upperF) f
      . indexStep (lowerE, upperE) e
      . indexStep (lowerD, upperD) d
      . indexStep (lowerC, upperC) c
      . indexStep (lowerB, upperB) b
      $ unsafeIndex (lowerA, upperA) a
  inRange ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG), (upperA, upperB, upperC, upperD, upperE, upperF, upperG)) (a, b, c, d, e, f, g) =
    inRange (lowerA, upperA) a
      && inRange (lowerB, upperB) b
      && inRange (lowerC, upperC) c
      && inRange (lowerD, upperD) d
      && inRange (lowerE, upperE) e
      && inRange (lowerF, upperF) f
      && inRange (lowerG, upperG) g
  unsafeRangeSize ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG), (upperA, upperB, upperC, upperD, upperE, upperF, upperG)) =
    rangeSize (lowerA, upperA)
      * rangeSize (lowerB, upperB)
      * rangeSize (lowerC, upperC)
      * rangeSize (lowerD, upperD)
      * rangeSize (lowerE, upperE)
      * rangeSize (lowerF, upperF)
      * rangeSize (lowerG, upperG)

-- The instances for 8 or more components do not use a list comprehension in
-- range. A comprehension with n generators makes n nested local recursive
-- functions. The demand analysis solves each nested group again for each
-- step of the group around it, so the compile time at -O1 grows as 2^n.
-- The 15-component comprehension needed 49 s. These chains of >>= give the
-- same list in the same order and need 1.4 s for the whole module.
instance (Ix a, Ix b, Ix c, Ix d, Ix e, Ix f, Ix g, Ix h) => Ix (a, b, c, d, e, f, g, h) where
  range ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH)) =
    range (lowerA, upperA) >>= \a ->
    range (lowerB, upperB) >>= \b ->
    range (lowerC, upperC) >>= \c ->
    range (lowerD, upperD) >>= \d ->
    range (lowerE, upperE) >>= \e ->
    range (lowerF, upperF) >>= \f ->
    range (lowerG, upperG) >>= \g ->
    range (lowerH, upperH) >>= \h ->
    pure (a, b, c, d, e, f, g, h)
  unsafeIndex ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH)) (a, b, c, d, e, f, g, h) =
    indexStep (lowerH, upperH) h
      . indexStep (lowerG, upperG) g
      . indexStep (lowerF, upperF) f
      . indexStep (lowerE, upperE) e
      . indexStep (lowerD, upperD) d
      . indexStep (lowerC, upperC) c
      . indexStep (lowerB, upperB) b
      $ unsafeIndex (lowerA, upperA) a
  inRange ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH)) (a, b, c, d, e, f, g, h) =
    inRange (lowerA, upperA) a
      && inRange (lowerB, upperB) b
      && inRange (lowerC, upperC) c
      && inRange (lowerD, upperD) d
      && inRange (lowerE, upperE) e
      && inRange (lowerF, upperF) f
      && inRange (lowerG, upperG) g
      && inRange (lowerH, upperH) h
  unsafeRangeSize ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH)) =
    rangeSize (lowerA, upperA)
      * rangeSize (lowerB, upperB)
      * rangeSize (lowerC, upperC)
      * rangeSize (lowerD, upperD)
      * rangeSize (lowerE, upperE)
      * rangeSize (lowerF, upperF)
      * rangeSize (lowerG, upperG)
      * rangeSize (lowerH, upperH)

instance (Ix a, Ix b, Ix c, Ix d, Ix e, Ix f, Ix g, Ix h, Ix i) => Ix (a, b, c, d, e, f, g, h, i) where
  range ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI)) =
    range (lowerA, upperA) >>= \a ->
    range (lowerB, upperB) >>= \b ->
    range (lowerC, upperC) >>= \c ->
    range (lowerD, upperD) >>= \d ->
    range (lowerE, upperE) >>= \e ->
    range (lowerF, upperF) >>= \f ->
    range (lowerG, upperG) >>= \g ->
    range (lowerH, upperH) >>= \h ->
    range (lowerI, upperI) >>= \i ->
    pure (a, b, c, d, e, f, g, h, i)
  unsafeIndex ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI)) (a, b, c, d, e, f, g, h, i) =
    indexStep (lowerI, upperI) i
      . indexStep (lowerH, upperH) h
      . indexStep (lowerG, upperG) g
      . indexStep (lowerF, upperF) f
      . indexStep (lowerE, upperE) e
      . indexStep (lowerD, upperD) d
      . indexStep (lowerC, upperC) c
      . indexStep (lowerB, upperB) b
      $ unsafeIndex (lowerA, upperA) a
  inRange ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI)) (a, b, c, d, e, f, g, h, i) =
    inRange (lowerA, upperA) a
      && inRange (lowerB, upperB) b
      && inRange (lowerC, upperC) c
      && inRange (lowerD, upperD) d
      && inRange (lowerE, upperE) e
      && inRange (lowerF, upperF) f
      && inRange (lowerG, upperG) g
      && inRange (lowerH, upperH) h
      && inRange (lowerI, upperI) i
  unsafeRangeSize ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI)) =
    rangeSize (lowerA, upperA)
      * rangeSize (lowerB, upperB)
      * rangeSize (lowerC, upperC)
      * rangeSize (lowerD, upperD)
      * rangeSize (lowerE, upperE)
      * rangeSize (lowerF, upperF)
      * rangeSize (lowerG, upperG)
      * rangeSize (lowerH, upperH)
      * rangeSize (lowerI, upperI)

instance (Ix a, Ix b, Ix c, Ix d, Ix e, Ix f, Ix g, Ix h, Ix i, Ix j) => Ix (a, b, c, d, e, f, g, h, i, j) where
  range ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ)) =
    range (lowerA, upperA) >>= \a ->
    range (lowerB, upperB) >>= \b ->
    range (lowerC, upperC) >>= \c ->
    range (lowerD, upperD) >>= \d ->
    range (lowerE, upperE) >>= \e ->
    range (lowerF, upperF) >>= \f ->
    range (lowerG, upperG) >>= \g ->
    range (lowerH, upperH) >>= \h ->
    range (lowerI, upperI) >>= \i ->
    range (lowerJ, upperJ) >>= \j ->
    pure (a, b, c, d, e, f, g, h, i, j)
  unsafeIndex ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ)) (a, b, c, d, e, f, g, h, i, j) =
    indexStep (lowerJ, upperJ) j
      . indexStep (lowerI, upperI) i
      . indexStep (lowerH, upperH) h
      . indexStep (lowerG, upperG) g
      . indexStep (lowerF, upperF) f
      . indexStep (lowerE, upperE) e
      . indexStep (lowerD, upperD) d
      . indexStep (lowerC, upperC) c
      . indexStep (lowerB, upperB) b
      $ unsafeIndex (lowerA, upperA) a
  inRange ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ)) (a, b, c, d, e, f, g, h, i, j) =
    inRange (lowerA, upperA) a
      && inRange (lowerB, upperB) b
      && inRange (lowerC, upperC) c
      && inRange (lowerD, upperD) d
      && inRange (lowerE, upperE) e
      && inRange (lowerF, upperF) f
      && inRange (lowerG, upperG) g
      && inRange (lowerH, upperH) h
      && inRange (lowerI, upperI) i
      && inRange (lowerJ, upperJ) j
  unsafeRangeSize ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ)) =
    rangeSize (lowerA, upperA)
      * rangeSize (lowerB, upperB)
      * rangeSize (lowerC, upperC)
      * rangeSize (lowerD, upperD)
      * rangeSize (lowerE, upperE)
      * rangeSize (lowerF, upperF)
      * rangeSize (lowerG, upperG)
      * rangeSize (lowerH, upperH)
      * rangeSize (lowerI, upperI)
      * rangeSize (lowerJ, upperJ)

instance (Ix a, Ix b, Ix c, Ix d, Ix e, Ix f, Ix g, Ix h, Ix i, Ix j, Ix k) => Ix (a, b, c, d, e, f, g, h, i, j, k) where
  range ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK)) =
    range (lowerA, upperA) >>= \a ->
    range (lowerB, upperB) >>= \b ->
    range (lowerC, upperC) >>= \c ->
    range (lowerD, upperD) >>= \d ->
    range (lowerE, upperE) >>= \e ->
    range (lowerF, upperF) >>= \f ->
    range (lowerG, upperG) >>= \g ->
    range (lowerH, upperH) >>= \h ->
    range (lowerI, upperI) >>= \i ->
    range (lowerJ, upperJ) >>= \j ->
    range (lowerK, upperK) >>= \k ->
    pure (a, b, c, d, e, f, g, h, i, j, k)
  unsafeIndex ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK)) (a, b, c, d, e, f, g, h, i, j, k) =
    indexStep (lowerK, upperK) k
      . indexStep (lowerJ, upperJ) j
      . indexStep (lowerI, upperI) i
      . indexStep (lowerH, upperH) h
      . indexStep (lowerG, upperG) g
      . indexStep (lowerF, upperF) f
      . indexStep (lowerE, upperE) e
      . indexStep (lowerD, upperD) d
      . indexStep (lowerC, upperC) c
      . indexStep (lowerB, upperB) b
      $ unsafeIndex (lowerA, upperA) a
  inRange ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK)) (a, b, c, d, e, f, g, h, i, j, k) =
    inRange (lowerA, upperA) a
      && inRange (lowerB, upperB) b
      && inRange (lowerC, upperC) c
      && inRange (lowerD, upperD) d
      && inRange (lowerE, upperE) e
      && inRange (lowerF, upperF) f
      && inRange (lowerG, upperG) g
      && inRange (lowerH, upperH) h
      && inRange (lowerI, upperI) i
      && inRange (lowerJ, upperJ) j
      && inRange (lowerK, upperK) k
  unsafeRangeSize ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK)) =
    rangeSize (lowerA, upperA)
      * rangeSize (lowerB, upperB)
      * rangeSize (lowerC, upperC)
      * rangeSize (lowerD, upperD)
      * rangeSize (lowerE, upperE)
      * rangeSize (lowerF, upperF)
      * rangeSize (lowerG, upperG)
      * rangeSize (lowerH, upperH)
      * rangeSize (lowerI, upperI)
      * rangeSize (lowerJ, upperJ)
      * rangeSize (lowerK, upperK)

instance (Ix a, Ix b, Ix c, Ix d, Ix e, Ix f, Ix g, Ix h, Ix i, Ix j, Ix k, Ix l) => Ix (a, b, c, d, e, f, g, h, i, j, k, l) where
  range ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL)) =
    range (lowerA, upperA) >>= \a ->
    range (lowerB, upperB) >>= \b ->
    range (lowerC, upperC) >>= \c ->
    range (lowerD, upperD) >>= \d ->
    range (lowerE, upperE) >>= \e ->
    range (lowerF, upperF) >>= \f ->
    range (lowerG, upperG) >>= \g ->
    range (lowerH, upperH) >>= \h ->
    range (lowerI, upperI) >>= \i ->
    range (lowerJ, upperJ) >>= \j ->
    range (lowerK, upperK) >>= \k ->
    range (lowerL, upperL) >>= \l ->
    pure (a, b, c, d, e, f, g, h, i, j, k, l)
  unsafeIndex ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL)) (a, b, c, d, e, f, g, h, i, j, k, l) =
    indexStep (lowerL, upperL) l
      . indexStep (lowerK, upperK) k
      . indexStep (lowerJ, upperJ) j
      . indexStep (lowerI, upperI) i
      . indexStep (lowerH, upperH) h
      . indexStep (lowerG, upperG) g
      . indexStep (lowerF, upperF) f
      . indexStep (lowerE, upperE) e
      . indexStep (lowerD, upperD) d
      . indexStep (lowerC, upperC) c
      . indexStep (lowerB, upperB) b
      $ unsafeIndex (lowerA, upperA) a
  inRange ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL)) (a, b, c, d, e, f, g, h, i, j, k, l) =
    inRange (lowerA, upperA) a
      && inRange (lowerB, upperB) b
      && inRange (lowerC, upperC) c
      && inRange (lowerD, upperD) d
      && inRange (lowerE, upperE) e
      && inRange (lowerF, upperF) f
      && inRange (lowerG, upperG) g
      && inRange (lowerH, upperH) h
      && inRange (lowerI, upperI) i
      && inRange (lowerJ, upperJ) j
      && inRange (lowerK, upperK) k
      && inRange (lowerL, upperL) l
  unsafeRangeSize ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL)) =
    rangeSize (lowerA, upperA)
      * rangeSize (lowerB, upperB)
      * rangeSize (lowerC, upperC)
      * rangeSize (lowerD, upperD)
      * rangeSize (lowerE, upperE)
      * rangeSize (lowerF, upperF)
      * rangeSize (lowerG, upperG)
      * rangeSize (lowerH, upperH)
      * rangeSize (lowerI, upperI)
      * rangeSize (lowerJ, upperJ)
      * rangeSize (lowerK, upperK)
      * rangeSize (lowerL, upperL)

instance (Ix a, Ix b, Ix c, Ix d, Ix e, Ix f, Ix g, Ix h, Ix i, Ix j, Ix k, Ix l, Ix m) => Ix (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  range ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL, lowerM), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL, upperM)) =
    range (lowerA, upperA) >>= \a ->
    range (lowerB, upperB) >>= \b ->
    range (lowerC, upperC) >>= \c ->
    range (lowerD, upperD) >>= \d ->
    range (lowerE, upperE) >>= \e ->
    range (lowerF, upperF) >>= \f ->
    range (lowerG, upperG) >>= \g ->
    range (lowerH, upperH) >>= \h ->
    range (lowerI, upperI) >>= \i ->
    range (lowerJ, upperJ) >>= \j ->
    range (lowerK, upperK) >>= \k ->
    range (lowerL, upperL) >>= \l ->
    range (lowerM, upperM) >>= \m ->
    pure (a, b, c, d, e, f, g, h, i, j, k, l, m)
  unsafeIndex ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL, lowerM), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL, upperM)) (a, b, c, d, e, f, g, h, i, j, k, l, m) =
    indexStep (lowerM, upperM) m
      . indexStep (lowerL, upperL) l
      . indexStep (lowerK, upperK) k
      . indexStep (lowerJ, upperJ) j
      . indexStep (lowerI, upperI) i
      . indexStep (lowerH, upperH) h
      . indexStep (lowerG, upperG) g
      . indexStep (lowerF, upperF) f
      . indexStep (lowerE, upperE) e
      . indexStep (lowerD, upperD) d
      . indexStep (lowerC, upperC) c
      . indexStep (lowerB, upperB) b
      $ unsafeIndex (lowerA, upperA) a
  inRange ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL, lowerM), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL, upperM)) (a, b, c, d, e, f, g, h, i, j, k, l, m) =
    inRange (lowerA, upperA) a
      && inRange (lowerB, upperB) b
      && inRange (lowerC, upperC) c
      && inRange (lowerD, upperD) d
      && inRange (lowerE, upperE) e
      && inRange (lowerF, upperF) f
      && inRange (lowerG, upperG) g
      && inRange (lowerH, upperH) h
      && inRange (lowerI, upperI) i
      && inRange (lowerJ, upperJ) j
      && inRange (lowerK, upperK) k
      && inRange (lowerL, upperL) l
      && inRange (lowerM, upperM) m
  unsafeRangeSize ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL, lowerM), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL, upperM)) =
    rangeSize (lowerA, upperA)
      * rangeSize (lowerB, upperB)
      * rangeSize (lowerC, upperC)
      * rangeSize (lowerD, upperD)
      * rangeSize (lowerE, upperE)
      * rangeSize (lowerF, upperF)
      * rangeSize (lowerG, upperG)
      * rangeSize (lowerH, upperH)
      * rangeSize (lowerI, upperI)
      * rangeSize (lowerJ, upperJ)
      * rangeSize (lowerK, upperK)
      * rangeSize (lowerL, upperL)
      * rangeSize (lowerM, upperM)

instance (Ix a, Ix b, Ix c, Ix d, Ix e, Ix f, Ix g, Ix h, Ix i, Ix j, Ix k, Ix l, Ix m, Ix n) => Ix (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  range ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL, lowerM, lowerN), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL, upperM, upperN)) =
    range (lowerA, upperA) >>= \a ->
    range (lowerB, upperB) >>= \b ->
    range (lowerC, upperC) >>= \c ->
    range (lowerD, upperD) >>= \d ->
    range (lowerE, upperE) >>= \e ->
    range (lowerF, upperF) >>= \f ->
    range (lowerG, upperG) >>= \g ->
    range (lowerH, upperH) >>= \h ->
    range (lowerI, upperI) >>= \i ->
    range (lowerJ, upperJ) >>= \j ->
    range (lowerK, upperK) >>= \k ->
    range (lowerL, upperL) >>= \l ->
    range (lowerM, upperM) >>= \m ->
    range (lowerN, upperN) >>= \n ->
    pure (a, b, c, d, e, f, g, h, i, j, k, l, m, n)
  unsafeIndex ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL, lowerM, lowerN), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL, upperM, upperN)) (a, b, c, d, e, f, g, h, i, j, k, l, m, n) =
    indexStep (lowerN, upperN) n
      . indexStep (lowerM, upperM) m
      . indexStep (lowerL, upperL) l
      . indexStep (lowerK, upperK) k
      . indexStep (lowerJ, upperJ) j
      . indexStep (lowerI, upperI) i
      . indexStep (lowerH, upperH) h
      . indexStep (lowerG, upperG) g
      . indexStep (lowerF, upperF) f
      . indexStep (lowerE, upperE) e
      . indexStep (lowerD, upperD) d
      . indexStep (lowerC, upperC) c
      . indexStep (lowerB, upperB) b
      $ unsafeIndex (lowerA, upperA) a
  inRange ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL, lowerM, lowerN), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL, upperM, upperN)) (a, b, c, d, e, f, g, h, i, j, k, l, m, n) =
    inRange (lowerA, upperA) a
      && inRange (lowerB, upperB) b
      && inRange (lowerC, upperC) c
      && inRange (lowerD, upperD) d
      && inRange (lowerE, upperE) e
      && inRange (lowerF, upperF) f
      && inRange (lowerG, upperG) g
      && inRange (lowerH, upperH) h
      && inRange (lowerI, upperI) i
      && inRange (lowerJ, upperJ) j
      && inRange (lowerK, upperK) k
      && inRange (lowerL, upperL) l
      && inRange (lowerM, upperM) m
      && inRange (lowerN, upperN) n
  unsafeRangeSize ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL, lowerM, lowerN), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL, upperM, upperN)) =
    rangeSize (lowerA, upperA)
      * rangeSize (lowerB, upperB)
      * rangeSize (lowerC, upperC)
      * rangeSize (lowerD, upperD)
      * rangeSize (lowerE, upperE)
      * rangeSize (lowerF, upperF)
      * rangeSize (lowerG, upperG)
      * rangeSize (lowerH, upperH)
      * rangeSize (lowerI, upperI)
      * rangeSize (lowerJ, upperJ)
      * rangeSize (lowerK, upperK)
      * rangeSize (lowerL, upperL)
      * rangeSize (lowerM, upperM)
      * rangeSize (lowerN, upperN)

instance (Ix a, Ix b, Ix c, Ix d, Ix e, Ix f, Ix g, Ix h, Ix i, Ix j, Ix k, Ix l, Ix m, Ix n, Ix o) => Ix (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  range ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL, lowerM, lowerN, lowerO), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL, upperM, upperN, upperO)) =
    range (lowerA, upperA) >>= \a ->
    range (lowerB, upperB) >>= \b ->
    range (lowerC, upperC) >>= \c ->
    range (lowerD, upperD) >>= \d ->
    range (lowerE, upperE) >>= \e ->
    range (lowerF, upperF) >>= \f ->
    range (lowerG, upperG) >>= \g ->
    range (lowerH, upperH) >>= \h ->
    range (lowerI, upperI) >>= \i ->
    range (lowerJ, upperJ) >>= \j ->
    range (lowerK, upperK) >>= \k ->
    range (lowerL, upperL) >>= \l ->
    range (lowerM, upperM) >>= \m ->
    range (lowerN, upperN) >>= \n ->
    range (lowerO, upperO) >>= \o ->
    pure (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o)
  unsafeIndex ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL, lowerM, lowerN, lowerO), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL, upperM, upperN, upperO)) (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) =
    indexStep (lowerO, upperO) o
      . indexStep (lowerN, upperN) n
      . indexStep (lowerM, upperM) m
      . indexStep (lowerL, upperL) l
      . indexStep (lowerK, upperK) k
      . indexStep (lowerJ, upperJ) j
      . indexStep (lowerI, upperI) i
      . indexStep (lowerH, upperH) h
      . indexStep (lowerG, upperG) g
      . indexStep (lowerF, upperF) f
      . indexStep (lowerE, upperE) e
      . indexStep (lowerD, upperD) d
      . indexStep (lowerC, upperC) c
      . indexStep (lowerB, upperB) b
      $ unsafeIndex (lowerA, upperA) a
  inRange ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL, lowerM, lowerN, lowerO), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL, upperM, upperN, upperO)) (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) =
    inRange (lowerA, upperA) a
      && inRange (lowerB, upperB) b
      && inRange (lowerC, upperC) c
      && inRange (lowerD, upperD) d
      && inRange (lowerE, upperE) e
      && inRange (lowerF, upperF) f
      && inRange (lowerG, upperG) g
      && inRange (lowerH, upperH) h
      && inRange (lowerI, upperI) i
      && inRange (lowerJ, upperJ) j
      && inRange (lowerK, upperK) k
      && inRange (lowerL, upperL) l
      && inRange (lowerM, upperM) m
      && inRange (lowerN, upperN) n
      && inRange (lowerO, upperO) o
  unsafeRangeSize ((lowerA, lowerB, lowerC, lowerD, lowerE, lowerF, lowerG, lowerH, lowerI, lowerJ, lowerK, lowerL, lowerM, lowerN, lowerO), (upperA, upperB, upperC, upperD, upperE, upperF, upperG, upperH, upperI, upperJ, upperK, upperL, upperM, upperN, upperO)) =
    rangeSize (lowerA, upperA)
      * rangeSize (lowerB, upperB)
      * rangeSize (lowerC, upperC)
      * rangeSize (lowerD, upperD)
      * rangeSize (lowerE, upperE)
      * rangeSize (lowerF, upperF)
      * rangeSize (lowerG, upperG)
      * rangeSize (lowerH, upperH)
      * rangeSize (lowerI, upperI)
      * rangeSize (lowerJ, upperJ)
      * rangeSize (lowerK, upperK)
      * rangeSize (lowerL, upperL)
      * rangeSize (lowerM, upperM)
      * rangeSize (lowerN, upperN)
      * rangeSize (lowerO, upperO)

-- | Add the index of one more component to the index of the components
-- before it, in row-major order.
indexStep :: (Ix a) => (a, a) -> a -> Int -> Int
indexStep bounds value previous = previous * rangeSize bounds + unsafeIndex bounds value

enumBounds :: (Enum a) => (a, a) -> [a]
enumBounds (lower, upper) = enumFromTo lower upper

enumInRange :: (Enum a) => (a, a) -> a -> Bool
enumInRange = enumInRangeBy fromEnum

enumInRangeBy :: (a -> Int) -> (a, a) -> a -> Bool
enumInRangeBy toIndex (lower, upper) value =
  toIndex lower <= toIndex value && toIndex value <= toIndex upper

orderingRange :: (Ordering, Ordering) -> [Ordering]
orderingRange (LT, LT) = [LT]
orderingRange (LT, EQ) = [LT, EQ]
orderingRange (LT, GT) = [LT, EQ, GT]
orderingRange (EQ, EQ) = [EQ]
orderingRange (EQ, GT) = [EQ, GT]
orderingRange (GT, GT) = [GT]
orderingRange _ = []

orderingIndex :: Ordering -> Int
orderingIndex LT = 0
orderingIndex EQ = 1
orderingIndex GT = 2
