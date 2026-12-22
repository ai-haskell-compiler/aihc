{-# LANGUAGE MagicHash #-}

module GHC.Internal.Classes
  ( Eq (..),
    Ord (..),
    Ordering (..),
  )
where

import GHC.Internal.Data.Bool (not, (&&))
import GHC.Internal.Data.Either (Either (..))
import GHC.Classes (Eq (..), Ord (..))
import GHC.Internal.Base (compareWord#)
import GHC.Internal.Int (Int (..), Int16 (..), Int32 (..), Int64 (..), Int8 (..))
import GHC.Internal.Integer (Integer, compareInteger#, eqInteger#)
import GHC.Prim
  ( Int#,
    Word#,
    compareInt#,
    eqWord#,
    eqWord16#,
    eqWord32#,
    eqWord64#,
    eqWord8#,
    geWord#,
    geWord16#,
    geWord32#,
    geWord64#,
    geWord8#,
    gtWord#,
    gtWord16#,
    gtWord32#,
    gtWord64#,
    gtWord8#,
    int16ToInt#,
    int32ToInt#,
    int64ToInt#,
    int8ToInt#,
    leWord#,
    leWord16#,
    leWord32#,
    leWord64#,
    leWord8#,
    ltWord#,
    ltWord16#,
    ltWord32#,
    ltWord64#,
    ltWord8#,
    ord#,
    (<#),
    (<=#),
    (==#),
    (>#),
    (>=#),
  )
import GHC.Prim.Base (List (..), Maybe (..))
import GHC.Tuple (Solo (..))
import GHC.Types (Bool (..), Char (..), Ordering (..), isTrue#)
import GHC.Internal.Word (Word (..), Word16 (..), Word32 (..), Word64 (..), Word8 (..))

instance Eq Bool where
  False == False = True
  False == True = False
  True == False = False
  True == True = True

  left /= right = not (left == right)

instance Eq Int where
  I# left == I# right =
    case (==#) left right of
      0# -> False
      _ -> True

  left /= right = not (left == right)

instance Eq Integer where
  left == right =
    case eqInteger# left right of
      0# -> False
      _ -> True

  left /= right = not (left == right)

instance Eq Ordering where
  LT == LT = True
  EQ == EQ = True
  GT == GT = True
  _ == _ = False

  left /= right = not (left == right)

instance Eq Word where
  W# left == W# right = wordEquals left right
  left /= right = not (left == right)

instance Eq Word8 where
  W8# left == W8# right = isTrue# (eqWord8# left right)
  left /= right = not (left == right)

instance Eq Word16 where
  W16# left == W16# right = isTrue# (eqWord16# left right)
  left /= right = not (left == right)

instance Eq Word32 where
  W32# left == W32# right = isTrue# (eqWord32# left right)
  left /= right = not (left == right)

instance Eq Word64 where
  W64# left == W64# right = isTrue# (eqWord64# left right)
  left /= right = not (left == right)

instance Eq Int8 where
  I8# left == I8# right = intEquals (int8ToInt# left) (int8ToInt# right)
  left /= right = not (left == right)

instance Eq Int16 where
  I16# left == I16# right = intEquals (int16ToInt# left) (int16ToInt# right)
  left /= right = not (left == right)

instance Eq Int32 where
  I32# left == I32# right = intEquals (int32ToInt# left) (int32ToInt# right)
  left /= right = not (left == right)

instance Eq Int64 where
  I64# left == I64# right = intEquals (int64ToInt# left) (int64ToInt# right)
  left /= right = not (left == right)

instance Ord Bool where
  compare = compareBool
  left < right = classesLessBy compareBool left right
  left <= right = classesLessOrEqualBy compareBool left right
  left > right = classesGreaterBy compareBool left right
  left >= right = classesGreaterOrEqualBy compareBool left right
  max = classesMaxBy compareBool
  min = classesMinBy compareBool

instance Ord Int where
  compare = compareInt
  I# left < I# right = isTrue# ((<#) left right)
  I# left <= I# right = isTrue# ((<=#) left right)
  I# left > I# right = isTrue# ((>#) left right)
  I# left >= I# right = isTrue# ((>=#) left right)
  max left right = if left <= right then right else left
  min left right = if left <= right then left else right

instance Ord Integer where
  compare = compareInteger
  left < right = classesLessBy compareInteger left right
  left <= right = classesLessOrEqualBy compareInteger left right
  left > right = classesGreaterBy compareInteger left right
  left >= right = classesGreaterOrEqualBy compareInteger left right
  max = classesMaxBy compareInteger
  min = classesMinBy compareInteger

instance Ord Ordering where
  compare = compareOrdering
  left < right = classesLessBy compareOrdering left right
  left <= right = classesLessOrEqualBy compareOrdering left right
  left > right = classesGreaterBy compareOrdering left right
  left >= right = classesGreaterOrEqualBy compareOrdering left right
  max = classesMaxBy compareOrdering
  min = classesMinBy compareOrdering

instance Ord Word where
  compare = compareWord
  W# left < W# right = isTrue# (ltWord# left right)
  W# left <= W# right = isTrue# (leWord# left right)
  W# left > W# right = isTrue# (gtWord# left right)
  W# left >= W# right = isTrue# (geWord# left right)
  max left right = if left <= right then right else left
  min left right = if left <= right then left else right

instance Ord Word8 where
  compare = compareWord8
  W8# left < W8# right = isTrue# (ltWord8# left right)
  W8# left <= W8# right = isTrue# (leWord8# left right)
  W8# left > W8# right = isTrue# (gtWord8# left right)
  W8# left >= W8# right = isTrue# (geWord8# left right)
  max left right = if left <= right then right else left
  min left right = if left <= right then left else right

instance Ord Word16 where
  compare = compareWord16
  W16# left < W16# right = isTrue# (ltWord16# left right)
  W16# left <= W16# right = isTrue# (leWord16# left right)
  W16# left > W16# right = isTrue# (gtWord16# left right)
  W16# left >= W16# right = isTrue# (geWord16# left right)
  max left right = if left <= right then right else left
  min left right = if left <= right then left else right

instance Ord Word32 where
  compare = compareWord32
  W32# left < W32# right = isTrue# (ltWord32# left right)
  W32# left <= W32# right = isTrue# (leWord32# left right)
  W32# left > W32# right = isTrue# (gtWord32# left right)
  W32# left >= W32# right = isTrue# (geWord32# left right)
  max left right = if left <= right then right else left
  min left right = if left <= right then left else right

instance Ord Word64 where
  compare = compareWord64
  W64# left < W64# right = isTrue# (ltWord64# left right)
  W64# left <= W64# right = isTrue# (leWord64# left right)
  W64# left > W64# right = isTrue# (gtWord64# left right)
  W64# left >= W64# right = isTrue# (geWord64# left right)
  max left right = if left <= right then right else left
  min left right = if left <= right then left else right

instance Ord Int8 where
  compare = compareInt8
  I8# left < I8# right = isTrue# ((<#) (int8ToInt# left) (int8ToInt# right))
  I8# left <= I8# right = isTrue# ((<=#) (int8ToInt# left) (int8ToInt# right))
  I8# left > I8# right = isTrue# ((>#) (int8ToInt# left) (int8ToInt# right))
  I8# left >= I8# right = isTrue# ((>=#) (int8ToInt# left) (int8ToInt# right))
  max left right = if left <= right then right else left
  min left right = if left <= right then left else right

instance Ord Int16 where
  compare = compareInt16
  I16# left < I16# right = isTrue# ((<#) (int16ToInt# left) (int16ToInt# right))
  I16# left <= I16# right = isTrue# ((<=#) (int16ToInt# left) (int16ToInt# right))
  I16# left > I16# right = isTrue# ((>#) (int16ToInt# left) (int16ToInt# right))
  I16# left >= I16# right = isTrue# ((>=#) (int16ToInt# left) (int16ToInt# right))
  max left right = if left <= right then right else left
  min left right = if left <= right then left else right

instance Ord Int32 where
  compare = compareInt32
  I32# left < I32# right = isTrue# ((<#) (int32ToInt# left) (int32ToInt# right))
  I32# left <= I32# right = isTrue# ((<=#) (int32ToInt# left) (int32ToInt# right))
  I32# left > I32# right = isTrue# ((>#) (int32ToInt# left) (int32ToInt# right))
  I32# left >= I32# right = isTrue# ((>=#) (int32ToInt# left) (int32ToInt# right))
  max left right = if left <= right then right else left
  min left right = if left <= right then left else right

instance Ord Int64 where
  compare = compareInt64
  I64# left < I64# right = isTrue# ((<#) (int64ToInt# left) (int64ToInt# right))
  I64# left <= I64# right = isTrue# ((<=#) (int64ToInt# left) (int64ToInt# right))
  I64# left > I64# right = isTrue# ((>#) (int64ToInt# left) (int64ToInt# right))
  I64# left >= I64# right = isTrue# ((>=#) (int64ToInt# left) (int64ToInt# right))
  max left right = if left <= right then right else left
  min left right = if left <= right then left else right

compareBool :: Bool -> Bool -> Ordering
compareBool False False = EQ
compareBool False True = LT
compareBool True False = GT
compareBool True True = EQ

compareInt :: Int -> Int -> Ordering
compareInt (I# left) (I# right) = orderingFromInt# (compareInt# left right)

compareInteger :: Integer -> Integer -> Ordering
compareInteger left right = orderingFromInt# (compareInteger# left right)

compareOrdering :: Ordering -> Ordering -> Ordering
compareOrdering LT LT = EQ
compareOrdering LT _ = LT
compareOrdering EQ LT = GT
compareOrdering EQ EQ = EQ
compareOrdering EQ GT = LT
compareOrdering GT GT = EQ
compareOrdering GT _ = GT

compareWord :: Word -> Word -> Ordering
compareWord (W# left) (W# right) = compareWord# left right

compareWord8 :: Word8 -> Word8 -> Ordering
compareWord8 (W8# left) (W8# right) =
  case eqWord8# left right of
    0# ->
      case ltWord8# left right of
        0# -> GT
        _ -> LT
    _ -> EQ

compareWord16 :: Word16 -> Word16 -> Ordering
compareWord16 (W16# left) (W16# right) =
  case eqWord16# left right of
    0# ->
      case ltWord16# left right of
        0# -> GT
        _ -> LT
    _ -> EQ

compareWord32 :: Word32 -> Word32 -> Ordering
compareWord32 (W32# left) (W32# right) =
  case eqWord32# left right of
    0# ->
      case ltWord32# left right of
        0# -> GT
        _ -> LT
    _ -> EQ

compareWord64 :: Word64 -> Word64 -> Ordering
compareWord64 (W64# left) (W64# right) =
  case eqWord64# left right of
    0# ->
      case ltWord64# left right of
        0# -> GT
        _ -> LT
    _ -> EQ

compareInt8 :: Int8 -> Int8 -> Ordering
compareInt8 (I8# left) (I8# right) = orderingFromInt# (compareInt# (int8ToInt# left) (int8ToInt# right))

compareInt16 :: Int16 -> Int16 -> Ordering
compareInt16 (I16# left) (I16# right) = orderingFromInt# (compareInt# (int16ToInt# left) (int16ToInt# right))

compareInt32 :: Int32 -> Int32 -> Ordering
compareInt32 (I32# left) (I32# right) = orderingFromInt# (compareInt# (int32ToInt# left) (int32ToInt# right))

compareInt64 :: Int64 -> Int64 -> Ordering
compareInt64 (I64# left) (I64# right) = orderingFromInt# (compareInt# (int64ToInt# left) (int64ToInt# right))

intEquals :: Int# -> Int# -> Bool
intEquals left right =
  case (==#) left right of
    0# -> False
    _ -> True

wordEquals :: Word# -> Word# -> Bool
wordEquals left right =
  case eqWord# left right of
    0# -> False
    _ -> True

orderingFromInt# :: Int# -> Ordering
orderingFromInt# value =
  case value of
    0# -> EQ
    1# -> GT
    _ -> LT

classesLessBy :: (a -> a -> Ordering) -> a -> a -> Bool
classesLessBy comparison left right =
  case comparison left right of
    LT -> True
    _ -> False

classesLessOrEqualBy :: (a -> a -> Ordering) -> a -> a -> Bool
classesLessOrEqualBy comparison left right =
  case comparison left right of
    GT -> False
    _ -> True

classesGreaterBy :: (a -> a -> Ordering) -> a -> a -> Bool
classesGreaterBy comparison left right =
  case comparison left right of
    GT -> True
    _ -> False

classesGreaterOrEqualBy :: (a -> a -> Ordering) -> a -> a -> Bool
classesGreaterOrEqualBy comparison left right =
  case comparison left right of
    LT -> False
    _ -> True

classesMaxBy :: (a -> a -> Ordering) -> a -> a -> a
classesMaxBy comparison left right =
  case comparison left right of
    GT -> left
    _ -> right

classesMinBy :: (a -> a -> Ordering) -> a -> a -> a
classesMinBy comparison left right =
  case comparison left right of
    GT -> right
    _ -> left

instance Eq Char where
  C# x == C# y =
    case (==#) (ord# x) (ord# y) of
      0# -> False
      _ -> True

  x /= y = not (x == y)

instance Ord Char where
  compare = compareChar
  C# left < C# right = isTrue# ((<#) (ord# left) (ord# right))
  C# left <= C# right = isTrue# ((<=#) (ord# left) (ord# right))
  C# left > C# right = isTrue# ((>#) (ord# left) (ord# right))
  C# left >= C# right = isTrue# ((>=#) (ord# left) (ord# right))
  max left right = if left <= right then right else left
  min left right = if left <= right then left else right

compareChar :: Char -> Char -> Ordering
compareChar (C# x) (C# y) = orderingFromInt# (compareInt# (ord# x) (ord# y))

instance Eq () where
  () == () = True
  () /= () = False

instance (Eq a) => Eq [a] where
  [] == [] = True
  [] == (_ : _) = False
  (_ : _) == [] = False
  (x : xs) == (y : ys) = x == y && xs == ys

  xs /= ys = not (xs == ys)

instance (Eq a) => Eq (Maybe a) where
  Nothing == Nothing = True
  Nothing == Just _ = False
  Just _ == Nothing = False
  Just x == Just y = x == y

  x /= y = not (x == y)

instance (Eq a, Eq b) => Eq (Either a b) where
  Left x == Left y = x == y
  Left _ == Right _ = False
  Right _ == Left _ = False
  Right x == Right y = x == y

  x /= y = not (x == y)

instance (Eq a, Eq b) => Eq (a, b) where
  (leftA, leftB) == (rightA, rightB) = leftA == rightA && leftB == rightB
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c) => Eq (a, b, c) where
  (leftA, leftB, leftC) == (rightA, rightB, rightC) =
    leftA == rightA && leftB == rightB && leftC == rightC
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c, Eq d) => Eq (a, b, c, d) where
  (leftA, leftB, leftC, leftD) == (rightA, rightB, rightC, rightD) =
    leftA == rightA && leftB == rightB && leftC == rightC && leftD == rightD
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c, Eq d, Eq e) => Eq (a, b, c, d, e) where
  (leftA, leftB, leftC, leftD, leftE) == (rightA, rightB, rightC, rightD, rightE) =
    leftA == rightA && leftB == rightB && leftC == rightC && leftD == rightD && leftE == rightE
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f) => Eq (a, b, c, d, e, f) where
  (leftA, leftB, leftC, leftD, leftE, leftF) == (rightA, rightB, rightC, rightD, rightE, rightF) =
    (leftA == rightA && leftB == rightB && leftC == rightC)
      && (leftD == rightD && leftE == rightE && leftF == rightF)
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g) => Eq (a, b, c, d, e, f, g) where
  (leftA, leftB, leftC, leftD, leftE, leftF, leftG) == (rightA, rightB, rightC, rightD, rightE, rightF, rightG) =
    (leftA == rightA && leftB == rightB && leftC == rightC)
      && (leftD == rightD && leftE == rightE && leftF == rightF && leftG == rightG)
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h) => Eq (a, b, c, d, e, f, g, h) where
  (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH) == (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH) =
    leftA == rightA && leftB == rightB && leftC == rightC && leftD == rightD && leftE == rightE && leftF == rightF && leftG == rightG && leftH == rightH
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i) => Eq (a, b, c, d, e, f, g, h, i) where
  (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI) == (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI) =
    leftA == rightA && leftB == rightB && leftC == rightC && leftD == rightD && leftE == rightE && leftF == rightF && leftG == rightG && leftH == rightH && leftI == rightI
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i, Eq j) => Eq (a, b, c, d, e, f, g, h, i, j) where
  (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ) == (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ) =
    leftA == rightA && leftB == rightB && leftC == rightC && leftD == rightD && leftE == rightE && leftF == rightF && leftG == rightG && leftH == rightH && leftI == rightI && leftJ == rightJ
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i, Eq j, Eq k) => Eq (a, b, c, d, e, f, g, h, i, j, k) where
  (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK) == (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK) =
    leftA == rightA && leftB == rightB && leftC == rightC && leftD == rightD && leftE == rightE && leftF == rightF && leftG == rightG && leftH == rightH && leftI == rightI && leftJ == rightJ && leftK == rightK
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i, Eq j, Eq k, Eq l) => Eq (a, b, c, d, e, f, g, h, i, j, k, l) where
  (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK, leftL) == (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK, rightL) =
    leftA == rightA && leftB == rightB && leftC == rightC && leftD == rightD && leftE == rightE && leftF == rightF && leftG == rightG && leftH == rightH && leftI == rightI && leftJ == rightJ && leftK == rightK && leftL == rightL
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i, Eq j, Eq k, Eq l, Eq m) => Eq (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK, leftL, leftM) == (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK, rightL, rightM) =
    leftA == rightA && leftB == rightB && leftC == rightC && leftD == rightD && leftE == rightE && leftF == rightF && leftG == rightG && leftH == rightH && leftI == rightI && leftJ == rightJ && leftK == rightK && leftL == rightL && leftM == rightM
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i, Eq j, Eq k, Eq l, Eq m, Eq n) => Eq (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK, leftL, leftM, leftN) == (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK, rightL, rightM, rightN) =
    leftA == rightA && leftB == rightB && leftC == rightC && leftD == rightD && leftE == rightE && leftF == rightF && leftG == rightG && leftH == rightH && leftI == rightI && leftJ == rightJ && leftK == rightK && leftL == rightL && leftM == rightM && leftN == rightN
  left /= right = not (left == right)

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i, Eq j, Eq k, Eq l, Eq m, Eq n, Eq o) => Eq (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK, leftL, leftM, leftN, leftO) == (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK, rightL, rightM, rightN, rightO) =
    leftA == rightA && leftB == rightB && leftC == rightC && leftD == rightD && leftE == rightE && leftF == rightF && leftG == rightG && leftH == rightH && leftI == rightI && leftJ == rightJ && leftK == rightK && leftL == rightL && leftM == rightM && leftN == rightN && leftO == rightO
  left /= right = not (left == right)

instance (Eq a) => Eq (Solo a) where
  MkSolo left == MkSolo right = left == right
  left /= right = not (left == right)

instance (Ord a) => Ord [a] where
  compare = compareList
  xs < ys = lessBy compareList xs ys
  xs <= ys = lessOrEqualBy compareList xs ys
  xs > ys = greaterBy compareList xs ys
  xs >= ys = greaterOrEqualBy compareList xs ys
  max = maxBy compareList
  min = minBy compareList

instance Ord () where
  compare () () = EQ
  () < () = False
  () <= () = True
  () > () = False
  () >= () = True
  max () () = ()
  min () () = ()

instance (Ord a) => Ord (Maybe a) where
  compare = compareMaybe
  x < y = lessBy compareMaybe x y
  x <= y = lessOrEqualBy compareMaybe x y
  x > y = greaterBy compareMaybe x y
  x >= y = greaterOrEqualBy compareMaybe x y
  max = maxBy compareMaybe
  min = minBy compareMaybe

instance (Ord a, Ord b) => Ord (Either a b) where
  compare = compareEither
  x < y = lessBy compareEither x y
  x <= y = lessOrEqualBy compareEither x y
  x > y = greaterBy compareEither x y
  x >= y = greaterOrEqualBy compareEither x y
  max = maxBy compareEither
  min = minBy compareEither

instance (Ord a) => Ord (Solo a) where
  compare = compareSolo
  left < right = lessBy compareSolo left right
  left <= right = lessOrEqualBy compareSolo left right
  left > right = greaterBy compareSolo left right
  left >= right = greaterOrEqualBy compareSolo left right
  max = maxBy compareSolo
  min = minBy compareSolo

instance (Ord a, Ord b) => Ord (a, b) where
  compare = comparePair
  left < right = lessBy comparePair left right
  left <= right = lessOrEqualBy comparePair left right
  left > right = greaterBy comparePair left right
  left >= right = greaterOrEqualBy comparePair left right
  max = maxBy comparePair
  min = minBy comparePair

instance (Ord a, Ord b, Ord c) => Ord (a, b, c) where
  compare = compareTriple
  left < right = lessBy compareTriple left right
  left <= right = lessOrEqualBy compareTriple left right
  left > right = greaterBy compareTriple left right
  left >= right = greaterOrEqualBy compareTriple left right
  max = maxBy compareTriple
  min = minBy compareTriple

instance (Ord a, Ord b, Ord c, Ord d) => Ord (a, b, c, d) where
  compare = compareQuadruple
  left < right = lessBy compareQuadruple left right
  left <= right = lessOrEqualBy compareQuadruple left right
  left > right = greaterBy compareQuadruple left right
  left >= right = greaterOrEqualBy compareQuadruple left right
  max = maxBy compareQuadruple
  min = minBy compareQuadruple

instance (Ord a, Ord b, Ord c, Ord d, Ord e) => Ord (a, b, c, d, e) where
  compare = compareQuintuple
  left < right = lessBy compareQuintuple left right
  left <= right = lessOrEqualBy compareQuintuple left right
  left > right = greaterBy compareQuintuple left right
  left >= right = greaterOrEqualBy compareQuintuple left right
  max = maxBy compareQuintuple
  min = minBy compareQuintuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f) => Ord (a, b, c, d, e, f) where
  compare = compareSextuple
  left < right = lessBy compareSextuple left right
  left <= right = lessOrEqualBy compareSextuple left right
  left > right = greaterBy compareSextuple left right
  left >= right = greaterOrEqualBy compareSextuple left right
  max = maxBy compareSextuple
  min = minBy compareSextuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g) => Ord (a, b, c, d, e, f, g) where
  compare = compareSeptuple
  left < right = lessBy compareSeptuple left right
  left <= right = lessOrEqualBy compareSeptuple left right
  left > right = greaterBy compareSeptuple left right
  left >= right = greaterOrEqualBy compareSeptuple left right
  max = maxBy compareSeptuple
  min = minBy compareSeptuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h) => Ord (a, b, c, d, e, f, g, h) where
  compare = compareOctuple
  left < right = lessBy compareOctuple left right
  left <= right = lessOrEqualBy compareOctuple left right
  left > right = greaterBy compareOctuple left right
  left >= right = greaterOrEqualBy compareOctuple left right
  max = maxBy compareOctuple
  min = minBy compareOctuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i) => Ord (a, b, c, d, e, f, g, h, i) where
  compare = compareNonuple
  left < right = lessBy compareNonuple left right
  left <= right = lessOrEqualBy compareNonuple left right
  left > right = greaterBy compareNonuple left right
  left >= right = greaterOrEqualBy compareNonuple left right
  max = maxBy compareNonuple
  min = minBy compareNonuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j) => Ord (a, b, c, d, e, f, g, h, i, j) where
  compare = compareDecuple
  left < right = lessBy compareDecuple left right
  left <= right = lessOrEqualBy compareDecuple left right
  left > right = greaterBy compareDecuple left right
  left >= right = greaterOrEqualBy compareDecuple left right
  max = maxBy compareDecuple
  min = minBy compareDecuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k) => Ord (a, b, c, d, e, f, g, h, i, j, k) where
  compare = compareUndecuple
  left < right = lessBy compareUndecuple left right
  left <= right = lessOrEqualBy compareUndecuple left right
  left > right = greaterBy compareUndecuple left right
  left >= right = greaterOrEqualBy compareUndecuple left right
  max = maxBy compareUndecuple
  min = minBy compareUndecuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l) => Ord (a, b, c, d, e, f, g, h, i, j, k, l) where
  compare = compareDuodecuple
  left < right = lessBy compareDuodecuple left right
  left <= right = lessOrEqualBy compareDuodecuple left right
  left > right = greaterBy compareDuodecuple left right
  left >= right = greaterOrEqualBy compareDuodecuple left right
  max = maxBy compareDuodecuple
  min = minBy compareDuodecuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m) => Ord (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  compare = compareTredecuple
  left < right = lessBy compareTredecuple left right
  left <= right = lessOrEqualBy compareTredecuple left right
  left > right = greaterBy compareTredecuple left right
  left >= right = greaterOrEqualBy compareTredecuple left right
  max = maxBy compareTredecuple
  min = minBy compareTredecuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m, Ord n) => Ord (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  compare = compareQuattuordecuple
  left < right = lessBy compareQuattuordecuple left right
  left <= right = lessOrEqualBy compareQuattuordecuple left right
  left > right = greaterBy compareQuattuordecuple left right
  left >= right = greaterOrEqualBy compareQuattuordecuple left right
  max = maxBy compareQuattuordecuple
  min = minBy compareQuattuordecuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m, Ord n, Ord o) => Ord (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  compare = compareQuindecuple
  left < right = lessBy compareQuindecuple left right
  left <= right = lessOrEqualBy compareQuindecuple left right
  left > right = greaterBy compareQuindecuple left right
  left >= right = greaterOrEqualBy compareQuindecuple left right
  max = maxBy compareQuindecuple
  min = minBy compareQuindecuple

compareList :: (Ord a) => [a] -> [a] -> Ordering
compareList [] [] = EQ
compareList [] (_ : _) = LT
compareList (_ : _) [] = GT
compareList (x : xs) (y : ys) =
  case compare x y of
    LT -> LT
    EQ -> compareList xs ys
    GT -> GT

compareMaybe :: (Ord a) => Maybe a -> Maybe a -> Ordering
compareMaybe Nothing Nothing = EQ
compareMaybe Nothing (Just _) = LT
compareMaybe (Just _) Nothing = GT
compareMaybe (Just x) (Just y) = compare x y

compareEither :: (Ord a, Ord b) => Either a b -> Either a b -> Ordering
compareEither (Left x) (Left y) = compare x y
compareEither (Left _) (Right _) = LT
compareEither (Right _) (Left _) = GT
compareEither (Right x) (Right y) = compare x y

compareSolo :: (Ord a) => Solo a -> Solo a -> Ordering
compareSolo (MkSolo left) (MkSolo right) = compare left right

comparePair :: (Ord a, Ord b) => (a, b) -> (a, b) -> Ordering
comparePair (leftA, leftB) (rightA, rightB) =
  case compare leftA rightA of
    EQ -> compare leftB rightB
    result -> result

compareTriple :: (Ord a, Ord b, Ord c) => (a, b, c) -> (a, b, c) -> Ordering
compareTriple (leftA, leftB, leftC) (rightA, rightB, rightC) =
  case compare leftA rightA of
    EQ ->
      case compare leftB rightB of
        EQ -> compare leftC rightC
        result -> result
    result -> result

infixr 9 `thenCompare`

-- | Use the second comparison only when the first one is 'EQ'.
thenCompare :: Ordering -> Ordering -> Ordering
thenCompare EQ next = next
thenCompare result _ = result

compareQuadruple :: (Ord a, Ord b, Ord c, Ord d) => (a, b, c, d) -> (a, b, c, d) -> Ordering
compareQuadruple (leftA, leftB, leftC, leftD) (rightA, rightB, rightC, rightD) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD

compareQuintuple :: (Ord a, Ord b, Ord c, Ord d, Ord e) => (a, b, c, d, e) -> (a, b, c, d, e) -> Ordering
compareQuintuple (leftA, leftB, leftC, leftD, leftE) (rightA, rightB, rightC, rightD, rightE) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE

compareSextuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f) => (a, b, c, d, e, f) -> (a, b, c, d, e, f) -> Ordering
compareSextuple (leftA, leftB, leftC, leftD, leftE, leftF) (rightA, rightB, rightC, rightD, rightE, rightF) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF

compareSeptuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g) => (a, b, c, d, e, f, g) -> (a, b, c, d, e, f, g) -> Ordering
compareSeptuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG) (rightA, rightB, rightC, rightD, rightE, rightF, rightG) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG

compareOctuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h) => (a, b, c, d, e, f, g, h) -> (a, b, c, d, e, f, g, h) -> Ordering
compareOctuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH

compareNonuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i) => (a, b, c, d, e, f, g, h, i) -> (a, b, c, d, e, f, g, h, i) -> Ordering
compareNonuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI

compareDecuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j) => (a, b, c, d, e, f, g, h, i, j) -> (a, b, c, d, e, f, g, h, i, j) -> Ordering
compareDecuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI
    `thenCompare` compare leftJ rightJ

compareUndecuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k) => (a, b, c, d, e, f, g, h, i, j, k) -> (a, b, c, d, e, f, g, h, i, j, k) -> Ordering
compareUndecuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI
    `thenCompare` compare leftJ rightJ
    `thenCompare` compare leftK rightK

compareDuodecuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l) => (a, b, c, d, e, f, g, h, i, j, k, l) -> (a, b, c, d, e, f, g, h, i, j, k, l) -> Ordering
compareDuodecuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK, leftL) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK, rightL) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI
    `thenCompare` compare leftJ rightJ
    `thenCompare` compare leftK rightK
    `thenCompare` compare leftL rightL

compareTredecuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m) => (a, b, c, d, e, f, g, h, i, j, k, l, m) -> (a, b, c, d, e, f, g, h, i, j, k, l, m) -> Ordering
compareTredecuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK, leftL, leftM) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK, rightL, rightM) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI
    `thenCompare` compare leftJ rightJ
    `thenCompare` compare leftK rightK
    `thenCompare` compare leftL rightL
    `thenCompare` compare leftM rightM

compareQuattuordecuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m, Ord n) => (a, b, c, d, e, f, g, h, i, j, k, l, m, n) -> (a, b, c, d, e, f, g, h, i, j, k, l, m, n) -> Ordering
compareQuattuordecuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK, leftL, leftM, leftN) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK, rightL, rightM, rightN) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI
    `thenCompare` compare leftJ rightJ
    `thenCompare` compare leftK rightK
    `thenCompare` compare leftL rightL
    `thenCompare` compare leftM rightM
    `thenCompare` compare leftN rightN

compareQuindecuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m, Ord n, Ord o) => (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) -> (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) -> Ordering
compareQuindecuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK, leftL, leftM, leftN, leftO) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK, rightL, rightM, rightN, rightO) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI
    `thenCompare` compare leftJ rightJ
    `thenCompare` compare leftK rightK
    `thenCompare` compare leftL rightL
    `thenCompare` compare leftM rightM
    `thenCompare` compare leftN rightN
    `thenCompare` compare leftO rightO

lessBy :: (a -> a -> Ordering) -> a -> a -> Bool
lessBy cmp x y =
  case cmp x y of
    LT -> True
    _ -> False

lessOrEqualBy :: (a -> a -> Ordering) -> a -> a -> Bool
lessOrEqualBy cmp x y =
  case cmp x y of
    GT -> False
    _ -> True

greaterBy :: (a -> a -> Ordering) -> a -> a -> Bool
greaterBy cmp x y =
  case cmp x y of
    GT -> True
    _ -> False

greaterOrEqualBy :: (a -> a -> Ordering) -> a -> a -> Bool
greaterOrEqualBy cmp x y =
  case cmp x y of
    LT -> False
    _ -> True

maxBy :: (a -> a -> Ordering) -> a -> a -> a
maxBy cmp x y =
  case cmp x y of
    GT -> x
    _ -> y

minBy :: (a -> a -> Ordering) -> a -> a -> a
minBy cmp x y =
  case cmp x y of
    GT -> y
    _ -> x
