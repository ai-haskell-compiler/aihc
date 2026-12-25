{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Ordering of type-level literals.
--
-- GHC declares @Compare@ with one instance per sort of literal, chosen by
-- the kind of its arguments. The solver computes literal comparisons.
module GHC.Internal.Data.Type.Ord
  ( Compare,
    OrderingI (..),
    OrdCond,
    type (<=),
    type (<=?),
    type (<),
    type (<?),
    type (>),
    type (>?),
    type (>=),
    type (>=?),
    Max,
    Min,
  )
where

import GHC.Classes (Eq (..))
import GHC.Prim.Show (Show (..))
import GHC.Internal.TypeError (Assert, ErrorMessage (..), TypeError)
import GHC.Types (Bool (..), Constraint, Ordering (..), Type, type (~))

-- | The ordering of two type-level literals of the same sort.
type Compare :: k -> k -> Ordering
type family Compare a b where
  Compare a a = 'EQ

-- | The ordering of two type-level literals, with a proof of the ordering.
-- A match on a constructor gives the value of 'Compare' for the two types.
-- 'EQI' also proves that the two types are equal.
type OrderingI :: k -> k -> Type
data OrderingI a b where
  LTI :: (Compare a b ~ 'LT) => OrderingI a b
  EQI :: (Compare a a ~ 'EQ) => OrderingI a a
  GTI :: (Compare a b ~ 'GT) => OrderingI a b

instance Eq (OrderingI a b) where
  LTI == LTI = True
  EQI == EQI = True
  GTI == GTI = True
  _ == _ = False

instance Show (OrderingI a b) where
  show LTI = "LTI"
  show EQI = "EQI"
  show GTI = "GTI"

-- | Pick a branch by an ordering.
type OrdCond :: Ordering -> k -> k -> k -> k
type family OrdCond o lt eq gt where
  OrdCond 'LT lt _ _ = lt
  OrdCond 'EQ _ eq _ = eq
  OrdCond 'GT _ _ gt = gt

-- | A type-level test.
-- The result is 'True' if the first type is less than or equal to the second type.
type (<=?) :: k -> k -> Bool
type (<=?) x y = OrdCond (Compare x y) 'True 'True 'False

-- | A type-level test.
-- The result is 'True' if the first type is less than the second type.
type (<?) :: k -> k -> Bool
type (<?) x y = OrdCond (Compare x y) 'True 'False 'False

-- | A type-level test.
-- The result is 'True' if the first type is greater than or equal to the second type.
type (>=?) :: k -> k -> Bool
type (>=?) x y = OrdCond (Compare x y) 'False 'True 'True

-- | A type-level test.
-- The result is 'True' if the first type is greater than the second type.
type (>?) :: k -> k -> Bool
type (>?) x y = OrdCond (Compare x y) 'False 'False 'True

-- The comparison constraints report the comparison that failed, as GHC's
-- do, rather than leaving an unsolved equality.
-- | A constraint that holds if the first type is less than or equal to the second type.
-- If it does not hold, the error message shows the comparison.
type (<=) :: k -> k -> Constraint
type (<=) x y = Assert (x <=? y) (LeErrMsg x y)

type LeErrMsg :: k -> k -> Constraint
type LeErrMsg x y = TypeError ('Text "Cannot satisfy: " ':<>: 'ShowType x ':<>: 'Text " <= " ':<>: 'ShowType y)

-- | A constraint that holds if the first type is less than the second type.
-- If it does not hold, the error message shows the comparison.
type (<) :: k -> k -> Constraint
type (<) x y = Assert (x <? y) (LtErrMsg x y)

type LtErrMsg :: k -> k -> Constraint
type LtErrMsg x y = TypeError ('Text "Cannot satisfy: " ':<>: 'ShowType x ':<>: 'Text " < " ':<>: 'ShowType y)

-- | A constraint that holds if the first type is greater than or equal to the second type.
-- If it does not hold, the error message shows the comparison.
type (>=) :: k -> k -> Constraint
type (>=) x y = Assert (x >=? y) (GeErrMsg x y)

type GeErrMsg :: k -> k -> Constraint
type GeErrMsg x y = TypeError ('Text "Cannot satisfy: " ':<>: 'ShowType x ':<>: 'Text " >= " ':<>: 'ShowType y)

-- | A constraint that holds if the first type is greater than the second type.
-- If it does not hold, the error message shows the comparison.
type (>) :: k -> k -> Constraint
type (>) x y = Assert (x >? y) (GtErrMsg x y)

type GtErrMsg :: k -> k -> Constraint
type GtErrMsg x y = TypeError ('Text "Cannot satisfy: " ':<>: 'ShowType x ':<>: 'Text " > " ':<>: 'ShowType y)

-- | The greater of two types.
-- If the two types are equal, the result is the second type.
type Max :: k -> k -> k
type Max x y = OrdCond (Compare x y) y y x

-- | The lesser of two types.
-- If the two types are equal, the result is the first type.
type Min :: k -> k -> k
type Min x y = OrdCond (Compare x y) x x y

infix 4 <=, <, >=, >, <=?, <?, >=?, >?
