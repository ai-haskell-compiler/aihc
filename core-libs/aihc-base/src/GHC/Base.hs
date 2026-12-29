{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE MagicHash #-}

-- | The GHC.Base API.
--
-- "GHC.Internal.Base" holds most definitions.
-- This module also re-exports the names that GHC's "GHC.Base" takes from other
-- modules, for example 'Semigroup', 'Monoid', 'NonEmpty', 'Void', and the
-- monad utilities.
-- "Data.Semigroup.Internal" imports "GHC.Internal.Base", thus the definitions cannot be here.
-- No other module of this package imports this module. Thus this module can
-- import "Control.Monad" and "Control.Applicative".
module GHC.Base
  ( module GHC.Internal.Base,
    Semigroup (..),
    Monoid (..),
    NonEmpty (..),
    absurd,
    vacuous,
    assert,
    Opaque (..),
    ap,
    join,
    liftM,
    liftM2,
    liftM3,
    liftM4,
    liftM5,
    when,
    mapM,
    sequence,
    eqString,
    unpackAppendCString#,
    unpackNBytes#,
    inline,
    noinline,
    lazy,
    eqChar,
    neChar,
    failIO,
    unIO,
    divInt,
    divModInt,
    quotRemInt,
    shift_mask,
    breakpoint,
    breakpointCond,
    compareInt#,
  )
where

import Control.Exception.Base (assert)
import Control.Monad (ap, join, liftM, liftM2, liftM3, liftM4, liftM5, when)
import Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import Data.Void (Void, absurd, vacuous)
import GHC.CString (unpackAppendCString#, unpackNBytes#)
import GHC.Char (eqChar, neChar)
import GHC.IO (IO (..), unIO)
import GHC.IO.Exception (userError)
import GHC.Internal.Exception.Type (Exception (toException))
-- GHC.Base of GHC exports a compareInt# that gives an Ordering. Thus this
-- module hides the primitive compareInt#, which gives an Int#.
-- GHC.Base of GHC does not export these names. The names after
-- dataToTagSmall# are primitive operations of aihc only.
import GHC.Internal.Base hiding (aihcClosureFieldIsPointer#, aihcClosurePointer#, aihcClosureShape#, aihcClosureWord#, aihcDataField#, compareInt#, dataToTagLarge#, dataToTagSmall#, aihcInfoSource#, newDelayTVar#, resizeSmallMutableArray#, stmAbort#, stmActive#, stmBegin#, stmCommit#, unsafeCoerce#)
import GHC.Internal.Data.NonEmpty (NonEmpty (..))
import GHC.Magic (inline, lazy, noinline, runRW#)
import GHC.Prim (divInt#, quotInt#, raiseIO#, remInt#, (*#), (-#))
import GHC.Prim qualified as Prim (compareInt#)
import GHC.Prim.String (eqString)

-- | A value of an unknown type.
data Opaque = forall a. O a

-- | Apply the function to each element of the list, from left to right, and
-- collect the results.
mapM :: (Monad m) => (a -> m b) -> [a] -> m [b]
mapM f = foldr step (return [])
  where
    step element rest = f element >>= \value -> rest >>= \values -> return (value : values)

-- | Run each action of the list, from left to right, and collect the results.
sequence :: (Monad m) => [m a] -> m [a]
sequence = mapM id

-- | Fail in 'IO' with a user error that has the given message. As in GHC
-- 9.12, the exception has no backtrace.
failIO :: String -> IO a
failIO message = IO (raiseIO# (toException (userError message)))

-- | The division of two 'Int' values, rounded toward negative infinity.
-- Division by zero is the caller's responsibility, as in GHC.
divInt :: Int -> Int -> Int
divInt (I# numerator) (I# denominator) = I# (divInt# numerator denominator)

-- | 'divInt' and 'modInt' together. Division by zero is the caller's
-- responsibility, as in GHC.
divModInt :: Int -> Int -> (Int, Int)
divModInt (I# numerator) (I# denominator) =
  case divInt# numerator denominator of
    quotient -> (I# quotient, I# (numerator -# (quotient *# denominator)))

-- | 'quotInt' and 'remInt' together. Division by zero is the caller's
-- responsibility, as in GHC.
quotRemInt :: Int -> Int -> (Int, Int)
quotRemInt (I# numerator) (I# denominator) =
  (I# (quotInt# numerator denominator), I# (remInt# numerator denominator))

-- | The mask -1 if the shift is less than the word size, and 0 if it is not.
-- GHC uses this mask to make a shift by the word size or more give zero.
shift_mask :: Int# -> Int# -> Int#
shift_mask size shift = negateInt# (shift <# size)

-- | A point for the GHCi debugger. aihc has no debugger, thus this is the
-- identity.
breakpoint :: a -> a
breakpoint value = value

-- | A conditional point for the GHCi debugger. aihc has no debugger, thus
-- this gives the value.
breakpointCond :: Bool -> a -> a
breakpointCond _ value = value

-- | Compare two unboxed integers. GHC exports this function from
-- "GHC.Classes", and "GHC.Base" re-exports it.
compareInt# :: Int# -> Int# -> Ordering
compareInt# left right =
  case Prim.compareInt# left right of
    0# -> EQ
    1# -> GT
    _ -> LT
