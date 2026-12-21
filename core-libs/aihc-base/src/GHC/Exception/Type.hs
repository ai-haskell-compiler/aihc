-- | The exception types for arithmetic errors and their 'SomeException' values.
module GHC.Exception.Type
  ( Exception (..),
    SomeException (..),
    ArithException (..),
    divZeroException,
    overflowException,
    ratioZeroDenomException,
    underflowException,
  )
where

import GHC.Internal.Int (Int)
import GHC.Internal.Base (String, (++))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Exception.Type (Exception (..), SomeException (..))
import GHC.Prim.Show (Show (..), ShowS)
import GHC.Types (Bool (..))

-- | The exceptions that arithmetic operations raise.
data ArithException
  -- | The result of an operation is too large for its type.
  = Overflow
  -- | The result of an operation is too small for its type.
  | Underflow
  -- | An operation loses precision.
  | LossOfPrecision
  -- | An operation divides by zero.
  | DivideByZero
  -- | A number is denormal.
  | Denormal
  -- | A ratio has a denominator of zero.
  | RatioZeroDenominator

-- | The position of a constructor in the declaration order.
arithExceptionTag :: ArithException -> Int
arithExceptionTag Overflow = 0
arithExceptionTag Underflow = 1
arithExceptionTag LossOfPrecision = 2
arithExceptionTag DivideByZero = 3
arithExceptionTag Denormal = 4
arithExceptionTag RatioZeroDenominator = 5

instance Eq ArithException where
  left == right = arithExceptionTag left == arithExceptionTag right
  left /= right = arithExceptionTag left /= arithExceptionTag right

instance Ord ArithException where
  compare left right = compare (arithExceptionTag left) (arithExceptionTag right)
  left < right = arithExceptionTag left < arithExceptionTag right
  left <= right = arithExceptionTag left <= arithExceptionTag right
  left > right = arithExceptionTag left > arithExceptionTag right
  left >= right = arithExceptionTag left >= arithExceptionTag right
  max left right =
    case left <= right of
      True -> right
      False -> left
  min left right =
    case left <= right of
      True -> left
      False -> right

-- | 'GHC.Show.showString'. That module sits above this one, because it
-- uses 'GHC.Err.error', which raises an 'GHC.Exception.ErrorCall'.
showString :: String -> ShowS
showString value suffix = value ++ suffix

instance Show ArithException where
  showsPrec _ Overflow = showString "arithmetic overflow"
  showsPrec _ Underflow = showString "arithmetic underflow"
  showsPrec _ LossOfPrecision = showString "loss of precision"
  showsPrec _ DivideByZero = showString "divide by zero"
  showsPrec _ Denormal = showString "denormal"
  showsPrec _ RatioZeroDenominator = showString "Ratio has zero denominator"

instance Exception ArithException where
  displayException = show

-- | 'DivideByZero' as a 'SomeException'.
divZeroException :: SomeException
divZeroException = toException DivideByZero

-- | 'Overflow' as a 'SomeException'.
overflowException :: SomeException
overflowException = toException Overflow

-- | 'RatioZeroDenominator' as a 'SomeException'.
ratioZeroDenomException :: SomeException
ratioZeroDenomException = toException RatioZeroDenominator

-- | 'Underflow' as a 'SomeException'.
underflowException :: SomeException
underflowException = toException Underflow
