-- | The methods of 'RealFrac' for 'Double' and 'Float' at the types
-- 'Integer' and 'Int', as separate functions. GHC uses them in rewrite
-- rules. Here each function calls the class method at its type, thus the
-- rules of "GHC.Float" select the fast conversions.
module GHC.Internal.Float.RealFracMethods
  ( properFractionDoubleInteger,
    truncateDoubleInteger,
    floorDoubleInteger,
    ceilingDoubleInteger,
    roundDoubleInteger,
    properFractionDoubleInt,
    floorDoubleInt,
    ceilingDoubleInt,
    roundDoubleInt,
    double2Int,
    int2Double,
    properFractionFloatInteger,
    truncateFloatInteger,
    floorFloatInteger,
    ceilingFloatInteger,
    roundFloatInteger,
    properFractionFloatInt,
    floorFloatInt,
    ceilingFloatInt,
    roundFloatInt,
    float2Int,
    int2Float,
  )
where

import GHC.Internal.Float (double2Int, float2Int, int2Double, int2Float)
import GHC.Internal.Int (Int)
import GHC.Internal.Integer (Integer)
import GHC.Internal.Real (RealFrac (..))
import GHC.Types (Double, Float)

-- | Split a value in its whole part and its fractional part, as the method 'properFraction'.
properFractionDoubleInteger :: Double -> (Integer, Double)
properFractionDoubleInteger value = properFraction value

-- | Round toward zero, as the method 'truncate'.
truncateDoubleInteger :: Double -> Integer
truncateDoubleInteger value = truncate value

-- | Round toward negative infinity, as the method 'floor'.
floorDoubleInteger :: Double -> Integer
floorDoubleInteger value = floor value

-- | Round toward positive infinity, as the method 'ceiling'.
ceilingDoubleInteger :: Double -> Integer
ceilingDoubleInteger value = ceiling value

-- | Round to the nearest integer, and to the even integer at a half, as the method 'round'.
roundDoubleInteger :: Double -> Integer
roundDoubleInteger value = round value

-- | Split a value in its whole part and its fractional part, as the method 'properFraction'.
properFractionDoubleInt :: Double -> (Int, Double)
properFractionDoubleInt value = properFraction value

-- | Round toward negative infinity, as the method 'floor'.
floorDoubleInt :: Double -> Int
floorDoubleInt value = floor value

-- | Round toward positive infinity, as the method 'ceiling'.
ceilingDoubleInt :: Double -> Int
ceilingDoubleInt value = ceiling value

-- | Round to the nearest integer, and to the even integer at a half, as the method 'round'.
roundDoubleInt :: Double -> Int
roundDoubleInt value = round value

-- | Split a value in its whole part and its fractional part, as the method 'properFraction'.
properFractionFloatInteger :: Float -> (Integer, Float)
properFractionFloatInteger value = properFraction value

-- | Round toward zero, as the method 'truncate'.
truncateFloatInteger :: Float -> Integer
truncateFloatInteger value = truncate value

-- | Round toward negative infinity, as the method 'floor'.
floorFloatInteger :: Float -> Integer
floorFloatInteger value = floor value

-- | Round toward positive infinity, as the method 'ceiling'.
ceilingFloatInteger :: Float -> Integer
ceilingFloatInteger value = ceiling value

-- | Round to the nearest integer, and to the even integer at a half, as the method 'round'.
roundFloatInteger :: Float -> Integer
roundFloatInteger value = round value

-- | Split a value in its whole part and its fractional part, as the method 'properFraction'.
properFractionFloatInt :: Float -> (Int, Float)
properFractionFloatInt value = properFraction value

-- | Round toward negative infinity, as the method 'floor'.
floorFloatInt :: Float -> Int
floorFloatInt value = floor value

-- | Round toward positive infinity, as the method 'ceiling'.
ceilingFloatInt :: Float -> Int
ceilingFloatInt value = ceiling value

-- | Round to the nearest integer, and to the even integer at a half, as the method 'round'.
roundFloatInt :: Float -> Int
roundFloatInt value = round value
