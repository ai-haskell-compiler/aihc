{-# LANGUAGE OverloadedStrings #-}

-- | The JSON value type of the json library of aihc.
--
-- An object keeps its members in source order. The parsers reject an object
-- that has the same key two times, thus each key of an 'Object' is unique.
--
-- A 'Number' is an exact decimal value: a coefficient and a power of ten.
-- Thus the library does not need the @scientific@ package, and a number
-- does not lose precision before a decoder converts it.
module Aihc.Json.Value
  ( Value (..),
    Number,
    makeNumber,
    numberFromInteger,
    numberCoefficient,
    numberExponent,
    numberToInteger,
    numberToDouble,
    lookupMember,
    sortMembers,
    valueKind,
  )
where

import Data.List (sortOn)
import Data.Text (Text)

-- | A JSON value.
data Value
  = Null
  | Bool !Bool
  | Number !Number
  | String !Text
  | Array ![Value]
  | -- | The members in source order. Each key is unique.
    Object ![(Text, Value)]
  deriving (Eq, Show)

-- | An exact decimal number: @coefficient * 10 ^ exponent@.
--
-- The coefficient has no trailing zero digit, thus two equal numbers have
-- the same representation, and the derived 'Eq' is correct. Zero has the
-- exponent 0.
data Number = MkNumber !Integer !Int
  deriving (Eq, Show)

-- | Make the number @coefficient * 10 ^ exponent@.
makeNumber :: Integer -> Int -> Number
makeNumber 0 _ = MkNumber 0 0
makeNumber coefficient exponent' = go coefficient exponent'
  where
    go c e = case c `quotRem` 10 of
      (q, 0) -> go q (e + 1)
      _ -> MkNumber c e

-- | Make a number from an integer.
numberFromInteger :: Integer -> Number
numberFromInteger n = makeNumber n 0

-- | The coefficient. It has no trailing zero digit.
numberCoefficient :: Number -> Integer
numberCoefficient (MkNumber c _) = c

-- | The power of ten.
numberExponent :: Number -> Int
numberExponent (MkNumber _ e) = e

-- | The integer value of a number.
--
-- The result is 'Nothing' if the number has a fraction. It is also 'Nothing'
-- if the integer has more than 'maxIntegerDigits' decimal digits. This limit
-- stops a short input such as @1e1000000000@ from using all the memory.
numberToInteger :: Number -> Maybe Integer
numberToInteger (MkNumber c e)
  | e < 0 = Nothing
  | e > maxIntegerDigits = Nothing
  | otherwise = Just (c * 10 ^ e)

-- | The maximum number of zero digits that 'numberToInteger' adds.
maxIntegerDigits :: Int
maxIntegerDigits = 10000

-- | The nearest 'Double' to a number.
numberToDouble :: Number -> Double
numberToDouble (MkNumber c e)
  | c == 0 = 0
  | e > 400 = if c > 0 then 1 / 0 else -1 / 0
  | e < -(400 + digitCount c) = if c > 0 then 0 else -0
  | e >= 0 = fromRational (fromInteger (c * 10 ^ e))
  | otherwise = fromRational (fromInteger c / fromInteger (10 ^ negate e))
  where
    digitCount = length . show . abs

-- | Find the value of a key in the members of an object.
lookupMember :: Text -> [(Text, Value)] -> Maybe Value
lookupMember = lookup

-- | Sort the members of each object by key, at all levels.
sortMembers :: Value -> Value
sortMembers value = case value of
  Array items -> Array (map sortMembers items)
  Object members -> Object (sortOn fst [(key, sortMembers item) | (key, item) <- members])
  _ -> value

-- | The name of the kind of a value, for error messages.
valueKind :: Value -> Text
valueKind value = case value of
  Null -> "null"
  Bool _ -> "a boolean"
  Number _ -> "a number"
  String _ -> "a string"
  Array _ -> "an array"
  Object _ -> "an object"
