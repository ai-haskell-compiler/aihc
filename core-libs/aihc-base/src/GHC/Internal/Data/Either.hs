-- | Functions for the 'Either' type.
module GHC.Internal.Data.Either
  ( Either (..),
    either,
    fromLeft,
    fromRight,
    isLeft,
    isRight,
    lefts,
    rights,
    partitionEithers,
  )
where

import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Base (Applicative (..), Functor (..), List (..), Monad (..))

-- | A value of one of two types.
-- By convention, 'Left' holds an error and 'Right' holds a correct result.
data Either a b
  = -- | The first alternative. It usually holds an error value.
    Left a
  | -- | The second alternative. It usually holds a correct result.
    Right b

-- | Remove an 'Either' with two functions.
-- Apply the first function to a 'Left' value and the second function to a 'Right' value.
either :: (a -> c) -> (b -> c) -> Either a b -> c
either f g value =
  case value of
    Left x -> f x
    Right y -> g y

-- | Get the value of a 'Left'.
-- For a 'Right', return the first argument.
fromLeft :: a -> Either a b -> a
fromLeft fallback value =
  case value of
    Left x -> x
    Right _ -> fallback

-- | Get the value of a 'Right'.
-- For a 'Left', return the first argument.
fromRight :: b -> Either a b -> b
fromRight fallback value =
  case value of
    Left _ -> fallback
    Right y -> y

-- | Test if the value is a 'Left'.
isLeft :: Either a b -> Bool
isLeft value =
  case value of
    Left _ -> True
    Right _ -> False

-- | Test if the value is a 'Right'.
isRight :: Either a b -> Bool
isRight value =
  case value of
    Left _ -> False
    Right _ -> True

-- | Get the values of all 'Left' elements in a list.
-- The result is lazy, so this works on an infinite list.
lefts :: [Either a b] -> [a]
lefts values =
  case values of
    [] -> []
    value : xs ->
      case value of
        Left x -> x : lefts xs
        Right _ -> lefts xs

-- | Get the values of all 'Right' elements in a list.
-- The result is lazy, so this works on an infinite list.
rights :: [Either a b] -> [b]
rights values =
  case values of
    [] -> []
    value : xs ->
      case value of
        Left _ -> rights xs
        Right y -> y : rights xs

-- | Split a list into the values of the 'Left' elements and the values of the 'Right' elements.
-- This function needs the whole list, so it does not end on an infinite list.
partitionEithers :: [Either a b] -> ([a], [b])
partitionEithers values =
  case values of
    [] -> ([], [])
    value : xs ->
      case value of
        Left x ->
          case partitionEithers xs of
            (ls, rs) -> (x : ls, rs)
        Right y ->
          case partitionEithers xs of
            (ls, rs) -> (ls, y : rs)

instance Functor (Either e) where
  fmap f mx =
    case mx of
      Left e -> Left e
      Right x -> Right (f x)

instance Applicative (Either e) where
  pure = Right

  mf <*> mx =
    case mf of
      Left e -> Left e
      Right f ->
        case mx of
          Left e -> Left e
          Right x -> Right (f x)

instance Monad (Either e) where
  mx >>= k =
    case mx of
      Left e -> Left e
      Right x -> k x

  mx >> my =
    case mx of
      Left e -> Left e
      Right _ -> my
  return = Right
