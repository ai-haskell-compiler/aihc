-- | Functions for the 'Maybe' type.
module GHC.Internal.Data.Maybe
  ( Maybe (..),
    maybe,
    isJust,
    isNothing,
    fromJust,
    fromMaybe,
    listToMaybe,
    maybeToList,
    catMaybes,
    mapMaybe,
  )
where

import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Base (Maybe (..))
import GHC.Types (Bool (..))

-- | Remove a 'Maybe' with a default value and a function.
-- Return the default value for 'Nothing'.
-- Apply the function to the value inside 'Just'.
maybe :: b -> (a -> b) -> Maybe a -> b
maybe initial _ Nothing = initial
maybe _ function (Just value) = function value

-- | Test if the value is 'Just'.
isJust :: Maybe a -> Bool
isJust Nothing = False
isJust (Just _) = True

-- | Test if the value is 'Nothing'.
isNothing :: Maybe a -> Bool
isNothing Nothing = True
isNothing (Just _) = False

-- | Get the value inside 'Just'.
-- For 'Nothing', raise an error.
fromJust :: Maybe a -> a
fromJust Nothing = errorWithoutStackTrace "Maybe.fromJust: Nothing"
fromJust (Just value) = value

-- | Get the value inside 'Just'.
-- For 'Nothing', return the first argument.
fromMaybe :: a -> Maybe a -> a
fromMaybe fallback Nothing = fallback
fromMaybe _ (Just value) = value

-- | Get the first element of a list as a 'Just'.
-- For an empty list, return 'Nothing'.
listToMaybe :: [a] -> Maybe a
listToMaybe [] = Nothing
listToMaybe (value : _) = Just value

-- | Make a list from a 'Maybe'.
-- Return an empty list for 'Nothing'.
-- Return a list with one element for 'Just'.
maybeToList :: Maybe a -> [a]
maybeToList Nothing = []
maybeToList (Just value) = [value]

-- | Keep the values inside 'Just' and remove each 'Nothing'.
-- The result is lazy, so this works on an infinite list.
catMaybes :: [Maybe a] -> [a]
catMaybes [] = []
catMaybes (Nothing : rest) = catMaybes rest
catMaybes (Just value : rest) = value : catMaybes rest

-- | Apply the function to each element.
-- Keep the values inside 'Just' and remove each 'Nothing'.
-- The result is lazy, so this works on an infinite list.
mapMaybe :: (a -> Maybe b) -> [a] -> [b]
mapMaybe _ [] = []
mapMaybe function (value : rest) =
  case function value of
    Nothing -> mapMaybe function rest
    Just result -> result : mapMaybe function rest
