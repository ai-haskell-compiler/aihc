{-# LANGUAGE MagicHash #-}

-- | The 'Show' class. GHC defines it in @GHC.Internal.Show@; aihc keeps it
-- in the prim package because the type checker recognizes a stock class by
-- its package, module and name, and it may name the prim package only.
--
-- The instances and the helper functions stay in @GHC.Show@.
module GHC.Prim.Show
  ( Show (..),
    ShowS,
  )
where

import GHC.Prim.Base (String)
import GHC.Types (Int (..), List (..))

-- | A function that puts a text in front of a string. Use it to build text
-- without repeated list append.
type ShowS = String -> String

-- | Convert a value to text. For a derived instance, 'Read' can parse the text
-- back to the same value. The text is not always a Haskell expression that
-- you can compile. For example, the text of a positive infinity is @Infinity@.
class Show a where
  -- | Convert a value to a 'ShowS' function. The first argument is the
  -- precedence of the context. Put parentheses around the text if the
  -- precedence of the value is lower than the context.
  showsPrec :: Int -> a -> ShowS

  -- | Convert a value to a string. By default, this is @showsPrec 0 x ""@.
  show :: a -> String

  -- | Convert a list of values to a 'ShowS' function. Instances use the
  -- default, which shows the values in square brackets and separates them
  -- with commas. The instance for 'Char' shows a string literal.
  showList :: [a] -> ShowS

  showsPrec _ value = showAppend (show value)
  show value = showsPrec (I# 0#) value []
  showList = showPrimList

-- | The default rendering of a list. @GHC.Show@ exports the same function
-- as @showList__ shows@; this copy keeps the class default inside the prim
-- package.
showPrimList :: (Show a) => [a] -> ShowS
showPrimList [] suffix = '[' : ']' : suffix
showPrimList (value : values) suffix =
  '[' : showsPrec (I# 0#) value (showPrimListTail values suffix)

showPrimListTail :: (Show a) => [a] -> ShowS
showPrimListTail [] suffix = ']' : suffix
showPrimListTail (value : values) suffix =
  ',' : showsPrec (I# 0#) value (showPrimListTail values suffix)

-- | List append. @(++)@ belongs to the base library.
showAppend :: [a] -> [a] -> [a]
showAppend [] suffix = suffix
showAppend (value : values) suffix = value : showAppend values suffix
