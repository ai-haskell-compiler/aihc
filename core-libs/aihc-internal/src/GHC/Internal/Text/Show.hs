-- | The 'Show' class and the functions that convert values to strings.
module GHC.Internal.Text.Show
  ( Show (..),
    ShowS,
    showChar,
    showListWith,
    showParen,
    shows,
    showString,
  )
where

import GHC.Internal.Show (Show (..), ShowS, showChar, showParen, showString, shows)
import GHC.Internal.Show (showList__)

-- | Show a list with a rendering for each element.
showListWith :: (a -> ShowS) -> [a] -> ShowS
showListWith = showList__
