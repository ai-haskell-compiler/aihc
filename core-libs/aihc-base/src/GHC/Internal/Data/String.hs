-- | The 'IsString' class and functions on strings.
module GHC.Internal.Data.String
  ( String,
    IsString (..),
    lines,
    words,
    unlines,
    unwords,
  )
where

import GHC.Internal.Base (String)
import GHC.Internal.Data.OldList (lines, unlines, unwords, words)
import GHC.Prim.String (IsString (..))
