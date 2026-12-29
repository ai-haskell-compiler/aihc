-- | The version of the Unicode data.
module GHC.Internal.Unicode.Version
  ( unicodeVersion,
  )
where

import GHC.Internal.Data.Version (Version, makeVersion)

-- | The version of the Unicode standard that the character predicates of
-- "GHC.Internal.Unicode" use. It is the version of the data of
-- "GHC.Prim.Unicode".
unicodeVersion :: Version
unicodeVersion = makeVersion [17, 0, 0]
