-- | Unicode properties of characters. This module has the interface of @base@'s @GHC.Unicode@.
module GHC.Unicode
  ( module GHC.Internal.Unicode,
    unicodeVersion,
  )
where

import GHC.Internal.Unicode
import GHC.Internal.Unicode.Version (unicodeVersion)
