module Demo (rewrap) where

import Lower (Wrap (..))

rewrap (Wrap value) = Wrap value
