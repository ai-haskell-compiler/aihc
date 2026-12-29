{-# OPTIONS_GHC -fignore-asserts -O0 #-}

-- The last option decides, and -O0 keeps assertions.
module Level (levelValue) where

import Control.Exception (assert)

levelValue :: String
levelValue = assert False "ignored"
