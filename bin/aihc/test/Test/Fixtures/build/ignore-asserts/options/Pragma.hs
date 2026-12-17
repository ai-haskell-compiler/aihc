{-# OPTIONS_GHC -fignore-asserts #-}

module Pragma (pragmaValue) where

import Control.Exception (assert)

pragmaValue :: String
pragmaValue = assert False "ignored"
