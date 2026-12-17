{-# LANGUAGE CPP #-}
{-# OPTIONS_GHC -fignore-asserts #-}

-- CPP puts a line marker before the pragmas. The pragma still has its
-- effect, because the build reads it before CPP.
module Pragma (pragmaValue) where

import Control.Exception (assert)

pragmaValue :: String
pragmaValue = assert False "ignored"
