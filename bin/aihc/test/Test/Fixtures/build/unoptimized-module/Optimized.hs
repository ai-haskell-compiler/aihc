{-# OPTIONS_GHC -O0 -O1 #-}

-- The last option decides.
module Optimized (optimizedValue) where

import Source (source)

optimizedValue :: String
optimizedValue = source "optimized"
