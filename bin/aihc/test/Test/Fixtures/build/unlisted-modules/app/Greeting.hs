{-# LANGUAGE CPP #-}

-- | An unlisted module that imports another unlisted module. It uses the
-- cpp-options of the executable.
module Greeting (greeting) where

import Count (count)

greeting :: String
greeting = show (count + UNLISTED_VALUE)
