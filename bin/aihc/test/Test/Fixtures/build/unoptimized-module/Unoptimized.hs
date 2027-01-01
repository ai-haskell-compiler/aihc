{-# OPTIONS_GHC -O0 #-}

module Unoptimized (unoptimizedValue) where

import Source (source)

unoptimizedValue :: String
unoptimizedValue = source "unoptimized"
