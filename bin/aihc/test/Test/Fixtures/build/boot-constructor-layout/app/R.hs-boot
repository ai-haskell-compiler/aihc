module R where

data S

data T = T {-# UNPACK #-} !S Int
