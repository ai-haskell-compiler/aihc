module U where

import {-# SOURCE #-} R

second :: T -> Int
second (T _ b) = b
{-# NOINLINE second #-}
