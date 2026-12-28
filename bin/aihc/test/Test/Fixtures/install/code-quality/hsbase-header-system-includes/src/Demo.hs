module Demo where

import GHC.Prim

data CInt = CInt Int32#

newtype IO a = IO (State# RealWorld -> (# State# RealWorld, a #))

foreign import ccall unsafe "demo_open_flags" c_openFlags :: IO CInt
