module Callback (callExports, callSumTo) where

import Data.Int (Int64)

-- | The C function calls both exports.
foreign import ccall safe "c_call_exports" c_callExports :: Int64 -> IO Int64

-- | The C function calls hs_sum_to.
foreign import ccall safe "c_call_sum_to" c_callSumTo :: Int64 -> IO Int64

-- | An export with an entity string is the C function of that name.
foreign export ccall "hs_twice" twice :: Int64 -> Int64

-- | An export without an entity string has the name of the value.
foreign export ccall hs_bump :: Int64 -> IO Int64

-- | This export allocates more than one nursery, so a collection occurs
-- while the callback runs.
foreign export ccall hs_sum_to :: Int64 -> IO Int64

twice :: Int64 -> Int64
twice value = value * 2

hs_bump :: Int64 -> IO Int64
hs_bump value = pure (value + 100)

hs_sum_to :: Int64 -> IO Int64
hs_sum_to value = pure (sum [1 .. value])

callExports :: Int64 -> IO Int64
callExports = c_callExports

callSumTo :: Int64 -> IO Int64
callSumTo = c_callSumTo
