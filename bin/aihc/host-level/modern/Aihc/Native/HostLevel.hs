-- | The AMD64 level of the host, which the cabal flag @portable@ selects.
module Aihc.Native.HostLevel (hostIsPortable) where

-- | Whether aihc must operate on each AMD64 processor. This aihc is code for a modern AMD64
-- processor.
hostIsPortable :: Bool
hostIsPortable = False
