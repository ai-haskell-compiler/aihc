-- | WASI streams have no position. The runtime reaches WASI through the
-- preview 3 bindings only, and @lseek@ of the C library needs preview 1, so
-- no descriptor can seek.
module GHC.Internal.IO.FD.Position
  ( descriptorSeekable,
    descriptorSeek,
    descriptorSize,
    descriptorSetSize,
  )
where

import GHC.Internal.Base (Monad (..), String)
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Foreign.C.Types (CInt)
import GHC.Internal.IO (IO)
import GHC.Internal.IO.Types (SeekMode, ioe_unsupportedOperation)
import GHC.Internal.Integer (Integer)

descriptorSeekable :: CInt -> IO Bool
descriptorSeekable _ = return False

descriptorSeek :: String -> CInt -> SeekMode -> Integer -> IO Integer
descriptorSeek _ _ _ _ = ioe_unsupportedOperation

descriptorSize :: String -> CInt -> IO Integer
descriptorSize _ _ = ioe_unsupportedOperation

descriptorSetSize :: String -> CInt -> Integer -> IO ()
descriptorSetSize _ _ _ = ioe_unsupportedOperation
