{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Prim.Panic (panicError) where

import GHC.Prim (Addr#, realWorld#)
import GHC.Types (IO (..))

-- | Stop the program with a message. This is for a module that is below the
-- exceptions, and for a value that a correct caller cannot give. An
-- exception handler does not get the message.
panicError :: Addr# -> a
panicError message =
  case runtimeFail message of
    IO fail -> case fail realWorld# of
      (# _, () #) -> panicError message

foreign import ccall unsafe "aihc_fail"
  runtimeFail :: Addr# -> IO ()
