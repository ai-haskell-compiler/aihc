{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PackageImports #-}

-- | The program of an image that runs closures for an engine. See
-- "Aihc.Wasm.Engine".
--
-- The program asks the driver for the address of a closure, runs the
-- closure, and asks again. The driver gives the null address when it has
-- no more closures. A closure is a static value of the type @IO ()@ in a
-- shared module that the driver loaded.
--
-- The driver does not call into the program. The program calls the driver,
-- and the driver gives its answer as the result of that call.
--
-- A closure can refer to a CAF that an earlier closure evaluated, and the
-- earlier code is not live then. Thus the program tells the run-time system
-- to keep the value of each CAF, before it runs a closure.
module Main (main) where

import Control.Exception (SomeException, try)
import Foreign.C.String (withCStringLen)
import Foreign.C.Types (CChar)
import Foreign.Ptr (nullPtr)
import GHC.Exts (unsafeCoerce#)
import GHC.Ptr (Ptr (..))
-- A package below the splice can also have a Prelude.
import "aihc-base" Prelude

-- | The address of the next closure. The call returns when the driver has
-- a closure or has no more commands.
foreign import ccall unsafe "aihc_engine_next" engineNext :: IO (Ptr ())

-- | Keep the values of the CAFs after their evaluation.
foreign import ccall unsafe "aihc_keep_cafs" keepCafs :: IO ()

-- | Tell the driver that the closure raised an exception.
foreign import ccall unsafe "aihc_engine_fail" engineFail :: Ptr CChar -> Int -> IO ()

main :: IO ()
main = keepCafs >> runClosures

runClosures :: IO ()
runClosures = do
  closure <- engineNext
  if closure == nullPtr
    then pure ()
    else do
      result <- try (closureAction closure)
      case result of
        Left exception -> withCStringLen (show (exception :: SomeException)) (uncurry engineFail)
        Right () -> pure ()
      runClosures

-- | The closure at an address. A static closure does not move, so its
-- address is the value itself.
closureAction :: Ptr () -> IO ()
closureAction (Ptr address) = unsafeCoerce# address
