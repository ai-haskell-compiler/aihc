{-# LANGUAGE MagicHash #-}

-- | The program of a native engine for the repl. See
-- "Aihc.Wasm.Engine" and @aihc_repl_engine.c@.
--
-- The compiler loads the code of each input into the memory of this
-- process, and then sends the address of a closure to run. The program
-- asks the C code for the address of the next closure, runs the closure,
-- and asks again. The C code gives the null address at the end of the
-- input.
--
-- The call that waits for the next closure is a safe call. Thus, the
-- threads that an input starts continue to run while the program waits.
--
-- A closure can refer to a CAF that an earlier closure evaluated. The
-- compiler does not tell the run-time system about the loaded code. Thus
-- the program tells the run-time system to keep the value of each CAF,
-- before it runs a closure.
module Main (main) where

import Control.Exception (SomeException, try)
import Foreign.C.String (withCStringLen)
import Foreign.C.Types (CChar)
import Foreign.Ptr (Ptr, nullPtr)
import GHC.Exts (unsafeCoerce#)
import GHC.Ptr (Ptr (..))

-- | Move the protocol away from the standard streams.
foreign import ccall unsafe "aihc_repl_engine_start" engineStart :: IO ()

-- | Reply to the last command, and give the address of the next closure.
foreign import ccall safe "aihc_repl_engine_next" engineNext :: IO (Ptr ())

-- | Keep the values of the CAFs after their evaluation.
foreign import ccall unsafe "aihc_keep_cafs" keepCafs :: IO ()

-- | Tell the compiler that the closure raised an exception.
foreign import ccall unsafe "aihc_repl_engine_fail" engineFail :: Ptr CChar -> Int -> IO ()

main :: IO ()
main = keepCafs >> engineStart >> runClosures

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
