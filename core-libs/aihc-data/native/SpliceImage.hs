{-# LANGUAGE MagicHash #-}

-- | The program of the image of native splices. See
-- "Aihc.Cli.Splice" and "Aihc.TH.NativeEngine".
--
-- The image has the packages that the splices of a package can use, and
-- no splice code. For each module with splices, the compiler starts the
-- image and loads the objects of the splice package into the memory of
-- the process with the commands of @aihc_native_loader.c@. Then it sends
-- the address of the closure of each splice. Thus no linker runs for a
-- module.
module Main (main) where

import Aihc.TH.NativeEngine (LoaderCommand, LoaderOwns, serveLoaded)
import Foreign.Ptr (FunPtr)
import GHC.Exts (unsafeCoerce#)
import GHC.Ptr (Ptr (..))

foreign import ccall "&aihc_native_loader_command" loaderCommand :: FunPtr LoaderCommand

foreign import ccall "&aihc_native_loader_owns" loaderOwns :: FunPtr LoaderOwns

main :: IO ()
main = serveLoaded loaderCommand loaderOwns closureAction

-- | The closure at an address. A static closure does not move, so its
-- address is the value itself.
closureAction :: Ptr () -> IO ()
closureAction (Ptr address) = unsafeCoerce# address
