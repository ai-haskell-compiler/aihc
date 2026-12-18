module Copy (copyStablePtr, freeFromC, freeFunPtrsFromC, wrap) where

import Foreign.Ptr (FunPtr)
import Foreign.StablePtr (StablePtr)

foreign import ccall unsafe "c_copy_stable_ptr" copyStablePtr :: StablePtr a -> IO (StablePtr a)

foreign import ccall unsafe "c_free_stable_ptr" freeFromC :: StablePtr a -> IO ()

foreign import ccall unsafe "c_free_fun_ptrs" freeFunPtrsFromC :: FunPtr (IO ()) -> FunPtr (IO ()) -> IO ()

foreign import ccall "wrapper" wrap :: IO () -> IO (FunPtr (IO ()))
