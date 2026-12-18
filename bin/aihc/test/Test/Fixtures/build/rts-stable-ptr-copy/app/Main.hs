module Main (main) where

import Copy (copyStablePtr, freeFromC, freeFunPtrsFromC, wrap)
import Foreign.StablePtr (castStablePtrToPtr, deRefStablePtr, freeStablePtr, newStablePtr)

main :: IO ()
main = do
  original <- newStablePtr "kept"
  copy <- copyStablePtr original
  -- The copy keeps the value after the free of the original.
  freeStablePtr original
  deRefStablePtr copy >>= putStrLn
  -- The free of the copy frees the entry, so a new stable pointer gets it.
  freeFromC copy
  other <- newStablePtr "other"
  print (castStablePtrToPtr other == castStablePtrToPtr original)
  first <- wrap (return ())
  second <- wrap (return ())
  freeFunPtrsFromC first second
