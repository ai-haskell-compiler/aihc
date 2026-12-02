module CSymbol.A (sharedA) where

foreign import ccall unsafe "c_symbol_shared"
  sharedA :: IO Int
