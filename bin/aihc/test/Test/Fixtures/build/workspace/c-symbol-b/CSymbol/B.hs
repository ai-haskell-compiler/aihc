module CSymbol.B (sharedB) where

foreign import ccall unsafe "c_symbol_shared"
  sharedB :: IO Int
