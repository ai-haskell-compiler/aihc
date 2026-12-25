{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import CSymbol.A (sharedA)
import CSymbol.B (sharedB)
import Language.Haskell.TH (integerL, litE, runIO)

-- Both packages define the C function c_symbol_shared, as hourglass and
-- time-hourglass both define hourglass_clock_calendar.
main :: IO ()
main = do
  a <- sharedA
  b <- sharedB
  print (a + b)
  print ($(runIO ((+) <$> sharedA <*> sharedB) >>= litE . integerL . fromIntegral) :: Int)
