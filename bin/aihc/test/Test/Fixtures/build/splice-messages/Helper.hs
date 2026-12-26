{-# LANGUAGE CPP #-}

module Helper where

import Language.Haskell.TH (Exp, Q, integerL, litE, reportWarning, runIO)

#warning the helper has a warning

answer :: Q Exp
answer = do
  reportWarning "the splice reports a warning"
  runIO (putStrLn "the splice writes to its output\r")
  litE (integerL 42)
