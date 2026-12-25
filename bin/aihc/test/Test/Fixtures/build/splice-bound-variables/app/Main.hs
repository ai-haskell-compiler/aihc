{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}

module Main (main) where

import Quotes (atTwoLevels, byLet, byOuterQuote, byPattern, inDeclaration, inTypedQuote, inViewPattern)

value :: String
value = "the variable of Main"

main :: IO ()
main = do
  mapM_ putStrLn [$(byLet "let"), $(byPattern "pattern"), $(byOuterQuote "outer"), $(inTypedQuote "typed"), $(inDeclaration "declaration"), $(atTwoLevels "two levels"), $(inViewPattern "view")]
  putStrLn value
