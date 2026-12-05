{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Language.Haskell.TH.Syntax (Loc (..), lift, location, runIO)

main :: IO ()
main = do
  -- As in GHC, the file of a splice location starts at the package
  -- directory, and a splice runs in that directory. Thus, a splice can read
  -- its source file, as quickCheckAll of QuickCheck does.
  putStrLn $(location >>= lift . loc_filename)
  putStrLn $(location >>= runIO . readFile . loc_filename >>= lift . head . lines)
