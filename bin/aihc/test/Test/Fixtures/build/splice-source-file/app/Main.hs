{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Language.Haskell.TH.Syntax (Loc (..), getPackageRoot, lift, location, runIO)

main :: IO ()
main = do
  -- As in GHC, the file of a splice location starts at the package
  -- directory, and a splice runs in that directory. Thus, a splice can read
  -- its source file, as quickCheckAll of QuickCheck does.
  putStrLn $(location >>= lift . loc_filename)
  putStrLn $(location >>= runIO . readFile . loc_filename >>= lift . head . lines)
  -- A splice gets the root directory of its package. Thus, a splice can
  -- read a file of the package, as makeRelativeToProject does.
  putStrLn $(getPackageRoot >>= runIO . readFile . (++ "/splice-source-file.cabal") >>= lift . head . lines)
