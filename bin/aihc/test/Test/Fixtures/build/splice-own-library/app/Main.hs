{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Answer (answer)
import Language.Haskell.TH (integerL, litE)

main :: IO ()
main = print ($(litE (integerL answer)) :: Integer)
