{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Accessor (accessor)
import Nest (difference)

accessor [d|data Slot = Slot {path :: Int}|]

main :: IO ()
main = do
  print ($(difference 3) 10 2 (1 :: Int))
  print (withField 'x', path)
