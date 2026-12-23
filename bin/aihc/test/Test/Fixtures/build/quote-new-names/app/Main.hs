{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Nest (difference)

main :: IO ()
main = print ($(difference 3) 10 2 (1 :: Int))
