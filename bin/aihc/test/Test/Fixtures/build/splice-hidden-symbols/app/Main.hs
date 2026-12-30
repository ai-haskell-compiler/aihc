{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Answer (answer)

main :: IO ()
main = print ($(answer 42) :: Int)
