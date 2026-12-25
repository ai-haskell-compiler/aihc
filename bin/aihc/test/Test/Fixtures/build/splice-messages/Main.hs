{-# LANGUAGE TemplateHaskell #-}

module Main where

import Helper (answer)

main :: IO ()
main = print $answer
