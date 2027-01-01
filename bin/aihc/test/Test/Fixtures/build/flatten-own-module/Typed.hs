{-# LANGUAGE TemplateHaskell #-}

module Typed (code, pass) where

import Maker (letter, same)

code :: Int
code = fromEnum $$letter

pass :: a -> a
pass = $$same
