{-# LANGUAGE TemplateHaskell #-}

module Typed (code, pass, unit) where

import Maker (Unit, letter, own, same)

code :: Int
code = fromEnum $$letter

pass :: a -> a
pass = $$same

unit :: Unit
unit = $$own
