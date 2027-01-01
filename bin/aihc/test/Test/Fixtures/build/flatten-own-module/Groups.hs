{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TemplateHaskell #-}

module Groups where

above :: Bool
above = False

local :: Int -> Int
local id = id

imported :: Int -> Int
imported = id

data Flag (flag :: Bool) = Flag

promoted :: Flag True
promoted = Flag

pure []

data Answer = False | Unknown

data True = Yes

id :: Answer
id = Unknown
