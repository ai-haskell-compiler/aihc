{-# LANGUAGE TemplateHaskell #-}

module User (user) where

import Maker (maker)

user :: Bool
user = $maker
