{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# OPTIONS_GHC -Wno-deriving-defaults -Wunused-local-binds #-}

module Quiet where

import Demo (Identity)

newtype Box a = Box a
  deriving (Identity)

unusedLocal :: ()
unusedLocal = ()
  where
    spare = ()
