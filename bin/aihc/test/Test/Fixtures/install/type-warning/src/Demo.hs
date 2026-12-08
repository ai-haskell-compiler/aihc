{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Demo where

class Identity a where
  identity :: a -> a

newtype Box a = Box a
  deriving (Identity)

($) :: (a -> b) -> a -> b
f $ x = f x

apply :: (a -> b) -> a -> b
apply f x = f $x

unusedLocal :: ()
unusedLocal = ()
  where
    spare = ()
