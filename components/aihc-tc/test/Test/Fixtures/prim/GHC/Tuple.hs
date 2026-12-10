{-# LANGUAGE PatternSynonyms #-}

module GHC.Tuple
  ( Tuple0,
    Tuple1,
    Unit (..),
    Solo (MkSolo, Solo),
    Tuple2 (..),
    Tuple3 (..)
  )
where

data Unit = ()

data Solo a = MkSolo a

-- | The old name of the 'MkSolo' constructor, kept as a pattern synonym so
-- that code written before the constructor was renamed keeps working.
pattern Solo :: a -> Solo a
pattern Solo a = MkSolo a

type Tuple0 = Unit

type Tuple1 a = Solo a

data Tuple2 a1 a2 = (a1,a2)

data Tuple3 a1 a2 a3 = (a1,a2,a3)
