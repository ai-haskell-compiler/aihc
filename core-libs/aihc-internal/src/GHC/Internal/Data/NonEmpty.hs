module GHC.Internal.Data.NonEmpty
  ( NonEmpty (..),
  )
where


data NonEmpty a = (:|) a [a]

infixr 5 :|
