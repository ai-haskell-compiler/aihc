{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | The 'ZipList' applicative functor. The module has the module name of GHC's @ghc-internal@, so a
-- later change can move it to @aihc-internal@.
module GHC.Internal.Functor.ZipList
  ( ZipList (..),
  )
where

import GHC.Internal.Base (Alternative (..), Applicative (..), Functor (..), (++), (.), (<$>))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Foldable (Foldable (..))
import GHC.Internal.List (drop)
import GHC.Internal.Read (Read (..))
import GHC.Internal.Show (Show (..), showParen, showString)
import GHC.Internal.Text.Read (lex, readParen)

-- | A list with an 'Applicative' instance that combines the elements at the same position.
-- 'pure' gives an infinite list.
-- '<*>' stops at the end of the shorter list.
-- Use 'getZipList' to get the list.
newtype ZipList a = ZipList {getZipList :: [a]}
  deriving newtype (Eq, Ord, Functor)

-- | GHC derives this instance, so the text uses the record syntax.
instance (Show a) => Show (ZipList a) where
  showsPrec precedence (ZipList values) =
    showParen (precedence >= 11) (showString "ZipList {getZipList = " . showsPrec 0 values . showString "}")

-- | GHC derives this instance, so the text uses the record syntax.
instance (Read a) => Read (ZipList a) where
  readsPrec precedence =
    readParen
      (precedence > 11)
      ( \input ->
          [ (ZipList values, rest)
          | ("ZipList", afterName) <- lex input,
            ("{", afterOpen) <- lex afterName,
            ("getZipList", afterField) <- lex afterOpen,
            ("=", afterEquals) <- lex afterField,
            (values, afterValues) <- readsPrec 0 afterEquals,
            ("}", rest) <- lex afterValues
          ]
      )

instance Foldable ZipList where
  foldr step initial (ZipList values) = foldr step initial values
  length (ZipList values) = length values
  null (ZipList values) = null values

instance Traversable ZipList where
  traverse function (ZipList values) = ZipList <$> traverse function values

instance Applicative ZipList where
  pure value = ZipList (repeatZipList value)
  ZipList functions <*> ZipList values = ZipList (applyZipList functions values)

-- | The empty list is the identity. The alternative appends the part of
-- the second list that goes past the first one, so the length of the
-- result is the longer length.
instance Alternative ZipList where
  empty = ZipList []
  ZipList left <|> ZipList right = ZipList (left ++ drop (length left) right)

repeatZipList :: a -> [a]
repeatZipList value = value : repeatZipList value

applyZipList :: [a -> b] -> [a] -> [b]
applyZipList [] _ = []
applyZipList _ [] = []
applyZipList (f : functions) (value : values) = f value : applyZipList functions values
