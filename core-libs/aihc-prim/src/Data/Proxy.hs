{-# LANGUAGE PolyKinds #-}

-- | The 'Proxy' type, which has one value and carries a type.
module Data.Proxy (Proxy (..), asProxyTypeOf, KProxy (..)) where

import GHC.Classes (Eq (..), Ord (..))
import GHC.Internal.Base (Functor (..))
import GHC.Types (Bool (..), Ordering (..))

-- | Written as GHC writes it, with the kind of @t@ left to inference: the
-- kind variable is then an inferred binder of the constructor, so
-- @Proxy \@a@ applies to @t@ rather than to its kind.
data Proxy t = Proxy

-- | A proxy for a kind. GHC keeps it for code that predates kind
-- polymorphism.
data KProxy t = KProxy

-- | Give the first argument the type of the proxy argument.
asProxyTypeOf :: a -> proxy a -> a
asProxyTypeOf x _ = x

-- | Every 'Proxy' carries the same (absent) information, so any two of one
-- type are equal.
--
-- @base@ gives 'Proxy' many more instances. They are not here because
-- 'Data.Typeable.Internal' imports this module and sits below 'Prelude': an import
-- of 'Prelude' or of 'Data.Semigroup.Internal' from here closes a cycle.
instance Eq (Proxy a) where
  _ == _ = True
  _ /= _ = False

instance Ord (Proxy a) where
  compare _ _ = EQ
  _ < _ = False
  _ <= _ = True
  _ > _ = False
  _ >= _ = True
  max _ _ = Proxy
  min _ _ = Proxy

instance Functor Proxy where
  fmap _ _ = Proxy
