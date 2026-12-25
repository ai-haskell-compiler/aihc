-- | This module has code from "Prelude". It has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Internal.Data.Proxy
  ( Proxy (..),
  )
where

import Data.Proxy (Proxy (..))
import GHC.Internal.Base (Alternative (..), Applicative (..), Monad (..), MonadPlus)

instance Applicative Proxy where
  pure _ = Proxy
  _ <*> _ = Proxy

instance Monad Proxy where
  _ >>= _ = Proxy

instance Alternative Proxy where
  empty = Proxy
  _ <|> _ = Proxy

instance MonadPlus Proxy
