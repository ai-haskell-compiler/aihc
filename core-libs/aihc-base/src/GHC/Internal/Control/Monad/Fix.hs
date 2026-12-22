-- | This module has code from "Prelude". It has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Internal.Control.Monad.Fix
  ( MonadFix (..),
  )
where

import GHC.Internal.Base (List (..), Maybe (..), Monad (..), (.))
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Exception (throw)
import GHC.Internal.IO (IO)
import GHC.Internal.IO.Exception (FixIOException (..))
import GHC.Internal.IO.Unsafe (unsafeDupableInterleaveIO)
import GHC.Internal.IORef (newIORef, readIORef, writeIORef)
import GHC.Internal.List (head, tail)
import GHC.Prim.MonadFix (MonadFix (..))
import GHC.Tuple (Solo (..))

-- The MonadFix instances are the same as in GHC base, except IO. They are
-- here, beside the Monad instances, and not in Control.Monad.Fix: a module
-- with a recursive do block does not always import Control.Monad.Fix.

instance MonadFix Maybe where
  mfix f = let a = f (unJust a) in a
    where
      unJust (Just x) = x
      unJust Nothing = errorWithoutStackTrace "mfix Maybe: Nothing"

instance MonadFix Solo where
  mfix f = let a = f (unSolo a) in a
    where
      unSolo (MkSolo x) = x

instance MonadFix List where
  mfix f = case fixList (f . head) of
    [] -> []
    (x : _) -> x : mfix (tail . f)
    where
      fixList g = let x = g x in x

instance MonadFix ((->) r) where
  mfix f r = let a = f a r in a

instance MonadFix (Either e) where
  mfix f = let a = f (unRight a) in a
    where
      unRight (Right x) = x
      unRight (Left _) = errorWithoutStackTrace "mfix Either: Left"

-- GHC reads the result through an MVar and throws 'FixIOException' when the
-- function reads its argument too early. Here, a reference holds the result,
-- and an early read throws the same exception.
instance MonadFix IO where
  mfix k = do
    ref <- newIORef (throw FixIOException)
    ans <- unsafeDupableInterleaveIO (readIORef ref)
    result <- k ans
    writeIORef ref result
    return result
