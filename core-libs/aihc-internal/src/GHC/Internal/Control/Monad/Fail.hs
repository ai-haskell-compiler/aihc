-- | This module has code from "Prelude". It has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Internal.Control.Monad.Fail
  ( MonadFail (..),
  )
where

import GHC.Internal.Base (List (..), Maybe (..))
import GHC.Internal.IO (IO)
import GHC.Internal.IO.Exception (ioError, userError)
import GHC.Prim.MonadFail (MonadFail (..))

-- | Match GHC: 'fail' throws an 'IOError' that 'isUserError' accepts.
instance MonadFail IO where
  fail message = ioError (userError message)

instance MonadFail List where
  fail _ = []

instance MonadFail Maybe where
  fail _ = Nothing
