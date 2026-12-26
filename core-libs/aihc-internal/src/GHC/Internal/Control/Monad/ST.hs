-- | The strict state-transformer monad.
module GHC.Internal.Control.Monad.ST
  ( ST,
    RealWorld,
    runST,
    fixST,
    stToIO,
  )
where

import GHC.Internal.IO (stToIO)
import GHC.Prim (RealWorld)
import GHC.Prim.MonadFix (MonadFix (..))
import GHC.Internal.ST (ST, runST)

-- | Give the computation its own result, as a lazy value.
fixST :: (a -> ST s a) -> ST s a
fixST = mfix
