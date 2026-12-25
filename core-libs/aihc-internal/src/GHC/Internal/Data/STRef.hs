-- | Mutable references in the 'ST' monad.
module GHC.Internal.Data.STRef
  ( STRef,
    newSTRef,
    readSTRef,
    writeSTRef,
    modifySTRef,
    modifySTRef',
  )
where

import GHC.Internal.Base (Monad (..))
import GHC.Prim (seq)
import GHC.Internal.ST (ST)
import GHC.Internal.STRef (STRef, newSTRef, readSTRef, writeSTRef)

-- | Mutate the contents of an 'STRef' without forcing the new value.
modifySTRef :: STRef s a -> (a -> a) -> ST s ()
modifySTRef reference transform =
  readSTRef reference >>= \value -> writeSTRef reference (transform value)

-- | Mutate the contents of an 'STRef', forcing the new value to weak head
-- normal form before storing it.
modifySTRef' :: STRef s a -> (a -> a) -> ST s ()
modifySTRef' reference transform =
  readSTRef reference >>= \value ->
    let updated = transform value
     in updated `seq` writeSTRef reference updated
