-- | Mutable references in the lazy 'ST' monad. Each operation is the strict
-- operation under 'strictToLazyST'.
module Data.STRef.Lazy
  ( STRef,
    newSTRef,
    readSTRef,
    writeSTRef,
    modifySTRef,
  )
where

import Control.Monad.ST.Lazy (ST, strictToLazyST)
import Data.STRef (STRef)
import Data.STRef qualified as Strict

-- | Make a new reference.
newSTRef :: a -> ST s (STRef s a)
newSTRef value = strictToLazyST (Strict.newSTRef value)

-- | Read the value of a reference.
readSTRef :: STRef s a -> ST s a
readSTRef ref = strictToLazyST (Strict.readSTRef ref)

-- | Write a new value into a reference.
writeSTRef :: STRef s a -> a -> ST s ()
writeSTRef ref value = strictToLazyST (Strict.writeSTRef ref value)

-- | Apply a function to the value of a reference. The function is not
-- applied until the value is demanded.
modifySTRef :: STRef s a -> (a -> a) -> ST s ()
modifySTRef ref function = strictToLazyST (Strict.modifySTRef ref function)
