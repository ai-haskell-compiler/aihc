{-# LANGUAGE CApiFFI #-}

-- | File locks with @flock@.
module GHC.Internal.IO.Handle.Lock.Descriptor
  ( lockDescriptor,
    unlockDescriptor,
  )
where

import GHC.Internal.Base (Monad (..), String)
import GHC.Internal.Bits ((.|.))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Data.Bool (Bool (..), not, (&&))
import GHC.Internal.Foreign.C.Error (eINTR, eWOULDBLOCK, getErrno, throwErrno, throwErrnoIfMinus1_)
import GHC.Internal.Foreign.C.Types (CInt (..))
import GHC.Internal.IO.FD (FD (..))
import GHC.Internal.IO.Handle.Lock.Common (LockMode (..))
import GHC.Internal.Num (Num (..))
import GHC.Types (IO)

-- | Lock the file of a descriptor. When the call must not wait and another
-- process holds a lock that conflicts, the result is 'False'.
lockDescriptor :: String -> FD -> LockMode -> Bool -> IO Bool
lockDescriptor location descriptor mode wait = attempt
  where
    operation =
      ( case mode of
          SharedLock -> lockShared
          ExclusiveLock -> lockExclusive
      )
        .|. (if wait then 0 else lockNonBlocking)
    attempt = do
      result <- c_flock (fdFD descriptor) operation
      if result == 0
        then return True
        else do
          errno <- getErrno
          if errno == eINTR
            then attempt
            else
              if errno == eWOULDBLOCK && not wait
                then return False
                else throwErrno location

-- | Release the lock of the file of a descriptor.
unlockDescriptor :: String -> FD -> IO ()
unlockDescriptor location descriptor =
  throwErrnoIfMinus1_ location (c_flock (fdFD descriptor) lockUnlock)

-- The call can wait for a different process or thread. An unsafe call would
-- keep the capability during that time, and stop all other threads.
foreign import capi interruptible "sys/file.h flock"
  c_flock :: CInt -> CInt -> IO CInt

foreign import capi unsafe "sys/file.h value LOCK_SH"
  lockShared :: CInt

foreign import capi unsafe "sys/file.h value LOCK_EX"
  lockExclusive :: CInt

foreign import capi unsafe "sys/file.h value LOCK_NB"
  lockNonBlocking :: CInt

foreign import capi unsafe "sys/file.h value LOCK_UN"
  lockUnlock :: CInt
