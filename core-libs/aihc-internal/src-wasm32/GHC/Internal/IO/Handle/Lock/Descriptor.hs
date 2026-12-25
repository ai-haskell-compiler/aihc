-- | WASI has no file locks. Each call reports 'FileLockingNotSupported',
-- as GHC does on a platform without locks.
module GHC.Internal.IO.Handle.Lock.Descriptor
  ( lockDescriptor,
    unlockDescriptor,
  )
where

import GHC.Internal.Base (String)
import GHC.Internal.Data.Bool (Bool)
import GHC.Internal.IO (throwIO)
import GHC.Internal.IO.FD (FD)
import GHC.Internal.IO.Handle.Lock.Common (FileLockingNotSupported (..), LockMode)
import GHC.Types (IO)

lockDescriptor :: String -> FD -> LockMode -> Bool -> IO Bool
lockDescriptor _ _ _ _ = throwIO FileLockingNotSupported

unlockDescriptor :: String -> FD -> IO ()
unlockDescriptor _ _ = throwIO FileLockingNotSupported
