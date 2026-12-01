module System.IO.Unsafe
  ( unsafePerformIO,
    unsafeDupablePerformIO,
    unsafeInterleaveIO,
    unsafeFixIO,
  )
where

import GHC.IO (IO)
import GHC.IO.Unsafe (unsafeDupableInterleaveIO, unsafeDupablePerformIO, unsafeInterleaveIO, unsafePerformIO)
import GHC.IORef (newIORef, readIORef, writeIORef)
import GHC.Internal.Base (errorWithoutStackTrace, pure)

-- | A version of 'System.IO.fixIO' that is not thread safe. The action
-- gets its own result lazily. If the action forces its argument, the
-- program stops with an error.
unsafeFixIO :: (a -> IO a) -> IO a
unsafeFixIO k = do
  ref <- newIORef (errorWithoutStackTrace "<<loop>>")
  ans <- unsafeDupableInterleaveIO (readIORef ref)
  result <- k ans
  writeIORef ref result
  pure result
