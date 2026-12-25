-- | Error handling for marshalling functions.
module GHC.Internal.Foreign.Marshal.Error
  ( throwIf,
    throwIf_,
    throwIfNeg,
    throwIfNeg_,
    throwIfNull,
    void,
  )
where

import GHC.Internal.Foreign.Ptr (Ptr, nullPtr)
import GHC.Internal.Base (Monad (..), String, const)
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO.Exception (ioError, userError)
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Num (Num (..))

-- | Run an action and test its result.
-- If the test is true, throw an I/O error with the message that the second function gives.
-- Otherwise, return the result.
throwIf :: (a -> Bool) -> (a -> String) -> IO a -> IO a
throwIf failed describe action =
  action >>= \value ->
    if failed value
      then ioError (userError (describe value))
      else return value

-- | Do the same as 'throwIf' but discard the result.
throwIf_ :: (a -> Bool) -> (a -> String) -> IO a -> IO ()
throwIf_ failed describe action = void (throwIf failed describe action)

-- | Run an action and throw an I/O error if its result is less than zero.
-- The function gives the message of the error.
throwIfNeg :: (Ord a, Num a) => (a -> String) -> IO a -> IO a
throwIfNeg = throwIf (< 0)

-- | Do the same as 'throwIfNeg' but discard the result.
throwIfNeg_ :: (Ord a, Num a) => (a -> String) -> IO a -> IO ()
throwIfNeg_ = throwIf_ (< 0)

-- | Throw an error with the message when the action returns a null pointer.
throwIfNull :: String -> IO (Ptr a) -> IO (Ptr a)
throwIfNull message = throwIf (== nullPtr) (const message)

-- | Run an action and discard its result.
void :: IO a -> IO ()
void action = action >> return ()
