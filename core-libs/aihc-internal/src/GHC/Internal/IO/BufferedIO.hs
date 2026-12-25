{-# LANGUAGE NamedFieldPuns #-}

-- | Buffered devices. The class lives in "GHC.Internal.IO.Types".
module GHC.Internal.IO.BufferedIO
  ( BufferedIO (..),
    readBuf,
    readBufNonBlocking,
    writeBuf,
    writeBufNonBlocking,
  )
where

import GHC.Internal.Data.Maybe (Maybe (..))
import GHC.Internal.IO (IO)
import GHC.Internal.IO.Buffer (Buffer (..), bufferAvailable, bufferElems, withBuffer)
import GHC.Internal.Int (Int)
import GHC.Internal.Base (Monad (..), ($))
import GHC.Internal.IO.Types (BufferedIO (..), RawIO (..))
import GHC.Internal.Num (Num (..))
import GHC.Internal.Ptr (plusPtr)
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Word (Word8)

-- | Read from a device into the free space of a buffer.
-- Return the number of elements read and the new buffer.
readBuf :: (RawIO dev) => dev -> Buffer Word8 -> IO (Int, Buffer Word8)
readBuf device buffer@Buffer {bufR, bufOffset} = do
  let bytes = bufferAvailable buffer
  count <- withBuffer buffer $ \pointer -> read device (pointer `plusPtr` bufR) (bufOffset + fromIntegral bufR) bytes
  return (count, buffer {bufR = bufR + count})

-- | Read from a device into the free space of a buffer without blocking.
-- The result is 'Nothing' if the device has no data. Otherwise it is the
-- number of elements read. Return also the new buffer.
readBufNonBlocking :: (RawIO dev) => dev -> Buffer Word8 -> IO (Maybe Int, Buffer Word8)
readBufNonBlocking device buffer@Buffer {bufR, bufOffset} = do
  let bytes = bufferAvailable buffer
  result <- withBuffer buffer $ \pointer -> readNonBlocking device (pointer `plusPtr` bufR) (bufOffset + fromIntegral bufR) bytes
  case result of
    Nothing -> return (Nothing, buffer)
    Just count -> return (Just count, buffer {bufR = bufR + count})

-- | Write the live elements of a buffer to a device.
-- The result is an empty buffer. Its device offset is after the written elements.
writeBuf :: (RawIO dev) => dev -> Buffer Word8 -> IO (Buffer Word8)
writeBuf device buffer@Buffer {bufL, bufOffset} = do
  let bytes = bufferElems buffer
  withBuffer buffer $ \pointer -> write device (pointer `plusPtr` bufL) bufOffset bytes
  return buffer {bufL = 0, bufR = 0, bufOffset = bufOffset + fromIntegral bytes}

-- | Write the live elements of a buffer to a device without blocking.
-- Return the number of elements written and the new buffer.
writeBufNonBlocking :: (RawIO dev) => dev -> Buffer Word8 -> IO (Int, Buffer Word8)
writeBufNonBlocking device buffer@Buffer {bufL, bufOffset} = do
  let bytes = bufferElems buffer
  written <- withBuffer buffer $ \pointer -> writeNonBlocking device (pointer `plusPtr` bufL) bufOffset bytes
  return (written, buffer {bufL = bufL + written, bufOffset = bufOffset + fromIntegral written})
