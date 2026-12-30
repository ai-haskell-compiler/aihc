-- | The SHA-256 digest of bytes. The C code uses the SHA-256 instructions of
-- the processor. A build hashes each file that it reads and each file that
-- it writes, so the digest is a part of the time of each build.
module Aihc.Cli.Sha256
  ( hash,
    hashlazy,
  )
where

import Control.Monad.ST (ST, runST)
import Control.Monad.ST.Unsafe (unsafeIOToST)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Primitive.ByteArray (indexByteArray, newAlignedPinnedByteArray, newPinnedByteArray, unsafeFreezeByteArray, withMutableByteArrayContents)
import Data.Word (Word64, Word8)
import Foreign.Ptr (Ptr, castPtr)

-- | The digest of a string, as 32 bytes.
hash :: BS.ByteString -> BS.ByteString
hash bytes = digestOf [bytes]

-- | The digest of a lazy string, as 32 bytes.
hashlazy :: BL.ByteString -> BS.ByteString
hashlazy = digestOf . BL.toChunks

digestOf :: [BS.ByteString] -> BS.ByteString
digestOf chunks = runST $ do
  -- C code gets the addresses, so the arrays must not move.
  state <- newAlignedPinnedByteArray (fromIntegral c_state_bytes) 8
  digest <- newPinnedByteArray digestBytes
  withMutableByteArrayContents state $ \statePointer -> do
    let context = castPtr statePointer
    callC (c_init context)
    mapM_ (callC . update context) chunks
    withMutableByteArrayContents digest (callC . c_finish context)
  result <- unsafeFreezeByteArray digest
  pure (fst (BS.unfoldrN digestBytes (\index -> Just (indexByteArray result index, index + 1)) 0))
  where
    update context chunk =
      unsafeUseAsCStringLen chunk $ \(start, size) ->
        -- A collection waits for an unsafe call, so a long string takes the
        -- safe one.
        (if size < 65536 then c_update_unsafe else c_update_safe) context (castPtr start) (fromIntegral size)

-- | The size of a digest.
digestBytes :: Int
digestBytes = 32

-- | Call a C function in 'ST'. A foreign import can only have the type 'IO'.
-- The action must write only to arrays of the same 'ST' computation. The
-- functions of this module do that.
callC :: IO a -> ST s a
callC = unsafeIOToST

-- | The state of one digest.
data State

foreign import ccall unsafe "aihc_sha256_state_bytes"
  c_state_bytes :: Word64

foreign import ccall unsafe "aihc_sha256_init"
  c_init :: Ptr State -> IO ()

foreign import ccall unsafe "aihc_sha256_update"
  c_update_unsafe :: Ptr State -> Ptr Word8 -> Word64 -> IO ()

foreign import ccall safe "aihc_sha256_update"
  c_update_safe :: Ptr State -> Ptr Word8 -> Word64 -> IO ()

foreign import ccall unsafe "aihc_sha256_finish"
  c_finish :: Ptr State -> Ptr Word8 -> IO ()
