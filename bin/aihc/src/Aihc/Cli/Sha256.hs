-- | The SHA-256 digest of bytes. The C code uses the SHA-256 instructions of
-- the processor. A build hashes each file that it reads and each file that
-- it writes, so the digest is a part of the time of each build.
module Aihc.Cli.Sha256
  ( hash,
    hashlazy,
  )
where

import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BSI
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Word (Word64, Word8)
import Foreign.Marshal.Alloc (allocaBytesAligned)
import Foreign.Ptr (Ptr, castPtr)
import System.IO.Unsafe (unsafePerformIO)

-- | The digest of a string, as 32 bytes.
hash :: BS.ByteString -> BS.ByteString
hash bytes = digestOf [bytes]

-- | The digest of a lazy string, as 32 bytes.
hashlazy :: BL.ByteString -> BS.ByteString
hashlazy = digestOf . BL.toChunks

digestOf :: [BS.ByteString] -> BS.ByteString
digestOf chunks =
  unsafePerformIO $
    allocaBytesAligned (fromIntegral c_state_bytes) 8 $ \state -> do
      c_init state
      mapM_ (update state) chunks
      BSI.create 32 (c_finish state)
  where
    update state chunk =
      unsafeUseAsCStringLen chunk $ \(start, size) ->
        -- A collection waits for an unsafe call, so a long string takes the
        -- safe one.
        (if size < 65536 then c_update_unsafe else c_update_safe) state (castPtr start) (fromIntegral size)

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
