{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

module Main where

import Foreign.Marshal.Utils (copyBytes)
import GHC.Exts
import GHC.IO (IO (..))
import GHC.Ptr (Ptr (..), nullPtr)
import System.Mem.StableName (makeStableName)

data Region = Region Compact#
data Link = Link Int Link
data Payload = Payload (Array# Link) ByteArray#

payload :: Link -> IO Payload
payload link = IO $ \state -> case newArray# 2# link state of
  (# allocated, array #) -> case unsafeFreezeArray# array allocated of
    (# frozen, values #) -> case newByteArray# 1# frozen of
      (# next, bytes #) -> case writeWord8Array# bytes 0# (wordToWord8# 7##) next of
        written -> case unsafeFreezeByteArray# bytes written of
          (# done, octets #) -> (# done, Payload values octets #)

newRegion :: IO Region
newRegion = IO $ \state -> case compactNew# 0## state of
  (# next, region #) -> (# next, Region region #)

resize :: Region -> IO ()
resize (Region region) = IO $ \state -> case compactResize# region 0## state of
  next -> (# next, () #)

add :: Region -> a -> IO a
add (Region region) value = IO (compactAddWithSharing# region value)

firstBlock :: Region -> IO (Ptr (), Word)
firstBlock (Region region) = IO $ \state -> case compactGetFirstBlock# region state of
  (# next, address, bytes #) -> (# next, (Ptr address, W# bytes) #)

nextBlock :: Region -> Ptr () -> IO (Ptr (), Word)
nextBlock (Region region) (Ptr previous) = IO $ \state -> case compactGetNextBlock# region previous state of
  (# next, address, bytes #) -> (# next, (Ptr address, W# bytes) #)

copyBlock :: Ptr () -> (Ptr (), Word) -> IO (Ptr ())
copyBlock (Ptr previous) (source, W# bytes) = do
  target <- IO $ \state -> case compactAllocateBlock# bytes previous state of
    (# next, address #) -> (# next, Ptr address #)
  copyBytes target source (fromIntegral (W# bytes))
  pure target

copyRest :: Region -> Ptr () -> Ptr () -> IO ()
copyRest region source target = do
  block@(address, _) <- nextBlock region source
  if address == nullPtr
    then pure ()
    else do
      copied <- copyBlock target block
      copyRest region address copied

importRoot :: Ptr () -> Ptr () -> IO (Maybe a)
importRoot (Ptr first) (Ptr root) = IO $ \state -> case compactFixupPointers# first root state of
  (# next, _, address #)
    | isTrue# (eqAddr# address nullAddr#) -> (# next, Nothing #)
    | otherwise -> case addrToAny# address of
        (# value #) -> (# next, Just value #)

roundTrip :: Region -> a -> IO (Maybe a)
roundTrip region@(Region handle) !root = IO $ \state -> keepAlive# handle state $ \kept ->
  case transfer of IO action -> action kept
  where
    transfer = do
      oldRoot <- IO $ \state -> case anyToAddr# root state of
        (# next, address #) -> (# next, Ptr address #)
      first@(source, _) <- firstBlock region
      target <- copyBlock nullPtr first
      copyRest region source target
      importRoot target oldRoot

main :: IO ()
main = do
  region <- newRegion
  let loop = Link 21 loop
  shared <- add region loop
  resize region
  root <- payload shared >>= add region
  restored <- roundTrip region root
  case restored of
    Just (Payload values bytes) -> case indexArray# values 0# of
      (# left@(Link value same) #) -> case indexArray# values 1# of
        (# right #) -> do
          leftName <- makeStableName left
          rightName <- makeStableName right
          sameName <- makeStableName same
          let octet = W# (word8ToWord# (indexWord8Array# bytes 0#))
          print (value, octet, leftName == rightName, leftName == sameName)
    Nothing -> fail "The compact import failed."
