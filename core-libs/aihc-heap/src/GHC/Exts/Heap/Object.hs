{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | The description of a heap object of the AIHC runtime system.
--
-- The description differs from the description of GHC in these points:
--
-- * A partial application is a 'FunClosure' that holds its arguments. AIHC
--   has no object for the function itself.
-- * The free variables of a 'ThunkClosure' that are not pointers are absent.
-- * Each array, small array, and mutable reference is a 'MutArrClosure'. AIHC
--   has one kind of object for them.
-- * A thunk that a thread evaluates, an @MVar#@, a weak pointer, a thread, and
--   each other runtime object is an 'UnsupportedClosure'.
-- * A 'ConstrClosure' has its names only if the unit of the constructor has
--   the option @--info-table-map@. If not, the names are empty.
module GHC.Exts.Heap.Object
  ( objectClosure,
  )
where

import Data.Bits (shiftR, (.&.))
import GHC.Exts
import GHC.Exts.Heap.ClosureTypes
import GHC.Exts.Heap.Closures
import GHC.Exts.Heap.InfoTable
import GHC.IO (IO (..))
import GHC.InfoProv (InfoProv (..), whereFrom)
import GHC.Prim (aihcClosureFieldIsPointer#, aihcClosurePointer#, aihcClosureShape#, aihcClosureWord#)
import Prelude

-- | Describe a heap object. The object is not evaluated.
objectClosure :: Box -> IO Closure
objectClosure (Box object) = do
  shape <- IO (\state -> case aihcClosureShape# object state of (# next, shape #) -> (# next, I# shape #))
  let count = shape `shiftR` 8
      closureType = toEnum (shape .&. 255)
      table pointers others =
        StgInfoTable
          { entry = Nothing,
            ptrs = fromIntegral (pointers :: Int),
            nptrs = fromIntegral (others :: Int),
            tipe = closureType,
            srtlen = 0,
            code = Nothing
          }
      pointerTable pointers = table (length pointers) 0
  case closureType of
    CONSTR -> do
      (pointers, others) <- objectFields object count
      source <- whereFrom object
      let text field = maybe "" field source
      pure (ConstrClosure (table (length pointers) (length others)) pointers others (text ipUnitId) (text ipMod) (text ipName))
    THUNK -> do
      (pointers, _) <- objectFields object count
      pure (ThunkClosure (pointerTable pointers) pointers [])
    IND -> IndClosure (table 1 0) <$> objectPointer object 0
    ARR_WORDS -> do
      contents <- mapM (objectWord object) [0 .. (count + 7) `div` 8 - 1]
      pure (ArrWordsClosure (table 0 (length contents)) (fromIntegral count) contents)
    _
      | closureType == FUN || closureType == PAP -> do
          (pointers, others) <- objectFields object count
          pure (FunClosure (table (length pointers) (length others)) pointers others)
      | closureType == MUT_ARR_PTRS_CLEAN || closureType == MUT_ARR_PTRS_FROZEN_CLEAN -> do
          pointers <- mapM (objectPointer object) [0 .. count - 1]
          pure (MutArrClosure (pointerTable pointers) (fromIntegral count) (fromIntegral count) pointers)
      | otherwise -> pure (UnsupportedClosure (table 0 0))

-- | The pointers and the other words of the first fields, each in the order
-- of the object.
objectFields :: Any -> Int -> IO ([Box], [Word])
objectFields object count = go (count - 1) [] []
  where
    go index@(I# field) pointers others
      | index < 0 = pure (pointers, others)
      | otherwise = do
          isPointer <- IO (\state -> case aihcClosureFieldIsPointer# object field state of (# next, flag #) -> (# next, isTrue# flag #))
          if isPointer
            then do
              pointer <- objectPointer object index
              go (index - 1) (pointer : pointers) others
            else do
              word <- objectWord object index
              go (index - 1) pointers (word : others)

objectPointer :: Any -> Int -> IO Box
objectPointer object (I# field) =
  IO (\state -> case aihcClosurePointer# object field state of (# next, pointer #) -> (# next, Box pointer #))

-- | The word in a field that is not a pointer, or a word of a byte array.
objectWord :: Any -> Int -> IO Word
objectWord object (I# field) =
  IO (\state -> case aihcClosureWord# object field state of (# next, word #) -> (# next, W# word #))
