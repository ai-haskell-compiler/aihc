{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Where a heap object comes from. A unit built with @--info-table-map@
-- has a table of the source of each of its info tables. Each other object
-- has no such information.
module GHC.Internal.InfoProv
  ( InfoProv (..),
    InfoProvEnt,
    ipLoc,
    ipeProv,
    peekInfoProv,
    whereFrom,
  )
where

import Data.Int (Int64)
import GHC.Internal.Foreign.C.String (CString, peekCString)
import GHC.Internal.Foreign.Marshal.Alloc (allocaBytes)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Base (Applicative (..), Maybe (..), Monad (..), String, ($), (++), (<$>))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.ClosureTypes (ClosureType)
import GHC.Internal.Data.Bool (otherwise)
import GHC.Internal.Enum (Enum (..))
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Show (Show (..))
import GHC.Prim (aihcInfoSource#)
import GHC.Internal.Ptr (Ptr (..), nullPtr)

-- | The source of an info table.
data InfoProv = InfoProv
  { ipName :: String,
    ipDesc :: ClosureType,
    ipTyDesc :: String,
    ipLabel :: String,
    ipUnitId :: String,
    ipMod :: String,
    ipSrcFile :: String,
    ipSrcSpan :: String
  }
  deriving (Eq, Show)

-- | An entry of the table of info table sources of the GHC runtime system.
data InfoProvEnt

-- | The file and the span of the source of an info table.
ipLoc :: InfoProv -> String
ipLoc provenance = ipSrcFile provenance ++ ":" ++ ipSrcSpan provenance

-- | The 'InfoProv' of an entry of the GHC table. AIHC has no such table.
ipeProv :: Ptr InfoProvEnt -> Ptr InfoProv
ipeProv _ = errorWithoutStackTrace "GHC.InfoProv.ipeProv is not supported by AIHC"

-- | Read an 'InfoProv' from memory. AIHC has no such records.
peekInfoProv :: Ptr InfoProv -> IO InfoProv
peekInfoProv _ = errorWithoutStackTrace "GHC.InfoProv.peekInfoProv is not supported by AIHC"

-- | The source of the info table of a value. The value is not evaluated.
-- The result is 'Nothing' when the unit of the info table was built without
-- @--info-table-map@, and for an object of the runtime system.
whereFrom :: a -> IO (Maybe InfoProv)
whereFrom value = do
  source <- IO (\state -> case aihcInfoSource# value state of (# next, address #) -> (# next, InfoSource (Ptr address) #))
  case source of
    InfoSource entry
      | entry == nullPtr -> pure Nothing
      | otherwise -> Just <$> readInfoSource entry

-- | The address of one entry of the info table map of the runtime system.
newtype InfoSource = InfoSource (Ptr InfoSource)

-- | The texts and the numbers of one entry. The table of GHC holds the
-- type of the value, and AIHC does not know it, so that text is empty.
readInfoSource :: Ptr InfoSource -> IO InfoProv
readInfoSource entry = do
  name <- text 0
  label <- text 1
  moduleName <- text 2
  package <- text 3
  file <- text 4
  closureType <- infoSourceClosureType entry
  span' <- allocaBytes spanBytes $ \buffer -> do
    _ <- infoSourceSpan entry buffer (fromIntegral spanBytes)
    peekCString buffer
  pure
    InfoProv
      { ipName = name,
        ipDesc = toEnum (fromIntegral closureType),
        ipTyDesc = "",
        ipLabel = label,
        ipUnitId = package,
        ipMod = moduleName,
        ipSrcFile = file,
        ipSrcSpan = span'
      }
  where
    text field = infoSourceText entry field >>= peekCString
    spanBytes = 64

foreign import ccall unsafe "aihc_info_source_text"
  infoSourceText :: Ptr InfoSource -> Int64 -> IO CString

foreign import ccall unsafe "aihc_info_source_closure_type"
  infoSourceClosureType :: Ptr InfoSource -> IO Int64

foreign import ccall unsafe "aihc_info_source_span"
  infoSourceSpan :: Ptr InfoSource -> CString -> Int64 -> IO Int64
