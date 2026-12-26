{-# LANGUAGE OverloadedStrings #-}

-- | The bundle of naming facts and type facts that the playground helper
-- of The Lazy Reader loads instead of the core libraries.
--
-- The guide compiles its helper to WebAssembly, and a browser cannot
-- compile the core libraries in a time a reader waits for. The bundle
-- holds what the front end needs of them: the exports of every module,
-- for name resolution, and the type facts, for the type checker.
--
-- A bundle is one file in two parts:
--
-- * A header, decoded at once. It names the primitive package, and it
--   holds the resolve artifact of every module.
--
-- * The type section: the facts of all modules as one interface, in the
--   format of "Aihc.Cli.TypeArtifact". The decoder makes a fact when the
--   type checker looks it up. Thus the helper decodes only the facts that
--   the checked module uses.
--
-- The store formats do not change. The bundle holds resolve artifacts as
-- the store writes them, and it encodes the type facts with the encoder of
-- the type artifacts.
module Aihc.Cli.PlayBundle
  ( BundleModule (..),
    encodeBundle,
    LoadedBundle (..),
    BundleStats (..),
    loadBundle,
  )
where

import Aihc.Cbor (cborArray, cborBytes, cborInt, cborText, getArrayLength, getInt, getMajor, getText)
import Aihc.Cli.ResolveArtifact (ResolveArtifact (..), decodeResolveArtifact)
import Aihc.Cli.TypeArtifact (decodeTypeInterface, encodeTypeInterface)
import Aihc.Resolve (ModuleExports, ModuleKey (..), Package (..), PackageId (..), moduleExportsFromList)
import Aihc.Tc
  ( MergeCheck (..),
    TcInterface (..),
    mergeTcInterfaces,
  )
import Aihc.Tc.Share (renumberTcInterface)
import Control.Monad (replicateM, unless, (<$!>))
import Data.Binary.Get qualified as Get
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

-- | One module of the bundle: its package and its resolve artifact, as
-- the store holds it.
data BundleModule = BundleModule
  { bundleModulePackage :: !Package,
    bundleModuleName :: !Text,
    bundleModuleResolve :: !BS.ByteString
  }

-- | What a loaded bundle gives the helper.
data LoadedBundle = LoadedBundle
  { -- | The identity of the primitive package, for the type checker
    -- configuration.
    loadedPrim :: !PackageId,
    loadedExports :: !ModuleExports,
    -- | The type facts. Each map value is a thunk over the bytes of the
    -- fact.
    loadedInterface :: !TcInterface,
    loadedStats :: !BundleStats
  }

data BundleStats = BundleStats
  { statsModules :: !Int,
    statsNamingBytes :: !Int,
    statsTypeBytes :: !Int,
    -- | The number of facts. The field is lazy, because the count needs
    -- the keys of all maps.
    statsFacts :: Int
  }
  deriving (Show)

bundleMagic :: Text
bundleMagic = "aihc-play-bundle-6"

-- | Write a bundle: the primitive package identity, the modules, and the
-- type interfaces of the modules.
encodeBundle :: PackageId -> [BundleModule] -> [TcInterface] -> BL.ByteString
encodeBundle prim modules interfaces =
  Builder.toLazyByteString (putHeader <> Builder.byteString typeSection)
  where
    -- The ranges of the uniques of the modules have large numbers. Small
    -- numbers make the bundle smaller.
    typeSection = encodeTypeInterface 0 (renumberTcInterface (mergeTcInterfaces TrustMergedFacts interfaces))
    putHeader =
      cborArray 4
        <> cborText bundleMagic
        <> putPackageId prim
        <> encodeList putModule modules
        <> cborInt (BS.length typeSection)
    putModule modu =
      cborArray 4
        <> cborText (packageName (bundleModulePackage modu))
        <> putPackageId (packageId (bundleModulePackage modu))
        <> cborText (bundleModuleName modu)
        <> cborBytes (bundleModuleResolve modu)

-- | Decode a bundle. The header is decoded now; the type section is kept
-- as bytes, and each fact is decoded when the type checker looks it up.
loadBundle :: BS.ByteString -> Either String LoadedBundle
loadBundle bytes =
  case Get.runGetOrFail getHeader (BL.fromStrict bytes) of
    Left (_, _, message) -> Left ("invalid bundle: " <> message)
    Right (_, consumed, header) -> do
      let section = BS.drop (fromIntegral consumed) bytes
      unless (BS.length section == headerTypeBytes header) $
        Left "invalid bundle: the type section has the wrong length"
      exports <- traverse moduleExports (headerModules header)
      !interface <- either (Left . ("invalid bundle: " <>)) Right (decodeTypeInterface 0 section)
      let facts =
            sum
              [ Map.size (tcInterfaceTermMap interface),
                Map.size (tcInterfaceTyConMap interface),
                Map.size (tcInterfaceDataTypeMap interface),
                Map.size (tcInterfaceClassMap interface),
                Map.size (tcInterfaceInstanceMap interface),
                Map.size (tcInterfaceDataFamilyInstanceMap interface),
                Map.size (tcInterfaceTypeFamilyInstanceMap interface),
                Map.size (tcInterfacePatSynMap interface),
                Map.size (tcInterfaceForeignImportMap interface)
              ]
      pure
        LoadedBundle
          { loadedPrim = headerPrim header,
            loadedExports = moduleExportsFromList exports,
            loadedInterface = interface,
            loadedStats =
              BundleStats
                { statsModules = length (headerModules header),
                  statsNamingBytes = sum [BS.length (bundleModuleResolve modu) | modu <- headerModules header],
                  statsTypeBytes = BS.length section,
                  statsFacts = facts
                }
          }
  where
    moduleExports modu = do
      artifact <- either (\message -> Left ("invalid resolve artifact of " <> T.unpack (bundleModuleName modu) <> ": " <> message)) Right (decodeResolveArtifact (bundleModuleResolve modu))
      pure (ModuleKey (bundleModulePackage modu) (bundleModuleName modu), resolveArtifactExports artifact)

data Header = Header
  { headerPrim :: !PackageId,
    headerModules :: ![BundleModule],
    headerTypeBytes :: !Int
  }

getHeader :: Get.Get Header
getHeader = do
  expectArray 4
  magic <- getText
  unless (magic == bundleMagic) (fail ("not a bundle: " <> T.unpack magic))
  headerPrim <- getPackageId
  headerModules <- getList getModule
  headerTypeBytes <- getInt
  pure Header {headerPrim, headerModules, headerTypeBytes}
  where
    getModule = do
      expectArray 4
      name <- getText
      identity <- getPackageId
      moduleName <- getText
      -- Not copied: the bytes are a slice of the bundle, which stays
      -- loaded for the type section anyway.
      BundleModule (Package name identity) moduleName <$> getSlice

putPackageId :: PackageId -> Builder.Builder
putPackageId (PackageId identity) = cborText identity

getPackageId :: Get.Get PackageId
getPackageId = PackageId <$!> getText

-- | A CBOR byte string without a copy of the input.
getSlice :: Get.Get BS.ByteString
getSlice = do
  size <- getMajor 2
  Get.getByteString (fromIntegral size)

encodeList :: (value -> Builder.Builder) -> [value] -> Builder.Builder
encodeList encode values = cborArray (length values) <> foldMap encode values

getList :: Get.Get value -> Get.Get [value]
getList getValue = getArrayLength >>= (`replicateM` getValue)

expectArray :: Int -> Get.Get ()
expectArray expected = do
  actual <- getArrayLength
  unless (actual == expected) (fail "unexpected CBOR array length")
