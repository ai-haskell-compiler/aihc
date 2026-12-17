{-# LANGUAGE OverloadedStrings #-}

-- | The documentation artifact of a module: the documentation table of
-- "Aihc.Doc.Table" in a file. The resolve task of a unit writes the file
-- of each module of the unit. The repl command @:doc@ and the Template
-- Haskell function @getDoc@ read it.
module Aihc.Cli.DocArtifact
  ( docArtifactName,
    encodeModuleDocs,
    decodeModuleDocs,
    readModuleDocs,
    docArtifactDigest,
  )
where

import Aihc.Cbor (Cbor (..), cborArray, cborText, decodeCbor, encodeCbor, expectArray, getText, (<*!>))
import Aihc.Cli.ArtifactCache (hashChunks)
import Aihc.Doc.Table (DocNamespace (..), ModuleDocs (..))
import Control.Exception (IOException, try)
import Control.Monad ((<$!>))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

-- | The name of the artifact in the directory of its module.
docArtifactName :: FilePath
docArtifactName = "docs.cbor"

-- | The table as the artifact has it.
newtype Stored = Stored ModuleDocs

instance Cbor Stored where
  toCbor (Stored docs) =
    cborArray 5
      <> cborText "aihc-docs-1"
      <> toCbor (moduleDocsHeader docs)
      <> toCbor [((namespaceTag namespace, name), text) | ((namespace, name), text) <- Map.toAscList (moduleDocsDecls docs)]
      <> toCbor [(((namespaceTag namespace, name), position), text) | ((namespace, name, position), text) <- Map.toAscList (moduleDocsArgs docs)]
      <> toCbor (moduleDocsInstances docs)
  fromCbor = do
    expectArray 5
    "aihc-docs-1" <- getText
    header <- fromCbor
    decls <- fromCbor
    args <- fromCbor
    Stored
      <$!> ( ModuleDocs header
               <$!> (Map.fromList <$!> mapM (\((tag, name), text) -> (\namespace -> ((namespace, name), text)) <$!> namespaceOf tag) decls)
               <*!> (Map.fromList <$!> mapM (\(((tag, name), position), text) -> (\namespace -> ((namespace, name, position), text)) <$!> namespaceOf tag) args)
               <*!> fromCbor
           )

namespaceTag :: DocNamespace -> Int
namespaceTag namespace =
  case namespace of
    DocTerm -> 0
    DocType -> 1

namespaceOf :: (MonadFail m) => Int -> m DocNamespace
namespaceOf tag =
  case tag of
    0 -> pure DocTerm
    1 -> pure DocType
    _ -> fail "unsupported documentation namespace"

encodeModuleDocs :: ModuleDocs -> BL.ByteString
encodeModuleDocs = encodeCbor . Stored

decodeModuleDocs :: BL.ByteString -> Either String ModuleDocs
decodeModuleDocs bytes = (\(Stored docs) -> docs) <$> decodeCbor bytes

-- | Read the artifact at the path. A file that is not there, or that this
-- compiler cannot read, gives no table.
readModuleDocs :: FilePath -> IO (Maybe ModuleDocs)
readModuleDocs path = do
  bytes <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  pure (either (const Nothing) (either (const Nothing) Just . decodeModuleDocs . BL.fromStrict) bytes)

-- | A digest of the artifact at the path, for a stamp. A file that is not
-- there gives the digest of no bytes.
docArtifactDigest :: FilePath -> IO Text
docArtifactDigest path = do
  bytes <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  pure (T.pack (hashChunks [either (const BS.empty) id bytes]))
