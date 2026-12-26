{-# LANGUAGE OverloadedStrings #-}

-- | The file that the store keeps of one module after name resolution.
--
-- The file has these parts:
--
-- 1. The magic bytes, with the version of the format.
-- 2. The size of the module name, with 32 bits, and the module name.
-- 3. A section with the exports. See "Aihc.Cli.InterfaceBytes" for its
--    layout. It has one table with one entry: the facts of each kind, in
--    the order of 'ExportTables'.
--
-- The entities of a module have the same package name and the same module
-- name. The section has each distinct text one time, and the decoded facts
-- share it.
module Aihc.Cli.ResolveArtifact
  ( ResolveArtifact (..),
    decodeResolveArtifact,
    encodeResolveArtifact,
    encodeResolveArtifactParts,
  )
where

import Aihc.Cli.InterfaceBytes
import Aihc.Cli.TypeArtifact (sizeAt, sizeBytes)
import Aihc.Parser.Syntax (FixityAssoc (..))
import Aihc.Resolve (Entity (..), ExportTables (..), Exports, GlobalName (..), LocalId (..), OperatorFixity (..), PackageId (..), ResolutionNamespace (..), exportsFromTables, exportsTables)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding qualified as TE

-- | What the store keeps of one module after name resolution: what the
-- module exports, as the modules that import it see it.
data ResolveArtifact = ResolveArtifact
  { resolveArtifactModuleName :: !Text,
    resolveArtifactExports :: !Exports
  }
  deriving (Eq)

-- | The first bytes of each file. The last character is the version of the
-- format. Change it when the layout changes.
artifactMagic :: BS.ByteString
artifactMagic = "aihcres1"

encodeResolveArtifact :: ResolveArtifact -> BL.ByteString
encodeResolveArtifact = fst . encodeResolveArtifactParts

-- | The artifact bytes together with the bytes of the exports inside them,
-- so that the writer can take the exports digest from bytes it encodes
-- anyway.
encodeResolveArtifactParts :: ResolveArtifact -> (BL.ByteString, BL.ByteString)
encodeResolveArtifactParts artifact =
  ( BL.fromChunks [artifactMagic, sizeBytes (BS.length name), name, exportsBytes],
    BL.fromStrict exportsBytes
  )
  where
    name = TE.encodeUtf8 (resolveArtifactModuleName artifact)
    exportsBytes = encodeSection [[putExports (resolveArtifactExports artifact)]]

-- | Decode an artifact with all its facts. The function finds a file of a
-- different format and an incomplete file.
decodeResolveArtifact :: BS.ByteString -> Either String ResolveArtifact
decodeResolveArtifact bytes
  | BS.take magicSize bytes /= artifactMagic = Left "the file does not have the format of this compiler"
  | BS.length bytes < sectionStart + directorySize || sectionEnd section /= BS.length bytes = Left "the file is not complete"
  | otherwise =
      case TE.decodeUtf8' (BS.take nameSize (BS.drop nameStart bytes)) of
        Left _ -> Left "the module name is not valid"
        Right name ->
          let !exports = readEntry section 0 (getExports (sectionTexts section)) 0
           in Right ResolveArtifact {resolveArtifactModuleName = name, resolveArtifactExports = exports}
  where
    magicSize = BS.length artifactMagic
    nameStart = magicSize + 4
    nameSize = sizeAt bytes magicSize
    sectionStart = nameStart + nameSize
    section = openSection 1 (sectionBytes bytes) sectionStart
    -- The number of entries, the number of texts, and the offsets of the
    -- entry and of the end.
    directorySize = 16

putExports :: Exports -> Put
putExports exports =
  putTable putEntity (tableTerms tables)
    <> putTable putEntity (tableTypes tables)
    <> putTable putTexts (tableConstructors tables)
    <> putTable putTexts (tableRecordFields tables)
    <> putTable putTexts (tableMethods tables)
    <> putTable putTexts (tableAssociatedTypes tables)
    <> putTable putFixity (tableFixities tables)
    <> putTable putFixity (tableTypeFixities tables)
    <> putList (\(method, resolvedClass) -> putEntity method <> putEntity resolvedClass) (Map.toAscList (tableMethodClasses tables))
  where
    tables = exportsTables exports
    putTexts = putList putText
    putTable :: (value -> Put) -> Map Text value -> Put
    putTable put table = putList (\(name, value) -> putText name <> put value) (Map.toAscList table)

-- | The reader of 'putExports'. The function gives the text of a number.
-- The writer puts the entries in the order of the keys.
getExports :: (Int -> Text) -> Reader Exports
getExports textOf = do
  terms <- getTable (getEntity name)
  types <- getTable (getEntity name)
  constructors <- getTable names
  recordFields <- getTable names
  methods <- getTable names
  associatedTypes <- getTable names
  fixities <- getTable getFixity
  typeFixities <- getTable getFixity
  methodClasses <- Map.fromDistinctAscList <$> getList (pair (getEntity name) (getEntity name))
  pure $
    exportsFromTables
      ExportTables
        { tableTerms = terms,
          tableTypes = types,
          tableConstructors = constructors,
          tableRecordFields = recordFields,
          tableMethods = methods,
          tableAssociatedTypes = associatedTypes,
          tableFixities = fixities,
          tableTypeFixities = typeFixities,
          tableMethodClasses = methodClasses
        }
  where
    name = textOf <$> getWord
    names = getList name
    getTable :: Reader value -> Reader (Map Text value)
    getTable value = Map.fromDistinctAscList <$> getList (pair name value)
    pair :: Reader left -> Reader right -> Reader (left, right)
    pair getLeft getRight = do
      !left <- getLeft
      !right <- getRight
      pure (left, right)

-- | A global entity has the tag of its namespace.
putEntity :: Entity -> Put
putEntity entity =
  case entity of
    EntityGlobal (GlobalName name (PackageId package) home namespace) ->
      putWord (namespaceTag namespace) <> putText name <> putText package <> putText home
    EntityLocal (LocalId unique) -> putWord 3 <> putInt unique
    EntitySyntax -> putWord 4
  where
    namespaceTag namespace =
      case namespace of
        ResolutionNamespaceTerm -> 0
        ResolutionNamespaceType -> 1
        ResolutionNamespaceModule -> 2

getEntity :: Reader Text -> Reader Entity
getEntity getName = do
  tag <- getWord
  case tag of
    0 -> global ResolutionNamespaceTerm
    1 -> global ResolutionNamespaceType
    2 -> global ResolutionNamespaceModule
    3 -> EntityLocal . LocalId <$> getInt
    4 -> pure EntitySyntax
    _ -> corrupt "an entity has an unknown tag"
  where
    global namespace = do
      name <- getName
      package <- getName
      home <- getName
      pure $! EntityGlobal (GlobalName name (PackageId package) home namespace)

putFixity :: OperatorFixity -> Put
putFixity (OperatorFixity association precedence) =
  putWord (associationTag association) <> putInt precedence
  where
    associationTag tag =
      case tag of
        Infix -> 0
        InfixL -> 1
        InfixR -> 2

getFixity :: Reader OperatorFixity
getFixity = do
  tag <- getWord
  association <- case tag of
    0 -> pure Infix
    1 -> pure InfixL
    2 -> pure InfixR
    _ -> corrupt "a fixity has an unknown tag"
  OperatorFixity association <$> getInt
