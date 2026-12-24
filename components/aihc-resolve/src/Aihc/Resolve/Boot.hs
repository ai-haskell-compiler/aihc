{-# LANGUAGE OverloadedStrings #-}

-- | The @-Wrequired-boot-file@ warnings.
--
-- A SOURCE import sees the @.hs-boot@ file of a module and not the module.
-- A compiler can ignore a boot file if each SOURCE import can see the full
-- module without a change to the program. Two differences between a boot
-- file and its module make the boot file necessary:
--
-- * The boot file gives an operator a different fixity. Then the operator
--   applications of an importer can get a different structure. The unit of
--   the real module finds this difference: 'bootFixityWarnings'.
-- * The module exports a name that the boot file does not have, and an
--   importer uses this name for a different entity. Then the use is
--   ambiguous. The unit of the importer can come before the unit of the
--   real module. Thus, it keeps the names that the importer uses:
--   'sourceImports'. The caller compares them with the exports of the real
--   module when it has these exports: 'sourceImportConflicts'.
--
-- A boot file usually exports fewer names than its module. This difference
-- alone gives no warning.
module Aihc.Resolve.Boot
  ( SourceImport (..),
    SourceImportNames (..),
    SourceImportUse (..),
    requiredBootFileFlag,
    sourceImports,
    sourceImportConflicts,
    bootFixityWarnings,
  )
where

import Aihc.Parser.Syntax
  ( Decl,
    ExportSpec (..),
    FixityAssoc (..),
    ImportDecl (..),
    ImportItem (..),
    ImportSpec (..),
    Module (..),
    Name,
    SourceSpan,
    nameQualifier,
    sourceSpanStartOffset,
  )
import Aihc.Resolve.Scope
import Aihc.Resolve.Span (peelExportSpecSpan, spanStartNameSpan)
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Syntax.FromParser (fromParserDecl)
import Aihc.Resolve.Syntax.Traverse (Walk (..), Walkable (..), collected, idWalk, runCollect)
import Aihc.Resolve.Types
import Control.Applicative ((<|>))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | The name of the warning flag, without @-W@. GHC does not have it.
requiredBootFileFlag :: Text
requiredBootFileFlag = "required-boot-file"

-- | An import with a SOURCE pragma, and the names of the importer that the
-- real module could make ambiguous. The parameter is the type of a
-- position in the source.
data SourceImport at = SourceImport
  { -- | The name of the real module. As in GHC, it is in the package of
    -- the importer.
    sourceImportModule :: !Text,
    sourceImportNames :: !SourceImportNames,
    -- | The first use of each name in each namespace.
    sourceImportUses :: ![SourceImportUse at]
  }
  deriving (Eq, Show)

-- | The names that the import list admits when the import sees the real
-- module. A boot file can declare a type without its members. Thus, only
-- the real module gives the names that an item @T(..)@ selects.
data SourceImportNames
  = -- | Each name except the members of these types and classes.
    SourceImportExceptMembers ![Text]
  | -- | Only the members of these types and classes. The boot file has each
    -- other name of the import list.
    SourceImportOnlyMembers ![Text]
  deriving (Eq, Show)

-- | A use of a top-level name.
data SourceImportUse at = SourceImportUse
  { sourceImportUseName :: !Text,
    -- | Whether the name is a type name or a term name.
    sourceImportUseIsType :: !Bool,
    -- | The entity that the name has with the boot file.
    sourceImportUseEntity :: !GlobalName,
    sourceImportUseAt :: !at
  }
  deriving (Eq, Show)

-- | The SOURCE imports of a module that can cause a conflict. The arguments
-- are the module before the resolution, its resolved export list, and its
-- resolved declarations. The first argument tells whether the module has
-- @DuplicateRecordFields@: the label of a record update can then be
-- ambiguous.
sourceImports :: Bool -> Module -> Maybe [ResolvedExport] -> [R.Decl] -> [SourceImport (Maybe SourceSpan)]
sourceImports duplicateFields modu exportList decls =
  [ SourceImport (importDeclModule importDecl) names uses
  | importDecl <- filter isSourceImport (moduleImports modu),
    Just names <- [importedNames importDecl],
    let uses = admittedUses importDecl (firstUses (filter (reaches importDecl . usedQualifier) allUses)),
    not (null uses)
  ]
  where
    allUses = moduleUses duplicateFields (moduleDecls modu) decls <> concatMap exportUses (fromMaybe [] exportList)
    reaches importDecl qualifier =
      case qualifier of
        Nothing -> not (importDeclQualified importDecl || importDeclQualifiedPost importDecl)
        Just text -> text == fromMaybe (importDeclModule importDecl) (importDeclAs importDecl)

-- | A use of a name with its qualifier.
data Use = Use
  { usedQualifier :: !(Maybe Text),
    usedName :: !(SourceImportUse (Maybe SourceSpan))
  }

firstUses :: [Use] -> [SourceImportUse (Maybe SourceSpan)]
firstUses = go Set.empty . map usedName
  where
    go _ [] = []
    go seen (use : rest)
      | key `Set.member` seen = go seen rest
      | otherwise = use : go (Set.insert key seen) rest
      where
        key = (sourceImportUseIsType use, sourceImportUseName use)

-- | The names that an import can get from the real module and not from the
-- boot file. The result is 'Nothing' if the import can get no such name.
importedNames :: ImportDecl -> Maybe SourceImportNames
importedNames importDecl =
  case importDeclSpec importDecl of
    Nothing -> Just (SourceImportExceptMembers [])
    Just ImportSpec {importSpecHiding = True, importSpecItems = items} -> Just (SourceImportExceptMembers (openItems items))
    Just ImportSpec {importSpecItems = items}
      | null (openItems items) -> Nothing
      | otherwise -> Just (SourceImportOnlyMembers (openItems items))
  where
    openItems = mapMaybe openItem
    openItem item =
      case item of
        ImportSourceSpan _ inner -> openItem inner
        ImportItemAll _ name -> Just (unqualifiedNameOccurrence name)
        ImportItemAllWith _ name _ _ -> Just (unqualifiedNameOccurrence name)
        _ -> Nothing

-- | Remove the uses that a @hiding@ list names. The list hides these names
-- also when the import sees the real module.
admittedUses :: ImportDecl -> [SourceImportUse at] -> [SourceImportUse at]
admittedUses importDecl uses =
  case importDeclSpec importDecl of
    Just spec@ImportSpec {importSpecHiding = True} ->
      let shown = filterImportSpec (Just spec) usedScope
       in filter (\use -> Map.member (sourceImportUseName use) (useNamespace use shown)) uses
    _ -> uses
  where
    usedScope =
      emptyScope
        { scopeTerms = Map.fromList (entries (not . sourceImportUseIsType)),
          scopeTypes = Map.fromList (entries sourceImportUseIsType)
        }
    entries select = [(sourceImportUseName use, EntityGlobal (sourceImportUseEntity use)) | use <- uses, select use]

useNamespace :: SourceImportUse at -> Scope -> Map.Map Text Entity
useNamespace use
  | sourceImportUseIsType use = scopeTypes
  | otherwise = scopeTerms

-- | The uses of top-level names in the declarations of a module, in source
-- order. A binder is not a use: the resolver does not search the imports
-- for it. The same is true for a field label of a construction or of a
-- pattern, because the constructor selects the field.
--
-- The resolver adds names that are not in the source, such as
-- @fromInteger@ for a literal. It does not search the imports for them,
-- and they have the span of the syntax. Thus, a name is a use only if the
-- declarations before the resolution also have it.
moduleUses :: Bool -> [Decl] -> [R.Decl] -> [Use]
moduleUses duplicateFields written decls = runCollect (walk useWalk) decls
  where
    writtenNames = Set.fromList (runCollect (walk idWalk {walkName = \_ name -> name <$ collected [nameKey name]}) (map fromParserDecl written))
    nameKey name = (sourceSpanStartOffset (R.nameSourceSpan name), R.nameText name)
    useWalk =
      idWalk
        { walkName = \_ name -> name <$ collected (nameUse name),
          walkExpr = \children expr ->
            case expr of
              R.ERecordCon name fields _ -> expr <$ (walk useWalk name *> walk useWalk (map R.recordFieldValue fields))
              R.ERecordUpd record fields
                | duplicateFields -> expr <$ (walk useWalk record *> walk useWalk (map R.recordFieldValue fields))
              _ -> children expr,
          walkPattern = \children pat ->
            case pat of
              R.PRecord name fields _ -> pat <$ (walk useWalk name *> walk useWalk (map R.recordFieldValue fields))
              _ -> children pat
        }
    nameUse name =
      [ Use (R.nameQualifier name) (SourceImportUse (R.nameText name) (resolutionNamespace resolved == ResolutionNamespaceType) global (Just sourceSpan))
      | Just sourceSpan <- [knownSourceSpan (R.nameSourceSpan name)],
        nameKey name `Set.member` writtenNames,
        Just (ResolutionOk resolved) <- [R.nameResolution name],
        EntityGlobal global <- [resolutionTarget resolved]
      ]

-- | The use of a name in an item of the export list.
exportUses :: ResolvedExport -> [Use]
exportUses resolvedExport =
  case item (resolvedExportSpec resolvedExport) of
    Just (isType, name)
      | Just (EntityGlobal global) <- Map.lookup (nameOccurrence name) (exported isType (resolvedExportScope resolvedExport)) ->
          [Use (nameQualifier name) (SourceImportUse (nameOccurrence name) isType global (peelExportSpecSpan (resolvedExportSpec resolvedExport)))]
    _ -> []
  where
    exported isType = if isType then exportedTypes else exportedTerms
    item :: ExportSpec -> Maybe (Bool, Name)
    item spec =
      case spec of
        ExportSourceSpan _ inner -> item inner
        ExportModule {} -> Nothing
        ExportVar _ _ name -> Just (False, name)
        ExportAbs _ namespace name -> Just (not (any isTermNamespace namespace), name)
        ExportAll _ _ name -> Just (True, name)
        ExportWith _ _ name _ -> Just (True, name)
        ExportWithAll _ _ name _ _ -> Just (True, name)

-- | The uses that are ambiguous when the import sees the real module, with
-- a message for each. The first argument is what the real module exports.
sourceImportConflicts :: Exports -> SourceImport at -> [(at, Text)]
sourceImportConflicts exports sourceImport =
  [ (sourceImportUseAt use, message use)
  | use <- sourceImportUses sourceImport,
    Just entity <- [Map.lookup (sourceImportUseName use) (names use)],
    entity /= EntityGlobal (sourceImportUseEntity use),
    admitted (sourceImportUseName use)
  ]
  where
    names use
      | sourceImportUseIsType use = exportedTypes exports
      | otherwise = exportedTerms exports
    admitted name =
      case sourceImportNames sourceImport of
        SourceImportExceptMembers parents -> name `notElem` members parents
        SourceImportOnlyMembers parents -> name `elem` members parents
    members = concatMap (`exportedMemberNames` exports)
    message use =
      T.concat
        [ "The boot file of module `",
          sourceImportModule sourceImport,
          "` is necessary. The module exports a different `",
          sourceImportUseName use,
          "`, which makes this use ambiguous without the boot file."
        ]

-- | The warnings for the operators that a boot file gives a different
-- fixity. An operator without a fixity declaration has the fixity
-- @infixl 9@. The first scope is the scope of the real module, the second
-- scope is the boot scope, and the last argument is the boot file.
bootFixityWarnings :: Scope -> Scope -> R.Module -> [ResolveWarning]
bootFixityWarnings moduleScope' bootScope boot =
  [ ResolveWarning requiredBootFileFlag (nameSpan name) (message name bootFixity moduleFixity)
  | (name, (bootFixity, moduleFixity)) <- Map.toAscList (Map.union (different scopeTerms scopeFixities) (different scopeTypes scopeTypeFixities))
  ]
  where
    different names fixities =
      Map.filter
        (uncurry (/=))
        (Map.mapWithKey (\name _ -> (fixityOf name (fixities bootScope), fixityOf name (fixities moduleScope'))) (names bootScope))
    fixityOf = Map.findWithDefault defaultOperatorFixity
    bootName = fromMaybe "Main" (R.moduleName boot)
    -- A boot file can export a name that it imports. Then the warning is at
    -- the start of the boot file.
    nameSpan name = listToMaybe (runCollect (walk (binderWalk name)) boot) <|> spanStartNameSpan (knownSourceSpan (R.moduleSourceSpan boot)) bootName
    binderWalk name =
      idWalk
        { walkUnqualifiedName = \_ binder ->
            binder <$ collected [sourceSpan | R.unqualifiedNameText binder == name, Just sourceSpan <- [knownSourceSpan (R.unqualifiedNameSourceSpan binder)]]
        }
    message name bootFixity moduleFixity =
      T.concat
        [ "The boot file of module `",
          bootName,
          "` is necessary. It gives `",
          name,
          "` the fixity `",
          fixityText bootFixity,
          "`, but the module gives the fixity `",
          fixityText moduleFixity,
          "`."
        ]
    fixityText (OperatorFixity assoc precedence) =
      T.unwords
        [ case assoc of
            Infix -> "infix"
            InfixL -> "infixl"
            InfixR -> "infixr",
          T.pack (show precedence)
        ]
