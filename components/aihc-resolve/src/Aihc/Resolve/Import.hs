{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The check of module imports and of the exports of boot files.
module Aihc.Resolve.Import
  ( resolveModuleImports,
    bootExportErrors,
  )
where

import Aihc.Parser.Syntax
import Aihc.Resolve.Scope
import Aihc.Resolve.Span
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Syntax.FromParser
import Aihc.Resolve.Types
import Control.Applicative ((<|>))
import Data.List (find)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | Resolve the imports of a module, and give what they failed to name.
--
-- Import resolution runs before the module's own scope exists, so it is
-- outside 'ResolveM' and hands its errors back rather than recording them.
resolveModuleImports :: Package -> ModuleExports -> [ImportDecl] -> ([R.ImportDecl], [ResolveError])
resolveModuleImports package exports imports =
  (map fst resolved, concatMap snd resolved)
  where
    resolved = map resolveModuleImport imports

    resolveModuleImport importDecl =
      case importMatches package exports importDecl of
        [ImportMatch {importMatchScope = Just originScope}] -> annotateMissingImportItems originScope importDecl
        [ImportMatch {importMatchScope = Nothing}] -> missingModule "has no boot file for a SOURCE import" importDecl
        [] -> missingModule "not found" importDecl
        _ -> missingModule "ambiguous" importDecl

    missingModule message importDecl =
      let resolveError = missingModuleImport message importDecl
       in ((fromParserImportDecl importDecl) {R.importDeclError = Just resolveError}, [resolveError])

-- | The names that a boot file exports and that its real module does not
-- export with the same entity. A boot file only repeats what its real
-- module has. The unit of the real module makes this check, because the
-- units of the importers can come before it. The first scope is the scope
-- of the real module and the second scope is the boot scope. The errors
-- are at the name of the real module.
bootExportErrors :: Module -> Scope -> Scope -> [ResolveError]
bootExportErrors modu moduleScope' bootScope =
  missing ResolutionNamespaceTerm scopeTerms <> missing ResolutionNamespaceType scopeTypes
  where
    span' = spanStartNameSpan (knownSourceSpan (moduleSourceSpan modu)) (moduleKey modu)
    missing namespace select =
      [ resolveErrorAt
          span'
          (IdentifierNamed name)
          namespace
          (T.unpack name <> " is exported by the boot file of " <> T.unpack (moduleKey modu) <> ", but not by the module")
      | (name, entity) <- Map.toAscList (select bootScope),
        Map.lookup name (select moduleScope') /= Just entity
      ]

missingModuleImport :: String -> ImportDecl -> ResolveError
missingModuleImport message importDecl =
  resolveErrorAt
    (importModuleNameSpan importDecl)
    (IdentifierNamed (importDeclModule importDecl))
    ResolutionNamespaceModule
    message

annotateMissingImportItems :: Scope -> ImportDecl -> (R.ImportDecl, [ResolveError])
annotateMissingImportItems originScope importDecl =
  case importDeclSpec importDecl of
    Just importSpec@ImportSpec {importSpecHiding = False, importSpecItems} ->
      let annotated = map annotateItem importSpecItems
       in ( resolved {R.importDeclSpec = Just (R.ImportSpec (importSpecSourceSpan importSpec) False (map fst annotated))},
            mapMaybe snd annotated
          )
    _ -> (resolved, [])
  where
    resolved = fromParserImportDecl importDecl
    annotateItem item =
      case missingImportItemAnnotation originScope item of
        Nothing -> (fromParserImportItem item, Nothing)
        Just annotation -> (annotateImportItemError annotation item, Just annotation)

annotateImportItemError :: ResolveError -> ImportItem -> R.ImportItem
annotateImportItemError resolveError item =
  -- Keep the diagnostic span as the carrier span for annotated-source overlays.
  R.ImportItemError resolveError (maybe id R.ImportSourceSpan (resolveErrorSpan resolveError) (fromParserImportItem item))

missingImportItemAnnotation :: Scope -> ImportItem -> Maybe ResolveError
missingImportItemAnnotation originScope item =
  go item
  where
    go current =
      case current of
        ImportSourceSpan _ sub -> go sub
        ImportItemVar _ itemName ->
          missingImportedName item ResolutionNamespaceTerm itemName (scopeTerms originScope)
        ImportItemAbs (Just namespace) itemName
          | isTermNamespace namespace ->
              missingImportedName item ResolutionNamespaceTerm itemName (scopeTerms originScope)
        ImportItemAbs _ itemName ->
          missingImportedName item ResolutionNamespaceType itemName (scopeTypes originScope)
        ImportItemAll _ itemName ->
          missingImportedName item ResolutionNamespaceType itemName (scopeTypes originScope)
        ImportItemWith _ itemName members ->
          missingImportedName item ResolutionNamespaceType itemName (scopeTypes originScope)
            <|> missingImportMemberAnnotation originScope item members
        ImportItemAllWith _ itemName _ members ->
          missingImportedName item ResolutionNamespaceType itemName (scopeTypes originScope)
            <|> missingImportMemberAnnotation originScope item members

missingImportMemberAnnotation :: Scope -> ImportItem -> [IEBundledMember] -> Maybe ResolveError
missingImportMemberAnnotation originScope item members =
  missingMemberAnnotation <$> find missingMember members
  where
    missingMember member = nameOccurrence (ieBundledMemberName member) `notElem` exportedMembers
    exportedMembers =
      case importItemTypeName item of
        Nothing -> []
        Just itemName -> allTypeMembers (unqualifiedNameOccurrence itemName) originScope
    missingMemberAnnotation member =
      let memberName = nameOccurrence (ieBundledMemberName member)
       in resolveErrorAt
            (importMemberNameSpan (peelImportItemSpan item) memberName)
            (IdentifierNamed memberName)
            ResolutionNamespaceTerm
            "not exported"

missingImportedName :: ImportItem -> ResolutionNamespace -> UnqualifiedName -> Map.Map Text Entity -> Maybe ResolveError
missingImportedName item namespace itemName candidates
  | Map.member rendered candidates = Nothing
  | otherwise =
      Just
        ( resolveErrorAt
            (spanStartNameSpan (peelImportItemSpan item) rendered)
            (IdentifierNamed rendered)
            namespace
            "not exported"
        )
  where
    rendered = unqualifiedNameOccurrence itemName
