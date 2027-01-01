{-# LANGUAGE OverloadedStrings #-}

-- | The selection of the names that an import declaration brings into
-- scope.
module Aihc.Resolve.Scope.Import
  ( moduleImportsImplicitPrelude,
    isQualifiedImport,
    importQualifier,
    filterImportSpec,
    importItemTypeName,
  )
where

import Aihc.Parser.Syntax
  ( Extension (..),
    IEBundledMember (..),
    ImportDecl (..),
    ImportItem (..),
    ImportSpec (..),
    Module (..),
    UnqualifiedName,
  )
import Aihc.Resolve.Scope.Member (allTermMembers, allTypeMembers, associatedTypeMembers, isTermNamespace, methodClasses, typeDataConstructorTypes)
import Aihc.Resolve.Scope.Names (Scope (..), fieldOnlyName, fieldSelectorName, hasNameWithStart)
import Aihc.Resolve.Types
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)

-- | Whether the module gets the implicit Prelude import.
--
-- NoImplicitPrelude removes the implicit import.
-- RebindableSyntax implies NoImplicitPrelude.
-- An explicit Prelude import replaces the implicit import.
moduleImportsImplicitPrelude :: [Extension] -> Module -> Bool
moduleImportsImplicitPrelude extensions modu =
  ImplicitPrelude `elem` extensions && not explicitPreludeImport
  where
    explicitPreludeImport = any ((== "Prelude") . importDeclModule) (moduleImports modu)

-- | Whether an import gives its names only with a qualifier.
isQualifiedImport :: ImportDecl -> Bool
isQualifiedImport importDecl = importDeclQualified importDecl || importDeclQualifiedPost importDecl

-- | The qualifier of the names of an import.
importQualifier :: ImportDecl -> Text
importQualifier importDecl = fromMaybe (importDeclModule importDecl) (importDeclAs importDecl)

filterImportSpec :: Maybe ImportSpec -> Scope -> Scope
filterImportSpec maybeSpec exported =
  case maybeSpec of
    Nothing -> scope
    Just ImportSpec {importSpecHiding = False, importSpecItems} ->
      let allowedTypes = Set.fromList (allowedTypeNames scope importSpecItems)
          allowedTerms = Set.fromList (allowedTermNames scope importSpecItems)
          allowedConstructors = Map.restrictKeys (scopeConstructors scope) allowedTypes
          -- Each import item names the fields of its own type. Two items
          -- can name types that have fields with the same label:
          -- @import Data.Bytes.Types (Bytes (Bytes, array), BytesN (BytesN))@
          -- in byteslice. The label @array@ then names the field of
          -- @Bytes@ only, because only that item names it.
          itemFields =
            [ (label, constructors)
            | item <- importSpecItems,
              Just itemName <- [importItemTypeName item],
              let itemTerms = Set.fromList (allowedTermNamesForItem scope item)
                  constructors = Map.findWithDefault [] (unqualifiedNameOccurrence itemName) allowedConstructors,
              label <- List.nub (concatMap (\constructor -> Map.findWithDefault [] constructor (scopeRecordFields scope)) constructors),
              label `Set.member` itemTerms
            ]
          -- An item such as @T(f)@ imports the field @f@ but not the
          -- constructor of @T@. The field stays a field of the constructor,
          -- so that a separate export item @f@ keeps it a member of @T@.
          importedLabels =
            Map.fromListWith
              Set.union
              [(constructor, Set.singleton label) | (label, constructors) <- itemFields, constructor <- constructors]
          importedFields =
            Map.filter
              (not . null)
              ( Map.intersectionWith
                  (\fields labels -> filter (`Set.member` labels) fields)
                  (scopeRecordFields scope)
                  importedLabels
              )
          -- A duplicate field label of the exporting module names only one
          -- of its selectors. A field of an imported type names the
          -- selector of that type, as an export item does.
          fieldSelectors =
            [ (label, selector, entity)
            | hasNameWithStart fieldSelectorName (scopeTerms scope),
              (label, constructors) <- itemFields,
              constructor <- constructors,
              let selector = fieldSelectorName label constructor,
              Just entity <- [Map.lookup selector (scopeTerms scope)]
            ]
          ownedSelectors = Map.fromListWith (\_ first -> first) [(label, entity) | (label, _, entity) <- fieldSelectors]
          selectorNames = Map.fromList ([(selector, entity) | (_, selector, entity) <- fieldSelectors] <> fieldOnlyEntries)
          -- A field without a selector function keeps its own name, and
          -- its label stays out of the term namespace.
          fieldOnlyEntries =
            [ (selector, entity)
            | hasNameWithStart fieldOnlyName (scopeTerms scope),
              (label, constructors) <- itemFields,
              constructor <- constructors,
              let selector = fieldOnlyName label constructor,
              Just entity <- [Map.lookup selector (scopeTerms scope)]
            ]
       in Scope
            { scopeTerms = Map.unions [ownedSelectors, selectorNames, Map.restrictKeys (scopeTerms scope) allowedTerms],
              scopeTypes = Map.restrictKeys (scopeTypes scope) allowedTypes `Map.union` typeDataConstructorTypes allowedTerms scope,
              scopeConstructors = allowedConstructors,
              scopeRecordFields = Map.restrictKeys (scopeRecordFields scope) allowedTerms `Map.union` importedFields,
              scopeMethods = Map.restrictKeys (scopeMethods scope) allowedTypes,
              -- As with the methods, the associated types of a class
              -- stay complete. An instance of the class can define an
              -- associated type that the import list does not name, as
              -- in GHC.
              scopeAssociatedTypes = Map.restrictKeys (scopeAssociatedTypes scope) allowedTypes,
              scopeFixities = Map.restrictKeys (scopeFixities scope) allowedTerms,
              scopeTypeFixities = Map.restrictKeys (scopeTypeFixities scope) allowedTypes,
              scopeQualifiedModules = scopeQualifiedModules scope,
              -- The exported scope of a module has no conflicts.
              scopeTermConflicts = Map.empty,
              scopeTypeConflicts = Map.empty,
              scopeMethodClasses = scopeMethodClasses scope
            }
    Just ImportSpec {importSpecHiding = True, importSpecItems} ->
      let hiddenTypes = Set.fromList (allowedTypeNames scope importSpecItems)
          -- A bare item @hiding (C)@ also hides a data constructor @C@.
          -- An item with a list, such as @hiding (T())@, hides only the
          -- type @T@ and not a constructor with the same name.
          hiddenTerms =
            Set.fromList (allowedTermNames scope importSpecItems <> concatMap bareHiddenConstructor importSpecItems)
          terms = Map.withoutKeys (scopeTerms scope) hiddenTerms
       in scope
            { scopeTerms = terms,
              scopeTypes = Map.withoutKeys (scopeTypes scope) hiddenTypes,
              scopeConstructors = Map.withoutKeys (scopeConstructors scope) hiddenTypes,
              scopeRecordFields = Map.withoutKeys (scopeRecordFields scope) hiddenTerms,
              scopeMethods = Map.withoutKeys (scopeMethods scope) hiddenTypes,
              scopeAssociatedTypes = Map.withoutKeys (scopeAssociatedTypes scope) hiddenTypes,
              scopeFixities = Map.withoutKeys (scopeFixities scope) hiddenTerms,
              scopeTypeFixities = Map.withoutKeys (scopeTypeFixities scope) hiddenTypes
            }
  where
    -- Keep the class of each method before the import list removes the
    -- class, so that an import of a method without its class keeps the
    -- method. For example, carray imports unsafeRead from Data.Array.Base
    -- and the class MArray from Data.Array.MArray.
    scope = exported {scopeMethodClasses = methodClasses exported}
    bareHiddenConstructor item =
      case item of
        ImportSourceSpan _ sub -> bareHiddenConstructor sub
        ImportItemAbs Nothing itemName -> [unqualifiedNameOccurrence itemName]
        _ -> []

-- | The type names that an import list admits. A bundled member of a class
-- item that is an associated type family of the class is a type name.
allowedTypeNames :: Scope -> [ImportItem] -> [Text]
allowedTypeNames scope = concatMap allowedTypeNamesForItem
  where
    allowedTypeNamesForItem item =
      case importItemTypeName item of
        Nothing -> []
        Just itemName ->
          let parentName = unqualifiedNameOccurrence itemName
              associated = associatedTypeMembers parentName scope
           in parentName : filter (`elem` associated) (bundledImportMembers scope item)

allowedTermNames :: Scope -> [ImportItem] -> [Text]
allowedTermNames scope = concatMap (allowedTermNamesForItem scope)

allowedTermNamesForItem :: Scope -> ImportItem -> [Text]
allowedTermNamesForItem scope item =
  case item of
    ImportSourceSpan _ sub -> allowedTermNamesForItem scope sub
    ImportItemVar _ itemName -> [unqualifiedNameOccurrence itemName]
    ImportItemAbs (Just namespace) itemName
      | isTermNamespace namespace -> [unqualifiedNameOccurrence itemName]
    ImportItemAbs {} -> []
    _ ->
      case importItemTypeName item of
        Nothing -> []
        Just itemName ->
          let parentName = unqualifiedNameOccurrence itemName
              associated = associatedTypeMembers parentName scope
              -- A class can have a method and an associated type with the
              -- same name. The form @C(..)@ names them both. GHC does not
              -- accept a member list that names one of them.
              isTerm member = member `notElem` associated || (namesAllMembers item && member `elem` allTermMembers parentName scope)
           in filter isTerm (bundledImportMembers scope item)
  where
    namesAllMembers listed =
      case listed of
        ImportItemAll {} -> True
        ImportItemAllWith {} -> True
        _ -> False

-- | The bundled members that an import item names, with @(..)@ expanded
-- to every member of the parent. A parent without members stands for
-- itself.
bundledImportMembers :: Scope -> ImportItem -> [Text]
bundledImportMembers scope item =
  case item of
    ImportSourceSpan _ sub -> bundledImportMembers scope sub
    ImportItemAll _ itemName -> allBundledMembers itemName
    ImportItemWith _ _ members -> map bundledMemberName members
    ImportItemAllWith _ itemName _ members -> map bundledMemberName members <> allBundledMembers itemName
    _ -> []
  where
    bundledMemberName = nameOccurrence . ieBundledMemberName
    allBundledMembers itemName =
      let parentName = unqualifiedNameOccurrence itemName
          members = allTypeMembers parentName scope
       in if null members then [parentName] else members

importItemTypeName :: ImportItem -> Maybe UnqualifiedName
importItemTypeName item =
  case item of
    ImportSourceSpan _ sub -> importItemTypeName sub
    ImportItemVar {} -> Nothing
    ImportItemAbs (Just namespace) _
      | isTermNamespace namespace -> Nothing
    ImportItemAbs _ itemName -> Just itemName
    ImportItemAll _ itemName -> Just itemName
    ImportItemWith _ itemName _ -> Just itemName
    ImportItemAllWith _ itemName _ _ -> Just itemName
