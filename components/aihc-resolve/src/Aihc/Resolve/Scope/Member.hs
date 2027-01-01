{-# LANGUAGE OverloadedStrings #-}

-- | The members of the types and the classes of a scope: constructors,
-- fields, methods, and associated types.
module Aihc.Resolve.Scope.Member
  ( selectTypeWithMembers,
    isTypeDataEntity,
    firstEntry,
    selectKeysAmong,
    allTypeMembersAmong,
    repeatsName,
    typeDataConstructorTypes,
    allTypeMembers,
    allTermMembers,
    hiddenTypeMembers,
    associatedTypeMembers,
    isAssociatedType,
    isTermNamespace,
    exportBundledMemberName,
    methodClasses,
    listedMethodClasses,
  )
where

import Aihc.Parser.Syntax (IEBundledMember (..), IEEntityNamespace (..))
import Aihc.Resolve.Scope.Names (Scope (..), emptyScope, fieldOnlyName, fieldSelectorName, mergeNames, nubNames, sameTypeConstructors)
import Aihc.Resolve.Types
import Control.Applicative ((<|>))
import Data.Char (isLower)
import Data.List qualified as List
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | The entry a map holds for one key, as a map of its own. An export or
-- import item names one entity, so this is a lookup rather than a walk over
-- the whole scope.
restrictToKey :: Text -> Map.Map Text value -> Map.Map Text value
restrictToKey name entries =
  case Map.lookup name entries of
    Nothing -> Map.empty
    Just value -> Map.singleton name value

-- | Select a type with its bundled members. A bundled member that is a
-- term but not a constructor, a record field, or a method of the type is a
-- pattern synonym. It becomes a constructor of the exported type.
--
-- The scopes are in the order of their priority. The result is the same as
-- for their union, but the function makes no union of full scopes.
--
-- The first argument tells if a scope can have a selector with a name of
-- its own. The members are the members that the item names. The last
-- argument tells if the item also has @..@, which names all the members.
selectTypeWithMembers :: Bool -> Text -> [Scope] -> [Text] -> Bool -> Scope
selectTypeWithMembers hasSelectorNames name scopes namedMembers withAll =
  emptyScope
    { scopeTerms =
        if hasSelectorNames
          then Map.unions [ownedSelectors, selectorNames, selectKeysAmong scopeTerms (termMembers `Set.difference` fieldOnlyLabels) scopes]
          else selectKeysAmong scopeTerms termMembers scopes,
      scopeTypes = selectKeysAmong scopeTypes (Set.insert name associatedSet) scopes `Map.union` dataConstructorTypes,
      scopeConstructors = bundledConstructors,
      scopeRecordFields = entriesOf fieldsOf constructorMembers `Map.union` exportedFields,
      scopeMethods = maybe Map.empty (Map.singleton name) (firstEntry scopeMethods name scopes),
      scopeAssociatedTypes =
        if null bundledAssociatedTypes then Map.empty else Map.singleton name bundledAssociatedTypes,
      scopeFixities = selectKeysAmong scopeFixities termMembers scopes,
      scopeTypeFixities = selectKeysAmong scopeTypeFixities (Set.insert name associatedSet) scopes
    }
  where
    members
      | withAll = namedMembers <> ownMembers
      | otherwise = namedMembers
    memberSet = Set.fromList members
    -- An associated type is a type name only. A term with the same name is
    -- a different entity: an imported operator, or a constructor of an
    -- associated data family. As in GHC, the item does not give that term,
    -- unless the term is also a member, such as a method of the class.
    termMembers
      | null bundledAssociatedTypes = memberSet
      | otherwise = memberSet `Set.difference` (associatedSet `Set.difference` Set.fromList ownTermMembers)
    uniqueMembers = nubNames members
    -- Most members are fields and methods. Such a name is not the name of a
    -- constructor or of a type.
    constructorMembers = Set.filter canNameConstructor termMembers
    associatedSet = Set.fromList bundledAssociatedTypes
    knownConstructors = constructorsAmong name scopes
    existingConstructors = fromMaybe [] knownConstructors
    -- The fields of the constructors of the type. The members and the
    -- exports both need them, thus the function finds them one time.
    knownFields = LazyMap.fromList [(constructor, recordFieldsAmong constructor scopes) | constructor <- existingConstructors]
    fieldsOf constructor = fromMaybe (recordFieldsAmong constructor scopes) (Map.lookup constructor knownFields)
    -- An item such as @T(f)@ exports the field @f@ but not the constructor
    -- of @T@. The field stays a field of the constructor, so that an
    -- import item @T(..)@ in a different module gives the field.
    exportedFields =
      Map.filter
        (not . null)
        (Map.map (filter (`Set.member` memberSet)) (entriesOf fieldsOf (Set.fromList (filter (`Set.notMember` memberSet) existingConstructors))))
    -- The type data constructors among the members. See
    -- 'typeDataConstructorTypes'.
    dataConstructorTypes =
      Map.filterWithKey
        (\member entity -> isTypeDataEntity entity && firstEntry scopeTerms member scopes == Just entity)
        (selectKeysAmong scopeTypes constructorMembers scopes)
    -- A duplicate field label names the selector of this type, not the
    -- selector of the other type that has the same label.
    fieldSelectors = selectorsNamed fieldSelectorName
    ownedSelectors = Map.fromListWith (\_ first -> first) [(member, entity) | (member, _, entity) <- fieldSelectors]
    selectorNames = Map.fromList ([(selector, entity) | (_, selector, entity) <- fieldSelectors] <> fieldOnlyEntries)
    -- A field without a selector function keeps its own name, and its label
    -- stays out of the term namespace.
    fieldOnlyFields = selectorsNamed fieldOnlyName
    fieldOnlyEntries = [(selector, entity) | (_, selector, entity) <- fieldOnlyFields]
    -- Search for the start of the name before a search for each constructor.
    selectorsNamed selectorName
      | not hasSelectorNames = []
      | otherwise =
          [ (member, selector, entity)
          | member <- uniqueMembers,
            hasName (selectorName member ""),
            constructor <- existingConstructors,
            let selector = selectorName member constructor,
            Just entity <- [firstEntry scopeTerms selector scopes]
          ]
    hasName start = any (maybe False ((start `T.isPrefixOf`) . fst) . Map.lookupGE start . scopeTerms) scopes
    -- The label of a field without a selector function is not a term of
    -- the type. A term with the same label in the scope is a different
    -- entity, for example an imported class method, and the item does not
    -- give it.
    fieldOnlyLabels = Set.fromList [member | (member, _, _) <- fieldOnlyFields]
    bundledAssociatedTypes =
      nubNames ([member | member <- ownAssociatedTypes, member `Set.member` memberSet] <> filter isAssociated members)
    -- See 'isAssociatedType'. A data family can have the name of the
    -- class, thus the constructors do not show that the type is no class.
    isAssociated member
      | canNameConstructor member,
        Just resolvedClass <- itemType,
        Just resolvedType <- firstEntry scopeTypes member scopes,
        -- The constructor of a type can have the name of the type.
        resolvedType /= resolvedClass =
          firstEntry scopeMethodClasses resolvedType scopes == Just resolvedClass
      | otherwise = False
    itemType = firstEntry scopeTypes name scopes
    -- The members that the type itself does not have. Almost all items have
    -- none. Only the other items need the fields and the methods of all the
    -- types in the scope.
    foreignMembers
      | null namedMembers = []
      | otherwise = [member | member <- nubNames namedMembers, member `Set.member` termMembers, member `Set.notMember` Set.fromList ownMembers, isJust (firstEntry scopeTerms member scopes)]
    ownMembers = ownTermMembers <> ownAssociatedTypes
    ownTermMembers = termMembersWith existingConstructors fieldsOf name scopes
    -- An item @D.T (P)@ can bundle a pattern synonym @P@ with a data type.
    -- A different scope can have a class @T@ with an associated type @P@.
    -- That class is not the parent, thus only a scope with the type of the
    -- item gives the associated types.
    ownAssociatedTypes =
      fromMaybe [] (firstEntry scopeAssociatedTypes name [scope | scope <- scopes, Map.lookup name (scopeTypes scope) == itemType])
    bundledPatternSynonyms
      | null foreignMembers = []
      | otherwise = filter (`Set.notMember` otherMembers) foreignMembers
    otherMembers =
      Set.fromList (concat [names | scope <- scopes, names <- Map.elems (scopeRecordFields scope) <> Map.elems (scopeMethods scope)])
    bundledConstructors
      | isJust knownConstructors || not (null bundledPatternSynonyms) =
          Map.singleton name (existingConstructors <> bundledPatternSynonyms)
      | otherwise = Map.empty

-- | Whether a name can be the name of a constructor or of a type. The name
-- of a variable starts with a lowercase letter or with an underscore.
canNameConstructor :: Text -> Bool
canNameConstructor name =
  case T.uncons name of
    Just (first, _) -> not (isLower first || first == '_')
    Nothing -> True

-- | Whether the entity of a type name is a constructor of a type data
-- declaration.
isTypeDataEntity :: Entity -> Bool
isTypeDataEntity entity =
  case entity of
    EntityGlobal global -> globalNameNamespace global == ResolutionNamespaceTerm
    _ -> False

-- | The entry of the first scope that has the key.
firstEntry :: (Ord key) => (Scope -> Map.Map key value) -> key -> [Scope] -> Maybe value
firstEntry entries key = go
  where
    go [] = Nothing
    go (scope : rest) =
      case Map.lookup key (entries scope) of
        Nothing -> go rest
        found -> found

-- | The entries of a set of keys. The first scope that has a key gives its
-- entry.
selectKeysAmong :: (Scope -> Map.Map Text value) -> Set Text -> [Scope] -> Map.Map Text value
selectKeysAmong entries keys scopes =
  case scopes of
    -- Most modules have no fixities, and most types are own types.
    [scope] | Map.null (entries scope) -> Map.empty
    _ -> entriesOf (\key -> firstEntry entries key scopes) keys

-- | The entries that a function gives for a set of keys.
entriesOf :: (Text -> Maybe value) -> Set Text -> Map.Map Text value
entriesOf entry keys =
  Map.fromDistinctAscList [(key, value) | key <- Set.toAscList keys, Just value <- [entry key]]

-- | The constructors of a type in the union of some scopes, as
-- 'unionConstructors' combines them.
constructorsAmong :: Text -> [Scope] -> Maybe [Text]
constructorsAmong name = go Nothing Nothing
  where
    go _ found [] = found
    go leftType found (scope : rest) =
      let rightType = Map.lookup name (scopeTypes scope)
          combined =
            case (found, Map.lookup name (scopeConstructors scope)) of
              (Just left, Just right) -> Just (sameTypeConstructors leftType rightType left right)
              (left, right) -> left <|> right
       in go (leftType <|> rightType) combined rest

-- | The record fields of a constructor in the union of some scopes.
recordFieldsAmong :: Text -> [Scope] -> Maybe [Text]
recordFieldsAmong constructor scopes =
  case mapMaybe (Map.lookup constructor . scopeRecordFields) scopes of
    [] -> Nothing
    first : rest -> Just (List.foldl' mergeNames first rest)

-- | 'allTypeMembers' for the union of some scopes.
allTypeMembersAmong :: Text -> [Scope] -> [Text]
allTypeMembersAmong name scopes =
  termMembersWith (fromMaybe [] (constructorsAmong name scopes)) (`recordFieldsAmong` scopes) name scopes
    <> fromMaybe [] (firstEntry scopeAssociatedTypes name scopes)

-- | The members of a type that are terms: the constructors, the record
-- fields, and the methods. The type has known constructors. The function
-- gives the record fields of a constructor.
termMembersWith :: [Text] -> (Text -> Maybe [Text]) -> Text -> [Scope] -> [Text]
termMembersWith constructors fieldsOf name scopes =
  constructors <> recordFields <> fromMaybe [] (firstEntry scopeMethods name scopes)
  where
    recordFields = concatMap (fromMaybe [] . fieldsOf) constructors

-- | Whether 'nubNames' removes a name.
repeatsName :: [Text] -> Bool
repeatsName names
  | null (drop 8 names) = repeats names
  | otherwise = Set.size (Set.fromList names) /= length names
  where
    repeats [] = False
    repeats (name : rest) = name `elem` rest || repeats rest

-- | The type names of the given names that are constructors of a type data
-- declaration. An item @T(..)@ gives such a constructor as a term. The
-- constructor is also a type name, with the same entity.
typeDataConstructorTypes :: Set Text -> Scope -> Map.Map Text Entity
typeDataConstructorTypes names scope =
  Map.filterWithKey isTypeDataConstructor (Map.restrictKeys (scopeTypes scope) names)
  where
    isTypeDataConstructor name entity@(EntityGlobal global) =
      globalNameNamespace global == ResolutionNamespaceTerm && Map.lookup name (scopeTerms scope) == Just entity
    isTypeDataConstructor _ _ = False

allTypeMembers :: Text -> Scope -> [Text]
allTypeMembers name scope = allTermMembers name scope <> associatedTypeMembers name scope

-- | The members of a type or class that are terms: the constructors, the
-- record fields, and the methods.
allTermMembers :: Text -> Scope -> [Text]
allTermMembers name scope =
  constructors <> recordFields <> methods
  where
    constructors = Map.findWithDefault [] name (scopeConstructors scope)
    recordFields = concatMap (\constructor -> Map.findWithDefault [] constructor (scopeRecordFields scope)) constructors
    methods = Map.findWithDefault [] name (scopeMethods scope)

-- | The members of a type that an import gives when it does not give the
-- type. The first scope is the full exports of the module, and the second
-- scope is the part that the import gives. A member name, a field selector
-- name, or a field-only name counts only if both scopes give the same
-- entity for it. The member facts come from the full exports.
hiddenTypeMembers :: Text -> Scope -> Scope -> Scope
hiddenTypeMembers name full filtered =
  emptyScope
    { scopeTerms = Map.filterWithKey sameEntityInFull (Map.restrictKeys (scopeTerms filtered) candidates),
      scopeConstructors = restrictToKey name (scopeConstructors full),
      scopeRecordFields = Map.restrictKeys (scopeRecordFields full) (Set.fromList constructors),
      scopeMethods = restrictToKey name (scopeMethods full)
    }
  where
    constructors = Map.findWithDefault [] name (scopeConstructors full)
    members = allTypeMembers name full
    candidates =
      Set.fromList
        ( members
            <> [ selector
               | constructor <- constructors,
                 label <- Map.findWithDefault [] constructor (scopeRecordFields full),
                 selector <- [fieldSelectorName label constructor, fieldOnlyName label constructor]
               ]
        )
    sameEntityInFull key entity = Map.lookup key (scopeTerms full) == Just entity

-- | The associated type families that a class bundles in an export or
-- import item such as @C(..)@.
associatedTypeMembers :: Text -> Scope -> [Text]
associatedTypeMembers name scope = Map.findWithDefault [] name (scopeAssociatedTypes scope)

-- | Does a type name in the scope name an associated type of the class? An
-- import can give the type without its class. Then the class does not bundle
-- the type, but the type stays an associated type of the class.
isAssociatedType :: Text -> Scope -> Text -> Bool
isAssociatedType className scope name =
  case (Map.lookup className (scopeTypes scope), Map.lookup name (scopeTypes scope)) of
    (Just resolvedClass, Just resolvedType) -> Map.lookup resolvedType (scopeMethodClasses scope) == Just resolvedClass
    _ -> False

-- | The @pattern@ and @data@ namespace keywords select a term in an import
-- or export list.
isTermNamespace :: IEEntityNamespace -> Bool
isTermNamespace namespace =
  case namespace of
    IEEntityNamespaceType -> False
    IEEntityNamespacePattern -> True
    IEEntityNamespaceData -> True

exportBundledMemberName :: IEBundledMember -> Text
exportBundledMemberName = nameOccurrence . ieBundledMemberName

-- | The class of each method and associated type that a scope knows: the
-- entries of the scope and the members of each class that the scope gives.
methodClasses :: Scope -> Map.Map Entity Entity
methodClasses scope = scopeMethodClasses scope `Map.union` listedMethodClasses scope

-- | The class of each method and associated type that a member list of the
-- scope gives.
listedMethodClasses :: Scope -> Map.Map Entity Entity
listedMethodClasses scope =
  Map.fromList (members scopeMethods scopeTerms <> members scopeAssociatedTypes scopeTypes)
  where
    members memberLists entities =
      [ (member, resolvedClass)
      | (className, names) <- Map.toList (memberLists scope),
        Just resolvedClass <- [Map.lookup className (scopeTypes scope)],
        name <- names,
        Just member <- [Map.lookup name (entities scope)]
      ]
