{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedTuples #-}

-- | A scope: the names that it holds, and how to build, join, and search
-- it.
module Aihc.Resolve.Scope.Names
  ( Scope (..),
    OperatorFixity (..),
    ScopesByName,
    mergeNames,
    nubNames,
    fieldSelectorName,
    fieldOnlyName,
    hasNameWithStart,
    hasSelectorName,
    lookupFieldOnlyCandidates,
    isFieldSelectorOf,
    resolveTermName,
    resolveTypeName,
    resolveTermOccurrence,
    resolveTypeOccurrence,
    emptyScope,
    builtinTypes,
    unionScope,
    isEmptyScope,
    combineScope,
    unionConstructors,
    sameTypeConstructors,
    insertTerm,
    Binders (..),
    noBinders,
    isNoBinders,
    joinBinders,
    withBinders,
    bindTerm,
    termBinder,
    bindType,
    withUniqueOccurrences,
    insertType,
    insertQualifiedModule,
    lookupTerm,
    lookupType,
    lookupTermDefinition,
    lookupTypeDefinition,
    withoutConflicts,
    lookupFixity,
    defaultOperatorFixity,
    filterScopeByNames,
    resolveFixityName,
    resolveTypeFixityName,
    collectPatVarBinders,
    recordWildcardFieldNames,
  )
where

import Aihc.Parser.Syntax
  ( FixityAssoc (..),
    Name (..),
    NameType (..),
    Pattern (..),
    RecordField (..),
    SourceSpan,
    UnqualifiedName,
    mkUnqualifiedName,
    peelPatternSourceSpan,
    recordFieldValue,
  )
import Aihc.Resolve.Span (spanStartNameSpan)
import Aihc.Resolve.Types
import Control.DeepSeq (NFData (..))
import Data.Char (isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.List qualified as List
import Data.Map.Internal qualified as MapInternal
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

data Scope = Scope
  { scopeTerms :: Map.Map Text Entity,
    scopeTypes :: Map.Map Text Entity,
    scopeConstructors :: Map.Map Text [Text],
    scopeRecordFields :: Map.Map Text [Text],
    scopeMethods :: Map.Map Text [Text],
    -- | Associated type families of a class, keyed by the class name.
    scopeAssociatedTypes :: Map.Map Text [Text],
    -- | The fixity of each term operator.
    scopeFixities :: Map.Map Text OperatorFixity,
    -- | The fixity of each type operator. A type and a term can have the
    -- same name and different fixities: @servant@ has the type @:>@ with
    -- @infixr 4@, and @text@ has the pattern @:>@ with @infixl 5@.
    scopeTypeFixities :: Map.Map Text OperatorFixity,
    scopeQualifiedModules :: Map.Map Text Scope,
    -- | All the entities of each term name that two imports, or an import
    -- and a top-level declaration, give different entities. The entry in
    -- 'scopeTerms' is the entity of the left scope of 'combineScope'. A
    -- use of the name is ambiguous. A binder of the module uses the entry
    -- in 'scopeTerms'.
    scopeTermConflicts :: Map.Map Text (Set Entity),
    -- | The same as 'scopeTermConflicts', for type names.
    scopeTypeConflicts :: Map.Map Text (Set Entity),
    -- | The class of each method entity that the scope knows. An import
    -- list or an export list can give a method without its class. The
    -- method stays a method of its class, and an instance of the class
    -- can bind it. The exports keep the entry of each exported method that
    -- their method lists do not give. The store keeps the exports, thus
    -- the entries do not depend on the store.
    --
    -- The map also has the class of each associated type. An export item
    -- @C (T)@ can name a type @T@ that a different import gives without
    -- its class.
    scopeMethodClasses :: Map.Map Entity Entity
  }
  deriving (Eq, Generic)

-- The maps are strict, and an entity or a fixity has no lazy part. Thus only
-- the lists and the qualified scopes need a walk.
instance NFData Scope where
  rnf (Scope terms types constructors fields methods associatedTypes fixities typeFixities qualified termConflicts typeConflicts classes) =
    terms `seq` types `seq` fixities `seq` typeFixities `seq` termConflicts `seq` typeConflicts `seq` classes `seq`
      rnf constructors `seq` rnf fields `seq` rnf methods `seq` rnf associatedTypes `seq` rnf qualified

data OperatorFixity = OperatorFixity
  { operatorFixityAssoc :: !FixityAssoc,
    operatorFixityPrecedence :: !Int
  }
  deriving (Eq, Show, Read, Generic)

instance NFData OperatorFixity

-- | The scopes of some modules, by the name of the module and then by its
-- package.
type ScopesByName = Map.Map Text (Map.Map Package Scope)

-- | The names of the first list, and then the names that only the second
-- list has. The result has each name one time.
mergeNames :: [Text] -> [Text] -> [Text]
mergeNames left right
  | left == right = nubNames left
  | otherwise = nubNames (left <> right)

-- | The same as 'List.nub'. A type can have more than 1000 constructors or
-- fields, thus a long list uses a set.
nubNames :: [Text] -> [Text]
nubNames names
  | null (drop 8 names) = List.nub names
  | otherwise = nubOrd names

-- | The name of the selector of a duplicate record field. Two data
-- declarations of one module can declare the same field label when
-- DuplicateRecordFields is on. Each selector then gets this name, from the
-- label and the first constructor of its declaration, as in GHC.
fieldSelectorName :: Text -> Text -> Text
fieldSelectorName label constructor = "$sel:" <> label <> ":" <> constructor

-- | The name of the selector of a record field that a module declares
-- with NoFieldSelectors. Its first part differs from 'fieldSelectorName',
-- so a module that imports the field does not make the label a term.
fieldOnlyName :: Text -> Text -> Text
fieldOnlyName label constructor = "$fld:" <> label <> ":" <> constructor

-- | Whether a map has a name that the function makes, for a label and a
-- constructor. Such a name has a start that no other name has. Thus, one
-- search shows that no name of the function is necessary.
hasNameWithStart :: (Text -> Text -> Text) -> Map.Map Text value -> Bool
hasNameWithStart selectorName entries =
  maybe False ((start `T.isPrefixOf`) . fst) (Map.lookupGE start entries)
  where
    start = T.dropEnd 1 (selectorName "" "")

-- | Whether a map has the name of a selector with a name of its own.
hasSelectorName :: Map.Map Text value -> Bool
hasSelectorName entries = hasNameWithStart fieldSelectorName entries || hasNameWithStart fieldOnlyName entries

-- | Each record field with this label that a module declares with
-- NoFieldSelectors, if a scope has one. Each item has the first
-- constructor of the declaration that owns the field. Two data types can
-- declare fields with the same label, and then the scope has more than
-- one item.
lookupFieldOnlyCandidates :: Text -> Scope -> [(Text, Entity)]
lookupFieldOnlyCandidates label scope =
  after prefix
  where
    -- Almost no label has such a field. Thus, one search costs less than a
    -- split of the terms.
    after start =
      case Map.lookupGT start (scopeTerms scope) of
        Just (name, entity)
          | Just constructor <- T.stripPrefix prefix name -> (constructor, entity) : after name
        _ -> []
    prefix = "$fld:" <> label <> ":"

-- | Whether a top-level name is the selector of a duplicate record field
-- with this label, or of a field without a selector function.
isFieldSelectorOf :: Text -> Text -> Bool
isFieldSelectorOf label name =
  ("$sel:" <> label <> ":") `T.isPrefixOf` name || ("$fld:" <> label <> ":") `T.isPrefixOf` name

resolveTermName :: Scope -> Name -> Resolution
resolveTermName scope name = resolveTermOccurrence scope (nameQualifier name) (nameOccurrence name)

resolveTypeName :: Scope -> Name -> Resolution
resolveTypeName scope name = resolveTypeOccurrence scope (nameQualifier name) (nameOccurrence name)

-- | 'resolveTermName' for the qualifier and the occurrence of a name.
resolveTermOccurrence :: Scope -> Maybe Text -> Text -> Resolution
resolveTermOccurrence scope qualifier occurrence =
  case qualifier of
    Just modu -> resolveQualifiedOccurrence scope lookupTerm modu occurrence
    Nothing -> lookupTerm occurrence scope

-- | 'resolveTypeName' for the qualifier and the occurrence of a name.
resolveTypeOccurrence :: Scope -> Maybe Text -> Text -> Resolution
resolveTypeOccurrence scope qualifier occurrence =
  case qualifier of
    Just modu -> resolveQualifiedOccurrence scope lookupType modu occurrence
    Nothing -> lookupType occurrence scope

resolveQualifiedOccurrence :: Scope -> (Text -> Scope -> Resolution) -> Text -> Text -> Resolution
resolveQualifiedOccurrence scope lookupName qualifier occurrence =
  case Map.lookup qualifier (scopeQualifiedModules scope) of
    Nothing -> NotFound ("unknown qualified import: " <> T.unpack qualifier)
    Just qualifiedScope -> lookupName occurrence qualifiedScope

emptyScope :: Scope
emptyScope = Scope Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty

-- | The fixed type names that are always available.
--
-- The map contains only the function arrow.
-- Types from @aihc-prim@ use ordinary name resolution.
-- Promoted constructors from @aihc-prim@ also use ordinary name resolution.
--
-- Every module scope gets this map with the lowest priority. User-defined
-- and imported names shadow it.
builtinTypes :: Map.Map Text Entity
builtinTypes = Map.fromList [(name, EntitySyntax) | name <- builtinTypeNames]

-- | Wired-in type-namespace names.
--
-- Note: names here must match exactly what the parser emits as the 'Name'
-- text inside 'TCon'.  For example, the function arrow appears as @"->"@
-- (not @"(->)"@).
builtinTypeNames :: [T.Text]
builtinTypeNames =
  ["->"]

-- | The names of the left scope shadow the names of the right scope. Use
-- this for a local binder and for the scopes of lower priority, such as the
-- builtin scope. Use 'combineScope' for imports and top-level declarations.
--
-- Most scopes on the left are the binders of a pattern or of a type. They
-- have only terms and types, thus all the other facts are the facts of the
-- right scope.
unionScope :: Scope -> Scope -> Scope
unionScope left right
  | onlyNames left =
      if Map.null (scopeTypes left)
        then
          if Map.null (scopeTerms left)
            then right
            else right {scopeTerms = terms, scopeTermConflicts = termConflicts}
        else
          if Map.null (scopeTerms left)
            then right {scopeTypes = types, scopeTypeConflicts = typeConflicts}
            else right {scopeTerms = terms, scopeTermConflicts = termConflicts, scopeTypes = types, scopeTypeConflicts = typeConflicts}
  | otherwise = mergeScopes shadowEntries left right
  where
    terms = scopeTerms left `shadowUnion` scopeTerms right
    types = scopeTypes left `shadowUnion` scopeTypes right
    termConflicts = shadowConflicts (scopeTerms left) (scopeTermConflicts left) (scopeTermConflicts right)
    typeConflicts = shadowConflicts (scopeTypes left) (scopeTypeConflicts left) (scopeTypeConflicts right)

-- | Whether a scope has no names and no facts.
isEmptyScope :: Scope -> Bool
isEmptyScope scope =
  Map.null (scopeTerms scope)
    && Map.null (scopeTypes scope)
    && Map.null (scopeTermConflicts scope)
    && Map.null (scopeTypeConflicts scope)
    && onlyNames scope

-- | Whether a scope has no facts other than terms and types.
onlyNames :: Scope -> Bool
onlyNames scope =
  Map.null (scopeConstructors scope)
    && Map.null (scopeRecordFields scope)
    && Map.null (scopeMethods scope)
    && Map.null (scopeAssociatedTypes scope)
    && Map.null (scopeFixities scope)
    && Map.null (scopeTypeFixities scope)
    && Map.null (scopeQualifiedModules scope)
    && Map.null (scopeMethodClasses scope)

-- | The names of the two scopes are all in scope. When the two scopes give
-- different entities to one name, a use of the name is ambiguous (Haskell
-- 2010 5.5.2). The left entity stays the entry of the name, for the binders
-- of the module. Thus, give the top-level declarations of the module as the
-- left scope.
combineScope :: Scope -> Scope -> Scope
combineScope = mergeScopes candidateEntries

-- | The conflicts of a merge where the left names shadow the right names.
shadowConflicts :: Map.Map Text Entity -> Map.Map Text (Set Entity) -> Map.Map Text (Set Entity) -> Map.Map Text (Set Entity)
shadowConflicts leftEntries leftConflicts rightConflicts
  | Map.null rightConflicts = leftConflicts
  -- Most scopes on the left are the few binders of a pattern.
  | Map.size leftEntries <= 8 =
      leftConflicts `Map.union` Map.foldlWithKey' (\conflicts name _ -> Map.delete name conflicts) rightConflicts leftEntries
  | otherwise =
      leftConflicts `Map.union` (rightConflicts `Map.withoutKeys` Map.keysSet leftEntries)

-- | The entries and the conflicts of a merge where the names of both sides
-- stay candidates. The left entries have priority, as in 'Map.union'.
--
-- One walk makes the two results, because a search for the shared names has
-- the same cost as the union.
candidateEntries :: Map.Map Text Entity -> Map.Map Text (Set Entity) -> Map.Map Text Entity -> Map.Map Text (Set Entity) -> Entries
candidateEntries leftEntries leftConflicts rightEntries rightConflicts
  | Map.null leftEntries = Entries rightEntries (unionNew leftConflicts rightConflicts)
  | Map.null rightEntries = Entries leftEntries (unionNew leftConflicts rightConflicts)
  | otherwise =
      case unionShared shared leftEntries rightEntries [] of
        (# entries, found #) -> Entries entries (Map.fromDistinctAscList found `unionNew` leftConflicts `unionNew` rightConflicts)
  where
    noConflicts = Map.null leftConflicts && Map.null rightConflicts
    -- Most shared names have the same entity on both sides, for example a
    -- name that two imports both reexport.
    shared name leftEntity rightEntity rest
      | leftEntity == rightEntity, noConflicts = rest
      | otherwise =
          let entities = candidates leftConflicts name leftEntity `Set.union` candidates rightConflicts name rightEntity
           in if Set.size entities > 1 then (name, entities) : rest else rest
    candidates conflicts name entity = Map.findWithDefault (Set.singleton entity) name conflicts

-- | The entries and the conflicts of one namespace of a merge.
data Entries = Entries !(Map.Map Text Entity) !(Map.Map Text (Set Entity))

-- | The left-biased union of two maps. The function gets each shared key in
-- descending order, and it adds to the list of the larger keys. The result
-- is the union and the list. The list is strict, because two imports can
-- share hundreds of names, and almost none of them goes into the list.
unionShared :: (Text -> Entity -> Entity -> [shared] -> [shared]) -> Map.Map Text Entity -> Map.Map Text Entity -> [shared] -> (# Map.Map Text Entity, [shared] #)
unionShared shared = go
  where
    go left MapInternal.Tip found = (# left, found #)
    go MapInternal.Tip right found = (# right, found #)
    -- A search for each name of a small map costs less than a split of the
    -- two maps.
    go left right found
      | Map.size right <= 4 = addRight right left found
      | Map.size left <= 4 = addLeft left right found
    go (MapInternal.Bin _ name entity smaller larger) right found =
      case Map.splitLookup name right of
        (rightSmaller, rightEntity, rightLarger) ->
          case go larger rightLarger found of
            (# larger', foundLarger #) ->
              let !foundHere = maybe foundLarger (\other -> shared name entity other foundLarger) rightEntity
               in case go smaller rightSmaller foundHere of
                    (# smaller', foundAll #) -> let !entries = MapInternal.link name entity smaller' larger' in (# entries, foundAll #)
    -- Add the entries of the first map to the second map.
    addRight MapInternal.Tip entries found = (# entries, found #)
    addRight (MapInternal.Bin _ name entity smaller larger) entries found =
      case addRight larger entries found of
        (# entries', found' #) -> case Map.lookup name entries' of
          Nothing -> let !inserted = Map.insert name entity entries' in addRight smaller inserted found'
          Just leftEntity -> let !foundHere = shared name leftEntity entity found' in addRight smaller entries' foundHere
    addLeft MapInternal.Tip entries found = (# entries, found #)
    addLeft (MapInternal.Bin _ name entity smaller larger) entries found =
      case addLeft larger entries found of
        (# entries', found' #) ->
          let !inserted = Map.insert name entity entries'
              !foundHere = maybe found' (\other -> shared name entity other found') (Map.lookup name entries')
           in addLeft smaller inserted foundHere

-- | The same as 'Map.union'. Almost no scope has a conflict.
unionNew :: Map.Map Text value -> Map.Map Text value -> Map.Map Text value
unionNew left right
  | Map.null left = right
  | Map.null right = left
  | otherwise = Map.union left right

-- | The same as 'Map.union'. Most maps on the left are the few binders of a
-- pattern. An insertion of each name costs less than a split of the map on
-- the right.
shadowUnion :: Map.Map Text Entity -> Map.Map Text Entity -> Map.Map Text Entity
shadowUnion left right
  | Map.size left <= 4 = Map.foldlWithKey' (\entries name entity -> Map.insert name entity entries) right left
  | otherwise = Map.union left right

-- | The entries and the conflicts of a merge where the left names shadow the
-- right names.
shadowEntries :: Map.Map Text Entity -> Map.Map Text (Set Entity) -> Map.Map Text Entity -> Map.Map Text (Set Entity) -> Entries
shadowEntries leftEntries leftConflicts rightEntries rightConflicts =
  Entries (shadowUnion leftEntries rightEntries) (shadowConflicts leftEntries leftConflicts rightConflicts)

mergeScopes ::
  (Map.Map Text Entity -> Map.Map Text (Set Entity) -> Map.Map Text Entity -> Map.Map Text (Set Entity) -> Entries) ->
  Scope ->
  Scope ->
  Scope
mergeScopes merge left right =
  Scope
    { scopeTerms = terms,
      scopeTypes = types,
      scopeTermConflicts = termConflicts,
      scopeTypeConflicts = typeConflicts,
      scopeConstructors = unionConstructors (scopeTypes left) (scopeConstructors left) (scopeTypes right) (scopeConstructors right),
      -- Two imports can give different fields of one constructor. The
      -- module @module B (T, f) where@ gives only the field @f@ of the
      -- constructor of @T@, and the module that declares @T@ gives all
      -- fields. A record wildcard binds the fields of the two imports.
      scopeRecordFields = Map.unionWith mergeNames (scopeRecordFields left) (scopeRecordFields right),
      scopeMethods = scopeMethods left `Map.union` scopeMethods right,
      scopeAssociatedTypes = scopeAssociatedTypes left `Map.union` scopeAssociatedTypes right,
      scopeFixities = scopeFixities left `Map.union` scopeFixities right,
      scopeTypeFixities = scopeTypeFixities left `Map.union` scopeTypeFixities right,
      -- Two scopes can have the same qualifier. For example, the module
      -- @Koji@ can have @import qualified Api as Koji@. Then @Koji.x@ names
      -- the names of the module and the names of the import (Haskell 2010
      -- 5.5.1), thus combine the two qualified scopes. A name that the two
      -- give different entities is ambiguous after the qualifier.
      scopeQualifiedModules = Map.unionWith combineScope (scopeQualifiedModules left) (scopeQualifiedModules right),
      scopeMethodClasses = scopeMethodClasses left `Map.union` scopeMethodClasses right
    }
  where
    Entries terms termConflicts = merge (scopeTerms left) (scopeTermConflicts left) (scopeTerms right) (scopeTermConflicts right)
    Entries types typeConflicts = merge (scopeTypes left) (scopeTypeConflicts left) (scopeTypes right) (scopeTypeConflicts right)

-- | The constructors of the types of two scopes. The arguments are the
-- types and the constructors of the left scope, and then those of the right
-- scope.
unionConstructors :: Map.Map Text Entity -> Map.Map Text [Text] -> Map.Map Text Entity -> Map.Map Text [Text] -> Map.Map Text [Text]
unionConstructors leftTypes leftConstructors rightTypes =
  Map.unionWithKey
    (\name -> sameTypeConstructors (Map.lookup name leftTypes) (Map.lookup name rightTypes))
    leftConstructors

-- | The constructors of one type name in two scopes. The first two arguments
-- are the entities of the name.
--
-- Two scopes can have constructors for the same data family, for
-- example from two modules that each declare a data instance. A module
-- that declares a data instance of an imported family has constructors
-- for the family but no type entry for it. If the two type entries are
-- different types, the left scope shadows the right scope. Otherwise,
-- keep the constructors of both scopes.
sameTypeConstructors :: Maybe Entity -> Maybe Entity -> [Text] -> [Text] -> [Text]
sameTypeConstructors leftType rightType leftConstructors rightConstructors
  | leftConstructors == rightConstructors = leftConstructors
  | otherwise =
      case (leftType, rightType) of
        (Just left, Just right)
          | left /= right -> leftConstructors
        _ -> mergeNames leftConstructors rightConstructors

-- | Add a term binder to the scope.
--
-- A local binder with a unique name from a splice also binds its
-- occurrence name. GHC finds a local binder by its occurrence name, also
-- when the binder has a unique name from @newName@. Thus a binder
-- @newName "x"@ captures a use @mkName "x"@. The Template Haskell
-- conversion gives a unique name the text @x#u<number>@. A source name
-- cannot have this text. A nearer binder of the occurrence name hides
-- this binder, because the scope of the nearer binder is on the left.
insertTerm :: Text -> Entity -> Scope -> Scope
insertTerm name resolved scope =
  case (resolved, uniqueOccurrence name) of
    (EntityLocal _, Just occurrence) -> insertOne occurrence (insertOne name scope)
    _ -> insertOne name scope
  where
    insertOne key current =
      current
        { scopeTerms = Map.insert key resolved (scopeTerms current),
          scopeTermConflicts = withoutConflict key (scopeTermConflicts current)
        }

-- | The local binders of a pattern, a type, or a declaration group. They
-- have no other facts of a 'Scope'. The resolver makes this record for each
-- pattern, thus it is much smaller than a scope.
data Binders = Binders
  { binderTerms :: !(Map.Map Text Entity),
    binderTypes :: !(Map.Map Text Entity),
    -- | The fixities of the term binders of a declaration group.
    binderFixities :: !(Map.Map Text OperatorFixity)
  }

noBinders :: Binders
noBinders = Binders Map.empty Map.empty Map.empty

isNoBinders :: Binders -> Bool
isNoBinders (Binders terms types fixities) = Map.null terms && Map.null types && Map.null fixities

-- | The binders on the left shadow the binders on the right.
joinBinders :: Binders -> Binders -> Binders
joinBinders left@(Binders leftTerms leftTypes leftFixities) right@(Binders rightTerms rightTypes rightFixities)
  | isNoBinders left = right
  | isNoBinders right = left
  | otherwise = Binders (leftTerms `shadowUnion` rightTerms) (leftTypes `shadowUnion` rightTypes) (leftFixities `Map.union` rightFixities)

-- | The scope with the local binders before its names.
withBinders :: Binders -> Scope -> Scope
withBinders binders scope
  | isNoBinders binders = scope
  | otherwise =
      scope
        { scopeTerms = binderTerms binders `shadowUnion` scopeTerms scope,
          scopeTypes = binderTypes binders `shadowUnion` scopeTypes scope,
          scopeTermConflicts = shadowConflicts (binderTerms binders) Map.empty (scopeTermConflicts scope),
          scopeTypeConflicts = shadowConflicts (binderTypes binders) Map.empty (scopeTypeConflicts scope),
          scopeFixities = binderFixities binders `Map.union` scopeFixities scope
        }

-- | Add a term binder, as 'insertTerm' does.
bindTerm :: Text -> Entity -> Binders -> Binders
bindTerm name resolved binders =
  case (resolved, uniqueOccurrence name) of
    (EntityLocal _, Just occurrence) -> binders {binderTerms = Map.insert occurrence resolved terms}
    _ -> binders {binderTerms = terms}
  where
    terms = Map.insert name resolved (binderTerms binders)

-- | Only one term binder.
termBinder :: Text -> Entity -> Binders
termBinder name resolved
  | endsInDigit name = bindTerm name resolved noBinders
  | otherwise = Binders (Map.singleton name resolved) Map.empty Map.empty

bindType :: Text -> Entity -> Binders -> Binders
bindType name resolved binders = binders {binderTypes = Map.insert name resolved (binderTypes binders)}

-- | The conflicts without a name. Almost no scope has a conflict.
withoutConflict :: Text -> Map.Map Text (Set Entity) -> Map.Map Text (Set Entity)
withoutConflict name conflicts
  | Map.null conflicts = conflicts
  | otherwise = Map.delete name conflicts

-- | Add the occurrence name of each top-level binder with a unique name
-- from a splice. GHC finds a top-level binder from @newName@ by its
-- occurrence name, and an export item can name it so. The quasi-quoter
-- @matrix@ of cobot declares the type @BLOSUM62@ with @newName@, and
-- @Bio.Chain.Alignment.Scoring@ exports @BLOSUM62 (..)@. A binder of the
-- occurrence name itself hides the unique binder. If two unique binders
-- have the same occurrence name, the occurrence name stays unbound.
withUniqueOccurrences :: Scope -> Scope
withUniqueOccurrences scope =
  scope
    { scopeTerms = Map.union (scopeTerms scope) (Map.mapMaybe (`Map.lookup` scopeTerms scope) termKeys),
      scopeTypes = Map.union (scopeTypes scope) (Map.mapMaybe (`Map.lookup` scopeTypes scope) typeKeys),
      scopeConstructors = Map.union (scopeConstructors scope) (Map.mapMaybe (`Map.lookup` scopeConstructors scope) typeKeys),
      scopeMethods = Map.union (scopeMethods scope) (Map.mapMaybe (`Map.lookup` scopeMethods scope) typeKeys),
      scopeAssociatedTypes = Map.union (scopeAssociatedTypes scope) (Map.mapMaybe (`Map.lookup` scopeAssociatedTypes scope) typeKeys)
    }
  where
    termKeys = occurrenceKeys (scopeTerms scope)
    typeKeys = occurrenceKeys (scopeTypes scope)
    -- Each occurrence name with exactly one unique binder, and the key of
    -- that binder.
    occurrenceKeys :: Map.Map Text a -> Map.Map Text Text
    occurrenceKeys entries
      | not (Map.foldrWithKey (\name _ rest -> endsInDigit name || rest) False entries) = Map.empty
      | otherwise = uniqueKeys entries
    uniqueKeys entries =
      Map.mapMaybe
        (\keys -> case keys of [key] -> Just key; _ -> Nothing)
        ( Map.fromListWith
            (<>)
            [ (occurrence, [key])
            | key <- Map.keys entries,
              Just occurrence <- [uniqueOccurrence key],
              Map.notMember occurrence entries
            ]
        )

-- | The occurrence name of the text of a unique name from a splice, as
-- the Template Haskell conversion makes it: @x#u<number>@.
uniqueOccurrence :: Text -> Maybe Text
uniqueOccurrence name
  -- This runs for each binder, and almost no name ends in a digit.
  | not (endsInDigit name) = Nothing
  | otherwise =
      case T.breakOnEnd "#u" name of
        (prefix, number)
          | T.length prefix > 2,
            not (T.null number),
            T.all isDigit number ->
              Just (T.dropEnd 2 prefix)
        _ -> Nothing

endsInDigit :: Text -> Bool
endsInDigit name = not (T.null name) && isDigit (T.last name)

insertType :: Text -> Entity -> Scope -> Scope
insertType name resolved scope =
  scope
    { scopeTypes = Map.insert name resolved (scopeTypes scope),
      scopeTypeConflicts = withoutConflict name (scopeTypeConflicts scope)
    }

-- | Add names from one qualified import. Combine scopes that share an alias.
insertQualifiedModule :: Text -> Scope -> Scope -> Scope
insertQualifiedModule qualifier imported scope =
  scope
    { scopeQualifiedModules =
        Map.insertWith (flip combineScope) qualifier imported (scopeQualifiedModules scope)
    }

-- | The entity that a use of a term name names.
lookupTerm :: Text -> Scope -> Resolution
lookupTerm name scope = lookupUse name scopeTerms scopeTermConflicts scope

-- | The entity that a use of a type name names.
lookupType :: Text -> Scope -> Resolution
lookupType name scope = lookupUse name scopeTypes scopeTypeConflicts scope

-- | The use of a name in the namespace that the two functions select. The
-- functions are arguments, because a selection before the search makes a
-- suspended computation for each name.
lookupUse :: Text -> (Scope -> Map.Map Text Entity) -> (Scope -> Map.Map Text (Set Entity)) -> Scope -> Resolution
lookupUse name entries conflicts scope =
  case Map.lookup name (entries scope) of
    Nothing -> NotFound "unbound"
    Just entity
      | Just candidates <- Map.lookup name (conflicts scope),
        Set.size candidates > 1 ->
          ambiguousUse candidates
      | otherwise -> Found entity
{-# INLINE lookupUse #-}

ambiguousUse :: Set Entity -> Resolution
ambiguousUse candidates =
  NotFound ("ambiguous: it can name " <> List.intercalate " or " (map renderCandidate (Set.toList candidates)))
  where
    renderCandidate = \case
      EntityGlobal global -> T.unpack (globalNameModule global <> "." <> globalNameText global)
      EntityLocal _ -> "a local name"
      EntitySyntax -> "built-in syntax"

-- | The entity of a term name at a binder of the module. A binder names
-- the declaration of the module, also when an import gives the name a
-- different entity.
lookupTermDefinition :: Text -> Scope -> Resolution
lookupTermDefinition name scope =
  maybe (NotFound "unbound") Found (Map.lookup name (scopeTerms scope))

-- | The same as 'lookupTermDefinition', for type names.
lookupTypeDefinition :: Text -> Scope -> Resolution
lookupTypeDefinition name scope =
  maybe (NotFound "unbound") Found (Map.lookup name (scopeTypes scope))

-- | The scope without conflicts. The scope that a module exports has one
-- entity for each name.
withoutConflicts :: Scope -> Scope
withoutConflicts scope =
  scope
    { scopeTermConflicts = Map.empty,
      scopeTypeConflicts = Map.empty,
      scopeQualifiedModules = Map.map withoutConflicts (scopeQualifiedModules scope)
    }

lookupFixity :: Text -> Scope -> OperatorFixity
lookupFixity name scope =
  Map.findWithDefault defaultOperatorFixity name (scopeFixities scope)

defaultOperatorFixity :: OperatorFixity
defaultOperatorFixity = OperatorFixity InfixL 9

filterScopeByNames :: (Text -> Bool) -> Scope -> Scope
filterScopeByNames keep scope =
  Scope
    { scopeTerms = Map.filterWithKey (\name _ -> keep name) (scopeTerms scope),
      scopeTypes = Map.filterWithKey (\name _ -> keep name) (scopeTypes scope),
      scopeConstructors = Map.filterWithKey (\name _ -> keep name) (scopeConstructors scope),
      scopeRecordFields = Map.filterWithKey (\name _ -> keep name) (scopeRecordFields scope),
      scopeMethods = Map.filterWithKey (\name _ -> keep name) (scopeMethods scope),
      scopeAssociatedTypes = Map.filterWithKey (\name _ -> keep name) (scopeAssociatedTypes scope),
      scopeFixities = Map.filterWithKey (\name _ -> keep name) (scopeFixities scope),
      scopeTypeFixities = Map.filterWithKey (\name _ -> keep name) (scopeTypeFixities scope),
      scopeQualifiedModules = scopeQualifiedModules scope,
      scopeTermConflicts = Map.filterWithKey (\name _ -> keep name) (scopeTermConflicts scope),
      scopeTypeConflicts = Map.filterWithKey (\name _ -> keep name) (scopeTypeConflicts scope),
      scopeMethodClasses = scopeMethodClasses scope
    }

-- | The fixity of a type operator. A promoted data constructor is a term
-- entity, thus a name with no type fixity gets its term fixity.
lookupTypeFixity :: Text -> Scope -> OperatorFixity
lookupTypeFixity name scope =
  fromMaybe (lookupFixity name scope) (Map.lookup name (scopeTypeFixities scope))

-- | The fixity of a term operator at a use.
resolveFixityName :: Scope -> Name -> OperatorFixity
resolveFixityName = resolveFixityNameWith lookupFixity

-- | The fixity of a type operator at a use.
resolveTypeFixityName :: Scope -> Name -> OperatorFixity
resolveTypeFixityName = resolveFixityNameWith lookupTypeFixity

resolveFixityNameWith :: (Text -> Scope -> OperatorFixity) -> Scope -> Name -> OperatorFixity
resolveFixityNameWith lookupIn scope name =
  case nameQualifier name of
    Just qualifier ->
      case Map.lookup qualifier (scopeQualifiedModules scope) of
        Nothing -> defaultOperatorFixity
        Just qualifiedScope -> lookupIn (nameOccurrence name) qualifiedScope
    Nothing ->
      lookupIn (nameOccurrence name) scope

-- | The term variables that a pattern binds.
--
-- This is the definition side of the same walk that @bindPattern@ does in
-- "Aihc.Resolve". The two walks must agree. Thus this match gives one case
-- for each pattern form and has no catch-all case. If the pattern syntax
-- gets a new form, the compiler reports this function.
--
-- The first argument is the scope that gives the record fields of each
-- constructor. A record wildcard binds one variable for each field that the
-- pattern does not list, and only the constructor gives those field names.
collectPatVarBinders :: Scope -> Maybe SourceSpan -> Pattern -> [(Maybe SourceSpan, UnqualifiedName)]
collectPatVarBinders fieldScope ambient pat =
  case peelPatternSourceSpan pat of
    PVar name -> [binderAt name]
    PNPlusK name _ -> [binderAt name]
    PAs alias inner -> binderAt alias : go inner
    PRecord conName fields wildcard ->
      concatMap (go . recordFieldValue) fields
        <> map (binderAt . mkUnqualifiedName NameVarId) (recordWildcardFieldNames fieldScope conName fields wildcard)
    PTuple _ pats -> concatMap go pats
    PUnboxedSum _ _ inner -> go inner
    PList pats -> concatMap go pats
    PParen inner -> go inner
    PTypeSig inner _ -> go inner
    PView _ inner -> go inner
    PStrict inner -> go inner
    PIrrefutable inner -> go inner
    PInfix left _ right -> go left <> go right
    PCon _ _ pats -> concatMap go pats
    PBuiltinCon _ _ pats -> concatMap go pats
    -- 'peelPatternSourceSpan' removes each annotation, but the match must name
    -- this form to stay exhaustive.
    PSourceSpan _ inner -> go inner
    -- These forms bind no term variable.
    PTypeBinder _ -> []
    PTypeSyntax _ _ -> []
    PWildcard -> []
    PLit _ -> []
    PNegLit _ -> []
    PQuasiQuote _ _ -> []
    PSplice _ -> []
    -- The alternatives of an or-pattern must not bind a term variable.
    POr _ -> []
  where
    go = collectPatVarBinders fieldScope ambient
    binderAt name = (spanStartNameSpan ambient (unqualifiedNameOccurrence name), name)

-- | The fields that a record wildcard @..@ stands for: each field of the
-- constructor that the pattern or the construction does not list.
--
-- A qualified constructor such as @M.C@ gets its fields from the scope of the
-- qualifier @M@. Thus @M.C{..}@ binds the fields of @C@ when the module
-- imports @C@ only qualified. GHC does the same.
recordWildcardFieldNames :: Scope -> Name -> [RecordField a] -> Bool -> [Text]
recordWildcardFieldNames scope conName fields wildcard
  | not wildcard = []
  | otherwise = filter (`notElem` explicitFields) (Map.findWithDefault [] (nameOccurrence conName) recordFields)
  where
    explicitFields = map (nameOccurrence . recordFieldName) fields
    recordFields =
      case nameQualifier conName of
        Nothing -> scopeRecordFields scope
        Just qualifier -> maybe Map.empty scopeRecordFields (Map.lookup qualifier (scopeQualifiedModules scope))
