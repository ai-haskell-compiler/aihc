{-# LANGUAGE BangPatterns #-}

-- | The names that top-level declarations put in scope.
module Aihc.Resolve.Scope.DeclExports
  ( topLevelScope,
    topLevelScopeAmong,
    DeclExports (..),
    declExportedNames,
    typeFamilyHeadName,
    typeHeadName,
    declarationFirstConstructor,
  )
where

import Aihc.Parser.Syntax
  ( BinderHead,
    ClassDecl (..),
    ClassDeclItem (..),
    DataConDecl (..),
    DataDecl (..),
    DataFamilyDecl (..),
    DataFamilyInst (..),
    Decl (..),
    Extension (..),
    FieldDecl (..),
    ForeignDecl (..),
    ForeignDirection (..),
    GadtBody (..),
    IEEntityNamespace (..),
    InstanceDecl (..),
    InstanceDeclItem (..),
    Module (..),
    Name (..),
    NameType (..),
    NewtypeDecl (..),
    PatSynArgs (..),
    PatSynDecl (..),
    Type (..),
    TypeFamilyDecl (..),
    TypeSynDecl (..),
    UnqualifiedName,
    ValueDecl (..),
    binderHeadName,
    mkUnqualifiedName,
    peelTypeHead,
  )
import Aihc.Resolve.Scope.ModuleExports (moduleKey)
import Aihc.Resolve.Scope.Names (OperatorFixity (..), Scope (..), collectPatVarBinders, emptyScope, fieldOnlyName, fieldSelectorName, withUniqueOccurrences)
import Aihc.Resolve.Types
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe, maybeToList)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set
import Data.Text (Text)

-- | The top-level scope of one module. The first argument is the scope of
-- the imports of the module. It gives the record fields of each imported
-- constructor. A record wildcard in a top-level pattern binding binds one
-- name for each such field.
topLevelScope :: Scope -> Package -> [Extension] -> Module -> Scope
topLevelScope imported package extensions modu =
  topLevelScopeAmong (moduleDecls modu) imported package extensions modu

-- | The names that the declarations of a module bind, as 'topLevelScope'
-- gives them. The first argument is all the declarations of the module,
-- and the module can have only a part of them, such as the declarations
-- up to the end of a declaration group. A record field gets the same
-- selector as in the full module: a field label that a declaration of a
-- later group also declares names a selector of its own.
topLevelScopeAmong :: [Decl] -> Scope -> Package -> [Extension] -> Module -> Scope
topLevelScopeAmong allDecls imported package extensions modu =
  withUniqueOccurrences
    emptyScope
      { -- The last entry of a name wins. The entries of the selectors come
        -- after the names of the declarations.
        scopeTerms =
          List.foldl' (\terms (name, entity) -> Map.insert name entity terms) declaredTermEntities selectors,
        -- A constructor of a type data declaration is a type name. It
        -- keeps the entity of the term namespace: the type checker knows
        -- it as a promoted constructor.
        scopeTypes =
          Map.fromList
            [ (unqualifiedNameOccurrence name, qualify namespace (unqualifiedNameOccurrence name))
            | names <- declaredFacts,
              (namespace, typeNames) <- [(ResolutionNamespaceTerm, declaredTypeDataConstructors names), (ResolutionNamespaceType, declaredTypes names)],
              name <- typeNames
            ],
        -- Each data instance of a data family adds constructors to the
        -- entry of the family, so keep the constructors of all instances.
        scopeConstructors = factsWith (Map.unionWith (<>)) declaredConstructors,
        scopeRecordFields = facts declaredRecordFields,
        scopeMethods = facts declaredMethods,
        scopeAssociatedTypes = facts declaredAssociatedTypes,
        scopeFixities = Map.filterWithKey (\name _ -> Set.notMember name onlyTypes) fixities,
        scopeTypeFixities = Map.filterWithKey (\name _ -> Set.notMember name onlyTerms) fixities
      }
  where
    hasFieldSelectors = FieldSelectors `elem` extensions
    qualify namespace name = EntityGlobal (GlobalName name (packageId package) (moduleKey modu) namespace)
    declared = [(decl, declExportedNames visibleFields decl) | decl <- moduleDecls modu]
    -- Most declarations are bindings and signatures. They have only terms,
    -- thus the other parts of the scope do not examine them.
    factDecls = filter (not . declaresOnlyTerms) (moduleDecls modu)
    declaredFacts = map (declExportedNames visibleFields) factDecls
    -- Each binding and each signature of a function gives its name. The
    -- entity is the same.
    declaredTermEntities =
      List.foldl' (\terms (decl, names) -> List.foldl' addTerm terms (withoutLabels decl (declaredTerms names))) Map.empty declared
    addTerm terms name
      | Map.member occurrence terms = terms
      | otherwise = Map.insert occurrence (qualify ResolutionNamespaceTerm occurrence) terms
      where
        !occurrence = unqualifiedNameOccurrence name
    -- The facts of the last declaration win.
    facts :: (DeclExports -> Map.Map Text value) -> Map.Map Text value
    facts = factsWith (flip Map.union)
    -- Most declarations do not have a given fact. The function gets the facts of the
    -- declarations above, and then the facts of one declaration.
    factsWith :: (Map.Map Text value -> Map.Map Text value -> Map.Map Text value) -> (DeclExports -> Map.Map Text value) -> Map.Map Text value
    factsWith join select = List.foldl' add Map.empty declaredFacts
      where
        add found names
          | Map.null new = found
          | Map.null found = new
          | otherwise = join found new
          where
            !new = select names
    fixities = facts declaredFixities
    selectors
      -- A field label that two declarations of the module declare names two
      -- selectors. Each selector gets its own name, and the label names one
      -- of them. A record export or a field declaration finds each selector
      -- by its own name.
      | hasFieldSelectors =
          [ (name, qualify ResolutionNamespaceTerm selector)
          | (label, selector) <- duplicateFieldSelectorsAmong allDecls factDecls,
            name <- [selector, label]
          ]
      -- With NoFieldSelectors, a record field is not a term: its label does
      -- not name the selector. Each field gets a name of its own, and only a
      -- record update, a record export, or a field declaration finds it.
      | otherwise =
          [ (name, qualify ResolutionNamespaceTerm name)
          | (constructor, labels) <- concatMap declRecordFieldOwners factDecls,
            label <- labels,
            let name = fieldOnlyName label constructor
          ]
    -- With NoFieldSelectors, the labels of the record fields of a declaration
    -- are not terms of the module.
    withoutLabels decl names
      | hasFieldSelectors = names
      | otherwise =
          let labels = concatMap snd (declRecordFieldOwners decl)
           in filter ((`notElem` labels) . unqualifiedNameOccurrence) names
    -- A pattern binding can come before the data declaration that gives it
    -- the record fields, so collect all fields of the module first.
    visibleFields =
      imported
        { scopeRecordFields =
            Map.unions
              ( [fields | decl <- factDecls, let fields = declaredRecordFields (declExportedNames emptyScope decl)]
                  <> [scopeRecordFields imported]
              )
        }
    -- A fixity declaration gives the fixity to each entity of the module
    -- with that name. A name that the module declares only as a type gets
    -- no term fixity, and a name that it declares only as a term gets no
    -- type fixity. Thus the fixity of an imported entity of the other
    -- namespace stays.
    ownDeclared = map (declExportedNames visibleFields) allDecls
    ownTerms = Set.fromList (map unqualifiedNameOccurrence (concatMap declaredTerms ownDeclared))
    ownTypes = Set.fromList (map unqualifiedNameOccurrence (concatMap (\names -> declaredTypes names <> declaredTypeDataConstructors names) ownDeclared))
    onlyTypes = ownTypes `Set.difference` ownTerms
    onlyTerms = ownTerms `Set.difference` ownTypes

-- | The names that one declaration adds to the module scope: terms, types,
-- constructors by type, record fields by constructor, methods by class,
-- associated type families by class, and operator fixities.
data DeclExports = DeclExports
  { declaredTerms :: [UnqualifiedName],
    declaredTypes :: [UnqualifiedName],
    -- | The constructors of a type data declaration. They are also in
    -- 'declaredTerms'.
    declaredTypeDataConstructors :: [UnqualifiedName],
    -- | The constructors of each type.
    declaredConstructors :: Map.Map Text [Text],
    -- | The record fields of each constructor.
    declaredRecordFields :: Map.Map Text [Text],
    -- | The methods of each class.
    declaredMethods :: Map.Map Text [Text],
    -- | The associated type families of each class.
    declaredAssociatedTypes :: Map.Map Text [Text],
    declaredFixities :: Map.Map Text OperatorFixity
  }

declExportedNames :: Scope -> Decl -> DeclExports
declExportedNames fieldScope decl =
  case decl of
    DeclSourceSpan _ inner -> declExportedNames fieldScope inner
    DeclValue valueDecl ->
      case valueDecl of
        FunctionBind name _ -> noDeclExports {declaredTerms = [name]}
        PatternBind _ pat _ ->
          noDeclExports {declaredTerms = (map snd (collectPatVarBinders fieldScope Nothing pat))}
    DeclTypeSig names _ -> noDeclExports {declaredTerms = names}
    DeclForeign foreignDecl
      | foreignDirection foreignDecl == ForeignImport ->
          noDeclExports {declaredTerms = [foreignName foreignDecl]}
      | otherwise -> noDeclExports
    DeclFixity assoc mNamespace mPrec ops
      | mNamespace /= Just IEEntityNamespaceType ->
          noDeclExports
            { declaredFixities =
                Map.fromList [(unqualifiedNameOccurrence op, OperatorFixity assoc (fromMaybe 9 mPrec)) | op <- ops]
            }
      | otherwise -> noDeclExports
    DeclClass classDecl ->
      let className = binderHeadName (classDeclHead classDecl)
          methodNames = classDeclMethodNames (classDeclItems classDecl)
          associatedNames = classDeclAssociatedTypeNames (classDeclItems classDecl)
       in noDeclExports
            { declaredTerms = methodNames,
              declaredTypes = className : associatedNames,
              declaredMethods = Map.singleton (unqualifiedNameOccurrence className) (map unqualifiedNameOccurrence methodNames),
              declaredAssociatedTypes = Map.singleton (unqualifiedNameOccurrence className) (map unqualifiedNameOccurrence associatedNames),
              declaredFixities = classDeclFixities (classDeclItems classDecl)
            }
    DeclTypeData dataDecl ->
      (dataDeclExports (dataDeclHead dataDecl) (dataDeclConstructors dataDecl))
        { declaredTypeDataConstructors = concatMap dataConDeclConstructors (dataDeclConstructors dataDecl)
        }
    DeclData dataDecl ->
      dataDeclExports (dataDeclHead dataDecl) (dataDeclConstructors dataDecl)
    DeclNewtype newtypeDecl ->
      dataDeclExports (newtypeDeclHead newtypeDecl) (maybeToList (newtypeDeclConstructor newtypeDecl))
    DeclDataFamilyDecl familyDecl ->
      noDeclExports {declaredTypes = [binderHeadName (dataFamilyDeclHead familyDecl)]}
    DeclDataFamilyInst familyInst -> dataFamilyInstExports familyInst
    DeclTypeFamilyDecl familyDecl ->
      case typeFamilyHeadName (typeFamilyDeclHead familyDecl) of
        Just name -> noDeclExports {declaredTypes = [name]}
        Nothing -> noDeclExports
    DeclTypeSyn typeSynDecl -> noDeclExports {declaredTypes = [binderHeadName (typeSynHead typeSynDecl)]}
    DeclPatSyn patSyn ->
      let name = patSynDeclName patSyn
          fields = patSynFieldNames patSyn
       in noDeclExports {declaredTerms = name : fields, declaredRecordFields = patSynRecordFieldMap name fields}
    DeclPatSynSig names _ -> noDeclExports {declaredTerms = names}
    -- The data family instances of a class instance bind their constructors
    -- and record fields at the top level, as @data instance@ declarations do.
    DeclInstance instanceDecl ->
      foldr unionDeclExports noDeclExports (mapMaybe instanceItemDataFamilyExports (instanceDeclItems instanceDecl))
    _ -> noDeclExports

-- | Whether 'declExportedNames' gives only 'declaredTerms' for a
-- declaration, and the declaration has no record fields.
declaresOnlyTerms :: Decl -> Bool
declaresOnlyTerms decl =
  case decl of
    DeclSourceSpan _ inner -> declaresOnlyTerms inner
    DeclValue {} -> True
    DeclTypeSig {} -> True
    DeclPatSynSig {} -> True
    DeclForeign {} -> True
    DeclPragma {} -> True
    _ -> False

noDeclExports :: DeclExports
noDeclExports =
  DeclExports
    { declaredTerms = [],
      declaredTypes = [],
      declaredTypeDataConstructors = [],
      declaredConstructors = Map.empty,
      declaredRecordFields = Map.empty,
      declaredMethods = Map.empty,
      declaredAssociatedTypes = Map.empty,
      declaredFixities = Map.empty
    }

unionDeclExports :: DeclExports -> DeclExports -> DeclExports
unionDeclExports left right =
  DeclExports
    { declaredTerms = declaredTerms left <> declaredTerms right,
      declaredTypes = declaredTypes left <> declaredTypes right,
      declaredTypeDataConstructors = declaredTypeDataConstructors left <> declaredTypeDataConstructors right,
      declaredConstructors = Map.unionWith (<>) (declaredConstructors left) (declaredConstructors right),
      declaredRecordFields = Map.union (declaredRecordFields left) (declaredRecordFields right),
      declaredMethods = Map.union (declaredMethods left) (declaredMethods right),
      declaredAssociatedTypes = Map.union (declaredAssociatedTypes left) (declaredAssociatedTypes right),
      declaredFixities = Map.union (declaredFixities left) (declaredFixities right)
    }

-- | The names a data family instance inside a class instance binds.
instanceItemDataFamilyExports :: InstanceDeclItem -> Maybe DeclExports
instanceItemDataFamilyExports item =
  case item of
    InstanceItemSourceSpan _ inner -> instanceItemDataFamilyExports inner
    InstanceItemDataFamilyInst familyInst -> Just (dataFamilyInstExports familyInst)
    _ -> Nothing

-- | The field selectors of a record pattern synonym.
patSynFieldNames :: PatSynDecl -> [UnqualifiedName]
patSynFieldNames patSyn =
  case patSynDeclArgs patSyn of
    PatSynRecordArgs fields -> map (mkUnqualifiedName NameVarId) fields
    _ -> []

patSynRecordFieldMap :: UnqualifiedName -> [UnqualifiedName] -> Map.Map Text [Text]
patSynRecordFieldMap name fields
  | null fields = Map.empty
  | otherwise = Map.singleton (unqualifiedNameOccurrence name) (map unqualifiedNameOccurrence fields)

dataFamilyInstExports :: DataFamilyInst -> DeclExports
dataFamilyInstExports familyInst =
  case typeFamilyHeadName (dataFamilyInstHead familyInst) of
    Nothing -> base
    Just familyName -> base {declaredConstructors = constructorMap familyName constructorNames}
  where
    constructors = dataFamilyInstConstructors familyInst
    termNames = dataDeclTermNames constructors
    constructorNames = concatMap dataConDeclConstructors constructors
    base = noDeclExports {declaredTerms = termNames, declaredRecordFields = recordFieldMap constructors}

typeFamilyHeadName :: Type -> Maybe UnqualifiedName
typeFamilyHeadName ty = (\name -> mkUnqualifiedName (nameType name) (nameOccurrence name)) <$> typeHeadName ty

-- | The type constructor at the head of a type, as the source writes it.
typeHeadName :: Type -> Maybe Name
typeHeadName ty =
  case peelTypeHead ty of
    TCon name _ -> Just name
    TInfix _ name _ _ -> Just name
    TApp function _ -> typeHeadName function
    TTypeApp function _ -> typeHeadName function
    _ -> Nothing

dataDeclExports :: BinderHead UnqualifiedName -> [DataConDecl] -> DeclExports
dataDeclExports headBinder constructors =
  let typeName = binderHeadName headBinder
   in noDeclExports
        { declaredTerms = dataDeclTermNames constructors,
          declaredTypes = [typeName],
          declaredConstructors = constructorMap typeName (concatMap dataConDeclConstructors constructors),
          declaredRecordFields = recordFieldMap constructors
        }

constructorMap :: UnqualifiedName -> [UnqualifiedName] -> Map.Map Text [Text]
constructorMap typeName constructors =
  Map.singleton (unqualifiedNameOccurrence typeName) (map unqualifiedNameOccurrence constructors)

recordFieldMap :: [DataConDecl] -> Map.Map Text [Text]
recordFieldMap constructors =
  Map.fromList
    [ (unqualifiedNameOccurrence conName, concatMap (map unqualifiedNameOccurrence . fieldNames) fields)
    | (conName, fields) <- concatMap dataConDeclRecordFields constructors
    ]

classDeclMethodNames :: [ClassDeclItem] -> [UnqualifiedName]
classDeclMethodNames = concatMap go
  where
    go (ClassItemSourceSpan _ inner) = go inner
    go (ClassItemTypeSig names _) = names
    go (ClassItemDefaultSig name _) = [name]
    go _ = []

-- | The operator fixities that a class body declares for its methods.
classDeclFixities :: [ClassDeclItem] -> Map.Map Text OperatorFixity
classDeclFixities = Map.fromList . concatMap go
  where
    go (ClassItemSourceSpan _ inner) = go inner
    go (ClassItemFixity assoc mNamespace mPrec ops)
      | mNamespace /= Just IEEntityNamespaceType =
          [(unqualifiedNameOccurrence op, OperatorFixity assoc (fromMaybe 9 mPrec)) | op <- ops]
    go _ = []

-- | The associated type and data families that a class declares.
classDeclAssociatedTypeNames :: [ClassDeclItem] -> [UnqualifiedName]
classDeclAssociatedTypeNames = concatMap go
  where
    go (ClassItemSourceSpan _ inner) = go inner
    go (ClassItemTypeFamilyDecl familyDecl) = maybeToList (typeFamilyHeadName (typeFamilyDeclHead familyDecl))
    go (ClassItemDataFamilyDecl familyDecl) = [binderHeadName (dataFamilyDeclHead familyDecl)]
    go _ = []

-- | The term names that constructor declarations bind: the constructors
-- that the source names and their record field selectors.
dataDeclTermNames :: [DataConDecl] -> [UnqualifiedName]
dataDeclTermNames constructors =
  concatMap dataConDeclConstructors constructors
    <> concatMap (concatMap fieldNames . snd) (concatMap dataConDeclRecordFields constructors)

-- | The duplicate field labels of the second list of declarations, with
-- their selector names. A label is a duplicate when the declarations of
-- the first list declare it more than one time.
duplicateFieldSelectorsAmong :: [Decl] -> [Decl] -> [(Text, Text)]
duplicateFieldSelectorsAmong allDecls decls =
  [ (label, fieldSelectorName label constructor)
  | (constructor, labels) <- concatMap declRecordFieldOwners decls,
    label <- labels,
    MonoidMap.get label counts > 1
  ]
  where
    counts :: MonoidMap Text (Sum Int)
    counts = MonoidMap.fromList [(label, 1) | (_, labels) <- concatMap declRecordFieldOwners allDecls, label <- labels]

-- | The first constructor that a declaration names. A duplicate record
-- field takes its selector name from it.
declarationFirstConstructor :: [DataConDecl] -> Maybe Text
declarationFirstConstructor constructors =
  case concatMap dataConDeclConstructors constructors of
    first : _ -> Just (unqualifiedNameOccurrence first)
    [] -> Nothing

-- | The first constructor and the field labels of each declaration that
-- declares record fields.
declRecordFieldOwners :: Decl -> [(Text, [Text])]
declRecordFieldOwners decl =
  case decl of
    DeclSourceSpan _ inner -> declRecordFieldOwners inner
    DeclData dataDecl -> owner (dataDeclConstructors dataDecl)
    DeclNewtype newtypeDecl -> owner (maybeToList (newtypeDeclConstructor newtypeDecl))
    DeclDataFamilyInst familyInst -> owner (dataFamilyInstConstructors familyInst)
    DeclInstance instanceDecl -> concatMap instanceItemOwners (instanceDeclItems instanceDecl)
    _ -> []
  where
    instanceItemOwners item =
      case item of
        InstanceItemSourceSpan _ inner -> instanceItemOwners inner
        InstanceItemDataFamilyInst familyInst -> owner (dataFamilyInstConstructors familyInst)
        _ -> []
    owner constructors =
      case (declarationFirstConstructor constructors, labelsOf constructors) of
        (Just first, labels@(_ : _)) -> [(first, labels)]
        _ -> []
    labelsOf constructors =
      List.nub (map unqualifiedNameOccurrence (concatMap (concatMap fieldNames . snd) (concatMap dataConDeclRecordFields constructors)))

-- | The constructors that one declaration names. Built-in syntax such as
-- @(,)@, @(# | #)@ and @[]@ binds no name: a use of it resolves to
-- 'EntitySyntax' without consulting the scope, so the scope holds no
-- entry for it.
dataConDeclConstructors :: DataConDecl -> [UnqualifiedName]
dataConDeclConstructors dataConDecl =
  case dataConDecl of
    DataConSourceSpan _ inner -> dataConDeclConstructors inner
    PrefixCon _ _ name _ -> [name]
    InfixCon _ _ _ name _ -> [name]
    RecordCon _ _ name _ -> [name]
    GadtCon _ _ names _ -> names
    TupleCon {} -> []
    UnboxedSumCon {} -> []
    ListCon {} -> []

dataConDeclRecordFields :: DataConDecl -> [(UnqualifiedName, [FieldDecl])]
dataConDeclRecordFields dataConDecl =
  let go d =
        case d of
          DataConSourceSpan _ inner -> go inner
          RecordCon _ _ name fields -> [(name, fields)]
          GadtCon _ _ names (GadtRecordBody fields _) -> [(name, fields) | name <- names]
          _ -> []
   in go dataConDecl
