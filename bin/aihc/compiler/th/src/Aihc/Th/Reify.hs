{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The facts of a name for @reify@ in a splice.
--
-- A splice asks for the facts of a name that is bound to a package and a
-- module. The compiler reads the type facts of that module, and this module
-- makes the Template Haskell @Info@ value of the name from them. The result
-- is a tree with the encoding of "Aihc.Th.Wire", and the guest decodes it
-- into the Template Haskell types.
--
-- The facts come from the type checker. This module does no type checks,
-- and it does not read the syntax of the module that declares the name.
--
-- This module gives the facts of these names:
--
-- * A data type or a newtype: @TyConI@ with @DataD@, @NewtypeD@, or
--   @TypeDataD@.
-- * A type synonym: @TyConI@ with @TySynD@.
-- * A class: @ClassI@ with @ClassD@, its method signatures, and the
--   instances of the class in the type facts that the compiler gives.
-- * A type constructor with no constructors that the compiler knows, such
--   as @Int#@: @PrimTyConI@.
-- * A data family: @FamilyI@ with @DataFamilyD@ and the instances of the
--   family that the module of the family declares.
-- * A data constructor: @DataConI@. The parent of a constructor of a data
--   family instance is the family, as in GHC.
-- * A class method: @ClassOpI@.
-- * A top-level variable: @VarI@.
--
-- A type family gives an error.
module Aihc.Th.Reify
  ( reifyInfo,
    reifyConStrictness,
    reifyRoles,
    reifyType,
    exportedFixity,
    fixityTree,
    typeTree,
  )
where

import Aihc.Parser.Syntax (FixityAssoc (..))
import Aihc.Resolve (ExportEntry (..), Exports, OperatorFixity (..), exportsEntries)
import Aihc.Resolve.Types (Entity (..), GlobalName (..), PackageId (..), ResolutionNamespace (..))
import Aihc.Tc.Env
  ( AssociatedTypeInfo (..),
    ClassInfo (..),
    DataConFieldInfo (..),
    DataConFieldUnpack (..),
    DataConInfo (..),
    DataConSourceForm (..),
    DataFamilyInstanceInfo (..),
    DataTypeInfo (..),
    FieldRep,
    FunDep (..),
    InstanceInfo (..),
    TyConFlavor (..),
    TyConInfo (..),
    TypeFamilyInstanceInfo (..),
    TypeSynonymInfo (..),
    repHasUnpack,
    repLeaves,
  )
import Aihc.Tc.Interface (TcInterface (..), tcInterfaceClasses, tcInterfaceDataFamilyInstances, tcInterfaceDataTypes, tcInterfaceInstances)
import Aihc.Tc.Roles (Role (..), RoleFacts (..), tyConRoles)
import Aihc.Tc.Types
  ( Pred (..),
    TcModuleIdentity (..),
    TcType (..),
    TyCon,
    TyLit (..),
    TyVarId (..),
    TypeScheme (..),
    Unique (..),
    globalNameModuleIdentity,
    tvKind,
    tvVisible,
    tyConArity,
    tyConKey,
    tyConModuleIdentity,
    pattern KConstraint,
    pattern KType,
  )
import Aihc.Tc.Types qualified as TcTypes
import Aihc.Th.Wire (Tree (..))
import Control.Monad (join, zipWithM)
import Data.Functor.Identity (Identity (..))
import Data.List (find, nub, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | The tree of the @Info@ of a name, from the type facts of the module
-- that declares the name. The result is an error message when the module
-- does not declare the name or when this module cannot give its facts.
reifyInfo :: TcInterface -> GlobalName -> Either Text Tree
reifyInfo interface global =
  case globalNameNamespace global of
    ResolutionNamespaceType
      -- A constructor of a @type data@ declaration is a type. GHC gives
      -- its facts as for a data constructor.
      | Just (dataType, _) <- dataConstructorWithType interface termGlobal,
        dtiTypeData dataType ->
          termInfo interface termGlobal
      | otherwise -> typeInfo interface global
    ResolutionNamespaceTerm -> termInfo interface global
    ResolutionNamespaceModule -> Left ("The compiler cannot give the facts of the module " <> globalNameText global <> ".")
  where
    termGlobal = global {globalNameNamespace = ResolutionNamespaceTerm}

-- | The type of a value or the kind of a type constructor, as a @Type@
-- tree. The kind has the quantified kind variables of the type
-- constructor, as in GHC. The type of a value is the type in its @Info@.
reifyType :: TcInterface -> GlobalName -> Either Text Tree
reifyType interface global =
  case globalNameNamespace global of
    ResolutionNamespaceType
      | Just tyCon <- Map.lookup global (tcInterfaceTyConMap interface) -> schemeTree kinds (tciKindScheme tyCon)
      | otherwise -> Left (notDeclared global)
    ResolutionNamespaceTerm -> do
      info <- termInfo interface global
      case info of
        TreeNode _ (_ : ty : _) -> Right ty
        _ -> Left ("The compiler cannot give the type of " <> globalNameText global <> ".")
    ResolutionNamespaceModule -> Left ("The name " <> globalNameText global <> " is the name of a module, so it has no type.")
  where
    kinds = interfaceKinds interface

-- | The kind of each type constructor of the type facts. A type
-- constructor that is not in the facts has no kind.
type Kinds = GlobalName -> Maybe TypeScheme

interfaceKinds :: TcInterface -> Kinds
interfaceKinds interface global = tciKindScheme <$> Map.lookup global (tcInterfaceTyConMap interface)

-- | The roles of the parameters of a type constructor, as a list of
-- @Role@ trees. The roles of a data type come from the role rules of the
-- type checker, with the data types of the interface. A class and a
-- primitive type have only nominal parameters.
reifyRoles :: TcInterface -> GlobalName -> Either Text Tree
reifyRoles interface global
  | globalNameNamespace global /= ResolutionNamespaceType = Left ("The name " <> globalNameText global <> " is not the name of a type constructor, so it has no roles.")
  | Just dataType <- Map.lookup global (tcInterfaceDataTypeMap interface) =
      Right (list (map roleTree (runIdentity (tyConRoles facts dataType))))
  | Just classInfo <- Map.lookup global (tcInterfaceClassMap interface) = Right (list (map (const (roleTree NominalRole)) (ciTyVars classInfo)))
  | Just tyCon <- Map.lookup global (tcInterfaceTyConMap interface) = Right (list (replicate (tciArity tyCon) (roleTree NominalRole)))
  | otherwise = Left (notDeclared global)
  where
    dataTypes = Map.fromList [(dtiTyCon dataType, dataType) | dataType <- tcInterfaceDataTypes interface]
    classes = Map.fromList [(ciTyCon classInfo, classInfo) | classInfo <- tcInterfaceClasses interface]
    -- A data type that is not in the interface gives no facts, and the
    -- rules then make the parameter nominal.
    facts =
      RoleFacts
        { roleFactsDataType = \constructor -> Identity (Map.lookup constructor dataTypes),
          roleFactsIsCoercible = \constructor -> Identity (TcTypes.tyConName constructor == "Coercible"),
          roleFactsClass = \constructor -> Identity (Map.lookup constructor classes)
        }
    roleTree role =
      case role of
        NominalRole -> node "NominalR" []
        RepresentationalRole -> node "RepresentationalR" []
        PhantomRole -> node "PhantomR" []

-- | The strictness that the compiler decided for each field of a data
-- constructor, as a list of @DecidedStrictness@ trees. The field layouts
-- of the type facts give the strictness. A field with an unpacked product
-- is unpacked. A different field is strict when its value is in weak-head
-- normal form, and lazy if not.
reifyConStrictness :: TcInterface -> GlobalName -> Either Text Tree
reifyConStrictness interface global
  | globalNameNamespace global /= ResolutionNamespaceTerm = Left ("The name " <> globalNameText global <> " is not the name of a data constructor.")
  | Just (_, constructor) <- dataConstructorWithType interface global = Right (list (map (decided . dcfiRep) (dciFields constructor)))
  | Just (_, constructor) <- familyConstructorWithInstance interface global = Right (list (map (decided . dcfiRep) (dciFields constructor)))
  | otherwise = Left ("The module " <> globalNameModule global <> " of the package " <> packageIdText (globalNamePackage global) <> " does not declare the data constructor " <> globalNameText global <> ".")
  where
    decided :: FieldRep -> Tree
    decided rep
      | repHasUnpack rep = node "DecidedUnpack" []
      | all snd (repLeaves rep) = node "DecidedStrict" []
      | otherwise = node "DecidedLazy" []

-- | The data type and the facts of a data constructor.
dataConstructorWithType :: TcInterface -> GlobalName -> Maybe (DataTypeInfo, DataConInfo)
dataConstructorWithType interface global =
  find
    (\(_, constructor) -> dciName constructor == globalNameText global && dciOrigin constructor == globalNameModuleIdentity global)
    [(dataType, constructor) | dataType <- tcInterfaceDataTypes interface, constructor <- dtiConstructors dataType]

-- | The data family instance and the facts of a data constructor of the
-- instance.
familyConstructorWithInstance :: TcInterface -> GlobalName -> Maybe (DataFamilyInstanceInfo, DataConInfo)
familyConstructorWithInstance interface global =
  find
    (\(_, constructor) -> dciName constructor == globalNameText global && dciOrigin constructor == globalNameModuleIdentity global)
    [(instanceInfo, constructor) | instanceInfo <- tcInterfaceDataFamilyInstances interface, constructor <- dfiiConstructors instanceInfo]

typeInfo :: TcInterface -> GlobalName -> Either Text Tree
typeInfo interface global
  | Just dataType <- Map.lookup global (tcInterfaceDataTypeMap interface),
    primitiveDataType dataType =
      Right (primitive (tyConArity (dtiTyCon dataType)))
  | Just dataType <- Map.lookup global (tcInterfaceDataTypeMap interface) = node "TyConI" . pure <$> dataDeclaration kinds dataType
  | Just classInfo <- Map.lookup global (tcInterfaceClassMap interface) = classDeclaration kinds interface global classInfo (classInstances interface global)
  | Just tyCon <- Map.lookup global (tcInterfaceTyConMap interface) =
      case (tciFlavor tyCon, tciTypeSynonym tyCon) of
        (_, Just synonym) -> node "TyConI" . pure <$> synonymDeclaration kinds global synonym
        (DataTyCon, Nothing) -> Right (primitive (tciArity tyCon))
        (NewtypeTyCon, Nothing) -> Right (primitive (tciArity tyCon))
        (DataFamilyTyCon, Nothing) -> familyInfo kinds interface global tyCon (familyInstances interface global)
        (TypeFamilyTyCon, Nothing) -> typeFamilyInfo kinds interface global tyCon (typeFamilyEquations interface global)
        (flavor, Nothing) -> Left ("The compiler cannot give the facts of " <> describe flavor <> " " <> globalNameText global <> ".")
  | otherwise = Left (notDeclared global)
  where
    kinds = interfaceKinds interface
    -- The core library declares the primitive types of GHC, such as
    -- @Int#@ and @RealWorld@, as data types with no constructors in
    -- @GHC.Prim@. GHC gives them as primitive type constructors.
    primitiveDataType dataType =
      globalNameModule global == "GHC.Prim" && null (dtiConstructors dataType)
    primitive arity =
      node "PrimTyConI" [globalNameTree "TcClsName" global, TreeInteger (fromIntegral arity), bool ("#" `T.isSuffixOf` globalNameText global)]
    describe flavor =
      case flavor of
        TypeFamilyTyCon -> "the type family"
        ClassTyCon -> "the class"
        SynonymTyCon -> "the type synonym"
        _ -> "the type"

termInfo :: TcInterface -> GlobalName -> Either Text Tree
termInfo interface global
  | Just (dataType, constructor) <- dataConstructor = do
      constructorType <- dataConstructorType kinds constructor
      Right (node "DataConI" [globalNameTree "DataName" global, constructorType, tyConName dataType])
  | Just (instanceInfo, constructor) <- familyConstructor,
    Just family <- familyTyCon instanceInfo = do
      constructorType <- dataConstructorType kinds constructor
      Right (node "DataConI" [globalNameTree "DataName" global, constructorType, tyConNameTree family])
  | Just (classInfo, scheme) <- classMethod = do
      methodType <- classMethodType kinds scheme
      Right (node "ClassOpI" [globalNameTree "VarName" global, methodType, tyConNameTree (ciTyCon classInfo)])
  | Just scheme <- Map.lookup (EntityGlobal global) (tcInterfaceTermMap interface) = do
      variableType <- schemeTree kinds scheme
      Right (node "VarI" [globalNameTree "VarName" global, variableType, node "Nothing" []])
  | otherwise = Left (notDeclared global)
  where
    kinds = interfaceKinds interface
    dataConstructor = dataConstructorWithType interface global
    familyConstructor = familyConstructorWithInstance interface global
    classMethod =
      listToMaybe
        [ (classInfo, scheme)
        | classInfo <- tcInterfaceClasses interface,
          tyConModuleIdentity (ciTyCon classInfo) == globalNameModuleIdentity global,
          (method, scheme) <- ciMethods classInfo,
          method == globalNameText global
        ]
    tyConName = tyConNameTree . dtiTyCon

notDeclared :: GlobalName -> Text
notDeclared global =
  "The module " <> globalNameModule global <> " of the package " <> packageIdText (globalNamePackage global) <> " does not declare " <> globalNameText global <> "."

-- | @DataD@, @NewtypeD@, or @TypeDataD@ of a data type. A constructor whose result type
-- is the data type applied to different type variables gets the form of a
-- Haskell 98 constructor. Its variables become the variables of the
-- declaration. A different constructor gets the form of a GADT
-- constructor.
dataDeclaration :: Kinds -> DataTypeInfo -> Either Text Tree
dataDeclaration kinds dataType = do
  constructors <- mapM (constructorTree kinds (dataTypeRenaming (dtiTyCon dataType) parameters)) (dtiConstructors dataType)
  binders <- mapM (binderTree kinds "BndrReq") parameters
  let common = [list [], tyConNameTree (dtiTyCon dataType), list binders, node "Nothing" []]
  case (dtiFlavor dataType, constructors) of
    _ | dtiTypeData dataType -> Right (node "TypeDataD" [tyConNameTree (dtiTyCon dataType), list binders, node "Nothing" [], list constructors])
    (NewtypeTyCon, [constructor]) -> Right (node "NewtypeD" (common <> [constructor, list []]))
    (NewtypeTyCon, _) -> Left "A newtype does not have one constructor."
    _ -> Right (node "DataD" (common <> [list constructors, list []]))
  where
    parameters = dtiTyVars dataType

-- | A constructor of a data type. The function gives the renaming of a
-- constructor that has the form of a Haskell 98 constructor: it replaces
-- the variables of the constructor with the variables of the declaration.
-- A constructor in GADT syntax or with no renaming gets the form of a GADT
-- constructor, as in GHC.
constructorTree :: Kinds -> (DataConInfo -> Maybe (Map (Unique, Text) TyVarId)) -> DataConInfo -> Either Text Tree
constructorTree kinds renamingOf given =
  case if dciGadtSyntax constructor then Nothing else renamingOf constructor of
    Just renaming -> do
      let fields = map (substituteField renaming) (dciFields constructor)
          theta = map (substitutePred renaming) (dciTheta constructor)
      body <- plainConstructor fields
      quantified kinds (dciExTyVars constructor) theta body
    Nothing -> do
      fields <- mapM fieldTree (dciFields constructor)
      result <- typeTree kinds (dciResTy constructor)
      let body
            | dciSourceForm constructor == RecordDataCon = node "RecGadtC" [list [name], list fields, result]
            | otherwise = node "GadtC" [list [name], list (map dropLabel fields), result]
      quantified kinds (dciUnivTyVars constructor <> dciExTyVars constructor) (dciTheta constructor) body
  where
    constructor = writtenForm given
    name = globalNameTree "DataName" (constructorGlobal constructor)
    plainConstructor fields =
      case (dciSourceForm constructor, fields) of
        (RecordDataCon, _) -> node "RecC" . (\trees -> [name, list trees]) <$> mapM fieldTree fields
        (InfixDataCon _, [left, right]) -> do
          left' <- dropLabel <$> fieldTree left
          right' <- dropLabel <$> fieldTree right
          Right (node "InfixC" [left', name, right'])
        _ -> node "NormalC" . (\trees -> [name, list (map dropLabel trees)]) <$> mapM fieldTree fields
    -- A field with a label is a @VarBangType@, and a field with no label is
    -- a @BangType@.
    fieldTree field = do
      fieldType <- typeTree kinds (dcfiType field)
      let bang = node "Bang" [unpackedness (dcfiUnpack field), strictness field]
      Right $ case dcfiLabel field of
        Just label -> node "(,,)" [globalNameTree "VarName" (labelGlobal label), bang, fieldType]
        Nothing -> node "(,)" [bang, fieldType]
    dropLabel tree =
      case tree of
        TreeNode "(,,)" [_, bang, fieldType] -> node "(,)" [bang, fieldType]
        _ -> tree
    labelGlobal label = (constructorGlobal constructor) {globalNameText = label}
    unpackedness unpack =
      case unpack of
        NoFieldUnpack -> node "NoSourceUnpackedness" []
        UnpackField -> node "SourceUnpack" []
        NoUnpackField -> node "SourceNoUnpack" []
    strictness field
      | dcfiBang field = node "SourceStrict" []
      | dcfiLazy field = node "SourceLazy" []
      | otherwise = node "NoSourceStrictness" []

-- | The instances of a data family in the type facts of a module.
familyInstances :: TcInterface -> GlobalName -> [DataFamilyInstanceInfo]
familyInstances interface global =
  [instanceInfo | instanceInfo <- tcInterfaceDataFamilyInstances interface, fmap tyConKey (familyTyCon instanceInfo) == Just global]

-- | The data family that an instance is an instance of.
familyTyCon :: DataFamilyInstanceInfo -> Maybe TyCon
familyTyCon instanceInfo =
  case dfiiFamilyType instanceInfo of
    TcTyCon tyCon _ -> Just tyCon
    _ -> Nothing

-- | @FamilyI@ of a data family. The kind of the family gives the kinds of
-- its parameters and its result kind.
familyInfo :: Kinds -> TcInterface -> GlobalName -> TyConInfo -> [DataFamilyInstanceInfo] -> Either Text Tree
familyInfo kinds interface global tyCon instances = do
  (binders, resultKind) <- familyHeadParts kinds interface tyCon
  instances' <- mapM (dataInstanceTree kinds tyCon) instances
  let declaration = node "DataFamilyD" [globalNameTree "TcClsName" global, list binders, node "Just" [resultKind]]
  Right (node "FamilyI" [declaration, list instances'])

-- | @FamilyI@ of a type family. A closed family gives its equations in
-- @ClosedTypeFamilyD@ and no instances. An open family gives
-- @OpenTypeFamilyD@ and one @TySynInstD@ for each instance. The head
-- gives the result kind and no injectivity annotation.
typeFamilyInfo :: Kinds -> TcInterface -> GlobalName -> TyConInfo -> [TypeFamilyInstanceInfo] -> Either Text Tree
typeFamilyInfo kinds interface global tyCon equations = do
  (binders, resultKind) <- familyHeadParts kinds interface tyCon
  equations' <- mapM equationTree equations
  let familyHead = node "TypeFamilyHead" [globalNameTree "TcClsName" global, list binders, node "KindSig" [resultKind], node "Nothing" []]
  if any tfiiClosed equations
    then Right (node "FamilyI" [node "ClosedTypeFamilyD" [familyHead, list equations'], list []])
    else Right (node "FamilyI" [node "OpenTypeFamilyD" [familyHead], list [node "TySynInstD" [equation] | equation <- equations']])
  where
    equationTree equation = do
      left <- typeTree kinds (tfiiLeft equation)
      right <- typeTree kinds (tfiiRight equation)
      Right (node "TySynEqn" [node "Nothing" [], left, right])

-- | The equations of a type family, in the order of their axioms. The
-- order is the order of the equations of a closed family.
typeFamilyEquations :: TcInterface -> GlobalName -> [TypeFamilyInstanceInfo]
typeFamilyEquations interface global =
  map
    snd
    ( sortOn
        fst
        [ ((tfiiOrigin equation, axiomIndex equation), equation)
        | equation <- Map.elems (tcInterfaceTypeFamilyInstanceMap interface),
          familyOf (tfiiLeft equation) == Just global
        ]
    )
  where
    familyOf left =
      case left of
        TcTyCon tyCon _ -> Just (tyConKey tyCon)
        _ -> Nothing
    axiomIndex equation =
      case reads (T.unpack (T.takeWhileEnd (/= '$') (tfiiAxiomName equation))) of
        [(index, "")] -> index :: Int
        _ -> 0

-- | The binders and the result kind of the head of a family. An associated
-- family has the variables of its class (see 'associatedHeadParts').
familyHeadParts :: Kinds -> TcInterface -> TyConInfo -> Either Text ([Tree], Tree)
familyHeadParts kinds interface tyCon =
  case parents of
    (classInfo, associated) : _ -> associatedHeadParts kinds classInfo associated tyCon
    [] -> familyHeadPartsNamed kinds (const Nothing) tyCon
  where
    parents =
      [ (classInfo, associated)
      | classInfo <- tcInterfaceClasses interface,
        associated <- ciAssociatedTypes classInfo,
        tyConKey (atiTyCon associated) == tyConKey (tciTyCon tyCon)
      ]

-- | The binders and the result kind of the head of an associated family. A
-- class variable in the head has the name of the class variable, as in GHC.
-- Thus, a substitution for the class variables also changes the family
-- head, as the @deriveVia@ of @deriving-compat@ does.
--
-- A parameter of the family can be a class parameter. The kinds can also
-- name a class parameter: the class variable @a@ is a kind variable of the
-- family in @class PEq a where type Eq (x :: a) (y :: a) :: Bool@. The
-- class variable scopes over the family, thus the variable of the family
-- with the same source name is the class variable.
associatedHeadParts :: Kinds -> ClassInfo -> AssociatedTypeInfo -> TyConInfo -> Either Text ([Tree], Tree)
associatedHeadParts kinds classInfo associated tyCon =
  familyHeadPartsNamed kinds classVariable tyCon {tciKindScheme = Scheme inferred specified predicates (TcTypes.applySubst renaming kind)}
  where
    Scheme inferred specified predicates kind = tciKindScheme tyCon
    renaming =
      Map.fromList
        [ (tvUnique variable, TcTyVar parameter)
        | variable <- inferred <> specified,
          parameter <- ciTyVars classInfo,
          tvName parameter == tvName variable
        ]
    classVariable position = do
      index <- join (lookup position (zip [1 ..] (atiClassParams associated)))
      variableName <$> lookup index (zip [0 ..] (ciTyVars classInfo))

-- | The binders and the result kind of the head of a family. The function
-- gives the name of the binder at a position, from 1. A binder with no
-- such name gets the name @t@ and its position.
familyHeadPartsNamed :: Kinds -> (Int -> Maybe Tree) -> TyConInfo -> Either Text ([Tree], Tree)
familyHeadPartsNamed kinds named tyCon = do
  let Scheme _ _ _ kind = tciKindScheme tyCon
      (parameterKinds, resultKind) = splitKind (tciArity tyCon) kind
  binders <- mapM binder (zip [1 :: Int ..] parameterKinds)
  resultKind' <- typeTree kinds resultKind
  Right (binders, resultKind')
  where
    binder (position, parameterKind) = do
      parameterKind' <- typeTree kinds parameterKind
      let name = fromMaybe (node "Name" [node "OccName" [TreeString ("t" <> T.pack (show position))], node "NameS" []]) (named position)
      Right (node "KindedTV" [name, node "BndrReq" [], parameterKind'])

-- | @DataInstD@ or @NewtypeInstD@ of a data family instance, as the
-- @reify@ of GHC gives it in @FamilyI@. The constructors get their
-- fields from the variables of the instance head.
dataInstanceTree :: Kinds -> TyConInfo -> DataFamilyInstanceInfo -> Either Text Tree
dataInstanceTree kinds family instanceInfo = do
  left <- instanceHeadTree kinds family (dfiiFamilyType instanceInfo)
  constructors <- mapM (constructorTree kinds (instanceRenaming instanceInfo)) (dfiiConstructors instanceInfo)
  let common = [list [], node "Nothing" [], left, node "Nothing" []]
  case (dfiiIsNewtype instanceInfo, constructors) of
    (True, [constructor]) -> Right (node "NewtypeInstD" (common <> [constructor, list []]))
    (True, _) -> Left "A newtype instance does not have one constructor."
    (False, _) -> Right (node "DataInstD" (common <> [list constructors, list []]))

-- | The head of a family instance, as the @reify@ of GHC gives it. An
-- argument at a parameter whose kind has a kind variable gets a kind
-- signature with its kind. Thus, the instance @Fam (a :: Type)@ of
-- @data family Fam (a :: k)@ gives @Fam (a :: Type)@ and not @Fam a@.
-- Without the signature, a library such as th-abstraction gives the kind
-- @k@ of the family to @a@.
--
-- The kind arguments of the head give the kind variables of the family.
-- When the head has no kind arguments, the kinds of the variables of the
-- head give them. An argument whose kind stays unknown gets no signature.
instanceHeadTree :: Kinds -> TyConInfo -> TcType -> Either Text Tree
instanceHeadTree kinds family ty =
  case ty of
    TcTyConApp tyCon kindArguments arguments -> do
      let substitution
            | length kindArguments == length variables = Map.fromList (zip familyVariables kindArguments)
            | otherwise = Map.fromList (concat (zipWith variableKinds parameterKinds arguments))
      arguments' <- zipWithM (annotated substitution) (map Just parameterKinds <> repeat Nothing) arguments
      head' <- typeTree kinds (TcTyCon tyCon [])
      Right (foldl (\function argument -> node "AppT" [function, argument]) head' arguments')
    _ -> typeTree kinds ty
  where
    Scheme inferred specified _ kind = tciKindScheme family
    variables = inferred <> specified
    familyVariables = map tvUnique variables
    parameterKinds = fst (splitKind (tciArity family) kind)
    -- A parameter kind that is a kind variable of the family, and a type
    -- variable argument, give the kind of the argument to that kind
    -- variable.
    variableKinds parameterKind argument =
      case (parameterKind, argument) of
        (TcTyVar kindVariable, TcTyVar variable)
          | tvUnique kindVariable `elem` familyVariables -> [(tvUnique kindVariable, tvKind variable)]
        _ -> []
    annotated substitution parameterKind argument = do
      argument' <- typeTree kinds argument
      case parameterKind of
        Just parameterKind'
          | hasFamilyVariable parameterKind',
            let argumentKind = TcTypes.applySubst substitution parameterKind',
            not (hasFamilyVariable argumentKind) -> do
              argumentKind' <- typeTree kinds argumentKind
              Right (node "SigT" [argument', argumentKind'])
        _ -> Right argument'
    hasFamilyVariable = any (`elem` familyVariables) . kindVariables
    kindVariables kind' =
      case kind' of
        TcTyVar variable -> [tvUnique variable]
        TcTyConApp _ kindArguments arguments' -> concatMap kindVariables (kindArguments <> arguments')
        TcFunTy argument result -> kindVariables argument <> kindVariables result
        TcAppTy function argument -> kindVariables function <> kindVariables argument
        _ -> []

-- | The parameter kinds and the result kind of a kind with an arity.
splitKind :: Int -> TcType -> ([TcType], TcType)
splitKind arity kind =
  case (arity, kind) of
    (0, _) -> ([], kind)
    (_, TcFunTy argument result) -> let (arguments, final) = splitKind (arity - 1) result in (argument : arguments, final)
    _ -> ([], kind)

-- | The renaming of a constructor of a data type whose result type is the
-- data type applied to different universal variables.
dataTypeRenaming :: TyCon -> [TyVarId] -> DataConInfo -> Maybe (Map (Unique, Text) TyVarId)
dataTypeRenaming dataTyCon parameters constructor =
  case dciResTy constructor of
    TcTyCon tyCon arguments
      | tyCon == dataTyCon,
        Just variables <- mapM variableOf arguments,
        length variables == length parameters,
        nub variables == variables,
        all (`elem` dciUnivTyVars constructor) variables ->
          Just (Map.fromList (zip (map identity variables) parameters))
    _ -> Nothing
  where
    variableOf argument =
      case argument of
        TcTyVar variable -> Just variable
        _ -> Nothing

-- | The renaming of a constructor of a data family instance whose result
-- type is the instance head with different variables. Each variable of
-- the result type must agree with one variable of the head.
instanceRenaming :: DataFamilyInstanceInfo -> DataConInfo -> Maybe (Map (Unique, Text) TyVarId)
instanceRenaming instanceInfo constructor = do
  pairs <- nub <$> matchVariables (dfiiFamilyType instanceInfo) (dciResTy constructor)
  let fromConstructor = map fst pairs
      fromHead = map snd pairs
  if nub fromConstructor == fromConstructor && nub fromHead == fromHead
    then Just (Map.fromList [(identity variable, headVariable) | (variable, headVariable) <- pairs])
    else Nothing

-- | The pairs of variables at the same positions of a type and of the
-- instance head, when the two types have the same form. The first
-- variable of a pair is from the type and the second is from the head.
matchVariables :: TcType -> TcType -> Maybe [(TyVarId, TyVarId)]
matchVariables instanceHead ty =
  case (instanceHead, ty) of
    (TcTyVar headVariable, TcTyVar variable) -> Just [(variable, headVariable)]
    (TcTyConApp headTyCon headKinds headArguments, TcTyConApp tyCon kinds arguments)
      | headTyCon == tyCon,
        length headKinds == length kinds,
        length headArguments == length arguments ->
          concat <$> zipWithM matchVariables (headKinds <> headArguments) (kinds <> arguments)
    (TcFunTy headArgument headResult, TcFunTy argument result) -> (<>) <$> matchVariables headArgument argument <*> matchVariables headResult result
    (TcAppTy headFunction headArgument, TcAppTy function argument) -> (<>) <$> matchVariables headFunction function <*> matchVariables headArgument argument
    _
      | instanceHead == ty -> Just []
      | otherwise -> Nothing

-- | @ForallC@ around a constructor when it has variables or a context.
quantified :: Kinds -> [TyVarId] -> [Pred] -> Tree -> Either Text Tree
quantified _ [] [] body = Right body
quantified kinds variables theta body = do
  binders <- mapM (binderTree kinds "SpecifiedSpec") variables
  context <- mapM (predTree kinds) theta
  Right (node "ForallC" [list binders, list context, body])

constructorGlobal :: DataConInfo -> GlobalName
constructorGlobal constructor =
  let TcModuleIdentity package home = dciOrigin constructor
   in GlobalName (dciName constructor) package home ResolutionNamespaceTerm

-- | The type of a data constructor:
-- @forall univ ex. theta => fields -> result@.
dataConstructorType :: Kinds -> DataConInfo -> Either Text Tree
dataConstructorType kinds given =
  let constructor = writtenForm given
   in schemeTree kinds
        ( Scheme
            []
            (dciUnivTyVars constructor <> dciExTyVars constructor)
            (dciTheta constructor)
            (foldr (TcFunTy . dcfiType) (dciResTy constructor) (dciFields constructor))
        )

-- | A constructor in the form that its declaration writes.
--
-- The type checker gives a GADT constructor a universal variable for each
-- index that is not a new variable. An equality in the context relates
-- that variable to the written index, as in
-- @AtomicGet :: forall s m a. (a ~ s) => AtomicState s m a@. GHC gives the
-- written form, @forall s m. AtomicState s m s@, and Template Haskell code
-- reads the indices from the result type. Thus the equality goes back into
-- the type. Such a variable is not one that the signature writes. Each
-- constructor in GADT syntax has 'dciVisibleTyVars'.
writtenForm :: DataConInfo -> DataConInfo
writtenForm constructor =
  case dciVisibleTyVars constructor of
    Nothing -> constructor
    Just visible
      | Map.null substitution -> constructor
      | otherwise ->
          let resultType = TcTypes.applySubst substitution (dciResTy constructor)
              variables = filter (\variable -> Map.notMember (tvUnique variable) substitution) (dciUnivTyVars constructor <> dciExTyVars constructor)
              (universals, existentials) = span' (`TcTypes.typeMentionsTyVar` resultType) variables
           in constructor
                { dciUnivTyVars = universals,
                  dciExTyVars = existentials,
                  dciTheta = map (TcTypes.applySubstPred substitution) (filter (not . refinement) (dciTheta constructor)),
                  dciFields = [field {dcfiType = TcTypes.applySubst substitution (dcfiType field)} | field <- dciFields constructor],
                  dciResTy = resultType
                }
      where
        added variable =
          variable `elem` dciUnivTyVars constructor
            && tvUnique variable `notElem` map tvUnique visible
        substitution =
          Map.fromList
            [ (tvUnique variable, index)
            | EqPred (TcTyVar variable) index <- dciTheta constructor,
              added variable,
              not (TcTypes.typeMentionsTyVar variable index)
            ]
        refinement predicate =
          case predicate of
            EqPred (TcTyVar variable) _ -> Map.member (tvUnique variable) substitution
            _ -> False
        span' keep items = (filter keep items, filter (not . keep) items)

-- | The type of a class method, with the class variables and the class
-- constraint in front of the type of its signature. The scheme of a method
-- in the type facts is the type of its selector, and it has them already.
classMethodType :: Kinds -> TypeScheme -> Either Text Tree
classMethodType = schemeTree

-- | The type of a method signature in a class declaration. The scheme of
-- the method has the class variables and the class constraint in front of
-- the type of its signature. As in GHC, this type does not have them.
-- Thus, a substitution for the free class variables changes the type, as
-- the deriveVia of deriving-compat does.
classSignatureType :: Kinds -> ClassInfo -> TypeScheme -> Either Text Tree
classSignatureType kinds classInfo (Scheme inferred specified predicates body) =
  schemeTree kinds (Scheme (filter notClassVariable inferred) (filter notClassVariable specified) (withoutClassPredicate predicates) body)
  where
    classVariables = map tvUnique (ciKindTyVars classInfo <> ciTyVars classInfo)
    notClassVariable variable = tvUnique variable `notElem` classVariables
    -- Only the first predicate on the class is the class constraint. A
    -- method signature can have the class constraint again.
    withoutClassPredicate items =
      case break isClassPredicate items of
        (before, _ : after) -> before <> after
        (before, []) -> before
    isClassPredicate predicate =
      case predicate of
        ClassPred className _ -> tyConKey className == tyConKey (ciTyCon classInfo)
        _ -> False

-- | The instances of a class in the type facts. GHC gives the instances
-- that the module of the splice can see. The facts of the imports of that
-- module have these instances.
classInstances :: TcInterface -> GlobalName -> [InstanceInfo]
classInstances interface global =
  [instanceInfo | instanceInfo <- tcInterfaceInstances interface, tyConKey (iiClass instanceInfo) == global]

classDeclaration :: Kinds -> TcInterface -> GlobalName -> ClassInfo -> [InstanceInfo] -> Either Text Tree
classDeclaration kinds interface global classInfo instances = do
  binders <- mapM (binderTree kinds "BndrReq") (ciTyVars classInfo)
  superClasses <- mapM (typeTree kinds) (ciSuperClassTypes classInfo)
  families <- mapM associatedFamily (ciAssociatedTypes classInfo)
  methods <- mapM method (ciMethods classInfo)
  instances' <- mapM (instanceTree kinds) instances
  let declaration =
        node
          "ClassD"
          [ list superClasses,
            globalNameTree "TcClsName" global,
            list binders,
            list (map funDep (ciFunDeps classInfo)),
            list (families <> methods)
          ]
  Right (node "ClassI" [declaration, list instances'])
  where
    -- An associated family, as GHC gives it in the class declaration. The
    -- default equation is not in the result.
    associatedFamily associated = do
      let familyKey = tyConKey (atiTyCon associated)
      tyCon <-
        maybe
          (Left ("The compiler does not know the associated family " <> globalNameText familyKey <> "."))
          Right
          (Map.lookup familyKey (tcInterfaceTyConMap interface))
      (familyBinders, resultKind) <- associatedHeadParts kinds classInfo associated tyCon
      case tciFlavor tyCon of
        DataFamilyTyCon -> Right (node "DataFamilyD" [globalNameTree "TcClsName" familyKey, list familyBinders, node "Just" [resultKind]])
        _ -> Right (node "OpenTypeFamilyD" [node "TypeFamilyHead" [globalNameTree "TcClsName" familyKey, list familyBinders, node "KindSig" [resultKind], node "Nothing" []]])
    method (name, scheme) = do
      methodType <- classSignatureType kinds classInfo scheme
      Right (node "SigD" [globalNameTree "VarName" global {globalNameText = name, globalNameNamespace = ResolutionNamespaceTerm}, methodType])
    funDep dependency =
      node "FunDep" [list (map parameter (fdDeterminers dependency)), list (map parameter (fdDetermined dependency))]
    parameter position = maybe (node "Name" [node "OccName" [TreeString "?"], node "NameS" []]) variableName (lookup position (zip [0 ..] (ciTyVars classInfo)))

-- | An instance as an @InstanceD@ with no declarations, as the @reify@ of
-- GHC gives it. The variables of the instance are free in its type.
instanceTree :: Kinds -> InstanceInfo -> Either Text Tree
instanceTree kinds instanceInfo = do
  context <- mapM (predTree kinds) (iiContext instanceInfo)
  instanceHead <- predTree kinds (ClassPred (iiClass instanceInfo) sourceHead)
  Right (node "InstanceD" [overlap, list context, instanceHead, list []])
  where
    -- As in GHC, the head has the type synonym that the source writes.
    sourceHead = zipWith (\ty -> maybe ty (`TcTyCon` [])) (iiHead instanceInfo) (iiHeadSynonyms instanceInfo <> repeat Nothing)
    overlap
      | iiIncoherent instanceInfo = node "Just" [node "Incoherent" []]
      | otherwise = node "Nothing" []

synonymDeclaration :: Kinds -> GlobalName -> TypeSynonymInfo -> Either Text Tree
synonymDeclaration kinds global synonym =
  case tsiBody synonym of
    Nothing -> Left ("The compiler does not know the right side of the type synonym " <> globalNameText global <> ".")
    Just body -> do
      binders <- mapM (binderTree kinds "BndrReq") (tsiParams synonym)
      right <- typeTree kinds body
      Right (node "TySynD" [globalNameTree "TcClsName" global, list binders, right])

-- | A type scheme as a type. A scheme with no variables and no context is
-- its body.
schemeTree :: Kinds -> TypeScheme -> Either Text Tree
schemeTree kinds (Scheme inferred specified predicates body)
  | null inferred && null specified && null predicates = typeTree kinds body
  | otherwise = do
      inferred' <- mapM (binderTree kinds "InferredSpec") inferred
      specified' <- mapM (binderTree kinds "SpecifiedSpec") specified
      context <- mapM (predTree kinds) predicates
      body' <- typeTree kinds body
      Right (node "ForallT" [list (inferred' <> specified'), list context, body'])

binderTree :: Kinds -> Text -> TyVarId -> Either Text Tree
binderTree kinds flag variable = do
  kind <- typeTree kinds (tvKind variable)
  Right (node "KindedTV" [variableName variable, node flag [], kind])

-- | The Template Haskell type of a type. The list type, the tuple types,
-- the function arrow, @Type@, and @Constraint@ get their special forms, as
-- the @reify@ of GHC gives them. The type facts mark no constructor as a
-- list or a tuple, so the names of the constructors tell them.
typeTree :: Kinds -> TcType -> Either Text Tree
typeTree kinds ty =
  case ty of
    KType -> Right (node "StarT" [])
    KConstraint -> Right (node "ConstraintT" [])
    TcTyVar variable -> Right (node "VarT" [variableName variable])
    TcMetaTv _ -> Left "A type in the type facts has a type variable that is not solved."
    -- When the visible arguments do not give the kind arguments, GHC gives
    -- the kind of the application in a kind signature, as in @(Any ::
    -- TYPE r)@. Each application of a poly-kinded constructor keeps its
    -- kind arguments, thus the kind scheme tells whether the arguments
    -- give them. @Proxy '[True]@ gets no signature.
    TcTyConApp tyCon kindArguments@(_ : _) arguments
      | resultOnlyKinds tyCon (length arguments),
        Just kind <- applicationKind tyCon kindArguments (length arguments) -> do
          application <- applied (constructor tyCon) arguments
          kind' <- typeTree kinds kind
          Right (node "SigT" [application, kind'])
    TcTyCon tyCon arguments -> applied (constructor tyCon) arguments
    TcKindedTyCon tyCon _ -> Right (constructor tyCon)
    TcArrowTy -> Right (node "ArrowT" [])
    TcFunTy argument result -> applied (node "ArrowT" []) [argument, result]
    TcForAllTy variable body | tvVisible variable -> do
      binder <- binderTree kinds "()" variable
      body' <- typeTree kinds body
      Right (node "ForallVisT" [list [binder], body'])
    TcForAllTy {} -> do
      let (variables, inner) = forAlls ty
          (predicates, body) = qualified inner
      binders <- mapM (binderTree kinds "SpecifiedSpec") variables
      context <- mapM (predTree kinds) predicates
      body' <- typeTree kinds body
      Right (node "ForallT" [list binders, list context, body'])
    TcQualTy predicates body -> do
      context <- mapM (predTree kinds) predicates
      body' <- typeTree kinds body
      Right (node "ForallT" [list [], list context, body'])
    TcAppTy function argument -> do
      function' <- typeTree kinds function
      argument' <- typeTree kinds argument
      Right (node "AppT" [function', argument'])
    TcTyLit literal ->
      Right . node "LitT" . pure $ case literal of
        TyLitNat number -> node "NumTyLit" [TreeInteger number]
        TyLitSymbol symbol -> node "StrTyLit" [TreeString symbol]
        TyLitChar char -> node "CharTyLit" [TreeChar char]
  where
    -- The result kind of a type constructor at these kind arguments, with
    -- this number of visible arguments.
    resultOnlyKinds tyCon arity =
      maybe False (`TcTypes.hasResultOnlyKindVariable` arity) (kinds (tyConKey tyCon))
    applicationKind tyCon kindArguments arity = do
      Scheme inferred specified _ kind <- kinds (tyConKey tyCon)
      let variables = inferred <> specified
      if length variables == length kindArguments
        then Just (snd (splitKind arity (TcTypes.applySubst (Map.fromList (zip (map tvUnique variables) kindArguments)) kind)))
        else Nothing
    applied function arguments = do
      arguments' <- mapM (typeTree kinds) arguments
      Right (foldl (\left right -> node "AppT" [left, right]) function arguments')
    constructor tyCon
      | globalNameNamespace key == ResolutionNamespaceType && globalNameText key == "[]" = node "ListT" []
      | Just arity <- tupleArity key = node "TupleT" [TreeInteger (fromIntegral arity)]
      -- GHC gives the promoted list and tuple constructors their special
      -- forms. Only the core library can declare these names.
      | globalNameNamespace key == ResolutionNamespaceTerm && globalNameText key == "[]" = node "PromotedNilT" []
      | globalNameNamespace key == ResolutionNamespaceTerm && globalNameText key == ":" = node "PromotedConsT" []
      | globalNameNamespace key == ResolutionNamespaceTerm,
        Just commas <- T.stripSuffix ")" =<< T.stripPrefix "(" (globalNameText key),
        T.all (== ',') commas =
          node "PromotedTupleT" [TreeInteger (fromIntegral (if T.null commas then 0 else T.length commas + 1))]
      | globalNameNamespace key == ResolutionNamespaceTerm = node "PromotedT" [globalNameTree "DataName" key]
      | otherwise = node "ConT" [globalNameTree "TcClsName" key]
      where
        key = tyConKey tyCon
    -- A different module can declare its own type @Unit@ or @Tuple2@.
    tupleArity key
      | globalNameNamespace key /= ResolutionNamespaceType || globalNameModule key /= "GHC.Tuple" = Nothing
      | globalNameText key == "Unit" = Just (0 :: Int)
      | Just digits <- T.stripPrefix "Tuple" (globalNameText key),
        not (T.null digits),
        T.all (`elem` ['0' .. '9']) digits,
        Just arity <- readArity digits,
        arity >= 2 =
          Just arity
      | otherwise = Nothing
    readArity digits = case reads (T.unpack digits) of
      [(arity, "")] -> Just arity
      _ -> Nothing
    forAlls current =
      case current of
        TcForAllTy variable body | not (tvVisible variable) -> let (rest, inner) = forAlls body in (variable : rest, inner)
        _ -> ([], current)
    qualified current =
      case current of
        TcQualTy predicates body -> (predicates, body)
        _ -> ([], current)

predTree :: Kinds -> Pred -> Either Text Tree
predTree kinds predicate =
  case predicate of
    ClassPred tyCon arguments -> typeTree kinds (TcTyCon tyCon arguments)
    EqPred left right -> do
      left' <- typeTree kinds left
      right' <- typeTree kinds right
      Right (node "AppT" [node "AppT" [node "EqualityT" [], left'], right'])
    QuantifiedPred variables predicates inner -> do
      binders <- mapM (binderTree kinds "SpecifiedSpec") variables
      context <- mapM (predTree kinds) predicates
      inner' <- predTree kinds inner
      Right (node "ForallT" [list binders, list context, inner'])
    IParamPred name payload -> do
      payload' <- typeTree kinds payload
      Right (node "ImplicitParamT" [TreeString (fromMaybe name (T.stripPrefix "?" name)), payload'])
    IrredPred constraint -> typeTree kinds constraint

-- | The name of a type variable. Two variables of the type facts can have
-- one text, so the name has the unique of the variable, as a name of
-- @newName@ has.
--
-- The type checker makes a name with a @$@ for a parameter that only a kind
-- gives, as in @data T :: Type -> Type@. A splice can write this name in a
-- declaration, so the @$@ goes away.
variableName :: TyVarId -> Tree
variableName (TyVarId name (Unique unique)) =
  node "Name" [node "OccName" [TreeString (T.dropWhile (== '$') name)], node "NameU" [TreeInteger (fromIntegral unique)]]

identity :: TyVarId -> (Unique, Text)
identity (TyVarId name unique) = (unique, name)

-- | Replace the variables of a constructor with the variables of its data
-- type.
substitute :: Map (Unique, Text) TyVarId -> TcType -> TcType
substitute renaming = go
  where
    go ty =
      case ty of
        TcTyVar variable -> TcTyVar (Map.findWithDefault variable (identity variable) renaming)
        TcKindedTyCon tyCon arguments -> TcKindedTyCon tyCon (map go arguments)
        TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon (map go kindArguments) (map go arguments)
        TcFunTy argument result -> TcFunTy (go argument) (go result)
        TcForAllTy variable body -> TcForAllTy variable (go body)
        TcQualTy predicates body -> TcQualTy (map (substitutePred renaming) predicates) (go body)
        TcAppTy function argument -> TcAppTy (go function) (go argument)
        _ -> ty

substitutePred :: Map (Unique, Text) TyVarId -> Pred -> Pred
substitutePred renaming predicate =
  case predicate of
    ClassPredApp tyCon classKindArguments arguments -> ClassPredApp tyCon (map go classKindArguments) (map go arguments)
    EqPred left right -> EqPred (go left) (go right)
    QuantifiedPred variables predicates inner -> QuantifiedPred variables (map (substitutePred renaming) predicates) (substitutePred renaming inner)
    IParamPred name payload -> IParamPred name (go payload)
    IrredPred constraint -> IrredPred (go constraint)
  where
    go = substitute renaming

substituteField :: Map (Unique, Text) TyVarId -> DataConFieldInfo -> DataConFieldInfo
substituteField renaming field = field {dcfiType = substitute renaming (dcfiType field)}

tyConNameTree :: TyCon -> Tree
tyConNameTree = globalNameTree "TcClsName" . tyConKey

-- | The name of a top-level entity, bound to its package and its module.
globalNameTree :: Text -> GlobalName -> Tree
globalNameTree space global =
  node
    "Name"
    [ node "OccName" [TreeString (occurrence (globalNameText global))],
      node "NameG" [node space [], node "PkgName" [TreeString (packageIdText (globalNamePackage global))], node "ModName" [TreeString (globalNameModule global)]]
    ]

  where
    -- The core library gives the constructor of an unboxed tuple the name
    -- of its type, such as @Tuple2#@. GHC gives it the name @(#,#)@.
    occurrence text
      | globalNameNamespace global == ResolutionNamespaceTerm,
        globalNameModule global == "GHC.Types",
        Just digits <- T.stripSuffix "#" =<< T.stripPrefix "Tuple" text,
        [(arity, "")] <- reads (T.unpack digits),
        arity >= (2 :: Int) =
          "(#" <> T.replicate (arity - 1) "," <> "#)"
      | otherwise = text

node :: Text -> [Tree] -> Tree
node = TreeNode

bool :: Bool -> Tree
bool value = node (if value then "True" else "False") []

-- | A list, as the guest encodes it: a chain of @(:)@ nodes.
list :: [Tree] -> Tree
list = foldr (\element rest -> node "(:)" [element, rest]) (node "[]" [])

-- | The fixity that a declaration gives to a name, from the exports of the
-- module that declares the name. A name with no fixity declaration gives
-- 'Nothing'. The exports only have the fixities of the exported names.
exportedFixity :: Exports -> GlobalName -> Maybe OperatorFixity
exportedFixity exports global =
  listToMaybe $ case globalNameNamespace global of
    ResolutionNamespaceType -> [fixity | ExportTypeFixity name fixity <- exportsEntries exports, name == globalNameText global]
    _ -> [fixity | ExportFixity name fixity <- exportsEntries exports, name == globalNameText global]

-- | The tree of the @Maybe Fixity@ reply of @reifyFixity@.
fixityTree :: Maybe OperatorFixity -> Tree
fixityTree fixity =
  case fixity of
    Nothing -> node "Nothing" []
    Just (OperatorFixity assoc precedence) ->
      node "Just" [node "Fixity" [TreeInteger (toInteger precedence), node (direction assoc) []]]
  where
    direction assoc =
      case assoc of
        Infix -> "InfixN"
        InfixL -> "InfixL"
        InfixR -> "InfixR"
