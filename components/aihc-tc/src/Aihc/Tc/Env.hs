{-# LANGUAGE OverloadedStrings #-}

-- | Type constructor, data constructor, class, and instance information.
--
-- The type checker state stores this information during the type check.
module Aihc.Tc.Env
  ( -- * Type constructor info
    TyConFlavor (..),
    TyConInfo (..),
    TypeSynonymInfo (..),

    -- * Datatype and constructor info
    DataTypeInfo (..),
    Role (..),
    annotatedRole,
    CType (..),
    dataTypeKey,
    DataConInfo (..),
    DataConInfoKey,
    dataConInfoKey,
    PatSynDirection (..),
    PatSynInfo (..),
    patSynKey,
    CompleteSet (..),
    DataConFieldInfo (..),
    DataConFieldUnpack (..),
    FieldRep (..),
    applySubstRep,
    repHasUnpack,
    repLeaves,
    DataConSourceForm (..),
    dataConArgTypes,

    -- * Record syntax heads
    RecordHead (..),
    dataConRecordHead,
    patSynRecordHead,

    -- * Class info
    ClassInfo (..),
    AssociatedTypeInfo (..),
    FunDep (..),
    classInfoKey,
    classFieldTypes,
    superClassPred,

    -- * Instance info
    InstanceInfo (..),
    instanceInfoKey,
    instanceClassTyCon,
    instanceIsForClass,

    -- * Instance environment
    InstanceKey,
    InstanceIndex,
    emptyInstanceIndex,
    addInstanceIndex,
    FamilyEquationIndex,
    emptyFamilyEquationIndex,
    addFamilyEquationIndex,
    equationFamily,
    InstanceEnv,
    emptyInstanceEnv,
    instanceEnvFromIndex,
    addInstanceEnv,
    instanceEnvMember,
    instanceEnvLocal,
    instanceEnvSince,
    instanceEnvForClass,
    instanceEnvForClassArguments,
    instanceEnvLocalForHead,
    instanceEnvLocalMember,

    -- * Data family instances
    DataFamilyInstanceInfo (..),
    dataFamilyAxiomKey,
    dataFamilyAxiomName,
    dataFamilyRepresentationName,

    -- * Type family equations
    TypeFamilyInstanceInfo (..),
    typeFamilyAxiomKey,
    typeFamilyAxiomName,
    typeFamilyAxiomIndex,
  )
where

import Aihc.Resolve (OperatorFixity, PackageId)
import Aihc.Tc.Types
import Control.DeepSeq (NFData)
import Data.Char (digitToInt, isDigit)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

-- | Information about a type constructor.
data TyConFlavor
  = ClassTyCon
  | DataTyCon
  | DataFamilyTyCon
  | NewtypeTyCon
  | SynonymTyCon
  | TypeFamilyTyCon
  deriving (Eq, Show, Read, Generic)

instance NFData TyConFlavor

-- | The kind scheme, the synonym, and the injectivity are lazy on
-- purpose. A consumer that reads type facts on demand, such as the
-- playground of The Lazy Reader, builds the record from an index and
-- decodes those fields when a lookup reaches them. The name, the arity,
-- the type constructor, and the flavor are what a scan of all the type
-- constructors reads, so they stay strict.
data TyConInfo = TyConInfo
  { tciName :: !Text,
    tciArity :: !Int,
    tciTyCon :: !TyCon,
    tciKindScheme :: TypeScheme,
    tciFlavor :: !TyConFlavor,
    tciTypeSynonym :: Maybe TypeSynonymInfo,
    -- | The injectivity annotation of a type family, when it declares one:
    -- the argument positions that the result determines. @type family F a b
    -- = r | r -> a@ records @Just [0]@. @Nothing@ means the family declares
    -- no injectivity, and every other flavor of type constructor uses it.
    tciInjectivity :: Maybe [Int]
  }
  deriving (Eq, Show, Read, Generic)

instance NFData TyConInfo

data TypeSynonymInfo = TypeSynonymInfo
  { tsiParams :: ![TyVarId],
    tsiBody :: !(Maybe TcType)
  }
  deriving (Eq, Show, Read, Generic)

instance NFData TypeSynonymInfo

-- | Checked information about a data or newtype declaration. This is the
-- semantic constructor layout consumed by deriving and exported through
-- module interfaces; downstream phases must not reconstruct it from syntax.
data DataTypeInfo = DataTypeInfo
  { dtiName :: !Text,
    dtiTyCon :: !TyCon,
    dtiTyVars :: ![TyVarId],
    dtiResultKind :: !TcType,
    dtiFlavor :: !TyConFlavor,
    dtiConstructors :: ![DataConInfo],
    -- | The role that a @type role@ annotation gives each parameter. An
    -- empty list or 'Nothing' means that the declaration infers the role.
    dtiAnnotatedRoles :: ![Maybe Role],
    -- | The C type the declaration's @CTYPE@ pragma names, if it has one.
    dtiCType :: !(Maybe CType),
    -- | Whether a @type data@ declaration declares the type. Its
    -- constructors are then only for types.
    dtiTypeData :: !Bool
  }
  deriving (Eq, Show, Read, Generic)

instance NFData DataTypeInfo

-- | The role of a parameter of a type constructor.
data Role
  = NominalRole
  | RepresentationalRole
  | PhantomRole
  deriving (Eq, Show, Read, Generic)

instance NFData Role

-- | The role that a @type role@ annotation gives one parameter of a data
-- type. A primitive type, as @State#@, has no constructors. Thus only its
-- annotation gives it a role other than phantom.
annotatedRole :: DataTypeInfo -> Int -> Maybe Role
annotatedRole dataType index =
  case drop index (dtiAnnotatedRoles dataType) of
    role : _ -> role
    [] -> Nothing

-- | The C type a Haskell type stands for in a @capi@ import, from the
-- @CTYPE@ pragma of its declaration: the header that declares it, when the
-- pragma names one, and the C spelling of the type.
data CType = CType
  { cTypeHeader :: !(Maybe Text),
    cTypeName :: !Text
  }
  deriving (Eq, Show, Read, Generic)

instance NFData CType

dataTypeKey :: DataTypeInfo -> GlobalName
dataTypeKey = tyConKey . dtiTyCon

-- | The source declaration form of a constructor. Stock deriving needs this
-- distinction for constructor rendering and record-specific operations.
-- An infix constructor has the fixity of its operator, because the derived
-- code of @Show@, @Read@, and @Generic@ contains that fixity. A syntax
-- constructor renders as a prefix one; the form records that no export list
-- can name it.
data DataConSourceForm
  = PrefixDataCon
  | InfixDataCon !OperatorFixity
  | RecordDataCon
  | -- | Built-in syntax such as @(,)@, @(# | #)@ or @[]@.
    SyntaxDataCon
  | UnboxedTupleDataCon
  | -- | The one-based alternative and the sum arity.
    UnboxedSumDataCon !Int !Int
  deriving (Eq, Show, Read, Generic)

instance NFData DataConSourceForm

-- | Source unpacking intent for a constructor field. This is kept separate
-- from strictness because the source syntax permits both facts to be stated.
data DataConFieldUnpack
  = NoFieldUnpack
  | UnpackField
  | NoUnpackField
  deriving (Eq, Show, Read, Generic)

instance NFData DataConFieldUnpack

-- | The heap layout of one constructor field.
--
-- The defining module decides this tree once. An importer reads the tree.
-- It does not decide the layout again. The System FC constructor takes the
-- leaves of the tree. 'RepStored' is one argument. 'RepUnpack' is one
-- product constructor, and its children are the leaves of that constructor.
-- 'RepCast' erases one newtype and then uses the inner layout.
--
-- A 'RepStored' at the top of a field layout has the type of the field.
-- The leaves of a 'RepUnpack' are 'RepStored' nodes with the leaf types.
data FieldRep
  = RepStored !TcType !Bool
  | RepUnpack !(PackageId, Text, Text) ![FieldRep]
  | RepCast !TyCon ![TcType] !FieldRep
  deriving (Eq, Show, Read, Generic)

instance NFData FieldRep

-- | The representation arguments of one field, in order.
--
-- Each entry is the argument type and its strictness. A strict argument
-- arrives in weak-head normal form.
repLeaves :: FieldRep -> [(TcType, Bool)]
repLeaves rep =
  case rep of
    RepStored ty strict -> [(ty, strict)]
    RepUnpack _ leaves -> concatMap repLeaves leaves
    RepCast _ _ inner -> repLeaves inner

-- | Whether the layout contains one unpacked product.
repHasUnpack :: FieldRep -> Bool
repHasUnpack rep =
  case rep of
    RepStored {} -> False
    RepUnpack {} -> True
    RepCast _ _ inner -> repHasUnpack inner

-- | Substitute the type variables of one layout tree.
applySubstRep :: Map Unique TcType -> FieldRep -> FieldRep
applySubstRep substitution rep =
  case rep of
    RepStored ty strict -> RepStored (applySubst substitution ty) strict
    RepUnpack key leaves -> RepUnpack key (map (applySubstRep substitution) leaves)
    RepCast tyCon arguments inner ->
      RepCast tyCon (map (applySubst substitution) arguments) (applySubstRep substitution inner)

-- | Checked type and source layout of one constructor field.
data DataConFieldInfo = DataConFieldInfo
  { dcfiLabel :: !(Maybe Text),
    dcfiType :: !TcType,
    -- | Whether the constructor forces the field. A field is strict when
    -- it has a bang, or when StrictData is on and it has no tilde.
    dcfiStrict :: !Bool,
    -- | Whether the field has a bang in the source.
    dcfiBang :: !Bool,
    -- | Whether the field has a tilde in the source.
    dcfiLazy :: !Bool,
    dcfiUnpack :: !DataConFieldUnpack,
    -- | The heap layout of this field. The defining module stores it.
    dcfiRep :: !FieldRep
  }
  deriving (Eq, Show, Read, Generic)

instance NFData DataConFieldInfo

-- | Information about a data constructor.
--
-- This is particularly important for GADT support: the universal/existential
-- split and constructor constraints are what drive implication generation
-- during case analysis.
data DataConInfo = DataConInfo
  { dciName :: !Text,
    -- | Package and module that define the constructor.
    dciOrigin :: !(PackageId, Text),
    -- | Universally quantified type variables.
    dciUnivTyVars :: ![TyVarId],
    -- | Existentially quantified type variables (GADTs).
    dciExTyVars :: ![TyVarId],
    -- | The binders that a visible type application instantiates, in
    -- order. A GADT signature can write them in another order than the
    -- term scheme has them: the scheme puts the universal variables
    -- first, as the System FC constructor binds them, and it has a
    -- universal variable for each index that is not a variable. In
    -- @NatLT :: NatRepr y -> NatComparison x (x + (y + 1))@, the
    -- binders are @x@ and @y@. 'Nothing' means the specified binders of
    -- the term scheme. A constructor in GADT syntax always has them.
    dciVisibleTyVars :: !(Maybe [TyVarId]),
    -- | Constructor constraints (given on match).
    dciTheta :: ![Pred],
    -- | Checked fields in runtime argument order.
    dciFields :: ![DataConFieldInfo],
    -- | Result type (may mention universals).
    dciResTy :: !TcType,
    dciSourceForm :: !DataConSourceForm,
    -- | Whether the declaration writes the constructor in GADT syntax, as
    -- @C :: Int -> T Int@. Template Haskell gives such a constructor the
    -- form of a GADT constructor.
    dciGadtSyntax :: !Bool
  }
  deriving (Eq, Show, Read, Generic)

instance NFData DataConInfo

dataConArgTypes :: DataConInfo -> [TcType]
dataConArgTypes = map dcfiType . dciFields

-- | Whether a pattern synonym can build values.
data PatSynDirection
  = -- | @pattern P x <- pat@
    PatSynUnidirectionalInfo
  | -- | @pattern P x = pat@
    PatSynImplicitBidirectionalInfo
  | -- | @pattern P x <- pat where P x = expr@
    PatSynExplicitBidirectionalInfo
  deriving (Eq, Show, Read, Generic)

instance NFData PatSynDirection

-- | Checked information about a pattern synonym. The scheme has the
-- shape of a constructor type: the argument types and then the scrutinee
-- type. The matcher @$mP@ and the builder @$bP@ are ordinary terms in the
-- same module.
data PatSynInfo = PatSynInfo
  { psiName :: !Text,
    -- | Package and module that define the pattern synonym.
    psiOrigin :: !(PackageId, Text),
    psiArity :: !Int,
    -- | Field labels of a record pattern synonym, in argument order. A
    -- pattern synonym declared with prefix or infix arguments has none.
    psiFields :: ![Text],
    psiDirection :: !PatSynDirection,
    -- | The constructor-like type. Its predicates are the required
    -- predicates and then the provided predicates.
    psiScheme :: !TypeScheme,
    -- | Constraints that a match requires from its context.
    psiReqTheta :: ![Pred],
    -- | Constraints that a match provides to its branch.
    psiProvTheta :: ![Pred],
    -- | One item for each @COMPLETE@ pragma of the defining module that
    -- names this pattern synonym alone. The item is the type that the
    -- pragma gives, or 'Nothing' for a pragma without a type. A match on
    -- the pattern synonym cannot fail when an item fits the scrutinee.
    psiCompleteAt :: ![Maybe Entity]
  }
  deriving (Eq, Show, Read, Generic)

instance NFData PatSynInfo

-- | One @COMPLETE@ pragma: a set of constructors and pattern synonyms that
-- matches each value.
data CompleteSet = CompleteSet
  { -- | The package and the module of the pragma.
    completeSetOrigin :: !(PackageId, Text),
    completeSetMembers :: ![Entity],
    -- | The type constructor that the pragma gives, if it gives one. The
    -- set then applies only to values of this type.
    completeSetType :: !(Maybe GlobalName)
  }
  deriving (Eq, Ord, Show, Read, Generic)

instance NFData CompleteSet

-- | The term key of a pattern synonym. The builder term of a bidirectional
-- pattern synonym has the same key.
patSynKey :: PatSynInfo -> Entity
patSynKey info =
  let (package, moduleName') = psiOrigin info
   in GlobalTerm package moduleName' (psiName info)

-- | What record syntax names: a data constructor or a record pattern
-- synonym. Both give record syntax a field order and an arity, and both
-- expand to the same positional forms, an application of the name and a
-- constructor pattern.
data RecordHead = RecordHead
  { rhName :: !Text,
    -- | Package and module that define the head.
    rhOrigin :: !(PackageId, Text),
    -- | One entry per argument, in order. A positional argument has no
    -- label, so record syntax can only leave it out.
    rhFields :: ![Maybe Text],
    -- | One entry per argument, in order. A record construction must give
    -- each strict field. It can leave out a lazy field.
    rhStrictFields :: ![Bool]
  }
  deriving (Eq, Show, Read, Generic)

instance NFData RecordHead

-- | Package, module, and constructor name.
type DataConInfoKey = (PackageId, Text, Text)

dataConInfoKey :: DataConInfo -> DataConInfoKey
dataConInfoKey info =
  let (package, moduleName) = dciOrigin info
   in (package, moduleName, dciName info)

dataConRecordHead :: DataConInfo -> RecordHead
dataConRecordHead con =
  RecordHead
    { rhName = dciName con,
      rhOrigin = dciOrigin con,
      rhFields = map dcfiLabel (dciFields con),
      rhStrictFields = map dcfiStrict (dciFields con)
    }

-- | A pattern synonym declared with prefix or infix arguments has no
-- labelled field, which still lets the empty form, @P {}@, match every
-- argument.
patSynRecordHead :: PatSynInfo -> RecordHead
patSynRecordHead info =
  RecordHead
    { rhName = psiName info,
      rhOrigin = psiOrigin info,
      rhFields =
        if null (psiFields info)
          then replicate (psiArity info) Nothing
          else map Just (psiFields info),
      rhStrictFields = replicate (psiArity info) False
    }

-- | Information about a type class.
data ClassInfo = ClassInfo
  { ciName :: !Text,
    -- | Exact checked type constructor for the class constraint.
    ciTyCon :: !TyCon,
    -- | Package and module that define the class.
    ciOrigin :: !(Maybe (Text, Text)),
    -- | Invisible kind parameters of the class.
    ciKindTyVars :: ![TyVarId],
    -- | Type parameters of the class.
    ciTyVars :: ![TyVarId],
    -- | Superclass constraint types. Keeping the full type permits a class
    -- parameter to appear in predicate position, as in @class c a => D c a@.
    ciSuperClassTypes :: ![TcType],
    -- | Method names and their types.
    ciMethods :: ![(Text, TypeScheme)],
    -- | Methods with a source-level default implementation.
    ciDefaultMethods :: ![Text],
    -- | Checked source-level default signatures. Unlike ordinary method
    -- signatures, their constraints become instance obligations when
    -- DeriveAnyClass selects the default implementation.
    ciDefaultSignatures :: ![(Text, TypeScheme)],
    -- | Associated type families that the class declares.
    ciAssociatedTypes :: ![AssociatedTypeInfo],
    -- | Functional dependencies that the class declares.
    ciFunDeps :: ![FunDep],
    -- | Type parameters with an explicit representational role. A class
    -- parameter without a role annotation is nominal, as in GHC.
    ciRepresentationalRoles :: ![Bool]
  }
  deriving (Eq, Show, Read, Generic)

instance NFData ClassInfo

-- | The predicate of a superclass under a substitution for the class
-- variables.
--
-- A superclass that the class declares as an equality is a bare proof. A
-- superclass that the class declares in a different form, such as @c1@ of
-- the constraint tuple @(c1, c2)@, is a dictionary field. When the
-- substitution makes it an equality, the field holds the dictionary of the
-- class @~@. Then the predicate is irreducible, and the proof is the
-- superclass of that dictionary.
superClassPred :: TcKinds -> Map Unique TcType -> TcType -> Maybe Pred
superClassPred kinds substitution declared =
  case constraintTypeToPred kinds substituted of
    Just EqPred {}
      | not declaredEquality -> Just (IrredPred substituted)
    other -> other
  where
    substituted = applySubst substitution declared
    declaredEquality =
      case constraintTypeToPred kinds declared of
        Just EqPred {} -> True
        _ -> False

-- | The field types of a class dictionary, in layout order: the superclass
-- dictionaries followed by the methods, under a substitution for the class
-- variables.
classFieldTypes :: ClassInfo -> Map Unique TcType -> [TcType]
classFieldTypes classInfo substitution =
  map (applySubst substitution) (ciSuperClassTypes classInfo)
    <> map (methodFieldType classInfo substitution . snd) (ciMethods classInfo)

methodFieldType :: ClassInfo -> Map Unique TcType -> TypeScheme -> TcType
methodFieldType classInfo substitution (ForAll typeVariables predicates body) =
  applySubst substitution $
    foldr TcForAllTy (applySubst renaming qualifiedBody) renamedVariables
  where
    classVariables = ciKindTyVars classInfo <> ciTyVars classInfo
    extraTypeVariables = filter (`notElem` classVariables) typeVariables
    -- 'applySubst' does not rename a binder. A class argument can mention
    -- a variable with the same unique as a method variable: a default
    -- method uses the variables of the method signature, and a given of
    -- its own class can supply them. Give each such method variable a new
    -- unique, or the class argument goes under its binder.
    capturable = Set.unions (map typeUniques (Map.elems substitution))
    firstFresh =
      1 + maximum (0 : [unique | Unique unique <- Set.toList (capturable <> typeUniques (foldr TcForAllTy qualifiedBody extraTypeVariables))])
    (renamedVariables, renaming) = renameVariables firstFresh Map.empty extraTypeVariables
    renameVariables _ current [] = ([], current)
    renameVariables next current (variable : rest)
      | tvUnique variable `Set.member` capturable =
          let renamed = copyTyVarVisibility variable (mkTyVarId (tvName variable) (Unique next) kind)
              (others, final) = renameVariables (next + 1) (Map.insert (tvUnique variable) (TcTyVar renamed) current) rest
           in (renamed : others, final)
      | otherwise =
          let (others, final) = renameVariables next current rest
           in (setTyVarKind kind variable : others, final)
      where
        kind = applySubst current (tvKind variable)
    -- Only the first predicate on the class is the class itself. A method
    -- can repeat it, as @tembed :: MonadT t => ...@ in @class MonadT t@
    -- does, and the dictionary field keeps that repetition, as the System
    -- FC dictionary constructor does.
    remainingPredicates =
      case break isClassPredicate predicates of
        (before, _ : after) -> before <> after
        (before, []) -> before
    qualifiedBody
      | null remainingPredicates = body
      | otherwise = TcQualTy remainingPredicates body
    isClassPredicate predicate =
      case predicate of
        ClassPred className _ -> tyConKey className == tyConKey (ciTyCon classInfo)
        EqPred {} -> False
        QuantifiedPred {} -> False
        IParamPred {} -> False
        IrredPred {} -> False

-- | Each unique that a type mentions, free or bound, in kinds also.
typeUniques :: TcType -> Set Unique
typeUniques ty =
  case ty of
    TcTyVar tyVar -> tyVarUniques tyVar
    TcMetaTv {} -> Set.empty
    TcArrowTy -> Set.empty
    TcTyLit {} -> Set.empty
    TcKindedTyCon _ kindArguments -> Set.unions (map typeUniques kindArguments)
    TcTyConApp _ kindArguments arguments -> Set.unions (map typeUniques (kindArguments <> arguments))
    TcFunTy argument result -> typeUniques argument <> typeUniques result
    TcForAllTy tyVar body -> tyVarUniques tyVar <> typeUniques body
    TcQualTy predicates body -> Set.unions (typeUniques body : map predUniques predicates)
    TcAppTy function argument -> typeUniques function <> typeUniques argument
  where
    tyVarUniques tyVar = Set.insert (tvUnique tyVar) (typeUniques (tvKind tyVar))
    predUniques predicate =
      case predicate of
        ClassPredApp _ classKindArguments arguments -> Set.unions (map typeUniques (classKindArguments <> arguments))
        EqPred left right -> typeUniques left <> typeUniques right
        IParamPred _ payload -> typeUniques payload
        IrredPred constraint -> typeUniques constraint
        QuantifiedPred variables antecedents consequent ->
          Set.unions (map tyVarUniques variables <> map predUniques (consequent : antecedents))

-- | A functional dependency of a class. Both sides are positions into
-- 'ciTyVars', so the dependency survives the renaming that an interface
-- round trip performs. @class C a b | a -> b@ declares @FunDep [0] [1]@.
data FunDep = FunDep
  { fdDeterminers :: ![Int],
    fdDetermined :: ![Int]
  }
  deriving (Eq, Show, Read, Generic)

instance NFData FunDep

-- | An associated type family of a class.
data AssociatedTypeInfo = AssociatedTypeInfo
  { atiTyCon :: !TyCon,
    -- | For each family parameter, the position of the class parameter
    -- that it names. @Nothing@ marks a parameter that is not a class
    -- parameter.
    atiClassParams :: ![Maybe Int],
    -- | The checked default equation, if the class declares one. Its
    -- left-hand side applies the family to distinct type variables.
    atiDefault :: !(Maybe TypeFamilyInstanceInfo)
  }
  deriving (Eq, Show, Read, Generic)

instance NFData AssociatedTypeInfo

-- | The identity of a class: the key of its type constructor. Two modules
-- can each declare a class with the same source name.
classInfoKey :: ClassInfo -> GlobalName
classInfoKey = tyConKey . ciTyCon

-- | Information about a class instance.
-- | The dictionary type, the type variables, the context, and the head
-- are lazy on purpose, as the kind scheme of 'TyConInfo' is: the instance
-- environment reads the class of every instance at the start, and a
-- consumer that reads type facts on demand decodes the rest on a lookup.
data InstanceInfo = InstanceInfo
  { -- | The class of the instance. Its key identifies the class, because two
    -- modules can each declare a class with the same source name.
    iiClass :: !TyCon,
    -- | Dictionary binding generated for this instance.
    iiDictName :: !Text,
    -- | Package and module that define the dictionary binding.
    iiDictOrigin :: !(Text, Text),
    iiDictType :: TcType,
    -- | Type variables quantified over.
    iiTyVars :: [TyVarId],
    -- | Instance context (prerequisites).
    iiContext :: [Pred],
    -- | Instance head types.
    iiHead :: [TcType],
    -- | For each head argument, the type synonym that the source gives as the
    -- full argument, as @String@ in @instance C String@. The head types have
    -- no synonyms. Only the @reify@ of Template Haskell reads this field, as
    -- it gives the head as the source writes it. The list is empty if no
    -- argument is a synonym.
    iiHeadSynonyms :: ![Maybe TyCon],
    -- | Whether the instance has the @INCOHERENT@ pragma. An incoherent
    -- instance does not stop the selection of another instance.
    iiIncoherent :: !Bool
  }
  deriving (Eq, Show, Read, Generic)

instance NFData InstanceInfo

-- | The identity of an instance: its dictionary origin and name.
type InstanceKey = ((Text, Text), Text)

instanceInfoKey :: InstanceInfo -> InstanceKey
instanceInfoKey instanceInfo = (iiDictOrigin instanceInfo, iiDictName instanceInfo)

-- | The exact class type constructor of an instance.
instanceClassTyCon :: InstanceInfo -> TyCon
instanceClassTyCon = iiClass

-- | Whether an instance belongs to the class with the given type constructor.
instanceIsForClass :: TyCon -> InstanceInfo -> Bool
instanceIsForClass classTyCon instanceInfo =
  tyConKey (iiClass instanceInfo) == tyConKey classTyCon

-- | The instances that a module group imports, by the exact class type
-- constructor.
--
-- A unit sees the instances of all units below it. Thus a unit takes the
-- index of a unit below and adds only the instances that this index does
-- not have, with 'addInstanceIndex'. The two indexes share the other parts.
type InstanceIndex = Map GlobalName IndexedInstances

-- | The imported instances of one class.
--
-- The heads are lazy: a module group uses only a few of the classes that
-- it sees.
data IndexedInstances = IndexedInstances
  { indexedAll :: !(Map InstanceKey InstanceInfo),
    indexedHeads :: InstanceHeads
  }
  deriving (Show)

-- | The instances of one class by the type constructor at the head of the
-- first argument of the instance. An instance whose first argument has no
-- such type constructor is open.
data InstanceHeads = InstanceHeads
  { headsOpen :: !(Map InstanceKey InstanceInfo),
    headsByTyCon :: !(Map GlobalName (Map InstanceKey InstanceInfo))
  }
  deriving (Show)

emptyInstanceIndex :: InstanceIndex
emptyInstanceIndex = Map.empty

-- | Add instances to an index. The index must not have the instances.
addInstanceIndex :: Map InstanceKey InstanceInfo -> InstanceIndex -> InstanceIndex
addInstanceIndex added index =
  Map.foldlWithKey' addClass index byClass
  where
    byClass =
      Map.fromListWith
        (<>)
        [ (tyConKey (iiClass info), [entry])
        | entry@(_, info) <- Map.toDescList added
        ]
    addClass classes classKey entries = Map.alter (Just . addEntries entries . fromMaybe noInstances) classKey classes
    noInstances = IndexedInstances Map.empty (InstanceHeads Map.empty Map.empty)
    addEntries entries (IndexedInstances instances heads) =
      IndexedInstances
        (Map.union instances (Map.fromDistinctAscList entries))
        (foldl' addHead heads entries)
    addHead (InstanceHeads open byTyCon) (key, info) =
      case instanceHeadTyCon info of
        Just tyCon -> InstanceHeads open (Map.insertWith (\_ -> Map.insert key info) tyCon (Map.singleton key info) byTyCon)
        Nothing -> InstanceHeads (Map.insert key info open) byTyCon

-- | The type family equations by the family of their left side. A module
-- group sees many families but reduces only a few of them, thus the
-- equations of a family are lazy.
--
-- The units share the parts of an index, as they share the parts of an
-- 'InstanceIndex'.
type FamilyEquationIndex = Map TyCon (Map TcAxiomKey TypeFamilyInstanceInfo)

emptyFamilyEquationIndex :: FamilyEquationIndex
emptyFamilyEquationIndex = Map.empty

-- | Add equations to an index, or replace the equations that have the same
-- keys. Only the families of these equations change.
addFamilyEquationIndex :: Map TcAxiomKey TypeFamilyInstanceInfo -> FamilyEquationIndex -> FamilyEquationIndex
addFamilyEquationIndex added index =
  Map.foldlWithKey' addFamily index byFamily
  where
    -- 'Map.fromListWith' puts each new entry in front. The walk goes from
    -- the last key to the first key, so each list has ascending keys.
    byFamily =
      Map.fromListWith
        (<>)
        [ (family, [entry])
        | entry@(_, info) <- Map.toDescList added,
          Just family <- [equationFamily info]
        ]
    addFamily families family entries =
      let equations = Map.fromDistinctAscList entries
       in LazyMap.insertWith (\_ known -> Map.union equations known) family equations families

-- | The family that an equation belongs to: the head of its left side.
equationFamily :: TypeFamilyInstanceInfo -> Maybe TyCon
equationFamily info =
  case tfiiLeft info of
    TcTyCon family _ -> Just family
    TcKindedTyCon family _ -> Just family
    _ -> Nothing

-- | The class instances in scope: the imported instances, and the instances
-- that the module group added.
--
-- Instance search looks only at the instances of one class, so the
-- instances are also grouped by the exact class type constructor. A search
-- gives the added instances first, the most recent first. Then it gives the
-- imported instances in the order of their keys.
data InstanceEnv = InstanceEnv
  { instanceEnvImported :: !InstanceIndex,
    instanceEnvSize :: !Int,
    -- | The instances that the module group added, most recent first.
    instanceEnvLocal :: ![InstanceInfo],
    -- | The keys of these instances.
    instanceEnvLocalKeys :: !(Set InstanceKey),
    instanceEnvByClass :: !(Map GlobalName ClassInstances)
  }
  deriving (Show)

-- | The added instances of one class, most recent first.
--
-- The instances are also grouped by the type constructor at the head of
-- the first argument of the instance. An instance whose first argument has
-- no such type constructor is open. Each grouped instance has its position
-- in the environment, so a search can give the groups in the usual order.
data ClassInstances = ClassInstances
  { classInstancesAll :: ![InstanceInfo],
    classInstancesOpen :: ![(Int, InstanceInfo)],
    classInstancesByHead :: !(Map GlobalName [(Int, InstanceInfo)])
  }
  deriving (Show)

emptyInstanceEnv :: InstanceEnv
emptyInstanceEnv = instanceEnvFromIndex emptyInstanceIndex

-- | An environment of the imported instances.
instanceEnvFromIndex :: InstanceIndex -> InstanceEnv
instanceEnvFromIndex index = InstanceEnv index 0 [] Set.empty Map.empty

addInstanceEnv :: InstanceInfo -> InstanceEnv -> InstanceEnv
addInstanceEnv instanceInfo env =
  env
    { instanceEnvSize = position + 1,
      instanceEnvLocal = instanceInfo : instanceEnvLocal env,
      instanceEnvLocalKeys = Set.insert (instanceInfoKey instanceInfo) (instanceEnvLocalKeys env),
      instanceEnvByClass = Map.alter (Just . add . fromMaybe (ClassInstances [] [] Map.empty)) (tyConKey (iiClass instanceInfo)) (instanceEnvByClass env)
    }
  where
    position = instanceEnvSize env
    entry = (position, instanceInfo)
    add instances =
      case instanceHeadTyCon instanceInfo of
        Just key ->
          instances
            { classInstancesAll = instanceInfo : classInstancesAll instances,
              classInstancesByHead = Map.insertWith (<>) key [entry] (classInstancesByHead instances)
            }
        Nothing ->
          instances
            { classInstancesAll = instanceInfo : classInstancesAll instances,
              classInstancesOpen = entry : classInstancesOpen instances
            }

-- | Whether the environment has an instance with the class and the key of
-- the given instance.
instanceEnvMember :: InstanceInfo -> InstanceEnv -> Bool
instanceEnvMember info env =
  maybe False (Map.member key . indexedAll) (Map.lookup classKey (instanceEnvImported env))
    || (instanceEnvLocalMember key env && maybe False (any ((== key) . instanceInfoKey) . classInstancesAll) (Map.lookup classKey (instanceEnvByClass env)))
  where
    key = instanceInfoKey info
    classKey = tyConKey (iiClass info)

-- | Whether the module group added an instance with the key.
instanceEnvLocalMember :: InstanceKey -> InstanceEnv -> Bool
instanceEnvLocalMember key env = Set.member key (instanceEnvLocalKeys env)

-- | The type constructor at the head of the first argument of an instance.
instanceHeadTyCon :: InstanceInfo -> Maybe GlobalName
instanceHeadTyCon info =
  case iiHead info of
    first : _ -> typeHeadTyCon first
    [] -> Nothing

-- | The type constructor at the head of a type, if the type has one.
--
-- Two types with different head type constructors do not match, and they
-- do not match after a meta variable gets a type. A function type gives
-- no head, because a type can have the function constructor in two forms.
typeHeadTyCon :: TcType -> Maybe GlobalName
typeHeadTyCon ty =
  case ty of
    TcTyConApp tyCon _ _ -> Just (tyConKey tyCon)
    TcAppTy function _ -> typeHeadTyCon function
    _ -> Nothing

-- | The instances added after a snapshot, most recent first.
-- The current environment must extend the snapshot without removal or reorder.
instanceEnvSince :: InstanceEnv -> InstanceEnv -> [InstanceInfo]
instanceEnvSince current previous =
  take (instanceEnvSize current - instanceEnvSize previous) (instanceEnvLocal current)

-- | The instances of the exact class, the added instances first.
instanceEnvForClass :: TyCon -> InstanceEnv -> [InstanceInfo]
instanceEnvForClass classTyCon env =
  maybe [] classInstancesAll (Map.lookup classKey (instanceEnvByClass env))
    <> maybe [] (Map.elems . indexedAll) (Map.lookup classKey (instanceEnvImported env))
  where
    classKey = tyConKey classTyCon

-- | The instances of the exact class that can match the arguments now or
-- after a meta variable of the arguments gets a type, in the order of
-- 'instanceEnvForClass'.
--
-- The result leaves out an instance only if the first argument of the
-- instance and the first wanted argument have different head type
-- constructors.
instanceEnvForClassArguments :: TyCon -> [TcType] -> InstanceEnv -> [InstanceInfo]
instanceEnvForClassArguments classTyCon arguments env =
  case arguments of
    first : _
      | Just key <- typeHeadTyCon first ->
          instanceEnvLocalForHead classTyCon arguments env
            <> maybe [] (importedWithHead key . indexedHeads) (Map.lookup classKey (instanceEnvImported env))
    _ -> instanceEnvForClass classTyCon env
  where
    classKey = tyConKey classTyCon
    importedWithHead key heads = Map.elems (maybe id Map.union (Map.lookup key (headsByTyCon heads)) (headsOpen heads))

-- | The part of 'instanceEnvForClassArguments' that the module group added,
-- most recent first.
instanceEnvLocalForHead :: TyCon -> [TcType] -> InstanceEnv -> [InstanceInfo]
instanceEnvLocalForHead classTyCon arguments env =
  case Map.lookup (tyConKey classTyCon) (instanceEnvByClass env) of
    Nothing -> []
    Just instances
      | first : _ <- arguments,
        Just key <- typeHeadTyCon first ->
          mergeRecent (Map.findWithDefault [] key (classInstancesByHead instances)) (classInstancesOpen instances)
      | otherwise -> classInstancesAll instances
  where
    mergeRecent left [] = map snd left
    mergeRecent [] right = map snd right
    mergeRecent left@((leftPosition, leftInstance) : leftRest) right@((rightPosition, rightInstance) : rightRest)
      | leftPosition > rightPosition = leftInstance : mergeRecent leftRest right
      | otherwise = rightInstance : mergeRecent left rightRest

-- | A checked standalone data-family instance equation. The representation
-- type and nominal axiom are compiler-internal names derived from the first
-- (globally unique) constructor of the instance.
data DataFamilyInstanceInfo = DataFamilyInstanceInfo
  { dfiiFamilyName :: !Text,
    dfiiFamilyType :: !TcType,
    dfiiTyVars :: ![TyVarId],
    dfiiRepresentationTyCon :: !TyCon,
    dfiiAxiomName :: !Text,
    dfiiConstructorNames :: ![Text],
    -- | The checked constructors, in source order. A record selector and
    -- a pattern on one of them find its fields here, as they do for a
    -- data type in 'dtiConstructors'.
    dfiiConstructors :: ![DataConInfo],
    dfiiIsNewtype :: !Bool
  }
  deriving (Eq, Show, Read, Generic)

instance NFData DataFamilyInstanceInfo

dataFamilyAxiomKey :: DataFamilyInstanceInfo -> TcAxiomKey
dataFamilyAxiomKey info =
  TcAxiomKey
    (tyConPackageId (dfiiRepresentationTyCon info))
    (tyConModuleName (dfiiRepresentationTyCon info))
    (dfiiAxiomName info)

dataFamilyRepresentationName :: Text -> Text -> Text
dataFamilyRepresentationName familyName firstConstructor =
  "$R$" <> familyName <> "$" <> firstConstructor

dataFamilyAxiomName :: Text -> Text -> Text
dataFamilyAxiomName familyName firstConstructor =
  "$ax$" <> familyName <> "$" <> firstConstructor

-- | A checked type-family equation. Fc prints this as a named axiom.
-- Do not invent equations in a later phase.
data TypeFamilyInstanceInfo = TypeFamilyInstanceInfo
  { tfiiFamilyName :: !Text,
    tfiiAxiomName :: !Text,
    tfiiOrigin :: !(PackageId, Text),
    tfiiTyVars :: ![TyVarId],
    tfiiLeft :: !TcType,
    tfiiRight :: !TcType,
    tfiiClosed :: !Bool
  }
  deriving (Eq, Show, Read, Generic)

instance NFData TypeFamilyInstanceInfo

typeFamilyAxiomKey :: TypeFamilyInstanceInfo -> TcAxiomKey
typeFamilyAxiomKey info =
  let (package, moduleName') = tfiiOrigin info
   in TcAxiomKey package moduleName' (tfiiAxiomName info)

typeFamilyAxiomName :: Text -> Int -> Text
typeFamilyAxiomName familyName index =
  "$ax$" <> familyName <> "$" <> T.pack (show index)

-- | The index that 'typeFamilyAxiomName' put at the end of an axiom name.
-- The equations of a closed family are in the order of these indices.
-- Do not sort them by the name text: @$ax$F$10@ comes before @$ax$F$9@.
-- A name without an index, as an open-family axiom has, gives 0.
typeFamilyAxiomIndex :: Text -> Int
typeFamilyAxiomIndex axiomName
  | not (T.null digits) && T.all isDigit digits = T.foldl' (\index digit -> index * 10 + digitToInt digit) 0 digits
  | otherwise = 0
  where
    -- Family reduction sorts the equations by this index on each call.
    -- Thus the function does not use 'read', which is slow.
    digits = T.takeWhileEnd (/= '$') axiomName
