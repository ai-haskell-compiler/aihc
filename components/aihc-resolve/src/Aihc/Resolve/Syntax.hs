{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE StrictData #-}

-- | The syntax tree that name resolution gives.
--
-- This tree is a copy of the syntax tree of "Aihc.Parser.Syntax". The copy
-- has the results of name resolution as fields with explicit types:
--
-- * Each 'Name' and 'UnqualifiedName' has a 'ResolutionResult' field.
-- * The syntax terms that desugared syntax uses, such as @fromInteger@ for
--   a literal and @>>=@ for a @do@ statement, are names in the fields of
--   the nodes that use them, such as 'EInt' and 'DoBind'.
-- * The knot variables of an @mdo@ segment are in 'DoRecKnot'.
-- * The resolve errors of whole declarations, imports and items are in
--   wrapper constructors and fields such as 'DeclError'.
--
-- The tree keeps the source span wrappers and the source span fields of the
-- parser tree. A name that a Template Haskell splice binds to its
-- definition has that definition in an explicit field.
--
-- The fields are strict, as the fields of the parser tree are. Thus, the
-- resolver makes no suspended computation for the fields of a node, and a
-- node keeps a source span without a box.
--
-- Types that cannot contain a name, such as 'Literal' and 'Pragma', are the
-- types of the parser. This module exports them again.
--
-- The tree does not use the trees-that-grow idiom. Each phase that needs a
-- different tree has its own copy.
module Aihc.Resolve.Syntax
  ( -- * Resolutions
    ResolutionResult (..),
    Resolved (..),
    ResolveError (..),
    RecKnotVariables (..),

    -- * Names
    Name (..),
    UnqualifiedName (..),
    BinderName,
    OperatorName,
    mkName,
    mkUnqualifiedName,
    qualifyName,
    renderName,
    renderUnqualifiedName,

    -- * Reading resolutions
    nameResolved,
    binderResolved,
    termResolved,
    typeResolved,
    resolvedNameEntity,
    resolvedBinderEntity,
    resolvedNameOrigin,
    resolvedExactTerm,
    resolvedExactType,
    recordSelectorNames,

    -- * Modules
    Module (..),
    ModuleHead (..),
    IEBundledMember (..),
    ExportSpec (..),
    ImportDecl (..),
    ImportSpec (..),
    ImportItem (..),

    -- * Declarations
    Decl (..),
    RuleDecl (..),
    RuleBinder (..),
    MultiplicityTag (..),
    ValueDecl (..),
    Match (..),
    PatSynDir (..),
    PatSynDecl (..),
    Rhs (..),
    GuardedRhs (..),
    GuardQualifier (..),
    RecordField (..),
    LiteralMatch (..),
    OverloadedLiteralMatch (..),
    NPlusKMatch (..),
    ListMatch (..),
    LiteralSyntax (..),
    DoBindMethods (..),
    DoRecMethods (..),
    ProcChoice (..),
    ProcMethods (..),
    literalMatchNames,
    nPlusKMatchNames,
    listMatchNames,
    literalSyntaxNames,
    arithSeqMethod,
    mapArithSeqMethod,
    doBindMethodsNames,
    doRecMethodsNames,
    procMethodsNames,
    RoleAnnotation (..),
    TypeSynDecl (..),
    TypeFamilyDecl (..),
    TypeFamilyResultSig (..),
    TypeFamilyEq (..),
    DataFamilyDecl (..),
    TypeFamilyInst (..),
    DataFamilyInst (..),
    DataDecl (..),
    NewtypeDecl (..),
    DataConDecl (..),
    GadtBody (..),
    BangType (..),
    FieldDecl (..),
    DerivingClause (..),
    DerivingStrategy (..),
    StandaloneDerivingDecl (..),
    ClassDecl (..),
    ClassDeclItem (..),
    InstanceDecl (..),
    InstanceDeclItem (..),
    ForeignDecl (..),

    -- * Patterns and types
    Pattern (..),
    ForallTelescope (..),
    ArrowKind (..),
    Type (..),
    TyVarBinder (..),
    BinderHead (..),
    binderHeadName,
    binderHeadParams,
    binderHeadForm,
    instanceHeadName,
    instanceHeadTypes,
    gadtBodyResultType,
    moduleName,
    moduleExports,

    -- * Expressions
    Expr (..),
    CaseAlt (..),
    LambdaCaseAlt (..),
    DoStmt (..),
    Cmd (..),
    CompStmt (..),
    ArithSeq (..),

    -- * Wrapper peeling
    peelDeclSourceSpan,
    peelExprSourceSpan,
    peelPatternSourceSpan,
    peelTypeSourceSpan,
    peelTypeHead,
    peelDoStmtSourceSpan,
    peelDataConSourceSpan,
    peelClassDeclItemSourceSpan,
    peelInstanceDeclItemSourceSpan,
    peelGuardQualifierSourceSpan,
    peelCompStmtSourceSpan,
    peelArithSeqSourceSpan,
    peelCmdSourceSpan,

    -- * Source spans of the parser tree
    noSourceSpan,
    peelLiteralSourceSpan,

    -- * Literals
    primitiveLiteralTypeName,
    primitiveFloatTypeName,
    primitiveNumericTypeName,
    pattern SourceSpan,

    -- * Types of the parser tree
    ArrAppType (..),
    BuiltinCon (..),
    CallConv (..),
    DoFlavor (..),
    Extension (..),
    ExtensionSetting (..),
    FixityAssoc (..),
    FloatType (..),
    FloatValue (..),
    ForallVis (..),
    ForeignDirection (..),
    ForeignEntitySpec (..),
    ForeignSafety (..),
    FunctionalDependency (..),
    IEBundledNamespace (..),
    IEEntityNamespace (..),
    ImportLevel (..),
    InstanceOverlapPragma (..),
    Literal (..),
    MatchHeadForm (..),
    NameType (..),
    NumericType (..),
    PatSynArgs (..),
    Pragma (..),
    PragmaType (..),
    PragmaUnpackKind (..),
    Role (..),
    RuleActivation (..),
    SourceSpan,
    TupleFlavor (..),
    TyVarBSpecificity (..),
    TyVarBVisibility (..),
    TypeFamilyInjectivity (..),
    TypeHeadForm (..),
    TypeLiteral (..),
    TypePromotion (..),
    TypeSyntaxForm (..),
  )
where

import Aihc.Parser.Instances.Generic ()
import Aihc.Parser.Instances.NFData ()
import Aihc.Parser.Syntax
  ( ArrAppType (..),
    BuiltinCon (..),
    CallConv (..),
    DoFlavor (..),
    Extension (..),
    ExtensionSetting (..),
    FixityAssoc (..),
    FloatType (..),
    FloatValue (..),
    ForallVis (..),
    ForeignDirection (..),
    ForeignEntitySpec (..),
    ForeignSafety (..),
    FunctionalDependency (..),
    IEBundledNamespace (..),
    IEEntityNamespace (..),
    ImportLevel (..),
    InstanceOverlapPragma (..),
    Literal (..),
    MatchHeadForm (..),
    NameType (..),
    NumericType (..),
    PatSynArgs (..),
    Pragma (..),
    PragmaType (..),
    PragmaUnpackKind (..),
    Role (..),
    RuleActivation (..),
    SourceSpan,
    TupleFlavor (..),
    TyVarBSpecificity (..),
    TyVarBVisibility (..),
    TypeFamilyInjectivity (..),
    TypeHeadForm (..),
    TypeLiteral (..),
    TypePromotion (..),
    TypeSyntaxForm (..),
    noSourceSpan,
    peelLiteralSourceSpan,
    pattern SourceSpan,
  )
import Aihc.Resolve.Types
  ( Entity (..),
    GlobalName (..),
    PackageId,
    RecKnotVariables (..),
    ResolutionNamespace (..),
    ResolutionResult (..),
    ResolveError (..),
    Resolved (..),
    exactInNamespace,
    resolvedOf,
  )
import Control.DeepSeq (NFData (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import GHC.Generics (Generic)

type BinderName = UnqualifiedName

type OperatorName = UnqualifiedName

-- | A name with no source span, no exact definition and no resolution.
mkName :: Maybe Text -> NameType -> Text -> Name
mkName qualifier ty txt = Name qualifier ty txt noSourceSpan Nothing Nothing

-- | An unqualified name with no source span, no exact definition and no
-- resolution.
mkUnqualifiedName :: NameType -> Text -> UnqualifiedName
mkUnqualifiedName ty txt = UnqualifiedName ty txt noSourceSpan Nothing Nothing

-- | A qualified name from an unqualified name. The name keeps its
-- source span, its exact definition and its resolution.
qualifyName :: Maybe Text -> UnqualifiedName -> Name
qualifyName qualifier name =
  Name qualifier (unqualifiedNameType name) (unqualifiedNameText name) (unqualifiedNameSourceSpan name) (unqualifiedNameExact name) (unqualifiedNameResolution name)

-- | The successful resolution of a name occurrence, in any namespace.
nameResolved :: Name -> Maybe Resolved
nameResolved name = resolvedOf =<< nameResolution name

-- | The successful resolution of a binder, whatever namespace it binds in.
binderResolved :: UnqualifiedName -> Maybe Resolved
binderResolved name = resolvedOf =<< unqualifiedNameResolution name

-- | The term resolution of a name occurrence.
termResolved :: Name -> Maybe Resolved
termResolved name =
  case nameResolved name of
    Just annotation | resolutionNamespace annotation == ResolutionNamespaceTerm -> Just annotation
    _ -> Nothing

-- | The type resolution of a name occurrence. A promoted data constructor
-- at the type level resolves in the term namespace, so this is any
-- resolution that is not of a module.
typeResolved :: Name -> Maybe Resolved
typeResolved name =
  case nameResolved name of
    Just annotation | resolutionNamespace annotation /= ResolutionNamespaceModule -> Just annotation
    _ -> Nothing

-- | The entity that a name occurrence stands for, in any namespace.
resolvedNameEntity :: Name -> Maybe Entity
resolvedNameEntity = fmap resolutionTarget . nameResolved

-- | The entity that a binder defines.
resolvedBinderEntity :: UnqualifiedName -> Maybe Entity
resolvedBinderEntity = fmap resolutionTarget . binderResolved

-- | The package and the module that define the top-level entity a name
-- occurrence stands for. A local binder or built-in syntax gives 'Nothing'.
resolvedNameOrigin :: Name -> Maybe (PackageId, Text)
resolvedNameOrigin name =
  case resolvedNameEntity name of
    Just (EntityGlobal global) -> Just (globalNamePackage global, globalNameModule global)
    _ -> Nothing

-- | The term that an exact mark on a name occurrence gives, if the name
-- has a mark. A Template Haskell splice gives such marks.
resolvedExactTerm :: Name -> Maybe GlobalName
resolvedExactTerm name = exactInNamespace ResolutionNamespaceTerm (nameExact name)

-- | The type that an exact mark on a name occurrence gives, if the name
-- has a mark.
resolvedExactType :: Name -> Maybe GlobalName
resolvedExactType name = exactInNamespace ResolutionNamespaceType (nameExact name)

-- | The selector name of each record field label of one declaration. A
-- duplicate record field has a selector with its own name, which the
-- resolver puts on the field binder. Any other label is its own selector
-- name.
recordSelectorNames :: [DataConDecl] -> Map.Map Text Text
recordSelectorNames constructors =
  Map.fromList
    [ (unqualifiedNameText name, selector)
    | constructor <- constructors,
      fields <- recordFields constructor,
      field <- fields,
      name <- fieldNames field,
      let selector =
            case resolvedBinderEntity name of
              Just (EntityGlobal global) -> globalNameText global
              _ -> unqualifiedNameText name
    ]
  where
    recordFields constructor =
      case peelDataConSourceSpan constructor of
        RecordCon _ _ _ fields -> [fields]
        GadtCon _ _ _ (GadtRecordBody fields _) -> [fields]
        _ -> []

-- | The name as the source writes it, with its qualifier.
renderName :: Name -> Text
renderName name =
  case nameQualifier name of
    Just qualifier -> qualifier <> "." <> nameText name
    Nothing -> nameText name

renderUnqualifiedName :: UnqualifiedName -> Text
renderUnqualifiedName = unqualifiedNameText

binderHeadName :: BinderHead name -> name
binderHeadName head' =
  case head' of
    PrefixBinderHead name _ -> name
    InfixBinderHead _ name _ _ -> name

binderHeadParams :: BinderHead name -> [TyVarBinder]
binderHeadParams head' =
  case head' of
    PrefixBinderHead _ params -> params
    InfixBinderHead lhs _ rhs tailParams -> lhs : rhs : tailParams

binderHeadForm :: BinderHead name -> TypeHeadForm
binderHeadForm head' =
  case head' of
    PrefixBinderHead {} -> TypeHeadPrefix
    InfixBinderHead {} -> TypeHeadInfix

-- | The class name of an instance head: the leftmost atom of the
-- application spine, under parentheses and wrappers.
instanceHeadName :: Type -> Maybe Name
instanceHeadName ty =
  case ty of
    TSourceSpan _ inner -> instanceHeadName inner
    TApp fun _ -> instanceHeadName fun
    TTypeApp fun _ -> instanceHeadName fun
    TParen inner -> instanceHeadName inner
    TCon name _ -> Just name
    TInfix _ name _ _ -> Just name
    _ -> Nothing

-- | The type arguments of an instance head.
instanceHeadTypes :: Type -> [Type]
instanceHeadTypes = go []
  where
    go acc ty =
      case ty of
        TSourceSpan _ inner -> go acc inner
        TApp fun arg -> go (arg : acc) fun
        TTypeApp fun _ -> go acc fun
        TParen inner -> go acc inner
        TInfix lhs _ _ rhs -> [lhs, rhs]
        _ -> acc

gadtBodyResultType :: GadtBody -> Type
gadtBodyResultType body =
  case body of
    GadtPrefixBody _ ty -> ty
    GadtRecordBody _ ty -> ty

moduleName :: Module -> Maybe Text
moduleName modu = moduleHeadName <$> moduleHead modu

moduleExports :: Module -> Maybe [ExportSpec]
moduleExports modu = moduleHeadExports =<< moduleHead modu

-- | Remove the annotation and error wrappers of a declaration.
peelDeclSourceSpan :: Decl -> Decl
peelDeclSourceSpan decl =
  case decl of
    DeclSourceSpan _ inner -> peelDeclSourceSpan inner
    DeclError _ inner -> peelDeclSourceSpan inner
    _ -> decl

-- | Remove the annotation wrappers of an expression.
peelExprSourceSpan :: Expr -> Expr
peelExprSourceSpan expr =
  case expr of
    ESourceSpan _ inner -> peelExprSourceSpan inner
    _ -> expr

-- | Remove the annotation wrappers of a pattern.
peelPatternSourceSpan :: Pattern -> Pattern
peelPatternSourceSpan pat =
  case pat of
    PSourceSpan _ inner -> peelPatternSourceSpan inner
    _ -> pat

-- | Remove the annotation wrappers of a type.
peelTypeSourceSpan :: Type -> Type
peelTypeSourceSpan ty =
  case ty of
    TSourceSpan _ inner -> peelTypeSourceSpan inner
    _ -> ty

-- | Remove the wrappers of a type, and its parentheses.
peelTypeHead :: Type -> Type
peelTypeHead ty =
  case ty of
    TSourceSpan _ inner -> peelTypeHead inner
    TParen inner -> peelTypeHead inner
    _ -> ty

-- | Remove the annotation wrappers of a constructor.
peelDataConSourceSpan :: DataConDecl -> DataConDecl
peelDataConSourceSpan decl =
  case decl of
    DataConSourceSpan _ inner -> peelDataConSourceSpan inner
    _ -> decl

-- | Remove the annotation and error wrappers of a class item.
peelClassDeclItemSourceSpan :: ClassDeclItem -> ClassDeclItem
peelClassDeclItemSourceSpan item =
  case item of
    ClassItemSourceSpan _ inner -> peelClassDeclItemSourceSpan inner
    ClassItemError _ inner -> peelClassDeclItemSourceSpan inner
    _ -> item

-- | Remove the annotation and error wrappers of an instance item.
peelInstanceDeclItemSourceSpan :: InstanceDeclItem -> InstanceDeclItem
peelInstanceDeclItemSourceSpan item =
  case item of
    InstanceItemSourceSpan _ inner -> peelInstanceDeclItemSourceSpan inner
    InstanceItemError _ inner -> peelInstanceDeclItemSourceSpan inner
    _ -> item

peelGuardQualifierSourceSpan :: GuardQualifier -> GuardQualifier
peelGuardQualifierSourceSpan qualifier =
  case qualifier of
    GuardSourceSpan _ inner -> peelGuardQualifierSourceSpan inner
    _ -> qualifier

peelCompStmtSourceSpan :: CompStmt -> CompStmt
peelCompStmtSourceSpan stmt =
  case stmt of
    CompSourceSpan _ inner -> peelCompStmtSourceSpan inner
    _ -> stmt

-- | Remove the annotation wrappers of a sequence.
peelArithSeqSourceSpan :: ArithSeq -> ArithSeq
peelArithSeqSourceSpan arithSeq =
  case arithSeq of
    ArithSeqSourceSpan _ inner -> peelArithSeqSourceSpan inner
    _ -> arithSeq

peelCmdSourceSpan :: Cmd -> Cmd
peelCmdSourceSpan cmd =
  case cmd of
    CmdSourceSpan _ inner -> peelCmdSourceSpan inner
    _ -> cmd

-- | Remove the annotation, resolution and knot wrappers of a statement.
peelDoStmtSourceSpan :: DoStmt body -> DoStmt body
peelDoStmtSourceSpan stmt =
  case stmt of
    DoSourceSpan _ inner -> peelDoStmtSourceSpan inner
    DoRecKnot _ inner -> peelDoStmtSourceSpan inner
    _ -> stmt

-- | A qualified or unqualified name with type information.
--
-- The 'nameQualifier' is the module path (e.g., \"Data.List\"), and
-- 'nameText' is the local name (e.g., \"map\"). For unqualified names,
-- 'nameQualifier' is 'Nothing'. Example: @Data.List.map@.
data Name = Name
  { -- | Module qualifier (e.g., @\"Data.List\"@ for @Data.List.map@)
    nameQualifier :: Maybe Text,
    -- | Whether this is a variable, constructor, or operator
    nameType :: NameType,
    -- | The local name (e.g., @\"map\"@, @\".+.\"@)
    nameText :: Text,
    -- | Source span of this name occurrence.
    nameSourceSpan :: SourceSpan,
    -- | The top-level definition that a Template Haskell splice binds the
    -- name to. The resolver gives the name this definition and does not
    -- look in the scope.
    nameExact :: Maybe GlobalName,
    -- | What the resolver found for this occurrence. 'Nothing' when the
    -- resolver does not resolve a name in this position.
    nameResolution :: Maybe ResolutionResult
  }
  deriving (Eq, Show, Generic)

-- | An unqualified identifier or operator.
-- Examples: @map@, @Just@, @:+:@.
data UnqualifiedName = UnqualifiedName
  { unqualifiedNameType :: NameType,
    unqualifiedNameText :: Text,
    unqualifiedNameSourceSpan :: SourceSpan,
    -- | The top-level definition that a Template Haskell splice binds the
    -- binder to.
    unqualifiedNameExact :: Maybe GlobalName,
    -- | What the resolver found for this binder or occurrence. 'Nothing'
    -- when the resolver does not resolve a name in this position.
    unqualifiedNameResolution :: Maybe ResolutionResult
  }
  deriving (Eq, Show, Generic)

-- | A whole Haskell module.
-- Example: @module M (x) where import Data.List; x = 1@.
data Module = Module
  { moduleSourceSpan :: SourceSpan,
    moduleHead :: Maybe ModuleHead,
    moduleLanguagePragmas :: [ExtensionSetting],
    moduleImports :: [ImportDecl],
    moduleDecls :: [Decl]
  }
  deriving (Eq, Show, Generic)

-- | The optional @module ... where@ header.
-- Example: @module M (x, type T) where@.
data ModuleHead = ModuleHead
  { moduleHeadSourceSpan :: SourceSpan,
    moduleHeadName :: Text,
    moduleHeadWarningPragma :: Maybe Pragma,
    moduleHeadExports :: Maybe [ExportSpec],
    -- | The errors of the module as a whole. An example is a name that
    -- the boot file of the module exports, but the module does not.
    moduleHeadErrors :: [ResolveError]
  }
  deriving (Eq, Show, Generic)

-- | A member bundled with a parent import or export.
-- Example: @Just@ in @Maybe(Just, Nothing)@.
data IEBundledMember = IEBundledMember
  { ieBundledMemberNamespace :: Maybe IEBundledNamespace,
    ieBundledMemberName :: Name
  }
  deriving (Eq, Show, Generic)

-- | One item in a module export list.
data ExportSpec
  = -- | @module Data.List@
    ExportModule (Maybe Pragma) Text
  | -- | @map@ or @type T@
    ExportVar (Maybe Pragma) (Maybe IEEntityNamespace) Name
  | -- | @Maybe@
    ExportAbs (Maybe Pragma) (Maybe IEEntityNamespace) Name
  | -- | @Maybe(..)@
    ExportAll (Maybe Pragma) (Maybe IEEntityNamespace) Name
  | -- | @Maybe(Just, Nothing)@
    ExportWith (Maybe Pragma) (Maybe IEEntityNamespace) Name [IEBundledMember]
  | -- | @Maybe(Just, .., Nothing)@
    ExportWithAll (Maybe Pragma) (Maybe IEEntityNamespace) Name Int [IEBundledMember]
  | -- | Source span of the whole export item.
    ExportSourceSpan SourceSpan ExportSpec
  deriving (Eq, Show, Generic)

-- | A module import declaration.
-- Example: @import qualified Data.Map as Map hiding (lookup)@.
data ImportDecl = ImportDecl
  { importDeclSourceSpan :: SourceSpan,
    -- | The error when the imported module is not found or is ambiguous.
    importDeclError :: Maybe ResolveError,
    importDeclLevel :: Maybe ImportLevel,
    importDeclPackage :: Maybe Text,
    importDeclSourcePragma :: Maybe Pragma,
    importDeclSafe :: Bool,
    importDeclQualified :: Bool,
    importDeclQualifiedPost :: Bool,
    importDeclModule :: Text,
    importDeclAs :: Maybe Text,
    importDeclSpec :: Maybe ImportSpec
  }
  deriving (Eq, Show, Generic)

-- | An optional import list or hiding list.
-- Examples: @(map, foldr)@ and @hiding (map)@.
data ImportSpec = ImportSpec
  { importSpecSourceSpan :: SourceSpan,
    importSpecHiding :: Bool,
    importSpecItems :: [ImportItem]
  }
  deriving (Eq, Show, Generic)

-- | One item in an import list.
data ImportItem
  = -- | @map@ or @type T@
    ImportItemVar (Maybe IEEntityNamespace) UnqualifiedName
  | -- | @Maybe@
    ImportItemAbs (Maybe IEEntityNamespace) UnqualifiedName
  | -- | @Maybe(..)@
    ImportItemAll (Maybe IEEntityNamespace) UnqualifiedName
  | -- | @Maybe(Just, Nothing)@
    ImportItemWith (Maybe IEEntityNamespace) UnqualifiedName [IEBundledMember]
  | -- | @Maybe(Just, .., Nothing)@
    ImportItemAllWith (Maybe IEEntityNamespace) UnqualifiedName Int [IEBundledMember]
  | -- | Source span of the whole import item.
    ImportSourceSpan SourceSpan ImportItem
  | -- | The item names something that the module does not export.
    ImportItemError ResolveError ImportItem
  deriving (Eq, Show, Generic)

-- | A top-level declaration.
data Decl
  = -- | Source span of the whole declaration.
    DeclSourceSpan SourceSpan Decl
  | -- | A resolve error for the whole declaration.
    DeclError ResolveError Decl
  | -- | @f x = x@ or @x = 1@
    DeclValue ValueDecl
  | -- | @?x = e@ in a @let@ or @where@ group
    DeclImplicitParam Text Expr (Maybe [Decl])
  | -- | @f, g :: Int -> Int@
    DeclTypeSig [BinderName] Type
  | -- | @pattern P x = Just x@
    DeclPatSyn PatSynDecl
  | -- | @pattern P :: a -> Maybe a@
    DeclPatSynSig [BinderName] Type
  | -- | @type T :: Type -> Type@
    DeclStandaloneKindSig BinderName Type
  | -- | @infixr 5 :+:@
    DeclFixity FixityAssoc (Maybe IEEntityNamespace) (Maybe Int) [OperatorName]
  | -- | @type role T nominal representational@
    DeclRoleAnnotation RoleAnnotation
  | -- | @type Pair a = (a, a)@
    DeclTypeSyn TypeSynDecl
  | -- | @type data Nat = Z | S Nat@
    DeclTypeData DataDecl
  | -- | @data Maybe a = Nothing | Just a@
    DeclData DataDecl
  | -- | @newtype Identity a = Identity a@
    DeclNewtype NewtypeDecl
  | -- | @class Functor f where fmap :: (a -> b) -> f a -> f b@
    DeclClass ClassDecl
  | -- | @instance Show a => Show [a] where ...@
    DeclInstance InstanceDecl
  | -- | @deriving stock instance Show a => Show (T a)@
    DeclStandaloneDeriving StandaloneDerivingDecl
  | -- | @default (Integer, Double)@
    DeclDefault [Type]
  | -- | @$decl@ or @$(decl)@
    DeclSplice Expr
  | -- | @foreign import ccall "puts" puts :: CString -> IO CInt@
    DeclForeign ForeignDecl
  | -- | @type family F a :: Type@
    DeclTypeFamilyDecl TypeFamilyDecl
  | -- | @data family DF a@
    DeclDataFamilyDecl DataFamilyDecl
  | -- | @type instance F Int = Bool@
    DeclTypeFamilyInst TypeFamilyInst
  | -- | @data instance DF Int = DFInt@
    DeclDataFamilyInst DataFamilyInst
  | -- | A standalone pragma declaration such as @{-# INLINE f #-}@.
    DeclPragma Pragma
  | -- | @{-# RULES "map/map" forall f g xs. map f (map g xs) = map (f . g) xs #-}@
    DeclRules [RuleDecl]
  | -- | @{-# COMPLETE P, Q :: T #-}@: the constructors and pattern
    -- synonyms of one complete set, and the type of the set if the pragma
    -- gives one.
    DeclComplete [Name] (Maybe Name)
  deriving (Eq, Show, Generic)

-- | One rewrite rule of a @RULES@ pragma.
-- Example: @"map/map" [2] forall f g xs. map f (map g xs) = map (f . g) xs@.
data RuleDecl = RuleDecl
  { ruleSourceSpan :: SourceSpan,
    -- | The error when the left-hand side does not apply a top-level
    -- variable.
    ruleError :: Maybe ResolveError,
    -- | The name in double quotes. It only identifies the rule in reports.
    ruleName :: Text,
    -- | The phase control after the name, such as @[2]@ or @[~2]@.
    ruleActivation :: Maybe RuleActivation,
    -- | The type variables of a leading @forall a b.@ that a second
    -- @forall@ follows. A rule with one @forall@ binds only term variables.
    ruleTypeBinders :: [TyVarBinder],
    -- | The pattern variables bound by @forall@.
    ruleBinders :: [RuleBinder],
    -- | The left-hand side, matched against the program.
    ruleLhs :: Expr,
    -- | The right-hand side, put in place of a match.
    ruleRhs :: Expr
  }
  deriving (Eq, Show, Generic)

-- | One pattern variable of a rule, bound by @forall@.
-- Examples: @xs@ and @(g :: forall b. (a -> b -> b) -> b -> b)@.
data RuleBinder = RuleBinder
  { ruleBinderSourceSpan :: SourceSpan,
    ruleBinderName :: UnqualifiedName,
    ruleBinderType :: Maybe Type
  }
  deriving (Eq, Show, Generic)

-- | Multiplicity tag on a let/where pattern binding.
-- Corresponds to @x = e@ (no tag), @%1 x = e@ (linear), @%m x = e@ (explicit).
data MultiplicityTag
  = -- | @x = e@
    NoMultiplicityTag
  | -- | @%1 x = e@
    LinearMultiplicityTag
  | -- | @%m x = e@
    ExplicitMultiplicityTag Type
  deriving (Eq, Show, Generic)

-- | A value binding.
data ValueDecl
  = -- | @f x y = body@
    FunctionBind BinderName [Match]
  | -- | @pat = body@ or @%1 pat = body@
    PatternBind MultiplicityTag Pattern (Rhs Expr)
  deriving (Eq, Show, Generic)

-- | One equation of a function or pattern synonym.
-- Examples: @f x = x@ and @x :+: y = z@.
data Match = Match
  { matchSourceSpan :: SourceSpan,
    matchHeadForm :: MatchHeadForm,
    matchPats :: [Pattern],
    matchRhs :: Rhs Expr
  }
  deriving (Eq, Show, Generic)

-- | Pattern synonym declaration direction.
data PatSynDir
  = -- | @pattern P x <- pat@
    PatSynUnidirectional
  | -- | @pattern P x = pat@
    PatSynBidirectional
  | -- | @pattern P x <- pat where P x = expr@
    PatSynExplicitBidirectional [Match]
  deriving (Eq, Show, Generic)

-- | Pattern synonym declaration.
-- Example: @pattern JustOne x = Just [x]@.
data PatSynDecl = PatSynDecl
  { patSynDeclName :: UnqualifiedName,
    patSynDeclArgs :: PatSynArgs,
    patSynDeclPat :: Pattern,
    patSynDeclDir :: PatSynDir
  }
  deriving (Eq, Show, Generic)

-- | The right-hand side of a binding, case alternative, or lambda case.
data Rhs body
  = -- | @= body@ with an optional @where@ clause.
    UnguardedRhs SourceSpan body (Maybe [Decl])
  | -- | Guarded equations such as @| x > 0 = body@.
    GuardedRhss SourceSpan [GuardedRhs body] (Maybe [Decl])
  deriving (Eq, Show, Generic)

-- | One guarded branch.
-- Example: @| x > 0 = x@.
data GuardedRhs body = GuardedRhs
  { guardedRhsSourceSpan :: SourceSpan,
    guardedRhsGuards :: [GuardQualifier],
    guardedRhsBody :: body
  }
  deriving (Eq, Show, Generic)

-- | A single qualifier inside a guarded right-hand side.
data GuardQualifier
  = -- | Source span of the whole guard qualifier.
    GuardSourceSpan SourceSpan GuardQualifier
  | -- | @x > 0@
    GuardExpr Expr
  | -- | @Just y <- mx@
    GuardPat Pattern Expr
  | -- | @let y = f x@
    GuardLet [Decl]
  deriving (Eq, Show, Generic)

-- | One record field occurrence.
-- Examples: @x = 1@ in @T { x = 1 }@ and @x@ in @T { x }@.
data RecordField a = RecordField
  { recordFieldName :: Name,
    recordFieldValue :: a,
    recordFieldPun :: Bool
  }
  deriving (Eq, Show, Generic)

-- | The names that the match of a literal pattern uses.
data LiteralMatch
  = -- | A literal of a fixed type, such as @'x'@, or a string literal
    -- without @OverloadedStrings@. The match uses no name.
    LiteralMatchFixed
  | -- | A primitive literal, such as @1#@. The name is its primitive type.
    LiteralMatchPrimitive Name
  | -- | An overloaded literal, such as @1@ or @1.5@.
    LiteralMatchOverloaded OverloadedLiteralMatch
  deriving (Eq, Show, Generic)

-- | The names that the match of an overloaded literal pattern uses.
-- The pattern @-1@ matches @v@ when @v == negate (fromInteger 1)@.
data OverloadedLiteralMatch = OverloadedLiteralMatch
  { -- | The type of the literal before the conversion: @Integer@ for an
    -- integer literal. 'Nothing' when the built-in scope has no such type.
    overloadedLiteralType :: Maybe Name,
    -- | @fromInteger@, @fromRational@, or @fromString@.
    overloadedLiteralConversion :: Name,
    -- | @negate@. Only a negated literal pattern has it.
    overloadedLiteralNegate :: Maybe Name,
    -- | @==@, which compares the converted literal with the scrutinee.
    overloadedLiteralEquality :: Name
  }
  deriving (Eq, Show, Generic)

-- | The names that the match of an n+k pattern uses.
-- The Haskell 98 Report gives the match of @n+k@ against @v@ as the test
-- @v >= fromInteger k@. Then @n@ binds to @v - fromInteger k@.
data NPlusKMatch = NPlusKMatch
  { -- | @Integer@. 'Nothing' when the built-in scope has no such type.
    nPlusKType :: Maybe Name,
    nPlusKFromInteger :: Name,
    nPlusKGreaterEqual :: Name,
    nPlusKMinus :: Name
  }
  deriving (Eq, Show, Generic)

-- | The names of a list pattern under @OverloadedLists@.
-- The match applies @toList@ to the scrutinee. A bidirectional pattern
-- synonym builds its value with @fromListN@.
data ListMatch = ListMatch
  { listMatchToList :: Name,
    listMatchFromListN :: Name
  }
  deriving (Eq, Show, Generic)

-- | The names of the match of a literal pattern.
literalMatchNames :: LiteralMatch -> [Name]
literalMatchNames match =
  case match of
    LiteralMatchFixed -> []
    LiteralMatchPrimitive typeName -> [typeName]
    LiteralMatchOverloaded (OverloadedLiteralMatch literalType conversion negation equality) ->
      maybe [] pure literalType <> [conversion] <> maybe [] pure negation <> [equality]

-- | The names of the match of an n+k pattern.
nPlusKMatchNames :: NPlusKMatch -> [Name]
nPlusKMatchNames (NPlusKMatch literalType conversion comparison minus) =
  maybe [] pure literalType <> [conversion, comparison, minus]

-- | The names of the match of a list pattern under @OverloadedLists@.
listMatchNames :: ListMatch -> [Name]
listMatchNames (ListMatch toList fromListN) = [toList, fromListN]

-- | The names that a numeric literal expression uses.
data LiteralSyntax
  = -- | A primitive literal, such as @1#@. The name is its primitive type.
    LiteralSyntaxPrimitive Name
  | -- | An overloaded literal, such as @1@ or @1.5@. The first name is the
    -- type of the literal before the conversion: @Integer@ for an integer
    -- literal. It is 'Nothing' when the built-in scope has no such type.
    -- The second name is the conversion: @fromInteger@ or @fromRational@.
    LiteralSyntaxOverloaded (Maybe Name) Name
  deriving (Eq, Show, Generic)

-- | The names of a numeric literal expression.
literalSyntaxNames :: LiteralSyntax -> [Name]
literalSyntaxNames syntax =
  case syntax of
    LiteralSyntaxPrimitive typeName -> [typeName]
    LiteralSyntaxOverloaded literalType conversion -> maybe [] pure literalType <> [conversion]

-- | A pattern.
data Pattern
  = -- | Source span of the whole pattern.
    PSourceSpan SourceSpan Pattern
  | -- | @x@
    PVar UnqualifiedName
  | -- | @\@a@ in a required type argument pattern.
    PTypeBinder TyVarBinder
  | -- | @type T@ in a term-level pattern position.
    PTypeSyntax TypeSyntaxForm Type
  | -- | @_@
    PWildcard
  | -- | @1@ or @'x'@
    PLit LiteralMatch Literal
  | -- | @[p| body |]@
    PQuasiQuote Text Text
  | -- | @(p1, p2)@ or @(# p1, p2 #)@
    PTuple TupleFlavor [Pattern]
  | -- | @(# | p | #)@
    PUnboxedSum Int Int Pattern
  | -- | @[p1, p2]@
    PList (Maybe ListMatch) [Pattern]
  | -- | @Just x@ or @Proxy \@Type@
    PCon Name [Type] [Pattern]
  | -- | @(,) x y@ or @(#,#) x y@: a built-in constructor applied to
    -- invisible type arguments and patterns.
    PBuiltinCon BuiltinCon [Type] [Pattern]
  | -- | @x :+: y@
    PInfix Pattern Name Pattern
  | -- | @(view -> pat)@
    PView Expr Pattern
  | -- | @(p1; p2)@, an or-pattern.  It needs the @OrPatterns@ extension.
    -- The list has two or more alternatives.
    POr [Pattern]
  | -- | @name\@pat@
    PAs UnqualifiedName Pattern
  | -- | @!pat@
    PStrict Pattern
  | -- | @~pat@
    PIrrefutable Pattern
  | -- | @-1@
    PNegLit LiteralMatch Literal
  | -- | @n+1@, an n+k pattern.  It needs the @NPlusKPatterns@ extension.
    -- The literal is always a non-negative integer literal.
    PNPlusK NPlusKMatch UnqualifiedName Literal
  | -- | @(pat)@
    PParen Pattern
  | -- | @T { x = p, y, .. }@
    PRecord Name [RecordField Pattern] Bool -- Bool: wildcard present
  | -- | @(pat :: ty)@
    PTypeSig Pattern Type
  | -- | @$pat@ or @$(pat)@
    PSplice Expr
  -- \$pat or $(pat) (TH pattern splice)
  deriving (Eq, Show, Generic)

-- | The binders introduced by a @forall@.
-- Example: @forall a b. a -> b -> a@.
data ForallTelescope = ForallTelescope
  { forallTelescopeVisibility :: ForallVis,
    forallTelescopeBinders :: [TyVarBinder]
  }
  deriving (Eq, Show, Generic)

-- | The kind of a function arrow.
-- @ArrowUnrestricted@ is the ordinary @->@.
-- @ArrowLinear@ is @%1 ->@ (or its Unicode equivalent @⊸@).
-- @ArrowExplicit ty@ is @%m ->@ for an arbitrary multiplicity type @m@.
data ArrowKind
  = ArrowUnrestricted
  | ArrowLinear
  | ArrowExplicit Type
  deriving (Eq, Show, Generic)

-- | A type.
data Type
  = -- | Source span of the whole type.
    TSourceSpan SourceSpan Type
  | -- | @a@
    TVar UnqualifiedName
  | -- | @Maybe@ or @'Just@
    TCon Name TypePromotion
  | -- | @(,)@, @(# , #)@, @(->)@, @[]@, @(:)@, or a promoted form such as @'[]@
    TBuiltinCon BuiltinCon TypePromotion
  | -- | @(?x :: Int) => Int@
    TImplicitParam Text Type
  | -- | @1@, @"x"@, or @'c'@ at the type level.
    TTypeLit TypeLiteral
  | -- | @*@ as written source syntax.
    TStar Text
  | -- | @[t| body |]@
    TQuasiQuote Text Text
  | -- | @forall a. ty@
    TForall ForallTelescope Type
  | -- | @exists a. ty@
    TExists [TyVarBinder] Type
  | -- | @Maybe a@
    TApp Type Type
  | -- | @Proxy \@Type@
    TTypeApp Type Type
  | -- | @a :+: b@
    TInfix Type Name TypePromotion Type
  | -- | @a -> b@, @a %1 -> b@, or @a %m -> b@
    TFun ArrowKind Type Type
  | -- | @(a, b)@, @'(a, b)@, or @(# a, b #)@. The name is the built-in
    -- tuple syntax.
    TTuple Name TupleFlavor TypePromotion [Type]
  | -- | @(# a | b #)@
    TUnboxedSum [Type]
  | -- | @[a]@ or @'[a, b]@. The name is the built-in list syntax.
    TList Name TypePromotion [Type]
  | -- | @(ty)@
    TParen Type
  | -- | @(a :: Type)@
    TKindSig Type Type
  | -- | @(Show a, Eq a) => a -> String@
    TContext [Type] Type
  | -- | @$typ@ or @$(typ)@
    TSplice Expr
  | -- \$typ or $(typ) (TH type splice)
    -- \_ (wildcard type, used in type family instance patterns)
    TWildcard
  deriving (Eq, Show, Generic)

-- | One type-variable binder.
-- Examples: @a@, @(a :: Type)@, @{a}@, and @@k@.
data TyVarBinder = TyVarBinder
  { tyVarBinderSourceSpan :: SourceSpan,
    tyVarBinderName :: Text,
    -- | Optional kind annotation. Examples: @(a :: Type)@ and @{a :: Type}@.
    tyVarBinderKind :: Maybe Type,
    -- | Whether the binder was written as specified (@a@, @(a :: k)@)
    -- or inferred (@{a}@, @{a :: k}@).
    tyVarBinderSpecificity :: TyVarBSpecificity,
    -- | Whether the binder was written visibly (@a@) or invisibly (@@a@).
    tyVarBinderVisibility :: TyVarBVisibility
  }
  deriving (Eq, Show, Generic)

-- | The head of a declaration that binds a type constructor or class.
data BinderHead name
  = -- | @T a b@
    PrefixBinderHead name [TyVarBinder]
  | -- | @a :+: b@
    InfixBinderHead TyVarBinder name TyVarBinder [TyVarBinder]
  deriving (Eq, Show, Generic)

-- | A @type role@ declaration.
-- Example: @type role T nominal representational@.
data RoleAnnotation = RoleAnnotation
  { roleAnnotationName :: UnqualifiedName,
    roleAnnotationRoles :: [Role]
  }
  deriving (Eq, Show, Generic)

-- | A @type@ synonym declaration.
-- Example: @type Pair a = (a, a)@.
data TypeSynDecl = TypeSynDecl
  { typeSynHead :: BinderHead UnqualifiedName,
    typeSynBody :: Type
  }
  deriving (Eq, Show, Generic)

-- | Open or closed type synonym family declaration.
-- Used for top-level @type family F a@ and associated @type F a :: Kind@ in class bodies.
-- Examples: @type family F a :: Type@ and
-- @type family F a where F Int = Bool@.
data TypeFamilyDecl = TypeFamilyDecl
  { typeFamilyDeclHeadForm :: TypeHeadForm,
    typeFamilyDeclExplicitFamilyKeyword :: Bool,
    -- | Family head type. For simple families like @type family F a@, this is @TCon "F"@.
    -- For infix families like @type family l `And` r@, this is the full infix type.
    typeFamilyDeclHead :: Type,
    typeFamilyDeclParams :: [TyVarBinder],
    -- | Optional result signature, either an unnamed kind annotation (@:: Kind@)
    -- or a named result variable with injectivity annotation (@= r | r -> a@).
    typeFamilyDeclResultSig :: Maybe TypeFamilyResultSig,
    -- | @Nothing@ = open family; @Just eqs@ = closed family with equations
    typeFamilyDeclEquations :: Maybe [TypeFamilyEq]
  }
  deriving (Eq, Show, Generic)

-- | The result signature on a type family head.
data TypeFamilyResultSig
  = -- | @type family F a :: Type@
    TypeFamilyKindSig Type
  | -- | @type family F a = r@
    TypeFamilyTyVarSig TyVarBinder
  | -- | @type family F a = r | r -> a@
    TypeFamilyInjectiveSig TyVarBinder TypeFamilyInjectivity
  deriving (Eq, Show, Generic)

-- | One equation in a closed type family: @[forall binders.] LhsType = RhsType@
-- Example: @forall a. F [a] = Maybe a@.
data TypeFamilyEq = TypeFamilyEq
  { typeFamilyEqSourceSpan :: SourceSpan,
    typeFamilyEqForall :: [TyVarBinder],
    typeFamilyEqHeadForm :: TypeHeadForm,
    typeFamilyEqLhs :: Type,
    typeFamilyEqRhs :: Type
  }
  deriving (Eq, Show, Generic)

-- | Data family declaration (standalone or associated in a class body).
-- Example: @data family DF a :: Type@.
data DataFamilyDecl = DataFamilyDecl
  { dataFamilyDeclHead :: BinderHead UnqualifiedName,
    -- | Optional result kind annotation (@:: Kind@)
    dataFamilyDeclKind :: Maybe Type
  }
  deriving (Eq, Show, Generic)

-- | Type family instance: @type [instance] [forall binders.] LhsType = RhsType@
-- Example: @type instance F Int = Bool@.
data TypeFamilyInst = TypeFamilyInst
  { typeFamilyInstForall :: [TyVarBinder],
    typeFamilyInstHeadForm :: TypeHeadForm,
    typeFamilyInstLhs :: Type,
    typeFamilyInstRhs :: Type
  }
  deriving (Eq, Show, Generic)

-- | Data or newtype family instance (standalone or in an instance body).
-- Examples: @data instance DF Int = DFInt@ and
-- @newtype instance DF Bool = DFBool Bool@.
data DataFamilyInst = DataFamilyInst
  { -- | @True@ when declared with @newtype instance@
    dataFamilyInstIsNewtype :: Bool,
    dataFamilyInstForall :: [TyVarBinder],
    -- | The LHS type-application pattern (e.g. @GMap (Either a b) v@)
    dataFamilyInstHead :: Type,
    -- | Optional inline result kind annotation (@:: Kind@) before @=@ or @where@
    dataFamilyInstKind :: Maybe Type,
    dataFamilyInstConstructors :: [DataConDecl],
    dataFamilyInstDeriving :: [DerivingClause]
  }
  deriving (Eq, Show, Generic)

-- | A @data@ or @type data@ declaration body.
-- Examples: @data Maybe a = Nothing | Just a@ and @type data Nat = Z | S Nat@.
data DataDecl = DataDecl
  { dataDeclCTypePragma :: Maybe Pragma,
    dataDeclHead :: BinderHead UnqualifiedName,
    dataDeclContext :: [Type],
    -- | Optional inline kind annotation (@:: Kind@) before @=@ or @where@
    dataDeclKind :: Maybe Type,
    dataDeclConstructors :: [DataConDecl],
    dataDeclDeriving :: [DerivingClause]
  }
  deriving (Eq, Show, Generic)

-- | A @newtype@ declaration.
-- Example: @newtype Identity a = Identity a@.
data NewtypeDecl = NewtypeDecl
  { newtypeDeclCTypePragma :: Maybe Pragma,
    newtypeDeclHead :: BinderHead UnqualifiedName,
    newtypeDeclContext :: [Type],
    -- | Optional inline kind annotation (@:: Kind@) before @=@ or @where@
    newtypeDeclKind :: Maybe Type,
    newtypeDeclConstructor :: Maybe DataConDecl,
    newtypeDeclDeriving :: [DerivingClause]
  }
  deriving (Eq, Show, Generic)

-- | A data constructor declaration.
data DataConDecl
  = -- | Source span of the whole constructor declaration.
    DataConSourceSpan SourceSpan DataConDecl
  | -- | @Just a@
    PrefixCon [TyVarBinder] [Type] UnqualifiedName [BangType]
  | -- | @a :+: b@
    InfixCon [TyVarBinder] [Type] BangType UnqualifiedName BangType
  | -- | @MkT { x :: Int, y :: Bool }@
    RecordCon [TyVarBinder] [Type] UnqualifiedName [FieldDecl]
  | -- | GADT-style constructor: @Con :: forall a. Ctx => Type@
    -- The list of names supports multiple constructors: @T1, T2 :: Type@
    GadtCon [ForallTelescope] [Type] [UnqualifiedName] GadtBody
  | -- | Tuple-style constructor: @()@, @(a,b)@, @(# #)@, @(# a,b #)@
    TupleCon [TyVarBinder] [Type] TupleFlavor [BangType]
  | -- | Unboxed sum constructor: @(# a | #)@, @(# | b #)@
    -- Fields: forall vars, context, position (1-based), total arity, field type
    UnboxedSumCon [TyVarBinder] [Type] Int Int BangType
  | -- | List constructor: @[]@. The name is the built-in list syntax.
    ListCon [TyVarBinder] [Type] Name
  deriving (Eq, Show, Generic)

-- | Body of a GADT constructor after the @::@ and optional forall/context
-- Examples: @MkT :: a -> T a@ and @MkT :: { field :: a } -> T a@.
data GadtBody
  = -- | Prefix body: each argument is paired with its outgoing arrow kind.
    -- E.g. @a -> b %1 -> T a@ gives @[(a, ArrowUnrestricted), (b, ArrowLinear)]@ with result @T a@.
    GadtPrefixBody [(BangType, ArrowKind)] Type
  | -- | Record body: @{ field :: Type } -> T a@
    GadtRecordBody [FieldDecl] Type
  deriving (Eq, Show, Generic)

-- | A field or constructor argument type with strictness/laziness markers.
-- Examples: @a@, @!a@, @~a@, and @{-# UNPACK #-} !Int@.
data BangType = BangType
  { bangSourceSpan :: SourceSpan,
    bangPragmas :: [Pragma],
    bangStrict :: Bool,
    bangLazy :: Bool,
    bangType :: Type
  }
  deriving (Eq, Show, Generic)

-- | A record field declaration.
-- Example: @x, y :: Int@ in @data T = MkT { x, y :: Int }@.
data FieldDecl = FieldDecl
  { fieldSourceSpan :: SourceSpan,
    fieldNames :: [UnqualifiedName],
    -- | Optional multiplicity annotation, e.g. @x %'Many :: a@.
    fieldMultiplicity :: Maybe Type,
    fieldType :: BangType
  }
  deriving (Eq, Show, Generic)

-- | One @deriving@ clause.
-- Examples: @deriving Show@ and @deriving stock (Eq, Ord)@.
data DerivingClause = DerivingClause
  { derivingStrategy :: Maybe DerivingStrategy,
    derivingClasses :: Either Name [Type]
  }
  deriving (Eq, Show, Generic)

-- | An explicit deriving strategy.
data DerivingStrategy
  = -- | @deriving stock Show@
    DerivingStock
  | -- | @deriving newtype Num@
    DerivingNewtype
  | -- | @deriving anyclass C@
    DerivingAnyclass
  | -- | @deriving via Wrapper T@
    DerivingVia Type
  deriving (Eq, Show, Generic)

-- | A standalone deriving declaration.
-- Example: @deriving stock instance Show a => Show (T a)@.
data StandaloneDerivingDecl = StandaloneDerivingDecl
  { standaloneDerivingStrategy :: Maybe DerivingStrategy,
    standaloneDerivingPragmas :: [Pragma],
    standaloneDerivingWarning :: Maybe Pragma,
    standaloneDerivingForall :: [TyVarBinder],
    standaloneDerivingContext :: [Type],
    standaloneDerivingHead :: Type
  }
  deriving (Eq, Show, Generic)

-- | A class declaration.
-- Example: @class (Eq a) => C a where f :: a -> Bool@.
data ClassDecl = ClassDecl
  { classDeclContext :: Maybe [Type],
    classDeclHead :: BinderHead UnqualifiedName,
    classDeclFundeps :: [FunctionalDependency],
    classDeclItems :: [ClassDeclItem]
  }
  deriving (Eq, Show, Generic)

-- | An item inside a class body.
data ClassDeclItem
  = -- | Source span of the whole class item.
    ClassItemSourceSpan SourceSpan ClassDeclItem
  | -- | A resolve error for the whole class item.
    ClassItemError ResolveError ClassDeclItem
  | -- | @f :: a -> Bool@
    ClassItemTypeSig [BinderName] Type
  | -- | @default f :: Show a => a -> String@
    ClassItemDefaultSig BinderName Type
  | -- | @infixr 5 :+:@
    ClassItemFixity FixityAssoc (Maybe IEEntityNamespace) (Maybe Int) [OperatorName]
  | -- | A default method body such as @f x = True@.
    ClassItemDefault ValueDecl
  | -- | @type family F a@
    ClassItemTypeFamilyDecl TypeFamilyDecl
  | -- | @data family DF a@
    ClassItemDataFamilyDecl DataFamilyDecl
  | -- | @type F Int = Bool@
    ClassItemDefaultTypeInst TypeFamilyInst
  | -- | A pragma inside the class body, such as @{-# MINIMAL f #-}@.
    ClassItemPragma Pragma
  deriving (Eq, Show, Generic)

-- | An instance declaration.
-- Example: @instance Show a => Show [a] where show = ...@.
data InstanceDecl = InstanceDecl
  { instanceDeclPragmas :: [Pragma],
    instanceDeclWarning :: Maybe Pragma,
    instanceDeclForall :: [TyVarBinder],
    instanceDeclContext :: [Type],
    instanceDeclHead :: Type,
    instanceDeclItems :: [InstanceDeclItem],
    -- | The @noMethodBindingError@ function of the built-in scope. A method
    -- that the instance does not define and that has no class default
    -- calls it. The resolver sets it when the built-in scope has it.
    instanceDeclNoMethodError :: Maybe Name
  }
  deriving (Eq, Show, Generic)

-- | An item inside an instance body.
data InstanceDeclItem
  = -- | Source span of the whole instance item.
    InstanceItemSourceSpan SourceSpan InstanceDeclItem
  | -- | A resolve error for the whole instance item.
    InstanceItemError ResolveError InstanceDeclItem
  | -- | A method body such as @show x = ...@
    InstanceItemBind ValueDecl
  | -- | @show :: T -> String@
    InstanceItemTypeSig [BinderName] Type
  | -- | @infixr 5 :+:@
    InstanceItemFixity FixityAssoc (Maybe IEEntityNamespace) (Maybe Int) [OperatorName]
  | -- | @type F Int = Bool@
    InstanceItemTypeFamilyInst TypeFamilyInst
  | -- | @data instance DF Int = DFInt@
    InstanceItemDataFamilyInst DataFamilyInst
  | -- pragma inside instance body (e.g. {-# SPECIALIZE instance ... #-})
    InstanceItemPragma Pragma
  deriving (Eq, Show, Generic)

-- | A foreign import or export declaration.
-- Example: @foreign import ccall "puts" puts :: CString -> IO CInt@.
data ForeignDecl = ForeignDecl
  { foreignDirection :: ForeignDirection,
    foreignCallConv :: CallConv,
    foreignSafety :: Maybe ForeignSafety,
    foreignEntity :: ForeignEntitySpec,
    foreignName :: UnqualifiedName,
    foreignType :: Type
  }
  deriving (Eq, Show, Generic)

-- | An expression.
data Expr
  = -- | Source span of the whole expression.
    ESourceSpan SourceSpan Expr
  | -- | @x@ or @Data.List.map@
    EVar Name
  | -- | @?x@
    EImplicitParam Text
  | -- | @type T@ in a term position.
    ETypeSyntax TypeSyntaxForm Type
  | -- | @1@, @1#@, @1#Word8@
    EInt LiteralSyntax Integer NumericType Text
  | -- | @1.0@, @1.0#@, @1.0##@
    EFloat LiteralSyntax FloatValue FloatType Text
  | -- | @'x'@
    EChar Char Text
  | -- | @'x'#@. The name is the type @Char#@.
    ECharHash Name Char Text
  | -- | @"hello"@. Under @OverloadedStrings@, the name is @fromString@.
    EString (Maybe Name) Text Text
  | -- | @"hello"#@. The name is the type @Addr#@.
    EStringHash Name Text Text
  | -- | @#name@ under @OverloadedLabels@. The name is @fromLabel@.
    EOverloadedLabel Name Text Text
  | -- | @[qq| body |]@
    EQuasiQuote Text Text
  | -- | @if c then t else e@. Under @RebindableSyntax@, the name is
    -- @ifThenElse@.
    EIf (Maybe Name) Expr Expr Expr
  | -- | @if | g1 -> e1 | g2 -> e2@
    EMultiWayIf [GuardedRhs Expr]
  | -- | @\x y -> body@
    ELambdaPats [Pattern] Expr
  | -- | @\case { p -> e }@
    ELambdaCase [CaseAlt Expr]
  | -- | @\cases { p q -> e }@
    ELambdaCases [LambdaCaseAlt]
  | -- | @a + b@
    EInfix Expr Name Expr
  | -- | @f -> pat@ inside parentheses: the view-pattern arrow.
    -- The arrow is grammar, not an operator that a scope can bind, so it
    -- gets its own constructor.  'checkPattern' turns this into 'PView'.
    EViewPat Expr Expr
  | -- | @-x@. The name is @negate@.
    ENegate Name Expr
  | -- | @(x +)@
    ESectionL Expr Name
  | -- | @(+ x)@
    ESectionR Name Expr
  | -- | @let x = 1 in x@
    ELetDecls [Decl] Expr
  | -- | @case x of { Just y -> y }@
    ECase Expr [CaseAlt Expr]
  | -- | @do { x <- mx; pure x }@, @mdo { ... }@, or @M.do { ... }@
    EDo [DoStmt Expr] DoFlavor
  | -- | @[x | x <- xs, x > 0]@
    EListComp Expr [CompStmt]
  | -- | @[x + y | x <- xs | y <- ys]@
    EListCompParallel Expr [[CompStmt]]
  | -- | @[1,3 .. 9]@. Under @OverloadedLists@, the name is @fromList@.
    EArithSeq (Maybe Name) ArithSeq
  | -- | @T { x = 1, y, .. }@
    ERecordCon Name [RecordField Expr] Bool -- Bool: wildcard present
  | -- | @r { x = 1 }@
    ERecordUpd Expr [RecordField Expr]
  | -- | @a.b@ under @OverloadedRecordDot@. The first name is @getField@.
    EGetField Name Expr Name
  | -- | @(.b)@ or @(.b.c)@ under @OverloadedRecordDot@. The first name is
    -- @getField@.
    EGetFieldProjection Name [Name]
  | -- | @(expr :: ty)@
    ETypeSig Expr Type
  | -- | @(expr)@
    EParen Expr
  | -- | @[x, y]@. The first name is the list syntax. Under
    -- @OverloadedLists@, the second name is @fromListN@.
    EList Name (Maybe Name) [Expr]
  | -- | @(x, y)@, @(, y)@, or @(# x | #)@. The name is the tuple syntax.
    ETuple Name TupleFlavor [Maybe Expr]
  | -- | @(# | x | #)@
    EUnboxedSum Int Int Expr
  | -- | @f \@Type@
    ETypeApp Expr Type
  | -- | @f x@
    EApp Expr Expr
  | -- Template Haskell quotes

    -- | @[| expr |]@ or @[e| expr |]@
    ETHExpQuote Expr
  | -- | @[|| expr ||]@ or @[e|| expr ||]@
    ETHTypedQuote Expr
  | -- | @[d| decls |]@
    ETHDeclQuote [Decl]
  | -- | @[t| type |]@
    ETHTypeQuote Type
  | -- | @[p| pat |]@
    ETHPatQuote Pattern
  | -- | @'expr@ in the term namespace.
    ETHNameQuote Expr
  | -- | @''Type@ in the type namespace.
    ETHTypeNameQuote Type
  | -- Template Haskell splices

    -- | @$expr@ or @$(expr)@
    ETHSplice Expr
  | -- | @$$expr@ or @$$(expr)@
    ETHTypedSplice Expr
  | -- Arrow notation (Arrows extension)

    -- | @proc pat -> cmd@. The methods are 'Nothing' for an expression that
    -- the resolver did not resolve.
    EProc (Maybe ProcMethods) Pattern Cmd
  | -- | @static e@ (StaticPointers extension). The name is the
    -- @staticForm@ syntax term that the desugaring applies.
    EStatic Name Expr
  | -- | @{-# SCC foo #-} expr@
    EPragma Pragma Expr
  deriving (Eq, Show, Generic)

-- | One @case@ or @\case@ alternative.
-- Example: @Just x -> x@.
data CaseAlt body = CaseAlt
  { caseAltSourceSpan :: SourceSpan,
    caseAltPattern :: Pattern,
    caseAltRhs :: Rhs body
  }
  deriving (Eq, Show, Generic)

-- | One multi-argument @\cases@ alternative.
-- Example: @Just x y -> x + y@.
data LambdaCaseAlt = LambdaCaseAlt
  { lambdaCaseAltSourceSpan :: SourceSpan,
    lambdaCaseAltPats :: [Pattern],
    lambdaCaseAltRhs :: Rhs Expr
  }
  deriving (Eq, Show, Generic)

-- | A statement inside a @do@ block.
data DoStmt body
  = -- | Source span of the whole do-statement.
    DoSourceSpan SourceSpan (DoStmt body)
  | -- | The knot variables of a @rec@ segment of an @mdo@ block.
    DoRecKnot RecKnotVariables (DoStmt body)
  | -- | @pat <- expr@. The methods are 'Nothing' for the last statement of
    -- a block and for a statement that the resolver did not resolve. They
    -- are also 'Nothing' for each statement of an arrow command, because
    -- the methods of a command are on its @proc@ expression.
    DoBind (Maybe DoBindMethods) Pattern body
  | -- | @let decls@
    DoLetDecls [Decl]
  | -- | A bare expression statement such as @print x@. The name is the
    -- @>>@ method that sequences the statement. It is 'Nothing' for the
    -- last statement of a block and for a statement that the resolver did
    -- not resolve.
    DoExpr (Maybe Name) body
  | -- | @rec { stmts }@. The methods are 'Nothing' for a statement that the
    -- resolver did not resolve.
    DoRecStmt (Maybe DoRecMethods) [DoStmt body]
  deriving (Eq, Show, Generic)

-- | The methods of the desugaring of a bind statement.
data DoBindMethods = DoBindMethods
  { -- | The @>>=@ method that sequences the statement.
    doBindMethod :: Name,
    -- | The @fail@ method, when the pattern can fail to match.
    doBindFail :: Maybe Name
  }
  deriving (Eq, Show, Generic)

-- | The names of the methods of a bind statement.
doBindMethodsNames :: DoBindMethods -> [Name]
doBindMethodsNames (DoBindMethods method failure) = method : maybe [] pure failure

-- | The methods of the desugaring of a @rec@ statement:
--
-- > vs <- mfix (\ ~vs -> do { stmts; return vs })
data DoRecMethods = DoRecMethods
  { -- | The @mfix@ method that ties the knot.
    doRecMfix :: Name,
    -- | The @return@ method that gives the tuple of the group variables.
    doRecReturn :: Name,
    -- | The @>>=@ method that binds the tuple for the statements after it.
    doRecBind :: Name
  }
  deriving (Eq, Show, Generic)

-- | The names of the methods of a @rec@ statement.
doRecMethodsNames :: DoRecMethods -> [Name]
doRecMethodsNames (DoRecMethods mfix return' bind) = [mfix, return', bind]

-- | The methods of the desugaring of a @proc@ expression. One table
-- applies to the whole command of the expression. A @proc@ expression in
-- an expression of the command has its own table.
data ProcMethods = ProcMethods
  { -- | The @arr@ method that makes an arrow from a function.
    procArr :: Name,
    -- | The @>>>@ method that composes two arrows.
    procCompose :: Name,
    -- | The @first@ method that keeps the environment beside an arrow.
    procFirst :: Name,
    -- | The @app@ method, when the command has an application with @-\<\<@.
    procApp :: Maybe Name,
    -- | The names of a choice, when the command has an @if@ or a @case@
    -- command.
    procChoice :: Maybe ProcChoice,
    -- | The @loop@ method, when the command has a @rec@ statement.
    procLoop :: Maybe Name
  }
  deriving (Eq, Show, Generic)

-- | The names of the methods of a @proc@ expression.
procMethodsNames :: ProcMethods -> [Name]
procMethodsNames (ProcMethods arr compose first app choice loop) =
  [arr, compose, first] <> catMaybes [app] <> maybe [] procChoiceNames choice <> catMaybes [loop]

-- | The names that the desugaring of an @if@ or a @case@ command uses. The
-- desugaring sends the input of the command to one branch. The value of
-- the type @Either@ says which branch gets the input.
data ProcChoice = ProcChoice
  { -- | The @|||@ method that joins the arrows of two branches.
    choiceMethod :: Name,
    -- | The @Left@ constructor. RebindableSyntax does not change it.
    choiceLeft :: Name,
    -- | The @Right@ constructor. RebindableSyntax does not change it.
    choiceRight :: Name
  }
  deriving (Eq, Show, Generic)

-- | The names of a choice.
procChoiceNames :: ProcChoice -> [Name]
procChoiceNames (ProcChoice method left right) = [method, left, right]

-- | Arrow command type (used inside 'proc' expressions).
-- Commands mirror expressions but live in a separate namespace so the
-- pretty-printer knows not to parenthesise @do { … }@ as an infix LHS.
data Cmd
  = -- | Source span of the whole command.
    CmdSourceSpan SourceSpan Cmd
  | -- | @exp -\< exp@ or @exp -\<\< exp@
    CmdArrApp Expr ArrAppType Expr
  | -- | Command-level infix: @cmd1 op cmd2@
    CmdInfix Cmd Name Cmd
  | -- | @do { cstmts }@
    CmdDo [DoStmt Cmd]
  | -- | @if exp then cmd else cmd@
    CmdIf Expr Cmd Cmd
  | -- | @case exp of { calts }@
    CmdCase Expr [CaseAlt Cmd]
  | -- | @let decls in cmd@
    CmdLet [Decl] Cmd
  | -- | @\\pats -> cmd@
    CmdLam [Pattern] Cmd
  | -- | Command application: @cmd exp@
    CmdApp Cmd Expr
  | -- | Parenthesised command: @(cmd)@
    CmdPar Cmd
  | -- | Control operator form: @(| exp cmd1 ... cmdn |)@
    CmdArrForm Expr [Cmd]
  deriving (Eq, Show, Generic)

-- | A statement inside a list comprehension.
data CompStmt
  = -- | Source span of the whole comprehension statement.
    CompSourceSpan SourceSpan CompStmt
  | -- | @x <- xs@
    CompGen Pattern Expr
  | -- | @x > 0@
    CompGuard Expr
  | -- | @let y = f x@
    CompLetDecls [Decl]
  | -- | @then f@ (TransformListComp)
    CompThen Expr
  | -- | @then f by e@ (TransformListComp)
    CompThenBy Expr Expr
  | -- | @then group using f@ (TransformListComp)
    CompGroupUsing Expr
  | -- | @then group by e using f@ (TransformListComp)
    CompGroupByUsing Expr Expr
  deriving (Eq, Show, Generic)

-- | An arithmetic sequence expression.
data ArithSeq
  = -- | Source span of the whole arithmetic sequence.
    ArithSeqSourceSpan SourceSpan ArithSeq
  | -- | @[expr ..]@. The name is the @enumFrom@ method.
    ArithSeqFrom Name Expr
  | -- | @[start, thenExpr ..]@. The name is the @enumFromThen@ method.
    ArithSeqFromThen Name Expr Expr
  | -- | @[start .. end]@. The name is the @enumFromTo@ method.
    ArithSeqFromTo Name Expr Expr
  | -- | @[start, thenExpr .. end]@. The name is the @enumFromThenTo@ method.
    ArithSeqFromThenTo Name Expr Expr Expr
  deriving (Eq, Show, Generic)

-- | The enumeration method of an arithmetic sequence, under its wrappers.
arithSeqMethod :: ArithSeq -> Maybe Name
arithSeqMethod arithSeq =
  case peelArithSeqSourceSpan arithSeq of
    ArithSeqFrom method _ -> Just method
    ArithSeqFromThen method _ _ -> Just method
    ArithSeqFromTo method _ _ -> Just method
    ArithSeqFromThenTo method _ _ _ -> Just method
    _ -> Nothing

-- | Change the enumeration method of an arithmetic sequence, under its
-- wrappers.
mapArithSeqMethod :: (Name -> Name) -> ArithSeq -> ArithSeq
mapArithSeqMethod f arithSeq =
  case arithSeq of
    ArithSeqFrom method from -> ArithSeqFrom (f method) from
    ArithSeqFromThen method from then' -> ArithSeqFromThen (f method) from then'
    ArithSeqFromTo method from to -> ArithSeqFromTo (f method) from to
    ArithSeqFromThenTo method from then' to -> ArithSeqFromThenTo (f method) from then' to
    ArithSeqSourceSpan ann inner -> ArithSeqSourceSpan ann (mapArithSeqMethod f inner)

-- Deep evaluation
--
-- The types that make most of a module have direct instances. A generic
-- instance makes a representation of each node before it evaluates the
-- node. In a direct instance, @seq@ is sufficient for a field with no lazy
-- parts, such as a text or a span.

instance NFData Name where
  rnf value =
    case value of
      Name a b c d e f -> b `seq` c `seq` d `seq` rnfInside a `seq` rnfInside e `seq` rnfResolution f

instance NFData UnqualifiedName where
  rnf value =
    case value of
      UnqualifiedName a b c d e -> a `seq` b `seq` c `seq` rnfInside d `seq` rnfResolution e

-- | 'rnf' for an optional value that has no lazy part. The names are the
-- most frequent part of the syntax, thus their evaluation has no calls.
rnfInside :: Maybe value -> ()
rnfInside value =
  case value of
    Nothing -> ()
    Just found -> found `seq` ()
{-# INLINE rnfInside #-}

rnfResolution :: Maybe ResolutionResult -> ()
rnfResolution value =
  case value of
    Nothing -> ()
    Just (ResolutionOk resolved) -> rnfInside (resolutionSpan resolved)
    Just failed -> rnf failed
{-# INLINE rnfResolution #-}

instance NFData Module

instance NFData ModuleHead

instance NFData IEBundledMember where
  rnf value =
    case value of
      IEBundledMember a b -> rnf a `seq` rnf b

instance NFData ExportSpec where
  rnf value =
    case value of
      ExportModule a b -> rnf a `seq` rnf b
      ExportVar a b c -> rnf a `seq` rnf b `seq` rnf c
      ExportAbs a b c -> rnf a `seq` rnf b `seq` rnf c
      ExportAll a b c -> rnf a `seq` rnf b `seq` rnf c
      ExportWith a b c d -> rnf a `seq` rnf b `seq` rnf c `seq` rnf d
      ExportWithAll a b c d e -> rnf a `seq` rnf b `seq` rnf c `seq` d `seq` rnf e
      ExportSourceSpan a b -> a `seq` rnf b

instance NFData ImportDecl

instance NFData ImportSpec

instance NFData ImportItem where
  rnf value =
    case value of
      ImportItemVar a b -> rnf a `seq` rnf b
      ImportItemAbs a b -> rnf a `seq` rnf b
      ImportItemAll a b -> rnf a `seq` rnf b
      ImportItemWith a b c -> rnf a `seq` rnf b `seq` rnf c
      ImportItemAllWith a b c d -> rnf a `seq` rnf b `seq` c `seq` rnf d
      ImportSourceSpan a b -> a `seq` rnf b
      ImportItemError a b -> rnf a `seq` rnf b

instance NFData Decl where
  rnf value =
    case value of
      DeclSourceSpan a b -> a `seq` rnf b
      DeclError a b -> rnf a `seq` rnf b
      DeclValue a -> rnf a
      DeclImplicitParam a b c -> a `seq` rnf b `seq` rnf c
      DeclTypeSig a b -> rnf a `seq` rnf b
      DeclPatSyn a -> rnf a
      DeclPatSynSig a b -> rnf a `seq` rnf b
      DeclStandaloneKindSig a b -> rnf a `seq` rnf b
      DeclFixity a b c d -> a `seq` rnf b `seq` rnf c `seq` rnf d
      DeclRoleAnnotation a -> rnf a
      DeclTypeSyn a -> rnf a
      DeclTypeData a -> rnf a
      DeclData a -> rnf a
      DeclNewtype a -> rnf a
      DeclClass a -> rnf a
      DeclInstance a -> rnf a
      DeclStandaloneDeriving a -> rnf a
      DeclDefault a -> rnf a
      DeclSplice a -> rnf a
      DeclForeign a -> rnf a
      DeclTypeFamilyDecl a -> rnf a
      DeclDataFamilyDecl a -> rnf a
      DeclTypeFamilyInst a -> rnf a
      DeclDataFamilyInst a -> rnf a
      DeclPragma a -> rnf a
      DeclRules a -> rnf a
      DeclComplete a b -> rnf a `seq` rnf b

instance NFData RuleDecl

instance NFData RuleBinder

instance NFData MultiplicityTag

instance NFData ValueDecl where
  rnf value =
    case value of
      FunctionBind a b -> rnf a `seq` rnf b
      PatternBind a b c -> rnf a `seq` rnf b `seq` rnf c

instance NFData Match where
  rnf value =
    case value of
      Match a b c d -> a `seq` b `seq` rnf c `seq` rnf d

instance NFData PatSynDir

instance NFData PatSynDecl

instance (NFData body) => NFData (Rhs body) where
  rnf value =
    case value of
      UnguardedRhs a b c -> a `seq` rnf b `seq` rnf c
      GuardedRhss a b c -> a `seq` rnf b `seq` rnf c

instance (NFData body) => NFData (GuardedRhs body) where
  rnf value =
    case value of
      GuardedRhs a b c -> a `seq` rnf b `seq` rnf c

instance NFData GuardQualifier where
  rnf value =
    case value of
      GuardSourceSpan a b -> a `seq` rnf b
      GuardExpr a -> rnf a
      GuardPat a b -> rnf a `seq` rnf b
      GuardLet a -> rnf a

instance (NFData a) => NFData (RecordField a) where
  rnf value =
    case value of
      RecordField a b c -> c `seq` rnf a `seq` rnf b

instance NFData Pattern where
  rnf value =
    case value of
      PSourceSpan a b -> a `seq` rnf b
      PVar a -> rnf a
      PTypeBinder a -> rnf a
      PTypeSyntax a b -> a `seq` rnf b
      PWildcard -> ()
      PLit a b -> rnf a `seq` rnf b
      PQuasiQuote a b -> a `seq` b `seq` ()
      PTuple a b -> a `seq` rnf b
      PUnboxedSum a b c -> a `seq` b `seq` rnf c
      PList a b -> rnf a `seq` rnf b
      PCon a b c -> rnf a `seq` rnf b `seq` rnf c
      PBuiltinCon a b c -> rnf a `seq` rnf b `seq` rnf c
      PInfix a b c -> rnf a `seq` rnf b `seq` rnf c
      PView a b -> rnf a `seq` rnf b
      POr a -> rnf a
      PAs a b -> rnf a `seq` rnf b
      PStrict a -> rnf a
      PIrrefutable a -> rnf a
      PNegLit a b -> rnf a `seq` rnf b
      PNPlusK a b c -> rnf a `seq` rnf b `seq` rnf c
      PParen a -> rnf a
      PRecord a b c -> c `seq` rnf a `seq` rnf b
      PTypeSig a b -> rnf a `seq` rnf b
      PSplice a -> rnf a

instance NFData LiteralMatch

instance NFData OverloadedLiteralMatch

instance NFData NPlusKMatch

instance NFData ListMatch

instance NFData LiteralSyntax where
  rnf value =
    case value of
      LiteralSyntaxPrimitive a -> rnf a
      LiteralSyntaxOverloaded a b -> rnf a `seq` rnf b

instance NFData DoBindMethods

instance NFData DoRecMethods

instance NFData ProcChoice

instance NFData ProcMethods

instance NFData ForallTelescope

instance NFData ArrowKind where
  rnf value =
    case value of
      ArrowUnrestricted -> ()
      ArrowLinear -> ()
      ArrowExplicit a -> rnf a

instance NFData Type where
  rnf value =
    case value of
      TSourceSpan a b -> a `seq` rnf b
      TVar a -> rnf a
      TCon a b -> b `seq` rnf a
      TBuiltinCon a b -> b `seq` rnf a
      TImplicitParam a b -> a `seq` rnf b
      TTypeLit a -> rnf a
      TStar a -> a `seq` ()
      TQuasiQuote a b -> a `seq` b `seq` ()
      TForall a b -> rnf a `seq` rnf b
      TExists a b -> rnf a `seq` rnf b
      TApp a b -> rnf a `seq` rnf b
      TTypeApp a b -> rnf a `seq` rnf b
      TInfix a b c d -> c `seq` rnf a `seq` rnf b `seq` rnf d
      TFun a b c -> rnf a `seq` rnf b `seq` rnf c
      TTuple a b c d -> b `seq` c `seq` rnf a `seq` rnf d
      TUnboxedSum a -> rnf a
      TList a b c -> b `seq` rnf a `seq` rnf c
      TParen a -> rnf a
      TKindSig a b -> rnf a `seq` rnf b
      TContext a b -> rnf a `seq` rnf b
      TSplice a -> rnf a
      TWildcard -> ()

instance NFData TyVarBinder where
  rnf value =
    case value of
      TyVarBinder a b c d e -> a `seq` b `seq` d `seq` e `seq` rnf c

instance (NFData name) => NFData (BinderHead name)

instance NFData RoleAnnotation

instance NFData TypeSynDecl

instance NFData TypeFamilyDecl

instance NFData TypeFamilyResultSig

instance NFData TypeFamilyEq

instance NFData DataFamilyDecl

instance NFData TypeFamilyInst

instance NFData DataFamilyInst

instance NFData DataDecl

instance NFData NewtypeDecl

instance NFData DataConDecl

instance NFData GadtBody

instance NFData BangType

instance NFData FieldDecl

instance NFData DerivingClause

instance NFData DerivingStrategy

instance NFData StandaloneDerivingDecl

instance NFData ClassDecl

instance NFData ClassDeclItem

instance NFData InstanceDecl

instance NFData InstanceDeclItem

instance NFData ForeignDecl

instance NFData Expr where
  rnf value =
    case value of
      ESourceSpan a b -> a `seq` rnf b
      EVar a -> rnf a
      EImplicitParam a -> a `seq` ()
      ETypeSyntax a b -> a `seq` rnf b
      EInt a b c d -> b `seq` c `seq` d `seq` rnf a
      EFloat a b c d -> c `seq` d `seq` rnf a `seq` rnf b
      EChar a b -> a `seq` b `seq` ()
      ECharHash a b c -> b `seq` c `seq` rnf a
      EString a b c -> b `seq` c `seq` rnf a
      EStringHash a b c -> b `seq` c `seq` rnf a
      EOverloadedLabel a b c -> b `seq` c `seq` rnf a
      EQuasiQuote a b -> a `seq` b `seq` ()
      EIf a b c d -> rnf a `seq` rnf b `seq` rnf c `seq` rnf d
      EMultiWayIf a -> rnf a
      ELambdaPats a b -> rnf a `seq` rnf b
      ELambdaCase a -> rnf a
      ELambdaCases a -> rnf a
      EInfix a b c -> rnf a `seq` rnf b `seq` rnf c
      EViewPat a b -> rnf a `seq` rnf b
      ENegate a b -> rnf a `seq` rnf b
      ESectionL a b -> rnf a `seq` rnf b
      ESectionR a b -> rnf a `seq` rnf b
      ELetDecls a b -> rnf a `seq` rnf b
      ECase a b -> rnf a `seq` rnf b
      EDo a b -> rnf a `seq` rnf b
      EListComp a b -> rnf a `seq` rnf b
      EListCompParallel a b -> rnf a `seq` rnf b
      EArithSeq a b -> rnf a `seq` rnf b
      ERecordCon a b c -> c `seq` rnf a `seq` rnf b
      ERecordUpd a b -> rnf a `seq` rnf b
      EGetField a b c -> rnf a `seq` rnf b `seq` rnf c
      EGetFieldProjection a b -> rnf a `seq` rnf b
      ETypeSig a b -> rnf a `seq` rnf b
      EParen a -> rnf a
      EList a b c -> rnf a `seq` rnf b `seq` rnf c
      ETuple a b c -> b `seq` rnf a `seq` rnf c
      EUnboxedSum a b c -> a `seq` b `seq` rnf c
      ETypeApp a b -> rnf a `seq` rnf b
      EApp a b -> rnf a `seq` rnf b
      ETHExpQuote a -> rnf a
      ETHTypedQuote a -> rnf a
      ETHDeclQuote a -> rnf a
      ETHTypeQuote a -> rnf a
      ETHPatQuote a -> rnf a
      ETHNameQuote a -> rnf a
      ETHTypeNameQuote a -> rnf a
      ETHSplice a -> rnf a
      ETHTypedSplice a -> rnf a
      EProc a b c -> rnf a `seq` rnf b `seq` rnf c
      EStatic a b -> rnf a `seq` rnf b
      EPragma a b -> rnf a `seq` rnf b

instance (NFData body) => NFData (CaseAlt body) where
  rnf value =
    case value of
      CaseAlt a b c -> a `seq` rnf b `seq` rnf c

instance NFData LambdaCaseAlt

instance (NFData body) => NFData (DoStmt body) where
  rnf value =
    case value of
      DoSourceSpan a b -> a `seq` rnf b
      DoRecKnot a b -> rnf a `seq` rnf b
      DoBind a b c -> rnf a `seq` rnf b `seq` rnf c
      DoLetDecls a -> rnf a
      DoExpr a b -> rnf a `seq` rnf b
      DoRecStmt a b -> rnf a `seq` rnf b

instance NFData Cmd

instance NFData CompStmt

instance NFData ArithSeq

-- | The type name of a primitive literal, or 'Nothing' for a boxed literal.
primitiveLiteralTypeName :: Literal -> Maybe Text
primitiveLiteralTypeName literal =
  case literal of
    LitSourceSpan _ inner -> primitiveLiteralTypeName inner
    LitInt _ numericType _ -> primitiveNumericTypeName numericType
    LitFloat _ floatType _ -> primitiveFloatTypeName floatType
    LitChar {} -> Nothing
    LitCharHash {} -> Just "Char#"
    LitString {} -> Nothing
    LitStringHash {} -> Just "Addr#"

primitiveFloatTypeName :: FloatType -> Maybe Text
primitiveFloatTypeName floatType =
  case floatType of
    TFractional -> Nothing
    TFloatHash -> Just "Float#"
    TDoubleHash -> Just "Double#"

primitiveNumericTypeName :: NumericType -> Maybe Text
primitiveNumericTypeName numericType =
  case numericType of
    TInteger -> Nothing
    TIntHash -> Just "Int#"
    TWordHash -> Just "Word#"
    TInt8Hash -> Just "Int8#"
    TInt16Hash -> Just "Int16#"
    TInt32Hash -> Just "Int32#"
    TInt64Hash -> Just "Int64#"
    TWord8Hash -> Just "Word8#"
    TWord16Hash -> Just "Word16#"
    TWord32Hash -> Just "Word32#"
    TWord64Hash -> Just "Word64#"
