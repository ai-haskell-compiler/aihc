{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The syntax tree that the type checker gives.
--
-- This tree is a copy of the syntax tree of "Aihc.Resolve.Syntax". The
-- copy has what the type checker found as fields with explicit types:
--
-- * An expression holds its type in a field of its constructor. A
--   variable holds its instantiation on its name.
-- * The wrapper 'ETc' holds an elaboration step of an expression: an
--   instantiation, an abstraction, or a cast. The wrappers 'PTc',
--   'LitTc', and 'DeclTc' hold the information for a whole pattern,
--   literal, or declaration.
-- * Fields such as 'nameTc' and 'ruleTc' hold the information for a name,
--   a rule, a declaration, or a module. Each field has the type of its
--   information.
-- * 'moduleTcDiagnostics' holds the diagnostics of the module.
--
-- The type checker writes this information before the solver has
-- finished. It then has meta variables and evidence variables.
-- "Aihc.Tc.Finalize" puts the solutions in their place. The tree that the
-- type checker gives has only final information.
--
-- The tree keeps the source span wrappers and the source span fields of the
-- parser tree.
--
-- The tree does not use the trees-that-grow idiom. Each phase that needs a
-- different tree has its own copy.
module Aihc.Tc.Syntax
  ( -- * Type checker information
    annotateDecl,
    annotateRhsCast,
    annotateExprCast,
    annotateFunCast,
    annotateSigCast,
    annotateBranchCast,
    annotateGeneratorCast,
    annotateElementCast,
    annotateGuardCast,
    annotateTransformCast,
    addNameTc,
    addNameCast,
    ExprTc (..),
    PatternTc (..),
    PatSynEquations (..),

    -- * Resolutions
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
    procMethodsExprs,
    TcProc (..),
    TcCmd (..),
    TcCmdTop (..),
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

    -- * Literals
    Literal (..),
    peelLiteralSourceSpan,

    -- * Wrapper peeling
    peelDeclSourceSpan,
    peelExprSourceSpan,
    peelPatternSourceSpan,
    peelTypeSourceSpan,
    peelTypeHead,
    peelDoStmtSourceSpan,
    peelDataConSourceSpan,
    dataConTc,
    setDataConTc,
    peelClassDeclItemSourceSpan,
    peelInstanceDeclItemSourceSpan,
    peelGuardQualifierSourceSpan,
    peelCompStmtSourceSpan,
    compStmtTc,
    setCompStmtTc,
    peelArithSeqSourceSpan,
    peelCmdSourceSpan,

    -- * Source spans of the parser tree
    noSourceSpan,
    knownSourceSpan,
    pattern SourceSpan,

    -- * Types of the parser tree
    SourceSpan,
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
    MatchHeadForm (..),
    NameType (..),
    NumericType (..),
    PatSynArgs (..),
    Pragma (..),
    PragmaType (..),
    PragmaUnpackKind (..),
    Role (..),
    RuleActivation (..),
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

import Aihc.Parser.Syntax
  ( SourceSpan,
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
    MatchHeadForm (..),
    NameType (..),
    NumericType (..),
    PatSynArgs (..),
    Pragma (..),
    PragmaType (..),
    PragmaUnpackKind (..),
    Role (..),
    RuleActivation (..),
    TupleFlavor (..),
    TyVarBSpecificity (..),
    TyVarBVisibility (..),
    TypeFamilyInjectivity (..),
    TypeHeadForm (..),
    TypeLiteral (..),
    TypePromotion (..),
    TypeSyntaxForm (..),
    noSourceSpan,
    pattern SourceSpan,
  )
import Aihc.Resolve
  ( Entity (..),
    GlobalName (..),
    ModuleSource,
    PackageId,
    RecKnotVariables (..),
    ResolutionNamespace (..),
    ResolutionResult (..),
    ResolveError (..),
    Resolved (..),
    resolvedOf,
  )
import Aihc.Resolve.Types (knownSourceSpan)
import Aihc.Tc.Annotations
  ( CastDirection (..),
    TcAbstraction,
    TcAnnotated (..),
    TcBinderAnnotation,
    TcBoundTuple,
    TcCastAnnotation,
    TcClassAnnotation,
    TcComposite,
    TcDerivedInstance,
    TcDerivingPlan,
    TcWrapped,
    TcForeignImportAnnotation,
    TcInstanceAnnotation,
    TcInstanceMethodAnnotation,
    TcMatchArityCast,
    TcModuleIdentity,
    TcOccurrence,
    TcPatternAnnotation,
    TcRecStmt,
    TcSection,
    pendingCast,
  )
import Aihc.Tc.Env (DataFamilyInstanceInfo, TypeFamilyInstanceInfo)
import Aihc.Tc.Error (TcDiagnostic)
import Aihc.Tc.Evidence (EvVar)
import Aihc.Tc.Types (TcType, TyCon)
import Control.Applicative ((<|>))
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)

-- | What the type checker found for a whole expression.
data ExprTc
  = -- | The expression is instantiated. The annotation gives the type of
    -- the instance, the type arguments, and the evidence that the
    -- expression is applied to. An application and an expression with a
    -- signature can have it. A variable holds its instantiation on its
    -- name.
    ExprInst !TcOccurrence
  | -- | The expression is checked against a polytype. The annotation gives
    -- the polytype, the type variables, and the evidence that the
    -- expression is abstracted over.
    ExprAbs !TcAbstraction
  | -- | The expression stands where a different type is expected. The
    -- annotation gives the expected type and the wrapper that changes the
    -- expression to it. An eta expansion is such a wrapper.
    ExprWrap !TcWrapped
  | -- | A cast of the expression to a type that an equality proves.
    ExprCast !TcCastAnnotation
  deriving (Eq, Show)

-- | What the type checker found for a whole pattern.
data PatternTc
  = -- | The type of the pattern, with its type arguments and evidence.
    PatternType !TcPatternAnnotation
  | -- | A cast of the pattern to a type that an equality proves.
    PatternCast !TcCastAnnotation
  | -- | The constructor pattern instantiates its type arguments. The
    -- annotation of the instantiation is in the next 'PatternType' wrapper.
    PatternInstantiation
  deriving (Eq, Show)

-- | The checked matcher equation, builder equations, and record field
-- selector equations of a pattern synonym. The desugarer emits them as
-- ordinary functions. A selector pairs its field label with its equation.
data PatSynEquations = PatSynEquations
  { patSynMatcher :: !Match,
    patSynBuilder :: !(Maybe [Match]),
    patSynSelectors :: ![(Text, Match)]
  }
  deriving (Eq, Show)

-- | A literal.
data Literal
  = -- | Source span of the whole literal.
    LitSourceSpan SourceSpan Literal
  | -- | The type of the whole literal.
    LitTc TcType Literal
  | -- | @1@, @1#@, @1#Word8@
    LitInt Integer NumericType Text
  | -- | @1.0@, @1.0#@, @1.0##@
    LitFloat FloatValue FloatType Text
  | -- | @'x'@
    LitChar Char Text
  | -- | @'x'#@
    LitCharHash Char Text
  | -- | @"hello"@
    LitString Text Text
  | -- | @"hello"#@
    LitStringHash Text Text
  deriving (Eq, Show)

-- | Remove the annotation and type checker wrappers of a literal.
peelLiteralSourceSpan :: Literal -> Literal
peelLiteralSourceSpan literal =
  case literal of
    LitSourceSpan _ inner -> peelLiteralSourceSpan inner
    LitTc _ inner -> peelLiteralSourceSpan inner
    _ -> literal

type BinderName = UnqualifiedName

type OperatorName = UnqualifiedName

-- | A name with no source span and no resolution.
mkName :: Maybe Text -> NameType -> Text -> Name
mkName qualifier ty txt = Name qualifier ty txt noSourceSpan Nothing Nothing Nothing

-- | An unqualified name with no source span and no resolution.
mkUnqualifiedName :: NameType -> Text -> UnqualifiedName
mkUnqualifiedName ty txt = UnqualifiedName ty txt noSourceSpan Nothing Nothing

-- | A qualified name from an unqualified name. The name keeps its
-- source span, its resolution, and its type checker information.
qualifyName :: Maybe Text -> UnqualifiedName -> Name
qualifyName qualifier name =
  Name qualifier (unqualifiedNameType name) (unqualifiedNameText name) (unqualifiedNameSourceSpan name) (unqualifiedNameResolution name) (fromTcAnnotation . toTcAnnotation <$> unqualifiedNameTc name) Nothing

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
        RecordCon _ _ _ _ fields -> [fields]
        GadtCon _ _ _ _ (GadtRecordBody fields _) -> [fields]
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

-- | Remove the annotation, error and type checker wrappers of a declaration.
peelDeclSourceSpan :: Decl -> Decl
peelDeclSourceSpan decl =
  case decl of
    DeclSourceSpan _ inner -> peelDeclSourceSpan inner
    DeclTc _ inner -> peelDeclSourceSpan inner
    DeclError _ inner -> peelDeclSourceSpan inner
    _ -> decl

-- | Remove the annotation and type checker wrappers of an expression.
peelExprSourceSpan :: Expr -> Expr
peelExprSourceSpan expr =
  case expr of
    ESourceSpan _ inner -> peelExprSourceSpan inner
    ETc _ inner -> peelExprSourceSpan inner
    _ -> expr

-- | Remove the annotation and type checker wrappers of a pattern.
peelPatternSourceSpan :: Pattern -> Pattern
peelPatternSourceSpan pat =
  case pat of
    PSourceSpan _ inner -> peelPatternSourceSpan inner
    PTc _ inner -> peelPatternSourceSpan inner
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

-- | The checked type of the data constructor of a declaration, under its
-- annotation wrappers.
dataConTc :: DataConDecl -> Maybe TcType
dataConTc decl =
  case peelDataConSourceSpan decl of
    PrefixCon tc _ _ _ _ -> tc
    InfixCon tc _ _ _ _ _ -> tc
    RecordCon tc _ _ _ _ -> tc
    GadtCon tc _ _ _ _ -> tc
    TupleCon tc _ _ _ _ -> tc
    UnboxedSumCon tc _ _ _ _ _ -> tc
    ListCon tc _ _ _ -> tc
    DataConSourceSpan _ _ -> Nothing

-- | Set the checked type of the data constructor of a declaration, under
-- its annotation wrappers.
setDataConTc :: TcType -> DataConDecl -> DataConDecl
setDataConTc ty decl =
  case decl of
    DataConSourceSpan ann inner -> DataConSourceSpan ann (setDataConTc ty inner)
    PrefixCon _ a b c d -> PrefixCon (Just ty) a b c d
    InfixCon _ a b c d e -> InfixCon (Just ty) a b c d e
    RecordCon _ a b c d -> RecordCon (Just ty) a b c d
    GadtCon _ a b c d -> GadtCon (Just ty) a b c d
    TupleCon _ a b c d -> TupleCon (Just ty) a b c d
    UnboxedSumCon _ a b c d e -> UnboxedSumCon (Just ty) a b c d e
    ListCon _ a b c -> ListCon (Just ty) a b c

-- | What the type checker found for a comprehension statement, under its
-- annotation wrappers.
compStmtTc :: CompStmt -> Maybe TcBoundTuple
compStmtTc stmt =
  case peelCompStmtSourceSpan stmt of
    CompGen tc _ _ -> tc
    CompGuard tc _ -> tc
    CompLetDecls tc _ -> tc
    CompThen tc _ -> tc
    CompThenBy tc _ _ -> tc
    CompGroupUsing tc _ -> tc
    CompGroupByUsing tc _ _ -> tc
    CompSourceSpan _ _ -> Nothing

-- | Set the annotation of a comprehension statement, under its annotation
-- wrappers.
setCompStmtTc :: TcBoundTuple -> CompStmt -> CompStmt
setCompStmtTc item stmt =
  case stmt of
    CompSourceSpan ann inner -> CompSourceSpan ann (setCompStmtTc item inner)
    CompGen _ pat expr -> CompGen (Just item) pat expr
    CompGuard _ expr -> CompGuard (Just item) expr
    CompLetDecls _ decls -> CompLetDecls (Just item) decls
    CompThen _ function -> CompThen (Just item) function
    CompThenBy _ function key -> CompThenBy (Just item) function key
    CompGroupUsing _ function -> CompGroupUsing (Just item) function
    CompGroupByUsing _ key function -> CompGroupByUsing (Just item) key function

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
    CmdTc _ inner -> peelCmdSourceSpan inner
    CmdTop _ inner -> peelCmdSourceSpan inner
    _ -> cmd

-- | Remove the annotation and knot wrappers of a statement.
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
    -- | What the resolver found for this occurrence. 'Nothing' when the
    -- resolver does not resolve a name in this position.
    nameResolution :: Maybe ResolutionResult,
    -- | The type that the type checker found for this occurrence, with its
    -- type arguments and evidence.
    nameTc :: Maybe TcOccurrence,
    -- | The cast of this occurrence to a type that an equality proves. A
    -- method name of a statement and the operator of a section can have
    -- it, because they have no expression node.
    nameCast :: Maybe TcCastAnnotation
  }
  deriving (Eq, Show)

-- | An unqualified identifier or operator.
-- Examples: @map@, @Just@, @:+:@.
data UnqualifiedName = UnqualifiedName
  { unqualifiedNameType :: NameType,
    unqualifiedNameText :: Text,
    unqualifiedNameSourceSpan :: SourceSpan,
    -- | What the resolver found for this binder or occurrence. 'Nothing'
    -- when the resolver does not resolve a name in this position.
    unqualifiedNameResolution :: Maybe ResolutionResult,
    -- | The type that the type checker found for this binder or
    -- occurrence.
    unqualifiedNameTc :: Maybe TcBinderAnnotation
  }
  deriving (Eq, Show)

-- | A whole Haskell module.
-- Example: @module M (x) where import Data.List; x = 1@.
data Module = Module
  { moduleSourceSpan :: SourceSpan,
    -- | The source of the spans of the module and of its diagnostics. The
    -- type checker sets it.
    moduleSource :: ModuleSource,
    -- | The package and the name of the module. The type checker sets it.
    moduleIdentity :: Maybe TcModuleIdentity,
    moduleHead :: Maybe ModuleHead,
    moduleLanguagePragmas :: [ExtensionSetting],
    moduleImports :: [ImportDecl],
    moduleDecls :: [Decl],
    -- | The diagnostics of the module. Each list is one group of
    -- diagnostics that the type checker gave at one time, in order.
    moduleTcDiagnostics :: [[TcDiagnostic]]
  }
  deriving (Show)

-- | The optional @module ... where@ header.
-- Example: @module M (x, type T) where@.
data ModuleHead = ModuleHead
  { moduleHeadSourceSpan :: SourceSpan,
    moduleHeadName :: Text,
    moduleHeadWarningPragma :: Maybe Pragma,
    moduleHeadExports :: Maybe [ExportSpec]
  }
  deriving (Eq, Show)

-- | A member bundled with a parent import or export.
-- Example: @Just@ in @Maybe(Just, Nothing)@.
data IEBundledMember = IEBundledMember
  { ieBundledMemberNamespace :: Maybe IEBundledNamespace,
    ieBundledMemberName :: Name
  }
  deriving (Eq, Show)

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
  deriving (Eq, Show)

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
  deriving (Eq, Show)

-- | An optional import list or hiding list.
-- Examples: @(map, foldr)@ and @hiding (map)@.
data ImportSpec = ImportSpec
  { importSpecSourceSpan :: SourceSpan,
    importSpecHiding :: Bool,
    importSpecItems :: [ImportItem]
  }
  deriving (Eq, Show)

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
  deriving (Eq, Show)

-- | A top-level declaration.
data Decl
  = -- | Source span of the whole declaration.
    DeclSourceSpan SourceSpan Decl
  | -- | The type of the whole declaration.
    DeclTc TcType Decl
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
  deriving (Eq, Show)

-- | One rewrite rule of a @RULES@ pragma.
-- Example: @"map/map" [2] forall f g xs. map f (map g xs) = map (f . g) xs@.
data RuleDecl = RuleDecl
  { ruleSourceSpan :: SourceSpan,
    -- | The type that the type checker found for the rule.
    ruleTc :: Maybe TcType,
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
  deriving (Eq, Show)

-- | One pattern variable of a rule, bound by @forall@.
-- Examples: @xs@ and @(g :: forall b. (a -> b -> b) -> b -> b)@.
data RuleBinder = RuleBinder
  { ruleBinderSourceSpan :: SourceSpan,
    -- | The type that the type checker found for the binder.
    ruleBinderTc :: Maybe TcType,
    ruleBinderName :: UnqualifiedName,
    ruleBinderType :: Maybe Type
  }
  deriving (Eq, Show)

-- | Multiplicity tag on a let/where pattern binding.
-- Corresponds to @x = e@ (no tag), @%1 x = e@ (linear), @%m x = e@ (explicit).
data MultiplicityTag
  = -- | @x = e@
    NoMultiplicityTag
  | -- | @%1 x = e@
    LinearMultiplicityTag
  | -- | @%m x = e@
    ExplicitMultiplicityTag Type
  deriving (Eq, Show)

-- | A value binding.
data ValueDecl
  = -- | @f x y = body@
    FunctionBind BinderName [Match]
  | -- | @pat = body@ or @%1 pat = body@
    PatternBind MultiplicityTag Pattern (Rhs Expr)
  deriving (Eq, Show)

-- | One equation of a function or pattern synonym.
-- Examples: @f x = x@ and @x :+: y = z@.
data Match = Match
  { matchSourceSpan :: SourceSpan,
    -- | The cast that gives the equation the arity of its type. Only the
    -- first equation of a function can have it. The type checker sets it.
    matchArityCast :: Maybe TcMatchArityCast,
    matchHeadForm :: MatchHeadForm,
    matchPats :: [Pattern],
    matchRhs :: Rhs Expr
  }
  deriving (Eq, Show)

-- | Pattern synonym declaration direction.
data PatSynDir
  = -- | @pattern P x <- pat@
    PatSynUnidirectional
  | -- | @pattern P x = pat@
    PatSynBidirectional
  | -- | @pattern P x <- pat where P x = expr@
    PatSynExplicitBidirectional [Match]
  deriving (Eq, Show)

-- | Pattern synonym declaration.
-- Example: @pattern JustOne x = Just [x]@.
data PatSynDecl = PatSynDecl
  { patSynDeclName :: UnqualifiedName,
    patSynDeclArgs :: PatSynArgs,
    patSynDeclPat :: Pattern,
    patSynDeclDir :: PatSynDir,
    -- | The checked equations of the pattern synonym. The type checker
    -- sets them.
    patSynDeclEquations :: Maybe PatSynEquations
  }
  deriving (Eq, Show)

-- | The right-hand side of a binding, case alternative, or lambda case.
data Rhs body
  = -- | @= body@ with an optional @where@ clause. The second list holds
    -- the casts of the right-hand side. The type checker sets them.
    UnguardedRhs SourceSpan [TcCastAnnotation] body (Maybe [Decl])
  | -- | Guarded equations such as @| x > 0 = body@.
    GuardedRhss SourceSpan [TcCastAnnotation] [GuardedRhs body] (Maybe [Decl])
  deriving (Eq, Show)

-- | One guarded branch.
-- Example: @| x > 0 = x@.
data GuardedRhs body = GuardedRhs
  { guardedRhsSourceSpan :: SourceSpan,
    guardedRhsGuards :: [GuardQualifier],
    guardedRhsBody :: body
  }
  deriving (Eq, Show)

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
  deriving (Eq, Show)

-- | One record field occurrence.
-- Examples: @x = 1@ in @T { x = 1 }@ and @x@ in @T { x }@.
data RecordField a = RecordField
  { recordFieldName :: Name,
    recordFieldValue :: a,
    recordFieldPun :: Bool
  }
  deriving (Eq, Show)

-- | The names that the match of a literal pattern uses.
data LiteralMatch
  = -- | A literal of a fixed type, such as @'x'@, or a string literal
    -- without @OverloadedStrings@. The match uses no name.
    LiteralMatchFixed
  | -- | A primitive literal, such as @1#@. The name is its primitive type.
    LiteralMatchPrimitive Name
  | -- | An overloaded literal, such as @1@ or @1.5@.
    LiteralMatchOverloaded OverloadedLiteralMatch
  deriving (Eq, Show)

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
  deriving (Eq, Show)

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
  deriving (Eq, Show)

-- | The names of a list pattern under @OverloadedLists@.
-- The match applies @toList@ to the scrutinee. A bidirectional pattern
-- synonym builds its value with @fromListN@.
data ListMatch = ListMatch
  { listMatchToList :: Name,
    listMatchFromListN :: Name
  }
  deriving (Eq, Show)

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
  deriving (Eq, Show)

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
  | -- | What the type checker found for the whole pattern.
    PTc PatternTc Pattern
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
  deriving (Eq, Show)

-- | The binders introduced by a @forall@.
-- Example: @forall a b. a -> b -> a@.
data ForallTelescope = ForallTelescope
  { forallTelescopeVisibility :: ForallVis,
    forallTelescopeBinders :: [TyVarBinder]
  }
  deriving (Eq, Show)

-- | The kind of a function arrow.
-- @ArrowUnrestricted@ is the ordinary @->@.
-- @ArrowLinear@ is @%1 ->@ (or its Unicode equivalent @⊸@).
-- @ArrowExplicit ty@ is @%m ->@ for an arbitrary multiplicity type @m@.
data ArrowKind
  = ArrowUnrestricted
  | ArrowLinear
  | ArrowExplicit Type
  deriving (Eq, Show)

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
  deriving (Eq, Show)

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
  deriving (Eq, Show)

-- | The head of a declaration that binds a type constructor or class.
data BinderHead name
  = -- | @T a b@
    PrefixBinderHead name [TyVarBinder]
  | -- | @a :+: b@
    InfixBinderHead TyVarBinder name TyVarBinder [TyVarBinder]
  deriving (Eq, Show)

-- | A @type role@ declaration.
-- Example: @type role T nominal representational@.
data RoleAnnotation = RoleAnnotation
  { roleAnnotationName :: UnqualifiedName,
    roleAnnotationRoles :: [Role]
  }
  deriving (Eq, Show)

-- | A @type@ synonym declaration.
-- Example: @type Pair a = (a, a)@.
data TypeSynDecl = TypeSynDecl
  { typeSynHead :: BinderHead UnqualifiedName,
    typeSynBody :: Type
  }
  deriving (Eq, Show)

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
  deriving (Eq, Show)

-- | The result signature on a type family head.
data TypeFamilyResultSig
  = -- | @type family F a :: Type@
    TypeFamilyKindSig Type
  | -- | @type family F a = r@
    TypeFamilyTyVarSig TyVarBinder
  | -- | @type family F a = r | r -> a@
    TypeFamilyInjectiveSig TyVarBinder TypeFamilyInjectivity
  deriving (Eq, Show)

-- | One equation in a closed type family: @[forall binders.] LhsType = RhsType@
-- Example: @forall a. F [a] = Maybe a@.
data TypeFamilyEq = TypeFamilyEq
  { typeFamilyEqSourceSpan :: SourceSpan,
    typeFamilyEqForall :: [TyVarBinder],
    typeFamilyEqHeadForm :: TypeHeadForm,
    typeFamilyEqLhs :: Type,
    typeFamilyEqRhs :: Type
  }
  deriving (Eq, Show)

-- | Data family declaration (standalone or associated in a class body).
-- Example: @data family DF a :: Type@.
data DataFamilyDecl = DataFamilyDecl
  { dataFamilyDeclHead :: BinderHead UnqualifiedName,
    -- | Optional result kind annotation (@:: Kind@)
    dataFamilyDeclKind :: Maybe Type
  }
  deriving (Eq, Show)

-- | Type family instance: @type [instance] [forall binders.] LhsType = RhsType@
-- Example: @type instance F Int = Bool@.
data TypeFamilyInst = TypeFamilyInst
  { typeFamilyInstForall :: [TyVarBinder],
    typeFamilyInstHeadForm :: TypeHeadForm,
    typeFamilyInstLhs :: Type,
    typeFamilyInstRhs :: Type,
    -- | The checked equation of the instance. The type checker sets it.
    typeFamilyInstInfo :: Maybe TypeFamilyInstanceInfo
  }
  deriving (Eq, Show)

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
    dataFamilyInstDeriving :: [DerivingClause],
    -- | The checked facts of the instance. The type checker sets them.
    dataFamilyInstInfo :: Maybe DataFamilyInstanceInfo
  }
  deriving (Eq, Show)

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
  deriving (Eq, Show)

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
  deriving (Eq, Show)

-- | A data constructor declaration. The first field of each constructor
-- is the checked type of the data constructor. The type checker sets it.
data DataConDecl
  = -- | Source span of the whole constructor declaration.
    DataConSourceSpan SourceSpan DataConDecl
  | -- | @Just a@
    PrefixCon (Maybe TcType) [TyVarBinder] [Type] UnqualifiedName [BangType]
  | -- | @a :+: b@
    InfixCon (Maybe TcType) [TyVarBinder] [Type] BangType UnqualifiedName BangType
  | -- | @MkT { x :: Int, y :: Bool }@
    RecordCon (Maybe TcType) [TyVarBinder] [Type] UnqualifiedName [FieldDecl]
  | -- | GADT-style constructor: @Con :: forall a. Ctx => Type@
    -- The list of names supports multiple constructors: @T1, T2 :: Type@
    GadtCon (Maybe TcType) [ForallTelescope] [Type] [UnqualifiedName] GadtBody
  | -- | Tuple-style constructor: @()@, @(a,b)@, @(# #)@, @(# a,b #)@
    TupleCon (Maybe TcType) [TyVarBinder] [Type] TupleFlavor [BangType]
  | -- | Unboxed sum constructor: @(# a | #)@, @(# | b #)@
    -- Fields: forall vars, context, position (1-based), total arity, field type
    UnboxedSumCon (Maybe TcType) [TyVarBinder] [Type] Int Int BangType
  | -- | List constructor: @[]@. The name is the built-in list syntax.
    ListCon (Maybe TcType) [TyVarBinder] [Type] Name
  deriving (Eq, Show)

-- | Body of a GADT constructor after the @::@ and optional forall/context
-- Examples: @MkT :: a -> T a@ and @MkT :: { field :: a } -> T a@.
data GadtBody
  = -- | Prefix body: each argument is paired with its outgoing arrow kind.
    -- E.g. @a -> b %1 -> T a@ gives @[(a, ArrowUnrestricted), (b, ArrowLinear)]@ with result @T a@.
    GadtPrefixBody [(BangType, ArrowKind)] Type
  | -- | Record body: @{ field :: Type } -> T a@
    GadtRecordBody [FieldDecl] Type
  deriving (Eq, Show)

-- | A field or constructor argument type with strictness/laziness markers.
-- Examples: @a@, @!a@, @~a@, and @{-# UNPACK #-} !Int@.
data BangType = BangType
  { bangSourceSpan :: SourceSpan,
    bangPragmas :: [Pragma],
    bangStrict :: Bool,
    bangLazy :: Bool,
    bangType :: Type
  }
  deriving (Eq, Show)

-- | A record field declaration.
-- Example: @x, y :: Int@ in @data T = MkT { x, y :: Int }@.
data FieldDecl = FieldDecl
  { fieldSourceSpan :: SourceSpan,
    fieldNames :: [UnqualifiedName],
    -- | Optional multiplicity annotation, e.g. @x %'Many :: a@.
    fieldMultiplicity :: Maybe Type,
    fieldType :: BangType,
    -- | The checked type of the selector of each field name that has a
    -- selector, by field name. The System FC desugarer gives the desugared
    -- selector this type, so that the selector has the type that each use
    -- of the selector instantiates. The type checker sets it.
    fieldSelectorTypes :: [(Text, TcType)]
  }
  deriving (Eq, Show)

-- | One @deriving@ clause.
-- Examples: @deriving Show@ and @deriving stock (Eq, Ord)@.
data DerivingClause = DerivingClause
  { derivingStrategy :: Maybe DerivingStrategy,
    derivingClasses :: Either Name [Type],
    -- | The checked plans of the instances that the clause generates. The
    -- type checker sets them.
    derivingPlans :: [TcDerivingPlan]
  }
  deriving (Eq, Show)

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
  deriving (Eq, Show)

-- | A standalone deriving declaration.
-- Example: @deriving stock instance Show a => Show (T a)@.
data StandaloneDerivingDecl = StandaloneDerivingDecl
  { standaloneDerivingStrategy :: Maybe DerivingStrategy,
    standaloneDerivingPragmas :: [Pragma],
    standaloneDerivingWarning :: Maybe Pragma,
    standaloneDerivingForall :: [TyVarBinder],
    standaloneDerivingContext :: [Type],
    standaloneDerivingHead :: Type,
    -- | The checked plan of the instance that the declaration generates.
    -- The type checker sets it.
    standaloneDerivingPlan :: Maybe TcDerivingPlan
  }
  deriving (Eq, Show)

-- | A class declaration.
-- Example: @class (Eq a) => C a where f :: a -> Bool@.
data ClassDecl = ClassDecl
  { classDeclContext :: Maybe [Type],
    classDeclHead :: BinderHead UnqualifiedName,
    classDeclFundeps :: [FunctionalDependency],
    classDeclItems :: [ClassDeclItem],
    -- | The checked facts of the class. The type checker sets them.
    classDeclTc :: Maybe TcClassAnnotation
  }
  deriving (Eq, Show)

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
  | -- | A default method body such as @f x = True@, with the checked type
    -- of the default method.
    ClassItemDefault (Maybe TcInstanceMethodAnnotation) ValueDecl
  | -- | @type family F a@
    ClassItemTypeFamilyDecl TypeFamilyDecl
  | -- | @data family DF a@
    ClassItemDataFamilyDecl DataFamilyDecl
  | -- | @type F Int = Bool@
    ClassItemDefaultTypeInst TypeFamilyInst
  | -- | A pragma inside the class body, such as @{-# MINIMAL f #-}@.
    ClassItemPragma Pragma
  deriving (Eq, Show)

-- | An instance declaration.
-- Example: @instance Show a => Show [a] where show = ...@.
data InstanceDecl = InstanceDecl
  { instanceDeclPragmas :: [Pragma],
    instanceDeclWarning :: Maybe Pragma,
    instanceDeclForall :: [TyVarBinder],
    instanceDeclContext :: [Type],
    instanceDeclHead :: Type,
    instanceDeclItems :: [InstanceDeclItem],
    -- | The @noMethodBindingError@ function that the resolver found in the
    -- built-in scope, if it found it.
    instanceDeclNoMethodError :: Maybe Name,
    -- | The checked facts of the instance. The type checker sets them.
    instanceDeclTc :: Maybe TcInstanceAnnotation,
    -- | The origin of an instance that @deriving@ generated. An instance of
    -- the source does not have it.
    instanceDeclDerived :: Maybe TcDerivedInstance
  }
  deriving (Eq, Show)

-- | An item inside an instance body.
data InstanceDeclItem
  = -- | Source span of the whole instance item.
    InstanceItemSourceSpan SourceSpan InstanceDeclItem
  | -- | A resolve error for the whole instance item.
    InstanceItemError ResolveError InstanceDeclItem
  | -- | A method body such as @show x = ...@, with the checked type of
    -- the method.
    InstanceItemBind (Maybe TcInstanceMethodAnnotation) ValueDecl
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
  deriving (Eq, Show)

-- | A foreign import or export declaration.
-- Example: @foreign import ccall "puts" puts :: CString -> IO CInt@.
data ForeignDecl = ForeignDecl
  { foreignDirection :: ForeignDirection,
    foreignCallConv :: CallConv,
    foreignSafety :: Maybe ForeignSafety,
    foreignEntity :: ForeignEntitySpec,
    foreignName :: UnqualifiedName,
    foreignType :: Type,
    -- | The checked plan of a @ccall@ or @capi@ import. The type checker
    -- sets it.
    foreignPlan :: Maybe TcForeignImportAnnotation
  }
  deriving (Eq, Show)

-- | An expression.
data Expr
  = -- | Source span of the whole expression.
    ESourceSpan SourceSpan Expr
  | -- | What the type checker found for the whole expression.
    ETc ExprTc Expr
  | -- | @x@ or @Data.List.map@
    EVar Name
  | -- | @?x@
    EImplicitParam (Maybe TcOccurrence) Text
  | -- | @type T@ in a term position.
    ETypeSyntax TypeSyntaxForm Type
  | -- | @1@, @1#@, @1#Word8@
    EInt (Maybe TcOccurrence) LiteralSyntax Integer NumericType Text
  | -- | @1.0@, @1.0#@, @1.0##@
    EFloat (Maybe TcOccurrence) LiteralSyntax FloatValue FloatType Text
  | -- | @'x'@
    EChar (Maybe TcOccurrence) Char Text
  | -- | @'x'#@. The name is the type @Char#@.
    ECharHash (Maybe TcOccurrence) Name Char Text
  | -- | @"hello"@. Under @OverloadedStrings@, the name is @fromString@.
    EString (Maybe TcOccurrence) (Maybe Name) Text Text
  | -- | @"hello"#@. The name is the type @Addr#@.
    EStringHash (Maybe TcOccurrence) Name Text Text
  | -- | @#name@ under @OverloadedLabels@. The name is @fromLabel@.
    EOverloadedLabel (Maybe TcType) Name Text Text
  | -- | @[qq| body |]@
    EQuasiQuote (Maybe TcType) Text Text
  | -- | @if c then t else e@. The type is the type of the expression. The
    -- type checker sets it. Under @RebindableSyntax@, the name is
    -- @ifThenElse@.
    EIf (Maybe TcType) (Maybe Name) Expr Expr Expr
  | -- | @if | g1 -> e1 | g2 -> e2@. The type is the type of the
    -- expression. The type checker sets it.
    EMultiWayIf (Maybe TcType) [GuardedRhs Expr]
  | -- | @\x y -> body@. The type is the function type of the lambda. The
    -- type checker sets it.
    ELambdaPats (Maybe TcType) [Pattern] Expr
  | -- | @\case { p -> e }@. The type is the function type of the lambda.
    -- The type checker sets it.
    ELambdaCase (Maybe TcType) [CaseAlt Expr]
  | -- | @\cases { p q -> e }@. The type is the function type of the
    -- lambda. The type checker sets it.
    ELambdaCases (Maybe TcType) [LambdaCaseAlt]
  | -- | @a + b@
    EInfix Expr Name Expr
  | -- | @f -> pat@ inside parentheses: the view-pattern arrow.
    -- The arrow is grammar, not an operator that a scope can bind, so it
    -- gets its own constructor.  'checkPattern' turns this into 'PView'.
    EViewPat Expr Expr
  | -- | @-x@. The name is @negate@.
    ENegate (Maybe TcType) Name Expr
  | -- | @(x +)@
    ESectionL (Maybe TcSection) Expr Name
  | -- | @(+ x)@
    ESectionR (Maybe TcSection) Name Expr
  | -- | @let x = 1 in x@
    ELetDecls [Decl] Expr
  | -- | @case x of { Just y -> y }@. The type is the type of the
    -- expression. The type checker sets it.
    ECase (Maybe TcType) Expr [CaseAlt Expr]
  | -- | @do { x <- mx; pure x }@, @mdo { ... }@, or @M.do { ... }@. The
    -- type is the type of the block. The type checker sets it.
    EDo (Maybe TcType) [DoStmt Expr] DoFlavor
  | -- | @[x | x <- xs, x > 0]@
    EListComp (Maybe TcComposite) Expr [CompStmt]
  | -- | @[x + y | x <- xs | y <- ys]@
    EListCompParallel (Maybe TcComposite) Expr [[CompStmt]]
  | -- | @[1,3 .. 9]@. Under @OverloadedLists@, the name is @fromList@.
    EArithSeq (Maybe TcType) (Maybe Name) ArithSeq
  | -- | @T { x = 1, y, .. }@
    ERecordCon Name [RecordField Expr] Bool -- Bool: wildcard present
  | -- | @r { x = 1 }@
    ERecordUpd Expr [RecordField Expr]
  | -- | @a.b@ under @OverloadedRecordDot@. The first name is @getField@.
    EGetField (Maybe TcType) Name Expr Name
  | -- | @(.b)@ or @(.b.c)@ under @OverloadedRecordDot@. The first name is
    -- @getField@.
    EGetFieldProjection (Maybe TcSection) Name [Name]
  | -- | @(expr :: ty)@
    ETypeSig Expr Type
  | -- | @(expr)@
    EParen Expr
  | -- | @[x, y]@. The first name is the list syntax. Under
    -- @OverloadedLists@, the second name is @fromListN@.
    EList (Maybe TcOccurrence) Name (Maybe Name) [Expr]
  | -- | @(x, y)@, @(, y)@, or @(# x | #)@. The name is the tuple syntax.
    ETuple (Maybe TcComposite) Name TupleFlavor [Maybe Expr]
  | -- | @(# | x | #)@
    EUnboxedSum (Maybe TcComposite) Int Int Expr
  | -- | @f \@Type@
    ETypeApp Expr Type
  | -- | @f x@
    EApp Expr Expr
  | -- Template Haskell quotes

    -- | @[| expr |]@ or @[e| expr |]@
    ETHExpQuote (Maybe TcType) Expr
  | -- | @[|| expr ||]@ or @[e|| expr ||]@
    ETHTypedQuote (Maybe TcType) Expr
  | -- | @[d| decls |]@
    ETHDeclQuote (Maybe TcType) [Decl]
  | -- | @[t| type |]@
    ETHTypeQuote (Maybe TcType) Type
  | -- | @[p| pat |]@
    ETHPatQuote (Maybe TcType) Pattern
  | -- | @'expr@ in the term namespace.
    ETHNameQuote (Maybe TcType) Expr
  | -- | @''Type@ in the type namespace.
    ETHTypeNameQuote (Maybe TcType) Type
  | -- Template Haskell splices

    -- | @$expr@ or @$(expr)@
    ETHSplice Expr
  | -- | @$$expr@ or @$$(expr)@
    ETHTypedSplice Expr
  | -- Arrow notation (Arrows extension)

    -- | @proc pat -> cmd@. The methods are 'Nothing' for an expression that
    -- the resolver did not resolve.
    EProc (Maybe TcProc) (Maybe ProcMethods) Pattern Cmd
  | -- | @static e@ (StaticPointers extension). The name is the
    -- @staticForm@ syntax term. The type is the type of the static form.
    EStatic (Maybe TcType) Name Expr
  | -- | @{-# SCC foo #-} expr@
    EPragma Pragma Expr
  deriving (Eq, Show)

-- | One @case@ or @\case@ alternative.
-- Example: @Just x -> x@.
data CaseAlt body = CaseAlt
  { caseAltSourceSpan :: SourceSpan,
    caseAltPattern :: Pattern,
    caseAltRhs :: Rhs body
  }
  deriving (Eq, Show)

-- | One multi-argument @\cases@ alternative.
-- Example: @Just x y -> x + y@.
data LambdaCaseAlt = LambdaCaseAlt
  { lambdaCaseAltSourceSpan :: SourceSpan,
    lambdaCaseAltPats :: [Pattern],
    lambdaCaseAltRhs :: Rhs Expr
  }
  deriving (Eq, Show)

-- | A statement inside a @do@ block.
data DoStmt body
  = -- | Source span of the whole do-statement.
    DoSourceSpan SourceSpan (DoStmt body)
  | -- | The knot variables of a @rec@ segment of an @mdo@ block.
    DoRecKnot RecKnotVariables (DoStmt body)
  | -- | @pat <- expr@. The methods are 'Nothing' for the last statement of
    -- a block and for a statement that the resolver did not resolve.
    DoBind (Maybe DoBindMethods) Pattern body
  | -- | @let decls@
    DoLetDecls [Decl]
  | -- | A bare expression statement such as @print x@. The name is the
    -- @>>@ method that sequences the statement. It is 'Nothing' for the
    -- last statement of a block and for a statement that the resolver did
    -- not resolve.
    DoExpr (Maybe Name) body
  | -- | @rec { stmts }@. The first field is what the type checker found
    -- for the statement. The methods are 'Nothing' for a statement that the
    -- resolver did not resolve.
    DoRecStmt (Maybe TcRecStmt) (Maybe DoRecMethods) [DoStmt body]
  deriving (Eq, Show)

-- | The methods of the desugaring of a bind statement.
data DoBindMethods = DoBindMethods
  { -- | The @>>=@ method that sequences the statement.
    doBindMethod :: Name,
    -- | The @fail@ method, when the pattern can fail to match.
    doBindFail :: Maybe Name
  }
  deriving (Eq, Show)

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
  deriving (Eq, Show)

-- | The names of the methods of a @rec@ statement.
doRecMethodsNames :: DoRecMethods -> [Name]
doRecMethodsNames (DoRecMethods mfix return' bind) = [mfix, return', bind]

-- | The methods of the desugaring of a @proc@ expression. One table
-- applies to the whole command of the expression. A @proc@ expression in
-- an expression of the command has its own table.
--
-- Each method is an expression, because the type checker checks it against
-- a polytype for the arrow type @a@ of the @proc@ expression. The checked
-- expression abstracts over the type variables of that polytype. Thus the
-- desugarer can apply one method to different types.
data ProcMethods = ProcMethods
  { -- | The @arr@ method that makes an arrow from a function. Its type is
    -- @forall b c. (b -> c) -> a b c@.
    procArr :: Expr,
    -- | The @>>>@ method that composes two arrows. Its type is
    -- @forall b c d. a b c -> a c d -> a b d@.
    procCompose :: Expr,
    -- | The @first@ method that keeps the environment beside an arrow. Its
    -- type is @forall b c d. a b c -> a (b, d) (c, d)@.
    procFirst :: Expr,
    -- | The @app@ method, when the command has an application with
    -- @-\<\<@. Its type is @forall b c. a (a b c, b) c@.
    procApp :: Maybe Expr,
    -- | The expressions of a choice, when the command has an @if@ or a
    -- @case@ command.
    procChoice :: Maybe ProcChoice,
    -- | The @loop@ method, when the command has a @rec@ statement. Its type
    -- is @forall b c d. a (b, d) (c, d) -> a b c@.
    procLoop :: Maybe Expr
  }
  deriving (Eq, Show)

-- | The methods of a @proc@ expression.
procMethodsExprs :: ProcMethods -> [Expr]
procMethodsExprs (ProcMethods arr compose first app choice loop) =
  [arr, compose, first] <> catMaybes [app] <> maybe [] procChoiceExprs choice <> catMaybes [loop]

-- | The expressions that the desugaring of an @if@ or a @case@ command
-- uses. The desugaring sends the input of the command to one branch. A
-- value of the type @Either@ says which branch gets the input.
data ProcChoice = ProcChoice
  { -- | The @|||@ method that joins the arrows of two branches. Its type is
    -- @forall b c d. a b d -> a c d -> a (Either b c) d@.
    choiceMethod :: Expr,
    -- | The @Left@ constructor. Its type is @forall b c. b -> Either b c@.
    choiceLeft :: Expr,
    -- | The @Right@ constructor. Its type is @forall b c. c -> Either b c@.
    choiceRight :: Expr
  }
  deriving (Eq, Show)

-- | The expressions of a choice.
procChoiceExprs :: ProcChoice -> [Expr]
procChoiceExprs (ProcChoice method left right) = [method, left, right]

-- | What the type checker found for a @proc@ expression.
data TcProc = TcProc
  { -- | The type of the expression: the arrow type applied to the type of
    -- the pattern and to the result type of the command.
    tcProcType :: !TcType,
    -- | The arrow type @a@ of the expression.
    tcProcArrow :: !TcType,
    -- | The unit type. The desugarer uses it for an empty environment and
    -- for an empty argument stack.
    tcProcUnit :: !TcType,
    -- | The type constructor of a pair. The desugarer uses it for the
    -- environment of a command and for the input of its arrow.
    tcProcPair :: !TyCon,
    -- | The type constructor @Either@, when the command has an @if@ or a
    -- @case@ command. The desugarer uses it for the input of a choice.
    tcProcEither :: !(Maybe TyCon)
  }
  deriving (Eq, Show)

-- | What the type checker found for an arrow command.
data TcCmd = TcCmd
  { -- | The type of the argument stack of the command. It is the unit type
    -- for a command with no arguments.
    tcCmdStack :: !TcType,
    -- | The result type of the command.
    tcCmdResult :: !TcType
  }
  deriving (Eq, Show)

-- | What the type checker found for an operand of a control operator. An
-- operand has its own arrow type. Thus, it has its own checked methods.
data TcCmdTop = TcCmdTop
  { -- | The arrow type of the operand.
    tcCmdTopArrow :: !TcType,
    -- | The methods of the @proc@ expression, checked for this arrow type.
    tcCmdTopMethods :: !ProcMethods,
    -- | The type constructor @Either@, as in 'tcProcEither'.
    tcCmdTopEither :: !(Maybe TyCon)
  }
  deriving (Eq, Show)

-- | Arrow command type (used inside 'proc' expressions).
-- Commands mirror expressions but live in a separate namespace so the
-- pretty-printer knows not to parenthesise @do { … }@ as an infix LHS.
data Cmd
  = -- | Source span of the whole command.
    CmdSourceSpan SourceSpan Cmd
  | -- | What the type checker found for the whole command.
    CmdTc TcCmd Cmd
  | -- | @exp -\< exp@ or @exp -\<\< exp@
    CmdArrApp Expr ArrAppType Expr
  | -- | An operand of a control operator, with what the type checker found
    -- for it. The command in it can have an arrow type of its own.
    CmdTop TcCmdTop Cmd
  | -- | Command-level infix: @cmd1 op cmd2@. The operator is an expression,
    -- because the type checker checks it against a polytype. For the
    -- arrow types @a1@, @a2@, and @a@, the polytype is
    -- @forall e. a1 (e, s1) t1 -> a2 (e, s2) t2 -> a (e, s) t@.
    -- The checked expression abstracts over the environment type @e@.
    CmdInfix Cmd Expr Cmd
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
  deriving (Eq, Show)

-- | A statement inside a list comprehension. The first field of each
-- constructor is the annotation that the type checker sets: the type of
-- the tuple of the bound variables. The first statement of a parallel
-- branch and each transform statement have it.
data CompStmt
  = -- | Source span of the whole comprehension statement.
    CompSourceSpan SourceSpan CompStmt
  | -- | @x <- xs@
    CompGen (Maybe TcBoundTuple) Pattern Expr
  | -- | @x > 0@
    CompGuard (Maybe TcBoundTuple) Expr
  | -- | @let y = f x@
    CompLetDecls (Maybe TcBoundTuple) [Decl]
  | -- | @then f@ (TransformListComp)
    CompThen (Maybe TcBoundTuple) Expr
  | -- | @then f by e@ (TransformListComp)
    CompThenBy (Maybe TcBoundTuple) Expr Expr
  | -- | @then group using f@ (TransformListComp)
    CompGroupUsing (Maybe TcBoundTuple) Expr
  | -- | @then group by e using f@ (TransformListComp)
    CompGroupByUsing (Maybe TcBoundTuple) Expr Expr
  deriving (Eq, Show)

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
  deriving (Eq, Show)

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

-- | Wrap a declaration with its checked type.
annotateDecl :: TcType -> Decl -> Decl
annotateDecl = DeclTc

-- | Cast a right-hand side onto the right type of its wanted equality.
annotateRhsCast :: TcType -> EvVar -> Rhs body -> Rhs body
annotateRhsCast ty evidence rhs =
  let info = pendingCast CastToRight ty evidence
   in case rhs of
        UnguardedRhs annotations infos body locals -> UnguardedRhs annotations (info : infos) body locals
        GuardedRhss annotations infos bodies locals -> GuardedRhss annotations (info : infos) bodies locals

-- | Cast an expression onto the left type of its wanted equality. An
-- application argument is checked as @expected ~ actual@, so a given
-- equality that proves it runs backwards for the argument itself.
annotateExprCast :: TcType -> EvVar -> Expr -> Expr
annotateExprCast ty evidence =
  ETc (ExprCast (pendingCast CastToLeft ty evidence))

-- | Cast an expression onto the right type of its wanted equality. The
-- function of an application whose type is not syntactically an arrow is
-- equated as @actual ~ (argument -> result)@, so the proof runs forwards
-- for the function itself.
annotateFunCast :: TcType -> EvVar -> Expr -> Expr
annotateFunCast ty evidence =
  ETc (ExprCast (pendingCast CastToRight ty evidence))

-- | Cast an annotated expression onto its signature type. The expression
-- is equated as @actual ~ signature@, so the proof runs forwards. A given
-- equality can be what proves it: with the given @d ~ Maybe x@ the
-- expression @Proxy :: Proxy d@ has the type @Proxy (Maybe x)@ where it
-- stands, and FC needs the cast onto @Proxy d@.
annotateSigCast :: TcType -> EvVar -> Expr -> Expr
annotateSigCast ty evidence =
  ETc (ExprCast (pendingCast CastToRight ty evidence))

-- | Cast a part of an @if@ expression onto the type that the expression
-- needs there. The part is equated as @actual ~ needed@, so the proof
-- runs forwards. A given equality can prove it: with the given
-- @N t ~ n@, the branches of @if c then lower s else param s@ can have
-- the types @N t@ and @n@.
annotateBranchCast :: TcType -> EvVar -> Expr -> Expr
annotateBranchCast ty evidence =
  ETc (ExprCast (pendingCast CastToRight ty evidence))

-- | Cast the source of a generator onto the list type of its pattern. The
-- source is equated as @actual ~ [element]@, so the proof runs forwards.
-- A given equality can prove it: with the given @b ~ Int@, the
-- generator @x <- v@ with @v :: [b]@ can give @x@ the type @Int@.
annotateGeneratorCast :: TcType -> EvVar -> Expr -> Expr
annotateGeneratorCast ty evidence =
  ETc (ExprCast (pendingCast CastToRight ty evidence))

-- | Cast an element of a list expression onto the element type of the
-- list. The element is equated as @actual ~ element@, so the proof runs
-- forwards. A given equality can prove it: with the given @a ~ Int@, the
-- list @[x, 1 :: Int]@ with @x :: a@ has elements of the types @a@ and
-- @Int@.
annotateElementCast :: TcType -> EvVar -> Expr -> Expr
annotateElementCast ty evidence =
  ETc (ExprCast (pendingCast CastToRight ty evidence))

-- | Cast a guard onto 'Bool'. The guard is equated as @actual ~ Bool@, so
-- the proof runs forwards. A given equality can prove it: with the given
-- @a ~ Bool@, a variable of the type @a@ can be a guard.
annotateGuardCast :: TcType -> EvVar -> Expr -> Expr
annotateGuardCast ty evidence =
  ETc (ExprCast (pendingCast CastToRight ty evidence))

-- | Cast the function of a transform statement onto the type that the
-- statement needs. The function is equated as @actual ~ needed@, so the
-- proof runs forwards. A given equality can prove it: with the given
-- @a ~ Int@, the function of @then order by x@ can take a key of the type
-- @Int@ where @x@ has the type @a@.
annotateTransformCast :: TcType -> EvVar -> Expr -> Expr
annotateTransformCast ty evidence =
  ETc (ExprCast (pendingCast CastToRight ty evidence))

-- | Give a name occurrence an annotation. A name that has an annotation
-- keeps it.
addNameTc :: TcOccurrence -> Name -> Name
addNameTc annotation name =
  name {nameTc = nameTc name <|> Just annotation}

-- | Give a name occurrence a cast onto the right type of its wanted
-- equality. A name that has a cast keeps it.
addNameCast :: TcType -> EvVar -> Name -> Name
addNameCast ty evidence name =
  name {nameCast = nameCast name <|> Just (pendingCast CastToRight ty evidence)}
