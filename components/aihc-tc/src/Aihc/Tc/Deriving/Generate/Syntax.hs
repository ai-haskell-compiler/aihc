{-# LANGUAGE OverloadedStrings #-}

-- | The context of the generation of one derived instance, and the
-- functions that build its syntax.
module Aihc.Tc.Deriving.Generate.Syntax
  ( Gen (..),
    prefixConstructorText,
    infixConstructorText,
    fieldLabelText,
    stringExpr,
    constructorNameExpr,
    tupleLocals,
    tuplePattern,
    tupleExpr,
    applyTypes,
    symbolLiteral,
    natLiteral,
    methodBind,
    simpleMatch,
    at,
    atPattern,
    caseOf,
    letExpr,
    lambda,
    applyN,
    fieldLocals,
    freshLocal,
    localExpr,
    constructorPattern,
    constructorExpr,
    methodExpr,
    methodApp,
    referenceSyntax,
    referenceIdentityOf,
    referenceExpr,
    referenceExprOf,
    referencePattern,
    intLiteral,
    intHashLiteral,
    listExpr,
    intHashPattern,
    tyConNameSyntax,
    isSymbolic,
    surfaceType,
    surfacePred,
  )
where

import Aihc.Resolve (Identifier (..), PackageId (..), ResolutionNamespace (..), Resolved (..))
import Aihc.Tc.Annotations (TcDerivingPlan (..))
import Aihc.Tc.Deriving.Context (UnliftedFieldType)
import Aihc.Tc.Deriving.References
import Aihc.Tc.Env (DataConInfo (..))
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( ArrowKind (..),
    BuiltinCon (..),
    CaseAlt (..),
    Decl (..),
    Expr (..),
    InstanceDeclItem (..),
    Literal (..),
    LiteralMatch (..),
    LiteralSyntax (..),
    Match (..),
    MatchHeadForm (..),
    Name (..),
    NameType (..),
    NumericType (..),
    Pattern (..),
    ResolutionResult (..),
    Rhs (..),
    SourceSpan,
    TupleFlavor (..),
    Type (..),
    TypeLiteral (..),
    TypePromotion (..),
    UnqualifiedName (..),
    ValueDecl (..),
    mkUnqualifiedName,
    noSourceSpan,
    qualifyName,
  )
import Aihc.Tc.Types
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | The generation context of one plan.
data Gen = Gen
  { genSpan :: !(Maybe SourceSpan),
    genKinds :: !TcKinds,
    genReferences :: !DerivingReferences,
    -- | The primitive package, which most references come from.
    genPrimPackage :: !PackageId,
    -- | The unlifted field types that a derived @Eq@ or @Ord@ compares
    -- with primitive operators, by identity.
    genUnliftedFields :: ![(UnliftedFieldType, UnliftedFieldReferences)],
    -- | The instances that are tables. See 'tableConstructors'.
    genTables :: !DerivingTables,
    genPlan :: !TcDerivingPlan,
    -- | Package and module of the class, where its methods live, and where
    -- a reference of the class package comes from.
    genClassOrigin :: !TcModuleIdentity
  }

prefixConstructorText :: DataConInfo -> Text
prefixConstructorText constructor
  | isSymbolic (dciName constructor) = "(" <> dciName constructor <> ")"
  | otherwise = dciName constructor

infixConstructorText :: DataConInfo -> Text
infixConstructorText constructor
  | isSymbolic (dciName constructor) = dciName constructor
  | otherwise = "`" <> dciName constructor <> "`"

fieldLabelText :: Maybe Text -> Text
fieldLabelText label =
  case label of
    Just text
      | isSymbolic text -> "(" <> text <> ")"
      | otherwise -> text
    Nothing -> ""

-- | A string as an explicit list of characters, so the generated code needs
-- no literal desugaring.
stringExpr :: Gen -> Text -> Expr
stringExpr gen text = at gen (listExpr gen [at gen (EChar Nothing character (T.pack (show character))) | character <- T.unpack text])

-- | The Template Haskell name of a data constructor, which carries the
-- package and the module it is declared in.
constructorNameExpr :: Gen -> DataConInfo -> Expr
constructorNameExpr gen constructor =
  applyN
    gen
    (referenceExpr gen derivingLiftDataConName)
    [stringExpr gen (packageIdText packageId), stringExpr gen moduleName', stringExpr gen (dciName constructor)]
  where
    TcModuleIdentity packageId moduleName' = dciOrigin constructor

-- | A fresh local for each component of a tuple field.
tupleLocals :: Gen -> [a] -> TcM [UnqualifiedName]
tupleLocals gen components =
  mapM (\index -> freshLocal gen ("t" <> T.pack (show index))) [1 .. length components]

-- | A boxed tuple pattern of variables.
tuplePattern :: Gen -> [UnqualifiedName] -> Pattern
tuplePattern gen components = atPattern gen (PTuple Boxed (map (atPattern gen . PVar) components))

-- | A boxed tuple expression.
tupleExpr :: Gen -> [Expr] -> Expr
tupleExpr gen components = at gen (ETuple Nothing (syntaxName gen ("(" <> T.replicate (max 0 (length components - 1)) "," <> ")")) Boxed (map Just components))

applyTypes :: Type -> [Type] -> Type
applyTypes = foldl TApp

-- | A type-level string, spelled as a string literal.
symbolLiteral :: Text -> Type
symbolLiteral value = TTypeLit (TypeLitSymbol value (T.pack (show (T.unpack value))))

-- | A type-level natural number.
natLiteral :: Integer -> Type
natLiteral value = TTypeLit (TypeLitInteger value (T.pack (show value)))

-- * Syntax builders

-- | A method equation group, placed at the deriving clause so diagnostics
-- and annotations of the generated code point at the clause.
methodBind :: Gen -> Text -> [Match] -> InstanceDeclItem
methodBind gen name matches =
  maybe id InstanceItemSourceSpan (genSpan gen) $
    InstanceItemBind Nothing (FunctionBind (UnqualifiedName (variableNameType name) name (genSpanAnns gen) Nothing Nothing) matches)

simpleMatch :: Gen -> [Pattern] -> Expr -> Match
simpleMatch gen patterns body =
  Match
    { matchSourceSpan = genSpanAnns gen,
      matchArityCast = Nothing,
      matchHeadForm = MatchHeadPrefix,
      matchPats = patterns,
      matchRhs = UnguardedRhs noSourceSpan [] body Nothing
    }

-- | Place a generated expression at the deriving clause, so every type
-- annotation the checker attaches to it has a source position.
at :: Gen -> Expr -> Expr
at gen = maybe id ESourceSpan (genSpan gen)

-- | The span annotation of generated syntax, or none when the deriving
-- clause it came from had no span of its own.
genSpanAnns :: Gen -> SourceSpan
genSpanAnns = fromMaybe noSourceSpan . genSpan

atPattern :: Gen -> Pattern -> Pattern
atPattern gen = maybe id PSourceSpan (genSpan gen)

caseOf :: Gen -> Expr -> [(Pattern, Expr)] -> Expr
caseOf gen scrutinee alternatives =
  at gen $
    ECase
      Nothing
      scrutinee
      [ CaseAlt {caseAltSourceSpan = genSpanAnns gen, caseAltPattern = atPattern gen pat, caseAltRhs = UnguardedRhs noSourceSpan [] body Nothing}
      | (pat, body) <- alternatives
      ]

-- | @let name = value in body@.
letExpr :: Gen -> UnqualifiedName -> Expr -> Expr -> Expr
letExpr gen name value body =
  at gen (ELetDecls [DeclValue (FunctionBind name [simpleMatch gen [] value])] body)

lambda :: Gen -> UnqualifiedName -> Expr -> Expr
lambda gen parameter body = at gen (ELambdaPats Nothing [atPattern gen (PVar parameter)] body)

applyN :: Gen -> Expr -> [Expr] -> Expr
applyN gen = foldl (\function argument -> at gen (EApp function argument))

-- | A pattern variable for each field of a constructor.
fieldLocals :: Gen -> Text -> DataConInfo -> TcM [UnqualifiedName]
fieldLocals gen prefix constructor =
  mapM (\index -> freshLocal gen (prefix <> T.pack (show index))) [1 .. length (dciFields constructor)]

-- | A local binder that the type checker makes. The negative unique does
-- not collide with a resolver local or with other synthesized binders.
freshLocal :: Gen -> Text -> TcM UnqualifiedName
freshLocal gen text = do
  Unique key <- freshUnique
  let unique = negate (1000 + key)
  pure
    ( UnqualifiedName
        NameVarId
        text
        (genSpanAnns gen)
        (Just (ResolutionOk (Resolved (genSpan gen) (IdentifierNamed text) ResolutionNamespaceTerm (EntityLocal (LocalId unique)))))
        Nothing
    )

localExpr :: Gen -> UnqualifiedName -> Expr
localExpr gen = at gen . EVar . qualifyName Nothing

-- | A constructor pattern whose fields are variables or wildcards.
constructorPattern :: Gen -> DataConInfo -> [Maybe UnqualifiedName] -> Pattern
constructorPattern gen constructor fields =
  atPattern gen (PCon (constructorName gen constructor) [] (map (atPattern gen . maybe PWildcard PVar) fields))

constructorExpr :: Gen -> DataConInfo -> Expr
constructorExpr gen constructor = at gen (EVar (constructorName gen constructor))

-- | A resolved occurrence of a constructor.
constructorName :: Gen -> DataConInfo -> Name
constructorName gen constructor =
  resolvedName (genSpan gen) packageId moduleName' (constructorNameType text) ResolutionNamespaceTerm text
  where
    TcModuleIdentity packageId moduleName' = dciOrigin constructor
    text = dciName constructor

-- | A resolved occurrence of a method of the class being derived.
methodExpr :: Gen -> Text -> Expr
methodExpr gen name =
  at gen $ EVar (resolvedName (genSpan gen) packageId moduleName' (variableNameType name) ResolutionNamespaceTerm name)
  where
    TcModuleIdentity packageId moduleName' = genClassOrigin gen

methodApp :: Gen -> Text -> [Expr] -> Expr
methodApp gen name = applyN gen (methodExpr gen name)

referenceSyntax :: Gen -> (DerivingReferences -> DerivingReference) -> Name
referenceSyntax gen select = referenceSyntaxOf gen (select (genReferences gen))

-- | A resolved occurrence of one reference, which need not sit in the
-- table itself.
referenceSyntaxOf :: Gen -> DerivingReference -> Name
referenceSyntaxOf gen reference =
  resolvedName (genSpan gen) package moduleName (referenceNameType reference) (referenceNamespace reference) name
  where
    (package, moduleName, name) = referenceIdentityOf gen reference

-- | The identity a reference denotes in this generation context: the
-- primitive package of the configuration, or the package the derived class
-- was found in.
referenceIdentityOf :: Gen -> DerivingReference -> (PackageId, Text, Text)
referenceIdentityOf gen =
  referenceIdentity (genPrimPackage gen) (moduleIdentityPackage (genClassOrigin gen))

referenceExpr :: Gen -> (DerivingReferences -> DerivingReference) -> Expr
referenceExpr gen select = at gen (EVar (referenceSyntax gen select))

referenceExprOf :: Gen -> DerivingReference -> Expr
referenceExprOf gen reference = at gen (EVar (referenceSyntaxOf gen reference))

referencePattern :: Gen -> (DerivingReferences -> DerivingReference) -> Pattern
referencePattern gen select = atPattern gen (PCon (referenceSyntax gen select) [] [])

-- | A boxed @Int@ literal built from a primitive literal, so the value
-- needs no numeric class.
intLiteral :: Gen -> Integer -> Expr
intLiteral gen value = at gen (EApp (referenceExpr gen derivingIntCon) (intHashLiteral gen value))

-- | An unboxed @Int#@ literal.
intHashLiteral :: Gen -> Integer -> Expr
intHashLiteral gen value = at gen (EInt Nothing (LiteralSyntaxPrimitive (intHashName gen)) value TIntHash (T.pack (show value) <> "#"))

-- | An ordinary list expression.
listExpr :: Gen -> [Expr] -> Expr
listExpr gen = EList Nothing (syntaxName gen "[]") Nothing

-- | The name of built-in list or tuple syntax. The type checker does not
-- read its resolution, so the name has none.
syntaxName :: Gen -> Text -> Name
syntaxName gen text =
  Name Nothing NameConSym text (fromMaybe noSourceSpan (genSpan gen)) Nothing Nothing Nothing

-- | The name of the type @Int#@ of a primitive literal.
intHashName :: Gen -> Name
intHashName gen =
  Name Nothing NameConId "Int#" (fromMaybe noSourceSpan (genSpan gen)) (Just (primitiveIntTypeAnnotation gen)) Nothing Nothing

-- | An unboxed @Int#@ literal pattern, which matches a tag without the
-- @Eq@ and @Num@ instances an overloaded literal pattern would ask for.
intHashPattern :: Gen -> Integer -> Pattern
intHashPattern gen value =
  atPattern gen $
    PLit (LiteralMatchPrimitive (intHashName gen)) (atLiteral gen (LitInt value TIntHash (T.pack (show value) <> "#")))

-- | Place a generated literal at the deriving clause, because the checker
-- attaches the literal type to the literal itself.
atLiteral :: Gen -> Literal -> Literal
atLiteral gen = maybe id LitSourceSpan (genSpan gen)

-- | The resolution of @Int#@ that a primitive literal carries, which is
-- what the resolver leaves on one it read from source.
primitiveIntTypeAnnotation :: Gen -> ResolutionResult
primitiveIntTypeAnnotation gen =
  ResolutionOk
    (Resolved (genSpan gen) (IdentifierNamed primTypeName) ResolutionNamespaceType (EntityGlobal (GlobalName primTypeName primTypePackage primTypeModule ResolutionNamespaceType)))
  where
    (primTypePackage, primTypeModule, primTypeName) =
      referenceIdentityOf gen (derivingIntPrimType (genReferences gen))

resolvedName :: Maybe SourceSpan -> PackageId -> Text -> NameType -> ResolutionNamespace -> Text -> Name
resolvedName sp packageId moduleName' nameType namespace text =
  Name
    (Just moduleName')
    nameType
    text
    (fromMaybe noSourceSpan sp)
    (Just (ResolutionOk (Resolved sp (IdentifierNamed text) namespace (EntityGlobal (GlobalName text packageId moduleName' namespace)))))
    Nothing
    Nothing

tyConNameSyntax :: Maybe SourceSpan -> TyCon -> Name
tyConNameSyntax sp tyCon =
  resolvedName sp (tyConPackageId tyCon) (tyConModuleName tyCon) (constructorNameType (tyConName tyCon)) (tyConNamespace tyCon) (tyConName tyCon)

constructorNameType :: Text -> NameType
constructorNameType text
  | isSymbolic text = NameConSym
  | otherwise = NameConId

variableNameType :: Text -> NameType
variableNameType text
  | isSymbolic text = NameVarSym
  | otherwise = NameVarId

isSymbolic :: Text -> Bool
isSymbolic text =
  case T.uncons text of
    Just (first, _) -> not (isIdentifierStart first)
    Nothing -> False
  where
    isIdentifierStart character =
      character == '_' || character `elem` ['a' .. 'z'] || character `elem` ['A' .. 'Z'] || character > '\x7f'

-- * Surface types

-- | The checked type as the source syntax that the instance checker reads
-- back, or 'Nothing' for a type without a source form.
surfaceType :: Maybe SourceSpan -> TcType -> Maybe Type
surfaceType sp ty =
  case ty of
    TcTyVar tyVar -> Just (TVar (mkUnqualifiedName NameVarId (tvName tyVar)))
    TcFunTy argument result -> TFun ArrowUnrestricted <$> surfaceType sp argument <*> surfaceType sp result
    TcAppTy function argument -> TApp <$> surfaceType sp function <*> surfaceType sp argument
    TcTyCon tyCon arguments
      | tyConNamespace tyCon == ResolutionNamespaceType ->
          foldl TApp (TCon (tyConNameSyntax sp tyCon) Unpromoted) <$> mapM (surfaceType sp) arguments
      -- A promoted data constructor, such as the @'File@ of
      -- @SymbolicPathX 'OnlyRelative from 'File@.
      | tyConNamespace tyCon == ResolutionNamespaceTerm ->
          foldl TApp (TCon (tyConNameSyntax sp tyCon) Promoted) <$> mapM (surfaceType sp) arguments
    -- A poly-kinded constructor that a use site applied to its kinds, such
    -- as the @Const@ of @b (Const a)@. Source syntax does not spell the
    -- kinds, and the check of the generated declaration infers them again.
    -- A partially applied arrow, as the @(->) r@ of a @Generic1@
    -- representation of @r -> m a@.
    TcArrowTy -> Just (TBuiltinCon BuiltinArrow Unpromoted)
    TcKindedTyCon tyCon _
      | tyConNamespace tyCon == ResolutionNamespaceType ->
          Just (TCon (tyConNameSyntax sp tyCon) Unpromoted)
      | tyConNamespace tyCon == ResolutionNamespaceTerm ->
          Just (TCon (tyConNameSyntax sp tyCon) Promoted)
    -- A type-level literal, such as the help text of @String <?> "name"@.
    TcTyLit literal -> Just $ case literal of
      TyLitNat value -> natLiteral value
      TyLitSymbol value -> symbolLiteral value
      TyLitChar value -> TTypeLit (TypeLitChar value (T.pack (show value)))
    _ -> Nothing

surfacePred :: Maybe SourceSpan -> Pred -> Maybe Type
surfacePred sp predicate =
  case predicate of
    ClassPred classTyCon arguments ->
      foldl TApp (TCon (tyConNameSyntax sp classTyCon) Unpromoted) <$> mapM (surfaceType sp) arguments
    _ -> Nothing
