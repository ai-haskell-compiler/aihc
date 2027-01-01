{-# LANGUAGE OverloadedStrings #-}

-- | The shape of a surface type: its quantifiers, its contexts, and its
-- variables.
module Aihc.Tc.Kind.Syntax
  ( ParamInfo (..),
    floatResultQuantifiers,
    floatResultQuantifiersFrom,
    floatResultContextsFrom,
    prenexPolytype,
    prenexArguments,
    hasWildcardType,
    hasExtraConstraintsWildcard,
    isWildcardContext,
    isWildcardItem,
    explicitForallNames,
    flattenSurfaceContext,
    prenexKindForallsFrom,
    openForallKind,
    surfaceTypeSpan,
    promotedSyntax,
    isForallKind,
    isWildcardArgument,
    typeApplicationSpine,
    typeVariableOperator,
    freeTypeVars,
    splitSigma,
    sigmaRequiredSlots,
    splitForalls,
    instanceHeadArguments,
  )
where

import Aihc.Resolve (ResolutionNamespace (..), Resolved (..))
import Aihc.Tc.Annotations (TcAnnotated (..))
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( ArrowKind (..),
    ForallTelescope (..),
    ForallVis (..),
    Name (..),
    NameType (..),
    SourceSpan,
    TupleFlavor (..),
    TyVarBinder (..),
    Type (..),
    TypePromotion (..),
    UnqualifiedName (..),
    forallTelescopeBinders,
    knownSourceSpan,
    nameResolved,
    nameText,
    peelTypeHead,
    tyVarBinderKind,
    tyVarBinderName,
    unqualifiedNameText,
  )
import Aihc.Tc.Types
import Control.Applicative ((<|>))
import Data.List (mapAccumL, nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)

data ParamInfo = ParamInfo
  { paramName :: !Text,
    paramTyVar :: !TyVarId,
    paramKind :: !TcType
  }
  deriving (Show)

-- | Move the quantifiers and contexts of a function result to the front of
-- the type. A type synonym can put them there: with @type Action a =
-- forall m. Monad m => m a@, the signature @Bool -> Action Bool@ is
-- @forall m. Monad m => Bool -> m Bool@. The binding is then checked like
-- a signature that has the quantifiers at the front.
floatResultQuantifiers :: TcType -> ([TyVarId], [Pred], TcType)
floatResultQuantifiers ty =
  let (tyVars, predicates, body) = floatResultContexts ty
   in (tyVars, map fst predicates, body)

-- | 'floatResultQuantifiers' for a type that comes after a number of
-- visible arguments. See 'floatResultContextsFrom'.
floatResultQuantifiersFrom :: Int -> TcType -> ([TyVarId], [Pred], TcType)
floatResultQuantifiersFrom slot ty =
  let (tyVars, predicates, body) = floatResultContextsFrom slot ty
   in (tyVars, map fst predicates, body)

-- | 'floatResultQuantifiers' with the depth of each predicate: the number
-- of arguments that come before its context in the type.
floatResultContexts :: TcType -> ([TyVarId], [(Pred, Int)], TcType)
floatResultContexts = floatResultContextsFrom 0

-- | 'floatResultContexts' for a type that comes after a number of visible
-- arguments. The binder of a visible @forall@ gets its slot: the number of
-- visible arguments before it (see 'tvRequiredSlot'). Thus the move to the
-- front keeps the position of the argument.
floatResultContextsFrom :: Int -> TcType -> ([TyVarId], [(Pred, Int)], TcType)
floatResultContextsFrom = go 0
  where
    go :: Int -> Int -> TcType -> ([TyVarId], [(Pred, Int)], TcType)
    go depth slot ty =
      case ty of
        TcForAllTy tyVar inner
          | tvVisible tyVar ->
              let (tyVars, predicates, body) = go depth (slot + 1) inner
               in (setTyVarRequiredSlot (Just slot) tyVar : tyVars, predicates, body)
          | otherwise ->
              let (tyVars, predicates, body) = go depth slot inner
               in (tyVar : tyVars, predicates, body)
        TcQualTy predicates inner ->
          let (tyVars, morePredicates, body) = go depth slot inner
           in (tyVars, map (,depth) predicates <> morePredicates, body)
        TcFunTy argument result ->
          let (tyVars, predicates, body) = go (depth + 1) (slot + 1) result
           in (tyVars, predicates, TcFunTy argument body)
        _ -> ([], [], ty)

-- | Put a polytype in prenex form, as 'floatResultQuantifiers' does for a
-- signature. A function argument of type @forall a. C a => a -> forall b.
-- C b => b -> r@ then has the type @forall a b. (C a, C b) => a -> b -> r@.
-- A binding with this signature has the same type, thus it can be the
-- argument. The polytype arguments of the type get the same form.
--
-- A kind keeps its written form, as in GHC. The kinds @forall j. j ->
-- forall k. k -> Type@ and @forall j k. j -> k -> Type@ are different.
prenexPolytype :: TcType -> TcType
prenexPolytype ty
  | resultIsKind ty = ty
  | otherwise = prenexTermType ty

-- | Whether the last result of a function type is the kind of types or of
-- constraints. Then the function type is a kind.
resultIsKind :: TcType -> Bool
resultIsKind ty =
  case ty of
    TcForAllTy _ body -> resultIsKind body
    TcFunTy _ result -> resultIsKind result
    KTYPE _ -> True
    KConstraint -> True
    _ -> False

prenexTermType :: TcType -> TcType
prenexTermType ty =
  let (tyVars, predicates, body) = floatResultQuantifiers (prenexArguments ty)
      qualified
        | null predicates = body
        | otherwise = TcQualTy predicates body
   in foldr TcForAllTy qualified tyVars

-- | Put each polytype argument of a function type in prenex form.
prenexArguments :: TcType -> TcType
prenexArguments ty =
  case ty of
    TcFunTy argument result -> TcFunTy (prenexPolytype argument) (prenexArguments result)
    TcForAllTy tyVar body -> TcForAllTy tyVar (prenexArguments body)
    TcQualTy predicates body -> TcQualTy predicates (prenexArguments body)
    _ -> ty

-- | Whether a signature contains a partial-signature wildcard.
hasWildcardType :: Type -> Bool
hasWildcardType ty =
  case ty of
    TWildcard -> True
    TApp f a -> hasWildcardType f || hasWildcardType a
    TFun _ a b -> hasWildcardType a || hasWildcardType b
    TParen inner -> hasWildcardType inner
    TSourceSpan _ inner -> hasWildcardType inner
    TContext preds inner -> any hasWildcardType preds || hasWildcardType inner
    TForall _ inner -> hasWildcardType inner
    TTuple _ _ _ args -> any hasWildcardType args
    TList _ _ args -> any hasWildcardType args
    _ -> False

-- | Whether the outer context of a partial signature has the wildcard
-- @_@ as an item, as in @(Show a, _) => a -> String@. GHC calls this item
-- the extra-constraints wildcard. It stands for the constraints that the
-- binding needs and that the signature does not write.
hasExtraConstraintsWildcard :: Type -> Bool
hasExtraConstraintsWildcard ty =
  let (_, context, _) = splitSigma ty
   in any isWildcardItem (flattenSurfaceContext context)

-- | Whether a context is the one wildcard @_@ or @(_)@. A standalone
-- deriving declaration with this context gets the inferred context, as a
-- deriving clause gets it. GHC permits only this one wildcard there.
isWildcardContext :: [Type] -> Bool
isWildcardContext context =
  case context of
    [item] -> isWildcardItem item
    _ -> False

isWildcardItem :: Type -> Bool
isWildcardItem ty =
  case ty of
    TWildcard -> True
    TSourceSpan _ inner -> isWildcardItem inner
    TParen inner -> isWildcardItem inner
    _ -> False

-- | The names of the variables of the explicit outer @forall@ of a
-- signature.
explicitForallNames :: Type -> [Text]
explicitForallNames ty = map tyVarBinderName (fst (splitForalls ty))

-- | The items of a written context, without the empty constraint @()@.
-- @()@ is the empty constraint tuple and gives no predicate. The parser
-- can give it as a unit tuple item or as the unit type constructor, for
-- example in @() =>@, @(()) =>@, and in the pattern synonym form
-- @() => provided =>@. A constraint tuple item, as in @((), Eq a) =>@,
-- gives its components.
flattenSurfaceContext :: [Type] -> [Type]
flattenSurfaceContext = concatMap flattenItem
  where
    flattenItem ty =
      case ty of
        TSourceSpan _ inner -> flattenItem inner
        TParen inner -> flattenItem inner
        TTuple _ Boxed Unpromoted items -> concatMap flattenItem items
        TCon name _ | nameText name == "()" -> []
        _ -> [ty]

-- | Move the nested foralls of a kind to the front. The result has a mark
-- for each variable that comes after a visible argument (see
-- 'nestedKindPred'). The number is the count of the visible arguments
-- before the kind.
prenexKindForallsFrom :: Int -> TcType -> ([TyVarId], [Pred], TcType)
prenexKindForallsFrom position kind =
  case kind of
    TcForAllTy tyVar body ->
      let (tyVars, marks, body') = prenexKindForallsFrom position body
       in (tyVar : tyVars, [nestedKindPred position tyVar | position > 0] <> marks, body')
    TcFunTy argument result ->
      let (tyVars, marks, result') = prenexKindForallsFrom (position + 1) result
       in (tyVars, marks, TcFunTy argument result')
    _ -> ([], [], kind)

-- | Replace the outer binders of a @forall@ kind with new rigid variables.
openForallKind :: TcType -> TcM ([TyVarId], TcType)
openForallKind kind =
  case kind of
    TcForAllTy binder body -> do
      variable <- freshSkolemTvOfKind (tvName binder) (tvKind binder)
      (variables, opened) <- openForallKind (applySubst (Map.singleton (tvUnique binder) (TcTyVar variable)) body)
      pure (variable : variables, opened)
    _ -> pure ([], kind)

-- | The source span of a surface type, when its annotations give one.
surfaceTypeSpan :: Type -> Maybe SourceSpan
surfaceTypeSpan ty =
  case ty of
    TSourceSpan ann inner -> knownSourceSpan ann <|> surfaceTypeSpan inner
    TParen inner -> surfaceTypeSpan inner
    _ -> Nothing

-- | The resolution of the syntax name of a promoted tuple or list type,
-- such as @'(a, b)@ or @'[a]@. The resolution names a constructor, not a
-- type.
promotedSyntax :: Name -> Maybe Resolved
promotedSyntax name =
  case nameResolved name of
    Just resolution | resolutionNamespace resolution == ResolutionNamespaceTerm -> Just resolution
    _ -> Nothing

isForallKind :: TcType -> Bool
isForallKind kind =
  case kind of
    TcForAllTy {} -> True
    _ -> False

-- | Whether an argument is a bare wildcard, once parentheses and source
-- annotations are peeled off.
isWildcardArgument :: Type -> Bool
isWildcardArgument argument =
  case peelTypeHead argument of
    TWildcard -> True
    _ -> False

-- | The head of a type application and its arguments. Each argument says
-- whether it is a visible kind argument (@\@k@).
typeApplicationSpine :: Type -> (Type, [(Bool, Type)])
typeApplicationSpine = go []
  where
    go arguments (TSourceSpan _ inner) = go arguments inner
    -- GHC looks through parentheses at the head: @(S) f@ applies the
    -- synonym @S@ to @f@, as @S f@ does.
    go arguments@(_ : _) (TParen inner) = go arguments inner
    go arguments (TApp function argument) = go ((False, argument) : arguments) function
    go arguments (TTypeApp function argument) = go ((True, argument) : arguments) function
    go arguments headType = (headType, arguments)

-- | The type variable that a backtick operator names, as in @a `k` b@.
-- An unqualified and unpromoted variable identifier is a type variable.
-- A symbolic operator, as in @a + b@, names a type constructor.
typeVariableOperator :: Name -> TypePromotion -> Maybe UnqualifiedName
typeVariableOperator name promotion
  | promotion == Unpromoted,
    isNothing (nameQualifier name),
    nameType name == NameVarId =
      Just (UnqualifiedName NameVarId (nameText name) (nameSourceSpan name) (nameResolution name) (fromTcAnnotation . toTcAnnotation <$> nameTc name))
  | otherwise = Nothing

freeTypeVars :: Type -> [Text]
freeTypeVars = nub . go
  where
    go (TVar name) = [unqualifiedNameText name]
    go (TApp f a) = go f ++ go a
    go (TTypeApp f a) = go f ++ go a
    go (TInfix lhs name promotion rhs) =
      go lhs ++ maybe [] (pure . unqualifiedNameText) (typeVariableOperator name promotion) ++ go rhs
    -- As in GHC, the argument comes before the multiplicity, and the
    -- multiplicity before the result. This order is the order of the
    -- implicit quantifiers for a visible type application.
    go (TFun arrow a b) = go a ++ arrowVars arrow ++ go b
    go (TTuple _ _ _ args) = concatMap go args
    go (TUnboxedSum args) = concatMap go args
    go (TList _ _ args) = concatMap go args
    go (TParen inner) = go inner
    go (TSourceSpan _ inner) = go inner
    go (TKindSig inner kindTy) = go inner ++ go kindTy
    go (TContext preds inner) = concatMap go preds ++ go inner
    -- A variable can occur only in an implicit parameter, as @m@ in
    -- @(?impl :: Impl m) => Bool@. The signature quantifies it.
    go (TImplicitParam _ payload) = go payload
    go (TForall telescope inner) =
      filter
        (`Set.notMember` boundNames)
        (concatMap binderKindVars binders ++ go inner)
      where
        binders = forallTelescopeBinders telescope
        boundNames = Set.fromList (map tyVarBinderName binders)
    go _ = []
    binderKindVars binder = maybe [] go (tyVarBinderKind binder)
    -- The multiplicity of @a %m -> b@ can be the only use of @m@.
    arrowVars arrow =
      case arrow of
        ArrowExplicit multiplicity -> go multiplicity
        _ -> []

splitContext :: Type -> ([Type], Type)
splitContext (TSourceSpan _ inner) = splitContext inner
splitContext (TContext preds inner) = (preds, inner)
splitContext ty = ([], ty)

-- | Peel the @forall@ binders and context of a signature, continuing
-- through a @forall@ that follows the context, so @C a => forall s. body@
-- yields the same scheme as @forall s. C a => body@. A second context
-- stays in the body: a pattern synonym signature reads
-- @required => provided => body@.
splitSigma :: Type -> ([TyVarBinder], [Type], Type)
splitSigma ty =
  let (binders, qualifiedBody) = splitForalls ty
      (context, body) = splitContext qualifiedBody
      (innerBinders, innerBody) = splitForalls body
   in (binders <> innerBinders, context, innerBody)

-- | The slot of each binder that 'splitSigma' gives, in the same order. The
-- binder of a visible @forall@ has a slot, and the slot is the number of
-- such binders before it. See 'tvRequiredSlot'.
sigmaRequiredSlots :: Type -> [Maybe Int]
sigmaRequiredSlots ty =
  let (outer, qualifiedBody) = splitForallVisibilities ty
      (_, body) = splitContext qualifiedBody
      (inner, _) = splitForallVisibilities body
   in snd (mapAccumL slotOf 0 (outer <> inner))
  where
    slotOf next visible
      | visible = (next + 1, Just next)
      | otherwise = (next, Nothing)

-- | For each binder that 'splitForalls' gives, whether its @forall@ is
-- visible.
splitForallVisibilities :: Type -> ([Bool], Type)
splitForallVisibilities ty =
  case ty of
    TSourceSpan _ inner -> splitForallVisibilities inner
    TParen inner -> splitForallVisibilities inner
    TForall telescope inner ->
      let (visibilities, body) = splitForallVisibilities inner
          visible = forallTelescopeVisibility telescope == ForallVisible
       in (map (const visible) (forallTelescopeBinders telescope) <> visibilities, body)
    _ -> ([], ty)

splitForalls :: Type -> ([TyVarBinder], Type)
splitForalls ty =
  case ty of
    TSourceSpan _ inner -> splitForalls inner
    TParen inner -> splitForalls inner
    TForall telescope inner ->
      let (binders, body) = splitForalls inner
       in (forallTelescopeBinders telescope <> binders, body)
    _ -> ([], ty)

-- | The class arguments of an instance head. An infix class can take more
-- arguments after the parenthesized infix part: @(c & d) a@ has the
-- arguments @c@, @d@, and @a@. The parser's @instanceHeadTypes@ keeps only
-- @c@ and @d@ there.
instanceHeadArguments :: Type -> [Type]
instanceHeadArguments = go []
  where
    go arguments ty =
      case ty of
        TSourceSpan _ inner -> go arguments inner
        TApp function argument -> go (argument : arguments) function
        TTypeApp function _ -> go arguments function
        TParen inner -> go arguments inner
        TInfix left _ _ right -> left : right : arguments
        _ -> arguments
