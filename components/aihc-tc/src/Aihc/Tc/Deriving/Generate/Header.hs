{-# LANGUAGE OverloadedStrings #-}

-- | The binders and the kinds in the header of a derived instance.
module Aihc.Tc.Deriving.Generate.Header
  ( openKindBinders,
    standaloneViaBinders,
    familyArgumentKinds,
    surfaceHeadType,
    genericKindBinders,
    datatypeKindVariables,
  )
where

import Aihc.Resolve (ResolutionNamespace (..))
import Aihc.Tc.Annotations (TcDerivingPlan (..), TcDerivingStrategy (..))
import Aihc.Tc.Deriving.Context (typeTyVars)
import Aihc.Tc.Deriving.Generate.Syntax (Gen (..), surfaceType, tyConNameSyntax)
import Aihc.Tc.Deriving.StockClass (StockMethods (..), stockClassMethodsOf)
import Aihc.Tc.Env (DataTypeInfo (..), TyConFlavor (..), TyConInfo (..))
import Aihc.Tc.Kind (zonkKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( ArrowKind (..),
    NameType (..),
    SourceSpan,
    TyVarBSpecificity (..),
    TyVarBVisibility (..),
    TyVarBinder (..),
    Type (..),
    TypePromotion (..),
    mkUnqualifiedName,
    noSourceSpan,
  )
import Aihc.Tc.Types
import Control.Monad (guard)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | The explicit binders and the extra context of a derived instance whose
-- context asks @Typeable@ of a parameter with an open kind.
--
-- The instance checker reads the rendered header again and generalizes
-- each open kind to a kind variable @k@. The representation of a type at
-- that parameter then needs @Typeable k@ too, and the header can only name
-- @k@ if it binds it. Thus the header becomes
-- @forall k a (b :: k). (Typeable b, Typeable k, ...) => ...@, which is
-- the context GHC infers. An open kind can also be a part of a kind, as
-- the @k1@ in @g :: k1 -> Type@ of @newtype Flip g a f = Flip (g (f a))@.
-- Each parameter with an open part gets its kind, and each open part in
-- the kind of a @Typeable@ parameter gets @Typeable@. A header without
-- such a parameter stays as it was, without binders.
openKindBinders :: TcDerivingPlan -> [Pred] -> TcM ([TyVarBinder], [Type])
openKindBinders plan context = do
  kinds <- mapM (\tyVar -> (,) tyVar <$> zonkKind (tvKind tyVar)) (tcDerivingTyVars plan)
  let kindOf tyVar = lookup tyVar kinds
      typeableParameters =
        [ (classTyCon, kind)
        | ClassPred classTyCon [TcTyVar tyVar] <- context,
          tyConName classTyCon == "Typeable",
          Just kind <- [kindOf tyVar],
          not (null (kindMetas kind))
        ]
      openUniques = nub (concatMap (kindMetas . snd) kinds)
      usedNames = map (tvName . fst) kinds
      kindNames = zip openUniques (filter (`notElem` usedNames) [T.pack ("k" <> show index) | index <- [0 :: Int ..]])
      kindVariable unique = TVar . mkUnqualifiedName NameVarId <$> lookup unique kindNames
      binder name kind = TyVarBinder noSourceSpan name kind TyVarBSpecified TyVarBVisible
      parameterKind kind
        | null (kindMetas kind) = Nothing
        | otherwise = openSurfaceKind kindNames kind
  pure $
    if null typeableParameters
      then ([], [])
      else
        ( [binder name Nothing | (_, name) <- kindNames]
            <> [binder (tvName tyVar) (parameterKind kind) | (tyVar, kind) <- kinds],
          nub
            [ TApp (TCon (tyConNameSyntax (tcDerivingSourceSpan plan) classTyCon) Unpromoted) kindType
            | (classTyCon, kind) <- typeableParameters,
              unique <- nub (kindMetas kind),
              Just kindType <- [kindVariable unique]
            ]
        )

-- | The binders of a standalone deriving via header, with the kinds of the
-- plan.
--
-- The instance checker reads the header that the user wrote again, but
-- not the via type. The via type can fix a kind of the head, as the @m ::
-- Type -> Type@ of @deriving via WrappedFunctor (ContT r (m :: Type ->
-- Type)) instance Inply (ContT r m)@. Without the via type, the checker
-- generalizes @m@ to @k -> Type@, and the head does not agree with the via
-- type. Thus the header binds each parameter with its kind in the plan.
-- A kind variable of the plan gets a binder first, with a name that no
-- parameter has. A kind without source syntax keeps the header as the user
-- wrote it.
standaloneViaBinders :: TcDerivingPlan -> TcM (Maybe [TyVarBinder])
standaloneViaBinders plan =
  case tcDerivingStrategy plan of
    TcDerivingVia {} -> do
      kinds <- mapM (zonkKind . tvKind) parameters
      let parameterUniques = map tvUnique parameters
          kindVariables = nubByUnique [variable | kind <- kinds, variable <- typeTyVars kind, tvUnique variable `notElem` parameterUniques]
          freshNames = filter (`notElem` map tvName parameters) [T.pack ("k" <> show index) | index <- [0 :: Int ..]]
          renamed = zipWith (\variable name -> mkTyVarId name (tvUnique variable) (tvKind variable)) kindVariables freshNames
          renaming = Map.fromList [(tvUnique variable, TcTyVar variable) | variable <- renamed]
          binder name kind = TyVarBinder noSourceSpan name kind TyVarBSpecified TyVarBVisible
      pure $ do
        guard (all (null . kindMetas) kinds)
        kindTypes <- mapM (surfaceType Nothing . applySubst renaming) kinds
        pure ([binder (tvName variable) Nothing | variable <- renamed] <> zipWith (\parameter kind -> binder (tvName parameter) (Just kind)) parameters kindTypes)
    _ -> pure Nothing
  where
    parameters = tcDerivingTyVars plan
    nubByUnique = foldr (\variable rest -> variable : filter ((/= tvUnique variable) . tvUnique) rest) []

-- | The kinds that the header of a derived data family instance must write
-- on its parameters.
--
-- The instance checker reads the rendered header again and infers the kind
-- of each parameter from the family. A family is more general than its
-- instance, as @Adaptation (t :: k)@ for the instance
-- @Adaptation (t :: Mode)@. Without the kind, the instance checker
-- generalizes @t@ to a new kind, and the derived instance does not agree
-- with the axioms of the family instance. Thus each parameter that is an
-- argument of the family gets its kind, if the kind has no meta variables.
familyArgumentKinds :: TcDerivingPlan -> TcM [(TyVarId, TcType)]
familyArgumentKinds plan =
  case reverse (tcDerivingHeadTypes plan) of
    TcTyCon family arguments : _ -> do
      familyInfo <- lookupTyConByIdentity family
      case tciFlavor <$> familyInfo of
        Just DataFamilyTyCon ->
          catMaybes
            <$> sequence
              [ do
                  kind <- zonkKind (tvKind tyVar)
                  pure (if null (kindMetas kind) then Just (tyVar, kind) else Nothing)
              | TcTyVar tyVar <- arguments,
                tyVar `elem` tcDerivingTyVars plan
              ]
        _ -> pure []
    _ -> pure []

-- | A head type as source syntax. Each family argument that
-- 'familyArgumentKinds' names gets its kind.
surfaceHeadType :: Maybe SourceSpan -> [(TyVarId, TcType)] -> TcType -> Maybe Type
surfaceHeadType sp writtenKinds ty =
  case ty of
    TcTyCon tyCon arguments
      | not (null writtenKinds),
        tyConNamespace tyCon == ResolutionNamespaceType ->
          foldl TApp (TCon (tyConNameSyntax sp tyCon) Unpromoted) <$> mapM argument arguments
    _ -> surfaceType sp ty
  where
    argument (TcTyVar tyVar)
      | Just kind <- lookup tyVar writtenKinds =
          TKindSig (TVar (mkUnqualifiedName NameVarId (tvName tyVar))) <$> surfaceType sp kind
    argument other = surfaceType sp other

-- | The meta variables of a kind, in the order of their first occurrence.
kindMetas :: TcType -> [Unique]
kindMetas kind =
  nub $ case kind of
    TcMetaTv unique -> [unique]
    TcKindedTyCon _ arguments -> concatMap kindMetas arguments
    TcTyConApp _ kindArguments arguments -> concatMap kindMetas kindArguments <> concatMap kindMetas arguments
    TcFunTy argument result -> kindMetas argument <> kindMetas result
    TcAppTy function argument -> kindMetas function <> kindMetas argument
    _ -> []

-- | A kind as source syntax, with a name for each of its meta variables.
openSurfaceKind :: [(Unique, Text)] -> TcType -> Maybe Type
openSurfaceKind names kind =
  case kind of
    TcMetaTv unique -> TVar . mkUnqualifiedName NameVarId <$> lookup unique names
    TcFunTy argument result -> TFun ArrowUnrestricted <$> openSurfaceKind names argument <*> openSurfaceKind names result
    TcAppTy function argument -> TApp <$> openSurfaceKind names function <*> openSurfaceKind names argument
    TcTyCon tyCon arguments
      | not (all (null . kindMetas) arguments) ->
          foldl TApp (TCon (tyConNameSyntax Nothing tyCon) Unpromoted) <$> mapM (openSurfaceKind names) arguments
    _ -> surfaceType Nothing kind

-- | The explicit binders of a derived Generic instance for a poly-kinded
-- datatype: the kind variables of the datatype, then each parameter with
-- its kind. @data Unit (f :: k -> Type)@ gives @forall k (f :: k -> *)@.
-- A @Generic1@ head does not apply the datatype to its last parameter.
-- Thus @newtype Tagged (s :: k) b@ gives @forall k (s :: k)@ for the head
-- @Tagged s@. The kind of the last parameter must not have a kind variable
-- that only it mentions, because no binder can name that variable.
-- The result is 'Nothing' when a kind has no source syntax.
genericKindBinders :: Gen -> DataTypeInfo -> Maybe [TyVarBinder]
genericKindBinders gen dataType = do
  let tyVars = dtiTyVars dataType
  headArguments <-
    case tcDerivingHeadTypes (genPlan gen) of
      -- A partial application that keeps its kind arguments comes from a
      -- standalone header, as @Generic1 (Biff p f g a)@ in bifunctors. Its
      -- context can fix a kind variable: @Functor (p (f a))@ gives @k1 :=
      -- Type@. The binders below do not see the context, thus they would
      -- make @k1@ rigid. This header gets no instance yet.
      [TcTyConApp _ kindArguments arguments]
        | null kindArguments || length arguments == length tyVars -> Just arguments
      _ -> Nothing
  let headTyVars = take (length headArguments) tyVars
      omittedTyVars = drop (length headArguments) tyVars
      generic1 = stockClassMethodsOf (tcDerivingClassName (genPlan gen)) == Just StockGeneric1Methods
  guard (length headArguments == length tyVars || (generic1 && length omittedTyVars == 1))
  headArgumentTyVars <- mapM argumentTyVar headArguments
  let names = map tvName headArgumentTyVars
      -- The plan of an attached clause can give a closed kind to a kind
      -- variable of the datatype. A Generic1 field @f (g x)@ gives
      -- @f :: Type -> Type@ for @f :: k2 -> Type@. The binders use that
      -- kind and do not bind the variable. A standalone declaration keeps
      -- the header that the user wrote, and the instance checker
      -- generalizes its kinds again. The plan defaults these kinds to
      -- 'Type', so they do not apply.
      fixedKinds
        | tcDerivingStandalone (genPlan gen) = Map.empty
        | otherwise =
            Map.filter closedKind (fromMaybe Map.empty (matchTypes (map tvKind headTyVars) (map tvKind headArgumentTyVars)))
      closedKind kind = null (kindMetas kind) && null (typeTyVars kind)
      openVariables = filter (\tyVar -> not (Map.member (tvUnique tyVar) fixedKinds))
  parameterKinds <- mapM (surfaceKind . applySubst fixedKinds . tvKind) headTyVars
  let kindVariables = nub (map tvName (openVariables (datatypeKindVariables dataType {dtiTyVars = headTyVars})))
      omittedKindVariables = map tvName (openVariables (datatypeKindVariables dataType {dtiTyVars = omittedTyVars}))
  guard (all (`elem` kindVariables) omittedKindVariables)
  guard (all (`notElem` names) kindVariables)
  pure ([binder name Nothing | name <- kindVariables] <> zipWith (\name kind -> binder name (Just kind)) names parameterKinds)
  where
    argumentTyVar argument =
      case argument of
        TcTyVar tyVar -> Just tyVar
        _ -> Nothing
    binder name kind = TyVarBinder noSourceSpan name kind TyVarBSpecified TyVarBVisible
    surfaceKind kind
      | kind == typeKind (genKinds gen) = Just (TStar "*")
      | otherwise =
          case kind of
            TcTyVar tyVar -> Just (TVar (mkUnqualifiedName NameVarId (tvName tyVar)))
            TcFunTy argument result -> TFun ArrowUnrestricted <$> surfaceKind argument <*> surfaceKind result
            _ -> surfaceType (genSpan gen) kind

-- | The kind variables a datatype is quantified over. A poly-kinded
-- datatype has some; one whose every parameter has a concrete kind has
-- none.
datatypeKindVariables :: DataTypeInfo -> [TyVarId]
datatypeKindVariables dataType =
  concatMap (variablesIn . tvKind) (dtiTyVars dataType) <> variablesIn (dtiResultKind dataType)
  where
    variablesIn = typeTyVarsWith (\tyVar -> tyVar : variablesIn (tvKind tyVar))

-- | Every type variable a type mentions, replaced by what the selector
-- makes of it.
typeTyVarsWith :: (TyVarId -> [TyVarId]) -> TcType -> [TyVarId]
typeTyVarsWith select = go
  where
    go ty =
      case ty of
        TcTyVar tyVar -> select tyVar
        TcTyCon _ arguments -> concatMap go arguments
        TcFunTy argument result -> go argument <> go result
        TcAppTy function argument -> go function <> go argument
        TcForAllTy tyVar body -> select tyVar <> go body
        TcQualTy _ body -> go body
        _ -> []
