-- | The kind variables of declarations and the generalization of kind
-- schemes.
module Aihc.Tc.Generate.Decl.KindScheme
  ( generalizeTyVarKinds,
    generalizeSchemeKinds,
    GlobalStateKeys (..),
    defaultDeferredKindMetas,
    recordGlobalTermKindArguments,
    withKindArguments,
    headerKindScheme,
    splitKindArrows,
    inventedKindVariablesFirst,
    withInventedKindVariables,
    memberTyVar,
  )
where

import Aihc.Tc.Env (ClassInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), InstanceEnv, PatSynInfo (..), TyConFlavor (..), TyConInfo (..), TypeFamilyInstanceInfo (..))
import Aihc.Tc.Finalize (recordSchemeKindArguments)
import Aihc.Tc.Generalize (collectMetaVars, predMetaVars, reachableMetaVars)
import Aihc.Tc.Generate.Decl.Common (closeKindVariables, zonkPredWithDefaultKinds)
import Aihc.Tc.KindGeneralize (GeneralizedKindMetas (..), generalizeKindMetas, generalizeMetasOfKinds)
import Aihc.Tc.Kind (defaultKindMetas, zonkKind)
import Aihc.Tc.Monad
import Aihc.Tc.Types
import Aihc.Tc.Zonk (defaultPartialSchemeKinds, defaultPredKinds, defaultTyVarKinds, zonkType)
import Control.Monad (guard, unless)
import Data.IntSet qualified as IntSet
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)

-- | Skolemize the kind meta-variables these type variables still leave
-- open, so the binder they belong to quantifies over them instead of
-- defaulting them to 'Type'. A meta whose own kind is not 'Type' is
-- representation-polymorphic and defaults as before.
generalizeTyVarKinds :: [TyVarId] -> TcM ()
generalizeTyVarKinds = generalizeKindMetas DeclarationKindMetas

-- | The kind arguments of the kinded type constructors in a type. A bare
-- poly-kinded constructor, as the class @Top@ in @Proxy Top@, keeps its
-- kind there, and no type variable of the signature mentions it.
kindedTyConKinds :: TcType -> [TcType]
kindedTyConKinds ty =
  case ty of
    TcKindedTyCon _ kindArguments -> kindArguments
    TcTyConApp _ kindArguments arguments -> kindArguments <> concatMap kindedTyConKinds arguments
    -- A kind meta that the kind of an inner binder mentions belongs to
    -- that binder. In @(forall g ys. NP g ys) -> NP f xs@, the kind
    -- argument of the inner @NP@ is the kind of @g@, not a kind of the
    -- signature.
    TcForAllTy variable body ->
      let inner = collectMetaVars (tvKind variable)
       in filter (not . any (`elem` inner) . collectMetaVars) (kindedTyConKinds body)
    _ -> foldMapTypeParts predKindedTyConKinds kindedTyConKinds ty

predKindedTyConKinds :: Pred -> [TcType]
predKindedTyConKinds predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> classKindArguments <> concatMap kindedTyConKinds arguments
    QuantifiedPred variables antecedents consequent ->
      let inner = concatMap (collectMetaVars . tvKind) variables
       in filter (not . any (`elem` inner) . collectMetaVars) (concatMap predKindedTyConKinds (consequent : antecedents))
    _ -> foldMapPredParts (const mempty) kindedTyConKinds predicate

-- | Quantify the open kind variables of the scheme of a signature. The flag
-- says whether the signature has a wildcard.
generalizeSchemeKinds :: Bool -> TypeScheme -> TcM TypeScheme
generalizeSchemeKinds partial scheme@(Scheme inferred specified predicates body) = do
  -- A top-level signature is complete after its check, as an instance
  -- head is.
  generalizeKindMetas AllKindMetas (inferred <> specified)
  -- The kind of a bare constructor in the signature is also a kind of
  -- the signature: @topP :: Proxy Top@ is @forall {k}. Proxy (Top \@k)@,
  -- as in GHC.
  openBody <- zonkType body
  openPredicates <- mapM zonkPredWithDefaultKinds predicates
  constructorKinds <- mapM zonkKind (kindedTyConKinds openBody <> concatMap predKindedTyConKinds openPredicates)
  -- The kind of a wildcard is not a kind of the signature. In @AbsSyn _
  -- _@, the binding gives the kind arguments of @AbsSyn@. Each open type
  -- meta-variable of a signature is a wildcard.
  wildcardKinds <-
    if partial
      then reachableMetaVars (collectMetaVars openBody <> concatMap predMetaVars openPredicates)
      else pure []
  constructorKindVariables <- generalizeMetasOfKinds wildcardKinds AllKindMetas constructorKinds
  -- A wildcard kind also stays open in the final step.
  NestedScheme _ inferred' specified' predicates' body' <-
    if partial
      then defaultPartialSchemeKinds scheme
      else do
        inferred' <- mapM defaultTyVarKinds inferred
        specified' <- mapM defaultTyVarKinds specified
        body' <- zonkType body
        predicates' <- mapM defaultPredKinds predicates
        pure (Scheme inferred' specified' predicates' body')
  pure (keepPredDepths scheme (withInventedKindVariables (Scheme (constructorKindVariables <> inferred') specified' predicates' body')))

-- | The global tables as one pass left them, so that a later pass can tell
-- the entries it added from the ones that were already there.
--
-- The tables themselves are kept rather than their key sets: a persistent
-- map costs nothing to hold on to, where taking its keys walked every
-- entry the imported interfaces brought in, once per module and per table.
data GlobalStateKeys = GlobalStateKeys
  { globalTerms :: !(Map Entity TcBinder),
    globalTyCons :: !(Map GlobalName TyConInfo),
    globalDataTypes :: !(Map GlobalName DataTypeInfo),
    globalClasses :: !(Map GlobalName ClassInfo),
    globalInstances :: !InstanceEnv,
    globalDataFamilyInstances :: !(Map TcAxiomKey DataFamilyInstanceInfo),
    globalTypeFamilyInstances :: !(Map TcAxiomKey TypeFamilyInstanceInfo),
    globalPatSyns :: !(Map Entity PatSynInfo)
  }

-- | Settle the kinds that a local generalization left open. The bodies
-- that use those bindings have been checked by now, so every kind that a
-- use fixes is already solved; whatever is left is 'Type' as it would
-- have been at the point of generalization.
defaultDeferredKindMetas :: TcM ()
defaultDeferredKindMetas = do
  deferred <- takeDeferredKindMetas
  mapM_ (defaultKindMetas . TcMetaTv) deferred

-- | Record the kind arguments in the schemes of the terms that this
-- component added. The interface gives these schemes to other modules.
recordGlobalTermKindArguments :: GlobalStateKeys -> TcM ()
recordGlobalTermKindArguments initialKeys = do
  current <- getsDeclarations tcsGlobalTerms
  let previous = globalTerms initialKeys
  unless (Map.size current == Map.size previous) $ do
    recorded <- traverse recordBinder (addedEntries current previous)
    modifyDeclarations (\state -> state {tcsGlobalTerms = Map.union recorded (tcsGlobalTerms state)})
  where
    recordBinder binder =
      case binder of
        TcIdBinder scheme closedness -> (`TcIdBinder` closedness) <$> recordSchemeKindArguments scheme
        TcMonoIdBinder {} -> pure binder

-- | Give an application of a data type or a newtype the kind arguments that
-- its visible arguments give. The first argument tells for which kind
-- schemes this is necessary. Another type does not change.
withKindArguments :: (TypeScheme -> Bool) -> TcType -> TcM TcType
withKindArguments isNecessary ty =
  case ty of
    TcTyConApp tyCon [] arguments@(_ : _) -> do
      kinds <- getKinds
      kindEnv <- getKindLookup
      resultInfo <- lookupTyConByIdentity tyCon
      pure $ fromMaybe ty $ do
        info <- resultInfo
        guard (tciFlavor info `elem` [DataTyCon, NewtypeTyCon])
        let scheme@(ForAll variables _ _) = tciKindScheme info
        guard (isNecessary scheme)
        checked <- either (const Nothing) Just (typeApplicationKindsWith kinds kindEnv tyCon arguments Nothing)
        kindArguments <- mapM (\variable -> Map.lookup (tvUnique variable) (tcInvisibleKindSubstitution checked)) variables
        pure (TcTyConApp tyCon kindArguments arguments)
    _ -> pure ty

-- | The kind scheme of a declaration with these variables. A variable that
-- the earlier scheme infers stays inferred, as @k@ of @type T :: forall {k}
-- (a :: k). Type@. A visible kind argument skips it.
headerKindScheme :: Maybe TypeScheme -> [TyVarId] -> [Pred] -> TcType -> TypeScheme
headerKindScheme earlier variables = Scheme inferred specified
  where
    inferredUniques = maybe [] (map tvUnique . typeSchemeInferred) earlier
    (inferred, specified) = partition ((`elem` inferredUniques) . tvUnique) variables

-- | The first parameter kinds of a kind, and the kind that is left.
splitKindArrows :: Int -> TcType -> ([TcType], TcType)
splitKindArrows count kind =
  case kind of
    TcFunTy parameter result
      | count > 0 ->
          let (parameters, rest) = splitKindArrows (count - 1) result
           in (parameter : parameters, rest)
    _ -> ([], kind)

-- | Close a list of variables under the kind variables their kinds
-- mention, with the invented kind variables first and the given
-- variables after them in dependency order (a given kind variable
-- before the variables whose kinds mention it). This is the order a
-- scheme that went through 'withInventedKindVariables' instantiates
-- its binders in.
inventedKindVariablesFirst :: [TyVarId] -> [TyVarId]
inventedKindVariablesFirst variables =
  filter (not . given) ordered <> filter given ordered
  where
    ordered = closeKindVariables variables
    given = (`memberTyVar` givenKeys)
    givenKeys = tyVarKeys variables

-- | Quantify the kind variables a scheme's binders mention but do not
-- bind. The source never wrote them -- the checker invented them for a
-- kind it left open -- so they are inferred binders, as in GHC's
-- @forall {k} (a :: k)@, and a visible type application skips them.
--
-- The binders are also put in dependency order, a kind variable before
-- the variables whose kinds mention it, so that instantiation can
-- substitute it into those kinds: @class C (a :: k)@ binds @a@ before @k@
-- in source order.
--
-- The invented kind variables come before all source binders, as
-- 'inventedKindVariablesFirst' gives. The metadata of a data constructor
-- uses that order, and System FC binds the constructor from the metadata.
-- A GADT constructor can have an inferred source binder before an invented
-- kind variable: @cat@ and @k0@ in @InputType :: CatType 'In a@ for @data
-- CatType (cat :: Cat) a@. The order must be @k0 cat a@ there, or the type
-- arguments of a use site are in the wrong order.
withInventedKindVariables :: TypeScheme -> TypeScheme
withInventedKindVariables scheme@(Scheme inferred specified predicates body) =
  keepPredDepths scheme (Scheme (filter (not . isSpecified) ordered) (filter isSpecified ordered) predicates body)
  where
    ordered = inventedKindVariablesFirst (inferred <> specified)
    isSpecified = (`memberTyVar` specifiedKeys)
    specifiedKeys = tyVarKeys specified

-- | The keys of the uniques of the variables, for 'memberTyVar'.
tyVarKeys :: [TyVarId] -> IntSet.IntSet
tyVarKeys variables = IntSet.fromList [key | variable <- variables, let Unique key = tvUnique variable]

memberTyVar :: TyVarId -> IntSet.IntSet -> Bool
memberTyVar variable = IntSet.member key
  where
    Unique key = tvUnique variable
