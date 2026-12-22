-- | Validity of the functional dependencies that a class declares.
--
-- A dependency @U -> V@ promises that the class parameters at the positions
-- @U@ determine the parameters at the positions @V@. Two conditions on
-- instances keep that promise, and constraint solving may only rely on a
-- dependency once both hold:
--
--   * coverage: one instance determines its own dependent parameters, so
--     its determining parameters mention every type variable that its
--     dependent parameters mention;
--   * consistency: two instances agree wherever their determining
--     parameters agree, so their dependent parameters unify under every
--     substitution that unifies the determining ones.
module Aihc.Tc.FunDep
  ( checkInstanceFunDeps,
    atPositions,
    classDependencyArguments,
    dependencyDeterminers,
    freshenTypes,
    UnifyOpen (..),
    unifyOpen,
  )
where

import Aihc.Parser.Syntax (SourceSpan)
import Aihc.Tc.Env (ClassInfo (..), FunDep (..), InstanceInfo (..), TyConFlavor (..), TyConInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Kind (tcTypeKind, zonkKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad (TcM, emitError, freshUnique, getClassInstances, getUndecidableInstances, lookupClass, lookupTyConByIdentity)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Control.Monad (forM, forM_, unless, when, (>=>))
import Data.List (nubBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)

-- | Report every functional dependency that one instance of a class
-- violates, either on its own or against an instance already in scope.
--
-- The instance is not yet registered, so it cannot be checked against
-- itself.
--
-- The source variables are, for each visible head argument, the instance
-- variables that its source text names. A type synonym can drop an
-- argument, as @type MemoStateT s k v = StateCache (Container s)@ drops
-- @k@ and @v@. GHC takes the variables of a head argument before it
-- expands the synonyms. Thus @MemoStateT c k v m@ determines @k@ and @v@
-- in @instance MonadCache k v (MemoStateT c k v m)@ of @monad-memo@.
checkInstanceFunDeps :: Maybe SourceSpan -> ClassInfo -> [TyVarId] -> [[TyVarId]] -> [TcType] -> [Pred] -> TcM ()
checkInstanceFunDeps loc classInfo tyVars sourceVariables headTypes context =
  unless (null (ciFunDeps classInfo)) $ do
    headTypes' <- classDependencyArguments classInfo =<< mapM zonkType headTypes
    -- The kind of a type variable reaches its kind variables, so the
    -- context has to be as solved as the head: @(a :: TYPE r)@ determines
    -- @r@ only once the kind of @a@ is known.
    context' <- mapM zonkPred context
    contextDependencies <- predicateFunDeps tyVars context'
    forM_ (ciFunDeps classInfo) (checkCoverage loc classInfo tyVars sourceVariables headTypes' contextDependencies)
    others <- getClassInstances (ciTyCon classInfo)
    forM_ others $ \other -> do
      otherHead <- classDependencyArguments classInfo =<< freshenTypes (iiTyVars other) (iiHead other)
      forM_ (ciFunDeps classInfo) (checkConsistency loc classInfo headTypes' otherHead)

-- | An instance whose dependent parameters mention a type variable that its
-- determining parameters do not determine is not itself determined by the
-- dependency.
--
-- Which variables the determining parameters determine depends on the
-- extension in force. The strict condition of Haskell counts only the
-- variables they mention. @UndecidableInstances@ asks for the liberal
-- condition, which also counts the variables that the functional
-- dependencies of the instance context reach from those: the standard
-- lifting instance of a monad transformer needs it, since it takes the
-- state type of the class from its context rather than from its head.
checkCoverage :: Maybe SourceSpan -> ClassInfo -> [TyVarId] -> [[TyVarId]] -> [TcType] -> [([TyVarId], [TyVarId])] -> FunDep -> TcM ()
checkCoverage loc classInfo tyVars sourceVariables headTypes contextDependencies dependency = do
  liberal <- getUndecidableInstances
  determinerPositions <- dependencyDeterminers classInfo dependency
  let determiners = atPositions determinerPositions headTypes
      determined = atPositions (fdDetermined dependency) headTypes
      mentioned types = [tyVar | tyVar <- tyVars, any (typeMentionsTyVar tyVar) types]
      sourceDeterminers = concat (atPositions determinerPositions sourceVariables)
      mentionedDeterminers =
        mentioned determiners
          <> [tyVar | tyVar <- tyVars, any (sameTyVar tyVar) sourceDeterminers, not (any (typeMentionsTyVar tyVar) determiners)]
      reached
        | liberal = closeOver contextDependencies mentionedDeterminers
        | otherwise = mentionedDeterminers
      escaping = filter (\variable -> not (any (sameTyVar variable) reached)) (mentioned determined)
  unless (null escaping) $
    emitError loc (funDepCoverageError classInfo headTypes dependency)

-- | The functional dependencies that the predicates of an instance context
-- state, as the type variables on each side.
predicateFunDeps :: [TyVarId] -> [Pred] -> TcM [([TyVarId], [TyVarId])]
predicateFunDeps tyVars context =
  concat <$> mapM predicateDependencies context
  where
    predicateDependencies predicate =
      case predicate of
        ClassPred className arguments -> do
          classInfo <- lookupClass className
          case classInfo of
            Nothing -> pure []
            Just info -> do
              arguments' <- classDependencyArguments info arguments
              dependencies <- mapM (\dependency -> (,) dependency <$> dependencyDeterminers info dependency) (ciFunDeps info)
              let variables positions =
                    [ tyVar
                    | tyVar <- tyVars,
                      any (typeMentionsTyVar tyVar) (atPositions positions arguments')
                    ]
              pure
                [ (variables determinerPositions, variables (fdDetermined dependency))
                | (dependency, determinerPositions) <- dependencies
                ]
        -- An equality in the context determines each side from the other:
        -- @instance texp ~ TExp a => IsCode Q a (Q texp)@ determines @a@
        -- from @texp@.
        EqPred left right -> do
          let variables ty = [tyVar | tyVar <- tyVars, typeMentionsTyVar tyVar ty]
          pure [(variables left, variables right), (variables right, variables left)]
        _ -> pure []

-- | Extend a set of type variables with every variable that a functional
-- dependency of the instance context reaches from it.
closeOver :: [([TyVarId], [TyVarId])] -> [TyVarId] -> [TyVarId]
closeOver dependencies = go
  where
    go reached =
      let step =
            [ determined
            | (determiners, determineds) <- dependencies,
              all (\variable -> any (sameTyVar variable) reached) determiners,
              determined <- determineds,
              not (any (sameTyVar determined) reached)
            ]
       in if null step then reached else go (reached <> step)

-- | Two instances that agree on the determining parameters must agree on the
-- parameters that the dependency determines.
checkConsistency :: Maybe SourceSpan -> ClassInfo -> [TcType] -> [TcType] -> FunDep -> TcM ()
checkConsistency loc classInfo headTypes otherHead dependency = do
  determinerPositions <- dependencyDeterminers classInfo dependency
  let determiners = atPositions determinerPositions
  case unifyOpen Map.empty (determiners headTypes) (determiners otherHead) of
    Unified substitution -> do
      kindsAgree <- substitutionKindsAgree substitution (headTypes <> otherHead)
      when kindsAgree $
        case unifyOpen substitution (determined headTypes) (determined otherHead) of
          NotUnified ->
            emitError loc (funDepConflictError classInfo headTypes otherHead dependency)
          _ -> pure ()
    _ -> pure ()
  where
    determined = atPositions (fdDetermined dependency)

-- | 'unifyOpen' does not compare kinds. Thus, it can bind a type variable
-- to a type of a different kind. A substitution of this type does not
-- unify the two instance heads.
--
-- For @instance C (E a)@ and @instance C (t E)@ with @t :: (Type -> Type)
-- -> Type@, 'unifyOpen' binds @t@ to @E@ and @a@ to @E@. The kinds of
-- @a@ and @E@ do not agree, so the heads do not unify.
substitutionKindsAgree :: Map Unique TcType -> [TcType] -> TcM Bool
substitutionKindsAgree substitution types = do
  let bound =
        [ (tyVar, ty)
        | tyVar <- nubBy sameTyVar (concatMap headTyVars types),
          Just ty <- [Map.lookup (tvUnique tyVar) substitution]
        ]
  kindPairs <- forM bound $ \(tyVar, ty) -> do
    variableKind <- zonkKind (tvKind tyVar)
    boundKind <- tcTypeKind ty >>= zonkKind
    pure (applySubst substitution variableKind, applySubst substitution boundKind)
  case unifyOpen substitution (map fst kindPairs) (map snd kindPairs) of
    NotUnified -> pure False
    _ -> not . or <$> mapM (uncurry kindsApart) kindPairs

-- | Whether two kinds can never be equal. 'unifyOpen' gives no answer for
-- an arrow kind and a constructor application such as @Type@, because
-- @Type@ is @TYPE LiftedRep@. The head of the application tells that the
-- two kinds are apart, if the head is not a type family.
kindsApart :: TcType -> TcType -> TcM Bool
kindsApart left right =
  case (left, right) of
    (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
      (||) <$> kindsApart leftArgument rightArgument <*> kindsApart leftResult rightResult
    (TcFunTy {}, other) -> generativeHead other
    (other, TcFunTy {}) -> generativeHead other
    _ -> pure $ case unifyOpen Map.empty [left] [right] of
      NotUnified -> True
      _ -> False
  where
    generativeHead ty =
      case ty of
        TcTyConApp tyCon _ _ -> generative tyCon
        TcKindedTyCon tyCon _ -> generative tyCon
        _ -> pure False
    generative tyCon =
      maybe False ((`elem` [ClassTyCon, DataTyCon, NewtypeTyCon, DataFamilyTyCon]) . tciFlavor)
        <$> lookupTyConByIdentity tyCon

-- | The type variables of an instance head, outside of each quantifier.
headTyVars :: TcType -> [TyVarId]
headTyVars ty =
  case ty of
    TcTyVar tyVar -> [tyVar]
    TcKindedTyCon _ kindArguments -> concatMap headTyVars kindArguments
    TcTyConApp _ kindArguments arguments -> concatMap headTyVars (kindArguments <> arguments)
    TcFunTy argument result -> headTyVars argument <> headTyVars result
    TcAppTy function argument -> headTyVars function <> headTyVars argument
    _ -> []

funDepCoverageError :: ClassInfo -> [TcType] -> FunDep -> TcErrorKind
funDepCoverageError classInfo headTypes dependency =
  InstanceFunDepCoverage
    (ClassPred (ciTyCon classInfo) headTypes)
    (funDepNames classInfo (fdDeterminers dependency))
    (funDepNames classInfo (fdDetermined dependency))

funDepConflictError :: ClassInfo -> [TcType] -> [TcType] -> FunDep -> TcErrorKind
funDepConflictError classInfo headTypes otherHead dependency =
  InstanceFunDepConflict
    (ClassPred (ciTyCon classInfo) headTypes)
    (ClassPred (ciTyCon classInfo) otherHead)
    (funDepNames classInfo (fdDeterminers dependency))
    (funDepNames classInfo (fdDetermined dependency))

-- | The source names of the class parameters at the given positions.
funDepNames :: ClassInfo -> [Int] -> [Text]
funDepNames classInfo positions = map tvName (atPositions positions (ciTyVars classInfo <> ciKindTyVars classInfo))

-- | The positions of the parameters that determine a dependency, in the
-- order that 'classDependencyArguments' gives.
--
-- The kind of a determining parameter is part of it, so each kind
-- parameter that this kind mentions also determines the dependency. For
-- @class Reifies (s :: k) a | s -> a@, the instances @Reifies (n :: Nat)
-- Integer@ and @Reifies (Z :: Type) Int@ do not agree on @s@, because
-- their kinds do not agree.
dependencyDeterminers :: ClassInfo -> FunDep -> TcM [Int]
dependencyDeterminers info dependency = do
  -- An inferred class kind can still be a meta variable here.
  kinds <- mapM (zonkKind . tvKind) (atPositions (fdDeterminers dependency) (ciTyVars info))
  pure $
    fdDeterminers dependency
      <> [ length (ciTyVars info) + index
         | (index, kindTyVar) <- zip [0 ..] (ciKindTyVars info),
           any (typeMentionsTyVar kindTyVar) kinds
         ]

-- | Visible parameters come first. Implicit kind parameters follow them.
classDependencyArguments :: ClassInfo -> [TcType] -> TcM [TcType]
classDependencyArguments info arguments
  | null (ciKindTyVars info) = pure arguments
  | otherwise = do
      actualKinds <- mapM (tcTypeKind >=> zonkKind) arguments
      formalKinds <- mapM (zonkKind . tvKind) (ciTyVars info)
      let substitution = fromMaybe Map.empty (matchTypes formalKinds actualKinds)
      pure (arguments <> map (applySubst substitution . TcTyVar) (ciKindTyVars info))

-- | The elements at the given positions. A position that the list does not
-- reach contributes nothing.
atPositions :: [Int] -> [a] -> [a]
atPositions positions values =
  [value | position <- positions, value <- take 1 (drop position values)]

-- | Rename the type variables of an instance head, so that unifying two
-- instance heads cannot confuse variables that share a unique.
freshenTypes :: [TyVarId] -> [TcType] -> TcM [TcType]
freshenTypes tyVars types = do
  renamings <- mapM freshen tyVars
  let substitution = Map.fromList renamings
  pure (map (applySubst substitution) types)
  where
    freshen tyVar = do
      unique <- freshUnique
      pure (tvUnique tyVar, TcTyVar (mkTyVarId (tvName tyVar) unique (tvKind tyVar)))

-- | The outcome of unifying two instance heads. Every type variable is
-- flexible: both sides are instance heads, and their variables are
-- quantified by their own instance.
data UnifyOpen
  = Unified !(Map Unique TcType)
  | -- | The types have incompatible rigid structure.
    NotUnified
  | -- | The types may or may not unify, so an instance check must not
    -- report anything.
    Unknown

unifyOpen :: Map Unique TcType -> [TcType] -> [TcType] -> UnifyOpen
unifyOpen substitution left right
  | length left /= length right = Unknown
  | otherwise = foldl step (Unified substitution) (zip left right)
  where
    step (Unified current) (l, r) = unifyOpenType current l r
    step outcome _ = outcome

unifyOpenType :: Map Unique TcType -> TcType -> TcType -> UnifyOpen
unifyOpenType substitution left right =
  case (walk substitution left, walk substitution right) of
    (TcMetaTv {}, _) -> Unknown
    (_, TcMetaTv {}) -> Unknown
    (TcTyVar tyVar, other) -> bind substitution tyVar other
    (other, TcTyVar tyVar) -> bind substitution tyVar other
    (TcForAllTy {}, _) -> Unknown
    (_, TcForAllTy {}) -> Unknown
    (TcQualTy {}, _) -> Unknown
    (_, TcQualTy {}) -> Unknown
    (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
      unifyOpen substitution [leftArgument, leftResult] [rightArgument, rightResult]
    (leftType, rightType)
      | Just leftTyCon <- bareTyCon leftType,
        Just rightTyCon <- bareTyCon rightType ->
          if tyConKey leftTyCon == tyConKey rightTyCon then Unified substitution else NotUnified
    (TcArrowTy, TcArrowTy) -> Unified substitution
    (leftType, rightType) ->
      case (splitApp leftType, splitApp rightType) of
        (Just (leftFunction, leftArgument), Just (rightFunction, rightArgument)) ->
          unifyOpen substitution [leftFunction, leftArgument] [rightFunction, rightArgument]
        (Nothing, Nothing) -> NotUnified
        _ -> Unknown

-- | Peel one argument off an applied type, so that a saturated type
-- constructor and a partial application decompose the same way.
splitApp :: TcType -> Maybe (TcType, TcType)
splitApp ty =
  case ty of
    TcAppTy function argument -> Just (function, argument)
    TcTyConApp tyCon kindArguments arguments
      | not (null arguments) -> Just (TcTyConApp tyCon kindArguments (init arguments), last arguments)
    _ -> Nothing

-- | Follow the substitution to the type a variable stands for.
walk :: Map Unique TcType -> TcType -> TcType
walk substitution ty =
  case ty of
    TcTyVar tyVar
      | Just bound <- Map.lookup (tvUnique tyVar) substitution -> walk substitution bound
    _ -> ty

bind :: Map Unique TcType -> TyVarId -> TcType -> UnifyOpen
bind substitution tyVar ty
  | TcTyVar other <- ty, tvUnique other == tvUnique tyVar = Unified substitution
  | typeMentionsTyVar tyVar resolved = NotUnified
  | otherwise = Unified (Map.insert (tvUnique tyVar) ty substitution)
  where
    -- The occurs check must look through the substitution. If it does not,
    -- the substitution can get a cycle, and 'walk' then does not stop.
    -- An example is the unification of @e -> e -> e@ with @e' -> e'@.
    -- The check keeps the substitution acyclic, so each variable chain is
    -- shorter than the substitution.
    resolved = iterate (applySubst substitution) ty !! (Map.size substitution + 1)
