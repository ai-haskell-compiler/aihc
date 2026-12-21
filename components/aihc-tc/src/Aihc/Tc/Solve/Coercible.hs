{-# LANGUAGE MultiWayIf #-}

-- | Check representation constraints before FC conversion.
module Aihc.Tc.Solve.Coercible (isCoercibleClass, solveCoercible, solveCoercibleFromGivens, isRepresentationParameter, solverRoleFacts) where

import Aihc.Resolve (ResolutionNamespace (..))
import Aihc.Tc.Env
import Aihc.Tc.Kind (tcTypeKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Roles (RoleFacts (..), isPhantomParameter)
import Aihc.Tc.Roles qualified as Roles
import Aihc.Tc.Solve.Congruence (applyGivenSubst)
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon, reduceTypeFamilies)
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyTypes)
import Aihc.Tc.Zonk (zonkType)
import Control.Monad (zipWithM, (<=<))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT)
import Control.Monad.Trans.State.Strict (StateT, get, put)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)

isCoercibleClass :: TyCon -> TcM Bool
isCoercibleClass constructor = do
  wired <- wiredTyConIdentity tcWiringCoercibleTyCon
  pure (constructor == wired)

-- | Use nominal arguments unless a container has a known representation role.
-- Unknown outer types wait for other constraints.
--
-- A @Coercible@ given solves the pair it names at any representational
-- position, so @Coercible b c@ also solves @Coercible (a -> b) (a -> c)@.
--
-- The callback solves an inner pair whose head is a rigid type variable.
-- Only a given can relate such a pair, and a quantified given needs the
-- full given machinery.
--
-- A given equality with a type family application on one side rewrites
-- that application to the other side. With the givens @Coercible Term t@
-- and @SubstArg t ~ t@, the wanted @Coercible Term (SubstArg t)@ becomes
-- the given. The evidence of a @Coercible@ constraint has no proof term,
-- thus the rewrite needs no cast.
--
-- A given whose head is a type family, as @Dom (WrapMono mono) a@, can
-- reduce to an equality such as @a ~ Element mono@. The solver then uses
-- the reduced predicates as givens too.
solveCoercible :: TyCon -> [Pred] -> (TcType -> TcType -> TcM Bool) -> TcType -> TcType -> TcM Bool
solveCoercible coercibleClass rawGivens solveNested wantedLeft wantedRight = do
  family <- isTypeFamilyTyCon
  reduced <- concat <$> mapM reducedGiven rawGivens
  let givens = rawGivens <> reduced
  rewrites <- mapM normalizeRewrite (givenRewrites family givens)
  solveCoercibleWith rewrites coercibleClass givens solveNested wantedLeft wantedRight
  where
    reducedGiven predicate =
      case predicate of
        IrredPred constraint -> do
          kinds <- getKinds
          constraint' <- reduceTypeFamilies =<< zonkType constraint
          pure (fromMaybe [] (constraintTypeToPreds kinds constraint'))
        _ -> pure []
    normalizeRewrite (from, to) = (,) <$> (reduceTypeFamilies =<< zonkType from) <*> (reduceTypeFamilies =<< zonkType to)

-- | The given equalities that rewrite a type family application or a rigid
-- type variable. For a family application, the other side must not be a
-- family application too, so that each rewrite goes in one direction.
--
-- A given equality with a rigid type variable side rewrites that variable
-- too, as in GHC. In @instance (b ~ f c, w ~ K f a c) => C f w (a -> b)@
-- with @class Coercible w x => C f w x@, the superclass wanted @Coercible
-- w (a -> b)@ becomes @Coercible (K f a c) (a -> f c)@, and the newtype
-- @K@ then unwraps. The other side must not mention the variable, so that
-- the rewrite ends. A family rewrite applies first, because its family
-- application can name the variable.
givenRewrites :: (TyCon -> Bool) -> [Pred] -> [(TcType, TcType)]
givenRewrites family givens =
  -- 'applyGivenSubst' applies the last rewrite of the list first.
  variableRewrites <> familyRewrites
  where
    familyRewrites =
      [ rewrite
      | EqPred left right <- givens,
        rewrite <- case (familyApplication left, familyApplication right) of
          (True, False) -> [(left, right)]
          (False, True) -> [(right, left)]
          _ -> []
      ]
    variableRewrites =
      [ rewrite
      | EqPred left right <- givens,
        not (familyApplication left || familyApplication right),
        rewrite <- case (left, right) of
          (TcTyVar variable, _) | not (mentionsVariable variable right) -> [(left, right)]
          (_, TcTyVar variable) | not (mentionsVariable variable left) -> [(right, left)]
          _ -> []
      ]
    -- A qualified type can name the variable in a predicate. Such a type
    -- gives no rewrite.
    mentionsVariable variable ty =
      case ty of
        TcTyVar other -> tvUnique other == tvUnique variable
        TcMetaTv {} -> False
        TcTyConApp _ kindArguments arguments -> any (mentionsVariable variable) (kindArguments <> arguments)
        TcArrowTy -> False
        TcFunTy argument result -> mentionsVariable variable argument || mentionsVariable variable result
        TcForAllTy binder body -> tvUnique binder /= tvUnique variable && mentionsVariable variable body
        TcQualTy {} -> True
        TcAppTy function argument -> mentionsVariable variable function || mentionsVariable variable argument
        TcTyLit {} -> False
    familyApplication ty =
      case ty of
        TcTyConApp tyCon _ _ -> family tyCon
        TcAppTy function _ -> familyApplication function
        _ -> False

solveCoercibleWith :: [(TcType, TcType)] -> TyCon -> [Pred] -> (TcType -> TcType -> TcM Bool) -> TcType -> TcType -> TcM Bool
solveCoercibleWith givenRewriteList coercibleClass givens solveNested wantedLeft wantedRight = do
  edges <- mapM normalizeEdge [(left, right) | ClassPred className [left, right] <- givens, className == coercibleClass]
  -- The first pass does not unify a meta variable at a representational
  -- position. A nominal position can then give the variable its type, as
  -- @MinQueue b@ against @MinQueue (Down a)@ does. The second pass permits
  -- the unification that the first pass did not do.
  waited <- go True edges [] False wantedLeft wantedRight
  if waited then pure True else go False edges [] False wantedLeft wantedRight
  where
    normalizeEdge (left, right) = (,) <$> normalize left <*> normalize right
    normalize = reduceTypeFamilies . applyGivenSubst givenRewriteList <=< reduceTypeFamilies <=< zonkType
    go wait edges visited nested rawLeft rawRight = do
      left <- normalize rawLeft
      right <- normalize rawRight
      if left == right || (left, right) `elem` edges || (right, left) `elem` edges
        then pure True
        else
          if length visited >= 100 || (left, right) `elem` visited
            then pure False
            else shapes wait edges ((left, right) : visited) nested left right
    -- Two polytypes, as the fields of @newtype Throw e = MkThrow (forall
    -- a. Eff e a)@ at two types, have the same representation when their
    -- bodies have it under one binder, as in GHC.
    shapes wait edges visited nested (TcForAllTy leftBinder leftBody) (TcForAllTy rightBinder rightBody)
      | tvKind leftBinder == tvKind rightBinder =
          go wait edges visited nested leftBody (applySubst (Map.singleton (tvUnique rightBinder) (TcTyVar leftBinder)) rightBody)
    -- A promoted data constructor has nominal kind arguments and
    -- representational value arguments, as in GHC. The givens @Coercible r
    -- r'@ and @Coercible rs rs'@ solve @Coercible (r ': rs) (r' ': rs')@.
    shapes wait edges visited _ left right
      | Just (constructor, kindArguments, arguments) <- promotedApplication left,
        Just (constructor', kindArguments', arguments') <- promotedApplication right,
        constructor == constructor',
        length kindArguments == length kindArguments',
        length arguments == length arguments' = do
          kindsEqual <- and <$> zipWithM nominal kindArguments kindArguments'
          if kindsEqual
            then and <$> zipWithM (go wait edges visited True) arguments arguments'
            else pure False
    -- Both parameters of the arrow are representational, as in GHC. This
    -- is also true for a partial arrow: @Coercible a b@ solves
    -- @Coercible ((->) a) ((->) b)@.
    shapes wait edges visited _ left right
      | Just arguments <- arrowApplication left,
        Just arguments' <- arrowApplication right,
        length arguments == length arguments' =
          and <$> zipWithM (go wait edges visited True) arguments arguments'
    shapes wait edges visited nested leftType@(TcTyCon left args) rightType@(TcTyCon right args')
      | left == right,
        length args == length args' = do
          -- A data family has nominal parameters, but two of its
          -- applications can still have the same representation through
          -- a newtype instance. Unwrap such an instance first.
          family <- isDataFamily left
          unwrapped <- if family then unwrapEither leftType rightType else pure Nothing
          case unwrapped of
            Just (leftInner, rightInner) -> go wait edges visited nested leftInner rightInner
            Nothing -> do
              saved <- lift get
              decomposed <- decompose
              -- The arguments can differ although the two sides have the
              -- same representation: @Backwards (Backwards f) a@ unwraps
              -- to @Backwards f a@. Unwrap a newtype side, as GHC does.
              if decomposed
                then pure True
                else do
                  -- A failed decomposition must not keep its unifications.
                  lift (put saved)
                  inner <- unwrapEither leftType rightType
                  case inner of
                    Just (leftInner, rightInner) -> go wait edges visited nested leftInner rightInner
                    Nothing -> overApplied
      where
        -- A type family applied to more arguments than its arity, as
        -- @R a x@, is an application of @R a@ to @x@. Thus the given
        -- @Coercible (R a) (R b)@ solves @Coercible (R a x) (R b x)@.
        -- Only a family head takes this path. For a data type the
        -- decomposition above is already complete.
        overApplied = do
          isFamily <- isTypeFamilyTyCon
          case (splitApplication leftType, splitApplication rightType) of
            (Just (leftFunction, leftArgument), Just (rightFunction, rightArgument))
              | isFamily left,
                leftArgument == rightArgument ->
                  go wait edges visited True leftFunction rightFunction
            _ -> pure False
        decompose = decomposeArguments wait edges visited left args args'
    -- A partial application of a poly-kinded type constructor keeps its
    -- kind arguments, so it is an application spine, as @Strategy \@k m f n
    -- z@. Its arguments have the roles of the parameters, as in a saturated
    -- application. Thus a phantom parameter accepts any two arguments. A
    -- failed decomposition does not keep its unifications, and the general
    -- rules below try the pair.
    shapes wait edges visited nested left right
      | (TcKindedTyCon constructor kindArguments, arguments@(_ : _)) <- collectTypeApplications left,
        (TcKindedTyCon constructor' kindArguments', arguments') <- collectTypeApplications right,
        constructor == constructor',
        not (isPromoted constructor),
        length kindArguments == length kindArguments',
        length arguments == length arguments' = do
          saved <- lift get
          kindsEqual <- and <$> zipWithM nominal kindArguments kindArguments'
          decomposed <- if kindsEqual then decomposeArguments wait edges visited constructor arguments arguments' else pure False
          if decomposed
            then pure True
            else do
              lift (put saved)
              general wait edges visited nested left right
    shapes wait edges visited nested left right = general wait edges visited nested left right
    -- Decompose two applications of a data type by the roles of its
    -- parameters.
    decomposeArguments wait edges visited constructor arguments arguments' =
      and
        <$> sequence
          [ do
              phantom <- isPhantomParameter solverRoleFacts constructor index
              representational <- Roles.isRepresentationParameter solverRoleFacts constructor index
              if
                | phantom -> phantomPair argument argument'
                | representational -> go wait edges visited True argument argument'
                | otherwise -> nominal argument argument'
          | (index, (argument, argument')) <- zip [0 ..] (zip arguments arguments')
          ]
    general wait edges visited nested left right = do
      leftRepresentation <- representation left
      rightRepresentation <- representation right
      case (leftRepresentation, rightRepresentation) of
        (Just inner, _) -> go wait edges visited nested inner right
        (_, Just inner) -> go wait edges visited nested left inner
        -- Two applications to the same argument have the same
        -- representation when their functions have it, as in GHC:
        -- @Coercible f g@ solves @Coercible (f x) (g x)@. The argument
        -- position is nominal, so the arguments must be equal already.
        _
          | Just (leftFunction, leftArgument) <- splitApplication left,
            Just (rightFunction, rightArgument) <- splitApplication right,
            leftArgument == rightArgument -> do
              functions <- go wait edges visited True leftFunction rightFunction
              if functions then pure True else viaGiven wait edges visited nested left right
        -- The wanted that the caller solves is in its visited list, so
        -- the callback does not loop on it.
        _
          | hasRigidHead left || hasRigidHead right -> do
              solved <- solveNested left right
              if solved then pure True else viaGiven wait edges visited nested left right
        _ -> viaGiven wait edges visited nested left right
    -- A @Coercible@ given with a type variable side rewrites that variable,
    -- as in GHC. With the given @Coercible a (M k v)@, the wanted
    -- @Coercible a (M t v)@ becomes @Coercible (M k v) (M t v)@, and a
    -- nominal parameter then gives @t ~ k@. A failed rewrite must not keep
    -- its unifications.
    viaGiven wait edges visited nested left right = tryRewrites rewrites
      where
        rewrites =
          [(other, right) | isRigid left, other <- endpoints left]
            <> [(left, other) | isRigid right, other <- endpoints right]
        endpoints ty = [other | (a, b) <- edges, other <- [b | a == ty] <> [a | b == ty]]
        tryRewrites [] = fallback wait nested left right
        tryRewrites ((left', right') : rest) = do
          saved <- lift get
          solved <- go wait edges visited nested left' right'
          if solved
            then pure True
            else do
              lift (put saved)
              tryRewrites rest
    promotedApplication ty =
      case collectTypeApplications ty of
        (TcKindedTyCon constructor kindArguments, arguments)
          | isPromoted constructor -> Just (constructor, kindArguments, arguments)
        (TcTyCon constructor headArguments, arguments)
          | isPromoted constructor -> Just (constructor, [], headArguments <> arguments)
        _ -> Nothing
    isPromoted constructor = tyConNamespace constructor == ResolutionNamespaceTerm
    -- The arguments of an application of the arrow: none for the bare
    -- arrow, one for a partial arrow, and two for a function type.
    arrowApplication ty =
      case ty of
        TcArrowTy -> Just []
        TcAppTy TcArrowTy argument -> Just [argument]
        TcAppTy (TcAppTy TcArrowTy argument) result -> Just [argument, result]
        TcFunTy argument result -> Just [argument, result]
        _ -> Nothing
    isRigid TcTyVar {} = True
    isRigid _ = False
    -- A meta variable can become a newtype of a type constructor later, so
    -- its pair with a type constructor must wait. A unification here can
    -- bind a wrong type to it. This is also true for an application of a
    -- meta variable: @m0 (v0 a)@ can become @R m (v a)@, which unwraps to
    -- @Int -> m (v a)@. A unification of @m0 (v0 a)@ with @Int -> m (v
    -- a)@ gives @m0 := (->) Int@, which is wrong.
    fallback wait nested left right
      | isMetaHeaded left && hasTyConHead right || isMetaHeaded right && hasTyConHead left = pure False
      | wait && (isMeta left || isMeta right) = pure False
      | nested = nominal left right
      -- Equal types have the same representation, so a chain of given
      -- equalities, as the @ctx ~ V@ of a GADT match, solves the pair.
      | otherwise = givenEqual left right
    splitApplication ty =
      case ty of
        TcAppTy function argument -> Just (function, argument)
        TcTyConApp constructor kindArguments arguments@(_ : _) -> Just (TcTyConApp constructor kindArguments (init arguments), last arguments)
        _ -> Nothing
    hasRigidHead ty = case ty of
      TcAppTy function _ -> hasRigidHead function
      TcTyVar {} -> True
      _ -> False
    isMeta TcMetaTv {} = True
    isMeta _ = False
    isMetaHeaded ty = case ty of
      TcAppTy function _ -> isMetaHeaded function
      _ -> isMeta ty
    hasTyConHead ty = case ty of
      TcMetaTv {} -> False
      TcTyVar {} -> False
      TcAppTy function _ | isMetaHeaded function -> False
      _ -> True
    -- Any type is correct at a phantom position. A meta variable there
    -- takes the type on the other side, so that it is not ambiguous.
    phantomPair left right
      | isMeta left || isMeta right = True <$ unifyTypes left right
      | otherwise = pure True
    -- A given equality, as the @b ~ t@ of a GADT match, makes two
    -- different types equal at a nominal position.
    nominal left right = do
      result <- unifyTypes left right
      case result of
        Right () -> pure True
        _ -> do
          direct <- givenEqual left right
          if direct then pure True else nominalParts left right
    -- Two applications of one type constructor are equal when the givens
    -- make their arguments equal, as @e ': localEs@ and @e ': es@ with the
    -- part @localEs ~ es@ of a given (see 'givenParts'). This is also true
    -- for a type family, as @providedEs ++ localEs@ and @providedEs ++
    -- es@ of @effectful-core@ Effectful.Provider.List.
    nominalParts left right = do
      left' <- normalize left
      right' <- normalize right
      case (left', right') of
        (TcTyConApp constructor kindArguments arguments, TcTyConApp constructor' kindArguments' arguments')
          | constructor == constructor',
            length kindArguments == length kindArguments',
            length arguments == length arguments',
            not (null kindArguments && null arguments) ->
              and <$> zipWithM nominal (kindArguments <> arguments) (kindArguments' <> arguments')
        (TcAppTy function argument, TcAppTy function' argument') ->
          (&&) <$> nominal function function' <*> nominal argument argument'
        (TcFunTy argument result, TcFunTy argument' result') ->
          (&&) <$> nominal argument argument' <*> nominal result result'
        _ -> pure False
    givenEqual left right = do
      family <- isTypeFamilyTyCon
      equalities <- concatMap (givenParts family) <$> mapM normalizeEdge [(givenLeft, givenRight) | EqPred givenLeft givenRight <- givens]
      left' <- normalize left
      right' <- normalize right
      pure (connected equalities [left'] [left'] right')
    -- A given equality of two applications of one type constructor also
    -- makes their arguments equal, as GHC decomposes it. The match on
    -- @ProvideWith@ of @effectful-core@ Effectful.Provider gives @Eff
    -- localEs ~ Eff es@. The nominal argument @e ': localEs@ of @Eff@ is
    -- then equal to @e ': es@ through the part @localEs ~ es@.
    givenParts family edge@(left, right) =
      edge : case (left, right) of
        (TcTyConApp constructor kindArguments arguments, TcTyConApp constructor' kindArguments' arguments')
          | constructor == constructor',
            not (family constructor),
            length kindArguments == length kindArguments',
            length arguments == length arguments' ->
              concatMap (givenParts family) (zip (kindArguments <> arguments) (kindArguments' <> arguments'))
        (TcAppTy function argument, TcAppTy function' argument') ->
          givenParts family (function, function') <> givenParts family (argument, argument')
        (TcFunTy argument result, TcFunTy argument' result') ->
          givenParts family (argument, argument') <> givenParts family (result, result')
        _ -> []
    representation (TcTyCon constructor arguments) = do
      info <- lookupDataType constructor
      case info of
        Just dataType
          | dtiFlavor dataType == NewtypeTyCon,
            length arguments <= length (dtiTyVars dataType),
            [con] <- dtiConstructors dataType,
            [field] <- dciFields con,
            Just body <- etaReduce (drop (length arguments) (dtiTyVars dataType)) (dcfiType field) -> do
              let (package, moduleName') = dciOrigin con
              visible <- isTermVisible (GlobalTerm package moduleName' (dciName con))
              if visible
                then do
                  kindSubstitution <- fieldKindSubstitution (dtiTyVars dataType) arguments body
                  let substitution = Map.fromList (zip (map tvUnique (dtiTyVars dataType)) arguments) `Map.union` kindSubstitution
                  pure (Just (applySubst substitution body))
                else pure Nothing
        _ -> familyInstanceRepresentation constructor arguments
    representation _ = pure Nothing
    -- The substitution of the arguments replaces each free parameter of the
    -- field, with its kind. A binder of a polytype field keeps the kind of
    -- the declaration. In @newtype A (f :: k -> Type) = A (forall (t ::
    -- k). f t)@, the binder @t@ of @A g@ must have the kind of the argument
    -- of @g@, as the binder of the other side has. Thus the kind variables
    -- of the declaration get the kinds of the arguments, as in the axiom.
    -- Only a polytype field needs this.
    fieldKindSubstitution parameters arguments body
      | hasForAll body = do
          argumentKinds <- mapM tcTypeKind arguments
          pure (fromMaybe Map.empty (matchTypes (map tvKind (take (length arguments) parameters)) argumentKinds))
      | otherwise = pure Map.empty
    hasForAll ty =
      case ty of
        TcForAllTy {} -> True
        TcTyConApp _ kindArguments typeArguments -> any hasForAll (kindArguments <> typeArguments)
        TcFunTy argument result -> hasForAll argument || hasForAll result
        TcAppTy function argument -> hasForAll function || hasForAll argument
        TcQualTy _ inner -> hasForAll inner
        _ -> False
    -- A newtype that is not fully applied has a representation when GHC
    -- can eta-reduce its axiom. For @newtype Graph a = UG (G.Graph a)@,
    -- the unapplied @Graph@ has the representation @G.Graph@. Each missing
    -- parameter must be a trailing argument of the field type, and the
    -- remaining function must not mention it.
    etaReduce missing fieldType = do
      body <- stripArguments (reverse missing) fieldType
      if any (`elem` Roles.typeVariables body) (map tvUnique missing)
        then Nothing
        else Just body
    stripArguments [] body = Just body
    stripArguments (variable : rest) body =
      case splitApplication body of
        Just (function, TcTyVar argument)
          | tvUnique argument == tvUnique variable -> stripArguments rest function
        _ -> Nothing
    unwrapEither left right = do
      leftRepresentation <- representation left
      case leftRepresentation of
        Just inner -> pure (Just (inner, right))
        Nothing -> fmap (left,) <$> representation right

-- | The representation of a data family application that matches a newtype
-- instance. As for an ordinary newtype, the instance constructor must be in
-- scope. The FC desugarer casts with the axioms of the instance.
familyInstanceRepresentation :: TyCon -> [TcType] -> TcM (Maybe TcType)
familyInstanceRepresentation constructor arguments = do
  family <- isDataFamily constructor
  if not family
    then pure Nothing
    else do
      instances <- getDataFamilyInstances
      let target = TcTyCon constructor arguments
          candidates =
            [ (con, applySubst substitution (dcfiType field))
            | familyInstance <- instances,
              dfiiIsNewtype familyInstance,
              TcTyCon familyTyCon _ <- [dfiiFamilyType familyInstance],
              familyTyCon == constructor,
              [con] <- [dfiiConstructors familyInstance],
              null (dciExTyVars con),
              null (dciTheta con),
              [field] <- [dciFields con],
              Just substitution <- [matchTypes [dciResTy con] [target]]
            ]
      case candidates of
        [(con, inner)] -> do
          let (package, moduleName') = dciOrigin con
          visible <- isTermVisible (GlobalTerm package moduleName' (dciName con))
          pure (if visible then Just inner else Nothing)
        _ -> pure Nothing

isDataFamily :: TyCon -> TcM Bool
isDataFamily constructor = do
  info <- lookupTyConByIdentity constructor
  pure (fmap tciFlavor info == Just DataFamilyTyCon)

-- | Representational equality is symmetric and transitive, so a wanted also
-- follows from a chain of @Coercible@ givens. The evidence carries no proof
-- term, thus the chain only has to exist.
solveCoercibleFromGivens :: TyCon -> [Pred] -> TcType -> TcType -> TcM Bool
solveCoercibleFromGivens coercibleClass givens rawLeft rawRight = do
  edges <- mapM normalizeEdge [(left, right) | ClassPred className [left, right] <- givens, className == coercibleClass]
  start <- normalize rawLeft
  goal <- normalize rawRight
  pure (connected edges [start] [start] goal)
  where
    normalize = reduceTypeFamilies <=< zonkType
    normalizeEdge (left, right) = (,) <$> normalize left <*> normalize right

-- | Whether a chain of edges, in either direction, goes from the frontier
-- to the goal. The first list holds the types that the search has seen.
connected :: [(TcType, TcType)] -> [TcType] -> [TcType] -> TcType -> Bool
connected edges seen frontier goal
  | goal `elem` frontier = True
  | null next = False
  | otherwise = connected edges (seen <> next) next goal
  where
    next =
      nub
        [ neighbour
        | node <- frontier,
          (left, right) <- edges,
          neighbour <- [right | left == node] <> [left | right == node],
          neighbour `notElem` seen
        ]

-- | The facts of the constraint solver for the role rules.
solverRoleFacts :: RoleFacts (ReaderT TcEnv (StateT TcState TcResult))
solverRoleFacts = RoleFacts {roleFactsDataType = lookupDataType, roleFactsIsCoercible = isCoercibleClass, roleFactsClass = lookupClass}

-- | Whether one parameter of a type constructor holds its representation role.
-- Newtype deriving lifts coercions through such parameters.
isRepresentationParameter :: TyCon -> Int -> TcM Bool
isRepresentationParameter = Roles.isRepresentationParameter solverRoleFacts
