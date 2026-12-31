{-# LANGUAGE MultiWayIf #-}

-- | Check representation constraints before FC conversion.
module Aihc.Tc.Solve.Coercible (isCoercibleClass, solveCoercible, solveCoercibleFromGivens, isRepresentationParameter, solverRoleFacts) where

import Aihc.Resolve (ResolutionNamespace (..))
import Aihc.Tc.Condition (allM)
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
import Data.List (nubBy)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)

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
-- type variable. Each rewrite goes in one direction. When the two sides
-- are family applications, as in @Lazify (Rep a) ~ Arborify l@, the left
-- side becomes the right side. 'applyGivenSubst' applies each rewrite one
-- time, thus two such givens cannot make a cycle.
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
          (True, True) | not (equalType left right) -> [(left, right)]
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
        TcForAllTy binder body -> tvUnique binder /= tvUnique variable && mentionsVariable variable body
        TcQualTy {} -> True
        _ -> anyTypePart (const False) (mentionsVariable variable) ty
    familyApplication ty =
      case ty of
        TcTyConApp tyCon _ _ -> family tyCon
        TcAppTy function _ -> familyApplication function
        _ -> False

solveCoercibleWith :: [(TcType, TcType)] -> TyCon -> [Pred] -> (TcType -> TcType -> TcM Bool) -> TcType -> TcType -> TcM Bool
solveCoercibleWith givenRewriteList coercibleClass givens solveNested wantedLeft wantedRight = do
  edges <- concat <$> mapM givenEdges [(left, right) | ClassPred className [left, right] <- givens, className == coercibleClass]
  -- The solver does not unify a meta variable at a representational
  -- position, as in GHC. Only a nominal position gives the variable its
  -- type, as @MinQueue b@ against @MinQueue (Down a)@ does. Otherwise the
  -- wanted waits until other constraints give the variable its type.
  go edges [] False wantedLeft wantedRight
  where
    normalizeEdge (left, right) = (,) <$> normalize left <*> normalize right
    -- A newtype side of a given unwraps, as in GHC. The given @Coercible
    -- (m x) (N m x)@ with @newtype N m x = N x@ is also the given
    -- @Coercible (m x) x@.
    givenEdges (rawLeft, rawRight) = do
      left <- normalize rawLeft
      right <- normalize rawRight
      (_, lefts) <- unwrappings [left]
      (_, rights) <- unwrappings [right]
      pure [(leftSide, rightSide) | leftSide <- lefts, rightSide <- rights]
    -- A type and each type that it unwraps to, and whether the list has an
    -- end. A recursive newtype can unwrap to a type of the list, and the
    -- search stops there. It can also unwrap to a larger type each time, as
    -- @newtype N a = N (N [a])@ does, and then no type comes back. Such a
    -- list goes through one of its newtypes again and again, thus the limit
    -- is for each newtype. A long chain of different newtypes has no limit,
    -- because it has an end.
    --
    -- When the search reaches the limit, the list stops before the first
    -- newtype that comes back. The types after that would only make many
    -- more edges for each given.
    unwrappings seen@(current : earlier) = do
      large <- tooLarge current earlier
      if large || sameHeads current earlier >= stepLimit
        then pure (False, beforeRepeatedHead [] (reverse seen))
        else do
          inner <- traverse normalize =<< representation current
          case inner of
            Just next | not (any (equalType next) seen) -> unwrappings (next : seen)
            _ -> pure (True, reverse seen)
    unwrappings [] = pure (True, [])
    beforeRepeatedHead earlier (ty : rest) | sameHeads ty earlier == 0 = ty : beforeRepeatedHead (ty : earlier) rest
    beforeRepeatedHead _ _ = []
    stepLimit = 100
    -- How many of the types are applications of the constructor of this one.
    sameHeads ty types =
      case constructorApplication ty of
        Just (constructor, _) -> length [() | Just (constructor', _) <- map constructorApplication types, constructor == constructor']
        Nothing -> 0
    -- With @newtype N a = N (N (a, a))@, the type doubles at each step, and
    -- 100 steps have no end. Thus the search does not unwrap a large
    -- application of a newtype that it unwrapped before.
    tooLarge ty earlier
      | sameHeads ty earlier > 0 && largerThan 1000000 ty = isJust <$> representation ty
      | otherwise = pure False
    normalize = reduceTypeFamilies . applyGivenSubst givenRewriteList <=< reduceTypeFamilies <=< zonkType
    go edges visited nested rawLeft rawRight = do
      left <- normalize rawLeft
      right <- normalize rawRight
      if equalType left right || any (samePair (left, right)) edges || any (samePair (right, left)) edges
        then pure True
        else
          if any (samePair (left, right)) visited
            then pure False
            else do
              -- The parts of a type can fail at the limit, and the search
              -- then unwraps the type. With two such ways at each step, it
              -- reaches the limit 2^100 times. See 'depthLimitHitsUsed'.
              hitsUsed <- depthLimitHitsUsed
              large <- (||) <$> tooLarge left (map fst visited) <*> tooLarge right (map snd visited)
              if
                | hitsUsed -> pure False
                | large || length visited >= stepLimit -> False <$ countDepthLimitHit
                | otherwise -> shapes edges ((left, right) : visited) nested left right
    -- Undo a failed attempt, but keep the count of the hits of the limit.
    restore saved = do
      hits <- getsTables tcsDepthLimitHits
      putTcState saved {tcsTables = (tcsTables saved) {tcsDepthLimitHits = hits}}
    samePair (left, right) (left', right') = equalType left left' && equalType right right'
    -- The kind arguments of two applications of one constructor are
    -- nominal, as in GHC. Thus @coerce@ does not relate @'Just \@Bool x@
    -- and @'Just \@Type x@. An application without kind arguments gives no
    -- pairs.
    sameKinds kindArguments kindArguments' = and <$> mapM (uncurry nominal) (pairedKindArguments kindArguments kindArguments')
    -- Two polytypes, as the fields of @newtype Throw e = MkThrow (forall
    -- a. Eff e a)@ at two types, have the same representation when their
    -- bodies have it under one binder, as in GHC.
    shapes edges visited nested (TcForAllTy leftBinder leftBody) (TcForAllTy rightBinder rightBody)
      | tvKind leftBinder == tvKind rightBinder =
          go edges visited nested leftBody (applySubst (Map.singleton (tvUnique rightBinder) (TcTyVar leftBinder)) rightBody)
    -- A promoted data constructor has nominal kind arguments and
    -- representational value arguments, as in GHC. The givens @Coercible r
    -- r'@ and @Coercible rs rs'@ solve @Coercible (r ': rs) (r' ': rs')@.
    shapes edges visited _ left right
      | Just (constructor, kindArguments, arguments) <- promotedApplication left,
        Just (constructor', kindArguments', arguments') <- promotedApplication right,
        constructor == constructor',
        length arguments == length arguments' = do
          kindsEqual <- sameKinds kindArguments kindArguments'
          if kindsEqual
            then and <$> zipWithM (go edges visited True) arguments arguments'
            else pure False
    -- Both parameters of the arrow are representational, as in GHC. This
    -- is also true for a partial arrow: @Coercible a b@ solves
    -- @Coercible ((->) a) ((->) b)@.
    shapes edges visited _ left right
      | Just arguments <- arrowApplication left,
        Just arguments' <- arrowApplication right,
        length arguments == length arguments' =
          and <$> zipWithM (go edges visited True) arguments arguments'
    shapes edges visited nested leftType@(TcTyConApp left kindArguments args) rightType@(TcTyConApp right kindArguments' args')
      | left == right,
        not (isKindedTyCon leftType || isKindedTyCon rightType),
        length args == length args' = do
          -- A data family has nominal parameters, but two of its
          -- applications can still have the same representation through
          -- a newtype instance. Unwrap such an instance first.
          family <- isDataFamily left
          unwrapped <- if family then unwrapEither leftType rightType else pure Nothing
          case unwrapped of
            Just (leftInner, rightInner) -> go edges visited nested leftInner rightInner
            Nothing -> do
              saved <- getTcState
              kindsEqual <- sameKinds kindArguments kindArguments'
              decomposed <- if kindsEqual then decompose else pure False
              -- The arguments can differ although the two sides have the
              -- same representation: @Backwards (Backwards f) a@ unwraps
              -- to @Backwards f a@. Unwrap a newtype side, as GHC does.
              if decomposed
                then pure True
                else do
                  -- A failed decomposition must not keep its unifications.
                  restore saved
                  inner <- unwrapEither leftType rightType
                  case inner of
                    Just (leftInner, rightInner) -> go edges visited nested leftInner rightInner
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
                equalType leftArgument rightArgument ->
                  go edges visited True leftFunction rightFunction
            _ -> pure False
        decompose = decomposeArguments edges visited left args args'
    -- A partial application of a poly-kinded type constructor keeps its
    -- kind arguments, so it is an application spine, as @Strategy \@k m f n
    -- z@. Its arguments have the roles of the parameters, as in a saturated
    -- application. Thus a phantom parameter accepts any two arguments. A
    -- failed decomposition does not keep its unifications, and the general
    -- rules below try the pair.
    shapes edges visited nested left right
      | (TcKindedTyCon constructor kindArguments, arguments@(_ : _)) <- collectTypeApplications left,
        (TcKindedTyCon constructor' kindArguments', arguments') <- collectTypeApplications right,
        constructor == constructor',
        not (isPromoted constructor),
        length kindArguments == length kindArguments',
        length arguments == length arguments' = do
          saved <- getTcState
          kindsEqual <- and <$> zipWithM nominal kindArguments kindArguments'
          decomposed <- if kindsEqual then decomposeArguments edges visited constructor arguments arguments' else pure False
          if decomposed
            then pure True
            else do
              restore saved
              general edges visited nested left right
    shapes edges visited nested left right = general edges visited nested left right
    -- Decompose two applications of a data type by the roles of its
    -- parameters. The first pair that fails stops the decomposition.
    -- Otherwise the search also looks at the pairs after each failure, and
    -- with a newtype that grows it needs too much time.
    decomposeArguments edges visited constructor arguments arguments' =
      allM
        id
        [ do
            phantom <- isPhantomParameter solverRoleFacts constructor index
            representational <- Roles.isRepresentationParameter solverRoleFacts constructor index
            if
              | phantom -> phantomPair argument argument'
              | representational -> go edges visited True argument argument'
              | otherwise -> nominal argument argument'
        | (index, (argument, argument')) <- zip [0 ..] (zip arguments arguments')
        ]
    general edges visited nested left right = do
      leftRepresentation <- representationAgainst right left (map fst visited)
      rightRepresentation <- representationAgainst left right (map snd visited)
      case (leftRepresentation, rightRepresentation) of
        (Just inner, _) -> go edges visited nested inner right
        (_, Just inner) -> go edges visited nested left inner
        -- Two applications to the same argument have the same
        -- representation when their functions have it, as in GHC:
        -- @Coercible f g@ solves @Coercible (f x) (g x)@. The argument
        -- position is nominal, so the arguments must be equal already.
        _
          | Just (leftFunction, leftArgument) <- splitApplication left,
            Just (rightFunction, rightArgument) <- splitApplication right,
            equalType leftArgument rightArgument -> do
              functions <- go edges visited True leftFunction rightFunction
              -- The functions can differ when a quantified given names
              -- the two applications: @forall f g a. Coercible (e f a)
              -- (e g a)@ solves @Coercible (e f a) (e g a)@.
              if functions then pure True else viaNested edges visited nested left right
        _ -> viaNested edges visited nested left right
    -- Only a given can relate a type with a rigid head to a newtype that
    -- unwraps without end. The search must come to that given, and thus it
    -- does not unwrap the newtype. The check unwraps the whole list, so it is
    -- only for the first application of the newtype in the search. The
    -- visited list has the type itself as its first element.
    representationAgainst other ty visitedTypes
      | hasRigidHead other && sameHeads ty visitedTypes <= 1 = do
          inner <- representation ty
          hasEnd <- if isJust inner then fst <$> unwrappings [ty] else pure True
          pure (if hasEnd then inner else Nothing)
      | otherwise = representation ty
    -- The wanted that the caller solves is in its visited list, so the
    -- callback does not loop on it.
    --
    -- The relation is symmetric, as in GHC. Thus a quantified given also
    -- solves the pair in the opposite order: @forall x. Coercible (m x)
    -- (t m x)@ solves @Coercible (t m a) (m a)@.
    viaNested edges visited nested left right
      | hasRigidHead left || hasRigidHead right = do
          solved <- solveNested left right
          symmetric <- if solved then pure True else solveNested right left
          if symmetric then pure True else viaGiven edges visited nested left right
      | otherwise = viaGiven edges visited nested left right
    -- A @Coercible@ given with a type variable side rewrites that variable,
    -- as in GHC. With the given @Coercible a (M k v)@, the wanted
    -- @Coercible a (M t v)@ becomes @Coercible (M k v) (M t v)@, and a
    -- nominal parameter then gives @t ~ k@. A failed rewrite must not keep
    -- its unifications.
    viaGiven edges visited nested left right = tryRewrites rewrites
      where
        rewrites =
          [(other, right) | isRigid left, other <- endpoints left]
            <> [(left, other) | isRigid right, other <- endpoints right]
        endpoints ty = [other | (a, b) <- edges, other <- [b | equalType a ty] <> [a | equalType b ty]]
        tryRewrites [] = fallback nested left right
        tryRewrites ((left', right') : rest) = do
          saved <- getTcState
          solved <- go edges visited nested left' right'
          if solved
            then pure True
            else do
              restore saved
              tryRewrites rest
    promotedApplication ty =
      case collectTypeApplications ty of
        (TcTyConApp constructor kindArguments headArguments, arguments)
          | isPromoted constructor -> Just (constructor, kindArguments, headArguments <> arguments)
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
    -- A meta variable at a representational position waits, as in GHC.
    -- It can become a newtype later, so a unification here can bind a
    -- wrong type to it. This is also true for an application of a meta
    -- variable: @m0 (v0 a)@ can become @R m (v a)@, which unwraps to @Int
    -- -> m (v a)@. A unification of @m0 (v0 a)@ with @Int -> m (v a)@
    -- gives @m0 := (->) Int@, which is wrong. A wanted under a polytype
    -- argument, as the @coerce@ of @isoF coerce coerce@, can meet the pair
    -- before the result type of the application is known.
    fallback nested left right
      | isMetaHeaded left || isMetaHeaded right = pure False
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
    -- A partial application of a poly-kinded constructor is an application
    -- spine that keeps its kind arguments.
    constructorApplication ty =
      case ty of
        TcTyCon constructor arguments -> Just (constructor, arguments)
        _
          | (TcKindedTyCon constructor _, arguments) <- collectTypeApplications ty -> Just (constructor, arguments)
          | otherwise -> Nothing
    representation ty = maybe (pure Nothing) (uncurry (applicationRepresentation ty)) (constructorApplication ty)
    applicationRepresentation ty constructor arguments = do
      info <- lookupDataType constructor
      case info of
        Just dataType
          | dtiFlavor dataType == NewtypeTyCon,
            length arguments <= length (dtiTyVars dataType),
            [con] <- dtiConstructors dataType,
            [field] <- dciFields con,
            Just body <- etaReduce (drop (length arguments) (dtiTyVars dataType)) (dcfiType field) -> do
              let TcModuleIdentity package moduleName' = dciOrigin con
              visible <- isTermVisible (GlobalTerm package moduleName' (dciName con))
              if visible
                then do
                  kindSubstitution <- fieldKindSubstitution dataType ty arguments body
                  let substitution = Map.fromList (zip (map tvUnique (dtiTyVars dataType)) arguments) `Map.union` kindSubstitution
                  pure (Just (applySubst substitution body))
                else pure Nothing
        _ -> familyInstanceRepresentation constructor arguments
    -- The substitution of the arguments replaces each free parameter of the
    -- field, with its kind. A binder of a polytype field keeps the kind of
    -- the declaration. In @newtype A (f :: k -> Type) = A (forall (t ::
    -- k). f t)@, the binder @t@ of @A g@ must have the kind of the argument
    -- of @g@, as the binder of the other side has. Thus the kind variables
    -- of the declaration get the kinds of the arguments, as in the axiom.
    -- A kind argument of the field can also name such a variable: with
    -- @newtype N (f :: k) = N (P f)@, the field has the type @P \@k f@.
    -- Only the kind of a missing argument can name the variable: with
    -- @newtype Rec a (x :: k) = Rec (K1 R a x)@, the kind of @Rec Int@
    -- gives @k@.
    fieldKindSubstitution dataType ty arguments body
      | hasForAll body || any (`notElem` map tvUnique parameters) (Roles.typeVariables body) = do
          argumentKinds <- mapM tcTypeKind arguments
          kind <- tcTypeKind ty
          let (given, missing) = splitAt (length arguments) parameters
              declaredKind = foldr (TcFunTy . tvKind) (dtiResultKind dataType) missing
          pure (fromMaybe Map.empty (matchTypes (declaredKind : map tvKind given) (kind : argumentKinds)))
      | otherwise = pure Map.empty
      where
        parameters = dtiTyVars dataType
    hasForAll ty =
      case ty of
        TcForAllTy {} -> True
        _ -> anyTypePart (const False) hasForAll ty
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
          let TcModuleIdentity package moduleName' = dciOrigin con
          visible <- isTermVisible (GlobalTerm package moduleName' (dciName con))
          pure (if visible then Just inner else Nothing)
        _ -> pure Nothing

-- | Whether a type has more parts than this number. The function does not
-- count the parts after that.
largerThan :: Int -> TcType -> Bool
largerThan limit start = remaining limit start < 0
  where
    remaining count ty
      | count < 0 = count
      | otherwise = foldl' remaining (count - 1) (parts ty)
    parts ty =
      case ty of
        TcTyConApp _ kindArguments arguments -> kindArguments <> arguments
        TcFunTy argument result -> [argument, result]
        TcAppTy function argument -> [function, argument]
        TcForAllTy binder body -> [tvKind binder, body]
        TcQualTy _ body -> [body]
        TcTyVar {} -> []
        TcMetaTv {} -> []
        TcArrowTy -> []
        TcTyLit {} -> []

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
  | any (equalType goal) frontier = True
  | null next = False
  | otherwise = connected edges (seen <> next) next goal
  where
    next =
      nubBy equalType
        [ neighbour
        | node <- frontier,
          (left, right) <- edges,
          neighbour <- [right | equalType left node] <> [left | equalType right node],
          not (any (equalType neighbour) seen)
        ]

-- | The facts of the constraint solver for the role rules.
solverRoleFacts :: RoleFacts TcM
solverRoleFacts = RoleFacts {roleFactsDataType = lookupDataType, roleFactsIsCoercible = isCoercibleClass, roleFactsClass = lookupClass}

-- | Whether one parameter of a type constructor holds its representation role.
-- Newtype deriving lifts coercions through such parameters.
isRepresentationParameter :: TyCon -> Int -> TcM Bool
isRepresentationParameter = Roles.isRepresentationParameter solverRoleFacts
