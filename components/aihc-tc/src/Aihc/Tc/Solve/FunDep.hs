-- | Improvement from functional dependencies.
--
-- A dependency @U -> V@ of a class says that the parameters at the
-- positions @U@ determine the ones at @V@. When two class constraints agree
-- on the determining parameters, the solver may therefore equate their
-- determined parameters, which solves meta variables that no single
-- constraint could solve on its own. This is improvement: it produces
-- equalities, never evidence, and the dictionaries themselves are still
-- solved by an instance or a given afterwards.
--
-- Three constraints can improve a wanted: another wanted, a given, and the
-- head of an instance whose determining parameters the wanted matches.
--
-- A dependency need not be declared on the wanted's own class. A wanted
-- entails its superclasses, so a dependency of a superclass improves the
-- wanted through the superclass constraint it entails, which shares the
-- wanted's meta variables. @class MonadParsec e s m => MonadParsecDbg e s m@
-- declares no dependency of its own, yet a wanted @MonadParsecDbg t0 t1 m@
-- is improved by the @m -> e s@ dependency of @MonadParsec@ against a given
-- @MonadParsecDbg e s m@, whose superclass @MonadParsec e s m@ determines
-- @t0@ and @t1@.
module Aihc.Tc.Solve.FunDep
  ( improveFunDeps,
    improveFromGivens,
    improveFunDepsEarly,
    superClassClosure,
    superClassEqualities,
    improveSuperClassEqualities,
    improveEntailedEquality,
    dependencyEqualities,
  )
where

import Aihc.Tc.Constraint (Ct (..))
import Aihc.Tc.Env (ClassInfo (..), FunDep (..), InstanceInfo (..))
import Aihc.Tc.FunDep (atPositions, classDependencyArguments, dependencyDeterminers)
import Aihc.Tc.Kind (kindMentionsMeta)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad (TcM, freshMetaTvOfKind, getClassInstances, getKinds, getTcState, lookupClass, lookupReachesFunDep, putTcState, recordReachesFunDep, useFunDepFuel)
import Aihc.Tc.Solve.Congruence (applyGivenSubst, superClassFuel)
import Aihc.Tc.Solve.Equality (givenRewrites, rewriteByGivens)
import Aihc.Tc.Solve.Family (isTypeFamilyApplication, reducePredFamilies, reduceTypeFamilies)
import Aihc.Tc.Solve.KindMatch (matchInstanceKinds)
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyTypes)
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Control.Monad (filterM, foldM, forM, forM_, unless, void, when, zipWithM_)
import Data.Function (on)
import Data.List (nubBy)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Set qualified as Set

-- | Improve one wanted class predicate against the givens only. The result
-- says whether the improvement solved a meta variable.
--
-- GHC improves a wanted against the givens before it looks at the
-- instances. With the given @FuncToGen s u@ and @class FuncToGen s t | s
-- -> t@, the wanted @FuncToGen s t0@ gets @t0 := u@, and the given then
-- solves it. Without this step, the instance @b ~ b' => FuncToGen b b'@
-- matches the wanted and gives @t0 := s@.
improveFromGivens :: [Pred] -> Pred -> TcM Bool
improveFromGivens givens predicate = do
  before <- zonkPred predicate
  improvable <- predicateFunDeps before
  if null improvable
    then pure False
    else do
      expandedGivens <- givenEqualityCopies <$> superClassClosure givens
      forM_ improvable $ \(entailed, info) ->
        forM_ (ciFunDeps info) $ \dependency ->
          forM_ expandedGivens (improveFromPredicate givens info dependency entailed)
      after <- zonkPred predicate
      pure (before /= after)

-- | Improve the given dictionary constraints against each other, the givens
-- in scope, and the instances of their classes.
--
-- The result says whether improvement solved a meta variable, which means
-- the constraints are worth another attempt.
improveFunDeps :: [Pred] -> [Ct] -> TcM Bool
improveFunDeps = improveFunDepsWith False

-- | Improve constraints before the type of the enclosing expression is
-- known.
--
-- GHC improves a wanted only when it solves the constraints of a complete
-- binding. At that time, the context of the binding gave each meta variable
-- its type, and a given solves a wanted that it matches. A meta variable
-- of a determining parameter can thus still make the wanted equal to a
-- given. An instance must not improve such a wanted. For @class C x xs ys
-- | x ys -> xs@ with @instance C x (x ': xs) xs@ and the given @C x e
-- e'@, the wanted @C x t0 t1@ has a determiner @t1@ that can become @e'@.
-- The given then gives @t0 := e@, and the instance gives @t0 := x ': t1@.
improveFunDepsEarly :: [Pred] -> [Ct] -> TcM Bool
improveFunDepsEarly = improveFunDepsWith True

improveFunDepsWith :: Bool -> [Pred] -> [Ct] -> TcM Bool
improveFunDepsWith early givens constraints = do
  -- The loop below compares each predicate with all the others. A large
  -- binding group with no signatures has many equal predicates, such as
  -- @Stream s m Char@ for each use of a parser. Two equal predicates give
  -- the same improvement, thus one of them is sufficient.
  improvable <- nubBy ((==) `on` fst) . concat <$> mapM constraintFunDeps constraints
  if null improvable
    then pure False
    else do
      expandedGivens <- givenEqualityCopies <$> superClassClosure givens
      let siblings = map fst improvable
      before <- mapM (zonkPred . ctPred) constraints
      -- An improvement cannot change a constraint with no meta variable.
      -- Such a constraint stays in the sibling list, where it improves the
      -- other constraints. See 'improveThroughContext'. But a given can have
      -- a meta variable, and each constraint can improve that given.
      open <-
        if any predicateMentionsMeta expandedGivens
          then pure improvable
          else filterM (fmap predicateMentionsMeta . zonkPred . fst) improvable
      forM_ open (uncurry (improveConstraint early expandedGivens siblings 0))
      after <- mapM (zonkPred . ctPred) constraints
      pure (before /= after)

-- | The givens together with the superclasses they entail, transitively.
--
-- A superclass of a given holds wherever the given does, so its functional
-- dependencies improve a wanted just as the given's own do. Evidence lookup
-- projects a superclass out of a given on demand, but improvement compares
-- predicates rather than searching for evidence, so the superclasses have to
-- be present in the list it compares against.
--
-- The superclasses of a class can name the class again. An example is @class
-- C (F p) => C p@ with a type family @F@. Each step then gives a new and
-- larger predicate, without end. Thus one chain of superclasses has each
-- class at most 'superClassFuel' times.
superClassClosure :: [Pred] -> TcM [Pred]
superClassClosure givens = reverse <$> foldM (add []) [] givens
  where
    add chain seen predicate
      | predicate `elem` seen = pure seen
      | ClassPred tyCon _ <- predicate =
          if length (filter (== tyCon) chain) >= superClassFuel
            then pure seen
            else expand (tyCon : chain) seen predicate
      | otherwise = expand chain seen predicate
    expand chain seen predicate = do
      parents <- superClassesOf predicate
      foldM (add chain) (predicate : seen) parents

-- | The givens, together with a copy of each class given for each given
-- equality that names a type variable, with that variable replaced by the
-- other side.
--
-- The givens @(m ~~ m', MonadReader r m')@ hold the class given at @m'@,
-- and a wanted @MonadReader t0 m@ names @m@. The copy @MonadReader r m@
-- lets the dependency @m -> r@ improve @t0@ to @r@. The copies are for
-- improvement only and carry no evidence.
givenEqualityCopies :: [Pred] -> [Pred]
givenEqualityCopies givens =
  givens
    <> [ copy
       | (variable, replacement) <- rewrites,
         predicate@ClassPred {} <- givens,
         let copy = applySubstPred (Map.singleton (tvUnique variable) replacement) predicate,
         copy /= predicate,
         copy `notElem` givens
       ]
  where
    rewrites =
      concat
        [ [(variable, right) | TcTyVar variable <- [left]] <> [(variable, left) | TcTyVar variable <- [right]]
        | EqPred left right <- givens
        ]

-- | The equality constraints that the class constraints entail through
-- their superclasses, transitively.
--
-- A wanted class constraint holds only if its superclasses hold, so an
-- equality superclass of it must hold too. Such an equality can improve a
-- meta variable that the wanted shares with another constraint. The class
-- @(Key p ~ Wrap p) => Ml p@ is an example: a wanted @Ml t0@ entails @Key
-- t0 ~ Wrap t0@, and a wanted @Key t0 ~ Wrap P@ then gives @t0 := P@.
-- The equalities are for improvement only and carry no evidence.
superClassEqualities :: [Ct] -> TcM [Pred]
superClassEqualities constraints = do
  predicates <- mapM (zonkPred . ctPred) constraints
  closure <- superClassClosure [predicate | predicate@ClassPred {} <- predicates]
  pure [predicate | predicate@EqPred {} <- closure]

-- | A wanted class constraint entails the equality superclasses of its
-- class, so each of them must hold too. Unifying the two sides of one can
-- solve a meta variable that no instance and no functional dependency
-- determines, as GHC does with the superclasses of a wanted. The class
-- @is ~ '[i] => HasSingleIndex is i@ is an example: a wanted
-- @HasSingleIndex '[x] t0@ entails @'[x] ~ '[t0]@, which gives @t0 := x@.
-- The equalities are for improvement only and carry no evidence. A side
-- that does not unify leaves every meta variable as it was.
--
-- The givens rewrite such an equality, as they rewrite each wanted equality
-- in GHC. With the class @(B r ~ b) => C b r@ and the given @C (S a) r@, the
-- wanted @C (S t0) r@ entails @B r ~ S t0@. The given entails @B r ~ S a@.
-- Thus the equality becomes @S a ~ S t0@, which gives @t0 := a@.
improveSuperClassEqualities :: [Pred] -> [Ct] -> TcM Bool
improveSuperClassEqualities givens dictionaries = do
  entailed <- superClassEqualities dictionaries
  improved <- or <$> mapM improveEntailedEquality entailed
  if improved || null entailed || null givens
    then pure improved
    else do
      rewrites <- givenRewrites givens
      if null rewrites
        then pure False
        else or <$> mapM (improveRewritten rewrites) entailed
  where
    improveRewritten rewrites predicate =
      case predicate of
        EqPred left right -> do
          left' <- zonkType left
          right' <- zonkType right
          rewrittenLeft <- rewriteByGivens rewrites left'
          rewrittenRight <- rewriteByGivens rewrites right'
          if sameType left' rewrittenLeft && sameType right' rewrittenRight
            then pure False
            else improveEntailedEquality (EqPred rewrittenLeft rewrittenRight)
        _ -> pure False

-- | Unify the two sides of an equality that a wanted entails. The equality
-- carries no evidence. A side that does not unify leaves every meta
-- variable as it was.
improveEntailedEquality :: Pred -> TcM Bool
improveEntailedEquality predicate =
  case predicate of
    EqPred left right -> do
      left' <- zonkType left
      right' <- zonkType right
      if sameType left' right' || not (typeMentionsMeta left' || typeMentionsMeta right')
        then pure False
        else do
          saved <- getTcState
          result <- unifyTypes left' right'
          case result of
            Right () -> do
              left'' <- zonkType left'
              right'' <- zonkType right'
              pure (left'' /= left' || right'' /= right')
            Left _ -> do
              putTcState saved
              pure False
    _ -> pure False

-- | The equalities that the functional dependencies of the givens entail
-- for the class constraints.
--
-- A wanted and a given of the same class that agree on the determining
-- parameters must also agree on the determined parameters. Improvement
-- unifies these parameters, but unification cannot solve a meta variable
-- under a type family application. GHC then keeps the equality as a new
-- wanted, which can rewrite the other wanteds. The function @sugarSym =
-- sugarN . smartSym@ of @syntactic@ is an example. With the given
-- @SyntacticN f fi@, the wanted @SyntacticN f (SmartFun t0 sig)@ entails
-- @SmartFun t0 sig ~ fi@. This equality rewrites the stuck wanted @t0 ~
-- SmartSym (SmartFun t0 sig)@ to @t0 ~ SmartSym fi@, and the given @sup ~
-- SmartSym fi@ then gives @t0 := sup@.
--
-- Each constraint is compared with the givens in scope and with the givens
-- that it took from an inner scope. The equalities are for improvement
-- only and carry no evidence.
dependencyEqualities :: [Pred] -> [Ct] -> TcM [Pred]
dependencyEqualities givens constraints = concat <$> mapM constraintEqualities constraints
  where
    constraintEqualities constraint = do
      improvable <- constraintFunDeps constraint
      if null improvable
        then pure []
        else do
          branchGivens <- mapM (zonkPred . ctPred) (ctBranchGivens constraint)
          let scope = givens <> branchGivens
          expandedGivens <- givenEqualityCopies <$> superClassClosure scope
          concat <$> mapM (uncurry (predicateEqualities scope expandedGivens)) improvable
    predicateEqualities scope expandedGivens predicate info =
      case predicate of
        ClassPred _ arguments -> do
          arguments' <- classDependencyArguments info arguments
          fmap concat . forM (ciFunDeps info) $ \dependency -> do
            determinerPositions <- dependencyDeterminers info dependency
            let determiners = atPositions determinerPositions
            fmap concat . forM expandedGivens $ \other ->
              case other of
                ClassPred otherClass otherArguments
                  | tyConKey otherClass == tyConKey (ciTyCon info) -> do
                      otherArguments' <- classDependencyArguments info otherArguments
                      equal <-
                        if sameTypes (determiners arguments') (determiners otherArguments')
                          then pure True
                          else do
                            rewrites <- givenRewrites scope
                            let rewrite = map (applyGivenSubst rewrites) . determiners
                            pure (not (null rewrites) && sameTypes (rewrite arguments') (rewrite otherArguments'))
                      pure $
                        if equal
                          then
                            [ EqPred left right
                            | (left, right) <- zip (determined dependency arguments') (determined dependency otherArguments'),
                              not (sameType left right)
                            ]
                          else []
                _ -> pure []
        _ -> pure []

-- | The superclass constraints of a class given, instantiated at its
-- arguments. Every other predicate has none.
superClassesOf :: Pred -> TcM [Pred]
superClassesOf predicate =
  case predicate of
    ClassPred className arguments -> do
      classInfo <- lookupClass className
      case classInfo of
        Nothing -> pure []
        Just info -> do
          kinds <- getKinds
          -- The superclass types can mention the kind variables of the
          -- class, as @Forall (ComposeC \@k2 \@k1 p f)@ does. Match the
          -- kinds of the arguments to substitute them too.
          let visibleSubstitution =
                Map.fromList
                  [(tvUnique tyVar, argument) | (tyVar, argument) <- zip (ciTyVars info) arguments]
          substitution <- fromMaybe visibleSubstitution <$> matchInstanceKinds (ciTyVars info) visibleSubstitution
          pure (mapMaybe (constraintTypeToPred kinds . applySubst substitution) (ciSuperClassTypes info))
    _ -> pure []

-- | The class constraints a wanted entails whose class declares a
-- functional dependency: the wanted itself and its superclass closure,
-- instantiated at the wanted's arguments. Every other constraint entails
-- none.
--
-- The closure visits each distinct predicate once, so a cyclic or a wide
-- superclass hierarchy terminates after as many steps as it has classes.
constraintFunDeps :: Ct -> TcM [(Pred, ClassInfo)]
constraintFunDeps constraint =
  case ctPred constraint of
    -- A wanted of a branch can still have a type family application that
    -- reduces. The instance heads match the reduced parameter: with @type
    -- instance WC (G old s a) ctxt = G ctxt s a@, the wanted @TR (QNested
    -- s) (WC (G Agg t0 a) Val)@ selects @instance TR s (G ctxt s a)@.
    ClassPred {} -> predicateFunDeps =<< reducePredFamilies =<< zonkPred (ctPred constraint)
    _ -> pure []

-- | The class predicates that a class predicate entails, itself included,
-- whose class declares a functional dependency.
predicateFunDeps :: Pred -> TcM [(Pred, ClassInfo)]
predicateFunDeps predicate =
  case predicate of
    ClassPredApp tyCon kindArguments arguments -> do
      -- The walk of the superclasses can also fix the kind meta variables
      -- of the predicate. Thus only a predicate with no meta variable can
      -- use the table.
      reaches <-
        if any kindMentionsMeta kindArguments || any kindMentionsMeta arguments
          then pure True
          else reachesFunDep tyCon
      if reaches
        then do
          closure <- superClassClosure [predicate]
          catMaybes <$> mapM withFunDeps closure
        else pure []
    _ -> pure []
  where
    withFunDeps entailed =
      case entailed of
        ClassPred className _ -> do
          classInfo <- lookupClass className
          pure $ case classInfo of
            Just info | not (null (ciFunDeps info)) -> Just (entailed, info)
            _ -> Nothing
        _ -> pure Nothing

-- | Whether the class or one of its superclasses, at each depth, can have a
-- functional dependency. Most classes have none, and then no constraint of
-- the class needs its superclasses for improvement.
--
-- The substitution of the class arguments can make a class from a
-- superclass with a type variable as its head. Thus the answer for such a
-- class is yes. The table of the current declaration keeps the answers.
reachesFunDep :: TyCon -> TcM Bool
reachesFunDep tyCon = do
  cached <- lookupReachesFunDep tyCon
  case cached of
    Just reaches -> pure reaches
    Nothing -> do
      kinds <- getKinds
      reaches <- search kinds [] [tyCon]
      recordReachesFunDep tyCon reaches
      pure reaches
  where
    search _ _ [] = pure False
    search kinds visited (current : rest)
      | current `elem` visited = search kinds visited rest
      | otherwise = do
          classInfo <- lookupClass current
          case classInfo of
            Nothing -> search kinds visited rest
            Just info
              | not (null (ciFunDeps info)) -> pure True
              | Just parents <- mapM (superClassHeads kinds) (ciSuperClassTypes info) ->
                  search kinds (current : visited) (concat parents <> rest)
              | otherwise -> pure True
    -- The class of a superclass, if its form does not depend on the class
    -- arguments.
    superClassHeads kinds declared =
      case constraintTypeToPred kinds declared of
        Just (ClassPred parent _) -> Just [parent]
        Just EqPred {} -> Just []
        Just QuantifiedPred {} -> Just []
        Just IParamPred {} -> Just []
        _ -> Nothing

-- | Improve one entailed constraint from every source in turn. The
-- constraint shares its meta variables with the wanted that entails it, so
-- solving them improves the wanted. A constraint improves against itself
-- trivially, so the sibling list may hold it.
--
-- The depth counts the instance contexts that the improvement went
-- through. See 'improveThroughContext'.
--
-- An early improvement does not use the instances for a dependency while a
-- given can still become equal to the constraint in the determining
-- parameters. See 'improveFunDepsEarly'.
improveConstraint :: Bool -> [Pred] -> [Pred] -> Int -> Pred -> ClassInfo -> TcM ()
improveConstraint early givens siblings depth constraint info = do
  siblingPredicates <- mapM zonkPred siblings
  forM_ (ciFunDeps info) $ \dependency -> do
    forM_ (givens <> siblingPredicates) $ \other ->
      improveFromPredicate givens info dependency constraint other
    waits <- if early then waitsForGiven givens info dependency constraint else pure False
    unless waits (improveFromInstances givens siblings depth info dependency constraint)

-- | Whether a meta variable of a determining parameter can still make the
-- constraint equal to a given of the same class in those parameters.
waitsForGiven :: [Pred] -> ClassInfo -> FunDep -> Pred -> TcM Bool
waitsForGiven givens info dependency constraint = do
  predicate <- zonkPred constraint
  case predicate of
    ClassPred _ arguments -> do
      determinerPositions <- dependencyDeterminers info dependency
      determiners <- atPositions determinerPositions <$> classDependencyArguments info arguments
      fmap or . forM givens $ \given ->
        case given of
          ClassPred givenClass givenArguments
            | tyConKey givenClass == tyConKey (ciTyCon info) -> do
                givenDeterminers <- atPositions determinerPositions <$> classDependencyArguments info givenArguments
                pure (not (sameTypes determiners givenDeterminers) && length determiners == length givenDeterminers && and (zipWith canBecome determiners givenDeterminers))
          _ -> pure False
    _ -> pure False
  where
    -- Only a meta variable of the constraint can change.
    canBecome wanted given =
      case (wanted, given) of
        (TcMetaTv _, _) -> True
        (TcTyConApp tyCon _ wantedArguments, TcTyConApp givenTyCon _ givenArguments) ->
          tyCon == givenTyCon && length wantedArguments == length givenArguments && and (zipWith canBecome wantedArguments givenArguments)
        (TcFunTy wantedArgument wantedResult, TcFunTy givenArgument givenResult) ->
          canBecome wantedArgument givenArgument && canBecome wantedResult givenResult
        (TcAppTy wantedFunction wantedArgument, TcAppTy givenFunction givenArgument) ->
          canBecome wantedFunction givenFunction && canBecome wantedArgument givenArgument
        _ -> sameType wanted given

-- | Improve a wanted from another class constraint of the same class.
improveFromPredicate :: [Pred] -> ClassInfo -> FunDep -> Pred -> Pred -> TcM ()
improveFromPredicate givens info dependency constraint other =
  case other of
    ClassPred otherClass otherArguments
      | tyConKey otherClass == tyConKey (ciTyCon info) -> do
          predicate <- zonkPred constraint
          case predicate of
            ClassPred _ arguments -> do
              arguments' <- classDependencyArguments info arguments
              otherArguments' <- classDependencyArguments info otherArguments
              determinerPositions <- dependencyDeterminers info dependency
              let determiners = atPositions determinerPositions
              -- The determining parameters must be equal now. If only a
              -- later solution of their meta variables made them equal,
              -- the two constraints could still be about different types.
              -- An occurrence whose kind a given equality refined is still
              -- the same variable.
              --
              -- The given equalities can make them equal too. A GADT match
              -- on @HSCons _ rest@ against @HSet (e ': els)@ gives @(e ':
              -- els) ~ (e' ': elems)@, and @rest :: HSet elems@. A wanted
              -- @HRemove elems t0 i@ then has the determiners of a given
              -- @HRemove els elsx i@ after the rewrite of @elems@ to @els@.
              equal <-
                if sameTypes (determiners arguments') (determiners otherArguments')
                  then pure True
                  else do
                    rewrites <- givenRewrites givens
                    let rewrite = map (applyGivenSubst rewrites) . determiners
                    if not (null rewrites) && sameTypes (rewrite arguments') (rewrite otherArguments')
                      then pure True
                      else do
                        -- A type family application can reduce to the same
                        -- type on the two sides although its arguments
                        -- differ. With @type instance LabelOf (CC ref) =
                        -- CCLabel@, the determiners @LabelOf (CC t0)@ and
                        -- @LabelOf (CC ref)@ are both @CCLabel@.
                        --
                        -- Most pairs have two different constructors or
                        -- variables, and no reduction makes them equal.
                        own <- mapM zonkType (rewrite arguments')
                        others <- mapM zonkType (rewrite otherArguments')
                        if or (zipWith staysApart own others)
                          then pure False
                          else sameTypes <$> mapM reduceTypeFamilies own <*> mapM reduceTypeFamilies others
              when equal $
                improveEqualities givens (determined dependency arguments') (determined dependency otherArguments')
            _ -> pure ()
    _ -> pure ()

-- | Whether two types stay different when the solver reduces the type
-- families in them. The types must be zonked. The result 'False' also means
-- that the answer is not known.
staysApart :: TcType -> TcType -> Bool
staysApart left right =
  case (left, right) of
    (TcTyVar leftVariable, TcTyVar rightVariable) -> tvUnique leftVariable /= tvUnique rightVariable
    (TcMetaTv leftMeta, TcMetaTv rightMeta) -> leftMeta /= rightMeta
    (TcTyConApp leftTyCon _ leftArguments, TcTyConApp rightTyCon _ rightArguments)
      | tyConIsGenerative leftTyCon,
        tyConIsGenerative rightTyCon ->
          leftTyCon /= rightTyCon || (sameNumber leftArguments rightArguments && or (zipWith staysApart leftArguments rightArguments))
    _ -> (constructed left && variable right) || (variable left && constructed right) || (isMeta left && isRigid right) || (isRigid left && isMeta right)
  where
    sameNumber leftTypes rightTypes = length leftTypes == length rightTypes
    constructed ty =
      case ty of
        TcTyConApp tyCon _ _ -> tyConIsGenerative tyCon
        _ -> False
    variable ty = isMeta ty || isRigid ty
    isMeta ty =
      case ty of
        TcMetaTv {} -> True
        _ -> False
    isRigid ty =
      case ty of
        TcTyVar {} -> True
        _ -> False

sameTypes :: [TcType] -> [TcType] -> Bool
sameTypes left right = length left == length right && and (zipWith sameType left right)

-- | Improve a wanted from the head of every instance whose determining
-- parameters it matches.
--
-- The match is one-way: the instance variables stand for the types the
-- wanted names, and a meta variable of the wanted is rigid. Matching it
-- against a concrete instance parameter instead would commit the wanted to
-- an instance that a later solution could contradict.
--
-- An instance accepted under the liberal coverage condition can take a
-- dependent parameter from its context rather than from its head, which
-- leaves a variable of the instance in the parameter the match determined.
-- The head of such an instance says nothing about the wanted, so the
-- improvement goes through the context of the instance instead. See
-- 'improveThroughContext'.
improveFromInstances :: [Pred] -> [Pred] -> Int -> ClassInfo -> FunDep -> Pred -> TcM ()
improveFromInstances givens siblings depth info dependency constraint = do
  instances <- getClassInstances (ciTyCon info)
  predicate <- zonkPred constraint
  case predicate of
    ClassPred _ arguments -> do
      arguments' <- classDependencyArguments info arguments
      determinerPositions <- dependencyDeterminers info dependency
      -- A given equality can name a family application of a determining
      -- parameter. The instance head then matches the other side of the
      -- given, as in GHC. In @instance (RIndex r (s ': rs) ~ 'S i, ...) =>
      -- RecElem Rec r r' (s ': rs) (s ': rs') ('S i)@ of @vinyl@, the
      -- wanted @RecElem Rec r r' (s ': rs) t0 (RIndex r (s ': rs))@ selects
      -- the instance through @'S i@. Its context then gives @t0 := s ':
      -- rs'@, thus the context sees the rewritten parameters too.
      --
      -- A given equality can also name a rigid variable of a determining
      -- parameter. The instance head then matches the other side too, as
      -- in GHC. With the given @Ctx val ~ ctx@, the wanted @Use ctx t0@
      -- selects @instance Use (Ctx val) val@, and the improvement gives
      -- @t0 := val@. The match only reads the rewritten determiners, so the
      -- rewrite of a rigid variable binds no meta variable to a new name.
      --
      -- A rewrite can also make a family application of a determining
      -- parameter reducible. A GADT match gives @m ~ 'MA@ and @Method t ~
      -- Method 'Req@, and the wanted @HasId (TMessage \@t m) t0@ selects
      -- @instance HasId (ReqMsg m) (Id m)@ only after @TMessage \@'Req
      -- 'MA@ reduces to @ReqMsg 'MA@. Thus a changed determiner is reduced
      -- again.
      --
      -- One rewrite can make another rewrite apply. The rewrites repeat
      -- until the determiner stays the same. In the method @rgetC :: (r ~
      -- r') => ...@ of the @vinyl@ instance above, the given @r ~ r'@
      -- rewrites @RIndex r (s ': rs)@ to @RIndex r' (s ': rs)@. Only the
      -- next round rewrites that type to @'S i@.
      rewrites <- givenRewrites givens
      familyRewrites <- filterM (isTypeFamilyApplication . fst) rewrites
      let determiners = atPositions determinerPositions
          rewriteDeterminer determiner
            | sameType (applyGivenSubst rewrites determiner) determiner = pure determiner
            | otherwise = rewriteByGivens rewrites determiner
      rewrittenDeterminers <- mapM rewriteDeterminer (determiners arguments')
      candidates <- fmap catMaybes . forM instances $ \instanceInfo -> do
        instanceHead <- classDependencyArguments info (iiHead instanceInfo)
        pure $ do
          substitution <- matchTypes (determiners instanceHead) rewrittenDeterminers
          pure (instanceInfo, substitution, map (applySubst substitution) (determined dependency instanceHead))
      forM_ candidates $ \(instanceInfo, substitution, instanceDetermined) -> do
        let open = filter (\tyVar -> any (typeMentionsTyVar tyVar) instanceDetermined) (iiTyVars instanceInfo)
        recursive <- recursesOnDeterminers info dependency instanceInfo
        if null open
          then improveEqualities givens instanceDetermined (determined dependency arguments')
          else do
            -- The head still gives the shape of a dependent parameter,
            -- as in GHC: @instance Idiomatic f g => Idiomatic ((a -> b) ->
            -- f) ((a -> b) -> g)@ says that the second parameter is a
            -- function type, and the match gives @a@ and @b@. Each
            -- variable that the match left open becomes a fresh meta
            -- variable. The instance side is on the left, so that a
            -- unification binds such a fresh variable to the type of the
            -- wanted, and not a meta variable of the wanted to it.
            --
            -- An instance whose context has a constraint of the same class
            -- with the same determining parameters, as @instance C a b =>
            -- C a [b]@, does not make them smaller. Its improvement only
            -- makes the wanted larger at each step: @C U t0@ gives @t0 :=
            -- [t1]@, and the solver then makes the wanted @C U t1@ from
            -- the context. GHC stops this chain with its reduction depth
            -- limit. Here, such an instance gives no improvement, and the
            -- wanted stays unsolved with a diagnostic.
            --
            -- The static condition does not find a chain through two
            -- classes, as @instance D a b => C a [b]@ with @instance C a b
            -- => D a b@. The fuel of the declaration stops such a chain.
            fuel <- if recursive then pure False else useFunDepFuel
            when fuel $ do
              -- The kind of an open variable can mention a variable that
              -- the match binds, so the kinds use the match substitution.
              instantiation <- freshenInstanceVariables substitution open
              let fresh = Map.restrictKeys instantiation (Set.fromList (map tvUnique open))
              improveEqualities givens (map (applySubst fresh) instanceDetermined) (determined dependency arguments')
            case candidates of
              [_] -> do
                -- The context sees the parameters through the same family
                -- rewrites as the head match.
                improved <- mapM zonkType arguments
                improveThroughContext givens siblings depth info instanceInfo (map (applyGivenSubst familyRewrites) improved)
              _ -> pure ()
    _ -> pure ()

-- | Whether the context of an instance has a constraint of the same class
-- with the same determining parameters as the head of the instance.
recursesOnDeterminers :: ClassInfo -> FunDep -> InstanceInfo -> TcM Bool
recursesOnDeterminers info dependency instanceInfo = do
  positions <- dependencyDeterminers info dependency
  headArguments <- classDependencyArguments info (iiHead instanceInfo)
  let headDeterminers = atPositions positions headArguments
      sameClass predicate =
        case predicate of
          ClassPred className arguments
            | tyConKey className == tyConKey (ciTyCon info) -> Just arguments
          _ -> Nothing
  contextDeterminers <- forM (mapMaybe sameClass (iiContext instanceInfo)) (fmap (atPositions positions) . classDependencyArguments info)
  pure (any (sameTypes headDeterminers) contextDeterminers)

-- | Improve a wanted from the context of the one instance that its
-- determining parameters select, when the head of that instance does not
-- determine the dependent parameters.
--
-- The standard lifting instance of a monad transformer is an example:
-- @instance MonadParsec e s m => MonadParsec e s (ReaderT r m)@. Its head
-- matches every wanted on @ReaderT r m@, and the solver selects it for
-- each one. The wanted @MonadParsec t0 t1 (ReaderT r (ParsecT Void Text
-- Identity))@ then needs @MonadParsec t0 t1 (ParsecT Void Text Identity)@,
-- and the instance for @ParsecT@ improves @t0@ and @t1@. The solver
-- solves an instance context as one unit and does not keep its constraints
-- as wanteds, so the improvement has to go through the context here.
--
-- The whole head has to match the wanted, because only then does the
-- solver select the instance. No other instance may match the determining
-- parameters, because an overlapping instance could be selected instead.
--
-- A variable of the instance that the head does not bind stands for a type
-- that only the context determines. Each such variable becomes a fresh meta
-- variable for the improvement, as it would for the wanteds of the context,
-- so that one constraint of the context can improve another. The instance
-- @(AllNullary a l, AllNullary b r, And l r all) => AllNullary (a :+: b)
-- all@ of @aeson@ is an example: @l@ and @r@ come from the first two
-- constraints, and @all@ from the third. The constraints improve each
-- other until a pass changes none of them.
--
-- A pass improves only the constraints of the context that still have a
-- meta variable. Improvement solves meta variables, so it cannot change a
-- constraint without one. Such a constraint stays in the sibling list,
-- where it can still improve the other constraints. Without this filter,
-- each pass goes through the contexts below it again. A pass that changed
-- a constraint causes one more pass, so the work doubles at each level.
-- The 'Generic' representation of a sum type with many constructors is a
-- deep tree of these instances, and the improvement then does not finish.
--
-- An instance context can be as large as the head or larger under
-- @UndecidableInstances@, so a depth limit stops a chain of contexts that
-- does not end.
--
-- A constraint of the context can repeat the wanted: it has the class of
-- the wanted and the same determining parameters for each dependency. The
-- self-recursive @instance TypeInferenceLoop ... => TypeInferenceLoop
-- ...@ of @optics-core@ is an example. Such a constraint selects the same
-- instance again, thus its improvement gives nothing new. It also makes
-- one more improvement for each dependency at each level. With two
-- dependencies, the work doubles at each level until the depth limit, and
-- the type check does not end. Thus such a constraint is not improved.
-- It stays in the sibling list.
improveThroughContext :: [Pred] -> [Pred] -> Int -> ClassInfo -> InstanceInfo -> [TcType] -> TcM ()
improveThroughContext givens siblings depth info instanceInfo arguments
  | depth >= contextDepthLimit = pure ()
  | otherwise =
      case matchTypes (iiHead instanceInfo) arguments of
        Nothing -> pure ()
        Just substitution -> do
          let bound tyVar = Map.member (tvUnique tyVar) substitution
              unbound = filter (not . bound) (iiTyVars instanceInfo)
          instantiation <- freshenInstanceVariables substitution unbound
          -- The context can apply a type family to the parameters, as
          -- @instance Idx' (n - 1) xs r => Idx' n (xs '::> x) r@ of
          -- @parameterized-utils@ does. An instance head matches only a
          -- reduced type, so reduce @1 - 1@ to @0@ before the improvement.
          context <- mapM (reducePredFamilies . applySubstPred instantiation) (iiContext instanceInfo)
          let improveContext :: Int -> TcM ()
              improveContext passes = do
                before <- mapM zonkPred context
                fresh <- filterM (fmap not . repeatsWanted) (filter predicateMentionsMeta before)
                improvable <- concat <$> mapM predicateFunDeps fresh
                forM_ improvable (uncurry (improveConstraint False givens (siblings <> context) (depth + 1)))
                after <- mapM zonkPred context
                when (before /= after && passes > 1) (improveContext (passes - 1))
          improveContext contextPassLimit
  where
    repeatsWanted predicate =
      case predicate of
        ClassPred className contextArguments
          | tyConKey className == tyConKey (ciTyCon info) -> do
              wanted <- classDependencyArguments info =<< mapM zonkType arguments
              repeated <- classDependencyArguments info contextArguments
              and
                <$> forM
                  (ciFunDeps info)
                  ( \dependency -> do
                      positions <- dependencyDeterminers info dependency
                      pure (sameTypes (atPositions positions wanted) (atPositions positions repeated))
                  )
        _ -> pure False

-- | Give each instance variable a fresh meta variable, and add it to the
-- substitution.
--
-- The kind of a variable can mention another variable of the instance.
-- In @instance MonadSample t m => MonadSample t (R m)@ with PolyKinds,
-- @t@ has the kind variable @k@ of the instance. The meta variable of @t@
-- must then have the meta variable of @k@ as its kind, and not the rigid
-- @k@ of the instance. Thus a variable that is in the kind of another
-- variable gets its meta variable first, and each kind uses the
-- substitution that has the meta variables so far.
freshenInstanceVariables :: Map.Map Unique TcType -> [TyVarId] -> TcM (Map.Map Unique TcType)
freshenInstanceVariables substitution tyVars = foldM freshen substitution ordered
  where
    inKind tyVar = any (\other -> not (sameTyVar other tyVar) && kindMentionsUnique (tvUnique tyVar) (tvKind other)) tyVars
    ordered = filter inKind tyVars <> filter (not . inKind) tyVars
    freshen current tyVar = do
      meta <- freshMetaTvOfKind (applySubst current (tvKind tyVar))
      pure (Map.insert (tvUnique tyVar) meta current)

-- | The most passes over an instance context that one improvement makes.
contextPassLimit :: Int
contextPassLimit = 8

-- | The maximum number of instance contexts that one improvement goes
-- through.
contextDepthLimit :: Int
contextDepthLimit = 32

determined :: FunDep -> [TcType] -> [TcType]
determined dependency = atPositions (fdDetermined dependency)

-- | Equate the determined parameters. Improvement carries no evidence, so
-- the equality is solved by unification alone. Types that do not unify are
-- left to the constraint itself to report as unsolved.
--
-- The unifier cannot see through a type family application that no
-- equation reduces, but a given equality can name it. The instance
-- @ListLike [a] a@ improves the wanted @ListLike [Item full] (t0 Char)@
-- with @Item full ~ t0 Char@, and only the given @Item full ~ v Char@
-- gives @t0 := v@. Thus each family application that a given names is
-- replaced by the other side of that given before the unification. A
-- rigid variable is not replaced, because its solution must keep the
-- name that other givens use.
improveEqualities :: [Pred] -> [TcType] -> [TcType] -> TcM ()
improveEqualities givens left right
  | length left /= length right = pure ()
  | and (zipWith (==) left right) = pure ()
  | otherwise = do
      rewrites <- givenRewrites givens
      familyRewrites <- filterM (isTypeFamilyApplication . fst) rewrites
      left' <- mapM zonkType left
      right' <- mapM zonkType right
      let rewrite = applyGivenSubst familyRewrites
      zipWithM_ improveOne (map rewrite left') (map rewrite right')
  where
    improveOne leftType rightType
      | leftType == rightType = pure ()
      | otherwise = void (unifyTypes leftType rightType)
