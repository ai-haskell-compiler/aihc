{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | Call-pattern specialisation of local recursive functions, after GHC's
-- SpecConstr.
--
-- A loop can take a boxed parameter that it does not always evaluate, so
-- the worker/wrapper split, which needs a strict parameter, leaves the box.
-- When every call of the loop gives a constructor in that position, the
-- box is not necessary:
--
-- > go = λx n. case n of 1# -> c x []; _ -> c x (go (case x of W64# s -> W64# (f s)) (n -# 1#))
-- > go (W64# s0) 64#
--
-- This pass copies such a loop with the fields of the constructor in place
-- of the parameter, and rewrites each call whose argument is the
-- constructor:
--
-- > $sgo = λs n. let x = W64# s in case n of ...; _ -> c x ($sgo (f s) (n -# 1#))
-- > $sgo s0 64#
--
-- The copy builds the constructor again for the uses of the parameter, and
-- the simplifier removes each case on it. No call evaluates anything
-- earlier than before: an argument counts as the constructor only when it
-- is the constructor application, a case on a parameter of the copy that
-- is known to be that constructor, or a case or a strict let around such
-- an argument whose scrutinee is a safe primitive call. A field of an
-- unlifted type must also be a safe primitive call or trivial, because the
-- call computes it. A case that evaluates a lifted variable stays in the
-- argument, because the variable can be a thunk that never ends.
--
-- A position is specialised only when every recursive call gives the
-- constructor there, so that the copy calls only itself, and when a call
-- from outside the loop gives the constructor in every specialised
-- position. A loop that is the only member of its recursive group gets at
-- most one copy, for the positions that pass both tests. The original
-- stays when a use of it remains.
--
-- A local function that does not call itself gets a copy too, when each
-- of its calls gives the constructor in a position. The worker/wrapper
-- split leaves the box when the function uses the parameter only in a
-- lazy position, such as a lambda. The continuations of a parser in
-- continuation-passing style are such functions: each one takes the value
-- of one read and gives it to the next continuation. The copy replaces the
-- function, so the pass makes it only when no other use of the function
-- remains.
--
-- The rewrite of an outer loop can show the constructor in a call of an
-- inner loop, after the simplifier reduces the cases on the parameter
-- that the copy builds again. So the pass runs in rounds, with a
-- simplifying walk after each round that changes the program. The walk
-- and the next round visit only the top-level values that got a copy of a
-- loop. In the other values, the round found no loop to copy, and their
-- bodies did not change.
module Aihc.Fc.CallPattern
  ( CallPatternReport (..),
    callPatternProgram,

    -- * Parts that "Aihc.Fc.RecursivePattern" also uses
    Position (..),
    constructorValue,
    letConstructor,
    rebuildPositions,
    underLambdas,
  )
where

import Aihc.Fc.Demand (hasStrictLiftedField, productConstructor)
import Aihc.Fc.Name
import Aihc.Fc.Simplify (isTrivial, safePrimitiveCall, simplifyProgramValues)
import Aihc.Fc.Size (isLiftedBinder, isLiftedExpr, isLiftedType)
import Aihc.Fc.Subst (freshenExprFrom, substExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyDeclaration, tidyProgramImports, tidyRewritten)
import Aihc.Fc.TypeOf (TypeEnv (..), evaluateTypeEnv, extendBinder, repOf, substType, typeEnvFromProgram)
import Aihc.Fc.Views (collectSpine, exprMentionsAny, isConstructorName, maxLocalUnique)
import Aihc.Fc.WorkerWrapper (Parameter (..), instantiate, splitLambdas, takeApart, takeArrows, workerType)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Aihc.Util.Parallel (parallelMap)
import Control.Monad.Trans.State.Strict (State, evalState, runState, state)
import Data.Either (lefts, rights)
import Data.IntSet qualified as IntSet
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set
import Data.Text (Text)

-- | What the pass did.
data CallPatternReport = CallPatternReport
  { -- | Loops that got a copy.
    reportCallPatternLoops :: !Int,
    -- | Calls that now name a copy.
    reportCallPatternCalls :: !Int,
    -- | Rounds that changed the program.
    reportCallPatternRounds :: !Int
  }
  deriving (Eq, Show)

-- | The most rounds the pass runs.
callPatternRounds :: Int
callPatternRounds = 3

-- | Specialise the local loops of a program on the constructors that their
-- calls give, in rounds, with a simplifying walk in the given phase after
-- each round that changes the program. The walk visits only the values
-- that the round changed, and so does the next round. The walk copies a
-- local function at a reducing site within the given site limit: a copy
-- of a loop can give a constructor to a local function that the loop
-- calls, where the original gave it an unknown parameter.
callPatternProgram :: PackageId -> Int -> Int -> Program -> (Program, CallPatternReport)
callPatternProgram primPackage phase siteLimit = go (const True) 0 (CallPatternReport 0 0 0)
  where
    go selected rounds report program
      | rounds >= callPatternRounds = (program, report)
      | otherwise =
          let (specialised, loops, calls, changed) = specialiseRound selected primPackage program
           in if loops == 0
                then (program, report)
                else
                  let isChanged name = Set.member name changed
                      (simplified, _) = simplifyProgramValues isChanged primPackage phase siteLimit specialised
                   in go
                        isChanged
                        (rounds + 1)
                        report
                          { reportCallPatternLoops = reportCallPatternLoops report + loops,
                            reportCallPatternCalls = reportCallPatternCalls report + calls,
                            reportCallPatternRounds = rounds + 1
                          }
                        simplified

type FreshM = State Int

-- | One walk over each body that the test selects: the number of loops that
-- got a copy, the number of calls that name a copy, and the values that
-- have such a loop.
specialiseRound :: (Name -> Bool) -> PackageId -> Program -> (Program, Int, Int, Set.Set Name)
specialiseRound selected primPackage program =
  let types = typeEnvFromProgram primPackage program
      -- Each declaration gets its own supply from the same start. The
      -- tidy at the end gives the same names as one supply for all.
      supply = maxLocalUnique program + 1
      step decl =
        case decl of
          DeclVal declaration | selected (valName declaration) ->
            let (body, counts) = evalState (walk types Map.empty (valBody declaration)) supply
             in (tidyRewritten decl (DeclVal declaration {valBody = body}), counts)
          _ -> (tidyDeclaration decl, (0, 0))
      -- The threads share the environment, so it is evaluated first.
      results = evaluateTypeEnv types `seq` parallelMap step (programDecls program)
      loops = sum (map (fst . snd) results)
      calls = sum (map (snd . snd) results)
      changed = Set.fromList [valName declaration | (DeclVal declaration, (count, _)) <- results, count > 0]
   in if loops == 0
        then (program, 0, 0, changed)
        else (tidyProgramImports program {programDecls = map fst results}, loops, calls, changed)

-- | Specialise the loops of an expression, inner loops first. The map
-- holds the lazy lets in scope whose right-hand side is a constructor of
-- trivial arguments. See 'letConstructorValue'.
walk :: TypeEnv -> Map Name Expr -> Expr -> FreshM (Expr, (Int, Int))
walk env lets expr =
  case expr of
    ExVar {} -> pure (expr, none)
    ExLit {} -> pure (expr, none)
    ExCoercion {} -> pure (expr, none)
    ExApp function argument -> do
      (function', a) <- walk env lets function
      (argument', b) <- walk env lets argument
      pure (ExApp function' argument', add a b)
    ExTyApp function ty -> first (`ExTyApp` ty) <$> walk env lets function
    ExLam binder body -> first (ExLam binder) <$> walk (extendBinder env binder) lets body
    ExTyLam binder body -> first (ExTyLam binder) <$> walk (extendBinder env binder) lets body
    ExAbsurd scrutinee resultType -> first (`ExAbsurd` resultType) <$> walk env lets scrutinee
    ExCast body coercion -> first (`ExCast` coercion) <$> walk env lets body
    ExPack package witness body -> first (ExPack package witness) <$> walk env lets body
    ExForeignCall call tys arguments -> do
      results <- traverse (walk env lets) arguments
      pure (ExForeignCall call tys (map fst results), List.foldl' add none (foldr ((:) . snd) [] results))
    ExCase scrutinee binder alternatives -> do
      (scrutinee', a) <- walk env lets scrutinee
      let inner = foldl' extendBinder env binder
      results <-
        traverse
          (\alternative -> first (\rhs -> alternative {altRhs = rhs}) <$> walk (List.foldl' extendBinder inner (altTypeBinders alternative <> altBinders alternative)) lets (altRhs alternative))
          alternatives
      pure (ExCase scrutinee' binder (fmap fst results), List.foldl' add a (foldr ((:) . snd) [] results))
    ExLet (Bind binder rhs) body -> do
      (rhs', a) <- walk env lets rhs
      let bodyLets = maybe lets (\value -> Map.insert (binderName binder) value lets) (letConstructorValue (Bind binder rhs'))
      (body', b) <- walk (extendBinder env binder) bodyLets body
      specialised <- specialiseLoop (Just body) (extendBinder env binder) lets (Bind binder rhs') body'
      pure $ case specialised of
        Just (expr', calls) -> (expr', add (add a b) (1, calls))
        Nothing -> (ExLet (Bind binder rhs') body', add a b)
    ExUnpack typeBinder binder package body -> do
      (package', a) <- walk env lets package
      (body', b) <- walk (extendBinder (extendBinder env typeBinder) binder) lets body
      pure (ExUnpack typeBinder binder package' body', add a b)
    ExRec binds body -> do
      let env' = List.foldl' extendBinder env (map bindBinder binds)
      results <- traverse (\bind -> first (\rhs -> bind {bindRhs = rhs}) <$> walk env' lets (bindRhs bind)) binds
      (body', b) <- walk env' lets body
      let binds' = map fst results
          counts = List.foldl' add b (foldr ((:) . snd) [] results)
      case binds' of
        [bind] -> do
          specialised <- specialiseLoop Nothing env' lets bind body'
          pure $ case specialised of
            Just (expr', calls) -> (expr', add counts (1, calls))
            Nothing -> (ExRec binds' body', counts)
        _ -> pure (ExRec binds' body', counts)
  where
    none = (0, 0)
    add (a, b) (c, d) = (a + c, b + d)
    first f (x, counts) = (f x, counts)

-- | A position the copy takes apart: the parameter, the constructor, its
-- type arguments, the field types and representations, and the binders
-- that the copy takes for the fields.
data Position = Position
  { positionBinder :: !Binder,
    positionConstructor :: !Name,
    positionArguments :: ![Type],
    positionFields :: ![(Type, Type)],
    positionFieldBinders :: ![Binder]
  }

-- | What the specialisation of one loop knows: the loop, its copy, the
-- arity, and the positions by index.
data Loop = Loop
  { loopName :: !Name,
    loopCopy :: !Name,
    loopTypeBinders :: ![Binder],
    loopArity :: !Int,
    loopResult :: !Type,
    loopPositions :: !(Map Int Position)
  }

-- | The copy of a loop, the rewritten body under the group, and the number
-- of rewritten calls. 'Nothing' when no position passes the tests.
--
-- A function that does not call itself has 'Just' its body before the walk
-- of this round. It gets a copy only for the positions where every call in
-- that body gives the constructor. A call that gives the constructor only
-- after the rewrite of this round is a reducing site, and the simplifying
-- walk copies the function there.
specialiseLoop :: Maybe Expr -> TypeEnv -> Map Name Expr -> Bind -> Expr -> FreshM (Maybe (Expr, Int))
specialiseLoop original env lets (Bind binder rhs) body =
  case shape of
    Nothing -> pure Nothing
    Just (tyBinders, valueBinders, inner, arrows, result, candidates) -> do
      copyName <- freshLocal (derivedLocalText "$s" (nameText name))
      positions <- traverse (\(index, (param, con, arguments, fields)) -> (index,) <$> position param con arguments fields) candidates
      let loopWith selected =
            Loop
              { loopName = name,
                loopCopy = copyName,
                loopTypeBinders = tyBinders,
                loopArity = length valueBinders,
                loopResult = result,
                loopPositions = selected
              }
          known selected = Map.fromList [(binderName (positionBinder p), (positionConstructor p, map (ExVar . binderName) (positionFieldBinders p))) | p <- Map.elems selected]
          -- Keep the positions that every recursive call gives as the
          -- constructor, while the parameters of the copy are known.
          settle selected =
            let calls = recursiveCalls lets (loopWith selected) inner
                kept = Map.filterWithKey (\index _ -> all (givesConstructor env (known selected) selected index) calls) selected
             in if Map.size kept == Map.size selected then selected else settle kept
          -- Keep the positions that some recursive call gives as the
          -- constructor. A call that gives an unknown value calls the
          -- original, and the original calls the copy again at its next
          -- call that gives the constructor.
          settleSome selected =
            let calls = recursiveCalls lets (loopWith selected) inner
                kept = Map.filterWithKey (\index _ -> any (givesConstructor env (known selected) selected index) calls) selected
             in if Map.size kept == Map.size selected then selected else settleSome kept
          everyCall = settle (Map.fromList positions)
          someCall = settleSome (Map.fromList positions)
          -- A recursive call must give the constructor in each chosen
          -- position, or the copy never calls itself.
          selfCalling selected =
            any (\call -> all (\index -> givesConstructor env (known selected) selected index call) (Map.keys selected)) (recursiveCalls lets (loopWith selected) inner)
          -- A function that does not call itself gets a copy only for the
          -- positions where every call gives the constructor. The copy
          -- then replaces it.
          nonRecursive before =
            let calls = recursiveCalls lets (loopWith (Map.fromList positions)) before
             in Map.filterWithKey (\index _ -> not (null calls) && all (givesConstructor env Map.empty (Map.fromList positions) index) calls) (Map.fromList positions)
          chosen
            | Just before <- original = nonRecursive before
            | not (Map.null everyCall) = everyCall
            | not (Map.null someCall), selfCalling someCall = someCall
            | otherwise = Map.empty
          loop = loopWith chosen
          outside = recursiveCalls lets loop body
          outerKnown = Map.mapMaybe knownConstructor lets
      if Map.null chosen || not (any (\call -> all (\index -> givesConstructor env Map.empty chosen index call) (Map.keys chosen)) outside)
        then pure Nothing
        else do
          let env' = List.foldl' extendBinder env tyBinders
              parameters =
                [ case Map.lookup index chosen of
                    Just p -> (Unbox (positionBinder p) (positionConstructor p) (positionArguments p) (positionFields p), positionFieldBinders p)
                    Nothing -> (Keep param, [])
                | (index, param) <- zip [0 ..] valueBinders
                ]
          case workerType env' tyBinders parameters arrows result of
            Nothing -> pure Nothing
            Just copyType -> do
              (copyInner, copyCalls) <- rewriteCalls env (known chosen <> outerKnown) loop inner
              (originalInner, originalCalls) <- rewriteCalls env outerKnown loop inner
              (body', bodyCalls) <- rewriteCalls env outerKnown loop body
              let copyBody = underLambdas (rebuildPositions env' (Map.elems chosen)) copyInner
                  copyRhs = foldr ExTyLam (foldr ExLam copyBody (concatMap parameterBinders parameters)) tyBinders
                  originalRhs = foldr ExTyLam (foldr ExLam originalInner valueBinders) tyBinders
                  copyBind = Bind (Binder copyName copyType) copyRhs
                  -- The original stays when the body or the copy still
                  -- calls it. Its own recursive calls do not count.
                  used = any (mentions name) [body', copyRhs]
                  group = if used then [Bind binder originalRhs, copyBind] else [copyBind]
              pure $
                if
                  | Nothing <- original -> Just (ExRec group body', copyCalls + originalCalls + bodyCalls)
                  -- A use of a function that does not call itself that is
                  -- not a call keeps the original. A copy beside it only
                  -- makes the program larger.
                  | used -> Nothing
                  | otherwise -> Just (ExLet copyBind body', copyCalls + originalCalls + bodyCalls)
  where
    name = binderName binder
    shape = do
      let (tyBinders, valueBinders, inner) = splitLambdas rhs
      case valueBinders of
        [] -> Nothing
        _ -> Just ()
      let env' = List.foldl' extendBinder env tyBinders
      declared <- instantiate env' (binderType binder) tyBinders
      (arrows, result) <- takeArrows env' declared (length valueBinders)
      -- Each field needs a known representation, because the copy takes
      -- it as a parameter.
      let candidates =
            [ (index, (param, con, arguments, zip fields reps))
            | (index, param) <- zip [0 :: Int ..] valueBinders,
              isLiftedBinder env' param,
              Just (con, arguments, fields) <- [productConstructor env' (binderType param)],
              not (null fields),
              Just reps <- [traverse (repOf env') fields]
            ]
      case candidates of
        [] -> Nothing
        _ -> Just (tyBinders, valueBinders, inner, arrows, result, candidates)
    position param con arguments fields = do
      fieldBinders <- traverse (\(ty, _) -> (`Binder` ty) <$> freshLocal (nameText (binderName param))) fields
      pure (Position param con arguments fields fieldBinders)
    parameterBinders (parameter, fields) =
      case parameter of
        Keep param -> [param]
        Unbox {} -> fields
        Absent _ -> []
    mentions var = exprMentionsAny (Set.singleton var)

-- | Build the values of the chosen positions again at the start of the body
-- of a copy.
--
-- The copy builds each value with the constructor, for the uses that need it
-- whole. A strict field holds an evaluated value, and each field of the copy
-- comes from a constructor application or from a parameter of the copy.
-- Thus a lifted strict field is evaluated already. The copy evaluates each
-- such field once, at its start, which only tests the value. The value that
-- it builds again is then a constructor of evaluated fields with no
-- evaluation in it. A use of the value in a lazy position, such as the state
-- that a loop gives back, then allocates the value and no thunk.
rebuildPositions :: TypeEnv -> [Position] -> Expr -> Expr
rebuildPositions env chosen body =
  foldr evaluate (foldr (ExLet . rebuild) (foldr apart body chosen) chosen) (concatMap strictFields chosen)
  where
    rebuild p = Bind (positionBinder p) (List.foldl' ExApp (List.foldl' ExTyApp (ExVar (positionConstructor p)) (positionArguments p)) [ExVar (binderName field) | field <- positionFieldBinders p])
    strictFields p =
      [ binderName field
      | (index, field) <- zip [0 :: Int ..] (positionFieldBinders p),
        index `IntSet.member` MonoidMap.get (positionConstructor p) (teConStrictFields env),
        isLiftedType env (binderType field)
      ]
    evaluate field inner = ExCase (ExVar field) Nothing (Alt AltDefault [] [] inner NE.:| [])
    -- The copy takes a value with a lifted strict field apart with its own
    -- fields, so that the uses that need only the fields do not use the
    -- value that it builds again.
    apart p inner
      | hasStrictLiftedField env (positionConstructor p) (map fst (positionFields p)) =
          takeApart (binderName (positionBinder p)) (positionConstructor p) (map binderName (positionFieldBinders p)) inner
      | otherwise = inner

-- | Change the body below the leading lambdas of an expression, where a cast
-- can hide a lambda.
--
-- A loop in @IO@ is @λx. (λs. ...) ▷ co@, and a call gives both arguments.
-- A let between the two lambdas makes the first one end the arity of the
-- loop: each call then allocates a partial application. No eta expansion
-- runs after this pass, so the copy must not get such a let. The move
-- agrees with "Aihc.Fc.Arity": a constructor application and the test of an
-- evaluated variable are cheap, and cheap work can move below each lambda.
underLambdas :: (Expr -> Expr) -> Expr -> Expr
underLambdas change expr =
  case expr of
    ExLam binder body -> ExLam binder (underLambdas change body)
    ExCast body coercion | startsWithLambda body -> ExCast (underLambdas change body) coercion
    ExPack package witness body | startsWithLambda body -> ExPack package witness (underLambdas change body)
    _ -> change expr
  where
    startsWithLambda current =
      case current of
        ExLam {} -> True
        ExCast body _ -> startsWithLambda body
        ExPack _ _ body -> startsWithLambda body
        _ -> False

-- | The calls of a loop in an expression that give it all its value
-- arguments: the type arguments and the value arguments of each. An
-- argument that is a variable of a lazy let around the call, whose
-- right-hand side is a constructor of trivial arguments, is given as that
-- constructor application. See 'letConstructorValue'.
recursiveCalls :: Map Name Expr -> Loop -> Expr -> [([Type], [Expr])]
recursiveCalls outer loop = go outer
  where
    go lets expr =
      case collectSpine expr of
        (ExVar var, args)
          | var == loopName loop,
            length (rights args) >= loopArity loop ->
              (lefts args, map (resolve lets) (rights args)) : concatMap (either (const []) (go lets)) args
        (headExpr, args) -> inside lets headExpr <> concatMap (either (const []) (go lets)) args
    resolve lets argument =
      case argument of
        ExVar var | Just value <- Map.lookup var lets -> value
        _ -> argument
    inside lets expr =
      case expr of
        ExLam binder body | binderName binder /= loopName loop -> go (rebind (binderName binder) lets) body
        ExTyLam _ body -> go lets body
        ExLet bind body
          | binderName (bindBinder bind) /= loopName loop ->
              let name = binderName (bindBinder bind)
                  lets' = rebind name lets
                  bodyLets = maybe lets' (\value -> Map.insert name value lets') (letConstructorValue bind)
               in go lets (bindRhs bind) <> go bodyLets body
        ExUnpack _ binder package body
          | binderName binder /= loopName loop ->
              go lets package <> go (rebind (binderName binder) lets) body
        ExRec binds body
          | all ((/= loopName loop) . binderName . bindBinder) binds ->
              let lets' = List.foldl' (flip rebind) lets (map (binderName . bindBinder) binds)
               in concatMap (go lets' . bindRhs) binds <> go lets' body
        ExCase scrutinee binder (NE.toList -> alternatives) ->
          go lets scrutinee
            <> concatMap (\alternative -> go (List.foldl' (flip rebind) lets (map binderName (foldr (:) [] binder <> altBinders alternative))) (altRhs alternative)) alternatives
        ExAbsurd scrutinee _ -> go lets scrutinee
        ExCast body _ -> go lets body
        ExPack _ _ body -> go lets body
        ExForeignCall _ _ arguments -> concatMap (go lets) arguments
        _ -> []

-- | The right-hand side of a lazy let when it is a constructor application
-- of trivial arguments. A call that gives the variable gives the
-- constructor: the arguments are in scope at the call, and the call of a
-- copy evaluates nothing to take them.
letConstructorValue :: Bind -> Maybe Expr
letConstructorValue (Bind _ rhs) =
  case collectSpine rhs of
    (ExVar con, args)
      | isConstructorName con,
        not (null (rights args)),
        all isTrivial (rights args) ->
          Just rhs
    _ -> Nothing

-- | 'letConstructorValue' as a known constructor and its fields.
letConstructor :: Bind -> Maybe (Name, [Expr])
letConstructor bind = letConstructorValue bind >>= knownConstructor

-- | A constructor application as the constructor and its fields.
knownConstructor :: Expr -> Maybe (Name, [Expr])
knownConstructor value = do
  (ExVar con, args) <- Just (collectSpine value)
  pure (con, rights args)

-- | Forget a known value when a binder binds its name again. The tidied
-- program gives distinct names to binders that nest, so a known value does
-- not mention a name that a binder inside its scope binds again.
rebind :: Name -> Map Name a -> Map Name a
rebind = Map.delete

-- | Whether the argument of a call in a chosen position is the constructor
-- of that position, as 'constructorValue' decides.
givesConstructor :: TypeEnv -> Map Name (Name, [Expr]) -> Map Int Position -> Int -> ([Type], [Expr]) -> Bool
givesConstructor env known chosen index (_, arguments) =
  case (Map.lookup index chosen, drop index arguments) of
    (Just p, argument : _) -> isJust (constructorValue env known p argument)
    _ -> False

-- | The argument as the constructor of a position: the wrappers that the
-- call moves into, each given the type of the call, and the fields. 'Nothing' when the argument is not known to
-- be the constructor, or when the call would have to evaluate something
-- that the argument left for later.
constructorValue :: TypeEnv -> Map Name (Name, [Expr]) -> Position -> Expr -> Maybe ([Type -> Expr -> Expr], [Expr])
constructorValue env known p = go
  where
    con = positionConstructor p
    fieldTypes = map fst (positionFields p)
    go expr =
      case expr of
        ExVar var
          | Just (knownCon, fields) <- Map.lookup var known,
            knownCon == con ->
              Just ([], fields)
        ExCase scrutinee binder (NE.toList -> [Alt AltDefault [] [] rhs])
          | speculable scrutinee,
            not (canBeThunk scrutinee binder) -> do
              (wrappers, fields) <- go rhs
              pure ((\resultType inner -> caseFromList scrutinee binder resultType [Alt AltDefault [] [] inner]) : wrappers, fields)
        ExCase (ExVar var) binder (NE.toList -> [Alt (AltData altCon) [] binders rhs])
          | Just (knownCon, fields) <- Map.lookup var known,
            knownCon == altCon,
            length binders == length fields ->
              go (substExpr (foldMap (\named -> Map.singleton (binderName named) (ExVar var)) binder <> Map.fromList (zip (map binderName binders) fields)) rhs)
        ExLet (Bind binder value) rhs
          | not (isLiftedBinder env binder),
            speculable value -> do
              (wrappers, fields) <- go rhs
              pure ((\_ inner -> ExLet (Bind binder value) inner) : wrappers, fields)
        _ -> case collectSpine expr of
          (ExVar headName, args)
            | headName == con,
              length (rights args) == length fieldTypes,
              and [isLiftedType env ty || speculable field | (ty, field) <- zip fieldTypes (rights args)] ->
                Just ([], rights args)
          _ -> Nothing
    speculable value = isTrivial value || isJust (safePrimitiveCall env value)
    -- A strict field gives such a case: @case x of _ -> Box x@. The argument
    -- is lazy, so the call must not evaluate @x@. A variable whose type is
    -- not known counts as a thunk.
    canBeThunk scrutinee binder =
      case scrutinee of
        ExLit {} -> False
        _ | isJust (safePrimitiveCall env scrutinee) -> False
        _ -> maybe (isLiftedExpr env scrutinee /= Just False) (isLiftedBinder env) binder

-- | Rewrite each call of a loop whose arguments give the constructor in
-- every position of the copy into a call of the copy. The parameters of
-- the copy are known in the copy.
rewriteCalls :: TypeEnv -> Map Name (Name, [Expr]) -> Loop -> Expr -> FreshM (Expr, Int)
rewriteCalls env known loop expr0 = do
  supply <- state (\s -> (s, s))
  let ((result, count), supply') = runState (go known expr0) supply
  state (const ((), supply'))
  pure (result, count)
  where
    go current expr =
      case collectSpine expr of
        (ExVar var, args)
          | var == loopName loop,
            length (rights args) >= loopArity loop -> do
              args' <- traverse (traverse (fmap fst . go current)) args
              let (tyArgs, valueArgs) = (lefts args', rights args')
                  (used, surplus) = splitAt (loopArity loop) valueArgs
              freshArgs <- traverse freshen used
              case traverse (\(index, argument) -> fmap (index,) (positionArgument current index argument)) (zip [0 ..] freshArgs) of
                Just pieces -> do
                  let wrappers = concat [w | (_, (w, _)) <- pieces]
                      values = concat [fields | (_, (_, fields)) <- pieces]
                      resultType = substitute tyArgs (loopResult loop)
                      call = List.foldl' ExApp (List.foldl' ExTyApp (ExVar (loopCopy loop)) tyArgs) (values <> surplus)
                      wrapped = foldr (\wrapper inner -> wrapper resultType inner) call wrappers
                  pure (wrapped, 1)
                Nothing -> pure (List.foldl' (\f a -> either (ExTyApp f) (ExApp f) a) (ExVar var) args', 0)
        _ -> descend current expr
    -- The argument of one position: the fields when the copy takes the
    -- position apart, and the argument itself otherwise.
    positionArgument current index argument =
      case Map.lookup index (loopPositions loop) of
        Just p -> constructorValue env current p argument
        Nothing -> Just ([], [argument])
    freshen argument = state (`freshenExprFrom` argument)
    substitute tyArgs ty = List.foldl' (\t (binder, arg) -> substType (binderName binder) arg t) ty (zip (loopTypeBinders loop) tyArgs)
    descend current expr =
      case expr of
        ExApp function argument -> do
          (function', a) <- go current function
          (argument', b) <- go current argument
          pure (ExApp function' argument', a + b)
        ExTyApp function ty -> firstOf (`ExTyApp` ty) <$> go current function
        ExLam binder body
          | binderName binder == loopName loop -> pure (expr, 0)
          | otherwise -> firstOf (ExLam binder) <$> go (Map.delete (binderName binder) current) body
        ExTyLam binder body -> firstOf (ExTyLam binder) <$> go current body
        ExAbsurd scrutinee resultType -> firstOf (`ExAbsurd` resultType) <$> go current scrutinee
        ExCast body coercion -> firstOf (`ExCast` coercion) <$> go current body
        ExPack package witness body -> firstOf (ExPack package witness) <$> go current body
        ExForeignCall call tys arguments -> do
          results <- traverse (go current) arguments
          pure (ExForeignCall call tys (map fst results), sum (foldr ((:) . snd) [] results))
        ExLet (Bind binder value) body
          | binderName binder == loopName loop -> do
              (value', a) <- go current value
              pure (ExLet (Bind binder value') body, a)
          | otherwise -> do
              (value', a) <- go current value
              let current' = Map.delete (binderName binder) current
                  bodyKnown = maybe current' (\known' -> Map.insert (binderName binder) known' current') (letConstructor (Bind binder value'))
              (body', b) <- go bodyKnown body
              pure (ExLet (Bind binder value') body', a + b)
        ExUnpack typeBinder binder package body
          | binderName binder == loopName loop -> do
              (package', a) <- go current package
              pure (ExUnpack typeBinder binder package' body, a)
          | otherwise -> do
              (package', a) <- go current package
              (body', b) <- go (Map.delete (binderName binder) current) body
              pure (ExUnpack typeBinder binder package' body', a + b)
        ExRec binds body
          | any ((== loopName loop) . binderName . bindBinder) binds -> pure (expr, 0)
          | otherwise -> do
              let current' = List.foldl' (flip Map.delete) current (map (binderName . bindBinder) binds)
              results <- traverse (\bind -> firstOf (\rhs -> bind {bindRhs = rhs}) <$> go current' (bindRhs bind)) binds
              (body', b) <- go current' body
              pure (ExRec (map fst results) body', b + sum (foldr ((:) . snd) [] results))
        ExCase scrutinee binder alternatives -> do
          (scrutinee', a) <- go current scrutinee
          results <-
            traverse
              ( \alternative ->
                  let current' = List.foldl' (flip Map.delete) current (map binderName (foldr (:) [] binder <> altBinders alternative))
                   in firstOf (\rhs -> alternative {altRhs = rhs}) <$> go current' (altRhs alternative)
              )
              alternatives
          pure (ExCase scrutinee' binder (fmap fst results), a + sum (foldr ((:) . snd) [] results))
        _ -> pure (expr, 0)
    firstOf f (x, n) = (f x, n)

freshLocal :: Text -> FreshM Name
freshLocal text = state (\supply -> (Name text SortValue (OriginLocal (Unique supply)), supply + 1))
