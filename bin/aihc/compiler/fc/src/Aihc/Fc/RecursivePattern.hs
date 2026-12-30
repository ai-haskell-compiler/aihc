{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | Call-pattern specialisation that starts from the recursive calls.
--
-- A recursive function can give a constructor to itself, and take it apart
-- in the next step:
--
-- > lookup = λx m. case m of Node a b -> let! I# n = x; lookup (I# (quotInt# n 4#)) a; ...
-- > ins = λt. case t of One a -> ins (Node Nil a Nil); Node l a r -> ...
--
-- "Aihc.Fc.CallPattern" does not copy these functions. It copies only local
-- loops with a parameter that has one constructor, and the first call must
-- give the constructor. Here, a caller of @lookup@ can have an unknown @x@,
-- and @t@ has more than one constructor.
--
-- This pass makes a copy for the first pattern that a call in the recursive
-- group gives. The copy takes the fields in place of the parameter, and each
-- call that gives the constructors of the pattern names the copy:
--
-- > lookup = λx m. case m of Node a b -> let! I# n = x; $slookup (quotInt# n 4#) a; ...
-- > $slookup = λn m. case m of Node a b -> $slookup (quotInt# n 4#) a; ...
--
-- These rules limit the code that the pass makes:
--
-- - Only a call in the recursive group can ask for a copy. A call from
--   outside runs one time for each loop, so its constructor costs little.
--   Such a call uses a copy that exists.
-- - A function gets one copy.
-- - A position counts only when the body takes the parameter apart with a
--   case on a constructor. Most cases in a thunk or in a closure do not
--   count. See 'takesApart'.
-- - The function is not larger than 'recursivePatternSizeLimit'.
--
-- No call evaluates anything earlier than before. See 'constructorValue'.
module Aihc.Fc.RecursivePattern
  ( RecursivePatternReport (..),
    recursivePatternProgram,
    recursivePatternSizeLimit,
  )
where

import Aihc.Fc.CallPattern (Position (..), constructorValue, letConstructor, rebuildPositions, underLambdas)
import Aihc.Fc.Demand (productConstructor, sumConstructors)
import Aihc.Fc.Name
import Aihc.Fc.Simplify (collectSpine, maxLocalUnique)
import Aihc.Fc.Size (exprSizeAtMost, isLiftedBinder)
import Aihc.Fc.Subst (freshenExprFrom, substExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyProgram)
import Aihc.Fc.TypeOf (TypeEnv, extendBinder, repOf, substType, typeEnvFromProgram)
import Aihc.Fc.WorkerWrapper (Parameter (..), instantiate, splitLambdas, takeArrows, workerType)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Control.Monad (guard)
import Control.Monad.Trans.State.Strict (State, gets, modify', runState, state)
import Data.Either (lefts, rights)
import Data.Graph (SCC (..), flattenSCC, stronglyConnComp)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set

-- | What the pass did.
data RecursivePatternReport = RecursivePatternReport
  { -- | Functions that got a copy.
    reportRecursivePatternCopies :: !Int,
    -- | Calls that now name a copy.
    reportRecursivePatternCalls :: !Int
  }
  deriving (Eq, Show)

-- | The size of the largest function that the pass copies.
recursivePatternSizeLimit :: Int
recursivePatternSizeLimit = 500

-- | The most constructors of a type whose values the pass takes apart.
constructorLimit :: Int
constructorLimit = 64

-- | The variables that are a constructor application, with its fields.
type Known = Map Name (Name, [Expr])

-- | The constructor of each position that a copy takes apart.
type Pattern = Map Int Name

-- | A function that can get a copy.
data Function = Function
  { functionName :: !Name,
    -- | Whether the walk is in the recursive group of the function. Only
    -- such a call can ask for a copy.
    functionInside :: !Bool,
    -- | The types and the known variables where the function is bound.
    functionEnv :: !TypeEnv,
    functionKnown :: !Known,
    functionTypeBinders :: ![Binder],
    functionParameters :: ![Binder],
    functionBody :: !Expr,
    functionArrows :: ![(Type, Type)],
    functionResult :: !Type,
    -- | The possible constructors of each parameter that the body takes
    -- apart. The fields have no binders yet.
    functionPositions :: !(Map Int [Position])
  }

type Functions = Map Name Function

data Supply = Supply
  { supplyUnique :: !Int,
    supplyCopies :: !(Map Name Copy),
    -- | The copies whose body the pass did not make yet.
    supplyPending :: !(Set Name),
    supplyCalls :: !Int
  }

-- | The copy of a function: the pattern, and the name and the type of the
-- copy.
data Copy = Copy
  { copyPattern :: !Pattern,
    copyBinder :: !Binder
  }

type PatternM = State Supply

-- | Copy each recursive function of a program that gives itself a
-- constructor.
recursivePatternProgram :: PackageId -> Home -> Program -> (Program, RecursivePatternReport)
recursivePatternProgram primPackage home program =
  ( tidyProgram
      program
        { programDecls = declarations <> [DeclVal (ValDecl Private (binderName binder) (binderType binder) body InlineDefault) | Bind binder body <- copies],
          programLocations = inheritLocations originals (programLocations program)
        },
    RecursivePatternReport (Map.size (supplyCopies final)) (supplyCalls final)
  )
  where
    env = typeEnvFromProgram primPackage program
    originals = Map.fromList [(binderName (copyBinder copy), name) | (name, copy) <- Map.toList (supplyCopies final)]
    ((declarations, copies), final) = runState run (Supply (maxLocalUnique program + 1) Map.empty Set.empty 0)
    run = do
      -- Two declarations can have the same local names. The pass finds a
      -- local function by its name, so each name must be different.
      fresh <- mapM freshDeclaration (programDecls program)
      let groups = stronglyConnComp [(value, valName value, Set.toList (exprFreeNames (valBody value))) | DeclVal value <- fresh]
      (_, results) <- mapAccum group Map.empty groups
      let bodies = Map.fromList (concatMap fst results)
          rewritten decl =
            case decl of
              DeclVal value | Just body <- Map.lookup (valName value) bodies -> DeclVal value {valBody = body}
              _ -> decl
      pure (map rewritten fresh, concatMap snd results)
    freshDeclaration decl =
      case decl of
        DeclVal value -> (\body -> DeclVal value {valBody = body}) <$> freshen (valBody value)
        _ -> pure decl
    -- A group comes after the groups that it calls, so a call from outside
    -- finds the copy.
    group outer component = do
      let values = flattenSCC component
          own =
            case component of
              CyclicSCC _ ->
                Map.fromList
                  [ (valName value, function)
                  | value <- values,
                    copyable (valInline value),
                    Just function <- [recursiveFunction env Map.empty (Bind (Binder (valName value) (valType value)) (valBody value))]
                  ]
              AcyclicSCC _ -> Map.empty
          functions = own <> outer
      bodies <- mapM (\value -> (,) (valName value) <$> walk home env Map.empty functions (valBody value)) values
      made <- pendingCopies home functions own
      pure (fmap outside own <> outer, (bodies, made))
    -- The copy of an INLINE value would be a call that the source did not
    -- want, and a NOINLINE value stays as it is.
    copyable pragma =
      case pragma of
        InlineDefault -> True
        InlineWhenUseful _ -> True
        _ -> False
    mapAccum step current items =
      case items of
        [] -> pure (current, [])
        item : rest -> do
          (next, result) <- step current item
          (end, others) <- mapAccum step next rest
          pure (end, result : others)

outside :: Function -> Function
outside function = function {functionInside = False}

freshen :: Expr -> PatternM Expr
freshen expr = state (\supply -> let (fresh, next) = freshenExprFrom (supplyUnique supply) expr in (fresh, supply {supplyUnique = next}))

freshUnique :: PatternM Int
freshUnique = state (\supply -> (supplyUnique supply, supply {supplyUnique = supplyUnique supply + 1}))

-- | A binding as a function that can get a copy. 'Nothing' when it takes no
-- parameter apart, or when it is too large.
recursiveFunction :: TypeEnv -> Known -> Bind -> Maybe Function
recursiveFunction env known (Bind binder rhs) = do
  let (typeBinders, parameters, body) = splitLambdas rhs
      env' = List.foldl' extendBinder env typeBinders
  guard (not (null parameters) && exprSizeAtMost env recursivePatternSizeLimit rhs)
  let uses = variableUses env' body
      wanted = [(index, parameter) | (index, parameter) <- zip [0 ..] parameters, takesApart uses (binderName parameter) 1, isLiftedBinder env' parameter]
  guard (not (null wanted))
  declared <- instantiate env' (binderType binder) typeBinders
  (arrows, result) <- takeArrows env' declared (length parameters)
  let positions = Map.filter (not . null) (Map.fromList [(index, constructorsOf env' uses parameter) | (index, parameter) <- wanted])
  guard (not (Map.null positions))
  pure
    Function
      { functionName = binderName binder,
        functionInside = True,
        functionEnv = env,
        functionKnown = known,
        functionTypeBinders = typeBinders,
        functionParameters = parameters,
        functionBody = body,
        functionArrows = arrows,
        functionResult = result,
        functionPositions = positions
      }
  where
    constructorsOf env' uses parameter =
      [ Position parameter con arguments (zip fields reps) []
      | (con, arguments, fields) <- shapes env' (binderType parameter),
        not (null fields),
        takesApart uses (binderName parameter) (length fields),
        -- Each field needs a known representation, because the copy takes
        -- it as a parameter.
        Just reps <- [traverse (repOf env') fields]
      ]
    shapes env' ty =
      case productConstructor env' ty of
        Just shape -> [shape]
        Nothing -> [(con, arguments, fields) | Just (arguments, cons) <- [sumConstructors env' constructorLimit ty], (con, fields) <- cons]

-- | How a function uses its variables.
data Uses = Uses
  { -- | A case on a constructor takes the variable apart when the function
    -- runs.
    usesDirect :: !(Set Name),
    -- | Such a case is in a thunk or in a closure that the function makes.
    usesLater :: !(Set Name),
    -- | The function uses the variable as a whole value.
    usesWhole :: !(Set Name)
  }

instance Semigroup Uses where
  Uses a b c <> Uses a' b' c' = Uses (a <> a') (b <> b') (c <> c')

instance Monoid Uses where
  mempty = Uses Set.empty Set.empty Set.empty

-- | Whether a copy can take a variable apart into this number of fields.
--
-- A thunk or a closure captures the parameter as one pointer. In a copy, it
-- captures each field that it uses, and also the value that the copy builds
-- again when it uses the parameter as a whole. The larger object can cost
-- more than the constructor that the call no longer builds. In the generated
-- parser of a @happy@ grammar, the copies of such functions allocated 1.6%
-- more. Thus, a case in a thunk or in a closure counts only for a constructor
-- with one field, and only when no use needs the whole value.
takesApart :: Uses -> Name -> Int -> Bool
takesApart uses name fieldCount =
  Set.member name (usesDirect uses)
    || (fieldCount == 1 && Set.member name (usesLater uses) && Set.notMember name (usesWhole uses))

variableUses :: TypeEnv -> Expr -> Uses
variableUses env expr =
  case expr of
    ExVar name -> mempty {usesWhole = Set.singleton name}
    ExCase scrutinee binder alternatives ->
      ( case scrutinee of
          ExVar name
            | null binder, any (isConstructorAlternative . altCon) alternatives -> mempty {usesDirect = Set.singleton name}
            | any (isConstructorAlternative . altCon) alternatives -> mempty {usesDirect = Set.singleton name, usesWhole = Set.singleton name}
          _ -> variableUses env scrutinee
      )
        <> foldMap (variableUses env . altRhs) alternatives
    ExLet (Bind binder rhs) body
      | isLiftedBinder env binder -> captured rhs <> variableUses env body
      | otherwise -> variableUses env rhs <> variableUses env body
    ExRec binds body -> foldMap (captured . bindRhs) binds <> variableUses env body
    ExAbsurd scrutinee _ -> variableUses env scrutinee
    -- The body of a function in @IO@ is a lambda below a cast.
    ExCast body _ -> variableUses env (let (_, _, inner) = splitLambdas body in inner)
    ExPack _ _ body -> variableUses env body
    ExUnpack _ _ package body -> variableUses env package <> variableUses env body
    ExApp function argument -> variableUses env function <> captured argument
    ExTyApp function _ -> variableUses env function
    ExLam _ body -> captured body
    ExTyLam _ body -> variableUses env body
    ExForeignCall _ _ arguments -> foldMap (variableUses env) arguments
    ExLit {} -> mempty
    ExCoercion {} -> mempty
  where
    captured inner = let uses = variableUses env inner in uses {usesDirect = Set.empty, usesLater = usesDirect uses <> usesLater uses}
    isConstructorAlternative con =
      case con of
        AltData _ -> True
        _ -> False

-- | The copies of the given functions that calls asked for, and the copies
-- that the bodies of these copies ask for.
pendingCopies :: Home -> Functions -> Functions -> PatternM [Bind]
pendingCopies home functions own = do
  pending <- gets (Map.toList . Map.intersectionWith (,) own . (\supply -> Map.restrictKeys (supplyCopies supply) (supplyPending supply)))
  if null pending
    then pure []
    else do
      modify' (\supply -> supply {supplyPending = supplyPending supply `Set.difference` Map.keysSet own})
      made <- mapM (\(_, (function, copy)) -> copyFunction home functions function copy) pending
      (made <>) <$> pendingCopies home functions own

-- | The copy of a function for a pattern.
copyFunction :: Home -> Functions -> Function -> Copy -> PatternM Bind
copyFunction home functions function copy = do
  -- The copy and the original stand beside each other, so each binder of
  -- the copy gets a new name.
  whole <- freshen (foldr ExTyLam (foldr ExLam (functionBody function) (functionParameters function)) (functionTypeBinders function))
  let (typeBinders, parameters, body) = splitLambdas whole
      renamed = zip (map binderName (functionTypeBinders function)) (map (TyVar . binderName) typeBinders)
      retype ty = List.foldl' (\current (name, new) -> substType name new current) ty renamed
  shapes <- mapM (shape retype) (zip [0 ..] parameters)
  let chosen = [position | Right position <- shapes]
      outerEnv = List.foldl' extendBinder (functionEnv function) typeBinders
      binders = concatMap (either pure positionFieldBinders) shapes
      innerEnv = List.foldl' extendBinder outerEnv (parameters <> binders)
      known = Map.fromList [(binderName (positionBinder position), (positionConstructor position, map (ExVar . binderName) (positionFieldBinders position))) | position <- chosen]
  body' <- walk home innerEnv (known <> functionKnown function) functions body
  pure (Bind (copyBinder copy) (foldr ExTyLam (foldr ExLam (underLambdas (rebuildPositions outerEnv chosen) body') binders) typeBinders))
  where
    shape retype (index, parameter) =
      case positionAt function (copyPattern copy) index of
        Nothing -> pure (Left parameter)
        Just position -> do
          let fields = [(retype ty, retype representation) | (ty, representation) <- positionFields position]
          fieldBinders <- mapM (\(ty, _) -> (`Binder` ty) . Name (nameText (binderName parameter)) SortValue . OriginLocal . Unique <$> freshUnique) fields
          pure (Right position {positionBinder = parameter, positionArguments = map retype (positionArguments position), positionFields = fields, positionFieldBinders = fieldBinders})

-- | The position that a pattern takes apart at an index.
positionAt :: Function -> Pattern -> Int -> Maybe Position
positionAt function pattern' index = do
  con <- Map.lookup index pattern'
  List.find ((== con) . positionConstructor) (Map.findWithDefault [] index (functionPositions function))

-- | The type of the copy of a function for a pattern.
copyTypeOf :: Function -> Pattern -> Maybe Type
copyTypeOf function pattern' =
  workerType
    (List.foldl' extendBinder (functionEnv function) (functionTypeBinders function))
    (functionTypeBinders function)
    [ (maybe (Keep parameter) unbox (positionAt function pattern' index), [])
    | (index, parameter) <- zip [0 ..] (functionParameters function)
    ]
    (functionArrows function)
    (functionResult function)
  where
    unbox position = Unbox (positionBinder position) (positionConstructor position) (positionArguments position) (positionFields position)

-- | Rewrite the calls of an expression, and copy its local functions.
walk :: Home -> TypeEnv -> Known -> Functions -> Expr -> PatternM Expr
walk home = go
  where
    go env known functions expr =
      case expr of
        ExVar {} -> pure expr
        ExLit {} -> pure expr
        ExCoercion {} -> pure expr
        ExApp {} -> application
        ExTyApp {} -> application
        ExLam binder body -> ExLam binder <$> go (extendBinder env binder) known functions body
        ExTyLam binder body -> ExTyLam binder <$> go (extendBinder env binder) known functions body
        ExAbsurd scrutinee ty -> (`ExAbsurd` ty) <$> go env known functions scrutinee
        ExCast body coercion -> (`ExCast` coercion) <$> go env known functions body
        ExPack package witness body -> ExPack package witness <$> go env known functions body
        ExForeignCall call types arguments -> ExForeignCall call types <$> mapM (go env known functions) arguments
        ExUnpack typeBinder binder package body ->
          ExUnpack typeBinder binder <$> go env known functions package <*> go (extendBinder (extendBinder env typeBinder) binder) known functions body
        ExLet (Bind binder rhs) body -> do
          rhs' <- go env known functions rhs
          let bind = Bind binder rhs'
              known' = maybe known (\value -> Map.insert (binderName binder) value known) (letConstructor bind)
          ExLet bind <$> go (extendBinder env binder) known' functions body
        ExRec binds body -> do
          let env' = List.foldl' extendBinder env (map bindBinder binds)
              own = Map.fromList [(functionName function, function) | Just function <- map (recursiveFunction env' known) binds]
              inside = own <> functions
          binds' <- mapM (\bind -> (\rhs -> bind {bindRhs = rhs}) <$> go env' known inside (bindRhs bind)) binds
          body' <- go env' known (fmap outside own <> functions) body
          copies <- pendingCopies home inside own
          pure (ExRec (binds' <> copies) body')
        ExCase (ExVar name) binder alternatives
          | Just (con, fields) <- Map.lookup name known,
            Just (fieldBinders, rhs) <- knownAlternative con (length fields) alternatives ->
              go env known functions (substExpr (foldMap (\named -> Map.singleton (binderName named) (ExVar name)) binder <> Map.fromList (zip (map binderName fieldBinders) fields)) rhs)
        ExCase scrutinee binder alternatives -> do
          scrutinee' <- go env known functions scrutinee
          let env' = foldl' extendBinder env binder
              alternativeEnv alternative = List.foldl' extendBinder env' (altTypeBinders alternative <> altBinders alternative)
          alternatives' <- mapM (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> go (alternativeEnv alternative) known functions (altRhs alternative)) alternatives
          pure (ExCase scrutinee' binder alternatives')
      where
        application = do
          let (callee, arguments) = collectSpine expr
          callee' <- go env known functions callee
          arguments' <- mapM (traverse (go env known functions)) arguments
          let original = List.foldl' (\current -> either (ExTyApp current) (ExApp current)) callee' arguments'
          case callee' of
            ExVar name
              | Just function <- Map.lookup name functions,
                length (rights arguments') >= length (functionParameters function) ->
                  maybe original (callCopy function arguments') <$> copyFor home function (callPattern env known function arguments')
            _ -> pure original
    -- The call of a copy. The fields come in place of each argument that
    -- the pattern takes apart, and the work around the argument moves
    -- around the call.
    callCopy function arguments (found, copy) =
      let (used, surplus) = splitAt (length (functionParameters function)) (rights arguments)
          typeArguments = lefts arguments
          pieces = [Map.findWithDefault ([], [argument]) index found | (index, argument) <- zip [0 ..] used]
          resultType = List.foldl' (\ty (binder, argument) -> substType (binderName binder) argument ty) (functionResult function) (zip (functionTypeBinders function) typeArguments)
          call = List.foldl' ExApp (List.foldl' ExTyApp (ExVar copy) typeArguments) (concatMap snd pieces <> surplus)
       in foldr (\wrapper -> wrapper resultType) call (concatMap fst pieces)

-- | What a call gives for one position that it takes apart: the wrappers
-- that move around the call, and the fields. See 'constructorValue'.
type Piece = ([Type -> Expr -> Expr], [Expr])

-- | The positions where a call gives a constructor.
callPattern :: TypeEnv -> Known -> Function -> [Either Type Expr] -> Map Int (Name, Piece)
callPattern env known function arguments =
  Map.mapMaybe id (Map.intersectionWith found (functionPositions function) (Map.fromList (zip [0 ..] (rights arguments))))
  where
    found positions argument =
      listToMaybe (mapMaybe (\position -> (,) (positionConstructor position) <$> constructorValue env known position argument) positions)

-- | The copy that a call can use, and what the call gives for the positions
-- of the copy. A call in the recursive group asks for a copy when the
-- function has none.
copyFor :: Home -> Function -> Map Int (Name, Piece) -> PatternM (Maybe (Map Int Piece, Name))
copyFor home function found
  | Map.null found = pure Nothing
  | otherwise = do
      existing <- gets (Map.lookup name . supplyCopies)
      case existing of
        Just copy
          | copyPattern copy `Map.isSubmapOf` given -> use copy
          | otherwise -> pure Nothing
        Nothing
          | functionInside function,
            Just copyType <- copyTypeOf function given -> do
              unique <- freshUnique
              let copy = Copy given (Binder (copyName unique) copyType)
              modify' (\supply -> supply {supplyCopies = Map.insert name copy (supplyCopies supply), supplyPending = Set.insert name (supplyPending supply)})
              use copy
          | otherwise -> pure Nothing
  where
    name = functionName function
    given = fmap fst found
    use copy = do
      modify' (\supply -> supply {supplyCalls = supplyCalls supply + 1})
      pure (Just (snd <$> Map.restrictKeys found (Map.keysSet (copyPattern copy)), binderName (copyBinder copy)))
    -- A function gets one copy, so the name of a top-level copy needs no
    -- number.
    copyName unique =
      case nameOrigin name of
        OriginTop {} -> derivedTopName home name ("$sc" <> nameText name)
        OriginLocal {} -> Name (derivedLocalText "$s" (nameText name)) SortValue (OriginLocal (Unique unique))

-- | The alternative that a constructor selects: its field binders and its
-- right-hand side.
knownAlternative :: Name -> Int -> NonEmpty Alt -> Maybe ([Binder], Expr)
knownAlternative con fieldCount (NE.toList -> alternatives) =
  case [alternative | alternative <- alternatives, altCon alternative == AltData con] of
    alternative : _
      | null (altTypeBinders alternative), length (altBinders alternative) == fieldCount -> Just (altBinders alternative, altRhs alternative)
      | otherwise -> Nothing
    [] -> listToMaybe [([], altRhs alternative) | alternative <- alternatives, altCon alternative == AltDefault]
