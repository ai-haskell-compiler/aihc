-- | Simplify strict GRIN by what a function body statically knows about the
-- heap objects it names.
--
-- Lowering names every heap object it allocates, and a global holds one
-- static node. A node with a constructor tag or a closure tag is already in
-- weak-head normal form and is never updated, so a pointer to one is a
-- value the code can look through. Only a thunk is opaque: once entered it
-- is overwritten with its result, so nothing is known about it until it is
-- evaluated.
--
-- Each rule applies where its operand is such a value:
--
-- * @eval v@ is @v@ itself when @v@ points at a constructor or a closure,
--   or is a variable an earlier @eval@ or a case bound.
--
-- * @apply f a ...@ enters the code of a closure directly when the groups
--   supply all its remaining arguments, and otherwise builds the closure of
--   the remaining arguments in place. A partially applied constructor grows
--   the same way. An application that supplies more groups than the closure
--   takes stays as it is.
--
-- * A direct @call@ of a function whose body is one @store@, one
--   @constant@, one @primitive-call@, or one tail @call@ on its parameters
--   is that operation, with the arguments in place of the parameters. The
--   call site already has the operands in hand, so the operation is not
--   larger than the call, and a @store@ that it exposes is a known node for
--   the rules that follow. An operand that is a global or a literal can
--   cost more code at each call site than in the callee, so such a body
--   stays a call. A chain of such calls unfolds until it gets to a function
--   that is already in the chain.
--
-- * @case v of ...@ takes the alternative the node selects. The binders of
--   the alternative are bound to the fields of the node.
--
-- * A @store@ of a constructor node is a pointer that already points at the
--   same node, when one is in scope: a pointer that an earlier @store@
--   made, or a case binder or scrutinee whose alternative matched the
--   constructor with these fields. A node with a constructor tag is never
--   updated, so the two objects cannot be told apart. GRIN has no types,
--   so the rule also takes the case binder for a constructor that the
--   alternative builds again at another type, such as
--   @case r of { Failure lf -> Failure lf }@ in a parser monad, as GHC's
--   STG common subexpression pass does.
--
-- * A @store@ or a @constant@ that nothing after it uses disappears. This
--   removes the closures the application rule replaced. A bind whose body
--   only returns what it bound is that value expression.
--
-- * A @store-rec@ group is split into its strongly connected components, in
--   dependency order. A binding that is not part of a cycle becomes a plain
--   @store@, so that the rules above see its node.
--
-- * A bind of a case whose tails each give a box with one unlifted field,
--   followed only by a @fetch@ of the field, binds the field instead. See
--   'unboxedCase'.
--
-- The pass keeps the bind spine as it finds it and leaves copy binds behind;
-- the ANF normalizer that follows it folds them.
module Aihc.Grin.Simplify
  ( simplifyGrinProgram,
  )
where

import Aihc.Grin.Allocation (placeGrinAllocations)
import Aihc.Grin.Analysis (freeExprVars, freeNodeVars, freeValueVars, maximumProgramVarUnique, programVarUniqueRange)
import Aihc.Grin.Gc (substituteExpr)
import Aihc.Grin.Primitive (primitiveAllocates, primitiveInitializes)
import Aihc.Grin.Syntax
import Control.Applicative ((<|>))
import Control.Monad.Trans.State.Strict (State, evalState, state)
import Data.Bifunctor (first)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List qualified as List
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text

data Env = Env
  { -- | The parameter count and the result of every function of the
    -- program.
    envFunctions :: !(Map FunctionName (Int, GrinResultRep)),
    -- | The functions whose body is one operation, with their parameters
    -- and their result.
    envUnfoldings :: !(Map FunctionName Unfolding),
    -- | The layout of every constructor of the program.
    envConstructors :: !(Map Text [[GrinRep]]),
    -- | The static node behind every global-table reference that has one:
    -- the globals of the program, and the shared object of each nullary
    -- constructor.
    envStatics :: !(Map Text GrinNode),
    -- | The node each local pointer was stored with.
    envKnown :: !(Map GrinVar GrinNode),
    -- | The local pointers that are in weak-head normal form without a
    -- known node: the results of an @eval@, and the binders of a case.
    envEvaluated :: !(Set GrinVar),
    -- | A pointer for each known constructor node whose fields are all
    -- variables, by its constructor and fields. See 'knownPointer'.
    envPointers :: !(Map (Text, [GrinVar]) GrinVar),
    -- | The pointers and the fields that 'envPointers' names.
    envPointerVars :: !(Set GrinVar),
    -- | The functions that return a box, with the worker that returns its
    -- field. See 'boxWorkers'.
    envBoxWorkers :: !(Map FunctionName BoxWorker),
    -- | The functions that never return. See 'divergingFunctions'.
    envDiverging :: !(Set FunctionName),
    -- | The amount that 'unboxedCall' and 'fieldTails' add to the unique
    -- of a variable, to give a new variable a unique of its own. The sum
    -- is larger than each unique of the program.
    envUniqueOffset :: !Int
  }

-- | Simplify every function body of a program.
simplifyGrinProgram :: GrinProgram -> GrinProgram
simplifyGrinProgram program00 =
  placeGrinAllocations program {grinFunctions = map simplifyFunction (grinFunctions program)}
  where
    program0 = distributeKnownCases (inlineLeafCalls (callEvaluatedThunks program00))
    workers = boxWorkers program0
    -- The new workers join the program. A worker that no call names goes
    -- in the sweep that follows.
    existing = Set.fromList (map grinFunctionName (grinFunctions program0))
    added = [function | worker <- Map.elems workers, let function = boxWorkerFunction worker, Set.notMember (grinFunctionName function) existing]
    program = program0 {grinFunctions = grinFunctions program0 <> added}
    env =
      Env
        { envFunctions =
            Map.fromList
              [ (grinFunctionName function, (length (grinFunctionParameters function), grinFunctionResultRep function))
              | function <- grinFunctions program
              ],
          envUnfoldings =
            Map.fromList
              [ (grinFunctionName function, unfolding)
              | function <- grinFunctions program,
                Just unfolding <- [functionUnfolding function]
              ],
          envConstructors = Map.fromList [(grinConstructorName c, grinConstructorLayouts c) | c <- grinConstructors program],
          envStatics =
            Map.fromList
              ( [(grinConstructorName c, GrinNode (GrinConstructor (grinConstructorName c) 0) []) | c <- grinConstructors program, null (grinConstructorLayouts c)]
                  <> [(grinGlobalName global, grinGlobalNode global) | global <- grinGlobals program]
              ),
          envKnown = Map.empty,
          envEvaluated = Set.empty,
          envPointers = Map.empty,
          envPointerVars = Set.empty,
          envBoxWorkers = workers,
          envDiverging = divergingFunctions program,
          envUniqueOffset = 1 + largestUnique - smallestUnique
        }
    (smallestUnique, largestUnique) = programVarUniqueRange program
    simplifyFunction function =
      function {grinFunctionBody = fst (simplifyExpr env (grinFunctionBody function))}

-- | The node a value points at, when it is known.
knownNode :: Env -> GrinValue -> Maybe GrinNode
knownNode env value =
  case value of
    GrinVarValue var -> Map.lookup var (envKnown env)
    GrinGlobalValue name -> Map.lookup name (envStatics env)
    GrinLitValue {} -> Nothing

-- | Whether a value points at a node in weak-head normal form.
isEvaluated :: Env -> GrinValue -> Bool
isEvaluated env value =
  case knownNode env value of
    Just node -> isValueNode node
    Nothing ->
      case value of
        GrinVarValue var -> Set.member var (envEvaluated env)
        _ -> False

-- | A node that is never updated: anything but a thunk.
isValueNode :: GrinNode -> Bool
isValueNode node =
  case grinNodeTag node of
    GrinThunk {} -> False
    GrinConstructor {} -> True
    GrinClosure {} -> True

-- | Forget what is known about names a binder group rebinds.
forget :: [GrinVar] -> Env -> Env
forget vars env =
  env
    { envKnown = List.foldl' (flip Map.delete) (envKnown env) vars,
      envEvaluated = envEvaluated env `Set.difference` Set.fromList vars,
      envPointers = pointers,
      envPointerVars = pointerVars
    }
  where
    rebound = Set.fromList vars
    (pointers, pointerVars)
      | Set.disjoint rebound (envPointerVars env) = (envPointers env, envPointerVars env)
      | otherwise =
          let kept = Map.filterWithKey (\(_, fields) var -> Set.notMember var rebound && all (`Set.notMember` rebound) fields) (envPointers env)
           in (kept, Set.fromList (concat [var : fields | ((_, fields), var) <- Map.toList kept]))

know :: GrinVar -> GrinNode -> Env -> Env
know var node env =
  case pointerKey node of
    Just key
      | Map.notMember key (envPointers env) ->
          known
            { envPointers = Map.insert key var (envPointers env),
              envPointerVars = Set.insert var (List.foldl' (flip Set.insert) (envPointerVars env) (snd key))
            }
    _ -> known
  where
    known = env {envKnown = Map.insert var node (envKnown env)}

-- | The key of a saturated constructor node with at least one field, all
-- of them variables, in 'envPointers'.
pointerKey :: GrinNode -> Maybe (Text, [GrinVar])
pointerKey node =
  case node of
    GrinNode (GrinConstructor name 0) fields@(_ : _) -> (,) name <$> traverse fieldVar fields
    _ -> Nothing
  where
    fieldVar value =
      case value of
        GrinVarValue var -> Just var
        _ -> Nothing

-- | A pointer in scope to a node equal to the given one.
knownPointer :: Env -> GrinNode -> Maybe GrinVar
knownPointer env node = pointerKey node >>= (`Map.lookup` envPointers env)

evaluated :: GrinVar -> Env -> Env
evaluated var env = env {envEvaluated = Set.insert var (envEvaluated env)}

-- | What a bind teaches about the names it binds.
bindResults :: Env -> [GrinVar] -> GrinExpr -> Env
bindResults env vars value =
  case (vars, value) of
    ([var], GrinStore node) -> know var node rebound
    ([var], GrinConstant [copied])
      | Just node <- knownNode rebound copied -> know var node rebound
      | isEvaluated rebound copied -> evaluated var rebound
    ([var], GrinEval {}) -> evaluated var rebound
    -- A fetch reads a node whose tag is known, so the pointer it reads
    -- is that node, with the fetched fields.
    (_, GrinFetch tag (GrinVarValue pointer))
      | pointer `notElem` vars,
        let node = GrinNode tag (map GrinVarValue vars),
        isValueNode node ->
          know pointer node rebound
    _ -> rebound
  where
    rebound = forget vars env

-- | An expression that allocates or names a value and does nothing else, so
-- that it can go when its result goes.
isPureExpression :: GrinExpr -> Bool
isPureExpression expression =
  case expression of
    GrinStore {} -> True
    GrinConstant {} -> True
    _ -> False

-- | Simplify an expression, and give the variables free in the result.
simplifyExpr :: Env -> GrinExpr -> (GrinExpr, Set GrinVar)
simplifyExpr env expression =
  case expression of
    GrinBind [function] (GrinCase scrutinee binder alternatives) body
      | distributeCaseCall env function binder alternatives body ->
          simplifyExpr env (GrinCase scrutinee binder [alt {grinAltRhs = GrinBind [function] (grinAltRhs alt) body} | alt <- alternatives])
    -- A match failure does not return, so nothing after it runs.
    GrinBind _ valueExpression _
      | isMatchFailure valueExpression -> (valueExpression, freeExprVars valueExpression)
    -- A recursive group in the value of a bind goes before the bind. Its
    -- names are unique, so the body cannot capture them, and the body then
    -- sees the node that the value stores, as for a plain store.
    GrinBind vars (GrinStoreRec bindings inner) body ->
      simplifyExpr env (GrinStoreRec bindings (GrinBind vars inner body))
    GrinBind vars valueExpression body ->
      let (value', valueFree) = simplifyExpr env valueExpression
       in case unboxedCall env vars value' body of
            Just unboxed -> simplifyExpr env unboxed
            Nothing
              -- The value is already simplified. A second simplification
              -- of it would repeat for each level of nested cases.
              | Just (fieldVars, fieldValue, rest) <- unboxedCase env vars value' body ->
                  bindSimplified fieldVars (fieldValue, freeExprVars fieldValue) (simplifyExpr (bindResults env fieldVars fieldValue) rest)
              | otherwise -> bindSimplified vars (value', valueFree) (simplifyExpr (bindResults env vars value') body)
    GrinStoreRec bindings body -> simplifyStoreRec env bindings body
    GrinStoreRecUnchecked bindings body ->
      let inner = List.foldl' (\current (var, node) -> know var node current) (forget (map fst bindings) env) bindings
          (body', bodyFree) = simplifyExpr inner body
       in ( GrinStoreRecUnchecked bindings body',
            (foldMap (freeNodeVars . snd) bindings <> bodyFree) `Set.difference` Set.fromList (map fst bindings)
          )
    GrinCall resultRep functionName arguments
      | Just inlined <- inlineCall env Set.empty resultRep functionName arguments ->
          -- The unfolding is final: simplifying it again would unfold a
          -- call that closes a cycle once more.
          (inlined, freeExprVars inlined)
    GrinStore node
      | Just var <- knownPointer env node -> (GrinConstant [GrinVarValue var], Set.singleton var)
    -- The value is lifted. An evaluation for an unlifted result, as of a
    -- nullary constructor of an unlifted data type, also changes the layout
    -- of the pointer, so it stays.
    GrinEval _ runtimeRep value
      | isEvaluated env value,
        isLiftedRuntimeRep runtimeRep ->
          (GrinConstant [value], freeValueVars value)
    -- Single-entry evaluation has no update frame and returns a value.
    -- A known thunk can thus call its function without a heap object.
    GrinEval EvalSingleEntry runtimeRep value
      | Just (GrinNode (GrinThunk function) fields) <- knownNode env value ->
          simplifyExpr env (GrinCall (ResultRep runtimeRep) function fields)
    GrinFetch tag value
      | Just (GrinNode tag' fields) <- knownNode env value,
        tag' == tag ->
          (GrinConstant fields, foldMap freeValueVars fields)
    GrinApply resultRep function arguments
      | Just node <- knownNode env function,
        Just applied <- applyKnown env resultRep node arguments ->
          simplifyExpr env applied
    GrinCase scrutinee binder alternatives
      | Just selected <- selectAlternative env scrutinee binder alternatives ->
          simplifyExpr env selected
      | otherwise ->
          let simplified = map (simplifyAlternative env scrutinee binder) alternatives
              -- A default-only case does not evaluate its input. Simplify
              -- its body with the case facts before removal of the case.
              result = case map fst simplified of
                [GrinAlt GrinDefaultAlt [] rhs] -> bindCopies [(binder, scrutinee)] rhs
                alternatives' -> GrinCase scrutinee binder alternatives'
           in ( result,
                freeValueVars scrutinee <> foldMap snd simplified
              )
    _ -> (expression, freeExprVars expression)

-- | A worker of a function that returns a box: a constructor node with
-- one unlifted field.
data BoxWorker = BoxWorker
  { boxWorkerConstructor :: !Text,
    boxWorkerFieldRep :: !GrinRep,
    boxWorkerFunction :: !GrinFunction
  }

-- | A direct call of a function that returns a box, bound to a variable,
-- as a call of the worker that returns the field and a store of the box.
-- A fetch of the box then reads the field, and a box that nothing uses
-- goes. The field variable takes the name of the bound variable with a
-- suffix, and the unique of the bound variable plus 'envUniqueOffset'.
--
-- The unique of the bound variable alone is not sufficient. The tidy pass
-- numbers the variables of each name from 0, so an earlier round can leave
-- a variable with the same name and unique as the new field variable. Then
-- the two binders are the same variable, and a use of the field can get
-- the value of the other binder. A copy of a text decoder in @-Os@ code
-- lost the binder of a byte in this way.
unboxedCall :: Env -> [GrinVar] -> GrinExpr -> GrinExpr -> Maybe GrinExpr
unboxedCall env vars value body =
  case (vars, value) of
    ([var], GrinCall resultRep name arguments)
      | resultRep == liftedResultRep,
        Just worker <- Map.lookup name (envBoxWorkers env) ->
          let field = GrinVar (grinVarName var <> "_field") (grinVarUnique var + envUniqueOffset env) (boxWorkerFieldRep worker)
              box = GrinStore (GrinNode (GrinConstructor (boxWorkerConstructor worker) 0) [GrinVarValue field])
           in Just (GrinBind [field] (GrinCall (ResultRep (boxWorkerFieldRep worker)) (grinFunctionName (boxWorkerFunction worker)) arguments) (GrinBind [var] box body))
    _ -> Nothing

-- | A bind of a case whose tails each give a box, when the code after the
-- bind only reads the field of the box. All boxes have one constructor
-- with one unlifted field. A tail can also not return. The tails then give
-- the field, and the read goes. The result is the binders of the read, the
-- new value, and the code after the read.
--
-- The safe index of an array is such a case: @safeIndex@ boxes the index
-- because the error of its bounds check takes the box, and the code after
-- it reads the index again. The box is then only on the error path, where
-- 'placeGrinAllocations' moves its store. The loop of @intersect@ in the
-- dominators of @fgl@ allocated one box for each step.
unboxedCase :: Env -> [GrinVar] -> GrinExpr -> GrinExpr -> Maybe ([GrinVar], GrinExpr, GrinExpr)
unboxedCase env vars value body =
  case (vars, body) of
    ([var], GrinBind fieldVars@[_] (GrinFetch (GrinConstructor constructor 0) (GrinVarValue fetched)) rest)
      | isCaseValue value,
        fetched == var,
        Set.notMember var (freeExprVars rest),
        Just [[rep]] <- Map.lookup constructor (envConstructors env),
        rep /= liftedGrinRep,
        Just value' <- fieldTails env constructor var value ->
          Just (fieldVars, value', rest)
    _ -> Nothing
  where
    isCaseValue expression =
      case expression of
        GrinCase {} -> True
        GrinBind _ _ inner -> isCaseValue inner
        _ -> False

-- | The tails of an expression with the field of each box in place of the
-- box, when each tail gives a box of the constructor or does not return. A
-- tail that does not return reads the field of its result, which it never
-- gets. The result of each such tail gets a name of its own and the unique
-- of the given variable plus 'envUniqueOffset', as in 'unboxedCall'.
fieldTails :: Env -> Text -> GrinVar -> GrinExpr -> Maybe GrinExpr
fieldTails env constructor var expression0 = fst <$> go (envKnown env) (0 :: Int) expression0
  where
    go known next expression
      | doesNotReturn (envDiverging env) expression =
          let diverged = GrinVar (grinVarName var <> "_diverged" <> Text.pack (show next)) (grinVarUnique var + envUniqueOffset env) liftedGrinRep
           in Just (GrinBind [diverged] expression (GrinFetch (GrinConstructor constructor 0) (GrinVarValue diverged)), next + 1)
      | otherwise =
          case expression of
            GrinStore node | Just field <- boxField node -> Just (GrinConstant [field], next)
            GrinConstant [GrinVarValue pointer]
              | Just field <- boxField =<< Map.lookup pointer known -> Just (GrinConstant [field], next)
            GrinConstant [GrinGlobalValue name]
              | Just field <- boxField =<< Map.lookup name (envStatics env) -> Just (GrinConstant [field], next)
            GrinBind binders bound rest ->
              let known' = case (binders, bound) of
                    ([binder], GrinStore node) -> Map.insert binder node (deleteAll binders known)
                    _ -> deleteAll binders known
               in first (GrinBind binders bound) <$> go known' next rest
            GrinStoreRec bindings rest ->
              first (GrinStoreRec bindings) <$> go (deleteAll (map fst bindings) known) next rest
            GrinCase scrutinee binder alternatives -> do
              let step accumulated alternative = do
                    (done, current) <- accumulated
                    (rhs, current') <- go (alternativeKnown scrutinee binder alternative known) current (grinAltRhs alternative)
                    pure (done <> [alternative {grinAltRhs = rhs}], current')
              (alternatives', next') <- List.foldl' step (Just ([], next)) alternatives
              pure (GrinCase scrutinee binder alternatives', next')
            _ -> Nothing
    boxField node =
      case node of
        GrinNode (GrinConstructor name 0) [field] | name == constructor -> Just field
        _ -> Nothing
    deleteAll binders known = List.foldl' (flip Map.delete) known binders
    -- In a constructor alternative of a lifted scrutinee, the case binder
    -- and the scrutinee are the matched node.
    alternativeKnown scrutinee binder alternative known =
      let matched = binder : [scrutineeVar | GrinVarValue scrutineeVar <- [scrutinee]]
          cleared = deleteAll (matched <> grinAltBinders alternative) known
       in case grinAltCon alternative of
            GrinDataAlt name _
              | grinValueRuntimeRep scrutinee == liftedGrinRep ->
                  let node = GrinNode (GrinConstructor name 0) (map GrinVarValue (grinAltBinders alternative))
                   in List.foldl' (\current matchedVar -> Map.insert matchedVar node current) cleared matched
            _ -> cleared

-- | The workers of the functions that return a box. Such a function
-- returns, on each path, a new constructor node of one constructor with
-- one unlifted field, or it does not return at all. Its worker returns the
-- field instead of the node.
--
-- A direct call of the code of a thunk that boxes a byte, as
-- @BS.index@ does, allocated the box only for the caller to fetch the
-- byte. The function itself stays, because a thunk node names it and
-- its update needs the box.
--
-- Each run makes its workers from the present bodies. A worker that an
-- earlier run made is correct only for the calls that it has now. A later
-- pass can change it for those calls. For example, the points-to analysis
-- of GRIN removes an @eval@ of a parameter when each of these calls gives a
-- value. A new call of the function can give a thunk. Thus a new worker
-- gets a name that no function has.
boxWorkers :: GrinProgram -> Map FunctionName BoxWorker
boxWorkers program =
  Map.fromList
    [ (grinFunctionName function, worker)
    | function <- grinFunctions program,
      grinFunctionResultRep function == liftedResultRep,
      Just (constructor, fieldRep) <- [boxResult (grinFunctionBody function)],
      let worker =
            BoxWorker
              { boxWorkerConstructor = constructor,
                boxWorkerFieldRep = fieldRep,
                boxWorkerFunction =
                  function
                    { grinFunctionName = workerName function,
                      grinFunctionResultRep = ResultRep fieldRep,
                      grinFunctionBody = unboxTails constructor nextUnique (grinFunctionBody function)
                    }
              }
    ]
  where
    -- One walk of the program gives the first free unique of all workers.
    nextUnique = maximumProgramVarUnique program + 1
    names = Set.fromList (map grinFunctionName (grinFunctions program))
    -- A candidate name is the name of the function, then "_unboxed", and
    -- then a number or nothing. Thus two workers do not get the same name.
    workerName function =
      let base = unFunctionName (grinFunctionName function) <> "_unboxed"
          candidate i = FunctionName (if i == 1 then base else base <> Text.pack (show i))
       in candidate (until (\i -> Set.notMember (candidate i) names) (+ 1) (1 :: Int))
    layouts = Map.fromList [(grinConstructorName c, grinConstructorLayouts c) | c <- grinConstructors program]
    diverging = divergingFunctions program
    -- The constructor and the field representation of the boxes the body
    -- returns, when every path returns one or does not return.
    boxResult body = do
      boxes <- tails body
      (constructor, rep) <- case List.nub boxes of
        [box] -> Just box
        _ -> Nothing
      if rep == liftedGrinRep then Nothing else Just (constructor, rep)
    tails expression =
      case expression of
        GrinStore (GrinNode (GrinConstructor constructor 0) [_])
          | Just [[rep]] <- Map.lookup constructor layouts -> Just [(constructor, rep)]
        GrinBind _ _ body -> tails body
        GrinStoreRec _ body -> tails body
        GrinCase _ _ alternatives -> concat <$> mapM (tails . grinAltRhs) alternatives
        _
          | doesNotReturn diverging expression -> Just []
          | otherwise -> Nothing

-- | The body of a worker: each path returns the field of its box. A path
-- that calls a function that does not return reads the field of the
-- result, which it never gets. The result of each such call gets its own
-- unique, from the given one up.
unboxTails :: Text -> Int -> GrinExpr -> GrinExpr
unboxTails constructor firstUnique = fst . go firstUnique
  where
    go next expression =
      case expression of
        GrinStore (GrinNode (GrinConstructor name 0) [field])
          | name == constructor -> (GrinConstant [field], next)
        GrinBind vars value body -> first (GrinBind vars value) (go next body)
        GrinStoreRec bindings body -> first (GrinStoreRec bindings) (go next body)
        GrinCase scrutinee binder alternatives ->
          let step (done, current) alternative =
                let (rhs, current') = go current (grinAltRhs alternative)
                 in (done <> [alternative {grinAltRhs = rhs}], current')
              (alternatives', next') = List.foldl' step ([], next) alternatives
           in (GrinCase scrutinee binder alternatives', next')
        GrinCall {} ->
          let result = GrinVar "diverged" next liftedGrinRep
           in (GrinBind [result] expression (GrinFetch (GrinConstructor constructor 0) (GrinVarValue result)), next + 1)
        _ -> (expression, next)

-- | The functions that never return: each path throws, exits, fails to
-- match, or calls such a function.
divergingFunctions :: GrinProgram -> Set FunctionName
divergingFunctions program = grow Set.empty
  where
    grow known =
      let known' = Set.fromList [grinFunctionName function | function <- grinFunctions program, doesNotReturn known (grinFunctionBody function)]
       in if known' == known then known else grow (known' <> known)

-- | Whether an expression never returns, given the functions that never
-- return.
doesNotReturn :: Set FunctionName -> GrinExpr -> Bool
doesNotReturn diverging expression =
  case expression of
    GrinThrow {} -> True
    GrinExit {} -> True
    GrinCall _ name _ -> Set.member name diverging
    GrinBind _ value body -> doesNotReturn diverging value || doesNotReturn diverging body
    GrinStoreRec _ body -> doesNotReturn diverging body
    GrinCase _ _ alternatives -> all (doesNotReturn diverging . grinAltRhs) alternatives
    _ -> False

-- | Move a small call continuation into branches that return functions.
-- The selected branch still runs before each primitive operation in the continuation.
-- At most four branches copy at most eight operations. At least one branch
-- must expose a known closure. No branch binder may capture a free variable.
distributeCaseCall :: Env -> GrinVar -> GrinVar -> [GrinAlt] -> GrinExpr -> Bool
distributeCaseCall env function binder alternatives body =
  length alternatives <= 4
    && all simpleResult alternatives
    && any knownClosureResult alternatives
    && all (Set.disjoint continuationFree . Set.fromList . (binder :) . grinAltBinders) alternatives
    && smallCall (8 :: Int) body
  where
    continuationFree = Set.delete function (freeExprVars body)
    simpleResult alternative = case grinAltRhs alternative of
      GrinStore (GrinNode GrinClosure {} _) -> True
      GrinConstant [_] -> True
      rhs -> isMatchFailure rhs
    knownClosureResult alternative = case grinAltRhs alternative of
      GrinStore (GrinNode GrinClosure {} _) -> True
      GrinConstant [value] -> case knownNode env value of
        Just (GrinNode GrinClosure {} _) -> True
        _ -> False
      _ -> False
    smallCall remaining expression
      | remaining <= 0 = False
      | otherwise = case expression of
          GrinApply _ (GrinVarValue callee) groups ->
            callee == function && Set.notMember function (foldMap (foldMap freeValueVars) groups)
          GrinBind vars operation@GrinPrimitiveCall {} rest ->
            function `notElem` vars && Set.notMember function (freeExprVars operation) && smallCall (remaining - 1) rest
          _ -> False

-- | Rebuild a bind from its simplified value expression and body. A pure
-- value expression whose results the body does not use is dropped, and a
-- body that only returns those results is the value expression itself.
bindSimplified :: [GrinVar] -> (GrinExpr, Set GrinVar) -> (GrinExpr, Set GrinVar) -> (GrinExpr, Set GrinVar)
bindSimplified vars (value, valueFree) (body, bodyFree)
  | isPureExpression value && not (any (`Set.member` bodyFree) vars) = (body, bodyFree)
  | body == GrinConstant (map GrinVarValue vars) = (value, valueFree)
  | otherwise = (GrinBind vars value body, valueFree <> (bodyFree `Set.difference` Set.fromList vars))

-- | Simplify an alternative under what matching it establishes: the case
-- binder and a scrutinee variable are in weak-head normal form, and in a
-- constructor alternative they are that constructor applied to the
-- alternative binders.
simplifyAlternative :: Env -> GrinValue -> GrinVar -> GrinAlt -> (GrinAlt, Set GrinVar)
simplifyAlternative env scrutinee binder alternative =
  (alternative {grinAltRhs = rhs}, rhsFree `Set.difference` Set.fromList (binder : grinAltBinders alternative))
  where
    (rhs, rhsFree) = simplifyExpr altEnv (grinAltRhs alternative)
    matched =
      binder
        : case scrutinee of
          GrinVarValue var -> [var]
          _ -> []
    altEnv
      | grinValueRuntimeRep scrutinee /= liftedGrinRep = env
      | otherwise =
          case grinAltCon alternative of
            GrinDataAlt name _ ->
              let node = GrinNode (GrinConstructor name 0) (map GrinVarValue (grinAltBinders alternative))
               in List.foldl' (\current var -> know var node current) (forget matched env) matched
            _ -> List.foldl' (flip evaluated) (forget matched env) matched

isDataAlt :: Text -> GrinAltCon -> Bool
isDataAlt name altCon =
  case altCon of
    GrinDataAlt candidate _ -> candidate == name
    _ -> False

-- | The alternative a known scrutinee selects, with its binders bound to
-- what they match. The binds are copies that the normalizer folds.
selectAlternative :: Env -> GrinValue -> GrinVar -> [GrinAlt] -> Maybe GrinExpr
selectAlternative env scrutinee binder alternatives =
  case knownNode env scrutinee of
    Just (GrinNode (GrinConstructor name 0) fields) -> do
      alternative <- List.find (isDataAlt name . grinAltCon) alternatives <|> defaultAlternative
      fieldBinds <-
        case grinAltCon alternative of
          GrinDataAlt {}
            | length (grinAltBinders alternative) == length fields,
              and (zipWith sameRep (grinAltBinders alternative) fields) ->
                Just (zip (grinAltBinders alternative) fields)
          GrinDataAlt {} -> Nothing
          _ -> Just []
      pure (bindCopies ((binder, scrutinee) : fieldBinds) (grinAltRhs alternative))
    _ ->
      case scrutinee of
        GrinLitValue literal -> do
          alternative <- List.find ((== GrinLitAlt literal) . grinAltCon) alternatives <|> defaultAlternative
          pure (bindCopies [(binder, scrutinee)] (grinAltRhs alternative))
        _ -> Nothing
  where
    defaultAlternative = List.find ((== GrinDefaultAlt) . grinAltCon) alternatives
    sameRep var value = grinVarRuntimeRep var == grinValueRuntimeRep value

bindCopies :: [(GrinVar, GrinValue)] -> GrinExpr -> GrinExpr
bindCopies copies body =
  foldr (\(var, value) rest -> GrinBind [var] (GrinConstant [value]) rest) body copies

-- | Apply argument groups to a known node. The node must take at least as
-- many arguments as the groups supply.
applyKnown :: Env -> GrinResultRep -> GrinNode -> [[GrinValue]] -> Maybe GrinExpr
applyKnown env resultRep node groups =
  case grinNodeTag node of
    GrinClosure functionName layouts
      | length groups <= length layouts,
        groupReps == take (length groups) layouts ->
          case drop (length groups) layouts of
            []
              | Just (arity, declared) <- Map.lookup functionName (envFunctions env),
                arity == length fields,
                declared == ResultForwarded || declared == resultRep ->
                  Just (GrinCall resultRep functionName fields)
            remaining@(_ : _)
              | resultRep == liftedResultRep ->
                  Just (GrinStore (GrinNode (GrinClosure functionName remaining) fields))
            _ -> Nothing
    GrinConstructor name remaining
      | remaining >= length groups,
        resultRep == liftedResultRep,
        Just layouts <- Map.lookup name (envConstructors env),
        length layouts >= remaining,
        groupReps == take (length groups) (drop (length layouts - remaining) layouts) ->
          Just (GrinStore (GrinNode (GrinConstructor name (remaining - length groups)) fields))
    _ -> Nothing
  where
    groupReps = map (map grinValueRuntimeRep) groups
    fields = grinNodeFields node <> concat groups

-- | The parameters, the result, and the body of a function whose body is
-- one operation on its parameters.
data Unfolding = Unfolding ![GrinVar] !GrinResultRep !GrinExpr

functionUnfolding :: GrinFunction -> Maybe Unfolding
functionUnfolding function =
  case grinFunctionBody function of
    body@(GrinStore node) | onlyVariables (grinNodeFields node) -> placed body
    body@(GrinConstant values) | onlyVariables values -> placed body
    body@(GrinPrimitiveCall _ _ values) | onlyVariables values -> placed body
    body@(GrinCall _ _ values) | onlyVariables values -> Just (unfolding body)
    body@(GrinApply _ callee groups) | onlyVariables (callee : concat groups) -> Just (unfolding body)
    _ -> Nothing
  where
    onlyVariables = all isVariable
    isVariable value =
      case value of
        GrinVarValue {} -> True
        _ -> False
    unfolding = Unfolding (grinFunctionParameters function) (grinFunctionResultRep function)
    -- Only a function that places its result has one of these bodies.
    placed body
      | grinFunctionResultRep function == ResultForwarded = Nothing
      | otherwise = Just (unfolding body)

-- | The operation that a direct call of a function with an unfolding is.
-- The visited functions are the ones the chain already unfolded.
inlineCall :: Env -> Set FunctionName -> GrinResultRep -> FunctionName -> [GrinValue] -> Maybe GrinExpr
inlineCall env visited resultRep functionName arguments = do
  Unfolding parameters declared body <- Map.lookup functionName (envUnfoldings env)
  if Set.member functionName visited
    || length parameters /= length arguments
    || (declared /= ResultForwarded && declared /= resultRep)
    then Nothing
    else
      let substitution = Map.fromList (zip parameters arguments)
          substitute value =
            case value of
              GrinVarValue var -> Map.findWithDefault value var substitution
              _ -> value
          substituteNode (GrinNode tag fields) = GrinNode tag (map substitute fields)
       in case body of
            GrinStore node -> Just (GrinStore (substituteNode node))
            GrinConstant values -> Just (GrinConstant (map substitute values))
            GrinPrimitiveCall runtimeRep name values -> Just (GrinPrimitiveCall runtimeRep name (map substitute values))
            GrinApply calleeRep callee groups ->
              let siteRep = if declared == ResultForwarded then resultRep else calleeRep
                  callee' = substitute callee
                  groups' = map (map substitute) groups
               in case knownNode env callee' >>= (\node -> applyKnown env siteRep node groups') of
                    Just (GrinCall rep target values) ->
                      inlineCall env (Set.insert functionName visited) rep target values
                        <|> Just (GrinCall rep target values)
                    Just applied -> Just applied
                    Nothing -> Just (GrinApply siteRep callee' groups')
            GrinCall calleeRep callee values ->
              -- A function that forwards its result forwards it to a
              -- callee that also forwards, so the callee serves the layout
              -- of this call site too.
              let siteRep = if declared == ResultForwarded then resultRep else calleeRep
                  arguments' = map substitute values
               in inlineCall env (Set.insert functionName visited) siteRep callee arguments'
                    <|> Just (GrinCall siteRep callee arguments')
            _ -> Nothing

-- | Split a recursive allocation group into its strongly connected
-- components and allocate each in turn, dependencies first.
simplifyStoreRec :: Env -> [(GrinVar, GrinNode)] -> GrinExpr -> (GrinExpr, Set GrinVar)
simplifyStoreRec env bindings body = allocate (forget (map fst bindings) env) components
  where
    groupVars = Set.fromList (map fst bindings)
    components =
      stronglyConnComp
        [ (binding, var, Set.toList (freeNodeVars node `Set.intersection` groupVars))
        | binding@(var, node) <- bindings
        ]
    allocate current remaining =
      case remaining of
        [] -> simplifyExpr current body
        AcyclicSCC (var, node) : rest ->
          bindSimplified [var] (GrinStore node, freeNodeVars node) (allocate (know var node current) rest)
        CyclicSCC group : rest ->
          let inner = List.foldl' (\accumulated (var, node) -> know var node accumulated) current group
              (rest', restFree) = allocate inner rest
              vars = map fst group
           in if any (`Set.member` restFree) vars
                then
                  ( GrinStoreRec group rest',
                    (foldMap (freeNodeVars . snd) group <> restFree) `Set.difference` Set.fromList vars
                  )
                else (rest', restFree)

-- * Evaluated thunks

-- | Call the function of a thunk directly when an evaluation is the only
-- use of the thunk. The thunk is then never built.
--
-- Two shapes qualify. In the first, each use of the pointer is an
-- evaluation, and no path runs two of them. In the second, the evaluation
-- comes immediately after the store. Later uses of the pointer then use
-- the result. In the two shapes, the code of the thunk runs at the same
-- point as before, and one time at most.
callEvaluatedThunks :: GrinProgram -> GrinProgram
callEvaluatedThunks program = program {grinFunctions = map function (grinFunctions program)}
  where
    function current = current {grinFunctionBody = fst (callThunks Map.empty (grinFunctionBody current))}

-- | How an expression uses a thunk.
data ThunkUse
  = -- | Each path evaluates it one time at most, and does nothing else.
    EvaluatedOnce
  | OtherUse
  deriving (Eq)

-- | The rewritten expression, and the use of each thunk in scope. The map
-- gives the call that replaces the evaluation of a thunk, or 'Nothing'
-- when the thunk stays. That answer comes from the uses, so the uses must
-- not depend on it: only the rewritten expression reads it.
callThunks :: LazyMap.Map GrinVar (Maybe (FunctionName, [GrinValue])) -> GrinExpr -> (GrinExpr, Map GrinVar ThunkUse)
callThunks thunks expression =
  case expression of
    GrinBind [var] (GrinStore (GrinNode (GrinThunk name) fields)) (GrinBind [result] (GrinEval EvalUpdate runtimeRep (GrinVarValue evaluatedVar)) body)
      | evaluatedVar == var,
        result /= var,
        isLiftedRuntimeRep runtimeRep ->
          let (body', uses) = callThunks (hide [result, var] thunks) body
           in ( GrinBind [result] (GrinCall (ResultRep runtimeRep) name fields) (GrinBind [var] (GrinConstant [GrinVarValue result]) body'),
                inSequence (valueUses fields) (List.foldl' (flip Map.delete) uses [result, var])
              )
    GrinBind [var] (GrinStore node@(GrinNode (GrinThunk name) fields)) body ->
      let (body', uses) = callThunks (LazyMap.insert var call thunks) body
          call = if Map.lookup var uses == Just EvaluatedOnce then Just (name, fields) else Nothing
       in ( if isJust call then body' else GrinBind [var] (GrinStore node) body',
            inSequence (valueUses fields) (Map.delete var uses)
          )
    GrinBind vars value body ->
      let (value', valueUse) = callThunks thunks value
          (body', bodyUse) = callThunks (hide vars thunks) body
       in (GrinBind vars value' body', inSequence valueUse (List.foldl' (flip Map.delete) bodyUse vars))
    GrinStoreRec bindings body ->
      let vars = map fst bindings
          (body', bodyUse) = callThunks (hide vars thunks) body
       in ( GrinStoreRec bindings body',
            List.foldl' (flip Map.delete) (inSequence (valueUses (concatMap (grinNodeFields . snd) bindings)) bodyUse) vars
          )
    GrinCase scrutinee binder alternatives ->
      let results = [callThunks (hide (binder : grinAltBinders alt) thunks) (grinAltRhs alt) | alt <- alternatives]
          alternativeUse alt (_, uses) = List.foldl' (flip Map.delete) uses (binder : grinAltBinders alt)
       in ( GrinCase scrutinee binder (zipWith (\alt (rhs, _) -> alt {grinAltRhs = rhs}) alternatives results),
            inSequence (valueUses [scrutinee]) (Map.unionsWith eitherPath (zipWith alternativeUse alternatives results))
          )
    GrinEval EvalUpdate runtimeRep (GrinVarValue var)
      | isLiftedRuntimeRep runtimeRep,
        Just call <- LazyMap.lookup var thunks ->
          ( case call of
              Just (name, fields) -> GrinCall (ResultRep runtimeRep) name fields
              Nothing -> expression,
            Map.singleton var EvaluatedOnce
          )
    _
      | LazyMap.null thunks -> (expression, Map.empty)
      | otherwise -> (expression, otherUses (Set.toList (freeExprVars expression)))
  where
    hide vars known = List.foldl' (flip LazyMap.delete) known vars
    otherUses vars = Map.fromList [(var, OtherUse) | var <- vars, LazyMap.member var thunks]
    valueUses values = otherUses [var | GrinVarValue var <- values]
    inSequence = Map.unionWith (\_ _ -> OtherUse)
    eitherPath left right = if left == right then left else OtherUse

-- * Leaf functions

-- | Copy the body of a small leaf function into each direct call of it
-- that is not a tail call.
--
-- A leaf function calls nothing, allocates nothing, and evaluates
-- nothing: its body has only binds, cases, constants, fetches and
-- primitive calls that neither allocate nor transfer control. A call of
-- such a function that is not a tail call needs a continuation frame
-- after the CPS conversion, with every value that is live after the call,
-- and a return through it. A copy of the body needs neither. A test of a
-- few bytes that a scanning loop does for each byte is such a function,
-- such as @startsHsBlockComment@ in @aihc-cpp@: each call pushed a frame of
-- twelve words. A tail call needs no frame, so it stays a call.
--
-- The copy gets fresh names for the binders of the body. A body with more
-- than 'leafInlineSize' nodes stays a call.
inlineLeafCalls :: GrinProgram -> GrinProgram
inlineLeafCalls program
  | Map.null leaves = program
  | otherwise = program {grinFunctions = evalState (mapM inlineFunction (grinFunctions program)) (1 + maximumProgramVarUnique program)}
  where
    diverging = divergingFunctions program
    -- The leaves, as a fixpoint: a call of another leaf is allowed, and
    -- its copy is part of the copy. The size counts the copies of the
    -- leaves that a body calls.
    leaves = grow Map.empty
    grow known =
      let known' =
            Map.fromList
              [ (grinFunctionName function, (function, size))
              | function <- grinFunctions program,
                grinFunctionResultRep function /= ResultForwarded,
                leafExpr diverging (Map.keysSet known) (grinFunctionName function) (grinFunctionBody function),
                let size = leafSize known (grinFunctionBody function),
                size <= leafInlineSize
              ]
       in if Map.keysSet known' == Map.keysSet known then known' else grow known'
    inlineFunction function = do
      body <- inlineExpr (grinFunctionBody function)
      pure function {grinFunctionBody = body}
    inlineExpr expression =
      case expression of
        GrinBind vars (GrinCall rep callee arguments) body
          | Just (leaf, _) <- Map.lookup callee leaves,
            grinFunctionResultRep leaf == rep,
            length (grinFunctionParameters leaf) == length arguments -> do
              copy <- copyLeaf leafCall (Map.fromList (zip (grinFunctionParameters leaf) arguments)) (grinFunctionBody leaf)
              GrinBind vars copy <$> inlineExpr body
        GrinBind vars value body -> GrinBind vars <$> inlineExpr value <*> inlineExpr body
        GrinStoreRec bindings body -> GrinStoreRec bindings <$> inlineExpr body
        GrinCase value binder alternatives ->
          GrinCase value binder <$> traverse (\alternative -> (\rhs -> alternative {grinAltRhs = rhs}) <$> inlineExpr (grinAltRhs alternative)) alternatives
        _ -> pure expression
    -- A call of a leaf inside a copy, with the result layout of the leaf.
    leafCall rep callee arguments =
      case Map.lookup callee leaves of
        Just (leaf, _)
          | grinFunctionResultRep leaf == rep,
            length (grinFunctionParameters leaf) == length arguments ->
              Just (Map.fromList (zip (grinFunctionParameters leaf) arguments), grinFunctionBody leaf)
        _ -> Nothing

-- | The most nodes of a leaf function that 'inlineLeafCalls' copies.
leafInlineSize :: Int
leafInlineSize = 100

leafExpr :: Set FunctionName -> Set FunctionName -> FunctionName -> GrinExpr -> Bool
leafExpr diverging known self expression =
  case expression of
    GrinConstant _ -> True
    GrinBind _ value body -> leafExpr diverging known self value && leafExpr diverging known self body
    GrinCase _ _ alternatives -> all (leafExpr diverging known self . grinAltRhs) alternatives
    -- A call that never returns runs only on a failure path, such as the
    -- error of a bounds check. A call of another leaf gets a copy too.
    GrinCall _ callee _ -> Set.member callee diverging || (callee /= self && Set.member callee known)
    -- An unsafe call of a named C function is a plain C call: it cannot
    -- call Haskell, so it needs no frame.
    GrinForeignCallExpr call _ -> grinForeignCallTarget call == GrinForeignUnsafeFunction
    GrinFetch {} -> True
    GrinPrimitiveCall _ name _ -> not (primitiveAllocates name || primitiveInitializes name || controlPrimitive name)
    _ -> False
  where
    controlPrimitive name =
      name `elem` ["awaitIO#", "fork#", "newMVar#", "putMVar#", "readMVar#", "takeMVar#", "yield#", "noDuplicate#", "prompt#", "aihcControl0#", "aihcResume#", "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#", "killThread#", "raise#", "raiseIO#", "catch#"]

-- | The nodes of a leaf body, with the copies of the leaves it calls.
leafSize :: Map FunctionName (GrinFunction, Int) -> GrinExpr -> Int
leafSize known expression =
  case expression of
    GrinBind _ value body -> 1 + leafSize known value + leafSize known body
    GrinCase _ _ alternatives -> 1 + sum (map (leafSize known . grinAltRhs) alternatives)
    GrinCall _ callee _ | Just (_, size) <- Map.lookup callee known -> size
    _ -> 1

-- | A copy of a leaf body with the arguments in place of the parameters,
-- and a fresh name for each binder.
copyLeaf :: (GrinResultRep -> FunctionName -> [GrinValue] -> Maybe (Map GrinVar GrinValue, GrinExpr)) -> Map GrinVar GrinValue -> GrinExpr -> State Int GrinExpr
copyLeaf leafCall substitution expression =
  case expression of
    GrinCall rep callee operands
      | Just (inner, body) <- leafCall rep callee (map value operands) -> copyLeaf leafCall inner body
    GrinForeignCallExpr call operands -> pure (GrinForeignCallExpr call (map value operands))
    GrinConstant values -> pure (GrinConstant (map value values))
    GrinFetch tag operand -> pure (GrinFetch tag (value operand))
    GrinPrimitiveCall rep name operands -> pure (GrinPrimitiveCall rep name (map value operands))
    GrinCall rep callee operands -> pure (GrinCall rep callee (map value operands))
    GrinBind vars bound body -> do
      bound' <- copyLeaf leafCall substitution bound
      fresh <- traverse freshVar vars
      body' <- copyLeaf leafCall (Map.union (Map.fromList (zip vars (map GrinVarValue fresh))) substitution) body
      pure (GrinBind fresh bound' body')
    GrinCase scrutinee binder alternatives -> do
      binder' <- freshVar binder
      let inner = Map.insert binder (GrinVarValue binder') substitution
      alternatives' <- traverse (alternative inner) alternatives
      pure (GrinCase (value scrutinee) binder' alternatives')
    _ -> pure expression
  where
    value operand =
      case operand of
        GrinVarValue var -> Map.findWithDefault operand var substitution
        _ -> operand
    alternative inner alt = do
      binders <- traverse freshVar (grinAltBinders alt)
      rhs <- copyLeaf leafCall (Map.union (Map.fromList (zip (grinAltBinders alt) (map GrinVarValue binders))) inner) (grinAltRhs alt)
      pure alt {grinAltBinders = binders, grinAltRhs = rhs}
    freshVar var = state (\unique -> (var {grinVarUnique = unique}, unique + 1))

-- * Cases on known constructors

-- | Copy a small case on a variable into the tails of the case that binds
-- the variable, when each of those tails gives a nullary constructor. Each
-- copy then selects its alternative.
--
-- A copy of a comparison, such as @compareBytes@ of @bytestring@, gives
-- @LT@, @EQ@ or @GT@ in each of its tails, and the code after it is a case
-- on the result. Without the copies, the code tests at run time which
-- static object the result is. The lookup of a @Map ByteString@ does this
-- at each level of the tree.
--
-- The case must have at most 'knownCaseSize' nodes, and the copies at
-- most 'knownCaseCopies' nodes. The copies get fresh names for their
-- binders. A tail that fails to match stays.
distributeKnownCases :: GrinProgram -> GrinProgram
distributeKnownCases program =
  program {grinFunctions = evalState (mapM distributeFunction (grinFunctions program)) (1 + maximumProgramVarUnique program)}
  where
    nullary = Set.fromList [grinConstructorName c | c <- grinConstructors program, null (grinConstructorLayouts c)]
    distributeFunction function = do
      body <- distribute (grinFunctionBody function)
      pure function {grinFunctionBody = body}
    distribute expression =
      case expression of
        GrinBind [var] value (GrinCase (GrinVarValue scrutinee) binder alternatives)
          | scrutinee == var,
            Just tails <- constructorTails value,
            not (null tails),
            Set.notMember var (foldMap (freeExprVars . grinAltRhs) alternatives),
            all (`Set.member` nullary) tails,
            sum (map (caseSize . grinAltRhs) alternatives) <= knownCaseSize,
            length tails * sum (map (caseSize . grinAltRhs) alternatives) <= knownCaseCopies,
            all (\name -> not (null (selected name alternatives))) tails -> do
              alternatives' <- traverse (\alternative -> (\rhs -> alternative {grinAltRhs = rhs}) <$> distribute (grinAltRhs alternative)) alternatives
              mapTails (copyAlternative binder alternatives') value
        GrinBind vars value body -> GrinBind vars <$> distribute value <*> distribute body
        GrinStoreRec bindings body -> GrinStoreRec bindings <$> distribute body
        GrinStoreRecUnchecked bindings body -> GrinStoreRecUnchecked bindings <$> distribute body
        GrinIfWhnf value ready slow -> GrinIfWhnf value <$> distribute ready <*> distribute slow
        GrinCase value binder alternatives ->
          GrinCase value binder <$> traverse (\alternative -> (\rhs -> alternative {grinAltRhs = rhs}) <$> distribute (grinAltRhs alternative)) alternatives
        _ -> pure expression
    -- The constructor of each tail, when each tail gives a static object
    -- or fails to match.
    constructorTails expression =
      case expression of
        GrinConstant [GrinGlobalValue name] -> Just [name]
        GrinBind _ _ body -> constructorTails body
        GrinCase _ _ alternatives
          | isMatchFailure expression -> Just []
          | otherwise -> concat <$> traverse (constructorTails . grinAltRhs) alternatives
        _ | isMatchFailure expression -> Just []
        _ -> Nothing
    selected name alternatives =
      List.find (\alternative -> case grinAltCon alternative of GrinDataAlt candidate _ -> candidate == name; _ -> False) alternatives
        <|> List.find ((== GrinDefaultAlt) . grinAltCon) alternatives
    copyAlternative binder alternatives value =
      case value of
        GrinGlobalValue name
          | Just alternative <- selected name alternatives -> do
              binder' <- freshGrinVar binder
              rhs <- renameBody (Map.singleton binder binder') (grinAltRhs alternative)
              pure (GrinBind [binder'] (GrinConstant [value]) rhs)
        _ -> pure (GrinConstant [value])
    mapTails copy expression =
      case expression of
        GrinConstant [value] -> copy value
        GrinBind vars value body -> GrinBind vars value <$> mapTails copy body
        GrinCase value binder alternatives
          | isMatchFailure expression -> pure expression
          | otherwise -> GrinCase value binder <$> traverse (\alternative -> (\rhs -> alternative {grinAltRhs = rhs}) <$> mapTails copy (grinAltRhs alternative)) alternatives
        _ -> pure expression

-- | The most nodes of a case that 'distributeKnownCases' copies.
knownCaseSize :: Int
knownCaseSize = 24

-- | The most nodes of all copies of one case.
knownCaseCopies :: Int
knownCaseCopies = 160

-- | The nodes of an expression.
caseSize :: GrinExpr -> Int
caseSize expression =
  case expression of
    GrinBind _ value body -> 1 + caseSize value + caseSize body
    GrinCase _ _ alternatives -> 1 + sum (map (caseSize . grinAltRhs) alternatives)
    GrinIfWhnf _ ready slow -> 1 + caseSize ready + caseSize slow
    GrinStoreRec bindings body -> length bindings + caseSize body
    GrinStoreRecUnchecked bindings body -> length bindings + caseSize body
    _ -> 1

-- | A copy of a body with a fresh name for each binder, and the given
-- names in place of the free variables that the map names.
renameBody :: Map GrinVar GrinVar -> GrinExpr -> State Int GrinExpr
renameBody names expression =
  case expression of
    GrinBind vars value body -> do
      value' <- renameBody names value
      fresh <- traverse freshGrinVar vars
      GrinBind fresh value' <$> renameBody (bindAll vars fresh) body
    GrinStoreRec bindings body -> do
      (bindings', body') <- recursive bindings body
      pure (GrinStoreRec bindings' body')
    GrinStoreRecUnchecked bindings body -> do
      (bindings', body') <- recursive bindings body
      pure (GrinStoreRecUnchecked bindings' body')
    GrinIfWhnf value ready slow -> GrinIfWhnf (renameValue names value) <$> renameBody names ready <*> renameBody names slow
    GrinCase value binder alternatives -> do
      binder' <- freshGrinVar binder
      let inner = Map.insert binder binder' names
      alternatives' <- traverse (alternative inner) alternatives
      pure (GrinCase (renameValue names value) binder' alternatives')
    _ -> pure (substituteExpr names expression)
  where
    bindAll vars fresh = Map.union (Map.fromList (zip vars fresh)) names
    recursive bindings body = do
      fresh <- traverse (freshGrinVar . fst) bindings
      let inner = bindAll (map fst bindings) fresh
      body' <- renameBody inner body
      pure ([(var, node {grinNodeFields = map (renameValue inner) (grinNodeFields node)}) | (var, (_, node)) <- zip fresh bindings], body')
    alternative inner alt = do
      binders <- traverse freshGrinVar (grinAltBinders alt)
      rhs <- renameBody (Map.union (Map.fromList (zip (grinAltBinders alt) binders)) inner) (grinAltRhs alt)
      pure alt {grinAltBinders = binders, grinAltRhs = rhs}

renameValue :: Map GrinVar GrinVar -> GrinValue -> GrinValue
renameValue names value =
  case value of
    GrinVarValue var -> GrinVarValue (Map.findWithDefault var var names)
    _ -> value

freshGrinVar :: GrinVar -> State Int GrinVar
freshGrinVar var = state (\unique -> (var {grinVarUnique = unique}, unique + 1))
