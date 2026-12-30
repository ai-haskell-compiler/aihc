{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | Arity analysis and eta expansion for System FC.
--
-- A top-level value whose body is not a lambda is a CAF: the backend gives
-- it a thunk, and every use enters that thunk. That is right for a shared
-- result and wrong for a function, and in System FC the two are easy to
-- confuse, because a newtype hides the arrow. @IO@ is the case that
-- matters:
--
-- > val writeOk :: IO Int
-- >  = let length = I# 3# in thenIO (hPutBuf stdout "ok\n" length) (...)
--
-- @IO a@ is a newtype of @State# RealWorld -> (# State# RealWorld, a #)@,
-- so this value is a function of one argument wearing a coercion. This
-- pass finds that out and eta expands the body to
--
-- > val writeOk :: IO Int
-- >  = (λ(s : State# RealWorld). (let length = ... in thenIO ...) ▷ co s)
-- >      ▷ sym co
--
-- which the GRIN lowering compiles to a function, not a thunk.
--
-- == The analysis
--
-- The arity of a body is /not/ read off its type. @typeArity@ says how
-- many arrows the type can expose, and that is only a ceiling: it says
-- what an expansion is able to do, never what it is allowed to do. Taking
-- it as the answer would eta expand
--
-- > f = λa. let expensive = ... in λb. ...
--
-- to two arguments and recompute @expensive@ on every call, where before
-- a partial application @f x@ shared it.
--
-- So the arity comes from 'arityType', which walks the body and returns
-- one entry per lambda it could expose, each carrying
--
--   * the 'Cost' of the work that would have to move inside that lambda,
--     and
--   * whether the lambda is 'OneShot'.
--
-- 'safeArity' then cuts the list at the first lambda that is both
-- preceded by expensive work and not one-shot. Cheap work may always move
-- inward; expensive work may move under a one-shot lambda, because a
-- one-shot lambda is entered at most once per closure, so nothing is
-- repeated. A lambda over @State# RealWorld@ is taken to be one-shot --
-- GHC's state hack, which is what makes @IO@ code expand at all.
--
-- This mirrors @GHC.Core.Opt.Arity@: 'arityType', 'arityLam', 'arityApp',
-- 'floatIn', 'addWork' and 'trimArityType' are the same functions under the
-- same names, and 'safeArity' is @safeArityType@ there. What is missing
-- here is divergence: GHC tracks a bottoming body so that @λx. error
-- "..."@ gets the arity of its type, and it needs @Note [State hack and
-- bottoming functions]@ to stop that looping. This pass never claims arity
-- from a diverging body, which costs some expansion and needs no such
-- guard.
--
-- Casts are transparent to the analysis, exactly as in GHC, because a
-- coercion has no run-time content: it is the whole reason
-- @thenIO :: IO a -> IO b -> IO b@, whose body is @λx. λy. (λs. ...) ▷ co@,
-- has arity three rather than two.
module Aihc.Fc.Arity
  ( etaExpandProgram,
    EtaReport (..),
  )
where

import Aihc.Fc.Diverge (Diverging, diverges, divergingValues)
import Aihc.Fc.Fold (isCheapPrimitive)
import Aihc.Fc.FullLaziness (sharedAtTop)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf
  ( TypeEnv (..),
    coercionEndpoints,
    evaluateTypeEnv,
    exprType,
    extendBinder,
    matchRepresentationalAxiom,
    reducedTypeHead,
    substType,
    typeEnvFromProgram,
    typeHead,
    typesEqual,
    viewForAll,
    viewForAllUnreduced,
    viewFun,
  )
import Aihc.Fc.Views (exprMentionsAny, exprValueNames)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Aihc.Util.Parallel (parallelMap)
import Control.DeepSeq (NFData (..))
import Control.Monad.Trans.State.Strict (State, get, put, runState)
import Data.Either (rights)
import Data.Foldable (fold)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | What eta expansion did to a program.
data EtaReport = EtaReport
  { -- | Top-level values that gained a lambda.
    reportExpandedValues :: !Int,
    -- | Local bindings and arguments that gained a lambda.
    reportExpandedLocals :: !Int,
    -- | Value lambdas added across those values and bindings.
    reportAddedLambdas :: !Int
  }
  deriving (Eq, Show)

instance NFData EtaReport where
  rnf report = report `seq` ()

addEtaReports :: EtaReport -> EtaReport -> EtaReport
addEtaReports (EtaReport values locals lambdas) (EtaReport values' locals' lambdas') =
  EtaReport (values + values') (locals + locals') (lambdas + lambdas')

-- * Arity types

-- | Whether the work that would move under a lambda is worth repeating.
data Cost = IsCheap | IsExpensive
  deriving (Eq, Show)

addCost :: Cost -> Cost -> Cost
addCost IsCheap IsCheap = IsCheap
addCost _ _ = IsExpensive

-- | Whether a lambda is entered at most once per closure.
data OneShot = OneShot | NotOneShot
  deriving (Eq, Show)

-- | A lambda the body could expose: the cost of the work that would move
-- inside it, and its one-shot-ness.
type LamInfo = (Cost, OneShot)

-- | One entry per lambda the expression could be expanded to, outermost
-- first. This is GHC's @ArityType@ without its @Divergence@.
newtype ArityType = AT [LamInfo]
  deriving (Eq, Show)

topArityType :: ArityType
topArityType = AT []

-- | Add a lambda to the front. Its own cost is cheap: a lambda does no
-- work. Its one-shot-ness comes from the binder.
arityLam :: Env -> Binder -> ArityType -> ArityType
arityLam env binder (AT lams) = AT ((IsCheap, oneShotBinder env binder) : lams)

-- | Knock a lambda off for an argument, charging the argument's cost to
-- the lambda beneath it. Applying @f@ to an argument is a let for the
-- arity of the result.
arityApp :: ArityType -> Cost -> ArityType
arityApp (AT ((cost, _) : lams)) argumentCost = floatIn (addCost cost argumentCost) (AT lams)
arityApp at _ = at

-- | The arity of @let x = e in b@, given the cost of @e@ and the arity of
-- @b@: the cost lands on the outermost lambda, which is the one @e@ would
-- have to move under.
floatIn :: Cost -> ArityType -> ArityType
floatIn cost at@(AT lams) =
  case lams of
    [] -> at
    (IsExpensive, _) : _ -> at
    (_, oneShot) : rest -> AT ((cost, oneShot) : rest)

-- | Charge work to the outermost lambda, for a scrutinee that has to be
-- evaluated where it is.
addWork :: ArityType -> ArityType
addWork at@(AT lams) =
  case lams of
    [] -> at
    (_, oneShot) : rest -> AT ((IsExpensive, oneShot) : rest)

-- | The arity of a case: what every alternative agrees on.
andArityType :: ArityType -> ArityType -> ArityType
andArityType (AT left) (AT right) = AT (zipWith both left right)
  where
    both (leftCost, leftOneShot) (rightCost, rightOneShot) =
      (addCost leftCost rightCost, andOneShot leftOneShot rightOneShot)
    andOneShot OneShot OneShot = OneShot
    andOneShot _ _ = NotOneShot

-- | The arity this type says the body has: the lambdas up to the first
-- one that would repeat expensive work.
safeArity :: ArityType -> Int
safeArity (AT lams) = go 0 IsCheap lams
  where
    go arity _ [] = arity
    go arity before ((cost, oneShot) : rest) =
      case (addCost before cost, oneShot) of
        (IsExpensive, NotOneShot) -> arity
        (combined, _) -> go (arity + 1) combined rest

-- * The environment

data Env = Env
  { envTypes :: !TypeEnv,
    -- | The arity type of every name in scope that has one. A name that
    -- is absent is used at arity zero, which is always sound.
    envSigs :: !(Map Name ArityType),
    -- | The representational axioms that unfold a newtype, by the type
    -- constructor at the head of their left-hand side.
    envNewtypes :: !(Map Name [AxiomDecl]),
    -- | The top-level values whose result closures are each applied at
    -- most once. See 'oneShotResults'.
    envOneShotResults :: !(Set Name),
    -- | The local functions whose result closures are each applied at
    -- most once, with the top-level value that they are in. See
    -- 'oneShotResults'.
    envOneShotLocals :: !(Set (Name, Name)),
    -- | The top-level value that the pass expands.
    envOwner :: !(Maybe Name),
    -- | The top-level values that diverge. An alternative that diverges
    -- does not limit the arity of a case.
    envDiverging :: !Diverging
  }

-- | Evaluate each arity type of the map. An arity type is a lazy list,
-- and the arity type of a value can refer to those of other values.
evaluateArityTypes :: Map Name ArityType -> ()
evaluateArityTypes = Map.foldr (\(AT lams) rest -> foldr (\(cost, oneShot) inner -> cost `seq` oneShot `seq` inner) () lams `seq` rest) ()

extendSig :: Env -> Name -> ArityType -> Env
extendSig env name at = env {envSigs = Map.insert name at (envSigs env)}

-- | Forget what a shadowing binder hides.
shadow :: Env -> Name -> Env
shadow env name = env {envSigs = Map.delete name (envSigs env)}

extendType :: Env -> Binder -> Env
extendType env binder = env {envTypes = extendBinder (envTypes env) binder}

newtypeAxioms :: TypeEnv -> Map Name [AxiomDecl]
newtypeAxioms types =
  Map.fromListWith
    (<>)
    [ (head', [declaration])
    | declaration <- Map.elems (teAxioms types),
      axiomRole declaration == Representational,
      Just head' <- [typeHead (axiomLeft declaration)]
    ]

-- | The coercion that unfolds a newtype at this type, and the type it
-- reveals. The coercion runs from the type to its representation.
unfoldNewtype :: Env -> Set Name -> Type -> Maybe (Coercion, Type)
unfoldNewtype env unfolded ty = do
  head' <- reducedTypeHead (envTypes env) ty
  listToMaybe
    [ (CoAxiom (axiomName declaration) arguments, right)
    | declaration <- Map.findWithDefault [] head' (envNewtypes env),
      -- A recursive newtype would unfold for ever. One pass through an
      -- axiom is all any expansion needs.
      axiomName declaration `Set.notMember` unfolded,
      Just (arguments, right) <- [matchRepresentationalAxiom (envTypes env) declaration ty]
    ]

-- | GHC's state hack: a lambda over a state token is taken to be entered
-- at most once, so work may move under it. This is what lets an @IO@
-- action eta expand past a @let@ that is not cheap.
oneShotType :: Env -> Type -> OneShot
oneShotType env ty =
  case reducedTypeHead (envTypes env) ty of
    Just name | nameText name == "State#" -> OneShot
    _ -> NotOneShot

oneShotBinder :: Env -> Binder -> OneShot
oneShotBinder env = oneShotType env . binderType

-- | The one-shot-ness of each arrow a type can expose, looking through
-- foralls and newtypes. Its length is GHC's @typeArity@: a ceiling on
-- what eta expansion can reach, never a reason to expand.
typeOneShots :: Env -> Type -> [OneShot]
typeOneShots = go Set.empty
  where
    -- A family reduction in the body reads the kinds of the quantified
    -- variables, so each binder goes into the environment.
    go unfolded env ty =
      case viewForAllUnreduced (envTypes env) ty of
        Just (binder, body) -> go unfolded (extendType env binder) body
        Nothing ->
          case viewFun (envTypes env) ty of
            Just (_, _, argument, result) -> oneShotType env argument : go unfolded env result
            Nothing ->
              case unfoldNewtype env unfolded ty of
                Just (CoAxiom name _, right) -> go (Set.insert name unfolded) env right
                _ -> []

typeArity :: Env -> Type -> Int
typeArity env = length . typeOneShots env

-- | Whether a type exposes more arrows than the given number.
typeArityExceeds :: Env -> Type -> Int -> Bool
typeArityExceeds env ty count = not (null (drop count (typeOneShots env ty)))

-- * The analysis

arityType :: Env -> Expr -> ArityType
arityType env expr =
  case expr of
    ExVar name -> fromMaybe topArityType (Map.lookup name (envSigs env))
    ExLit {} -> topArityType
    ExAbsurd {} -> topArityType
    ExCoercion {} -> topArityType
    ExForeignCall {} -> topArityType
    -- A newtype dictionary is a dictionary, as a constructor application
    -- is, and its method is not expanded into it. Otherwise a call in the
    -- method becomes saturated, and the inliner copies its callee into
    -- each dictionary.
    ExCast _ (CoSym (CoAxiom axiom _))
      | "$ax$Dict$" `T.isPrefixOf` nameText axiom -> topArityType
    -- A coercion has no run-time content, so it hides no lambda.
    ExCast body _ -> arityType env body
    -- A package is its payload at run time. The type of the binder that
    -- holds the package trims the result.
    ExPack _ _ body -> arityType env body
    ExTyApp function _ -> arityType env function
    ExApp function argument -> arityApp (arityType env function) (exprCost env argument)
    ExLam binder body -> arityLam env binder (arityType (shadow env (binderName binder)) body)
    ExTyLam binder body -> arityType (extendType env binder) body
    ExLet bind body ->
      floatIn
        (exprCost env (bindRhs bind))
        (arityType (extendSig env (binderName (bindBinder bind)) (arityType env (bindRhs bind))) body)
    ExUnpack typeBinder binder package body ->
      floatIn
        (exprCost env package)
        (arityType (extendSig (extendType env typeBinder) (binderName binder) (arityType env package)) body)
    -- A local group has the arities that 'recursiveArities' finds, as
    -- 'expandLocals' gives it. The manifest arities are too low when a
    -- member calls an enclosing group, as a nested loop does:
    --
    -- > liner y = let columner x = ... liner (y + 1) ... in columner 0
    --
    -- With the manifest arity of 'columner', 'liner' gets no lambda for
    -- the state token, and then 'columner' does not get one either.
    ExRec binds body ->
      floatIn
        (List.foldl' addCost IsCheap (map (exprCost env . bindRhs) binds))
        (arityType (recArities env binds) body)
    ExCase scrutinee binder (NE.toList -> alternatives) ->
      case alternatives of
        [] -> topArityType
        first : rest ->
          let inner = foldl' (\current named -> shadow current (binderName named)) env binder
              alternativeEnv alternative =
                List.foldl' shadow (List.foldl' bindTerm (List.foldl' extendType inner (altTypeBinders alternative)) (altBinders alternative)) (map binderName (altBinders alternative))
              alternativeArity alternative = arityType (alternativeEnv alternative) (altRhs alternative)
              -- An alternative that diverges takes any number of
              -- arguments, as GHC's bottoming arity type does. An
              -- expansion makes it a lambda that diverges when it is
              -- applied.
              returning alternative = not (diverges (envTypes (alternativeEnv alternative)) (envDiverging env) (altRhs alternative))
              alternativesArity = case filter returning alternatives of
                [] -> List.foldl' andArityType (alternativeArity first) (map alternativeArity rest)
                kept : others -> List.foldl' andArityType (alternativeArity kept) (map alternativeArity others)
           in -- A scrutinee that is not cheap has to be evaluated where it
              -- stands, so its work would be repeated by an expansion.
              if isCheap env scrutinee then alternativesArity else addWork alternativesArity

exprCost :: Env -> Expr -> Cost
exprCost env expr = if isCheap env expr then IsCheap else IsExpensive

-- | An expression that does no work when it is evaluated: a literal, a
-- variable, a lambda, a constructor or partial application of cheap
-- arguments, a cheap primitive call on cheap arguments, or a case or let
-- made of cheap parts. This is GHC's
-- @exprIsCheap@.
--
-- A case on a cheap scrutinee whose alternatives are all cheap does no
-- more than choose between them, so
--
-- > case name of { Nothing -> id; Just file -> showString file }
--
-- may move under a lambda: a call then chooses again, which is not work
-- that a partial application shared.
--
-- A closed computation that the full laziness pass moves to a shared
-- thunk is cheap too. That pass runs after each eta expansion of a plan,
-- so the expansion does not repeat the work. A string literal is such a
-- computation, for example in the call stack that a call gives:
--
-- > PushCallStack (unpackLatin1From "tcExprAp"# 0#) loc stack
isCheap :: Env -> Expr -> Bool
isCheap env expr =
  case expr of
    ExLit {} -> True
    ExVar {} -> True
    ExCoercion {} -> True
    ExLam {} -> True
    ExTyLam _ body -> isCheap env body
    ExCast body _ -> isCheap env body
    ExPack _ _ body -> isCheap env body
    ExTyApp body _ -> isCheap env body
    ExApp {} ->
      case collectSpine expr of
        (ExVar name, arguments)
          | nameSort name == SortDataConstructor -> all cheapArgument arguments
          | otherwise ->
              let AT lams = fromMaybe topArityType (Map.lookup name (envSigs env))
               in (length [() | Right _ <- arguments] < length lams && all cheapArgument arguments) || sharedAtTop (envTypes env) expr
        _ -> sharedAtTop (envTypes env) expr
    -- A primitive call that does one machine operation on cheap
    -- arguments costs no more to repeat than to share.
    ExForeignCall call [] arguments ->
      foreignCallConvention call == Prim
        && isCheapPrimitive (nameText (foreignCallName call))
        && all (isCheap env) arguments
    ExLet bind body ->
      isCheap env (bindRhs bind)
        && isCheap (extendSig env (binderName (bindBinder bind)) (arityType env (bindRhs bind))) body
    ExUnpack typeBinder binder package body ->
      isCheap env package
        && isCheap (extendSig (extendType env typeBinder) (binderName binder) (arityType env package)) body
    ExRec binds body ->
      let inner = recSigs env binds
       in all (isCheap inner . bindRhs) binds && isCheap inner body
    ExCase scrutinee binder (NE.toList -> alternatives) ->
      isCheap env scrutinee && all cheapAlternative alternatives
      where
        inner = foldl' (\current named -> shadow current (binderName named)) env binder
        cheapAlternative alternative =
          isCheap
            (List.foldl' shadow (List.foldl' bindTerm (List.foldl' extendType inner (altTypeBinders alternative)) (altBinders alternative)) (map binderName (altBinders alternative)))
            (altRhs alternative)
    _ -> False
  where
    cheapArgument = either (const True) (isCheap env)

type Arg = Either Type Expr

collectSpine :: Expr -> (Expr, [Arg])
collectSpine = go []
  where
    go arguments expr =
      case expr of
        ExApp function argument -> go (Right argument : arguments) function
        ExTyApp function argument -> go (Left argument : arguments) function
        _ -> (expr, arguments)

-- | The environment inside a recursive group. Each binding is taken at the
-- arity its lambdas already show. That is always sound, and it lets a body
-- such as
--
-- > lookup k = rec { look = λm. ... } in look
--
-- show the lambda of @look@, so that @lookup@ expands to two arguments.
recSigs :: Env -> [Bind] -> Env
recSigs env binds =
  List.foldl'
    (\current bind -> extendSig current (binderName (bindBinder bind)) (manifestArityType inner (bindRhs bind)))
    inner
    binds
  where
    inner = List.foldl' shadow env (map (binderName . bindBinder) binds)

-- | Bring a local recursive group into scope with the arities that
-- 'recursiveArities' finds for its members.
recArities :: Env -> [Bind] -> Env
recArities env binds =
  List.foldl' (\current (name, at) -> extendSig current name at) recursive (Map.toList (recursiveArities recursive binds))
  where
    recursive = List.foldl' bindTerm env (map bindBinder binds)

-- | The lambdas a body already has at the top, through type lambdas and
-- casts. This is what an expansion has to beat.
manifestArityType :: Env -> Expr -> ArityType
manifestArityType env expr =
  case expr of
    ExLam binder body -> arityLam env binder (manifestArityType env body)
    ExTyLam binder body -> manifestArityType (extendType env binder) body
    ExCast body _ -> manifestArityType env body
    _ -> topArityType

manifestArity :: Env -> Expr -> Int
manifestArity env expr = let AT lams = manifestArityType env expr in length lams

-- * One-shot results

-- | The arity type of a top-level value, with the lambdas after its
-- manifest lambdas one-shot when the value is in 'envOneShotResults'.
oneShotResult :: Env -> Name -> Expr -> ArityType -> ArityType
oneShotResult env name body
  | Set.member name (envOneShotResults env) = oneShotAfterManifest env body
  | otherwise = id

-- | The arity type of a local function, with the lambdas after its
-- manifest lambdas one-shot when the function is in 'envOneShotLocals'.
oneShotLocal :: Env -> Name -> Expr -> ArityType -> ArityType
oneShotLocal env name body
  | Just owner <- envOwner env,
    Set.member (owner, name) (envOneShotLocals env) =
      oneShotAfterManifest env body
  | otherwise = id

-- | Make each lambda after the manifest lambdas of a body one-shot.
oneShotAfterManifest :: Env -> Expr -> ArityType -> ArityType
oneShotAfterManifest env body (AT lams) =
  let (manifest, result) = splitAt (manifestArity env body) lams
   in AT (manifest <> [(cost, OneShot) | (cost, _) <- result])

-- | How often a path runs an expression: zero times, once, or more.
data Count = Zero | One | Many
  deriving (Eq, Ord, Show)

addCount :: Count -> Count -> Count
addCount Zero count = count
addCount count Zero = count
addCount _ _ = Many

-- | The two versions of the body of a candidate. In the one-shot version,
-- the result lambdas are one-shot. The shared version is the body as it
-- is. A value that is not a candidate has the shared version only.
data Version = OnceVersion | SharedVersion
  deriving (Eq, Ord, Show)

-- | A version of the body of a top-level value.
type Body = (Name, Version)

-- | A fact that the analysis assumes until an occurrence breaks it. A body
-- calls the one-shot version of a candidate, a local function in a body
-- has one-shot results, or a value parameter of a version of a top-level
-- function applies each value that it gets at most once, for values that
-- need that number of arguments before their result. The result of a
-- body is a position only, and no occurrence breaks it.
data OneShotKey
  = UsesOnce !Body !Name
  | LocalValue !Body !Name
  | Parameter !Body !Int !Int
  | BodyResult !Body
  deriving (Eq, Ord, Show)

-- | The body that a key is about.
keyBody :: OneShotKey -> Body
keyBody key =
  case key of
    UsesOnce body _ -> body
    LocalValue body _ -> body
    Parameter body _ _ -> body
    BodyResult body -> body

-- | Where an expression stands. In the tail of a value of the set, a
-- lambda is a lambda of the result of that value.
data Position = Tail !OneShotKey | Applied | Inner
  deriving (Eq, Show)

-- | The values whose result closures are each applied at most once, the
-- call arity of GHC in a small form. Such a value takes its manifest
-- lambdas and returns a function, often under the cast of a newtype, as a
-- value of a state monad does:
--
-- > tcExpr = λd x y. let loc = getSLoc y in (λs. ...) ▷ sym co
--
-- The work before the result lambda is not cheap, so 'safeArity' stops at
-- that lambda: an expansion would repeat the work at each application of
-- one closure. When each closure is applied once, there is nothing to
-- repeat, and the lambda is one-shot.
--
-- A top-level value is a candidate when it is not a root, no rule names
-- it, and its type shows more arrows than its manifest lambdas. A local
-- function, a let of a lambda in the body of a top-level value, is a
-- candidate when its type shows more arrows than its lambdas. A candidate
-- is in the set when each occurrence of it
--
-- * takes more arguments than its manifest lambdas, so the closure is
--   applied at once,
-- * takes at most its manifest arguments in the tail of a value of the
--   set, which returns the closure to a caller that applies it once,
-- * takes its manifest arguments as the right-hand side of a let whose
--   binder each path applies at most once,
-- * takes fewer arguments as the right-hand side of a let, and each
--   occurrence of the binder of the let is such an occurrence with the
--   arguments that are missing,
-- * takes fewer arguments as an argument of a top-level function whose
--   parameter at that position is in the set for the arguments that are
--   missing, or
-- * takes its manifest arguments as an argument of a call of a top-level
--   function with its manifest arguments, whose parameter at that position
--   is in the set for no missing arguments.
--
-- A parameter is in the set when each occurrence of it in the body of its
-- function is such an occurrence, for a value that needs that number of
-- arguments. Thus @mapM (tcExpr d) xs@ keeps @tcExpr@ in the set when
-- @mapM@ applies each closure that its function gives once. A parameter
-- for no missing arguments gets a closure, and is in the set when each
-- path of the body applies it at most once. A lambda that a top-level
-- function gets is a value for its lambdas, and its body is in the tail
-- of the parameter.
--
-- The right-hand side of a let whose binder each path of the body applies
-- at most once is in such a tail too. A path that returns the binder in
-- the tail of a value of the set applies it, because the caller applies
-- that result at most once. The scrutinee of a case of one default
-- alternative whose binder the alternative applies at most once is in
-- such a tail too: the strict let of a closure.
--
-- A use under a lambda counts as many uses, unless the lambda is a result
-- lambda of a value of the set, or the body of a join point: a lambda in a
-- let that the body only calls in its tail. A join point that each call
-- gives more arguments than its lambdas, as a pattern match failure
-- continuation in a state monad gets them, applies the result of its body
-- at once. The set is the greatest one with these properties. It starts
-- with every candidate and drops each value with another occurrence until
-- nothing changes.
--
-- An occurrence that the set does not accept does not take the value out
-- of the set for every caller. Each candidate has two versions of its
-- body: a one-shot version, whose result lambdas are one-shot, and the
-- shared version, which keeps all work shared. Each body calls the
-- one-shot version of a candidate when the set accepts each occurrence of
-- the candidate in that body, and the shared version otherwise. Thus the
-- methods in a dictionary and the calls that a function gives to an
-- unknown function use the shared version, and the other calls use the
-- one-shot version. The two versions of a body choose their callees apart,
-- because only in the one-shot version is the tail a result tail.
--
-- A candidate gets a copy only when the program reaches both versions.
-- When it reaches only the one-shot version, that version takes the place
-- of the value. The result is the program, the values whose result
-- lambdas are one-shot, the local functions with one-shot results, with
-- the name of their top-level value, and the name of each copy.
oneShotResults :: Env -> Set Name -> [Decl] -> ([Decl], Set Name, Set (Name, Name), [(Name, Name)])
oneShotResults env roots decls = finish fixpoint
  where
    values = [declaration | DeclVal declaration <- decls]
    bodies = Map.fromList [(valName declaration, valBody declaration) | declaration <- values]
    -- The values that each body names. More than one step reads these sets.
    references = LazyMap.map valueReferences bodies
    referencesOf name = Map.findWithDefault Set.empty name references
    arities = Map.fromList [(valName declaration, manifestArity env (valBody declaration)) | declaration <- values]
    ruled = foldMap (\rule -> valueReferences (ruleLhs rule) <> valueReferences (ruleRhs rule)) [rule | DeclRule rule <- decls]
    candidates =
      Set.fromList
        [ name
        | declaration <- values,
          let name = valName declaration,
          Set.notMember name roots,
          Set.notMember name ruled,
          typeArityExceeds env (valType declaration) (Map.findWithDefault 0 name arities)
        ]
    versions name = if Set.member name candidates then [OnceVersion, SharedVersion] else [SharedVersion]
    allBodies = [((valName declaration, version), valBody declaration) | declaration <- values, version <- versions (valName declaration)]
    -- Each round walks the versions of the bodies, then each parameter
    -- that a walk asks about, and drops each key with an occurrence that
    -- it does not accept. A key that is not dropped is assumed to hold.
    --
    -- A walk reads only the keys of its own body, and the parameter keys
    -- of the top-level values that its body names. Thus a round walks a
    -- body again only when the round before dropped such a key. The other
    -- bodies keep the result of their last walk.
    fixpoint = rounds Set.empty Map.empty Map.empty
    rounds rejected bodyWalks parameterWalks =
      let bodyWalks' = Map.fromList [(body, walkBody rejected bodyWalks body expr) | (body, expr) <- allBodies]
          (violations, asked) = fold bodyWalks'
          (parameterViolations, parameterWalks') = parameters rejected parameterWalks Set.empty Map.empty asked
          dropped = Set.difference (violations <> parameterViolations) rejected
          stale = staleNames dropped
          fresh = Map.filterWithKey (\(name, _) _ -> Set.notMember name stale)
       in if Set.null dropped
            then rejected
            else rounds (rejected <> dropped) (fresh bodyWalks') (Map.filterWithKey (\key _ -> Set.notMember (fst (keyBody key)) stale) parameterWalks')
    walkBody rejected walks body expr =
      case Map.lookup body walks of
        Just result -> result
        Nothing -> occurrenceViolations env arities candidates rejected body Nothing expr
    -- The walks of the parameters that the bodies ask about, and of the
    -- parameters that these walks ask about. A parameter keeps the result
    -- of its last walk as a body does.
    parameters rejected walks walked done pending =
      case Set.minView (Set.difference (Set.filter (`Set.notMember` rejected) pending) walked) of
        Nothing -> (Set.empty, done)
        Just (key@(Parameter body@(function, _) position needed), _) ->
          let walked' = Set.insert key walked
              result@(violations, asked) =
                case Map.lookup key walks of
                  Just found -> found
                  Nothing -> maybe (Set.empty, Set.empty) (occurrenceViolations env arities candidates rejected body (Just (position, needed))) (Map.lookup function bodies)
              (more, done') = parameters rejected walks walked' (Map.insert key result done) (Set.union (Set.delete key pending) asked)
           in (violations <> more, done')
        Just (key, _) -> parameters rejected walks (Set.insert key walked) done (Set.delete key pending)
    -- The values whose walks can read one of the given keys: the value of
    -- the key, and for a parameter key also each value that names the
    -- function of the parameter.
    staleNames keys =
      Set.map (fst . keyBody) keys
        <> Set.unions [Map.findWithDefault Set.empty function users | Parameter (function, _) _ _ <- Set.toList keys]
    users = Map.fromListWith Set.union [(callee, Set.singleton name) | (name, named) <- Map.toList references, callee <- Set.toList named, Map.member callee bodies]
    -- A large value that would need a copy is shared at each call
    -- instead. The shared version is right for every caller.
    copyable name = maybe False (withinNodes maxCopySize) (Map.lookup name bodies)
    finish rejected = finishWith rejected Set.empty
    finishWith rejected shared =
      let -- The version of a candidate that a body calls.
          calledVersion body name
            | Set.member name candidates && Set.notMember name shared && Set.notMember (UsesOnce body name) rejected = OnceVersion
            | otherwise = SharedVersion
          callees body@(name, _) = [(callee, calledVersion body callee) | callee <- Set.toList (Set.intersection candidates (referencesOf name))]
          reach seen [] = seen
          reach seen (body : rest)
            | Set.member body seen = reach seen rest
            | otherwise = reach (Set.insert body seen) (callees body <> rest)
          reached = reach Set.empty [(valName declaration, SharedVersion) | declaration <- values, Set.notMember (valName declaration) candidates]
          bothReached = Set.filter (\name -> Set.member (name, OnceVersion) reached && Set.member (name, SharedVersion) reached) candidates
          copied = Set.filter copyable bothReached
          tooLarge = Set.difference bothReached copied
          taken = Map.keysSet bodies
          copyNames = snd (List.mapAccumL (\used name -> let fresh = freshCopyName used name in (Set.insert fresh used, (name, fresh))) taken (Set.toList copied))
          copyName name = Map.findWithDefault name name (Map.fromList copyNames)
          -- The name that a body uses for a candidate.
          calledName body name = case calledVersion body name of
            OnceVersion -> copyName name
            SharedVersion -> name
          rename body@(name, _) = renameValues (Map.fromList [(callee, called) | callee <- Set.toList (Set.intersection candidates (referencesOf name)), let called = calledName body callee, called /= callee])
          -- The version that takes the name of the value.
          ownVersion name
            | Set.member name candidates,
              Set.member (name, OnceVersion) reached,
              Set.notMember (name, SharedVersion) reached =
                OnceVersion
            | otherwise = SharedVersion
          emit decl = case decl of
            DeclVal declaration ->
              let name = valName declaration
                  own = (name, ownVersion name)
                  this = DeclVal declaration {valBody = rename own (valBody declaration)}
                  copy = DeclVal declaration {valName = copyName name, valVis = Private, valBody = rename (name, OnceVersion) (valBody declaration)}
               in if Set.member name copied then [this, copy] else [this]
            _ -> [decl]
          -- Each emitted body, with the name it has.
          emitted =
            [((name, ownVersion name), name) | declaration <- values, let name = valName declaration]
              <> [((name, OnceVersion), copyName name) | name <- Set.toList copied]
          oneShotValues = Set.fromList [emittedName | ((_, OnceVersion), emittedName) <- emitted]
          oneShotLocals =
            Set.fromList
              [ (emittedName, local)
              | (body@(name, _), emittedName) <- emitted,
                (_, local) <- localCandidates env name (Map.findWithDefault (ExVar name) name bodies),
                Set.notMember (LocalValue body local) rejected
              ]
       in if Set.null tooLarge
            then (concatMap emit decls, oneShotValues, oneShotLocals, copyNames)
            else finishWith rejected (shared <> tooLarge)

-- | The largest value that gets a one-shot copy, in expression nodes. A
-- larger copy grows the program and saves little: the one-shot version of
-- a large function is often a long chain of steps that run once per call
-- anyway.
maxCopySize :: Int
maxCopySize = 600

-- | Whether an expression has at most a number of nodes. The count stops
-- at the limit, so a large body costs no more than a small one.
withinNodes :: Int -> Expr -> Bool
withinNodes limit expr = go limit [expr] >= 0
  where
    go budget pending
      | budget < 0 = budget
      | otherwise = case pending of
          [] -> budget
          current : rest -> go (budget - 1) (children current <> rest)
    children current =
      case current of
        ExApp function argument -> [function, argument]
        ExTyApp function _ -> [function]
        ExLam _ inner -> [inner]
        ExTyLam _ inner -> [inner]
        ExLet bind inner -> [bindRhs bind, inner]
        ExUnpack _ _ package inner -> [package, inner]
        ExRec binds inner -> inner : map bindRhs binds
        ExCase scrutinee _ alternatives -> scrutinee : map altRhs (NE.toList alternatives)
        ExAbsurd scrutinee _ -> [scrutinee]
        ExCast inner _ -> [inner]
        ExPack _ _ inner -> [inner]
        ExForeignCall _ _ arguments -> arguments
        _ -> []

-- | A name for the one-shot copy of a value that no value has.
freshCopyName :: Set Name -> Name -> Name
freshCopyName used name = go (0 :: Int)
  where
    go index =
      let candidate = name {nameText = "$o" <> nameText name <> (if index == 0 then "" else "_" <> T.pack (show index))}
       in if Set.member candidate used then go (index + 1) else candidate

-- | Replace the names of top-level values in an expression. A local binder
-- never has the name of a top-level value.
renameValues :: Map Name Name -> Expr -> Expr
renameValues names
  | Map.null names = id
  | otherwise = go
  where
    go expr =
      case expr of
        ExVar name -> ExVar (Map.findWithDefault name name names)
        ExLit {} -> expr
        ExCoercion {} -> expr
        ExApp function argument -> ExApp (go function) (go argument)
        ExTyApp function ty -> ExTyApp (go function) ty
        ExLam binder inner -> ExLam binder (go inner)
        ExTyLam binder inner -> ExTyLam binder (go inner)
        ExLet bind inner -> ExLet bind {bindRhs = go (bindRhs bind)} (go inner)
        ExUnpack typeBinder binder package inner -> ExUnpack typeBinder binder (go package) (go inner)
        ExRec binds inner -> ExRec [bind {bindRhs = go (bindRhs bind)} | bind <- binds] (go inner)
        ExCase scrutinee binder alternatives -> ExCase (go scrutinee) binder (fmap (\alternative -> alternative {altRhs = go (altRhs alternative)}) alternatives)
        ExAbsurd scrutinee ty -> ExAbsurd (go scrutinee) ty
        ExCast inner coercion -> ExCast (go inner) coercion
        ExPack package witness inner -> ExPack package witness (go inner)
        ExForeignCall call tys arguments -> ExForeignCall call tys (map go arguments)

-- | The local functions in the body of a top-level value whose types show
-- more arrows than their lambdas.
localCandidates :: Env -> Name -> Expr -> [(Name, Name)]
localCandidates env owner = go
  where
    go expr =
      case expr of
        ExLet bind inner -> here bind <> go (bindRhs bind) <> go inner
        ExUnpack _ _ package inner -> go package <> go inner
        ExRec binds inner -> foldMap here binds <> foldMap (go . bindRhs) binds <> go inner
        ExApp function argument -> go function <> go argument
        ExTyApp function _ -> go function
        ExLam _ inner -> go inner
        ExTyLam _ inner -> go inner
        ExCase scrutinee _ alternatives -> go scrutinee <> foldMap (go . altRhs) alternatives
        ExCast inner _ -> go inner
        ExPack _ _ inner -> go inner
        ExAbsurd scrutinee _ -> go scrutinee
        ExForeignCall _ _ arguments -> foldMap go arguments
        _ -> []
    here bind = [(owner, binderName (bindBinder bind)) | isLocalCandidate env bind]

-- | Whether a local binding is a lambda whose type shows more arrows than
-- its lambdas.
isLocalCandidate :: Env -> Bind -> Bool
isLocalCandidate env bind =
  let manifest = manifestArity env (bindRhs bind)
   in manifest > 0 && typeArityExceeds env (binderType (bindBinder bind)) manifest

-- | The keys with an occurrence in a body that 'oneShotResults' does not
-- accept, and the parameters that the body gives a partial application
-- to. Without a parameter, the walk checks the body of a top-level value.
-- With a parameter, it checks only the occurrences of that parameter, for
-- a value that needs the given number of arguments.
occurrenceViolations :: Env -> Map Name Int -> Set Name -> Set OneShotKey -> Body -> Maybe (Int, Int) -> Expr -> (Set OneShotKey, Set OneShotKey)
occurrenceViolations env arities candidates rejected self parameter body =
  case parameter of
    Nothing -> found (walk Map.empty (Tail (BodyResult self)) (afterManifest body) none)
    Just (position, needed) ->
      case drop position (valueBinders body) of
        binder : _
          -- A closure: each path of the body applies it at most once.
          | needed == 0 ->
              let (once, asked) = appliedOnce 1 (Tail (BodyResult self)) (binderName binder) (afterManifest body)
               in (if once then Set.empty else Set.singleton (Parameter self position needed), asked)
          | otherwise ->
              let Found violations asked = walk (Map.singleton (binderName binder) (Parameter self position needed, needed)) (Tail (BodyResult self)) (afterManifest body) none
               in (Set.filter isParameter violations, asked)
        [] -> (Set.singleton (Parameter self position needed), Set.empty)
  where
    -- The walk threads the violations and the parameters it asks about
    -- through the expression, and adds to them as it finds them.
    none = Found Set.empty Set.empty
    found (Found violations asked) = (violations, asked)
    violate key (Found violations asked) = Found (Set.insert key violations) asked
    ask key (Found violations asked) = Found violations (Set.insert key asked)
    askAll keys (Found violations asked) = Found violations (Set.union asked keys)
    isParameter key = case key of
      Parameter {} -> True
      _ -> False
    afterManifest expr =
      case expr of
        ExTyLam _ inner -> afterManifest inner
        ExLam _ inner -> afterManifest inner
        ExCast inner _ -> afterManifest inner
        _ -> expr
    valueBinders expr =
      case expr of
        ExTyLam _ inner -> valueBinders inner
        ExLam binder inner -> binder : valueBinders inner
        ExCast inner _ -> valueBinders inner
        _ -> []
    -- A candidate whose one-shot version this body calls, a local function
    -- of the set, a parameter that the walk checks, or a local partial
    -- application of one of them, with its key and the number of
    -- arguments that the manifest lambdas still need.
    candidate aliases name
      | Just found' <- Map.lookup name aliases = Just found'
      | Set.member name candidates,
        accepted (UsesOnce self name) =
          Just (UsesOnce self name, arity name)
      | otherwise = Nothing
    -- The version of a top-level function that this body calls.
    calledBody function
      | Set.member function candidates && accepted (UsesOnce self function) = (function, OnceVersion)
      | otherwise = (function, SharedVersion)
    accepted key = Set.notMember key rejected
    walkAll aliases position exprs acc = List.foldl' (flip (walk aliases position)) acc exprs
    walk aliases position expr acc =
      case spine expr of
        (ExVar name, arguments)
          | Just (key, needed) <- candidate aliases name ->
              let ok =
                    valueCount arguments > needed
                      || (valueCount arguments <= needed && isResultTail position)
               in walkArguments aliases name arguments (if ok then acc else violate key acc)
        (ExVar name, arguments) -> walkArguments aliases name arguments acc
        (function, arguments@(_ : _)) -> walkAll aliases Inner (rights arguments) (walk aliases Inner function acc)
        _ -> case expr of
          ExLet bind inner ->
            let binder = binderName (bindBinder bind)
                rhs = bindRhs bind
                (acc', aliases') = case spine (uncast rhs) of
                  -- A partial application that the manifest lambdas still
                  -- need arguments for does no work. Each use of its
                  -- binder is a use of the value with those arguments.
                  (ExVar name, arguments)
                    | Just (key, needed) <- candidate aliases name,
                      valueCount arguments < needed ->
                        (walkArguments aliases name arguments acc, Map.insert binder (key, needed - valueCount arguments) aliases)
                  (ExVar name, arguments)
                    | Just (key, needed) <- candidate aliases name,
                      valueCount arguments == needed ->
                        let (once, asked) = appliedOnce 1 position binder inner
                         in (walkArguments aliases name arguments (if once then askAll asked acc else violate key acc), aliases)
                  _
                    | Just (joinBody', over) <- joinBody binder rhs inner ->
                        let joinPosition = if over then Applied else position
                            -- A join point returns what the let returns.
                            -- Its results are one-shot only where the
                            -- result of the let is.
                            shared = if isLocalCandidate env bind && not (isResultTail joinPosition) then violate (localKey bind) acc else acc
                         in (walk aliases joinPosition joinBody' shared, aliases)
                    | isLocalCandidate env bind -> local aliases bind acc
                    -- A value that the body applies at most once: each
                    -- closure that a tail of the right side gives is
                    -- applied at most once.
                    | positional aliases rhs,
                      (True, asked) <- appliedOnce 1 position binder inner ->
                        (walk aliases Applied rhs (askAll asked acc), aliases)
                    | otherwise -> (walk aliases Inner rhs acc, aliases)
             in walk aliases' position inner acc'
          ExUnpack _ _ package inner -> walk aliases position inner (walk aliases Inner package acc)
          ExRec binds inner ->
            let members = [bind | bind <- binds, isLocalCandidate env bind, accepted (localKey bind)]
                aliases' = List.foldl' (\current bind -> Map.insert (binderName (bindBinder bind)) (localKey bind, manifestArity env (bindRhs bind)) current) aliases members
                rhsResult current bind
                  | bind `elem` members = walk aliases' (Tail (localKey bind)) (afterManifest (bindRhs bind)) current
                  | otherwise = walk aliases' Inner (bindRhs bind) current
             in walk aliases' position inner (List.foldl' rhsResult acc binds)
          -- A strict let of a value that the body applies at most once:
          -- each closure that a tail of the scrutinee gives is applied at
          -- most once.
          ExCase scrutinee (Just binder) (Alt AltDefault [] [] rhs NE.:| [])
            | positional aliases scrutinee,
              (True, asked) <- appliedOnce 1 position (binderName binder) rhs ->
                walk aliases position rhs (walk aliases Applied scrutinee (askAll asked acc))
          ExCase scrutinee _ alternatives -> walkAll aliases position (map altRhs (NE.toList alternatives)) (walk aliases Inner scrutinee acc)
          ExCast inner _ -> walk aliases position inner acc
          -- The code that opens a package can apply the payload more than
          -- once. Thus, the payload is not in the tail.
          ExPack _ _ inner -> walk aliases Inner inner acc
          ExTyLam _ inner -> walk aliases position inner acc
          -- A result lambda of a value of the set is entered at most once,
          -- and its body is in the tail of the value too.
          ExLam _ inner -> walk aliases (if isResultTail position then position else Inner) inner acc
          ExAbsurd scrutinee _ -> walk aliases Inner scrutinee acc
          ExForeignCall _ _ arguments -> walkAll aliases Inner arguments acc
          _ -> acc
    -- Whether the walk of an expression can find another violation in
    -- the 'Applied' position than in the 'Inner' position: the expression
    -- names a candidate or an alias, or it binds a name of its own. Else
    -- the walk finds the same violations in the two positions, and it
    -- asks about the same parameters, other than the parameters that a
    -- let or a case of the expression asks about.
    --
    -- The walk asks 'appliedOnce' about the binder of a let only when the
    -- right-hand side is such an expression. That question walks the body
    -- of the let, and in a chain of n lets the n walks were quadratic. The
    -- instance of @Read@ that is derived for a type of n constructors has
    -- such a chain. A parameter that the question asks about changes no
    -- result, because each walk that reads the key of a parameter also
    -- asks about it.
    positional aliases = go
      where
        go expr =
          case expr of
            ExVar name -> isJust (candidate aliases name)
            ExLit {} -> False
            ExCoercion {} -> False
            ExApp function argument -> go function || go argument
            ExTyApp function _ -> go function
            ExLam _ inner -> go inner
            ExTyLam _ inner -> go inner
            ExLet {} -> True
            ExUnpack {} -> True
            ExRec {} -> True
            ExCase scrutinee _ alternatives -> go scrutinee || any (go . altRhs) alternatives
            ExAbsurd scrutinee _ -> go scrutinee
            ExCast inner _ -> go inner
            ExPack _ _ inner -> go inner
            ExForeignCall _ _ arguments -> any go arguments
    -- A local function of the set: its body is in the tail of the
    -- function, and each use of its binder is a use of the function.
    local aliases bind acc
      | accepted key = (walk aliases (Tail key) (afterManifest (bindRhs bind)) acc, Map.insert (binderName (bindBinder bind)) (key, manifestArity env (bindRhs bind)) aliases)
      | otherwise = (walk aliases Inner (bindRhs bind) acc, aliases)
      where
        key = localKey bind
    localKey bind = LocalValue self (binderName (bindBinder bind))
    -- An argument of a top-level function that is a partial application of
    -- a candidate is accepted when the parameter at its position is in the
    -- set for the missing arguments.
    walkArguments aliases function arguments acc0 = foldValueArguments step acc0 arguments
      where
        step acc index argument =
          case spine (uncast argument) of
            (ExVar name, inner)
              | Just (key, needed) <- candidate aliases name,
                valueCount inner < needed,
                index < Map.findWithDefault 0 function arities ->
                  let asked = Parameter (calledBody function) index (needed - valueCount inner)
                   in walkAll aliases Inner (rights inner) (if accepted asked then ask asked acc else violate key acc)
              -- A closure that a call of a top-level function with its
              -- manifest arguments gets is applied as that function
              -- applies the parameter.
              | Just (key, needed) <- candidate aliases name,
                valueCount inner == needed,
                Just asked <- closureParameter function (valueCount arguments) index ->
                  walkAll aliases Inner (rights inner) (if accepted asked then ask asked acc else violate key acc)
            -- A lambda that a top-level function gets is applied as that
            -- function applies the parameter. Its body is in the tail of
            -- the parameter when the parameter is in the set for the
            -- lambdas of the argument.
            (ExLam {}, [])
              | Just manifest <- Map.lookup function arities,
                index < manifest,
                let asked = Parameter (calledBody function) index (manifestArity env argument),
                accepted asked ->
                  walk aliases (Tail asked) (afterManifest argument) (ask asked acc)
            _ -> walk aliases Inner argument acc
    arity name = Map.findWithDefault 0 name arities
    isResultTail position = case position of
      Tail key -> case key of
        BodyResult (_, version) -> version == OnceVersion
        _ -> accepted key
      Applied -> True
      Inner -> False
    -- Whether each path applies the binder at most once, and every use
    -- applies it, with the parameters that such a use gives the binder to.
    appliedOnce = appliedOnceWith True
    -- With 'False', a let in the walk does not ask whether its own binder
    -- is applied once. This keeps the walk of nested lets from growing
    -- with the depth of the nesting.
    appliedOnceWith deep needed position binder inner =
      let Occ count applied asked = occurrences deep (Map.singleton binder needed) position inner (Occ Zero True Set.empty)
       in (count <= One && applied, asked)
    -- The occurrences of the targets, added to the count, the flag and the
    -- parameters in hand. Each target has the number of arguments that a
    -- use must give it outside a result tail. The count of a part that a
    -- case alternative or a lambda bounds starts from zero, so that the
    -- part can set it.
    occurrences deep targets position expr acc@(Occ countIn appliedIn askedIn) =
      case spine expr of
        (ExVar name, arguments)
          | Just needed <- Map.lookup name targets ->
              let Occ count applied asked = occurrencesAll deep targets (rights arguments) acc
                  -- A use in a result tail gives the binder to a caller
                  -- that applies the result at most once.
                  used = valueCount arguments >= needed || isResultTail position
               in Occ (addCount One count) (applied && used) asked
        (ExVar name, arguments) -> foldValueArguments (\current index argument -> given name (valueCount arguments) index argument current) acc arguments
        (function, arguments@(_ : _)) -> occurrencesAll deep targets (rights arguments) (occurrences deep targets Inner function acc)
        _ -> case expr of
          ExLet bind inner ->
            let binder = binderName (bindBinder bind)
                rhs = bindRhs bind
                visible = Map.delete binder targets
             in case joinBody binder rhs inner of
                  Just (joinBody', over) ->
                    occurrences deep visible position inner (occurrences deep targets (if over then Applied else position) joinBody' acc)
                  Nothing
                    -- A value that the body applies at most once gives
                    -- each closure of a tail of its right side to one
                    -- application, as in 'walk'.
                    | not deep || Map.member binder targets || not (mentionsTargets [rhs]) -> occurrences deep visible position inner (occurrences deep targets Inner rhs acc)
                    | (True, asked) <- appliedOnceWith False 1 position binder inner ->
                        let Occ count applied asked' = occurrences deep targets Applied rhs acc
                         in occurrences deep visible position inner (Occ count applied (Set.union asked asked'))
                    | otherwise -> occurrences deep visible position inner (occurrences deep targets Inner rhs acc)
          ExUnpack _ binder package inner ->
            occurrences deep (Map.delete (binderName binder) targets) position inner (occurrences deep targets Inner package acc)
          ExRec binds inner ->
            let visible = List.foldl' (flip (Map.delete . binderName . bindBinder)) targets binds
                Occ count applied asked = occurrencesAll deep visible (map bindRhs binds) (Occ Zero True askedIn)
             in if count == Zero
                  then occurrences deep visible position inner (Occ countIn (appliedIn && applied) asked)
                  else case linearGroup deep visible binds askedIn of
                    Just (members, asked') -> occurrences deep (Map.union visible members) position inner (Occ countIn appliedIn asked')
                    Nothing -> occurrences deep visible position inner (Occ (addCount countIn Many) (appliedIn && applied) asked)
          ExCase scrutinee caseBinder alternatives ->
            let visible = maybe targets (\named -> Map.delete (binderName named) targets) caseBinder
                Occ count0 applied0 asked0 = occurrences deep targets Inner scrutinee acc
                branch (Occ best appliedAll asked) alternative =
                  let Occ count applied asked' = occurrences deep (List.foldl' (flip (Map.delete . binderName)) visible (altBinders alternative)) position (altRhs alternative) (Occ Zero True asked)
                   in Occ (max best count) (appliedAll && applied) asked'
                Occ count1 applied1 asked1 = List.foldl' branch (Occ Zero True asked0) (NE.toList alternatives)
             in Occ (addCount count0 count1) (applied0 && applied1) asked1
          ExCast inner _ -> occurrences deep targets position inner acc
          ExPack _ _ inner -> occurrences deep targets Inner inner acc
          ExTyLam _ inner -> occurrences deep targets position inner acc
          ExLam lambda inner ->
            let Occ count applied asked = occurrences deep (Map.delete (binderName lambda) targets) Inner inner (Occ Zero True askedIn)
             in Occ (addCount countIn (if isResultTail position || count == Zero then count else Many)) (appliedIn && applied) asked
          ExAbsurd scrutinee _ -> occurrences deep targets Inner scrutinee acc
          ExForeignCall _ _ arguments -> occurrencesAll deep targets arguments acc
          _ -> acc
      where
        mentionsTargets = any (exprMentionsAny (Map.keysSet targets))
        -- A target itself as an argument of a call of a top-level
        -- function with its manifest arguments is one use, when the
        -- function applies its parameter at most once.
        given function count index argument current@(Occ countNow appliedNow askedNow)
          | ExVar name <- uncast argument,
            Map.lookup name targets == Just 1,
            Just asked <- closureParameter function count index =
              Occ (addCount countNow One) (appliedNow && accepted asked) (Set.insert asked askedNow)
          | otherwise = occurrences deep targets Inner argument current
    occurrencesAll deep targets exprs acc = List.foldl' (flip (occurrences deep targets Inner)) acc exprs
    -- A recursive group of local functions with one-shot results, whose
    -- right sides use the targets only in a chain. On each path of a right
    -- side, the result closure applies at most one target or calls at most
    -- one function of the group, and only in its tail:
    --
    -- > let rest = ... in rec { go = λx. let next = case .. of { 0 → go (x + 1); _ → rest } in λacc. next acc } in go 0
    --
    -- Then each application of a result of the group applies the targets
    -- at most once, and each use of a function of the group in the body of
    -- the group is a use of the targets. The result has the functions of
    -- the group as new targets, with the parameters that the walk asks
    -- about.
    linearGroup deep targets binds askedIn
      | all (isLocalCandidate env) binds,
        all (accepted . localKey) binds =
          let members = Map.fromList [(binderName (bindBinder bind), manifestArity env (bindRhs bind) + 1) | bind <- binds]
              chained = Map.union targets members
              check (Just asked) bind =
                let Occ count applied asked' = occurrences deep chained (Tail (localKey bind)) (afterManifest (bindRhs bind)) (Occ Zero True asked)
                 in if count <= One && applied then Just asked' else Nothing
              check Nothing _ = Nothing
           in (,) members <$> List.foldl' check (Just askedIn) binds
      | otherwise = Nothing
    -- The parameter that a call of a top-level function with its manifest
    -- arguments gives a closure to.
    closureParameter function count index
      | Just manifest <- Map.lookup function arities,
        count >= manifest,
        index < manifest =
          Just (Parameter (calledBody function) index 0)
      | otherwise = Nothing
    -- A cast has no run-time content.
    uncast expr = case expr of
      ExCast inner _ -> uncast inner
      _ -> expr
    -- The body of a join point: a let of lambdas whose binder the body
    -- only calls in its tail, with all the arguments of the lambdas.
    --
    -- The walk asks this for each let again in each walk of the uses of
    -- a binder around it. Thus the answers come from one table of the
    -- whole body. See 'joinVerdicts'. A binder name that has lets with
    -- different answers is not in the table, and its lets get a walk of
    -- their own.
    joinBody binder rhs inner =
      let (lambdas, joinBody') = joinLambdas rhs
       in if lambdas > 0
            then case Map.lookup binder verdicts of
              Just (Just verdict) -> (,) joinBody' <$> verdict
              _ -> (,) joinBody' <$> tailCalls binder lambdas inner
            else Nothing
    verdicts = joinVerdicts body
    -- 'Just' when the body only calls the binder in its tail, with at
    -- least the arguments of its lambdas. 'True' when no call gives exactly
    -- those arguments, so that each call applies the result.
    tailCalls binder lambdas expr =
      case spine expr of
        (ExVar name, arguments)
          | name == binder ->
              if valueCount arguments >= lambdas && not (any (mentions binder) (rights arguments))
                then Just (valueCount arguments > lambdas)
                else Nothing
        (function, arguments) | not (null arguments) || isVar function -> absent (function : rights arguments)
        _ -> case expr of
          ExLet bind inner -> absent [bindRhs bind] >> tailCalls binder lambdas inner
          ExUnpack _ _ package inner -> absent [package] >> tailCalls binder lambdas inner
          ExRec binds inner -> absent (map bindRhs binds) >> tailCalls binder lambdas inner
          ExCase scrutinee _ alternatives -> absent [scrutinee] >> (and <$> traverse (tailCalls binder lambdas . altRhs) (NE.toList alternatives))
          ExCast inner _ -> tailCalls binder lambdas inner
          _ -> absent [expr]
      where
        absent exprs = if any (mentions binder) exprs then Nothing else Just True
    isVar expr = case expr of
      ExVar _ -> True
      _ -> False
    mentions binder = exprMentionsAny (Set.singleton binder)
    valueCount arguments = foldValueArguments (\count _ _ -> count + 1) (0 :: Int) arguments

-- | The head of an application and its arguments, through casts on the
-- function.
spine :: Expr -> (Expr, [Either Type Expr])
spine = go []
  where
    go arguments expr =
      case expr of
        ExApp function argument -> go (Right argument : arguments) function
        ExTyApp function argument -> go (Left argument : arguments) function
        ExCast function _ | not (null arguments) -> go arguments function
        _ -> (expr, arguments)

-- | Fold over the value arguments of an application, each with its
-- position among the value arguments. The walks do this at each call, so
-- the fold makes no list of the positions.
foldValueArguments :: (a -> Int -> Expr -> a) -> a -> [Either Type Expr] -> a
foldValueArguments step = go 0
  where
    go !_ !acc [] = acc
    go index acc (argument : rest) =
      case argument of
        Left _ -> go index acc rest
        Right value -> go (index + 1) (step acc index value) rest

-- | The number of leading value lambdas of an expression, through type
-- lambdas, and the body under them.
joinLambdas :: Expr -> (Int, Expr)
joinLambdas expr =
  case expr of
    ExLam _ inner -> let (count, body') = joinLambdas inner in (count + 1, body')
    ExTyLam _ inner -> joinLambdas inner
    _ -> (0, expr)

-- | The uses of the names in an expression. The map has each name that
-- is the head of a call in the tail of the expression, with the smallest
-- number of value arguments of such a call. The set has each name with a
-- use that is not such a call. A name in the set can be in the map too.
data TailUses = TailUses !(Map Name Int) !(Set Name)

instance Semigroup TailUses where
  TailUses calls others <> TailUses calls' others' = TailUses (Map.unionWith min calls calls') (Set.union others others')

instance Monoid TailUses where
  mempty = TailUses Map.empty Set.empty

-- | Whether each let of lambdas in an expression is a join point: its
-- body only calls the binder in its tail, with at least the arguments of
-- the lambdas. 'Just' 'True' when no call gives exactly those arguments.
-- The key is the name of the binder. A name whose lets disagree has
-- 'Nothing'.
--
-- One walk from the leaves gives the uses of every name in each part.
-- Thus the cost does not grow with the depth of the lets: a walk of the
-- body of each let was quadratic in a chain of lets. As that walk did,
-- this one reads names only, and a binder hides no name.
joinVerdicts :: Expr -> Map Name (Maybe (Maybe Bool))
joinVerdicts expr0 = snd (tailUses expr0 Map.empty)
  where
    -- The uses in an expression, where its tail is the tail.
    tailUses expr !table =
      case spine expr of
        (ExVar name, arguments) ->
          let (TailUses _ others, table') = otherUses (rights arguments) table
           in (TailUses (Map.singleton name (length (rights arguments))) others, table')
        (function, arguments@(_ : _)) -> otherUses (function : rights arguments) table
        _ -> case expr of
          ExLet bind inner ->
            let (rhsUses, table1) = otherUses [bindRhs bind] table
                (innerUses, table2) = tailUses inner table1
             in (rhsUses <> innerUses, recordJoin bind innerUses table2)
          ExUnpack _ _ package inner ->
            let (packageUses, table1) = otherUses [package] table
                (innerUses, table2) = tailUses inner table1
             in (packageUses <> innerUses, table2)
          ExRec binds inner ->
            let (rhsUses, table1) = otherUses (map bindRhs binds) table
                (innerUses, table2) = tailUses inner table1
             in (rhsUses <> innerUses, table2)
          ExCase scrutinee _ alternatives ->
            let step (uses, current) alternative =
                  let (uses', next) = tailUses (altRhs alternative) current
                   in (uses <> uses', next)
             in List.foldl' step (otherUses [scrutinee] table) (NE.toList alternatives)
          ExCast inner _ -> tailUses inner table
          ExPack _ _ inner -> otherUses [inner] table
          ExLam _ inner -> otherUses [inner] table
          ExTyLam _ inner -> otherUses [inner] table
          ExAbsurd scrutinee _ -> otherUses [scrutinee] table
          ExForeignCall _ _ arguments -> otherUses arguments table
          _ -> (mempty, table)
    -- The uses in expressions that are not in the tail.
    otherUses exprs table0 = List.foldl' step (mempty, table0) exprs
      where
        step (uses, table) expr =
          let (TailUses calls others, table') = tailUses expr table
           in (uses <> TailUses Map.empty (Set.union others (Map.keysSet calls)), table')
    recordJoin bind (TailUses calls others) table
      | lambdas > 0 = Map.insertWith (\new old -> if old == new then old else Nothing) binder (Just verdict) table
      | otherwise = table
      where
        binder = binderName (bindBinder bind)
        lambdas = fst (joinLambdas (bindRhs bind))
        verdict
          | Set.member binder others = Nothing
          | otherwise = case Map.lookup binder calls of
              Nothing -> Just True
              Just count
                | count >= lambdas -> Just (count > lambdas)
                | otherwise -> Nothing

-- | What 'occurrenceViolations' found so far: the keys with an occurrence
-- that the set does not accept, and the parameters the walk asks about.
data Found = Found !(Set OneShotKey) !(Set OneShotKey)

-- | The occurrences of the targets so far: the count, whether every use
-- applies it, and the parameters the walk asks about.
data Occ = Occ !Count !Bool !(Set OneShotKey)

-- * The pass

-- | Eta expand every top-level value and every local binding of a program
-- to the arity its body supports.
etaExpandProgram :: PackageId -> Maybe [Name] -> Program -> (Program, EtaReport)
etaExpandProgram primPackage roots program =
  let types = typeEnvFromProgram primPackage program
      env1 = Env {envTypes = types, envSigs = Map.empty, envNewtypes = newtypeAxioms types, envOneShotResults = Set.empty, envOneShotLocals = Set.empty, envOwner = Nothing, envDiverging = divergingValues types [(valName declaration, valBody declaration) | DeclVal declaration <- programDecls program]}
      rootSet = maybe (Set.fromList [valName declaration | DeclVal declaration <- programDecls program, valVis declaration == Pub]) Set.fromList roots
      (versioned, oneShotValues, oneShotLocals, copies) = oneShotResults env1 rootSet (programDecls program)
      -- A one-shot copy has the type of its value, and it diverges as its
      -- value does: the two differ only in the versions that they call.
      valueTypes = Map.fromList [(valName declaration, valType declaration) | DeclVal declaration <- programDecls program]
      copyTypes = List.foldl' (\current (original, copy) -> maybe current (extendBinder current . Binder copy) (Map.lookup original valueTypes)) types copies
      copyDiverging = List.foldl' (\current (original, copy) -> maybe current (\count -> Map.insert copy count current) (Map.lookup original (envDiverging env1))) (envDiverging env1) copies
      env0 = env1 {envTypes = copyTypes, envDiverging = copyDiverging, envOneShotResults = oneShotValues, envOneShotLocals = oneShotLocals}
      env = valueSignatures env0 versioned
      supply = maxLocalUnique program + 1
      -- Each declaration gets its own walk, with its own supply from the
      -- same start. A local name only has to be unique in its own
      -- declaration.
      walk decl =
        let (decl', (_, walkReport)) = runState (expandDecl env decl) (supply, EtaReport 0 0 0)
         in (decl', walkReport)
      -- The threads share the facts of the program. They are evaluated
      -- first, so that no two threads evaluate the same fact.
      shared = evaluateTypeEnv (envTypes env) `seq` evaluateArityTypes (envSigs env) `seq` envNewtypes env `seq` envDiverging env
      walked = shared `seq` parallelMap walk versioned
      expanded = map fst walked
      report = List.foldl' addEtaReports (EtaReport 0 0 0) (map snd walked)
      decls = dropIdleCopies env copies expanded
   in (program {programDecls = decls}, report)

-- | Drop each one-shot copy that takes no more lambdas than its value
-- after the expansion. Such a copy only grows the program. Its callers
-- call the value, whose shared version is right for every caller.
dropIdleCopies :: Env -> [(Name, Name)] -> [Decl] -> [Decl]
dropIdleCopies env copies decls
  | Map.null idle = decls
  | otherwise = [rename decl | decl <- decls, keep decl]
  where
    arityOf = Map.fromList [(valName declaration, manifestArity env (valBody declaration)) | DeclVal declaration <- decls]
    idle = Map.fromList [(copy, original) | (original, copy) <- copies, Map.findWithDefault 0 copy arityOf <= Map.findWithDefault 0 original arityOf]
    keep decl = case decl of
      DeclVal declaration -> Map.notMember (valName declaration) idle
      _ -> True
    rename decl = case decl of
      DeclVal declaration -> DeclVal declaration {valBody = renameValues idle (valBody declaration)}
      _ -> decl

-- | The arity type of every top-level value, in dependency order: a value
-- is analysed after the values it names, so a call of one knows how many
-- arguments it still takes. The values of a recursive group get their
-- arities from the iteration of 'groupArities', as a local group does.
-- A group of state monad functions calls its members in the tails of
-- result closures. Under the guess that each member takes the state, such
-- a call is short of the state and is a cheap partial application.
valueSignatures :: Env -> [Decl] -> Env
valueSignatures env decls = List.foldl' addComponent env (stronglyConnComp graph)
  where
    declarations = [declaration | DeclVal declaration <- decls]
    names = Set.fromList (map valName declarations)
    graph =
      [ (declaration, valName declaration, Set.toList (Set.intersection names (valueReferences (valBody declaration))))
      | declaration <- declarations
      ]
    addComponent current component =
      case component of
        AcyclicSCC declaration ->
          extendSig current (valName declaration) (declarationArityType current declaration)
        CyclicSCC members ->
          List.foldl'
            (\inner (name, at) -> extendSig inner name at)
            current
            (Map.toList (groupArities current [(valName declaration, valType declaration, valBody declaration) | declaration <- members] (\inner name ty body -> safeArity (oneShotResult inner name body (trimArityType inner ty (arityType inner body))))))
    declarationArityType current declaration =
      oneShotResult current (valName declaration) (valBody declaration) $
        trimArityType
          current
          (valType declaration)
          (arityType current (valBody declaration))

-- | Cut an arity type down to the arrows its type can expose. An
-- expansion cannot reveal an arrow the type does not have, so a longer
-- arity type is one the expander would refuse anyway.
--
-- The type shows only the arrows that the arity type needs. The next arrow
-- can need the reduction of a large result type.
trimArityType :: Env -> Type -> ArityType -> ArityType
trimArityType env ty (AT lams) = AT (zipWith const lams (typeOneShots env ty))

valueReferences :: Expr -> Set Name
valueReferences = exprValueNames

type ExpandM = State (Int, EtaReport)

expandDecl :: Env -> Decl -> ExpandM Decl
expandDecl env decl =
  case decl of
    DeclVal declaration -> do
      body <- expandLocals env {envOwner = Just (valName declaration)} (valBody declaration)
      expanded <- expandBindingWith (oneShotResult env (valName declaration) body) env (valType declaration) body
      case expanded of
        Nothing -> pure (DeclVal declaration {valBody = body})
        Just (body', added) -> do
          record (\report -> report {reportExpandedValues = reportExpandedValues report + 1}) added
          pure (DeclVal declaration {valBody = body'})
    _ -> pure decl

-- | Eta expand a body of the given type to the arity its arity type
-- supports. The result is the new body and the number of lambdas that the
-- expansion added, or 'Nothing' if the body stays as it is.
--
-- A trivial body, a variable under type applications, type lambdas and
-- casts, stays as it is, as in GHC's Note [Do not eta-expand trivial
-- expressions]. An alias is copied to every use, so its uses see the name
-- it stands for. An expansion would make it a function, which the
-- inliner weighs as one, and a rewrite rule for the name it stands for
-- would then fire inside the alias and not at its uses: the instance
-- method @enumFromTo = enumIntFromTo@ became @λa b. build ...@, and a
-- @foldr@ over @[x .. y]@ never met that @build@.
--
-- The first argument changes the arity type of the body, such as to make
-- the result lambdas of a value one-shot.
expandBindingWith :: (ArityType -> ArityType) -> Env -> Type -> Expr -> ExpandM (Maybe (Expr, Int))
expandBindingWith adjust env ty body
  | isAlias body = pure Nothing
  | wanted <= manifest = pure Nothing
  | otherwise = do
      expanded <- expand env Set.empty ty (wanted - manifest) body
      pure $ case expanded of
        Just body' | body' /= body -> Just (body', wanted - manifest)
        _ -> Nothing
  where
    wanted = safeArity (adjust (trimArityType env ty (arityType env body)))
    manifest = manifestArity env body

-- | A variable under type applications, type lambdas and casts.
isAlias :: Expr -> Bool
isAlias expr =
  case expr of
    ExVar _ -> True
    ExTyApp inner _ -> isAlias inner
    ExTyLam _ inner -> isAlias inner
    ExCast inner _ -> isAlias inner
    ExPack _ _ inner -> isAlias inner
    _ -> False

-- | Count one expansion in the report.
record :: (EtaReport -> EtaReport) -> Int -> ExpandM ()
record count added = do
  (supply, report) <- get
  put (supply, (count report) {reportAddedLambdas = reportAddedLambdas report + added})

-- | Eta expand the right side of every local binding in an expression.
--
-- A local binding whose right side is not a lambda is a thunk, just as a
-- top-level one is a CAF. The case that matters is again @IO@:
--
-- > let next = case n < size of { True -> loop n; False -> write n }
-- > in thenIO action next
--
-- Each alternative is a partial application of an @IO@ action, so @next@
-- is a function of the state token behind a coercion. Its expansion is
-- a closure, and a call of it does not first enter a thunk. The binder's
-- type bounds the expansion, and the arity type of the right side decides
-- it, exactly as for a top-level value.
expandLocals :: Env -> Expr -> ExpandM Expr
expandLocals env expr =
  case expr of
    ExVar {} -> pure expr
    ExLit {} -> pure expr
    ExCoercion {} -> pure expr
    ExApp function argument -> ExApp <$> expandLocals env function <*> expandArgument env argument
    ExTyApp function argument -> (`ExTyApp` argument) <$> expandLocals env function
    ExLam binder body -> ExLam binder <$> expandLocals (bindTerm env binder) body
    ExTyLam binder body -> ExTyLam binder <$> expandLocals (extendType env binder) body
    ExAbsurd scrutinee resultType -> (`ExAbsurd` resultType) <$> expandLocals env scrutinee
    ExCast body coercion -> (`ExCast` coercion) <$> expandLocals env body
    ExPack package witness body -> ExPack package witness <$> expandLocals env body
    ExLet bind body -> do
      rhs <- expandLocal False env bind
      let binder = bindBinder bind
          inner = extendSig (bindTerm env binder) (binderName binder) (bindingArityType env binder rhs)
      ExLet bind {bindRhs = rhs} <$> expandLocals inner body
    ExUnpack typeBinder binder package body -> do
      package' <- expandLocals env package
      let scoped = extendType env typeBinder
          inner = extendSig (bindTerm scoped binder) (binderName binder) (trimArityType scoped (binderType binder) (arityType env package'))
      ExUnpack typeBinder binder package' <$> expandLocals inner body
    ExRec binds body -> do
      -- The group is analysed with the arities that 'recursiveArities'
      -- finds for its members, both in their right sides and in the body.
      let recursive = List.foldl' bindTerm env (map bindBinder binds)
          inner = List.foldl' (\current (name, at) -> extendSig current name at) recursive (Map.toList (recursiveArities recursive binds))
          names = Set.fromList (map (binderName . bindBinder) binds)
          inCycle bind = not (Set.disjoint names (valueReferences (bindRhs bind)))
      rhss <- traverse (\bind -> expandLocal (inCycle bind) inner bind) binds
      let binds' = [bind {bindRhs = rhs} | (bind, rhs) <- zip binds rhss]
      ExRec binds' <$> expandLocals inner body
    ExCase scrutinee binder alternatives -> do
      scrutinee' <- expandLocals env scrutinee
      let inner = foldl' bindTerm env binder
      alternatives' <-
        traverse
          ( \alternative -> do
              rhs <-
                expandLocals
                  (List.foldl' bindTerm (List.foldl' bindTerm (List.foldl' extendType inner (altTypeBinders alternative)) (altBinders alternative)) (altBinders alternative))
                  (altRhs alternative)
              pure alternative {altRhs = rhs}
          )
          alternatives
      pure (ExCase scrutinee' binder alternatives')
    ExForeignCall call types arguments -> do
      arguments' <- traverse (expandLocals env) arguments
      pure (fromMaybe (ExForeignCall call types arguments') (newtypeCoercion env call types arguments'))

-- | An @unsafeCoerce#@ between two types that differ only by newtypes is
-- a cast. @coerce@ is such a call, and the arity of a function under it
-- is hidden from the arity analysis and the inliner:
--
-- > unalignedWriteU32 = coerce (λx p s. (# write p x s, () #))
--
-- is the function @λx p. (λs. ...) ▷ sym (axiom-co $ax$IO @())@. The
-- cast goes under each lambda whose argument it does not change, so the
-- lambdas are manifest.
newtypeCoercion :: Env -> ForeignCall -> [Type] -> [Expr] -> Maybe Expr
newtypeCoercion env call types arguments
  | foreignCallConvention call == Prim,
    nameText (foreignCallName call) == "unsafeCoerce#",
    [sourceRep, targetRep, source, target] <- types,
    sourceRep == targetRep,
    [argument] <- arguments =
      castInto argument <$> coercionBetween env Set.empty source target
  | otherwise = Nothing
  where
    castInto expr coercion =
      case (expr, coercion) of
        (_, CoRefl _) -> expr
        (ExLam binder body, CoFun (CoRefl _) result) -> ExLam binder (castInto body result)
        _ -> mkCast expr coercion

-- | A coercion from one type to another through the newtypes that the two
-- types unfold to, or 'Nothing' when the two types differ in any other
-- way. A function type gives a coercion of its argument and of its
-- result. Each newtype unfolds once on a path, so that a recursive
-- newtype stops.
coercionBetween :: Env -> Set Name -> Type -> Type -> Maybe Coercion
coercionBetween env unfolded source target
  | typesEqual types source target = Just (CoRefl source)
  | Just (sourceArgumentRep, sourceResultRep, sourceArgument, sourceResult) <- viewFun types source,
    Just (targetArgumentRep, targetResultRep, targetArgument, targetResult) <- viewFun types target,
    typesEqual types sourceArgumentRep targetArgumentRep,
    typesEqual types sourceResultRep targetResultRep =
      CoFun <$> coercionBetween env unfolded sourceArgument targetArgument <*> coercionBetween env unfolded sourceResult targetResult
  | Just (coercion@(CoAxiom axiom _), right) <- unfoldNewtype env unfolded target =
      (`transitive` CoSym coercion) <$> coercionBetween env (Set.insert axiom unfolded) source right
  | Just (coercion@(CoAxiom axiom _), right) <- unfoldNewtype env unfolded source =
      transitive coercion <$> coercionBetween env (Set.insert axiom unfolded) right target
  | otherwise = Nothing
  where
    types = envTypes env
    transitive first second =
      case (first, second) of
        (CoRefl _, _) -> second
        (_, CoRefl _) -> first
        _ -> CoTrans first second

-- | The arity type of each member of a local recursive group, as GHC's
-- @findRhsArity@ finds it. A call of a member inside the group is cheap
-- when it is short of the arity of that member, so the arity of a member
-- depends on the arities of the group. The iteration starts from the
-- guess that every member has the arity of its type, and lowers each
-- guess to what its right side supports under the current guesses. The
-- guesses only fall, so the iteration ends. A loop that @foldr@ builds
-- for a fold with a function result has the shape
--
-- > go = λx. step x (go (next x))
--
-- where @step@ takes one argument more. The call of @go@ is a partial
-- application under the guess of two, so the right side has arity two
-- and the guess holds. Without the guess the call is unknown work and
-- the loop stays at one argument, which builds a closure on each step.
--
-- A member never falls below the lambdas it shows. The arity type of a
-- member is that number of cheap lambdas, which is what the expanded
-- member is.
recursiveArities :: Env -> [Bind] -> Map Name ArityType
recursiveArities env binds =
  groupArities env [(binderName (bindBinder bind), binderType (bindBinder bind), bindRhs bind) | bind <- binds] (\current name ty rhs -> safeArity (oneShotLocal current name rhs (trimArityType current ty (arityType current rhs))))

-- | The arity types of a recursive group, given as names, types and right
-- sides, by the iteration of 'recursiveArities'. The last argument gives
-- the arity that a right side supports under the current guesses.
groupArities :: Env -> [(Name, Type, Expr)] -> (Env -> Name -> Type -> Expr -> Int) -> Map Name ArityType
groupArities env members supported = loop (0 :: Int) (Map.fromList [(name, typeArity env ty) | (name, ty, _) <- members])
  where
    bound = 1 + sum [typeArity env ty | (_, ty, _) <- members]
    loop iteration guesses
      | iteration > bound = signatures (Map.fromList [(name, manifestArity env rhs) | (name, _, rhs) <- members])
      | next == guesses = signatures guesses
      | otherwise = loop (iteration + 1) next
      where
        current = List.foldl' (\inner (name, at) -> extendSig inner name at) env (Map.toList (signatures guesses))
        next = Map.fromList [(name, settle guesses name rhs (supported current name ty rhs)) | (name, ty, rhs) <- members]
    settle guesses name rhs found =
      max (manifestArity env rhs) (min found (Map.findWithDefault 0 name guesses))
    signatures guesses =
      Map.fromList
        [ (name, AT [(IsCheap, oneShot) | oneShot <- take n (typeOneShots env ty)])
        | (name, ty, _) <- members,
          let n = Map.findWithDefault 0 name guesses
        ]

-- | Expand the local bindings inside a right side, then the right side
-- itself. The flag tells that the right side refers to a member of its
-- own recursive group.
expandLocal :: Bool -> Env -> Bind -> ExpandM Expr
expandLocal inCycle env bind = do
  rhs <- expandLocals env (bindRhs bind)
  expandLocalValueWith inCycle (oneShotLocal env (binderName (bindBinder bind)) rhs) env (binderType (bindBinder bind)) rhs

-- | Expand a local value of the given type. A variable applied to
-- arguments stays as it is: if it takes more arguments, it is a partial
-- application, which is already a closure, and otherwise its arity is
-- not known.
expandLocalValue :: Env -> Type -> Expr -> ExpandM Expr
expandLocalValue = expandLocalValueWith False id

-- | 'expandLocalValue', with a change to the arity type of the value.
--
-- A partial application in a cycle of its own recursive group expands:
--
-- > letrec values = takeFB c n x values in values count
--
-- Each step of this loop calls a partial application, and the runtime
-- must copy it with the new argument before it can enter the function.
-- The expansion @values = \m. takeFB c n x values m@ is a function with a
-- saturated call. The inliner can open that call, and then the loop calls
-- itself directly.
expandLocalValueWith :: Bool -> (ArityType -> ArityType) -> Env -> Type -> Expr -> ExpandM Expr
expandLocalValueWith inCycle adjust env ty expr
  | isApplication expr && not inCycle = pure expr
  | otherwise = do
      expanded <- expandBindingWith adjust env ty expr
      case expanded of
        Nothing -> pure expr
        Just (expr', added) -> do
          record (\report -> report {reportExpandedLocals = reportExpandedLocals report + 1}) added
          pure expr'
  where
    isApplication current =
      case current of
        ExCast inner _ -> isApplication inner
        ExPack _ _ inner -> isApplication inner
        _ -> case collectSpine current of
          (ExVar _, _ : _) -> True
          _ -> False

-- | Expand the local bindings inside an argument, then the argument
-- itself. An argument that is not a variable or a literal is a thunk,
-- just as a local binding is, so the same rule applies to it.
--
-- The pass has no type for an arbitrary expression, so an argument
-- expands only when its syntax shows its type: a case, under lets and
-- casts. That is the argument that becomes a thunk. An application
-- that is short of arguments is already a partial application.
expandArgument :: Env -> Expr -> ExpandM Expr
expandArgument env argument = do
  argument' <- expandLocals env argument
  case syntacticType env argument' of
    Nothing -> pure argument'
    Just ty -> expandLocalValue env ty argument'

-- | The type of an expression, when its syntax shows it.
syntacticType :: Env -> Expr -> Maybe Type
syntacticType env expr =
  case expr of
    ExAbsurd {} -> known
    ExCase {} -> known
    ExLet binding body -> syntacticType env {envTypes = extendBinder (envTypes env) (bindBinder binding)} body
    ExUnpack typeBinder binder _ body -> syntacticType env {envTypes = extendBinder (extendBinder (envTypes env) typeBinder) binder} body
    ExRec bindings body -> syntacticType env {envTypes = List.foldl' extendBinder (envTypes env) (map bindBinder bindings)} body
    ExCast {} -> known
    ExPack {} -> known
    _ -> Nothing
  where
    known = exprType (envTypes env) expr

-- | The arity type of a local binding, cut down to what its type can
-- expose.
bindingArityType :: Env -> Binder -> Expr -> ArityType
bindingArityType env binder rhs = oneShotLocal env (binderName binder) rhs (trimArityType env (binderType binder) (arityType env rhs))

-- | Bring a term binder into scope: record its type and forget the arity
-- of a name it shadows.
bindTerm :: Env -> Binder -> Env
bindTerm env binder = extendType (shadow env (binderName binder)) binder

-- | Give an expression @extra@ more value lambdas than it shows, at the
-- given type. The expansion walks under the lambdas the body already has,
-- and unfolds a newtype when the type hides the arrow behind a coercion.
-- Anything it cannot account for returns 'Nothing', and the body is left
-- alone.
expand :: Env -> Set Name -> Type -> Int -> Expr -> ExpandM (Maybe Expr)
expand env unfolded ty extra expr
  | extra <= 0 = pure (Just expr)
  | otherwise =
      case expr of
        ExTyLam binder body
          | Just (typeBinder, rest) <- viewForAll (envTypes env) ty ->
              let renamed = substType (binderName typeBinder) (TyVar (binderName binder)) rest
               in fmap (ExTyLam binder) <$> expand (extendType env binder) unfolded renamed extra body
        -- A lambda the body already has is not one of the extra ones: the
        -- expansion walks under it.
        ExLam binder body
          | Just (_, _, _, result) <- viewFun (envTypes env) ty ->
              fmap (ExLam binder) <$> expand (bindTerm env binder) unfolded result extra body
        _
          | Just (_, _, argument, result) <- viewFun (envTypes env) ty -> do
              binder <- freshBinder argument
              fmap (ExLam binder) <$> expand (bindTerm env binder) unfolded result (extra - 1) (applyToVar env expr (binderName binder))
          | Just (coercion@(CoAxiom axiom _), right) <- unfoldNewtype env unfolded ty ->
              fmap (`mkCast` CoSym coercion) <$> expand env (Set.insert axiom unfolded) right extra (mkCast expr coercion)
          | otherwise -> pure Nothing

-- | Apply an expression to a variable, and push the application through
-- what stands between the expression and the lambda it exposes: a let, a
-- case, a cast on either, and the lambda itself, which takes the
-- variable by substitution. This is GHC's @etaInfoApp@.
--
-- Left at the outside, the application is of a value the code has to
-- build and then enter:
--
-- > λs. (let length = ... in thenIO action next) s
--
-- allocates the partial application @thenIO action next@ and applies it,
-- where
--
-- > λs. let length = ... in thenIO action next s
--
-- is a saturated call. The variable is fresh, so nothing it moves under
-- captures it; a cast moves inward because a coercion holds no run-time
-- content, so a case that casts its result is a case whose alternatives
-- cast theirs.
applyToVar :: Env -> Expr -> Name -> Expr
applyToVar env expr arg =
  case expr of
    ExLet bind body -> ExLet bind (applyToVar (bindTerm env (bindBinder bind)) body arg)
    -- The type of the body does not mention the binders, and the variable
    -- is new. Thus, the application can go into the body.
    ExUnpack typeBinder binder package body -> ExUnpack typeBinder binder package (applyToVar (bindTerm (extendType env typeBinder) binder) body arg)
    ExRec binds body -> ExRec binds (applyToVar (List.foldl' bindTerm env (map bindBinder binds)) body arg)
    ExCase scrutinee binder (NE.toList -> alternatives)
      | Just resultType <- exprType (envTypes env) expr,
        Just (_, _, _, result) <- viewFun (envTypes env) resultType ->
          caseFromList scrutinee binder result (map (applyAlternative (foldl' bindTerm env binder)) alternatives)
    ExLam binder body -> substVar (binderName binder) arg body
    ExCast (ExLet bind body) coercion -> applyToVar env (ExLet bind (mkCast body coercion)) arg
    ExCast (ExRec binds body) coercion -> applyToVar env (ExRec binds (mkCast body coercion)) arg
    ExCast (ExCase scrutinee binder (NE.toList -> alternatives)) coercion
      | Just (_, resultType) <- coercionEndpoints (envTypes env) coercion ->
          applyToVar
            env
            (caseFromList scrutinee binder resultType [alternative {altRhs = mkCast (altRhs alternative) coercion} | alternative <- alternatives])
            arg
    _ -> ExApp expr (ExVar arg)
  where
    applyAlternative inner alternative =
      alternative
        { altRhs =
            applyToVar
              (List.foldl' bindTerm (List.foldl' extendType inner (altTypeBinders alternative)) (altBinders alternative))
              (altRhs alternative)
              arg
        }

-- | Replace a variable by another, stopping at a binder that shadows it.
-- A coercion variable also occurs in the coercions of casts.
substVar :: Name -> Name -> Expr -> Expr
substVar from to = go
  where
    go expr =
      case expr of
        ExVar name
          | name == from -> ExVar to
          | otherwise -> expr
        ExLit {} -> expr
        ExCoercion coercion -> ExCoercion (goCoercion coercion)
        ExApp function argument -> ExApp (go function) (go argument)
        ExTyApp function argument -> ExTyApp (go function) argument
        ExLam binder body
          | binderName binder == from -> expr
          | otherwise -> ExLam binder (go body)
        ExTyLam binder body -> ExTyLam binder (go body)
        ExAbsurd scrutinee resultType -> ExAbsurd (go scrutinee) resultType
        ExCast body coercion -> ExCast (go body) (goCoercion coercion)
        ExPack package witness body -> ExPack package witness (go body)
        ExLet bind body
          | binderName (bindBinder bind) == from -> ExLet bind {bindRhs = go (bindRhs bind)} body
          | otherwise -> ExLet bind {bindRhs = go (bindRhs bind)} (go body)
        ExUnpack typeBinder binder package body
          | binderName binder == from -> ExUnpack typeBinder binder (go package) body
          | otherwise -> ExUnpack typeBinder binder (go package) (go body)
        ExRec binds body
          | any ((== from) . binderName . bindBinder) binds -> expr
          | otherwise -> ExRec [bind {bindRhs = go (bindRhs bind)} | bind <- binds] (go body)
        ExCase scrutinee binder alternatives ->
          ExCase (go scrutinee) binder (fmap goAlternative alternatives)
          where
            goAlternative alternative
              | any ((== from) . binderName) binder || any ((== from) . binderName) (altBinders alternative) = alternative
              | otherwise = alternative {altRhs = go (altRhs alternative)}
        ExForeignCall call types arguments -> ExForeignCall call types (map go arguments)
    goCoercion coercion =
      case coercion of
        CoVar name
          | name == from -> CoVar to
          | otherwise -> coercion
        CoRefl {} -> coercion
        CoSym inner -> CoSym (goCoercion inner)
        CoTrans left right -> CoTrans (goCoercion left) (goCoercion right)
        CoApp left right -> CoApp (goCoercion left) (goCoercion right)
        CoFun left right -> CoFun (goCoercion left) (goCoercion right)
        CoForAll binder inner -> CoForAll binder (goCoercion inner)
        CoNth index inner -> CoNth index (goCoercion inner)
        CoLeft inner -> CoLeft (goCoercion inner)
        CoRight inner -> CoRight (goCoercion inner)
        CoKind inner -> CoKind (goCoercion inner)
        CoTyConApp name arguments -> CoTyConApp name (map goCoercion arguments)
        CoAxiom {} -> coercion

freshBinder :: Type -> ExpandM Binder
freshBinder ty = do
  (supply, report) <- get
  put (supply + 1, report)
  pure (Binder (Name "eta" SortValue (OriginLocal (Unique supply))) ty)

-- | Cast an expression, cancelling a coercion against its own symmetric
-- form. Unfolding a newtype to reach the arrow under it and folding it
-- back up leaves the body exactly as it was.
mkCast :: Expr -> Coercion -> Expr
mkCast expr coercion =
  case expr of
    ExCast inner inner'
      | cancels inner' coercion -> inner
    _ -> ExCast expr coercion
  where
    cancels left right = CoSym left == right || left == CoSym right

-- | The largest local unique in the program, so that a fresh binder can
-- start above every name that is already there.
maxLocalUnique :: Program -> Int
maxLocalUnique program = List.foldl' go 0 [valBody declaration | DeclVal declaration <- programDecls program]
  where
    -- The walk threads the largest unique so far, and makes no set of
    -- names.
    go :: Int -> Expr -> Int
    go !largest expr =
      case expr of
        ExVar name -> nameUnique largest name
        ExLit {} -> largest
        ExCoercion {} -> largest
        ExApp function argument -> go (go largest function) argument
        ExTyApp function _ -> go largest function
        ExLam bound body -> go (binder largest bound) body
        ExTyLam bound body -> go (binder largest bound) body
        ExAbsurd scrutinee _ -> go largest scrutinee
        ExCast body _ -> go largest body
        ExPack _ _ body -> go largest body
        ExLet bind body -> go (binding largest bind) body
        ExUnpack typeBinder bound package body -> go (binder (binder (go largest package) typeBinder) bound) body
        ExRec binds body -> go (List.foldl' binding largest binds) body
        ExCase scrutinee bound alternatives -> List.foldl' alternative (List.foldl' binder (go largest scrutinee) bound) alternatives
        ExForeignCall _ _ arguments -> List.foldl' go largest arguments
    binding largest bind = go (binder largest (bindBinder bind)) (bindRhs bind)
    alternative largest value = go (List.foldl' binder (List.foldl' binder largest (altTypeBinders value)) (altBinders value)) (altRhs value)
    binder largest = nameUnique largest . binderName
    nameUnique largest name =
      case nameOrigin name of
        OriginLocal (Unique unique) -> max largest unique
        OriginTop {} -> largest
