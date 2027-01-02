{-# LANGUAGE OverloadedStrings #-}

-- | Arity types, and the environment of the analysis.
module Aihc.Fc.Arity.Type
  ( Cost (..),
    addCost,
    ArityType (..),
    topArityType,
    arityLam,
    arityApp,
    floatIn,
    addWork,
    andArityType,
    safeArity,
    Env (..),
    extendSig,
    shadow,
    extendType,
    unfoldNewtype,
    typeOneShots,
    typeArity,
    typeArityExceeds,
    recSigs,
    manifestArity,
    oneShotResult,
    oneShotLocal,
    trimArityType,
    bindTerm,
  )
where

import Aihc.Fc.Diverge (Diverging)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), extendBinder, matchRepresentationalAxiom, reducedTypeHead, viewForAllUnreduced, viewFun)
import Data.List (foldl')
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set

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

extendSig :: Env -> Name -> ArityType -> Env
extendSig env name at = env {envSigs = Map.insert name at (envSigs env)}

-- | Forget what a shadowing binder hides.
shadow :: Env -> Name -> Env
shadow env name = env {envSigs = Map.delete name (envSigs env)}

extendType :: Env -> Binder -> Env
extendType env binder = env {envTypes = extendBinder (envTypes env) binder}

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

-- | Cut an arity type down to the arrows its type can expose. An
-- expansion cannot reveal an arrow the type does not have, so a longer
-- arity type is one the expander would refuse anyway.
--
-- The type shows only the arrows that the arity type needs. The next arrow
-- can need the reduction of a large result type.
trimArityType :: Env -> Type -> ArityType -> ArityType
trimArityType env ty (AT lams) = AT (zipWith const lams (typeOneShots env ty))

-- | Bring a term binder into scope: record its type and forget the arity
-- of a name it shadows.
bindTerm :: Env -> Binder -> Env
bindTerm env binder = extendType (shadow env (binderName binder)) binder
