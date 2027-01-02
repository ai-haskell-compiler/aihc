{-# LANGUAGE OverloadedStrings #-}

-- | The values whose result closures are each applied at most once.
module Aihc.Fc.Arity.OneShot
  ( oneShotResults,
    dropIdleCopies,
    valueReferences,
  )
where

import Aihc.Fc.Arity.Occurrence (Body, OneShotKey (..), Version (..), isParameter, localCandidates, occurrenceViolations)
import Aihc.Fc.Arity.Type (Env (..), manifestArity, typeArityExceeds)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (foldMapSubexpressions, mapSubexpressions)
import Aihc.Fc.TypeOf (evaluateTypeEnv)
import Aihc.Fc.Views (exprMentionsAny, exprValueNames)
import Aihc.Util.Parallel (parallelMap)
import Data.Foldable (fold)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | The body that a key is about.
keyBody :: OneShotKey -> Body
keyBody key =
  case key of
    UsesOnce body _ -> body
    LocalValue body _ -> body
    Parameter body _ _ -> body
    BodyResult body -> body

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
    references = Map.fromList (parallelMap (\declaration -> (valName declaration, valueReferences (valBody declaration))) values)
    referencesOf name = Map.findWithDefault Set.empty name references
    arities = Map.fromList [(valName declaration, arity) | (declaration, (arity, _)) <- shapes]
    -- The manifest arity of each value, and whether its type shows more
    -- arrows.
    shapes = zip values (evaluateTypeEnv (envTypes env) `seq` envNewtypes env `seq` parallelMap shape values)
    shape declaration =
      let arity = manifestArity env (valBody declaration)
       in (arity, typeArityExceeds env (valType declaration) arity)
    ruled = foldMap (\rule -> valueReferences (ruleLhs rule) <> valueReferences (ruleRhs rule)) [rule | DeclRule rule <- decls]
    candidates =
      Set.fromList
        [ name
        | (declaration, (_, True)) <- shapes,
          let name = valName declaration,
          Set.notMember name roots,
          Set.notMember name ruled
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
    -- bodies keep the result of their last walk. The walks of a round read
    -- only the keys that the rounds before rejected. Thus they run in
    -- parallel.
    fixpoint = rounds Set.empty Map.empty Map.empty
    rounds rejected bodyWalks parameterWalks =
      let bodyWalks' = Map.union bodyWalks (Map.fromList (parallelMap (walkBody rejected) [(body, expr) | (body, expr) <- allBodies, Map.notMember body bodyWalks]))
          (violations, asked) = fold bodyWalks'
          (parameterViolations, parameterWalks') = parameters rejected parameterWalks Map.empty asked
          dropped = Set.difference (violations <> parameterViolations) rejected
          stale = staleNames dropped
          fresh = Map.filterWithKey (\(name, _) _ -> Set.notMember name stale)
       in if Set.null dropped
            then rejected
            else rounds (rejected <> dropped) (fresh bodyWalks') (Map.filterWithKey (\key _ -> Set.notMember (fst (keyBody key)) stale) parameterWalks')
    walkBody rejected (body, expr) = (body, occurrenceViolations env arities candidates rejected body Nothing expr)
    -- The walks of the parameters that the bodies ask about, and of the
    -- parameters that these walks ask about. A parameter keeps the result
    -- of its last walk as a body does.
    parameters rejected walks done pending
      | Set.null new = (foldMap fst done, done)
      | otherwise = parameters rejected walks (Map.union done found) (foldMap snd found)
      where
        new = Set.filter (\key -> isParameter key && Set.notMember key rejected && Map.notMember key done) pending
        found = Map.union (Map.restrictKeys walks new) (Map.fromList (parallelMap (walkParameter rejected) (Set.toList (Set.difference new (Map.keysSet walks)))))
    walkParameter rejected key =
      ( key,
        case key of
          Parameter body@(function, _) position needed
            | Just expr <- Map.lookup function bodies -> occurrenceViolations env arities candidates rejected body (Just (position, needed)) expr
          _ -> (Set.empty, Set.empty)
      )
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
          copyNameOf = Map.fromList copyNames
          copyName name = Map.findWithDefault name name copyNameOf
          -- The name that a body uses for a candidate.
          calledName body name = case calledVersion body name of
            OnceVersion -> copyName name
            SharedVersion -> name
          renamed body@(name, _) = Map.fromList [(callee, called) | callee <- Set.toList (Set.intersection candidates (referencesOf name)), let called = calledName body callee, called /= callee]
          rename body = renameValues (renamed body)
          -- The version that takes the name of the value.
          ownVersion name
            | Set.member name candidates,
              Set.member (name, OnceVersion) reached,
              Set.notMember (name, SharedVersion) reached =
                OnceVersion
            | otherwise = SharedVersion
          -- The declarations in place of a declaration, or 'Nothing' if it
          -- stays as it is. A thread evaluates the new declarations.
          emit decl = case decl of
            DeclVal declaration
              | Set.notMember name copied, Map.null (renamed own) -> Nothing
              | Set.member name copied -> Just [this, copy]
              | otherwise -> Just [this]
              where
                name = valName declaration
                own = (name, ownVersion name)
                this = DeclVal declaration {valBody = rename own (valBody declaration)}
                copy = DeclVal declaration {valName = copyName name, valVis = Private, valBody = rename (name, OnceVersion) (valBody declaration)}
            _ -> Nothing
          versioned = concat (zipWith (\decl -> fromMaybe [decl]) decls (reached `seq` copyNameOf `seq` parallelMap emit decls))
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
            then (versioned, oneShotValues, oneShotLocals, copyNames)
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
    children = foldMapSubexpressions (: [])

-- | A name for the one-shot copy of a value that no value has.
freshCopyName :: Set Name -> Name -> Name
freshCopyName used name = go (0 :: Int)
  where
    go index =
      let candidate = name {nameText = "$o" <> nameText name <> (if index == 0 then "" else "_" <> T.show index)}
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
        _ -> mapSubexpressions go expr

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
      -- A declaration without a call of a copy keeps its object.
      DeclVal declaration
        | exprMentionsAny idleNames (valBody declaration) -> DeclVal declaration {valBody = renameValues idle (valBody declaration)}
      _ -> decl
    idleNames = Map.keysSet idle

valueReferences :: Expr -> Set Name
valueReferences = exprValueNames
