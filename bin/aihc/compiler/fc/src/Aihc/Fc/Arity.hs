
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

import Aihc.Fc.Arity.Analysis (arityType, evaluateArityTypes, groupArities)
import Aihc.Fc.Arity.Expand (EtaReport (..), addEtaReports, expandDecl)
import Aihc.Fc.Arity.OneShot (dropIdleCopies, oneShotResults, valueReferences)
import Aihc.Fc.Arity.Type (Env (..), oneShotResult, safeArity, trimArityType)
import Aihc.Fc.Diverge (divergingValues)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf
  ( TypeEnv (..),
    evaluateTypeEnv,
    extendBinder,
    typeEnvFromProgram,
    typeHead,
  )
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Aihc.Util.Parallel (evaluateInOrder, parallelMap)
import Control.Monad.Trans.State.Strict (runState)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (foldl')
import Data.List qualified as List
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

newtypeAxioms :: TypeEnv -> Map Name [AxiomDecl]
newtypeAxioms types =
  Map.fromListWith
    (<>)
    [ (head', [declaration])
    | declaration <- Map.elems (teAxioms types),
      axiomRole declaration == Representational,
      Just head' <- [typeHead (axiomLeft declaration)]
    ]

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
         in -- The object of a declaration that stays the same is the old
            -- one, as in 'Aihc.Fc.Tidy.tidyRewritten'.
            (if decl' == decl then decl else decl', walkReport)
      -- The threads share the facts of the program. They are evaluated
      -- first, so that no two threads evaluate the same fact.
      shared = evaluateTypeEnv (envTypes env) `seq` evaluateArityTypes (envSigs env) `seq` envNewtypes env `seq` envDiverging env
      walked = shared `seq` parallelMap walk versioned
      expanded = map fst walked
      report = List.foldl' addEtaReports (EtaReport 0 0 0) (map snd walked)
      decls = dropIdleCopies env copies expanded
   in (program {programDecls = decls}, report)

-- | The arity type of every top-level value, in dependency order: a value
-- is analysed after the values it names, so a call of one knows how many
-- arguments it still takes. The values of a recursive group get their
-- arities from the iteration of 'groupArities', as a local group does.
-- A group of state monad functions calls its members in the tails of
-- result closures. Under the guess that each member takes the state, such
-- a call is short of the state and is a cheap partial application.
--
-- The entries of the map are lazy, and an entry reads only the entries of
-- the values that its body names. Thus the threads find the arity types in
-- parallel. A thread evaluates all the arity types of a component before it
-- stores them, because the evaluation of shared lazy data is costly.
valueSignatures :: Env -> [Decl] -> Env
valueSignatures env decls =
  evaluateTypeEnv (envTypes env) `seq` envNewtypes env `seq` envDiverging env `seq` named `seq` evaluateInOrder (map snd components) `seq` final
  where
    final = env {envSigs = LazyMap.union (LazyMap.fromList [(name, types Map.! name) | (members, types) <- components, name <- members]) (envSigs env)}
    -- The names of each component, and the arity types of its values.
    components = map component (stronglyConnComp graph)
    declarations = [declaration | DeclVal declaration <- decls]
    names = Set.fromList (map valName declarations)
    graph =
      [ (declaration, valName declaration, callees)
      | (declaration, callees) <- zip declarations named
      ]
    named = parallelMap (Set.toList . Set.intersection names . valueReferences . valBody) declarations
    component scc =
      case scc of
        AcyclicSCC declaration ->
          ([valName declaration], evaluated (Map.singleton (valName declaration) (declarationArityType declaration)))
        CyclicSCC members ->
          ( map valName members,
            evaluated (groupArities final [(valName declaration, valType declaration, valBody declaration) | declaration <- members] (\inner name ty body -> safeArity (oneShotResult inner name body (trimArityType inner ty (arityType inner body)))))
          )
    evaluated types = evaluateArityTypes types `seq` types
    declarationArityType declaration =
      oneShotResult final (valName declaration) (valBody declaration) $
        trimArityType
          final
          (valType declaration)
          (arityType final (valBody declaration))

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
