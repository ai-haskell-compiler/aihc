{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | Demand analysis for System FC, and the two rewrites that use it.
--
-- A lazy language builds a thunk for every argument and every let that
-- is not a value, and enters it later. When the function always evaluates
-- the argument, or the body always evaluates the let, the thunk is pure
-- cost: the value is computed once either way, and the thunk only delays
-- it. This pass finds those places and evaluates the expression up front
-- with a case:
--
-- > let y = double n in case y of ...   ==>  case double n of y { _ -> case y of ... }
-- > loop (I# m) (add acc n)             ==>  case add acc n of a { _ -> loop (I# m) a }
--
-- Both are equalities of values: when the function or the body is strict,
-- the result is undefined exactly when the argument is, so the case
-- changes nothing but the order of evaluation and the number of thunks.
--
-- == The analysis
--
-- 'strictIn' gives the free variables that an expression evaluates to
-- weak-head normal form whenever the expression itself is evaluated. A
-- variable evaluates itself. A lambda evaluates nothing, because it is a
-- value. A case evaluates its scrutinee and what every alternative
-- evaluates. A let evaluates its right-hand side when its body evaluates
-- the binder, or when the binder is unlifted. A saturated call of a
-- function with a known signature evaluates the arguments the signature
-- calls strict. A call of anything else evaluates only its head.
--
-- The default alternative of a case on a variable knows that the
-- variable has none of the constructors of the other alternatives. A
-- later case on the variable has alternatives for these constructors
-- that cannot run, and they do not count in what every alternative
-- evaluates. A saturated call of a local function gives these facts of
-- an argument variable to the parameter, and walks the body again. A
-- shared match failure needs this: its body has a case on a value that
-- the caller already took apart, as in this inlined @integerMul@:
--
-- > let fail x1 = case x1 of { IS f -> multiplyByInt# y f; _ -> case y of ... }
-- > in case x of { IS l -> case y of { ...; _ -> fail x }; _ -> fail x }
--
-- The second call cannot get to the 'IS' alternative, which does not
-- evaluate @y@. Thus the function is strict in @y@.
--
-- The 'Signature' of a function has one 'Demand' per manifest lambda: the
-- parameter is 'Strict' when the body evaluates it. Top-level values get
-- their signatures in dependency order, and a recursive group gets a
-- fixpoint that starts from the strict guess and weakens until it holds.
-- The guess is what makes an accumulating loop strict in its accumulator:
-- the base case returns it, and the recursive case passes it to a call
-- that the guess already calls strict. A base case that drops the
-- accumulator weakens the guess to lazy, and the argument stays a thunk.
-- Local functions, recursive or not, get signatures the same way.
--
-- A strict parameter whose type has one constructor, and that the body
-- takes apart with a case or gives to a parameter with the 'Product'
-- shape, gets the 'Product' shape. The binder of
-- a case on the parameter is an alias of it. The
-- worker/wrapper pass, "Aihc.Fc.WorkerWrapper", passes the fields of such
-- a parameter in its place.
--
-- An @IO@ effect that can throw ends the facts: the code after it can
-- never run, thus that code gives no strictness (see 'mayThrow').
--
-- Field demands describe product cases that every path reaches.
-- The analysis does not track divergence. A branch that calls @error@
-- therefore contributes no strictness facts.
--
-- == Where the result lives
--
-- Nowhere. The signatures are computed by the pass and thrown away when
-- it ends; the strict lets and strict arguments are the result, written
-- into the program as cases. This is the same choice the arity pass makes
-- for arity: a fact that lives in the syntax cannot go stale under the
-- other passes, and the golden fixtures pin it with nothing else to check.
--
-- == The types
--
-- A case needs the type of its scrutinee for the binder and the type of
-- its result. Neither is written on an expression, so the walk carries
-- the type of the expression it is in down from the declared type of the
-- value, through lambdas, type lambdas, lets, casts and alternatives, and
-- reads the types of arguments off the type of the head of a call. Where
-- the type is unknown, no rewrite happens.
module Aihc.Fc.Demand
  ( DemandReport (..),
    DemandRewrites (..),
    demandProgram,
    Demand (..),
    DemandShape (..),
    isStrict,
    Signature (..),
    Signatures,
    topLevelSignatures,
    topLevelStrictness,
    evaluateSignatures,
    topLevelSignaturesWith,
    topValueNames,
    functionSignature,
    recursiveSignatures,
    productConstructor,
    sumConstructors,
    hasStrictLiftedField,
    staysWhole,
    maxWorkerArguments,
    buildProduct,
    splitTypeApplication,
    strictLiftedVariables,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Simplify.Primitive (safePrimitiveCall)
import Aihc.Fc.Simplify.View (isTrivial)
import Aihc.Fc.Size (isLiftedRepresentation, isLiftedType, isStrictBinder)
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyDeclaration, tidyProgramImports)
import Aihc.Fc.Traverse (keepUnchanged)
import Aihc.Fc.TypeOf (TypeEnv (..), canBeEquality, evaluateTypeEnv, coercionEndpoints, exprType, extendBinder, extendBinders, foreignArgumentTypes, lookupHeaderType, reduceType, reducedTypeHead, repOf, substType, typeEnvFromProgram, viewForAll, viewForAllUnreduced, viewFun)
import Aihc.Fc.Views (castedSpine, collectSpine, exprMentions, exprValueNames, isConstructorName, maxLocalUnique)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Aihc.Util.Parallel (parallelMap)
import Control.Applicative ((<|>))
import Control.Monad (guard)
import Control.Monad.Trans.State.Strict (State, gets, modify', runState, state)
import Data.Either (rights)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.IntSet qualified as IntSet
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | What a function does with one parameter when it is called with every
-- parameter.
data Demand
  = -- | The body may or may not evaluate the parameter.
    Lazy
  | -- | The body evaluates the parameter to weak-head normal form on
    -- every path. The shape is lazy. It costs more walks of the body, and
    -- only the worker/wrapper pass reads it.
    Strict DemandShape
  deriving (Eq, Ord, Show)

-- | What a body that evaluates a parameter on every path does with it.
data DemandShape
  = -- | No case is known to take the parameter apart.
    Whole
  | -- | A case in the body takes the parameter apart. Its type has one
    -- constructor, which 'productConstructor' can take apart and build
    -- again.
    Product
  | -- | The body also evaluates these fields on every path.
    ProductFields ![Demand]
  deriving (Eq, Ord, Show)

-- | Whether a demand evaluates the parameter. The test does not compute
-- the shape.
isStrict :: Demand -> Bool
isStrict demand =
  case demand of
    Lazy -> False
    Strict _ -> True

-- | One demand per manifest lambda of a function.
newtype Signature = Signature {signatureDemands :: [Demand]}
  deriving (Eq, Show)

type Signatures = Map Name Signature

-- | Evaluate each demand of each signature, and give the signatures. The
-- signatures of a recursive group refer to each other through lazy
-- values. Threads that share the signatures must not evaluate them at
-- the same time, so the caller evaluates them first.
evaluateSignatures :: Signatures -> Signatures
evaluateSignatures signatures = Map.foldr (\signature rest -> demands (signatureDemands signature) `seq` rest) () signatures `seq` signatures
  where
    demands = List.foldl' (\() demand -> evaluateDemand demand) ()
    evaluateDemand demand =
      case demand of
        Strict (ProductFields fields) -> demands fields
        Strict _ -> ()
        Lazy -> ()

-- | The rewrites that the pass can use. Strict arguments can need
-- continuation frames. Closed arguments stay lazy so that their case
-- binders do not prevent constant lifting of an outer constructor.
data DemandRewrites
  = StrictLetsOnly
  | StrictLetsAndArguments
  | -- | Strict lets, and the strict arguments of a call of a function of an
    -- enclosing recursive group only. Such a call is a loop step, and a
    -- lazy accumulator there makes a chain of thunks.
    StrictLetsAndLoopArguments
  deriving (Eq, Show)

-- | What the pass did.
data DemandReport = DemandReport
  { -- | Top-level values with at least one strict parameter.
    reportStrictValues :: !Int,
    -- | Lets that became cases.
    reportStrictLets :: !Int,
    -- | Arguments that are evaluated before their call.
    reportStrictArguments :: !Int
  }
  deriving (Eq, Show)

-- | Find the signatures of every value.
-- Evaluate strict lets and selected strict arguments of saturated calls.
demandProgram :: PackageId -> DemandRewrites -> Program -> (Program, DemandReport)
demandProgram primPackage rewrites program =
  let types = typeEnvFromProgram primPackage program
      signatures = topLevelStrictness types (programDecls program)
      env = (analysisEnv types signatures) {envRewrites = rewrites, envMentions = Just (localMentions (programDecls program))}
      supply = maxLocalUnique program + 1
      -- Each declaration gets its own supply from the same start. A local
      -- name only has to be unique in its own declaration, and the tidy
      -- at the end gives the same names as one supply for all.
      rewriteOne decl =
        let (decl', final) = runState (keepUnchanged (gets (\st -> (dsStrictLets st, dsStrictArguments st))) (rewriteDecl env) decl) (DemandState supply 0 0)
         in (tidyDeclaration decl', dsStrictLets final, dsStrictArguments final)
      -- The threads share the facts of the program. They are evaluated
      -- first, so that no two threads evaluate the same fact.
      shared = evaluateTypeEnv types `seq` evaluateSignatures signatures `seq` maybe () (`seq` ()) (envMentions env)
      rewritten = shared `seq` parallelMap rewriteOne (programDecls program)
      decls = [decl | (decl, _, _) <- rewritten]
      strictLets = sum [count | (_, count, _) <- rewritten]
      strictArguments = sum [count | (_, _, count) <- rewritten]
      strictValues = length [() | signature <- Map.elems signatures, any isStrict (signatureDemands signature)]
      report = DemandReport strictValues strictLets strictArguments
   in -- A pass that rewrites nothing leaves each body as it is, so it does
      -- not tidy the program again.
      if strictLets == 0 && strictArguments == 0
        then (program, report)
        else (tidyProgramImports program {programDecls = decls}, report)

-- * Signatures

data Env = Env
  { -- | The types in scope. The analysis reads them only for the
    -- representation of a binder, so an extension is lazy.
    envTypes :: TypeEnv,
    -- | The signatures of the top-level values and of the local functions
    -- in scope.
    envSignatures :: !Signatures,
    envRewrites :: !DemandRewrites,
    -- | The free variables that the body of each local function in scope
    -- evaluates, with the number of its parameters. A saturated call
    -- evaluates the body, thus it evaluates these variables too. A join
    -- point that shares the failure of a match is such a function.
    envEvaluates :: !(Map Name (Int, Set Name)),
    -- | The parameters and the body of each local function in scope. A
    -- call can walk the body again with what it knows about the
    -- arguments.
    envBodies :: !(Map Name ([Binder], Expr)),
    -- | The free variables that the right-hand side of each lazy let in
    -- scope evaluates, when it is not a function. An evaluation of the
    -- binder evaluates the right-hand side, thus it evaluates these
    -- variables too. See 'letEnv'.
    envThunks :: !(MonoidMap Name (Set Name)),
    -- | The constructors that each variable in scope cannot have. The
    -- default alternative of a case on a variable knows that the variable
    -- has none of the constructors of the other alternatives.
    envExcluded :: !(MonoidMap Name (Set AltCon)),
    -- | If True, a call of a local function can walk its body again.
    -- A walk of a body sets it to False, so that a chain of calls cannot
    -- walk each body more than one time for each call.
    envRefine :: !Bool,
    -- | The functions of the enclosing recursive groups: the top-level
    -- value itself and the binders of each enclosing @rec@.
    envLoops :: !(Set Name),
    -- | The names that the right-hand side of each local binder mentions.
    -- Two binders of the same name get the union of their names. A walk
    -- for a variable can pass over a right-hand side that does not
    -- mention the variable. 'Nothing' gives no names, and each walk then
    -- enters each right-hand side.
    envMentions :: !(Maybe (Map Name (Set Name))),
    -- | The guesses for the local recursive groups inside the members of a
    -- group that 'fixRecursive' solves now. A group that is not in the map
    -- starts from the optimistic guess. While this is 'Just', 'analyse'
    -- does not solve a nested group. It uses the guess, and it gives
    -- the new result of the group in 'factGroups'. See 'fixRecursive'.
    envNested :: !(Maybe (Map Name GroupInfo))
  }

-- | The signature of a local recursive function, and the number of its
-- parameters with the free variables that its body evaluates.
type GroupInfo = (Signature, (Int, Set Name))

-- | An environment for the analysis only, with the given signatures.
analysisEnv :: TypeEnv -> Signatures -> Env
analysisEnv types signatures =
  Env
    { envTypes = types,
      envSignatures = signatures,
      envRewrites = StrictLetsOnly,
      envEvaluates = Map.empty,
      envBodies = Map.empty,
      envThunks = MonoidMap.empty,
      envExcluded = MonoidMap.empty,
      envRefine = True,
      envLoops = Set.empty,
      envMentions = Nothing,
      envNested = Nothing
    }

extendType :: Env -> Binder -> Env
extendType env binder = env {envTypes = extendBinder (envTypes env) binder}

extendTypes :: Env -> [Binder] -> Env
extendTypes env binders =
  case binders of
    [] -> env
    _ -> env {envTypes = extendBinders (envTypes env) binders}

-- | The signature of every top-level value, in dependency order, so that
-- a value sees the signatures of the values it calls.
--
-- The signatures start with those of the imported values that the
-- environment knows. See 'importStrictParameters'.
--
-- The map is lazy in the signatures. A pass that reads the signatures of
-- only some values, as the inliner does, then analyses only these values
-- and the values that their signatures depend on.
topLevelSignatures :: TypeEnv -> [Decl] -> Signatures
topLevelSignatures types decls = topLevelSignaturesWith types (topValueNames decls)

-- | 'topLevelSignatures' without the shapes. A pass that only asks which
-- parameters are strict uses these signatures. Their evaluation does not
-- compute a shape, and they do not keep the bodies in memory.
topLevelStrictness :: TypeEnv -> [Decl] -> Signatures
topLevelStrictness types decls = LazyMap.map strictOnlySignature (topLevelSignatures types decls)

-- | Each top-level value with the value names that its body uses
-- ('exprValueNames'). A pass that needs these names for more than one
-- purpose computes the list one time and gives it to each user.
topValueNames :: [Decl] -> [(ValDecl, Set Name)]
topValueNames decls = [(declaration, exprValueNames (valBody declaration)) | DeclVal declaration <- decls]

-- | 'topLevelSignatures' from the values and the names that their bodies
-- use, as 'topValueNames' gives them.
topLevelSignaturesWith :: TypeEnv -> [(ValDecl, Set Name)] -> Signatures
topLevelSignaturesWith types valueNames = List.foldl' addComponent imported (stronglyConnComp graph)
  where
    imported = Map.map (Signature . map (\strict -> if strict then Strict Whole else Lazy)) (teStrictParameters types)
    names = Set.fromList (map (valName . fst) valueNames)
    graph =
      [ (declaration, valName declaration, Set.toList (Set.intersection names used))
      | (declaration, used) <- valueNames
      ]
    addComponent current component =
      case component of
        AcyclicSCC declaration ->
          LazyMap.insert (valName declaration) (lambdaSignature (analysisEnv types current) (valBody declaration)) current
        CyclicSCC members ->
          let fixed = fixSignatures (analysisEnv types current) [(valName declaration, valBody declaration) | declaration <- members]
           in List.foldl' (\signatures declaration -> LazyMap.insert (valName declaration) (LazyMap.findWithDefault (Signature []) (valName declaration) fixed) signatures) current members

-- | The signature of a local function, with the signatures in scope.
functionSignature :: TypeEnv -> Signatures -> Expr -> Signature
functionSignature types scope = lambdaSignature (analysisEnv types scope)

-- | The signatures in scope under a local recursive group: those of the
-- members added to those given.
recursiveSignatures :: TypeEnv -> Signatures -> [(Name, Expr)] -> Signatures
recursiveSignatures types scope = fixSignatures (analysisEnv types scope)

-- | The signature of a function body: one demand per lambda it exposes.
lambdaSignature :: Env -> Expr -> Signature
lambdaSignature env = fst . lambdaStrictness env

-- | The signature of a function, and the free variables that its body
-- evaluates.
lambdaStrictness :: Env -> Expr -> (Signature, Set Name)
lambdaStrictness env expr =
  let (binders, body) = collectLambdas expr
   in finishStrictness env expr (strictIn (extendTypes env binders) body)

-- | The signature and the evaluated free variables of a function, from
-- the variables that its body evaluates.
finishStrictness :: Env -> Expr -> Set Name -> (Signature, Set Name)
finishStrictness env expr strict =
  let (binders, body) = collectLambdas expr
      -- The kinds of the type variables give the representation of a
      -- parameter type.
      inner = extendTypes env (lambdaTypeBinders expr)
      demand binder
        | Set.notMember (binderName binder) strict = Lazy
        | otherwise = Strict (shape binder)
      shape binder
        | Just (con, _, _) <- productConstructor (envTypes inner) (binderType binder),
          takenApart inner (binderName binder) con body =
            productShape inner (binderName binder) con body
        | otherwise = Whole
   in (Signature (map demand binders), strict `Set.difference` Set.fromList (map binderName binders))

-- | Field demands from a case that every path reaches. A lazy binding
-- contributes no field demand. Unknown calls retain only the outer demand.
productShape :: Env -> Name -> Name -> Expr -> DemandShape
productShape env name con body = maybe Product ProductFields (fields env (Set.singleton name) body)
  where
    fields current aliases expression = case expression of
      ExCase scrutinee binder alternatives
        | ExVar found <- scrutinee,
          Set.member found aliases,
          [alternative] <- NE.toList alternatives,
          altCon alternative == AltData con ->
            let inner = extendTypes current (altTypeBinders alternative)
                demands = signatureDemands (lambdaSignature inner (foldr ExLam (altRhs alternative) (altBinders alternative)))
             in Just [if beforeEffects current (binderName field) (altRhs alternative) then demand else Lazy | (field, demand) <- zip (altBinders alternative) demands]
        | passive scrutinee ->
            let inner = case scrutinee of
                  ExVar found | Set.member found aliases -> aliases <> foldMap (Set.singleton . binderName) binder
                  _ -> aliases
             in foldl1 meetFields <$> traverse (fields current inner . altRhs) alternatives
      ExLet (Bind binder rhs) inner
        | not (isStrictBinder (envTypes current) binder) -> fields (lazySignature current binder rhs) aliases inner
      ExUnpack typeBinder _ _ inner -> fields (extendTypes current [typeBinder]) aliases inner
      ExRec binds inner -> fields (lazyRecursiveSignatures current binds) aliases inner
      ExCast inner _ -> fields current aliases inner
      ExPack _ _ inner -> fields current aliases inner
      _ -> Nothing
    -- A new field case must not move before a state operation.
    beforeEffects current field expression = case expression of
      ExVar found -> found == field
      ExCase (ExVar found) _ _ | found == field -> True
      ExCase scrutinee _ alternatives | passive scrutinee -> all (beforeEffects current field . altRhs) alternatives
      ExLet (Bind binder _) inner | not (isStrictBinder (envTypes current) binder) -> beforeEffects current field inner
      ExUnpack typeBinder _ _ inner -> beforeEffects (extendTypes current [typeBinder]) field inner
      ExRec _ inner -> beforeEffects current field inner
      ExCast inner _ -> beforeEffects current field inner
      ExPack _ _ inner -> beforeEffects current field inner
      _ -> False
    passive ExVar {} = True
    passive ExLit {} = True
    passive _ = False
    meetFields = zipWith meetDemand
    meetDemand Lazy _ = Lazy
    meetDemand _ Lazy = Lazy
    meetDemand (Strict left) (Strict right) = Strict (meetShape left right)
    meetShape (ProductFields left) (ProductFields right) = ProductFields (meetFields left right)
    meetShape Whole _ = Whole
    meetShape _ Whole = Whole
    meetShape _ _ = Product

-- | Whether the body takes the parameter apart.
isProduct :: Demand -> Bool
isProduct demand =
  case demand of
    Lazy -> False
    Strict Whole -> False
    Strict Product -> True
    Strict (ProductFields _) -> True

-- | The type binders of a function, through lambdas and casts.
lambdaTypeBinders :: Expr -> [Binder]
lambdaTypeBinders expr =
  case expr of
    ExLam _ body -> lambdaTypeBinders body
    ExTyLam binder body -> binder : lambdaTypeBinders body
    ExCast body _ -> lambdaTypeBinders body
    _ -> []

-- | Whether the expression takes the variable apart somewhere: a case on
-- the variable has an alternative for the constructor, or a saturated
-- call gives the variable to a parameter that has the 'Product'
-- shape. The binder of a case on the variable is the same value, so a
-- case on that binder, or a call with it, counts too. A bang pattern
-- and the @Strict@ extension give this shape: the case of the pattern
-- evaluates the parameter, and the later match takes apart the binder of
-- that case.
--
-- A call counts because the callee gets a worker of its own. Before the
-- inliner runs, a function on @Int@ often only gives its parameter to
-- such calls, for example to @+@ of the @Num Int@ instance.
--
-- The test walks the expression two times. The first walk uses only the
-- signatures that are in scope before the walk. It does not compute the
-- signature of a local function of the expression. If the first walk
-- finds no case or call that takes the variable apart, the second walk
-- also computes these signatures. Each find of the first walk is also a
-- find of the second walk. Thus, the result is the same as the result of
-- the second walk alone.
--
-- A chain of local functions can give the variable from each function to
-- the next function. Without the first walk, the analysis of each
-- function then computes the signature of the next function two times:
-- one time in 'strictIn', and one time here. The cost doubles at each
-- function of the chain. A long chain of string comparisons gives such a
-- chain of join points.
takenApart :: Env -> Name -> Name -> Expr -> Bool
takenApart env name con expr = walk False || walk True
  where
    walk local = takenApartWalk local con env (Set.singleton name) expr

-- | One walk of 'takenApart'. If @local@ is False, the walk does not
-- compute the signatures of the local functions of the expression. It
-- removes their names from the signatures in scope, so that a call of a
-- local function never gets the signature of another value.
takenApartWalk :: Bool -> Name -> Env -> Set Name -> Expr -> Bool
takenApartWalk local con = go
  where
    bindLet env binder rhs
      | local = lazySignature env binder rhs
      | otherwise = env {envSignatures = Map.delete (binderName binder) (envSignatures env)}
    bindRec env binds
      | local = lazyRecursiveSignatures env binds
      | otherwise = env {envSignatures = List.foldl' (\current bind -> Map.delete (binderName (bindBinder bind)) current) (envSignatures env) binds}
    go env aliases expr =
      case expr of
        ExCase scrutinee binder (NE.toList -> alternatives) ->
          let aliased = isVariable aliases scrutinee
              inner = if aliased then foldl' (\current named -> Set.insert (binderName named) current) aliases binder else aliases
           in (aliased && any ((== AltData con) . altCon) alternatives)
                || go env aliases scrutinee
                || any (go env inner . altRhs) alternatives
        ExLam _ body -> go env aliases body
        ExTyLam _ body -> go env aliases body
        ExLet (Bind binder rhs) body -> goRhs env aliases binder rhs || go (bindLet env binder rhs) aliases body
        ExUnpack _ binder package body -> goRhs env aliases binder package || go (bindLet env binder package) aliases body
        ExRec binds body ->
          let inner = bindRec env binds
           in any (\bind -> goRhs inner aliases (bindBinder bind) (bindRhs bind)) binds || go inner aliases body
        ExApp {} -> goCall env aliases expr
        ExTyApp {} -> goCall env aliases expr
        ExAbsurd scrutinee _ -> go env aliases scrutinee
        ExCast body _ -> go env aliases body
        ExPack _ _ body -> go env aliases body
        ExForeignCall _ _ arguments -> any (go env aliases) arguments
        _ -> False
    -- A right-hand side that mentions no alias cannot take one apart: a
    -- case needs an alias as its scrutinee, a call needs an alias as an
    -- argument, and only such a case makes a new alias.
    goRhs env aliases binder rhs =
      case envMentions env >>= Map.lookup (binderName binder) of
        Just mentioned | Set.disjoint mentioned aliases -> False
        _ -> go env aliases rhs
    goCall env aliases expr =
      let (function, arguments) = castedSpine expr
          values = rights arguments
          -- The signature of a local function is lazy, and its computation
          -- walks the body of the function again. The test of the
          -- arguments comes first, so that a call without the variable
          -- does not compute the signature.
          given = case function of
            ExVar callee
              | any (isAlias aliases) values,
                Just signature <- Map.lookup callee (envSignatures env),
                length values >= length (signatureDemands signature) ->
                  or [isProduct demand && isAlias aliases value | (value, demand) <- zip values (signatureDemands signature)]
            _ -> False
       in given || go env aliases function || any (go env aliases) values
    -- A variable that a cast changes can have another type than the
    -- parameter, so only the variable itself counts in a call.
    isAlias aliases value =
      case value of
        ExVar var -> Set.member var aliases
        _ -> False
    isVariable aliases scrutinee =
      case scrutinee of
        ExVar var -> Set.member var aliases
        ExCast inner _ -> isVariable aliases inner
        _ -> False

-- | The names that the right-hand side of each local binder of the
-- declarations mentions. One walk from the leaves up gives the names of
-- each right-hand side, so the cost does not grow with the depth of the
-- local functions.
localMentions :: [Decl] -> Map Name (Set Name)
localMentions decls = snd (List.foldl' declaration (Set.empty, Map.empty) decls)
  where
    declaration (_, found) decl =
      case decl of
        DeclVal value -> go found (valBody value)
        _ -> (Set.empty, found)
    record binder names = Map.insertWith Set.union (binderName binder) names
    go found expr =
      case expr of
        ExVar name -> (Set.singleton name, found)
        ExLit {} -> (Set.empty, found)
        ExCoercion {} -> (Set.empty, found)
        ExApp function argument -> both found function argument
        ExTyApp function _ -> go found function
        ExLam _ body -> go found body
        ExTyLam _ body -> go found body
        ExLet (Bind binder rhs) body ->
          let (rhsNames, afterRhs) = go found rhs
              (bodyNames, afterBody) = go (record binder rhsNames afterRhs) body
           in (Set.union rhsNames bodyNames, afterBody)
        ExUnpack _ binder package body ->
          let (packageNames, afterPackage) = go found package
              (bodyNames, afterBody) = go (record binder packageNames afterPackage) body
           in (Set.union packageNames bodyNames, afterBody)
        ExRec binds body ->
          let step (names, current) bind =
                let (rhsNames, after) = go current (bindRhs bind)
                 in (Set.union names rhsNames, record (bindBinder bind) rhsNames after)
              (bindNames, afterBinds) = List.foldl' step (Set.empty, found) binds
              (bodyNames, afterBody) = go afterBinds body
           in (Set.union bindNames bodyNames, afterBody)
        ExCase scrutinee _ alternatives ->
          List.foldl'
            (\(names, current) alternative -> let (altNames, after) = go current (altRhs alternative) in (Set.union names altNames, after))
            (go found scrutinee)
            alternatives
        ExAbsurd scrutinee _ -> go found scrutinee
        ExCast body _ -> go found body
        ExPack _ _ body -> go found body
        ExForeignCall _ _ arguments ->
          List.foldl' (\(names, current) argument -> let (argNames, after) = go current argument in (Set.union names argNames, after)) (Set.empty, found) arguments
    both found left right =
      let (leftNames, afterLeft) = go found left
          (rightNames, afterRight) = go afterLeft right
       in (Set.union leftNames rightNames, afterRight)

-- | The signatures in scope under a let, as 'bindSignature' gives them,
-- but computed only when a call of the function needs them.
lazySignature :: Env -> Binder -> Expr -> Env
lazySignature env binder rhs
  | Just alias <- aliasedFunction rhs = bindAlias env binder alias
  | null (fst (collectLambdas rhs)) = env
  | otherwise = env {envSignatures = LazyMap.insert (binderName binder) (lambdaSignature env rhs) (envSignatures env)}

-- | The signatures in scope under a recursive group, as
-- 'bindRecursiveSignatures' gives them, but computed only when a call of
-- a member needs them.
lazyRecursiveSignatures :: Env -> [Bind] -> Env
lazyRecursiveSignatures env binds =
  let (fixed, evaluates) = fixRecursive env [(binderName (bindBinder bind), bindRhs bind) | bind <- binds]
      members = [(name, LazyMap.findWithDefault (Signature []) name fixed) | bind <- binds, let name = binderName (bindBinder bind)]
   in env
        { envSignatures = List.foldl' (\current (name, signature) -> LazyMap.insert name signature current) (envSignatures env) members,
          envEvaluates = LazyMap.union evaluates (envEvaluates env)
        }

-- | The one constructor of a type that a worker can take apart and build
-- again, with the type arguments of the type and the types of the
-- fields. The type is a lifted data type with one constructor and no
-- existential type or equality, and the constructor has at least one
-- field. A worker that builds the value again from its fields evaluates
-- each lifted strict field first, see 'buildProduct'. A class dictionary
-- is not taken apart, because a worker would take every method as a
-- parameter.
productConstructor :: TypeEnv -> Type -> Maybe (Name, [Type], [Type])
productConstructor env ty = do
  -- Most types fail a test of the head, so the reduction of the type comes
  -- after these tests.
  tyConHead <- reducedTypeHead env ty
  guard (not ("$Dict$" `T.isPrefixOf` nameText tyConHead))
  [_] <- Map.lookup tyConHead (teDataCons env)
  (arguments, constructors) <- plainConstructors env ty
  [(con, fields)] <- Just constructors
  guard (not (null fields))
  pure (con, arguments, fields)

-- | The constructors of a lifted data type with more than one
-- constructor, each with the types of its fields, and the type arguments
-- of the type. No constructor has an existential type or an equality, and
-- one or more constructors have a field. The number of constructors is
-- not more than the given limit.
sumConstructors :: TypeEnv -> Int -> Type -> Maybe ([Type], [(Name, [Type])])
sumConstructors env limit ty = do
  tyConHead <- reducedTypeHead env ty
  found <- length <$> Map.lookup tyConHead (teDataCons env)
  guard (found > 1 && found <= limit)
  (arguments, constructors) <- plainConstructors env ty
  guard (not (all (null . snd) constructors))
  pure (arguments, constructors)

-- | The type arguments of a lifted data type and its constructors, when
-- no constructor has an existential type or an equality.
plainConstructors :: TypeEnv -> Type -> Maybe ([Type], [(Name, [Type])])
plainConstructors env ty = do
  let reduced = reduceType env ty
  (tyCon, arguments) <- splitTypeApplication reduced
  guard (isLiftedType env reduced)
  cons <- Map.lookup tyCon (teDataCons env)
  constructors <- traverse (constructorFields arguments) cons
  pure (arguments, constructors)
  where
    constructorFields arguments con = do
      conType <- lookupHeaderType env con
      instantiated <- instantiate conType arguments
      let (fields, result) = arrows instantiated
      guard (not (any isEquality fields))
      guard (isResult result)
      pure (con, fields)
    instantiate current arguments =
      case arguments of
        [] -> Just current
        argument : rest -> do
          (binder, body) <- viewForAll env current
          instantiate (substType (binderName binder) argument body) rest
    arrows current =
      case viewFun env current of
        Just (_, _, argument, result) -> let (fields, final) = arrows result in (argument : fields, final)
        Nothing -> ([], current)
    isEquality field =
      canBeEquality env field && case reduceType env field of
        TyEq {} -> True
        _ -> False
    isResult result = isNothing (viewForAllUnreduced env result)

-- | Whether a constructor has a strict field of a lifted type. A value
-- that is built again from such fields must evaluate them first.
hasStrictLiftedField :: TypeEnv -> Name -> [Type] -> Bool
hasStrictLiftedField env con fields =
  or
    [ isLiftedType env field
    | (position, field) <- zip [0 ..] fields,
      position `IntSet.member` strict
    ]
  where
    strict = MonoidMap.get con (teConStrictFields env)

-- | Whether a worker takes a value of a constructor apart only where it
-- never needs the value whole, and only while it keeps few parameters. This
-- is a constructor with a lifted strict field, or with many fields. Such a
-- value often goes on to other functions as it is, and the worker then
-- builds it again for each of them. A record with 70 fields costs 71 words
-- each time. Also, each call of a worker with 70 parameters must move them
-- all.
staysWhole :: TypeEnv -> Name -> [Type] -> Bool
staysWhole env con fields = length fields > maxWorkerArguments || hasStrictLiftedField env con fields

-- | The most parameters that a worker can have when it takes the fields of
-- a constructor for which 'staysWhole' holds. GHC uses the same limit
-- (@-fmax-worker-args@).
maxWorkerArguments :: Int
maxWorkerArguments = 10

-- | The constructor applied to its type arguments and its fields, where
-- each field has its type. A lifted strict field that is a variable is
-- evaluated first, because the constructor must get a value there. The
-- fields of a worker come from a value that was taken apart, so each
-- evaluation only finds a value.
buildProduct :: TypeEnv -> Name -> [Type] -> [(Type, Expr)] -> Expr
buildProduct env con arguments fields =
  foldr evaluate application (strictLiftedVariables env con fields)
  where
    application = List.foldl' ExApp (List.foldl' ExTyApp (ExVar con) arguments) (map snd fields)
    evaluate name inner = ExCase (ExVar name) Nothing (Alt AltDefault [] [] inner NE.:| [])

-- | The variables among the fields of a constructor that are in a lifted
-- strict field. Each field has its type.
strictLiftedVariables :: TypeEnv -> Name -> [(Type, Expr)] -> [Name]
strictLiftedVariables env con fields =
  [ name
  | (position, (ty, ExVar name)) <- zip [0 ..] fields,
    position `IntSet.member` strict,
    isLiftedType env ty
  ]
  where
    strict = MonoidMap.get con (teConStrictFields env)

-- | A type constructor applied to type arguments.
splitTypeApplication :: Type -> Maybe (Name, [Type])
splitTypeApplication ty =
  case ty of
    TyCon name -> Just (name, [])
    TyApp function argument -> (\(name, arguments) -> (name, arguments <> [argument])) <$> splitTypeApplication function
    _ -> Nothing

-- | The binders a function takes, through type lambdas and casts, and the
-- body under them. Casts are transparent because a coercion runs no code.
collectLambdas :: Expr -> ([Binder], Expr)
collectLambdas expr =
  case expr of
    ExLam binder body -> let (binders, inner) = collectLambdas body in (binder : binders, inner)
    ExTyLam _ body -> collectLambdas body
    ExCast body _ -> collectLambdas body
    _ -> ([], expr)

-- | The signatures of a recursive group, added to the signatures in
-- scope. The iteration starts from the guess that every parameter is
-- strict and weakens it until the guess holds. The analysis is monotone,
-- so each step can only turn strict parameters lazy, and the iteration
-- ends after at most one step per parameter. The bound is a guard, not a
-- limit that is reached: past it every member is lazy in everything.
fixSignatures :: Env -> [(Name, Expr)] -> Signatures
fixSignatures env members = loop (0 :: Int) optimistic
  where
    arities = [(name, length (fst (collectLambdas rhs))) | (name, rhs) <- members]
    optimistic = Map.fromList [(name, Signature (replicate arity (Strict Whole))) | (name, arity) <- arities]
    pessimistic = Map.fromList [(name, Signature (replicate arity Lazy)) | (name, arity) <- arities]
    bound = 1 + sum (map snd arities)
    -- The iteration compares strictness only. A 'Product' shape
    -- of a member can come from a call of a member, so it could change
    -- after the strictness is stable. The members see each other as
    -- 'Whole' in the guess, and the result keeps the shapes that the
    -- last step gives with that guess. The other steps compute no shape.
    loop iteration current
      | iteration > bound = Map.union pessimistic (envSignatures env)
      | strictOnly next == current = Map.union next (envSignatures env)
      | otherwise = loop (iteration + 1) (strictOnly next)
      where
        inner = env {envSignatures = Map.union current (envSignatures env)}
        next = Map.fromList [(name, lambdaSignature inner rhs) | (name, rhs) <- members]
    strictOnly = Map.map strictOnlySignature

-- | The signatures in scope under a let: a right-hand side that is a
-- function adds one, and the free variables that its body evaluates.
bindSignature :: Env -> Binder -> Expr -> Env
bindSignature env binder rhs
  | Just alias <- aliasedFunction rhs = bindAlias env binder alias
  | null binders = env
  | otherwise =
      env
        { envSignatures = Map.insert name signature (envSignatures env),
          envEvaluates = Map.insert name (length binders, evaluates) (envEvaluates env),
          envBodies = Map.insert name (collectLambdas rhs) (envBodies env)
        }
  where
    name = binderName binder
    binders = fst (collectLambdas rhs)
    (signature, evaluates) = lambdaStrictness env rhs

-- | The function that a let names, if its right-hand side is only a
-- variable with type arguments. Full laziness leaves such a let when it
-- moves a local function to the top level.
aliasedFunction :: Expr -> Maybe Name
aliasedFunction expr =
  case expr of
    ExVar name -> Just name
    ExTyApp inner _ -> aliasedFunction inner
    _ -> Nothing

-- | A let of another name for a function gets what is known of that
-- function: its signature, what a call of it evaluates, and its body.
bindAlias :: Env -> Binder -> Name -> Env
bindAlias env binder alias =
  env
    { envSignatures = maybe id (LazyMap.insert name) (LazyMap.lookup alias (envSignatures env)) (envSignatures env),
      envEvaluates = maybe id (LazyMap.insert name) (LazyMap.lookup alias (envEvaluates env)) (envEvaluates env),
      envBodies = maybe id (LazyMap.insert name) (LazyMap.lookup alias (envBodies env)) (envBodies env)
    }
  where
    name = binderName binder

-- | The signatures in scope under a recursive group, and the free
-- variables that the body of each member evaluates.
bindRecursiveSignatures :: Env -> [Bind] -> Env
bindRecursiveSignatures env binds =
  let (signatures, evaluates) = fixRecursive env [(binderName (bindBinder bind), bindRhs bind) | bind <- binds]
   in env {envSignatures = signatures, envEvaluates = Map.union evaluates (envEvaluates env)}

-- | The signatures of a local recursive group, as 'fixSignatures' gives
-- them, and the free variables that the body of each member evaluates on
-- every call. A saturated call of a member then evaluates these variables
-- too, as a call of a local function that is not recursive does.
--
-- The free variables have their own fixpoint. It starts from the guess
-- that a member evaluates every free value of the group, and it removes
-- the variables that a step does not confirm. A loop such as
--
-- > let len = length line
-- >     go i | i + 1 >= len = ...
-- >          | otherwise = ... go (i + 1) ...
-- > in go 0
--
-- evaluates @len@ on every call: the base case compares it, and the
-- recursive case calls @go@, which the guess says evaluates it. Thus the
-- body of the let evaluates @len@, and the let becomes a case.
fixRecursive :: Env -> [(Name, Expr)] -> (Signatures, Map Name (Int, Set Name))
fixRecursive env members = loop (0 :: Int) optimistic optimisticEvaluates Map.empty
  where
    names = Set.fromList (map fst members)
    arities = [(name, length (fst (collectLambdas rhs))) | (name, rhs) <- members]
    universe = Set.unions (map (exprValueNames . snd) members) `Set.difference` names
    optimistic = Map.fromList [(name, Signature (replicate arity (Strict Whole))) | (name, arity) <- arities]
    pessimistic = Map.fromList [(name, Signature (replicate arity Lazy)) | (name, arity) <- arities]
    optimisticEvaluates = Map.fromList [(name, (arity, universe)) | (name, arity) <- arities]
    nothingEvaluated = Map.fromList [(name, (arity, Set.empty)) | (name, arity) <- arities]
    -- A nested group adds its own steps to the bound.
    bound nested = 1 + sum (map snd arities) + Set.size universe * length members + sum [length (signatureDemands signature) + Set.size evaluated | (signature, (_, evaluated)) <- Map.elems nested]
    -- The guesses of the nested groups are part of the state. One step of
    -- the loop walks the members once. A nested group does not start its
    -- own loop there. It gives its new result to the next step. Thus the
    -- cost of the loop is the number of steps times the size of the
    -- members, and it does not grow with the depth of the nesting.
    loop iteration current evaluates nested
      | iteration > bound nested = (Map.union pessimistic (envSignatures env), nothingEvaluated)
      | nextStrict == current && nextEvaluates == evaluates && nextNested == nested = (Map.union next (envSignatures env), evaluates)
      | otherwise = loop (iteration + 1) nextStrict nextEvaluates nextNested
      where
        inner =
          env
            { envSignatures = Map.union current (envSignatures env),
              envEvaluates = Map.union evaluates (envEvaluates env),
              envNested = Just nested
            }
        results =
          [ (name, (finishStrictness inner rhs (factStrict facts), factGroups facts))
          | (name, rhs) <- members,
            let (binders, body) = collectLambdas rhs
                facts = analyse (extendTypes inner binders) body
          ]
        next = Map.fromList [(name, signature) | (name, ((signature, _), _)) <- results]
        nextStrict = Map.map strictOnlySignature next
        nextEvaluates =
          Map.fromList
            [ (name, (arity, Set.intersection found guessed))
            | (name, ((_, found), _)) <- results,
              Just (arity, guessed) <- [Map.lookup name evaluates]
            ]
        -- A group that this step did not need keeps its last guess.
        nextNested = Map.union (Map.unionsWith meetGroupInfo [groups | (_, (_, groups)) <- results]) nested

-- | The result for a group that two walks of the same group gave: what both
-- confirm.
meetGroupInfo :: GroupInfo -> GroupInfo -> GroupInfo
meetGroupInfo (Signature left, (arity, leftEvaluates)) (Signature right, (_, rightEvaluates)) =
  (Signature (zipWith (\a b -> if isStrict a && isStrict b then Strict Whole else Lazy) left right), (arity, Set.intersection leftEvaluates rightEvaluates))

-- | A signature that only tells which parameters are strict.
strictOnlySignature :: Signature -> Signature
strictOnlySignature (Signature demands) = Signature [if isStrict demand then Strict Whole else Lazy | demand <- demands]

-- | The free variables an expression evaluates whenever it is evaluated.
strictIn :: Env -> Expr -> Set Name
strictIn env expr = factStrict (analyse env {envNested = Nothing} expr)

-- | What the analysis finds for an expression.
data Facts = Facts
  { -- | The free variables that the expression evaluates whenever it is
    -- evaluated.
    factStrict :: !(Set Name),
    -- | The new results of the nested recursive groups that the facts
    -- depend on, see 'envNested'.
    factGroups :: !(Map Name GroupInfo)
  }

-- | An expression that evaluates nothing.
noFacts :: Facts
noFacts = Facts Set.empty Map.empty

-- | The facts of an expression that evaluates the two parts.
bothFacts :: Facts -> Facts -> Facts
bothFacts (Facts leftStrict leftGroups) (Facts rightStrict rightGroups) =
  Facts (Set.union leftStrict rightStrict) (Map.unionWith meetGroupInfo leftGroups rightGroups)

-- | The facts of the code that runs after an effect has given the binders.
-- If the effect can throw, that code gives no strictness.
afterEffect :: Env -> [Binder] -> Expr -> Facts -> Facts
afterEffect env binders effect facts
  | Set.null (factStrict facts) = facts
  | mayThrow env binders effect = facts {factStrict = Set.empty}
  | otherwise = facts

-- | The facts of an expression without the given binders.
withoutBinders :: [Name] -> Facts -> Facts
withoutBinders names facts = facts {factStrict = List.foldl' (flip Set.delete) (factStrict facts) names}

-- | The facts of an expression. 'demandExpr' finds the same strictness
-- when it rewrites an expression, and the two walks share the rules
-- 'letEnv', 'caseScope', 'callDemands' and 'foreignEvaluates'.
--
-- This walk makes no expression and reads almost no type. It also does
-- not enter a part that gives no fact: the body of a lambda, a lazy
-- argument, a let that nothing evaluates, and the alternatives after
-- those that already have no variable in common.
--
-- If the environment has guesses for the nested groups, each guess that
-- the facts depend on has its new result in 'factGroups'. The
-- right-hand side of a let gives its groups there also when only
-- 'envThunks' uses its facts.
analyse :: Env -> Expr -> Facts
analyse env expr =
  case expr of
    ExVar name
      | isConstructorName name -> noFacts
      | otherwise -> Facts (Set.insert name (MonoidMap.get name (envThunks env))) Map.empty
    ExLit {} -> noFacts
    ExCoercion {} -> noFacts
    ExLam {} -> noFacts
    ExTyLam binder body -> analyse (extendType env binder) body
    ExCast body _ -> analyse env body
    ExPack _ _ body -> analyse env body
    ExAbsurd scrutinee _ -> analyse env scrutinee
    ExApp {} -> analyseCall env 0 (collectSpine expr)
    ExTyApp {} -> analyseCall env 0 (collectSpine expr)
    ExLet (Bind binder rhs) body ->
      let name = binderName binder
          rhsFacts = analyse env rhs
          bodyFacts = analyse (letEnv (extendType env binder) binder rhs (factStrict rhsFacts)) body
          bodyWithout = afterEffect env [binder] rhs (withoutBinders [name] bodyFacts)
       in if Set.member name (factStrict bodyFacts) || isStrictBinder (envTypes env) binder
            then bothFacts rhsFacts bodyWithout
            else case envNested env of
              Nothing -> bodyWithout
              Just _ -> bodyWithout {factGroups = Map.unionWith meetGroupInfo (factGroups rhsFacts) (factGroups bodyWithout)}
    -- The form is lazy for each type of the value binder.
    ExUnpack typeBinder binder package body ->
      let name = binderName binder
          packageFacts = analyse env package
          bodyFacts = analyse (letEnv (extendType (extendType env typeBinder) binder) binder package (factStrict packageFacts)) body
          bodyWithout = afterEffect env [binder] package (withoutBinders [name] bodyFacts)
       in if Set.member name (factStrict bodyFacts)
            then bothFacts packageFacts bodyWithout
            else case envNested env of
              Nothing -> bodyWithout
              Just _ -> bodyWithout {factGroups = Map.unionWith meetGroupInfo (factGroups packageFacts) (factGroups bodyWithout)}
    ExRec binds body
      | Just guesses <- envNested env ->
          let group = [(binderName (bindBinder bind), bindRhs bind) | bind <- binds]
              groupNames = map fst group
              universe = Set.unions (map (exprValueNames . snd) group) `Set.difference` Set.fromList groupNames
              guessed (name, rhs) =
                let arity = length (fst (collectLambdas rhs))
                 in Map.findWithDefault (Signature (replicate arity (Strict Whole)), (arity, universe)) name guesses
              scope = extendTypes env (map bindBinder binds)
              withInfo members =
                scope
                  { envSignatures = Map.union (Map.map fst members) (envSignatures env),
                    envEvaluates = Map.union (Map.map snd members) (envEvaluates env)
                  }
              inner = withInfo (Map.fromList [(name, guessed member) | member@(name, _) <- group])
              -- One walk of each member, with the guess for the group.
              news =
                [ (name, (strictOnlySignature signature, (arity, Set.intersection found guessedEvaluates)), factGroups facts)
                | member@(name, rhs) <- group,
                  let (binders, memberBody) = collectLambdas rhs
                      facts = analyse (extendTypes inner binders) memberBody
                      (signature, found) = finishStrictness inner rhs (factStrict facts)
                      (arity, guessedEvaluates) = snd (guessed member)
                ]
              infos = Map.fromList [(name, info) | (name, info, _) <- news]
              -- The body of the let sees the new result.
              bodyFacts = withoutBinders groupNames (analyse (withInfo infos) body)
           in bodyFacts {factGroups = Map.unionsWith meetGroupInfo (infos : factGroups bodyFacts : [groups | (_, _, groups) <- news])}
      | otherwise ->
          withoutBinders
            (map (binderName . bindBinder) binds)
            (analyse (bindRecursiveSignatures (extendTypes env (map bindBinder binds)) binds) body)
    ExCase scrutinee binder alternatives ->
      let (excluded, alternativeEnv) = caseScope env scrutinee binder alternatives
          alternativeFacts alternative =
            let binders = altTypeBinders alternative <> altBinders alternative
             in withoutBinders (map binderName (foldr (:) binders binder)) (analyse (extendTypes (alternativeEnv alternative) binders) (altRhs alternative))
          -- What every alternative evaluates.
          meetAll facts rest =
            case rest of
              [] -> facts
              _ | Set.null (factStrict facts) -> facts
              alternative : others ->
                let next = alternativeFacts alternative
                 in meetAll (Facts (Set.intersection (factStrict facts) (factStrict next)) (Map.unionWith meetGroupInfo (factGroups facts) (factGroups next))) others
          branches = case filter ((`Set.notMember` excluded) . altCon) (NE.toList alternatives) of
            [] -> noFacts
            first : rest -> meetAll (alternativeFacts first) rest
       in bothFacts (analyse env scrutinee) (afterEffect env (caseBinders binder alternatives) scrutinee branches)
    ExForeignCall call tys arguments ->
      List.foldl' bothFacts noFacts [analyse env argument | (argument, True) <- zip arguments (foreignEvaluates env call tys)]

-- | The facts of a call: those of its head, of the body of the function,
-- and of each strict argument. The count is the number of value arguments
-- that the call gets outside a cast, see 'callDemands'.
analyseCall :: Env -> Int -> (Expr, [Either Type Expr]) -> Facts
analyseCall env outer (function, arguments) =
  let values = rights arguments
      (demands, bodyStrict) = callDemands env outer function values
      headFacts = analyseHead env (outer + length values) function
      start = if Set.null bodyStrict then headFacts else headFacts {factStrict = Set.union (factStrict headFacts) bodyStrict}
      facts = List.foldl' (\found (argument, demand) -> if isStrict demand then bothFacts found (analyse env argument) else found) start (zip values demands)
   in if Set.null (factStrict facts) || not (stateMayThrow env values) then facts else facts {factStrict = Set.empty}

-- | The facts of the head of a call that gives it the count of value
-- arguments. A call under a cast is a part of that call.
analyseHead :: Env -> Int -> Expr -> Facts
analyseHead env outer function =
  case function of
    ExCast body _ -> analyseHead env outer body
    ExApp {} -> analyseCall env outer (collectSpine function)
    ExTyApp {} -> analyseCall env outer (collectSpine function)
    _ -> analyse env function

-- * The rules of the two walks

-- | The binders that a case gives to its alternatives.
caseBinders :: Maybe Binder -> NE.NonEmpty Alt -> [Binder]
caseBinders binder alternatives = foldr (:) (concatMap altBinders alternatives) binder

-- | Whether an expression that gives the binders is an @IO@ effect that can
-- throw an exception or stop the program. The code after such an effect
-- can never run:
--
-- > do putStrLn "a"
-- >    case x of ...
--
-- If @x@ is an error, the program must print @a@ first. Thus this code is
-- not strict in @x@. This is the @IO@ hack of GHC, see
-- @Note [Precise exceptions and strictness analysis]@ there. An
-- expression that gives no @State# RealWorld@ throws only imprecise
-- exceptions, and their order is free.
mayThrow :: Env -> [Binder] -> Expr -> Bool
mayThrow env binders expr = any (hasWorldState (envTypes env) . binderType) binders && canThrow env expr

-- | Whether the last argument of a call is a state token from an effect
-- that can throw, as in @g y (f s)@. The effect runs before the body of
-- the function.
stateMayThrow :: Env -> [Expr] -> Bool
stateMayThrow env values =
  case reverse values of
    state' : _
      | compound state',
        Just ty <- exprType (envTypes env) state' ->
          hasWorldState (envTypes env) ty && canThrow env state'
    _ -> False
  where
    compound expr =
      case expr of
        ExApp {} -> case collectSpine expr of
          (ExVar name, _) -> not (isConstructorName name)
          _ -> True
        ExCase {} -> True
        ExLet {} -> True
        ExUnpack {} -> True
        ExRec {} -> True
        ExForeignCall {} -> True
        _ -> False

-- | Whether an effect can throw, see 'mayThrow'.
canThrow :: Env -> Expr -> Bool
canThrow env = throws
  where
    throws current =
      case current of
        ExVar {} -> False
        ExLit {} -> False
        ExCoercion {} -> False
        ExLam {} -> False
        ExTyLam _ body -> throws body
        ExCast body _ -> throws body
        ExPack _ _ body -> throws body
        ExLet (Bind binder rhs) body -> mayThrow env [binder] rhs || throws body
        ExUnpack _ binder package body -> mayThrow env [binder] package || throws body
        ExRec _ body -> throws body
        ExCase scrutinee binder alternatives ->
          mayThrow env (caseBinders binder alternatives) scrutinee || any (throws . altRhs) alternatives
        ExAbsurd {} -> True
        ExForeignCall call _ arguments ->
          case (nameText (foreignCallName call), reverse arguments) of
            ("keepAlive#", ExLam _ body : state' : _) -> throws state' || throws body
            (_, state' : _) -> not (isQuietCall call) || throws state'
            (_, []) -> not (isQuietCall call)
        _ ->
          case collectSpine current of
            -- The state token is the first field of an unboxed tuple.
            (ExVar name, arguments) | isConstructorName name -> any throws (take 1 (rights arguments))
            _ -> True

-- | Whether a type is the state token of @IO@ or an unboxed tuple that
-- contains it. An effect that a let binds gives such a tuple. The token of
-- an @ST@ action with an unknown state is not included, because @ST@ throws
-- no precise exception.
hasWorldState :: TypeEnv -> Type -> Bool
hasWorldState types ty =
  case nameText <$> reducedTypeHead types ty of
    Just name
      | name == "State#" -> not (any isVariable (arguments (reduceType types ty)))
      | "Tuple" `T.isPrefixOf` name && "#" `T.isSuffixOf` name -> any (hasWorldState types) (arguments (reduceType types ty))
    _ -> False
  where
    isVariable argument =
      case reduceType types argument of
        TyVar {} -> True
        _ -> False
    arguments current =
      case current of
        TyApp function argument -> argument : arguments function
        _ -> []

-- | Whether a foreign call only reads or writes memory of the program. Such
-- a call throws nothing and has no effect outside the program. An unsafe C
-- call cannot call Haskell code, so it throws nothing.
isQuietCall :: ForeignCall -> Bool
isQuietCall call =
  case foreignCallConvention call of
    CCall spec -> ccallSafety spec == ForeignUnsafe
    Prim ->
      any (`T.isInfixOf` name) ["Array", "OffAddr", "MutVar"]
        || name `elem` ["touch#", "realWorld#", "noDuplicate#", "getMaskingState#"]
  where
    name = nameText (foreignCallName call)

-- | The environment of the body of a let, from the environment that has
-- the type of the binder and the free variables that the right-hand side
-- evaluates.
--
-- A lazy let that is not a function is a thunk. A path of the body
-- that evaluates the binder evaluates the right-hand side there, so
-- the path also evaluates what the right-hand side evaluates. GHC
-- inlines such a let into the alternatives that use it, and each
-- alternative is then strict in these variables:
--
-- > let y = abstract x a
-- > let r = case y of { ... }
-- > in case k of { A -> r; B -> case y of { ... } }
--
-- Each alternative evaluates @y@, thus the body is strict in @y@.
-- The demand only tells which variables are evaluated, not how
-- often, so a binder used on more than one path gives no wrong
-- answer.
letEnv :: Env -> Binder -> Expr -> Set Name -> Env
letEnv env binder rhs rhsStrict
  | null (fst (collectLambdas rhs)),
    not (isStrictBinder (envTypes env) binder) =
      bound {envThunks = MonoidMap.set (binderName binder) rhsStrict (envThunks bound)}
  | otherwise = bound
  where
    bound = bindSignature env binder rhs

-- | The constructors that the scrutinee of a case cannot have, and the
-- environment of each alternative before its own binders.
caseScope :: Env -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> (Set AltCon, Alt -> Env)
caseScope env scrutinee binder alternatives = (excluded, alternativeEnv)
  where
    -- The scrutinee and the case binder are the same value.
    names = [name | ExVar name <- [scrutinee]] <> foldMap (pure . binderName) binder
    excluded = Set.unions [MonoidMap.get name (envExcluded env) | name <- names]
    others = Set.fromList [altCon alternative | alternative <- NE.toList alternatives, altCon alternative /= AltDefault]
    typed = foldl' extendType env binder
    alternativeEnv alternative
      | AltDefault <- altCon alternative =
          typed {envExcluded = List.foldl' (\current name -> MonoidMap.set name (excluded <> others) current) (envExcluded env) names}
      | otherwise = typed

-- | The demand of each value argument of a call, and the free variables
-- that the body of the function evaluates in the call. The function is
-- the head of the spine that 'collectSpine' gives.
--
-- The count is the number of value arguments that the call gets outside a
-- cast. A step of a loop in 'ST' or 'IO' is such a call:
--
-- > ((go x y) ▷ co) s
--
-- The arguments @x@ and @y@ have their demands because the count makes the
-- call saturated. The outermost part of the call has all the arguments, so
-- only that part gives what the body evaluates.
callDemands :: Env -> Int -> Expr -> [Expr] -> ([Demand], Set Name)
callDemands env outer function values = (demands, bodyStrict)
  where
    -- A cast can be between the head and some of its arguments, as in
    -- @((go y) ▷ co) stack@. The arguments under the cast come first in
    -- the call. Thus the demands of the arguments here start after them.
    (callee, innerArguments) = castedSpine function
    innerValues = rights innerArguments
    allValues = innerValues <> values
    demands = case callee of
      ExVar name
        | Just signature <- Map.lookup name (envSignatures env),
          length allValues + outer >= length (signatureDemands signature) ->
            drop (length innerValues) (signatureDemands signature) <> repeat Lazy
      _ -> repeat Lazy
    -- The free variables that a saturated call of a local function
    -- evaluates. The FC has no shadowed binder, thus each name is the
    -- variable that the function body names.
    bodyStrict = case callee of
      ExVar name
        | outer == 0,
          Just (arity, evaluates) <- Map.lookup name (envEvaluates env),
          length allValues >= arity ->
            fromMaybe evaluates (refinedEvaluates env name allValues)
      _ -> Set.empty

-- | Whether a foreign call evaluates each of its arguments.
foreignEvaluates :: Env -> ForeignCall -> [Type] -> [Bool]
foreignEvaluates env call tys
  | evaluatesCoerced = repeat True
  | otherwise = map (isUnliftedType (envTypes env)) (foreignArgumentTypes (envTypes env) (foreignCallType call))
  where
    -- An @unsafeCoerce#@ to a lifted type evaluates its argument,
    -- but the declared type of the argument has any representation.
    evaluatesCoerced
      | calledPrimitive call == Just "unsafeCoerce#",
        _ : targetRep : _ <- tys =
          isLiftedRepresentation (envTypes env) targetRep
      | otherwise = False

-- * The walk

data DemandState = DemandState
  { dsSupply :: !Int,
    dsStrictLets :: !Int,
    dsStrictArguments :: !Int
  }

type DemandM = State DemandState

rewriteDecl :: Env -> Decl -> DemandM Decl
rewriteDecl env decl =
  case decl of
    DeclVal declaration -> do
      (body, _) <- demandExpr env {envLoops = Set.singleton (valName declaration)} (Just (valType declaration)) (valBody declaration)
      pure (DeclVal declaration {valBody = body})
    _ -> pure decl

-- | Rewrite an expression whose type is the given one when known, and
-- give the free variables it evaluates whenever it is evaluated.
demandExpr :: Env -> Maybe Type -> Expr -> DemandM (Expr, Set Name)
demandExpr env ty expr =
  case expr of
    ExVar name
      | isConstructorName name -> pure (expr, Set.empty)
      | otherwise -> pure (expr, Set.insert name (MonoidMap.get name (envThunks env)))
    ExLit {} -> pure (expr, Set.empty)
    ExCoercion {} -> pure (expr, Set.empty)
    ExLam binder body -> do
      (body', _) <- demandExpr (extendType env binder) (resultType env ty) body
      pure (ExLam binder body', Set.empty)
    ExTyLam binder body -> do
      (body', strict) <- demandExpr (extendType env binder) (instantiatedType env ty binder) body
      pure (ExTyLam binder body', strict)
    ExCast body coercion -> do
      (body', strict) <- demandExpr env (fst <$> coercionEndpoints (envTypes env) coercion) body
      pure (ExCast body' coercion, strict)
    ExPack package witness body -> do
      let payload = case package of
            TyExists binder inner -> Just (substType (binderName binder) witness inner)
            _ -> Nothing
      (body', strict) <- demandExpr env payload body
      pure (ExPack package witness body', strict)
    ExApp {} -> demandApplication env 0 ty (collectSpine expr)
    ExTyApp {} -> demandApplication env 0 ty (collectSpine expr)
    ExLet (Bind binder rhs) body -> do
      (rhs', rhsStrict) <- demandExpr env (Just (binderType binder)) rhs
      (body', bodyStrict) <- demandExpr (letEnv (extendType env binder) binder rhs rhsStrict) ty body
      let name = binderName binder
          evaluated = Set.member name bodyStrict
          strictHere = evaluated || isStrictBinder (envTypes env) binder
          strict = (if strictHere then rhsStrict else Set.empty) <> strictAfter env [binder] rhs (Set.delete name bodyStrict)
      case ty of
        Just result
          | evaluated,
            not (isStrictBinder (envTypes env) binder),
            not (isValueLike env rhs') -> do
              modify' (\st -> st {dsStrictLets = dsStrictLets st + 1})
              pure (caseFromList rhs' (Just binder) result [Alt AltDefault [] [] body'], strict)
        _ -> pure (ExLet (Bind binder rhs') body', strict)
    -- The package stays lazy, also when the body evaluates the binder.
    ExUnpack typeBinder binder package body -> do
      (package', packageStrict) <- demandExpr env (Just (TyExists typeBinder (binderType binder))) package
      (body', bodyStrict) <- demandExpr (letEnv (extendType (extendType env typeBinder) binder) binder package packageStrict) ty body
      let name = binderName binder
          strict = (if Set.member name bodyStrict then packageStrict else Set.empty) <> strictAfter env [binder] package (Set.delete name bodyStrict)
      pure (ExUnpack typeBinder binder package' body', strict)
    ExRec binds body -> do
      let inner = bindRecursiveSignatures (extendTypes env (map bindBinder binds)) binds
          loops = inner {envLoops = envLoops env <> Set.fromList (map (binderName . bindBinder) binds)}
      binds' <- traverse (\bind -> (\(rhs, _) -> bind {bindRhs = rhs}) <$> demandExpr loops (Just (binderType (bindBinder bind))) (bindRhs bind)) binds
      (body', bodyStrict) <- demandExpr inner ty body
      pure (ExRec binds' body', bodyStrict `Set.difference` Set.fromList (map (binderName . bindBinder) binds))
    ExAbsurd scrutinee result -> do
      (scrutinee', strict) <- demandExpr env Nothing scrutinee
      pure (ExAbsurd scrutinee' result, strict)
    ExCase scrutinee binder alternatives -> do
      let result = exprType (envTypes env) expr
          (excluded, alternativeEnv) = caseScope env scrutinee binder alternatives
      (scrutinee', scrutineeStrict) <- demandExpr env (binderType <$> binder) scrutinee
      results <- traverse (\alternative -> demandAlt (alternativeEnv alternative) result alternative) alternatives
      -- An alternative for an excluded constructor cannot run. It
      -- evaluates everything, thus it does not change the meet.
      let branches =
            [ strict `Set.difference` foldMap (Set.singleton . binderName) binder
            | (alternative, (_, strict)) <- zip (NE.toList alternatives) (NE.toList results),
              altCon alternative `Set.notMember` excluded
            ]
      pure (ExCase scrutinee' binder (fmap fst results), scrutineeStrict <> strictAfter env (caseBinders binder alternatives) scrutinee (meets branches))
    ExForeignCall call tys arguments -> do
      results <- traverse (demandExpr env Nothing) arguments
      let strict = mconcat [set | ((_, set), True) <- zip results (foreignEvaluates env call tys)]
      pure (ExForeignCall call tys (map fst results), strict)

-- | What the code after an effect evaluates, as 'afterEffect' finds it.
strictAfter :: Env -> [Binder] -> Expr -> Set Name -> Set Name
strictAfter env binders effect strict
  | Set.null strict || not (mayThrow env binders effect) = strict
  | otherwise = Set.empty

-- | What every branch evaluates. No branch evaluates nothing.
meets :: [Set Name] -> Set Name
meets sets =
  case sets of
    [] -> Set.empty
    first : rest -> List.foldl' Set.intersection first rest

demandAlt :: Env -> Maybe Type -> Alt -> DemandM (Alt, Set Name)
demandAlt env result alternative = do
  let binders = altTypeBinders alternative <> altBinders alternative
  (rhs, strict) <- demandExpr (extendTypes env binders) result (altRhs alternative)
  pure (alternative {altRhs = rhs}, strict `Set.difference` Set.fromList (map binderName binders))

-- | A call with strict arguments from the signature of its head.
-- The pass evaluates selected arguments before the call.
-- Each selected argument is lifted, captures a local value, and needs evaluation.
-- The count is the number of value arguments that the call gets outside a
-- cast, see 'callDemands'.
demandApplication :: Env -> Int -> Maybe Type -> (Expr, [Either Type Expr]) -> DemandM (Expr, Set Name)
demandApplication env outer ty (function, arguments) = do
  (function', headStrict) <- demandHead env (outer + length (rights arguments)) (headType env function) function
  let (argumentTypes, computedResult) = argumentTypesOf env (headType env function) arguments
      result = computedResult <|> ty
      (demands, bodyStrict) = callDemands env outer function (rights arguments)
      (callee, _) = castedSpine function
  let argumentsAllowed = case envRewrites env of
        StrictLetsOnly -> False
        StrictLetsAndArguments -> True
        StrictLetsAndLoopArguments -> case callee of
          ExVar name -> Set.member name (envLoops env)
          _ -> False
  (arguments', strictSets, wraps) <- walkArguments env argumentsAllowed result (zip3 arguments argumentTypes (demandsByArgument arguments demands))
  let application = List.foldl' applyArgument function' arguments'
      wrapped = foldr (\(binder, scrutinee) body -> caseFromList scrutinee (Just binder) (fromMaybe (binderType binder) result) [Alt AltDefault [] [] body]) application wraps
      strict = headStrict <> bodyStrict <> mconcat strictSets
  pure (wrapped, if Set.null strict || not (stateMayThrow env (rights arguments)) then strict else Set.empty)

-- | Rewrite the head of a call, as 'analyseHead' finds its facts.
demandHead :: Env -> Int -> Maybe Type -> Expr -> DemandM (Expr, Set Name)
demandHead env outer ty function =
  case function of
    ExCast body coercion -> do
      (body', strict) <- demandHead env outer (fst <$> coercionEndpoints (envTypes env) coercion) body
      pure (ExCast body' coercion, strict)
    ExApp {} -> demandApplication env outer ty (collectSpine function)
    ExTyApp {} -> demandApplication env outer ty (collectSpine function)
    _ -> demandExpr env ty function

-- | The free variables that the body of a local function evaluates in a
-- saturated call, when an argument is a variable with excluded
-- constructors. The walk of the body gives the excluded constructors to
-- the parameter, thus an alternative that the call cannot reach does not
-- count. A shared match failure is such a function: it is called from a
-- default alternative, and its body has a case on the same value again.
refinedEvaluates :: Env -> Name -> [Expr] -> Maybe (Set Name)
refinedEvaluates env name values = do
  guard (envRefine env)
  (binders, body) <- Map.lookup name (envBodies env)
  let facts =
        [ (binderName binder, excluded)
        | (binder, ExVar var) <- zip binders values,
          let excluded = MonoidMap.get var (envExcluded env),
          not (Set.null excluded)
        ]
  guard (not (null facts))
  let inner = (extendTypes env binders) {envRefine = False, envExcluded = List.foldl' (flip (uncurry MonoidMap.set)) (envExcluded env) facts}
  pure (strictIn inner body `Set.difference` Set.fromList (map binderName binders))

-- | The demand of each argument, with a type argument taking no demand.
demandsByArgument :: [Either Type Expr] -> [Demand] -> [Demand]
demandsByArgument arguments demands =
  case (arguments, demands) of
    ([], _) -> []
    (Left _ : rest, _) -> Lazy : demandsByArgument rest demands
    (Right _ : rest, demand : more) -> demand : demandsByArgument rest more
    (Right _ : rest, []) -> Lazy : demandsByArgument rest []

-- | Walk the arguments of a call. A wrap evaluates a selected argument
-- before the call. The outermost wrap comes first.
-- Closed arguments stay lazy. Their case binders can prevent constant
-- lifting of an outer constructor expression.
walkArguments :: Env -> Bool -> Maybe Type -> [(Either Type Expr, Maybe Type, Demand)] -> DemandM ([Either Type Expr], [Set Name], [(Binder, Expr)])
walkArguments env argumentsAllowed result = go
  where
    go items =
      case items of
        [] -> pure ([], [], [])
        (Left tyArg, _, _) : rest -> do
          (arguments, sets, wraps) <- go rest
          pure (Left tyArg : arguments, sets, wraps)
        (Right argument, argumentType, demand) : rest -> do
          (argument', strict) <- demandExpr env argumentType argument
          (arguments, sets, wraps) <- go rest
          -- The types are read only where an argument can move, because
          -- their computation costs more than the other tests.
          case demand of
            demand'
              | argumentsAllowed,
                isStrict demand',
                Just argumentTy <- argumentType,
                Just _ <- result,
                -- The names of the argument are few, and the binders in
                -- scope can be many. Thus the test looks up each name, and
                -- does not make the set of the binders. The walk stops at
                -- the first name in scope, and makes no set of the names.
                exprMentions (`Map.member` teBinders (envTypes env)) argument',
                isLiftedType (envTypes env) argumentTy,
                not (isValueLike env argument') -> do
                  name <- freshName
                  let binder = Binder name argumentTy
                  modify' (\st -> st {dsStrictArguments = dsStrictArguments st + 1})
                  pure (Right (ExVar name) : arguments, strict : sets, (binder, argument') : wraps)
              | isStrict demand' -> pure (Right argument' : arguments, strict : sets, wraps)
            _ -> pure (Right argument' : arguments, sets, wraps)

freshName :: DemandM Name
freshName = state (\st -> (Name "argument" SortValue (OriginLocal (Unique (dsSupply st))), st {dsSupply = dsSupply st + 1}))

applyArgument :: Expr -> Either Type Expr -> Expr
applyArgument function argument =
  case argument of
    Left ty -> ExTyApp function ty
    Right value -> ExApp function value

-- | Whether an expression is already a value, so that a thunk for it costs
-- nothing to enter: a literal, a lambda, a variable, a constructor
-- application, or a partial application of a known function. The
-- application of a constructor to an unlifted field that is a call, such as
-- @I# (go x)@, is not a value: a lazy let would run the call in a thunk.
isValueLike :: Env -> Expr -> Bool
isValueLike env expr =
  case expr of
    ExVar {} -> True
    ExLit {} -> True
    ExCoercion {} -> True
    ExLam {} -> True
    ExTyLam _ body -> isValueLike env body
    ExTyApp body _ -> isValueLike env body
    ExCast body _ -> isValueLike env body
    ExPack _ _ body -> isValueLike env body
    ExApp {} ->
      case castedSpine expr of
        (ExVar name, arguments)
          | isConstructorName name -> not (or [runsCall argument | Right argument <- arguments])
          | Just signature <- Map.lookup name (envSignatures env) ->
              length [() | Right _ <- arguments] < length (signatureDemands signature)
        _ -> False
    _ -> False
  where
    runsCall argument =
      not (isTrivial argument || isJust (safePrimitiveCall (envTypes env) argument))
        && maybe False (not . isLiftedType (envTypes env)) (exprType (envTypes env) argument)

-- * Types

-- | The type of the head of a call, when it is written somewhere.
headType :: Env -> Expr -> Maybe Type
headType env function =
  case function of
    ExVar {} -> known
    ExCast {} -> known
    ExAbsurd {} -> known
    ExCase {} -> known
    _ -> Nothing
  where
    known = exprType (envTypes env) function

-- | The type of each argument of a call and the type of its result, read
-- off the type of the head. An unknown type stays unknown from there on.
argumentTypesOf :: Env -> Maybe Type -> [Either Type Expr] -> ([Maybe Type], Maybe Type)
argumentTypesOf env = go
  where
    go current arguments =
      case arguments of
        [] -> ([], current)
        Left tyArg : rest ->
          let next = do
                ty <- current
                (binder, body) <- viewForAll (envTypes env) ty
                pure (substType (binderName binder) tyArg body)
              (types, result) = go next rest
           in (Nothing : types, result)
        Right _ : rest ->
          let split = do
                ty <- current
                (_, _, argument, remaining) <- viewFun (envTypes env) ty
                pure (argument, remaining)
              (types, result) = go (snd <$> split) rest
           in ((fst <$> split) : types, result)

-- | The type of the body of a lambda whose own type is known.
resultType :: Env -> Maybe Type -> Maybe Type
resultType env ty = do
  current <- ty
  (_, _, _, result) <- viewFun (envTypes env) current
  pure result

-- | The type of the body of a type lambda whose own type is known, with
-- the quantified variable named as the lambda names it.
instantiatedType :: Env -> Maybe Type -> Binder -> Maybe Type
instantiatedType env ty binder = do
  current <- ty
  (quantified, body) <- viewForAll (envTypes env) current
  pure
    ( if binderName quantified == binderName binder
        then body
        else substType (binderName quantified) (TyVar (binderName binder)) body
    )

-- | Whether a type certainly has an unlifted representation. A
-- representation that is a variable is not certain.
isUnliftedType :: TypeEnv -> Type -> Bool
isUnliftedType env ty =
  case reduceType env <$> repOf env ty of
    Just (TyCon name) -> nameText name /= "LiftedRep"
    Just (TyApp (TyCon boxed) (TyCon levity)) -> nameText boxed == "BoxedRep" && nameText levity == "Unlifted"
    _ -> False
