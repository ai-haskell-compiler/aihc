{-# LANGUAGE OverloadedStrings #-}

-- | Share closed computations across function calls.
module Aihc.Fc.FullLaziness (fullLazinessProgram, floatRootLetsProgram, sharedAtTop) where

import Aihc.Fc.Imports (exprReferences, typeReferences)
import Aihc.Fc.Name
import Aihc.Fc.Simplify (collectSpine, isConstructorName, isTrivial, maxLocalUnique)
import Aihc.Fc.StrictField (evaluateStrictFieldNames)
import Aihc.Fc.Size (isLiftedType)
import Aihc.Fc.Subst (substExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyProgram)
import Aihc.Fc.TypeOf (TypeEnv (..), exprType, extendBinder, reduceType, typeEnvFromProgram, viewForAll, viewFun)
import Aihc.Resolve (PackageId)
import Control.Applicative ((<|>))
import Control.Monad (guard)
import Control.Monad.Trans.State.Strict (State, get, modify', runState)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

data FloatState = FloatState
  { -- | The module that the new thunks belong to.
    floatHome :: !Home,
    floatNext :: !Int,
    floatTaken :: !(Set Name),
    floatKnown :: !(Map Expr Name),
    floatDecls :: ![Decl],
    floatCount :: !Int,
    -- | The location of each new top-level value. See 'Here'.
    floatLocations :: !(Map Name SourceLocation)
  }

-- | The location of the innermost local binding or lambda around an
-- expression, else the location of its top-level value. A value that the
-- pass moves gets this location.
type Here = Maybe SourceLocation

type FloatM = State FloatState

-- | Move closed lifted computations under lambdas to private lazy thunks.
-- Captured computations stay local because a new captured thunk can cost more than its saved work.
-- A move does not insert a let between parameters, including parameters under casts.
fullLazinessProgram :: PackageId -> Home -> Program -> (Program, Int)
fullLazinessProgram primPackage home program =
  let env = typeEnvFromProgram primPackage program
      initial = FloatState home (maxLocalUnique program + 1) (Map.keysSet (teHeaders env)) Map.empty [] 0 Map.empty
      (decls, final) = runState (mapM (declaration env (programLocations program)) (programDecls program)) initial
   in (tidyProgram (withFloatLocations final program {programDecls = decls <> reverse (floatDecls final)}), floatCount final)

-- | Add the locations of the new top-level values.
withFloatLocations :: FloatState -> Program -> Program
withFloatLocations final program =
  program {programLocations = Map.union (programLocations program) (floatLocations final)}

declaration :: TypeEnv -> Map Name SourceLocation -> Decl -> FloatM Decl
declaration env locations decl = case decl of
  DeclVal value -> do
    body <- walk env (valName value) (Map.lookup (valName value) locations) False (valBody value)
    pure (DeclVal value {valBody = body})
  _ -> pure decl

-- | Move the lazy lets at the root of each top-level function to private
-- top-level values. See 'floatRootLets'.
floatRootLetsProgram :: PackageId -> Home -> Program -> (Program, Int)
floatRootLetsProgram primPackage home program =
  let env = typeEnvFromProgram primPackage program
      initial = FloatState home (maxLocalUnique program + 1) (Map.keysSet (teHeaders env)) Map.empty [] 0 Map.empty
      (decls, final) = runState (mapM root (programDecls program)) initial
      root decl = case decl of
        DeclVal value -> (\body -> DeclVal value {valBody = body}) <$> floatRootLets env (valName value) (Map.lookup (valName value) (programLocations program)) (valBody value)
        _ -> pure decl
   in -- A pass that moves nothing leaves each body as it is, so it does
      -- not tidy the program again.
      if floatCount final == 0
        then (program, 0)
        else (tidyProgram (withFloatLocations final program {programDecls = decls <> reverse (floatDecls final)}), floatCount final)

-- | Move the lazy lets at the root of a top-level value to private
-- top-level values, when the value under them is a function.
--
-- A parser of a newtype over a function is often such a value:
--
-- > p = let y = expectedTok TkSpecialComma in (Λb. λs cok cerr eok eerr. ...) ▷ co
--
-- The let makes the value a thunk, so a call enters it before it calls
-- the function, and the inliner and the arity of the value see no
-- function. A top-level value shares its result as the let did, so the
-- move repeats no work, and the value is then the function itself.
floatRootLets :: TypeEnv -> Name -> Here -> Expr -> FloatM Expr
floatRootLets env owner here body
  | rootFunction body = go Map.empty body
  | otherwise = pure body
  where
    go subst expr = case expr of
      ExLet bind rest
        | movable bind -> do
            name <- freshTop owner
            emit name (bindBinder bind) (substExpr subst (bindRhs bind))
            go (Map.insert (binderName (bindBinder bind)) (ExVar name) subst) rest
      ExRec binds rest
        | all movable binds -> do
            names <- mapM (const (freshTop owner)) binds
            let inner = Map.union (Map.fromList [(binderName (bindBinder bind), ExVar name) | (bind, name) <- zip binds names]) subst
            mapM_ (\(bind, name) -> emit name (bindBinder bind) (substExpr inner (bindRhs bind))) (zip binds names)
            go inner rest
      _ -> pure (substExpr subst expr)
    movable bind =
      isLiftedType env (binderType (bindBinder bind))
        && all isTop (typeReferences (binderType (bindBinder bind)))
    emit name binder rhs = do
      let decl = DeclVal (ValDecl Private name (binderType binder) rhs InlineDefault)
      modify' (\st -> st {floatDecls = decl : floatDecls st, floatCount = floatCount st + 1})
      locate name (binderHere binder here)
    rootFunction expr = case expr of
      ExLet _ rest -> rootFunction rest
      ExRec _ rest -> rootFunction rest
      ExLam {} -> True
      ExTyLam _ inner -> rootFunction inner
      ExCast inner _ -> rootFunction inner
      ExPack _ _ inner -> rootFunction inner
      _ -> False
    isTop name = case nameOrigin name of
      OriginTop {} -> True
      OriginLocal {} -> False

-- | Select maximal closed computations only below a function parameter.
-- The root of a declaration already has a shared result.
walk :: TypeEnv -> Name -> Here -> Bool -> Expr -> FloatM Expr
walk env owner here inside expr
  | inside,
    Just ty <- candidateType env expr = do
      state <- get
      modify' (\current -> current {floatCount = floatCount current + 1})
      case Map.lookup expr (floatKnown state) of
        Just name -> pure (ExVar name)
        Nothing -> do
          name <- freshTop owner
          let decl = DeclVal (ValDecl Private name ty (evaluateStrictFieldValues env expr) (InlineNever NeverActive))
          modify' (\current -> current {floatKnown = Map.insert expr name (floatKnown current), floatDecls = decl : floatDecls current})
          locate name here
          pure (ExVar name)
  | otherwise = case expr of
      ExLam binder body -> ExLam binder <$> walk (extendBinder env binder) owner (binderHere binder here) True body
      ExTyLam binder body -> ExTyLam binder <$> walk (extendBinder env binder) owner here inside body
      ExApp function argument -> ExApp <$> child function <*> value argument
      ExTyApp function ty -> (`ExTyApp` ty) <$> child function
      ExCast body proof -> (`ExCast` proof) <$> child body
      ExPack package witness payload -> ExPack package witness <$> child payload
      ExAbsurd body ty -> (`ExAbsurd` ty) <$> child body
      ExLet bind body -> do
        rhs <- walkValue (binderHere (bindBinder bind) here) (bindRhs bind)
        body' <- walk (extendBinder env (bindBinder bind)) owner here inside body
        pure (ExLet bind {bindRhs = rhs} body')
      -- A part of the body that uses one of the two binders is not closed,
      -- thus it stays in the body.
      ExUnpack typeBinder binder package body -> do
        package' <- walk env owner (binderHere binder here) inside package
        body' <- walk (extendBinder (extendBinder env typeBinder) binder) owner here inside body
        pure (ExUnpack typeBinder binder package' body')
      ExRec binds body -> do
        let inner = List.foldl' extendBinder env (map bindBinder binds)
        binds' <- mapM (\bind -> (\rhs -> bind {bindRhs = rhs}) <$> walk inner owner (binderHere (bindBinder bind) here) inside (bindRhs bind)) binds
        ExRec binds' <$> walk inner owner here inside body
      ExCase scrutinee binder alternatives -> ExCase <$> child scrutinee <*> pure binder <*> mapM alternative alternatives
        where
          alternative alt = do
            let inner = List.foldl' extendBinder env (foldr (:) [] binder <> altTypeBinders alt <> altBinders alt)
            rhs <- walk inner owner here inside (altRhs alt)
            pure alt {altRhs = rhs}
      ExForeignCall call types arguments -> ExForeignCall call types <$> mapM child arguments
      _ -> pure expr
  where
    child = walk env owner here inside
    value = walkValue here
    -- A closed function that is an argument or the right-hand side of a
    -- let moves to a private top-level function. A closure of it held
    -- nothing, and the top-level function needs no allocation at all.
    -- The body of a lambda stays, so no function loses a parameter.
    walkValue valueHere current
      | inside,
        Just ty <- closedFunctionType env current = do
          state <- get
          case Map.lookup current (floatKnown state) of
            Just name -> pure (ExVar name)
            Nothing -> do
              name <- freshTop owner
              let decl = DeclVal (ValDecl Private name ty (evaluateStrictFieldValues env current) (InlineNever NeverActive))
              modify' (\st -> st {floatKnown = Map.insert current name (floatKnown st), floatDecls = decl : floatDecls st, floatCount = floatCount st + 1})
              locate name (lambdaHere current valueHere)
              pure (ExVar name)
      | otherwise = walk env owner valueHere inside current

-- | Record the location of a new top-level value.
locate :: Name -> Here -> FloatM ()
locate name here =
  case here of
    Just location -> modify' (\st -> st {floatLocations = Map.insert name location (floatLocations st)})
    Nothing -> pure ()

-- | The location of a binder, else the location around it.
binderHere :: Binder -> Here -> Here
binderHere binder here = sourceNoteLocation (binderSource binder) <|> here

-- | The location of the first value binder of a lambda, else the location
-- around it.
lambdaHere :: Expr -> Here -> Here
lambdaHere expression here =
  case expression of
    ExLam binder _ -> binderHere binder here
    ExTyLam _ body -> lambdaHere body here
    ExCast body _ -> lambdaHere body here
    ExPack _ _ payload -> lambdaHere payload here
    _ -> here

-- | Evaluate, in front of a closed expression, each top-level value that
-- the expression gives to a strict field and does not evaluate first.
--
-- A strict field must get a value. A strict let around the expression
-- can evaluate a top-level value for a field inside it:
--
-- > λx. let! _ = limit; f (Box limit)
--
-- The call is closed, and it moves to a shared thunk. The strict let
-- stays in the function. Thus the thunk evaluates the value again. The
-- function evaluated the value before the expression in each run, so
-- the thunk evaluates nothing new. A closed function that moves gets
-- the evaluation in its body.
evaluateStrictFieldValues :: TypeEnv -> Expr -> Expr
evaluateStrictFieldValues env = evaluateStrictFieldNames env topValue
  where
    topValue name = case nameOrigin name of
      OriginTop {} -> nameSort name == SortValue
      OriginLocal {} -> False

-- | The type of a lambda with no free local name.
closedFunctionType :: TypeEnv -> Expr -> Maybe Type
closedFunctionType env expr = do
  guard (lambdaHead expr)
  guard (closedReferences expr)
  ty <- exprType env expr
  guard (all isTop (typeReferences ty))
  pure ty
  where
    lambdaHead current = case current of
      ExLam {} -> True
      ExTyLam _ body -> lambdaHead body
      ExCast body _ -> lambdaHead body
      ExPack _ _ body -> lambdaHead body
      _ -> False
    isTop name = case nameOrigin name of
      OriginTop {} -> True
      OriginLocal {} -> False

-- | Whether the pass moves an expression under a lambda to a shared
-- thunk.
sharedAtTop :: TypeEnv -> Expr -> Bool
sharedAtTop env = isJust . candidateType env

-- | A shared thunk needs a lifted result and no free local names.
-- Constructor expressions remain with the constant lift pass.
candidateType :: TypeEnv -> Expr -> Maybe Type
candidateType env expr = do
  guard (not (isTrivial expr) && computation expr)
  guard (closedReferences expr)
  guard (pureExpr env expr)
  ty <- exprType env expr
  guard (isLiftedType env ty && isNothing (viewFun env ty) && isNothing (viewForAll env ty))
  guard (all isTop (typeReferences ty))
  pure ty
  where
    computation ExLam {} = False
    computation ExTyLam {} = False
    computation (ExCast body _) = computation body
    computation (ExPack _ _ body) = computation body
    computation expression = case collectSpine expression of
      (ExVar name, _) | isConstructorName name -> False
      _ -> True
    isTop name = case nameOrigin name of
      OriginTop {} -> True
      OriginLocal {} -> False

-- | Check closure without a reference set for each expression.
-- Stop at the first free local name. Type and coercion names also count.
closedReferences :: Expr -> Bool
closedReferences = go Set.empty
  where
    allowed bound =
      all
        ( \name -> case nameOrigin name of
            OriginTop {} -> True
            OriginLocal {} -> Set.member name bound
        )
    go bound expr = case expr of
      ExLam binder body -> scoped bound [binder] (`go` body)
      ExTyLam binder body -> scoped bound [binder] (`go` body)
      ExLet bind body -> go bound (bindRhs bind) && scoped bound [bindBinder bind] (`go` body)
      ExRec binds body -> scoped bound (map bindBinder binds) (\inner -> all (go inner . bindRhs) binds && go inner body)
      ExCase scrutinee binder alternatives -> go bound scrutinee && scoped bound (foldr (:) [] binder) (\inner -> all (alternative inner) alternatives)
      ExApp function argument -> go bound function && go bound argument
      ExTyApp function ty -> go bound function && allowed bound (typeReferences ty)
      ExCast body proof -> go bound body && allowed bound (exprReferences (ExCoercion proof))
      ExPack package witness payload -> go bound payload && allowed bound (typeReferences package) && allowed bound (typeReferences witness)
      ExUnpack typeBinder binder package body -> go bound package && scoped bound [typeBinder, binder] (`go` body)
      ExAbsurd body ty -> go bound body && allowed bound (typeReferences ty)
      ExForeignCall call types arguments -> allowed bound (exprReferences (ExForeignCall call types [])) && all (go bound) arguments
      _ -> allowed bound (exprReferences expr)
    alternative bound alt = allowed bound (patternReferences (altCon alt)) && scoped bound (altTypeBinders alt <> altBinders alt) (\inner -> go inner (altRhs alt))
    patternReferences con = case con of
      AltData name -> Set.singleton name
      AltLit literal -> case literal of
        LitInt rep _ -> typeReferences rep
        LitChar rep _ -> typeReferences rep
        LitAddr rep _ -> typeReferences rep
      AltDefault -> Set.empty
    scoped bound binders action = case binders of
      [] -> action bound
      binder : rest -> allowed bound (typeReferences (binderType binder)) && scoped (Set.insert (binderName binder) bound) rest action

pureExpr :: TypeEnv -> Expr -> Bool
pureExpr env expr = case expr of
  ExForeignCall call _ arguments -> foreignCallConvention call == Prim && not (stateType env (foreignCallType call)) && all pureChild arguments
  ExApp function argument -> pureChild function && pureChild argument
  ExTyApp function _ -> pureChild function
  ExLam _ body -> pureChild body
  ExTyLam _ body -> pureChild body
  ExLet bind body -> pureChild (bindRhs bind) && pureChild body
  ExRec binds body -> all (pureChild . bindRhs) binds && pureChild body
  ExCase scrutinee _ alternatives -> pureChild scrutinee && all (pureChild . altRhs) alternatives
  ExCast body _ -> pureChild body
  ExPack _ _ payload -> pureChild payload
  ExUnpack _ _ package body -> pureChild package && pureChild body
  ExAbsurd body _ -> pureChild body
  _ -> True
  where
    pureChild = pureExpr env

-- | Expand type synonyms before the state-token check.
stateType :: TypeEnv -> Type -> Bool
stateType env ty = case reduceType env ty of
  TyCon name -> nameText name == "State#"
  TyApp function argument -> stateType env function || stateType env argument
  TyFun _ _ argument result -> stateType env argument || stateType env result
  TyForAll binder body -> stateType env (binderType binder) || stateType env body
  TyExists binder body -> stateType env (binderType binder) || stateType env body
  TyEq left right -> stateType env left || stateType env right
  _ -> False

freshTop :: Name -> FloatM Name
freshTop owner = do
  state <- get
  let next = floatNext state
      name = derivedTopName (floatHome state) owner (nameText owner <> "$float$" <> T.pack (show next))
  modify' (\current -> current {floatNext = next + 1})
  if Set.member name (floatTaken state)
    then freshTop owner
    else do
      modify' (\current -> current {floatTaken = Set.insert name (floatTaken current)})
      pure name
