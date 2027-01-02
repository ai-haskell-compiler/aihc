{-# LANGUAGE OverloadedStrings #-}

-- | Eta expansion of the bindings of a program.
module Aihc.Fc.Arity.Expand
  ( EtaReport (..),
    addEtaReports,
    expandDecl,
  )
where

import Aihc.Fc.Arity.Analysis (arityType, bindingArityType, recursiveArities)
import Aihc.Fc.Arity.OneShot (valueReferences)
import Aihc.Fc.Arity.Type
  ( ArityType (..),
    Env (..),
    bindTerm,
    extendSig,
    extendType,
    manifestArity,
    oneShotLocal,
    oneShotResult,
    safeArity,
    trimArityType,
    unfoldNewtype,
  )
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (coercionEndpoints, exprType, extendBinder, substType, typesEqual, viewForAll, viewFun)
import Aihc.Fc.Views (collectSpine)
import Aihc.Tc.Types (Unique (..))
import Control.DeepSeq (NFData (..))
import Control.Monad.Trans.State.Strict (State, get, put)
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set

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
  | calledPrimitive call == Just "unsafeCoerce#",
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
