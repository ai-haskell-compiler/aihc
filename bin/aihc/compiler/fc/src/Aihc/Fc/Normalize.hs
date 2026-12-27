{-# LANGUAGE ViewPatterns #-}

-- | Apply small System FC normalization rules.
module Aihc.Fc.Normalize
  ( normalizeProgram,
    normalizeCaseAlternatives,
  )
where

import Aihc.Fc.Name (Name, nameText)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), exprType, extendBinder, reduceType, repOf, typeEnvFromProgram, typeHead, viewFun)
import Aihc.Resolve (PackageId)
import Data.List (foldl')
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set

normalizeProgram :: PackageId -> Program -> Program
normalizeProgram primPackage program =
  program {programDecls = map (normalizeDecl env) (programDecls program)}
  where
    env = typeEnvFromProgram primPackage program

normalizeDecl :: TypeEnv -> Decl -> Decl
normalizeDecl env decl =
  case decl of
    DeclVal declaration ->
      DeclVal declaration {valBody = normalizeExpr env (valBody declaration)}
    DeclRule declaration ->
      DeclRule declaration {ruleLhs = normalizeExpr env (ruleLhs declaration), ruleRhs = normalizeExpr env (ruleRhs declaration)}
    _ -> decl

normalizeExpr :: TypeEnv -> Expr -> Expr
normalizeExpr env expr =
  case expr of
    ExApp function argument ->
      normalizeApp (normalizeExpr env function) (normalizeExpr env argument)
    ExTyApp function argument -> ExTyApp (normalizeExpr env function) argument
    ExLam binder body -> ExLam binder (normalizeExpr env body)
    ExTyLam binder body -> ExTyLam binder (normalizeExpr (extendBinder env binder) body)
    ExLet bind body ->
      normalizeLet
        env
        bind {bindRhs = normalizeExpr env (bindRhs bind)}
        (normalizeExpr env body)
    ExRec binds body ->
      ExRec
        (map (normalizeBind env) binds)
        (normalizeExpr env body)
    ExCase scrutinee binder alternatives ->
      let normalized = normalizeCaseAlternatives env binder (NE.toList alternatives)
          kept = fromMaybe alternatives (NE.nonEmpty normalized)
       in ExCase (normalizeExpr env scrutinee) binder (fmap (normalizeAlt env) kept)
    ExAbsurd scrutinee resultType -> ExAbsurd (normalizeExpr env scrutinee) resultType
    ExCast body coercion -> ExCast (normalizeExpr env body) coercion
    ExPack package witness payload -> ExPack package witness (normalizeExpr env payload)
    -- An unpack stays. The rule of 'normalizeLet' is only for a let.
    ExUnpack typeBinder binder package body ->
      ExUnpack typeBinder binder (normalizeExpr env package) (normalizeExpr (extendBinder env typeBinder) body)
    ExForeignCall call types arguments -> ExForeignCall call types (map (normalizeExpr env) arguments)
    _ -> expr

-- | Remove the default when explicit alternatives cover every known constructor.
-- Keep the case and all failures inside its constructor alternatives.
-- If the constructor set is unknown, keep the default.
normalizeCaseAlternatives :: TypeEnv -> Maybe Binder -> [Alt] -> [Alt]
normalizeCaseAlternatives env binder alternatives
  | Just named <- binder,
    any ((== AltDefault) . altCon) alternatives,
    Just tyCon <- typeHead (reduceType env (binderType named)),
    Just constructors <- Map.lookup tyCon (teDataCons env),
    not (null constructors),
    all (`Set.member` covered) constructors =
      filter ((/= AltDefault) . altCon) alternatives
  | otherwise = alternatives
  where
    covered = Set.fromList [constructor | Alt (AltData constructor) _ _ _ <- alternatives]

-- | Inline a lifted let binding that its body uses at most once, outside any
-- lambda or recursive binding. Such a binding is a thunk that is forced at
-- most once, so its right-hand side can move to the use without duplicating
-- work, and without it the desugared @case@ scrutinee is evaluated directly
-- instead of being allocated and then forced. A binding with no use is
-- dropped. Names are unique before tidying, so the move captures nothing.
--
-- A binding stays when its right-hand side has a lazy argument that is not
-- trivial and its use is inside such an argument. See 'inLazyArgument'.
normalizeLet :: TypeEnv -> Bind -> Expr -> Expr
normalizeLet env bind body
  | isLiftedBinder env binder,
    Occurrences count False <- occurrences (binderName binder) body,
    count <= 1,
    not (hasLazyArgument env (bindRhs bind) && inLazyArgument env (binderName binder) body) =
      substExpr (binderName binder) (bindRhs bind) body
  | otherwise = ExLet bind body
  where
    binder = bindBinder bind

-- | Whether a name occurs inside a lazy argument: an argument that is not
-- trivial and that has a lifted type. Such an argument becomes a thunk of
-- its own. A move of a binding into it puts the free variables of the
-- right-hand side into that thunk. When the right-hand side also has a lazy
-- argument, its thunk is then inside the other thunk. In a chain of such
-- bindings, each thunk contains all of the later free variables, and the
-- code grows with the square of the chain length. A derived @showsPrec@ of
-- a record is such a chain. An argument whose type is not known does not
-- count.
inLazyArgument :: TypeEnv -> Name -> Expr -> Bool
inLazyArgument env name expr = go expr == UsedLazily
  where
    go current =
      case current of
        ExVar var
          | var == name -> Used
          | otherwise -> Unused
        ExLit {} -> Unused
        ExApp function argument ->
          go function <> markLazy (lazyArgument function argument) (go argument)
        ExTyApp function _ -> go function
        ExLam _ body -> go body
        ExTyLam _ body -> go body
        ExLet bind body -> go (bindRhs bind) <> go body
        ExRec binds body -> foldMap (go . bindRhs) binds <> go body
        ExCase scrutinee _ (NE.toList -> alternatives) -> go scrutinee <> foldMap (go . altRhs) alternatives
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> go package <> go body
        ExCoercion {} -> Unused
        ExForeignCall _ _ arguments -> foldMap go arguments
    markLazy lazy use =
      case use of
        Used | lazy -> UsedLazily
        _ -> use
    lazyArgument = isLazyArgument env

-- | Whether an expression has a lazy argument. See 'inLazyArgument'.
hasLazyArgument :: TypeEnv -> Expr -> Bool
hasLazyArgument env = go
  where
    go current =
      case current of
        ExApp function argument -> isLazyArgument env function argument || go function || go argument
        ExTyApp function _ -> go function
        ExLam _ body -> go body
        ExTyLam _ body -> go body
        ExLet bind body -> go (bindRhs bind) || go body
        ExRec binds body -> any (go . bindRhs) binds || go body
        ExCase scrutinee _ alternatives -> go scrutinee || any (go . altRhs) alternatives
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> go package || go body
        ExForeignCall _ _ arguments -> any go arguments
        _ -> False

-- | Whether an argument of a function is not trivial and has a lifted type.
isLazyArgument :: TypeEnv -> Expr -> Expr -> Bool
isLazyArgument env function argument =
  not (trivialArgument argument)
    && case exprType env function >>= viewFun env of
      Just (argumentRep, _, _, _) -> isLiftedRep env argumentRep
      Nothing -> False

-- | Whether a name is used, and whether a use is inside a lazy argument.
data Use = Unused | Used | UsedLazily
  deriving (Eq, Ord)

instance Semigroup Use where
  (<>) = max

instance Monoid Use where
  mempty = Unused

-- | An argument that needs no thunk of its own.
trivialArgument :: Expr -> Bool
trivialArgument expr =
  case expr of
    ExVar {} -> True
    ExLit {} -> True
    ExCoercion {} -> True
    ExTyApp function _ -> trivialArgument function
    ExCast body _ -> trivialArgument body
    ExPack _ _ payload -> trivialArgument payload
    _ -> False

isLiftedBinder :: TypeEnv -> Binder -> Bool
isLiftedBinder env binder =
  maybe False (isLiftedRep env) (repOf env (binderType binder))

isLiftedRep :: TypeEnv -> Type -> Bool
isLiftedRep env rep =
  case reduceType env rep of
    TyCon name -> nameText name == "LiftedRep"
    TyApp (TyCon boxed) (TyCon levity) ->
      nameText boxed == "BoxedRep" && nameText levity == "Lifted"
    _ -> False

-- | How often a name occurs in an expression, and whether any occurrence
-- sits under a lambda or inside a recursive binding, where the surrounding
-- code may run more than once.
data Occurrences = Occurrences !Int !Bool

instance Semigroup Occurrences where
  Occurrences count1 repeated1 <> Occurrences count2 repeated2 =
    Occurrences (count1 + count2) (repeated1 || repeated2)

instance Monoid Occurrences where
  mempty = Occurrences 0 False

occurrences :: Name -> Expr -> Occurrences
occurrences name = go
  where
    go expr =
      case expr of
        ExVar var
          | var == name -> Occurrences 1 False
          | otherwise -> mempty
        ExLit {} -> mempty
        ExApp function argument -> go function <> go argument
        ExTyApp function _ -> go function
        ExLam _ body -> repeated (go body)
        ExTyLam _ body -> go body
        ExLet bind body -> go (bindRhs bind) <> go body
        ExRec binds body -> repeated (foldMap (go . bindRhs) binds) <> go body
        ExCase scrutinee _ (NE.toList -> alternatives) -> go scrutinee <> foldMap (go . altRhs) alternatives
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> go package <> go body
        ExCoercion {} -> mempty
        ExForeignCall _ _ arguments -> foldMap go arguments
    repeated (Occurrences count _) = Occurrences count (count > 0)

-- | Replace every occurrence of a name by an expression. A call of a
-- replacement lambda with a variable becomes the body of the lambda, with
-- the variable in place of the parameter. A shared match failure is such
-- a lambda.
substExpr :: Name -> Expr -> Expr -> Expr
substExpr name replacement = go
  where
    go expr =
      case expr of
        ExVar var
          | var == name -> replacement
          | otherwise -> expr
        ExApp (ExVar var) argument@(ExVar _)
          | var == name,
            ExLam parameter body <- replacement ->
              substExpr (binderName parameter) argument body
        ExLit {} -> expr
        ExApp function argument -> ExApp (go function) (go argument)
        ExTyApp function argument -> ExTyApp (go function) argument
        ExLam binder body -> ExLam binder (go body)
        ExTyLam binder body -> ExTyLam binder (go body)
        ExLet bind body -> ExLet (substBind bind) (go body)
        ExRec binds body -> ExRec (map substBind binds) (go body)
        ExCase scrutinee binder alternatives ->
          ExCase (go scrutinee) binder (fmap substAlt alternatives)
        ExAbsurd scrutinee resultType -> ExAbsurd (go scrutinee) resultType
        ExCast body coercion -> ExCast (go body) coercion
        ExPack package witness payload -> ExPack package witness (go payload)
        ExUnpack typeBinder binder package body -> ExUnpack typeBinder binder (go package) (go body)
        ExCoercion {} -> expr
        ExForeignCall call types arguments -> ExForeignCall call types (map go arguments)
    substBind bind = bind {bindRhs = go (bindRhs bind)}
    substAlt alternative = alternative {altRhs = go (altRhs alternative)}

normalizeApp :: Expr -> Expr -> Expr
normalizeApp function argument =
  case function of
    ExLam binder (ExCast (ExVar name) coercion)
      | name == binderName binder -> ExCast argument coercion
    ExLam binder body
      | Just reduced <- fillForeignArgument (binderName binder) argument body -> reduced
    _ -> ExApp function argument

-- | Apply a lambda that only passes its parameter to a foreign call. The
-- desugarer wraps each foreign call in one such lambda for each argument, so
-- an applied wrapper becomes a call with the argument in place. The parameter
-- has one use, so the argument moves without duplication of work.
fillForeignArgument :: Name -> Expr -> Expr -> Maybe Expr
fillForeignArgument parameter argument body =
  case body of
    ExLam binder inner -> ExLam binder <$> fillForeignArgument parameter argument inner
    ExForeignCall call types arguments
      | [_] <- filter isParameter arguments ->
          Just (ExForeignCall call types (map replace arguments))
    _ -> Nothing
  where
    isParameter expr =
      case expr of
        ExVar name -> name == parameter
        _ -> False
    replace expr
      | isParameter expr = argument
      | otherwise = expr

normalizeBind :: TypeEnv -> Bind -> Bind
normalizeBind env bind = bind {bindRhs = normalizeExpr env (bindRhs bind)}

normalizeAlt :: TypeEnv -> Alt -> Alt
normalizeAlt env alternative =
  alternative {altRhs = normalizeExpr altEnv (altRhs alternative)}
  where
    altEnv = foldl' extendBinder env (altTypeBinders alternative)
