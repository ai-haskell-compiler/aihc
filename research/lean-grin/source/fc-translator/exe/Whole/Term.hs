-- | Names, free variables, and substitution for System FC expressions.
--
-- After 'uniqueProgram', each local binder of the program has a name of its
-- own. 'instantiate' gives new names to the binders of each copy, so a
-- substitution cannot capture a variable.
module Whole.Term
  ( Fresh,
    Substitution (..),
    noSubstitution,
    freshName,
    instantiate,
    substitute,
    uniqueProgram,
    freeLocals,
    typeLocals,
    applyArgs,
    mapValues,
    sizeOf,
    children,
    valueNames,
    isLocal,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (substTypes)
import Aihc.Fc.Views (Arg)
import Aihc.Tc.Types (Unique (..))
import Control.Monad.Trans.State.Strict (State, state)
import Data.Foldable (toList)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | A supply of numbers for new names.
type Fresh = State Int

freshName :: Name -> Fresh Name
freshName name = state $ \next -> (name {nameOrigin = OriginLocal (Unique next)}, next + 1)

isLocal :: Name -> Bool
isLocal name =
  case nameOrigin name of
    OriginLocal {} -> True
    OriginTop {} -> False

data Substitution = Substitution
  { typesOf :: !(Map Name Type),
    valuesOf :: !(Map Name Expr)
  }

noSubstitution :: Substitution
noSubstitution = Substitution Map.empty Map.empty

-- | Substitute, and give a new name to each binder.
instantiate :: Substitution -> Expr -> Fresh Expr
instantiate = walk freshName

-- | Substitute, and keep the names of the binders.
substitute :: Substitution -> Expr -> Fresh Expr
substitute = walk pure

walk :: (Name -> Fresh Name) -> Substitution -> Expr -> Fresh Expr
walk rename = go
  where
    go current expr =
      case expr of
        ExVar name -> pure (Map.findWithDefault expr name (valuesOf current))
        ExLit literal ty -> pure (ExLit literal ty)
        ExApp function argument -> ExApp <$> go current function <*> go current argument
        ExTyApp function ty -> (`ExTyApp` onType current ty) <$> go current function
        ExLam binder body -> do
          (binder', inner) <- valueBinder current binder
          ExLam binder' <$> go inner body
        ExTyLam binder body -> do
          (binder', inner) <- typeBinder current binder
          ExTyLam binder' <$> go inner body
        ExLet (Bind binder rhs) body -> do
          rhs' <- go current rhs
          (binder', inner) <- valueBinder current binder
          ExLet (Bind binder' rhs') <$> go inner body
        ExRec binds body -> do
          (inner, binders) <- manyBinders valueBinder current (map bindBinder binds)
          rights <- mapM (go inner . bindRhs) binds
          ExRec (zipWith Bind binders rights) <$> go inner body
        ExCase scrutinee binder alternatives -> do
          scrutinee' <- go current scrutinee
          (binder', inner) <- case binder of
            Nothing -> pure (Nothing, current)
            Just named -> do
              (named', scoped) <- valueBinder current named
              pure (Just named', scoped)
          ExCase scrutinee' binder' <$> mapM (alternative inner) alternatives
        ExAbsurd scrutinee ty -> (`ExAbsurd` onType current ty) <$> go current scrutinee
        ExCast body coercion -> (`ExCast` onCoercion current coercion) <$> go current body
        ExCoercion coercion -> pure (ExCoercion (onCoercion current coercion))
        ExForeignCall call types arguments -> ExForeignCall call (map (onType current) types) <$> mapM (go current) arguments
    alternative current (Alt con typeBinders binders rhs) = do
      (typed, typeBinders') <- manyBinders typeBinder current typeBinders
      (inner, binders') <- manyBinders valueBinder typed binders
      Alt con typeBinders' binders' <$> go inner rhs
    manyBinders one current binders =
      case binders of
        [] -> pure (current, [])
        first : rest -> do
          (first', inner) <- one current first
          (final, rest') <- manyBinders one inner rest
          pure (final, first' : rest')
    valueBinder current binder = do
      name <- rename (binderName binder)
      pure
        ( binder {binderName = name, binderType = onType current (binderType binder)},
          current {valuesOf = Map.insert (binderName binder) (ExVar name) (valuesOf current)}
        )
    typeBinder current binder = do
      name <- rename (binderName binder)
      pure
        ( binder {binderName = name, binderType = onType current (binderType binder)},
          current {typesOf = Map.insert (binderName binder) (TyVar name) (typesOf current)}
        )
    onType current = substTypes (typesOf current)
    onCoercion current coercion =
      case coercion of
        CoVar name ->
          case Map.lookup name (valuesOf current) of
            Just (ExVar other) -> CoVar other
            Just (ExCoercion other) -> other
            _ -> coercion
        CoRefl ty -> CoRefl (onType current ty)
        CoSym inner -> CoSym (onCoercion current inner)
        CoTrans left right -> CoTrans (onCoercion current left) (onCoercion current right)
        CoApp left right -> CoApp (onCoercion current left) (onCoercion current right)
        CoFun left right -> CoFun (onCoercion current left) (onCoercion current right)
        CoForAll binder body -> CoForAll binder (onCoercion current {typesOf = Map.delete (binderName binder) (typesOf current)} body)
        CoNth index inner -> CoNth index (onCoercion current inner)
        CoLeft inner -> CoLeft (onCoercion current inner)
        CoRight inner -> CoRight (onCoercion current inner)
        CoTyConApp name inners -> CoTyConApp name (map (onCoercion current) inners)
        CoAxiom name types -> CoAxiom name (map (onType current) types)

-- | Give each local binder of a program a name of its own.
uniqueProgram :: Program -> Fresh Program
uniqueProgram = mapValues (instantiate noSubstitution . valBody)

-- | Replace the body of each value.
mapValues :: (Monad m) => (ValDecl -> m Expr) -> Program -> m Program
mapValues change program = do
  decls <- mapM decl (programDecls program)
  pure program {programDecls = decls}
  where
    decl one =
      case one of
        DeclVal declaration -> do
          body <- change declaration
          pure (DeclVal declaration {valBody = body})
        _ -> pure one

applyArgs :: Expr -> [Arg] -> Expr
applyArgs = List.foldl' (\function -> either (ExTyApp function) (ExApp function))

-- | The direct parts of an expression.
children :: Expr -> [Expr]
children expr =
  case expr of
    ExVar {} -> []
    ExLit {} -> []
    ExApp function argument -> [function, argument]
    ExTyApp function _ -> [function]
    ExLam _ body -> [body]
    ExTyLam _ body -> [body]
    ExLet bind body -> [bindRhs bind, body]
    ExRec binds body -> map bindRhs binds <> [body]
    ExCase scrutinee _ alternatives -> scrutinee : map altRhs (toList alternatives)
    ExAbsurd scrutinee _ -> [scrutinee]
    ExCast body _ -> [body]
    ExCoercion {} -> []
    ExForeignCall _ _ arguments -> arguments

-- | The number of parts of an expression.
sizeOf :: Expr -> Int
sizeOf expr = 1 + sum (map sizeOf (children expr))

-- | Each value name that an expression mentions.
valueNames :: Expr -> Set Name
valueNames expr =
  case expr of
    ExVar name -> Set.singleton name
    _ -> foldMap valueNames (children expr)

-- | The free type variables of a type.
typeLocals :: Type -> Set Name
typeLocals ty =
  case ty of
    TyVar name -> Set.singleton name
    TyCon {} -> Set.empty
    TyLit {} -> Set.empty
    TyApp function argument -> typeLocals function <> typeLocals argument
    TyFun r1 r2 argument result -> foldMap typeLocals [r1, r2, argument, result]
    TyForAll binder body -> typeLocals (binderType binder) <> Set.delete (binderName binder) (typeLocals body)
    TyEq left right -> typeLocals left <> typeLocals right

-- | The local names, of types and of values, that occur in an expression and
-- that the expression does not bind. Each binder must have its own name.
freeLocals :: Expr -> Set Name
freeLocals expr = Set.filter isLocal (mentioned expr) `Set.difference` bound expr
  where
    mentioned current = here current <> foldMap mentioned (children current)
    here current =
      case current of
        ExVar name -> Set.singleton name
        ExLit _ ty -> typeLocals ty
        ExTyApp _ ty -> typeLocals ty
        ExLam binder _ -> typeLocals (binderType binder)
        ExTyLam binder _ -> typeLocals (binderType binder)
        ExLet bind _ -> typeLocals (binderType (bindBinder bind))
        ExRec binds _ -> foldMap (typeLocals . binderType . bindBinder) binds
        ExCase _ binder alternatives ->
          foldMap (typeLocals . binderType) (toList binder)
            <> foldMap (\alt -> foldMap (typeLocals . binderType) (altTypeBinders alt <> altBinders alt)) alternatives
        ExAbsurd _ ty -> typeLocals ty
        ExForeignCall _ types _ -> foldMap typeLocals types
        ExCast _ coercion -> coercionLocals coercion
        ExCoercion coercion -> coercionLocals coercion
        ExApp {} -> Set.empty
    bound current = binders current <> foldMap bound (children current)
    binders current =
      Set.fromList . map binderName $ case current of
        ExLam binder _ -> [binder]
        ExTyLam binder _ -> [binder]
        ExLet bind _ -> [bindBinder bind]
        ExRec binds _ -> map bindBinder binds
        ExCase _ binder alternatives -> toList binder <> concatMap (\alt -> altTypeBinders alt <> altBinders alt) alternatives
        _ -> []
    coercionLocals coercion =
      case coercion of
        CoVar name -> Set.singleton name
        CoRefl ty -> typeLocals ty
        CoSym inner -> coercionLocals inner
        CoTrans left right -> coercionLocals left <> coercionLocals right
        CoApp left right -> coercionLocals left <> coercionLocals right
        CoFun left right -> coercionLocals left <> coercionLocals right
        CoForAll binder body -> typeLocals (binderType binder) <> Set.delete (binderName binder) (coercionLocals body)
        CoNth _ inner -> coercionLocals inner
        CoLeft inner -> coercionLocals inner
        CoRight inner -> coercionLocals inner
        CoTyConApp _ inners -> foldMap coercionLocals inners
        CoAxiom _ types -> foldMap typeLocals types
