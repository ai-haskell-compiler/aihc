-- | Move each local recursive group to the top level.
--
-- The new function has the type variables and the variables of its context as
-- its first parameters. In Lean, each recursive function then has a name of
-- its own, and a theorem can use it.
module Whole.Lift (liftProgram, Scope, close) where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.Views (Arg)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, modify, runStateT, state)
import Data.Foldable (toList)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Whole.Term

-- | A binder of the context. 'Left' is a type binder.
type Scope = [Either Binder Binder]

-- | The new declarations, and the names that are in use.
type Lift = StateT ([Decl], Set.Set Name) Fresh

liftProgram :: Program -> Fresh Program
liftProgram program = do
  (decls, (lifted, _)) <- runStateT (mapM decl (programDecls program)) ([], names)
  pure program {programDecls = decls <> lifted}
  where
    names = Set.fromList [valName declaration | DeclVal declaration <- programDecls program]
    decl one =
      case one of
        DeclVal declaration -> do
          body <- liftExpr (valName declaration) [] (valBody declaration)
          pure (DeclVal declaration {valBody = body})
        _ -> pure one

liftExpr :: Name -> Scope -> Expr -> Lift Expr
liftExpr outer = go
  where
    go scope expr =
      case expr of
        ExVar {} -> pure expr
        ExLit {} -> pure expr
        ExCoercion {} -> pure expr
        ExApp function argument -> ExApp <$> go scope function <*> go scope argument
        ExTyApp function ty -> (`ExTyApp` ty) <$> go scope function
        ExLam binder body -> ExLam binder <$> go (Right binder : scope) body
        ExTyLam binder body -> ExTyLam binder <$> go (Left binder : scope) body
        ExLet (Bind binder rhs) body -> do
          rhs' <- go scope rhs
          ExLet (Bind binder rhs') <$> go (Right binder : scope) body
        ExRec binds body
          | all (isFunction . bindRhs) binds -> group scope binds body
          | otherwise -> do
              let inner = map (Right . bindBinder) binds <> scope
              rights <- mapM (go inner . bindRhs) binds
              ExRec (zipWith (\bind -> Bind (bindBinder bind)) binds rights) <$> go inner body
        ExCase scrutinee binder alternatives -> do
          scrutinee' <- go scope scrutinee
          let inner = map Right (toList binder) <> scope
          ExCase scrutinee' binder <$> mapM (\alt -> (\rhs -> alt {altRhs = rhs}) <$> go (map Right (altBinders alt) <> map Left (altTypeBinders alt) <> inner) (altRhs alt)) alternatives
        ExAbsurd scrutinee ty -> (`ExAbsurd` ty) <$> go scope scrutinee
        ExCast body coercion -> (`ExCast` coercion) <$> go scope body
        ExForeignCall call types arguments -> ExForeignCall call types <$> mapM (go scope) arguments
    group scope binds body = do
      let members = Set.fromList (map (binderName . bindBinder) binds)
          free = foldMap (freeLocals . bindRhs) binds `Set.difference` members
          captured = close scope free
          arguments = map (either (Left . TyVar . binderName) (Right . ExVar . binderName)) captured :: [Arg]
      tops <- mapM (newName . binderName . bindBinder) binds
      let calls = Map.fromList [(binderName (bindBinder bind), applyArgs (ExVar top) arguments) | (bind, top) <- zip binds tops] :: Map Name Expr
          replace = lift . substitute noSubstitution {valuesOf = calls}
      sequence_
        [ do
            rhs <- replace (bindRhs bind)
            -- The copy has its own names for the parameters.
            whole <- lift (instantiate noSubstitution (List.foldl' abstract rhs (reverse captured)))
            whole' <- liftExpr top [] whole
            modify $ \(decls, names) ->
              ( DeclVal
                  ValDecl
                    { valVis = Private,
                      valName = top,
                      valType = List.foldl' abstractType (binderType (bindBinder bind)) (reverse captured),
                      valBody = whole',
                      valInline = InlineDefault
                    }
                  : decls,
                names
              )
        | (bind, top) <- zip binds tops
        ]
      replace body >>= go scope
    newName local = state $ \(decls, names) ->
      let candidates = [(nameText outer <> "." <> nameText local <> suffix) | suffix <- "" : map (T.pack . show) [(1 :: Int) ..]]
          top text = outer {nameText = text}
          chosen = head (filter (`Set.notMember` names) (map top candidates))
       in (chosen, (decls, Set.insert chosen names))
    abstract body = either (`ExTyLam` body) (`ExLam` body)
    abstractType body = either (`TyForAll` body) (\binder -> TyFun unknownRep unknownRep (binderType binder) body)
    -- The Lean code does not use a runtime representation.
    unknownRep = TyCon outer {nameText = "LiftedRep", nameSort = SortSynonym}

-- | The binders of the scope that the free names need, from the first to the
-- last. The type of a variable needs its type variables too.
close :: Scope -> Set.Set Name -> Scope
close scope free = snd (List.foldl' step (free, []) scope)
  where
    step (needed, kept) entry
      | binderName binder `Set.member` needed = (needed <> typeLocals (binderType binder), entry : kept)
      | otherwise = (needed, kept)
      where
        binder = either id id entry

isFunction :: Expr -> Bool
isFunction expr =
  case expr of
    ExLam {} -> True
    ExTyLam _ body -> isFunction body
    ExCast body _ -> isFunction body
    _ -> False
