-- | Copies of functions for the arguments that contain a recursive call.
--
-- Lean must see that each recursive function is monotone. It cannot see this
-- when a recursive call is in a function argument or in a dictionary argument:
--
-- > doesNotReturn x (GrinCase _ _ alternatives) =
-- >   foldr (\alternative result -> doesNotReturn x (rhs alternative) && result) True alternatives
--
-- This pass makes a copy of @foldr@ for this argument. The copy contains the
-- argument, and the free variables of the argument are parameters of the copy.
-- The copy thus calls @doesNotReturn@ directly, and the two functions are one
-- recursive group.
--
-- A small function that is not recursive needs no copy: its body replaces the
-- call. The pass changes only calls with such an argument. Other calls continue to
-- use the general function, so a proof about the general function applies.
module Whole.Specialize (Copies, noCopies, specializeProgram) where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf
import Aihc.Fc.Views (Arg, collectSpine)
import Aihc.Tc.Types (Unique (..))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict
import Data.Foldable (toList)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T
import Whole.Lift (Scope, close)
import Whole.Reduce (isAtom, isDictionaryReference, isValue, occurrences)
import Whole.Term

-- | A function and the known arguments of a call. A known argument has the
-- captured variables as parameters, and the names of its binders are standard.
type Key = (Name, [Maybe Expr])

data Copies = Copies
  { copyNames :: !(Map Key Name),
    -- | The function that a copy comes from, the first caller, and the number of
    -- copies of each function that this copy is in.
    copyOrigins :: !(Map Name CopyOrigin)
  }

data CopyOrigin = CopyOrigin
  { originFunction :: !Name,
    originCaller :: !Name,
    originDepths :: !(Map Name Int)
  }

noCopies :: Copies
noCopies = Copies Map.empty Map.empty

data Work = Work
  { copies :: !Copies,
    made :: ![ValDecl],
    names :: !(Set Name),
    -- | The copies that this step makes.
    fresh :: !(Set Name)
  }

type Specialize = StateT Work Fresh

-- | Make the copies that the calls of a program need. The result has the same
-- program when no call needs a copy.
specializeProgram :: TypeEnv -> Set Name -> Copies -> Program -> Fresh (Copies, Program)
specializeProgram types external before program = do
  (decls, work) <- runStateT (mapM decl (programDecls program)) (Work before [] (Map.keysSet declarations) Set.empty)
  pure (copies work, program {programDecls = decls <> map DeclVal (made work)})
  where
    declarations = Map.fromList [(valName declaration, declaration) | DeclVal declaration <- programDecls program, valName declaration `Set.notMember` external]
    recursive = Map.keysSet groups
    groups =
      Map.fromList
        [ (name, members)
        | CyclicSCC group <- stronglyConnComp [(name, name, Set.toList (valueNames (valBody declaration))) | (name, declaration) <- Map.toList declarations],
          let members = Set.fromList group,
          name <- group
        ]
    decl one =
      case one of
        DeclVal declaration
          | Just group <- Map.lookup (valName declaration) groups -> do
              body <- specialize types declarations recursive (valName declaration) group (valBody declaration)
              pure (DeclVal declaration {valBody = body})
        _ -> pure one

specialize :: TypeEnv -> Map Name ValDecl -> Set Name -> Name -> Set Name -> Expr -> Specialize Expr
specialize types declarations recursive caller group = go [] Map.empty
  where
    -- @functions@ has the local functions that contain a recursive call.
    go :: Scope -> Map Name Expr -> Expr -> Specialize Expr
    go scope functions expr =
      case expr of
        ExVar {} -> pure expr
        ExLit {} -> pure expr
        ExCoercion {} -> pure expr
        ExApp {} -> application
        ExTyApp {} -> application
        ExLam binder body -> ExLam binder <$> go (Right binder : scope) functions body
        ExTyLam binder body -> ExTyLam binder <$> go (Left binder : scope) functions body
        ExLet (Bind binder rhs) body -> do
          rhs' <- go scope functions rhs
          moves <- recurs functions rhs'
          let functions' = if moves then Map.insert (binderName binder) rhs' functions else functions
          ExLet (Bind binder rhs') <$> go (Right binder : scope) functions' body
        ExRec binds body -> do
          let inner = map (Right . bindBinder) binds <> scope
          rights <- mapM (go inner functions . bindRhs) binds
          ExRec (zipWith (Bind . bindBinder) binds rights) <$> go inner functions body
        ExCase scrutinee binder alternatives -> do
          scrutinee' <- go scope functions scrutinee
          let inner = map Right (toList binder) <> scope
              alternative alt = (\rhs -> alt {altRhs = rhs}) <$> go (map Right (reverse (altBinders alt)) <> map Left (reverse (altTypeBinders alt)) <> inner) functions (altRhs alt)
          ExCase scrutinee' binder <$> mapM alternative alternatives
        ExAbsurd scrutinee ty -> (`ExAbsurd` ty) <$> go scope functions scrutinee
        ExCast body coercion -> (`ExCast` coercion) <$> go scope functions body
        ExForeignCall call types' arguments -> ExForeignCall call types' <$> mapM (go scope functions) arguments
      where
        application = do
          let (function, arguments) = collectSpine expr
          arguments' <- mapM (either (pure . Left) (fmap Right . go scope functions)) arguments
          case function of
            ExVar name | Just declaration <- Map.lookup name declarations -> call scope functions declaration arguments'
            ExVar {} -> pure (applyArgs function arguments')
            _ -> (`applyArgs` arguments') <$> go scope functions function

    call scope functions declaration arguments = do
      expanded <- lift (mapM (either (pure . Left) (fmap Right . expand functions)) (take (length parameters) arguments))
      known <- mapM (either (const (pure True)) (recurs functions)) expanded
      if or [flag | (flag, Right _) <- zip known expanded]
        then do
          let patterns = List.dropWhileEnd (== Nothing) [if flag then Just argument else Nothing | (flag, argument) <- zip known expanded]
              others = [argument | (Nothing, argument) <- zip patterns arguments] <> drop (length patterns) arguments
              captured = close scope (foldMap (foldMap (either typeLocals freeLocals)) patterns)
          if isSmall patterns
            then do
              -- The reduction removes the function that has the arguments.
              body <- lift (instantiate noSubstitution (valBody declaration) >>= (`fill` patterns))
              go scope functions (applyArgs body others)
            else do
              copy <- copyOf declaration captured patterns
              pure $ case copy of
                Just name -> applyArgs (ExVar name) (map variable captured <> others)
                Nothing -> unchanged
        else pure unchanged
      where
        unchanged = applyArgs (ExVar (valName declaration)) arguments
        parameters = leadingBinders (valBody declaration)
        -- The program needs no copy, because the body can replace the call.
        isSmall patterns =
          valName declaration `Set.notMember` recursive
            && sizeOf (valBody declaration) <= 60
            && and [occurrences (binderName binder) (valBody declaration) <= 1 | (binder, Just (Right argument)) <- zip parameters patterns, not (isAtom argument)]

    -- The copy of a function for the known arguments.
    copyOf declaration captured patterns = do
      work <- get
      let key = (valName declaration, map (fmap (standard captured)) patterns)
          origins = copyOrigins (copies work)
          function = maybe (valName declaration) originFunction (Map.lookup (valName declaration) origins)
          root = maybe caller originCaller (Map.lookup caller origins)
          depths = Map.insertWith (+) function 1 (maybe Map.empty originDepths (Map.lookup caller origins))
      case (Map.lookup key (copyNames (copies work)), instantiateType (valType declaration) patterns) of
        (Just name, _) -> pure (Just name)
        (Nothing, Just ty) | Map.findWithDefault 0 function depths <= maximumDepth -> do
          let name = newName (names work) root (nameText function)
              origin = CopyOrigin function root depths
              Copies {copyNames = existing} = copies work
          put
            work
              { copies = Copies (Map.insert key name existing) (Map.insert name origin origins),
                names = Set.insert name (names work),
                fresh = Set.insert name (fresh work)
              }
          body <- lift (instantiate noSubstitution (valBody declaration) >>= (`fill` patterns))
          whole <- lift (instantiate noSubstitution (List.foldr abstract body captured))
          -- The recursive call of the function has the same known arguments.
          whole' <- specialize types declarations recursive name group whole
          modify $ \after ->
            after
              { made =
                  ValDecl
                    { valVis = Private,
                      valName = name,
                      valType = List.foldr abstractType ty captured,
                      valBody = whole',
                      valInline = InlineDefault
                    }
                    : made after
              }
          pure (Just name)
        _ -> pure Nothing

    maximumDepth = 3 :: Int

    -- A local function that contains a recursive call moves into the argument.
    expand functions argument
      | any (`Map.member` functions) (Set.toList (valueNames argument)) = do
          values <- mapM (instantiate noSubstitution) (Map.restrictKeys functions (valueNames argument))
          substitute noSubstitution {valuesOf = values} argument >>= expand functions
      | otherwise = pure argument

    -- Whether a value contains a recursive call that the program does not do now.
    recurs functions argument = do
      copied <- gets fresh
      let again name = name `Set.member` group || name `Set.member` copied || name `Map.member` functions
      pure (isDelayed declarations argument && any again (Set.toList (valueNames argument)))

    instantiateType ty patterns =
      case patterns of
        [] -> Just ty
        Just (Left argument) : rest | Just (binder, body) <- viewForAll types ty -> instantiateType (substType (binderName binder) argument body) rest
        Just (Right _) : rest | Just (_, _, _, result) <- viewFun types ty -> instantiateType result rest
        Nothing : rest | Just (r1, r2, argument, result) <- viewFun types ty -> TyFun r1 r2 argument <$> instantiateType result rest
        _ -> Nothing

    abstract binder body = either (`ExTyLam` body) (`ExLam` body) binder
    abstractType binder body = either (`TyForAll` body) (\own -> TyFun unknownRep unknownRep (binderType own) body) binder
    -- The Lean code does not use a runtime representation.
    unknownRep = TyCon caller {nameText = "LiftedRep", nameSort = SortSynonym}
    variable = either (Left . TyVar . binderName) (Right . ExVar . binderName)

    -- Two arguments that differ only in the names of variables are equal.
    standard captured argument = evalState (instantiate noSubstitution (List.foldr abstract (either (ExCoercion . CoRefl) id argument) captured)) 0

-- | A name for the copy of a function that a caller uses.
newName :: Set Name -> Name -> T.Text -> Name
newName used caller function = head (filter (`Set.notMember` used) [caller {nameText = nameText caller <> "." <> function <> suffix} | suffix <- "" : map (T.pack . show) [(1 :: Int) ..]])

-- | A value whose evaluation is complete, but that contains expressions which
-- the program evaluates later: a function, or data that contains a function.
isDelayed :: Map Name ValDecl -> Expr -> Bool
isDelayed declarations = go
  where
    go expr =
      case expr of
        ExLam {} -> True
        ExTyLam _ body -> go body
        ExCast body _ -> go body
        _ | isDictionaryReference expr -> True
        _ ->
          case collectSpine expr of
            (ExVar name, arguments)
              | nameSort name == SortDataConstructor -> all (either (const True) isSimple) arguments
              | Just declaration <- Map.lookup name declarations ->
                  length arguments < length (leadingBinders (valBody declaration)) && all (either (const True) isSimple) arguments
              | isLocal name -> null arguments
            _ -> False
    isSimple expr = isValue expr || go expr

-- | Put the known arguments into the body of a function.
fill :: Expr -> [Maybe Arg] -> Fresh Expr
fill function patterns =
  case (function, patterns) of
    (_, []) -> pure function
    (ExTyLam binder body, Just (Left ty) : rest) -> substitute noSubstitution {typesOf = Map.singleton (binderName binder) ty} body >>= (`fill` rest)
    (ExLam binder body, Just (Right value) : rest) -> substitute noSubstitution {valuesOf = Map.singleton (binderName binder) value} body >>= (`fill` rest)
    (ExLam binder body, Nothing : rest) -> ExLam binder <$> fill body rest
    _ -> error "The arguments of a call do not agree with the parameters."

leadingBinders :: Expr -> [Binder]
leadingBinders expr =
  case expr of
    ExLam binder body -> binder : leadingBinders body
    ExTyLam binder body -> binder : leadingBinders body
    _ -> []
