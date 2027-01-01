{-# LANGUAGE OverloadedStrings #-}

-- | The environment and the state of the lowering to GRIN, the names that it
-- makes, and the functions that it emits.
module Aihc.Grin.Lower.Env
  ( LowerEnv (..),
    LoopEnvironment (..),
    PublicEntry (..),
    LocalFunction (..),
    localFunctionArity,
    LowerState (..),
    FunctionSource (..),
    LowerM,
    emitGlobalApplication,
    emitApplication,
    declarePrimitive,
    privateFunctionNode,
    hasValueGlobal,
    valueGlobalName,
    collectApplications,
    applyArgumentGroups,
    stripValueWrappers,
    stableGlobalName,
    constructorTag,
    partialConstructorArity,
    isNullaryConstructor,
    lookupGlobalName,
    lookupNameType,
    applySubstitution,
    reduce,
    extendTypeBinder,
    substituteTypeBinder,
    extendTermBinder,
    bindLocal,
    freshVars,
    freshVar,
    freshFunction,
    emitFunction,
    emitFunctionAt,
    sourcedBy,
    lambdaSourced,
    liftEither,
    throwLower,
  )
where

import Aihc.Fc qualified as Fc
import Aihc.Fc.TypeOf qualified as TypeOf
import Aihc.Grin.Syntax
import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Types (Unique (..))
import Control.Applicative ((<|>))
import Control.Monad (mfilter)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, get, modify')
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

data LowerEnv = LowerEnv
  { lowerTypes :: !TypeOf.TypeEnv,
    lowerLocals :: !(Map Fc.Name [GrinVar]),
    lowerTypeSubstitution :: !(Map Fc.Name Fc.Type),
    lowerGlobalNames :: !(Map Fc.Name Text),
    lowerConstructorArities :: !(Map Fc.Name Int),
    lowerLocalFunctions :: !(Map Fc.Name LocalFunction),
    -- | The loop environments that the function has a pointer to, the
    -- innermost first. See 'shareCaptures'.
    lowerLoopEnvironments :: ![LoopEnvironment],
    -- | The constructors that the program declares. A fetch names the
    -- layout of its constructor, which the program must declare.
    lowerDeclaredConstructors :: !(Set Fc.Name),
    -- | The index of each known constructor in its data declaration.
    lowerConstructorIndices :: !(Map Fc.Name Int),
    -- | The top-level values that the program declares. Every other value
    -- with a top-level name is imported.
    lowerDeclaredValues :: !(Set Fc.Name),
    -- | The entry of each public value of the program. See 'PublicEntry'.
    lowerPublicEntries :: !(Map Fc.Name PublicEntry),
    -- | The local variables that point to a value in weak-head normal
    -- form: the binder of a case, the binder of a strict field of a
    -- constructor, and a recursive binding whose node is a value. Such a
    -- variable never points to a thunk or to an indirection. See
    -- 'strictOperand'.
    lowerValueVars :: !(Set GrinVar),
    -- | The type environment of the top level, without the binders of a
    -- local scope. 'publicEntry' uses it, because an equality in a local
    -- scope can change a representation.
    lowerTopTypes :: !TypeOf.TypeEnv,
    -- | The place in the source of the innermost local binding or lambda
    -- that lowering works on, if it has one. A thunk or a closure takes
    -- this place. See 'grinSourceLocations'.
    lowerSource :: !(Maybe Fc.SourceLocation),
    -- | Whether partial applications of different imported values share a
    -- function. See 'partialApplier'.
    lowerCompact :: !Bool
  }

-- | The environment node of a loop: the constructor of the node, and the
-- variables that it holds, by the name of each one in System FC. See
-- 'shareCaptures'.
data LoopEnvironment = LoopEnvironment
  { -- | The name that stands for the pointer of the node in 'lowerLocals'
    -- and in the captures of a function.
    loopEnvironmentName :: !Fc.Name,
    loopEnvironmentPointer :: !GrinVar,
    loopEnvironmentTag :: !GrinNodeTag,
    loopEnvironmentFields :: ![(Fc.Name, [GrinVar])]
  }

-- | The function that another unit calls directly for a saturated use of a
-- public value.
--
-- Its shape comes from the declared type of the value alone: one parameter
-- group for each arrow after the quantifiers, and the result after the last
-- arrow. Thus the unit that declares the value and the unit that imports it
-- find the same entry without more facts. The name gives the shape too, so
-- two units that do not agree on the shape do not link.
--
-- The entry of a function whose code has this shape is the function itself.
-- Any other public value with an arrow in its type gets a wrapper that
-- applies the value to the arguments. See 'publicWrapper'.
data PublicEntry = PublicEntry
  { publicEntryName :: !FunctionName,
    publicEntryLayouts :: ![[GrinRep]],
    publicEntryResultRep :: !GrinResultRep
  }

-- | A top-level function of this module. Its entry function is named before
-- any code is lowered, so a call of it compiles to a direct call and a
-- suspension of it to a plain thunk node.
data LocalFunction = LocalFunction
  { localFunctionEntry :: !FunctionName,
    -- | The runtime layout of every logical parameter.
    localFunctionLayouts :: ![[GrinRep]],
    localFunctionResultRep :: !GrinResultRep,
    -- | Whether another module can name this function. Only an exported
    -- function gets a global; see 'privateFunctionNode'.
    localFunctionExported :: !Bool,
    localFunctionCaptures :: ![Fc.Name],
    -- | For each logical parameter, whether each call gives a pointer to a
    -- value in weak-head normal form. See 'valueParameters'. A public
    -- top-level function has no such parameter: an unknown call can enter
    -- it. A private top-level function has them only when the program uses
    -- it in saturated direct calls alone. See 'localFunctionTable'.
    localFunctionValueParameters :: ![Bool]
  }

localFunctionArity :: LocalFunction -> Int
localFunctionArity = length . localFunctionLayouts

data LowerState = LowerState
  { lowerNextUnique :: !Int,
    -- | The top-level value that lowering works on. Each function that this
    -- value needs takes its name and its scope from this name.
    lowerCurrentValue :: !(Maybe Fc.Name),
    lowerUsedFunctions :: !FunctionNames,
    lowerFunctionsRev :: ![GrinFunction],
    -- | The primitives that the module calls, by name.
    lowerPrimitives :: !(Map Text (GrinVar, Int)),
    -- | The C functions that the module calls, by the name of their import.
    lowerForeignCalls :: !(Map Text GrinForeignCall),
    -- | The function of each foreign import that the module applies to too
    -- few arguments. The function takes every argument of the import.
    lowerForeignFunctions :: !(Map Text FunctionName),
    -- | The static closure of each private function that the module uses as
    -- a value, by the name of its global. See 'valueGlobalName'.
    lowerValueGlobals :: !(Map Text GrinNode),
    -- | The entries of other units that the module calls, by name.
    lowerExternFunctions :: !(Map FunctionName GrinExternFunction),
    -- | The function that applies an imported value to its first arguments,
    -- by the value and the number of arguments. See 'partialApplier'.
    lowerPartialAppliers :: !(Map (Fc.Name, Int) FunctionName),
    -- | The top-level values of the module whose global is a static node
    -- in weak-head normal form. See 'valueGlobalNames'.
    lowerValueGlobalNames :: !(Set Fc.Name),
    -- | The environment constructors of the closures that keep their
    -- captured values in a separate node. See 'makeClosure'.
    lowerEnvironmentConstructorsRev :: ![GrinConstructorDecl],
    -- | The closure of each foreign export, by the name of its global. The
    -- C function of the export applies it. See 'lowerForeignExport'.
    lowerExportGlobals :: !(Map Text GrinNode),
    -- | Each function that lowering made, with the place in the source
    -- that it comes from. See 'grinSourceLocations'.
    lowerFunctionValuesRev :: ![(FunctionName, FunctionSource)],
    -- | The functions that apply a value to arguments with these layouts.
    -- See 'sharedApplier'.
    lowerSharedAppliers :: !(Map [GrinRep] FunctionName),
    -- | The global of each node without a local value. See 'constantNode'.
    lowerConstantNodes :: !(Map GrinNode Text)
  }

-- | The place in the source of a function that lowering made.
data FunctionSource
  = -- | The function comes from a local binding or a lambda with this
    -- place.
    FunctionAt !Fc.SourceLocation
  | -- | The function comes from this top-level value, and from no local
    -- binding or lambda with a place.
    FunctionOfValue !Fc.Name

type LowerM = StateT LowerState (Either String)

-- | Emit a function with this name that evaluates a top-level value and
-- applies it to arguments of these layouts.
emitGlobalApplication :: LowerEnv -> Fc.Name -> FunctionName -> [[GrinRep]] -> GrinResultRep -> LowerM ()
emitGlobalApplication env name functionName layouts resultRep = do
  globalName <- lookupGlobalName env name
  emitApplication functionName [] (GrinGlobalValue globalName) layouts resultRep

-- | Emit a function with this name that evaluates a value and applies it to
-- arguments of these layouts. The given parameters are before the arguments.
emitApplication :: FunctionName -> [GrinVar] -> GrinValue -> [[GrinRep]] -> GrinResultRep -> LowerM ()
emitApplication functionName parameters value layouts resultRep = do
  groups <- mapM (mapM (freshVar "argument")) layouts
  function <- freshVar "function_whnf" liftedGrinRep
  applied <- applyArgumentGroups resultRep (GrinVarValue function) (map (map GrinVarValue) groups)
  emitFunction
    GrinFunction
      { grinFunctionName = functionName,
        grinFunctionParameters = parameters <> concat groups,
        grinFunctionResultRep = resultRep,
        grinFunctionBody = GrinBind [function] (GrinEval EvalUpdate liftedGrinRep value) applied
      }

-- | Declare a primitive that the module calls: its name, the number of its
-- arguments, and the representation of its result.
declarePrimitive :: Text -> Int -> GrinRep -> LowerM ()
declarePrimitive name arity resultRep =
  modify' (\state -> state {lowerPrimitives = Map.insert name (GrinVar name (-2000000000 + arity) resultRep, arity) (lowerPrimitives state)})

-- | The partial-application node of a private top-level function, or
-- 'Nothing' for a name that has a global of its own.
--
-- A private function gets no global from its declaration: nearly every use
-- of one is a saturated call, which never touches a cell. A use as a value
-- — passing it, suspending it, storing it in a field — needs this node,
-- and 'valueGlobalName' makes it one static object that every such use
-- shares. It has no fields because a top-level binding captures nothing.
privateFunctionNode :: LowerEnv -> Fc.Name -> Maybe GrinNode
privateFunctionNode env name =
  case Map.lookup name (lowerLocalFunctions env) of
    Just function
      | not (localFunctionExported function) ->
          Just (GrinNode (GrinClosure (localFunctionEntry function) (localFunctionLayouts function)) [])
    _ -> Nothing

-- | Whether a top-level name of this module has a global at a use site:
-- everything but a constructor of one field or more. See 'valueGlobalName'.
hasValueGlobal :: LowerEnv -> Fc.Name -> Bool
hasValueGlobal env name = isNothing (partialConstructorArity env name)

-- | The global that names a top-level value at a use site: the one its
-- declaration gets, or, for a private function, the static closure that
-- its first use as a value gives it. A static node can only refer to a
-- static object, so a private function that a dictionary or another
-- top-level constructor application names as a field must be one, and a
-- local use then shares that object instead of allocating a closure.
valueGlobalName :: LowerEnv -> Fc.Name -> LowerM Text
valueGlobalName env name = do
  globalName <- lookupGlobalName env name
  case privateFunctionNode env name of
    Just node -> modify' (\state -> state {lowerValueGlobals = Map.insert globalName node (lowerValueGlobals state)})
    Nothing -> pure ()
  pure globalName

collectApplications :: Fc.Expr -> (Fc.Expr, [Fc.Expr])
collectApplications expression = go expression []
  where
    go (Fc.ExApp function argument) arguments = go function (argument : arguments)
    go (Fc.ExTyApp function _) arguments = go function arguments
    go (Fc.ExCast function _) arguments = go function arguments
    go (Fc.ExPack _ _ function) arguments = go function arguments
    go function arguments = (function, arguments)

-- | Apply argument groups to a function value. An application takes at most
-- 'grinApplyGroupLimit' groups, so more groups make a chain of
-- applications.
applyArgumentGroups :: GrinResultRep -> GrinValue -> [[GrinValue]] -> LowerM GrinExpr
applyArgumentGroups resultRep functionValue groups =
  case splitAt grinApplyGroupLimit groups of
    ([], _) -> throwLower "GRIN application needs an argument group"
    (now, []) -> pure (GrinApply resultRep functionValue now)
    (now, later) -> do
      applied <- freshVar "function_application" liftedGrinRep
      rest <- applyArgumentGroups resultRep (GrinVarValue applied) later
      pure (GrinBind [applied] (GrinApply liftedResultRep functionValue now) rest)

-- | Drop the type applications and casts that carry no runtime value.
stripValueWrappers :: Fc.Expr -> Fc.Expr
stripValueWrappers expression =
  case expression of
    Fc.ExTyApp inner _ -> stripValueWrappers inner
    Fc.ExCast inner _ -> stripValueWrappers inner
    Fc.ExPack _ _ inner -> stripValueWrappers inner
    _ -> expression

-- | GRIN identifies a top-level name by its package, its module, and its text.
-- Globals and constructor tags use the same encoding, so that the printer, the
-- linker, and the backends all split a name in one way.
stableGlobalName :: Fc.Name -> Text
stableGlobalName name =
  case Fc.nameOrigin name of
    Fc.OriginTop (PackageId packageName) moduleName ->
      grinScopedName packageName moduleName (Fc.nameText name)
    Fc.OriginLocal (Unique unique) -> Fc.nameText name <> "\0" <> T.pack (show unique)

constructorTag :: Fc.Name -> Text
constructorTag = stableGlobalName

-- | The arity of a constructor whose bare name allocates a partial
-- application node, rather than naming a global.
--
-- A partial application of a constructor is built where it is used, exactly
-- like the partial application of a function next to it. A nullary
-- constructor is not one of these: its node is a complete value whose
-- identity @casMutVar#@ and pointer equality can observe, so its name still
-- refers to the one object the backends give it.
partialConstructorArity :: LowerEnv -> Fc.Name -> Maybe Int
partialConstructorArity env name =
  mfilter (> 0) (Map.lookup name (lowerConstructorArities env))

-- | Whether a name is a constructor with no fields. Its global is one
-- static node in weak head normal form.
isNullaryConstructor :: LowerEnv -> Fc.Name -> Bool
isNullaryConstructor env name =
  Map.lookup name (lowerConstructorArities env) == Just 0

lookupGlobalName :: LowerEnv -> Fc.Name -> LowerM Text
lookupGlobalName env name =
  maybe (throwLower ("GRIN has no global name for: " <> show name)) pure (Map.lookup name (lowerGlobalNames env))

lookupNameType :: LowerEnv -> Fc.Name -> LowerM Fc.Type
lookupNameType env name =
  case Map.lookup name (TypeOf.teBinders (lowerTypes env)) <|> TypeOf.lookupHeaderType (lowerTypes env) name of
    Just sourceType -> pure (applySubstitution env sourceType)
    Nothing -> throwLower ("GRIN has no type for: " <> show name)

applySubstitution :: LowerEnv -> Fc.Type -> Fc.Type
applySubstitution env = TypeOf.substTypes (lowerTypeSubstitution env)

reduce :: LowerEnv -> Fc.Type -> Fc.Type
reduce env = TypeOf.reduceType (lowerTypes env) . applySubstitution env

extendTypeBinder :: LowerEnv -> Fc.Binder -> LowerEnv
extendTypeBinder env binder = env {lowerTypes = TypeOf.extendBinder (lowerTypes env) binder}

-- | Substitute a type argument for the binder of an applied type lambda.
-- The binder also goes into the type environment with its kind. The types
-- of the term binders below the lambda keep the variable, and the
-- substitution applies only after a lookup. Thus, a coercion such as
-- @refl a@ or a coercion variable of type @Item a ~ b@ needs the kind of
-- @a@ before the substitution applies.
substituteTypeBinder :: LowerEnv -> Fc.Binder -> Fc.Type -> LowerEnv
substituteTypeBinder env binder argument =
  (extendTypeBinder env binder)
    { lowerTypeSubstitution = Map.insert (Fc.binderName binder) (applySubstitution env argument) (lowerTypeSubstitution env)
    }

extendTermBinder :: Fc.Binder -> LowerEnv -> LowerEnv
extendTermBinder binder env = env {lowerTypes = TypeOf.extendBinder (lowerTypes env) binder}

bindLocal :: LowerEnv -> Fc.Binder -> [GrinVar] -> LowerEnv
bindLocal env binder variables =
  (extendTermBinder binder env)
    { lowerLocals = Map.insert (Fc.binderName binder) variables (lowerLocals env)
    }

freshVars :: Text -> GrinRep -> LowerM [GrinVar]
freshVars hint representation = mapM (freshVar hint) (runtimeRepComponents representation)

freshVar :: Text -> GrinRep -> LowerM GrinVar
freshVar hint representation = do
  state <- get
  let unique = lowerNextUnique state
  modify' (\current -> current {lowerNextUnique = unique - 1})
  pure (GrinVar hint unique representation)

-- | Name one generated function after the top-level value that needs it. An
-- empty hint names the entry of the value itself. A name that is already in
-- use gets a number, so that no two functions share a name.
--
-- The function also takes the package and the module of the value, as a
-- global does (see 'stableGlobalName'). Thus the functions of two modules
-- have different names also when the two modules go into one program.
freshFunction :: Text -> LowerM FunctionName
freshFunction hint = do
  state <- get
  let current = lowerCurrentValue state
      baseName = "$" <> qualifiedHint (maybe "" Fc.nameText current) hint
      scopedName =
        case Fc.nameOrigin <$> current of
          Just (Fc.OriginTop (PackageId packageName) moduleName) -> grinScopedName packageName moduleName baseName
          _ -> baseName
      (candidate, names) = claimFunctionName scopedName (lowerUsedFunctions state)
  modify' (\current' -> current' {lowerUsedFunctions = names})
  pure candidate

-- | Put the value name in front of the hint. A hint that already starts with
-- the value name keeps its own text, so that no name repeats itself.
qualifiedHint :: Text -> Text -> Text
qualifiedHint value hint
  | T.null value = hint
  | T.null hint = value
  | hint == value || (value <> "_") `T.isPrefixOf` hint = hint
  | otherwise = value <> "_" <> hint

-- | Emit a function that comes from no local binding or lambda with a
-- place in the source.
emitFunction :: GrinFunction -> LowerM ()
emitFunction = emitFunctionAt Nothing

-- | Emit a function. The function takes the place in the source of its
-- local binding or lambda. Without that place, it takes the place of its
-- top-level value.
emitFunctionAt :: Maybe Fc.SourceLocation -> GrinFunction -> LowerM ()
emitFunctionAt location function =
  modify' $ \state ->
    let source =
          case location of
            Just known -> Just (FunctionAt known)
            Nothing -> FunctionOfValue <$> lowerCurrentValue state
     in state
          { lowerFunctionsRev = function : lowerFunctionsRev state,
            lowerFunctionValuesRev =
              [(grinFunctionName function, known) | Just known <- [source]] <> lowerFunctionValuesRev state
          }

-- | Give the environment the place in the source of a binder, if the
-- binder has one.
sourcedBy :: Fc.Binder -> LowerEnv -> LowerEnv
sourcedBy binder env =
  case Fc.sourceNoteLocation (Fc.binderSource binder) of
    Just location -> env {lowerSource = Just location}
    Nothing -> env

-- | Give the environment the place in the source of a lambda, if its first
-- value binder has one.
lambdaSourced :: Fc.Expr -> LowerEnv -> LowerEnv
lambdaSourced expression env =
  case stripValueWrappers expression of
    Fc.ExTyLam _ body -> lambdaSourced body env
    Fc.ExLam binder _ -> sourcedBy binder env
    _ -> env

liftEither :: Either String value -> LowerM value
liftEither = either throwLower pure

throwLower :: String -> LowerM value
throwLower = lift . Left
