{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | Conservative lowering from System FC to GRIN.
module Aihc.Grin.Lower
  ( lowerProgram,
    lowerCompactProgram,
    finishGrinProgram,
  )
where

import Aihc.Fc qualified as Fc
import Aihc.Fc.Simplify (safePrimitiveCall)
import Aihc.Fc.TypeOf qualified as TypeOf
import Aihc.Fc.Wired qualified as Wired
import Aihc.Grin.Anf (normalizeGrinProgram)
import Aihc.Grin.Dce (sweptGrinProgram)
import Aihc.Grin.Lint (GrinLintError (..), lintNodeArities)
import Aihc.Grin.Simplify (simplifyGrinProgram)
import Aihc.Grin.Syntax
import Aihc.Grin.Tidy (tidyGrinProgram)
import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Types (Unique (..))
import Control.Applicative ((<|>))
import Control.Monad (foldM, forM, forM_, mfilter, unless, when, zipWithM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, get, gets, mapStateT, modify', put, runStateT)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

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

data TopParts = TopParts
  { topConstructors :: ![GrinConstructorDecl],
    topGlobals :: ![GrinGlobal]
  }

instance Semigroup TopParts where
  left <> right =
    TopParts
      { topConstructors = topConstructors left <> topConstructors right,
        topGlobals = topGlobals left <> topGlobals right
      }

instance Monoid TopParts where
  mempty = TopParts [] []

lowerProgram :: PackageId -> Fc.Program -> Either String GrinProgram
lowerProgram = lowerProgramWith False

-- | Lower a program for a build without optimization. The program has fewer
-- functions than the one of 'lowerProgram', and an analysis learns less
-- from it. See 'partialApplier'.
lowerCompactProgram :: PackageId -> Fc.Program -> Either String GrinProgram
lowerCompactProgram = lowerProgramWith True

lowerProgramWith :: Bool -> PackageId -> Fc.Program -> Either String GrinProgram
lowerProgramWith compact primPackage program = do
  let types = TypeOf.typeEnvFromProgram primPackage program
      globals = globalNameTable types
      constructorArities = constructorArityTable types
      declaredValues = Set.fromList [Fc.valName declaration | Fc.DeclVal declaration <- Fc.programDecls program]
      typeEnv = LowerEnv types Map.empty Map.empty globals constructorArities Map.empty [] declaredConstructors (constructorIndexTable types) declaredValues Map.empty Set.empty types Nothing compact
      publicEntries =
        Map.fromList
          [ (Fc.valName declaration, entry)
          | Fc.DeclVal declaration <- Fc.programDecls program,
            Fc.valVis declaration == Fc.Pub,
            Just entry <- [publicEntry typeEnv (Fc.valName declaration) (Fc.valType declaration)]
          ]
      baseEnv = typeEnv {lowerPublicEntries = publicEntries}
      declaredConstructors = Set.fromList [Fc.conName con | Fc.DeclType declaration <- Fc.programDecls program, con <- Fc.typeCons declaration]
      initialState = LowerState (-1000000000) Nothing (functionNamesFrom Set.empty) [] Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Set.empty [] Map.empty [] Map.empty Map.empty
  (parts, finalState) <- flip runStateT initialState $ do
    -- The public entries take their names first: another unit spells the
    -- same names, so no other function of the module can have one.
    mapM_ (claimExactFunctionName . publicEntryName) (Map.elems publicEntries)
    localFunctions <- localFunctionTable baseEnv program
    let env = baseEnv {lowerLocalFunctions = localFunctions}
    valueGlobals <- valueGlobalNames env [declaration | Fc.DeclVal declaration <- Fc.programDecls program]
    modify' (\state -> state {lowerValueGlobalNames = valueGlobals})
    mconcat <$> mapM (lowerDecl env) (Fc.programDecls program)
  finishGrinProgram
    GrinProgram
      { grinConstructors = topConstructors parts <> reverse (lowerEnvironmentConstructorsRev finalState),
        grinPrimitives = Map.elems (lowerPrimitives finalState),
        grinForeignCalls = Map.elems (lowerForeignCalls finalState),
        grinGlobals =
          topGlobals parts
            -- A static closure exists only because a private
            -- function of this module is used as a value, so no
            -- other module can name it.
            <> [GrinGlobal name node GrinPrivate | (name, node) <- Map.toList (lowerValueGlobals finalState)]
            -- C code calls a foreign export through its global, so the
            -- global is a root of reachability.
            <> [GrinGlobal name node GrinPub | (name, node) <- Map.toList (lowerExportGlobals finalState)],
        grinFunctions = reverse (lowerFunctionsRev finalState),
        grinExternFunctions = Map.elems (lowerExternFunctions finalState),
        grinExportedFunctions = map publicEntryName (Map.elems publicEntries),
        grinSourceLocations = sourceLocations program (lowerFunctionValuesRev finalState),
        grinImportedConstructors =
          Map.fromList
            [ (constructorTag name, index)
            | (name, index) <- Map.toList (constructorIndexTable types),
              name `Set.notMember` declaredConstructors
            ]
      }

-- | The source locations of the functions and the constructors of a
-- program. See 'grinSourceLocations'.
sourceLocations :: Fc.Program -> [(FunctionName, FunctionSource)] -> Map Text GrinSourceLocation
sourceLocations program functionValues =
  Map.fromList
    ( [ (unFunctionName function, location)
      | (function, source) <- functionValues,
        Just location <- [locateSource source]
      ]
        <> [ (constructorTag (Fc.conName con), location)
           | Fc.DeclType declaration <- Fc.programDecls program,
             con <- Fc.typeCons declaration,
             Just location <- [locate (Fc.conName con)]
           ]
    )
  where
    locateSource source =
      case source of
        FunctionAt location -> Just (grinLocation location)
        FunctionOfValue value -> locate value
    locate name = grinLocation <$> Map.lookup name (Fc.programLocations program)
    grinLocation location =
      GrinSourceLocation
        { grinLocationFile = Fc.locationFile location,
          grinLocationStartLine = Fc.locationStartLine location,
          grinLocationStartColumn = Fc.locationStartColumn location,
          grinLocationEndLine = Fc.locationEndLine location,
          grinLocationEndColumn = Fc.locationEndColumn location
        }

-- | Simplify a program, drop what nothing reaches, and renumber its
-- variables. Lowering does this, and so does each pass that rewrites a
-- lowered program.
--
-- Normalizing first gives the simplifier flat bind spines, and normalizing
-- again folds the copy binds it leaves behind. Sweeping between the two
-- drops what simplification orphaned, so the rest of the pipeline never
-- sees it and 'tidyGrinProgram' renumbers only what survives.
--
-- The finished program must build each thunk and closure node with the
-- fields its function takes. The full lint is opt-in, but this check is
-- cheap and always on: a node with a field too few is otherwise found
-- only by a backend, as an entry stub whose arity does not match.
finishGrinProgram :: GrinProgram -> Either String GrinProgram
finishGrinProgram program = do
  swept <- sweptGrinProgram (simplifyGrinProgram (normalizeGrinProgram program))
  let finished = tidyGrinProgram (normalizeGrinProgram swept)
  case lintNodeArities finished of
    [] -> pure finished
    errors -> Left ("GRIN node arity check failed: " <> List.intercalate "; " (map renderNodeArityError errors))
  where
    renderNodeArityError err =
      case err of
        GrinLintFunctionArity functionName expected actual ->
          "a node of " <> T.unpack (unFunctionName functionName) <> " supplies " <> show actual <> " values, its function takes " <> show expected
        other -> show other

lowerDecl :: LowerEnv -> Fc.Decl -> LowerM TopParts
lowerDecl env declaration =
  case declaration of
    Fc.DeclType value -> lowerTypeDecl env value
    Fc.DeclVal value ->
      withLowerContext ("value " <> show (Fc.valName value)) $
        withCurrentValue (Fc.valName value) (lowerValueDecl env value)
    Fc.DeclSynonym {} -> pure mempty
    Fc.DeclAxiom {} -> pure mempty
    -- A rule guides the System FC passes and has no code of its own.
    Fc.DeclRule {} -> pure mempty

withLowerContext :: String -> LowerM a -> LowerM a
withLowerContext context =
  mapStateT (either (Left . ((context <> ": ") <>)) Right)

-- | Lower one top-level value. Every function that this value needs takes its
-- name from the value, so that a reader can find the source of the code.
withCurrentValue :: Fc.Name -> LowerM a -> LowerM a
withCurrentValue name action = do
  modify' (\state -> state {lowerCurrentValue = Just name})
  result <- action
  modify' (\state -> state {lowerCurrentValue = Nothing})
  pure result

-- | Lower one type declaration to the layout of each of its constructors.
--
-- A constructor gets no global of its own. One of a field or more is only
-- ever a node built where it is used, saturated or partial, exactly like the
-- partial application of a function next to it, so a global holding the same
-- node would never be referred to. A nullary one is a shared value, but its
-- layout already says so: 'programStaticObjects' and the interpreter both
-- give a constructor with no fields one object that every use of the name
-- refers to, so that @casMutVar#@ and pointer equality see one identity.
lowerTypeDecl :: LowerEnv -> Fc.TypeDecl -> LowerM TopParts
lowerTypeDecl env declaration = do
  converted <- zipWithM lowerConstructor [0 ..] (Fc.typeCons declaration)
  pure mempty {topConstructors = concat converted}
  where
    lowerConstructor index constructor = do
      let name = Fc.conName constructor
          (typeBinders, monotype) = splitForAlls (applySubstitution env (Fc.conType constructor))
          constructorEnv = foldl extendTypeBinder env typeBinders
      if isUnboxedConstructor env name
        then pure []
        else do
          fieldTypes <- liftEither (constructorArgumentTypes monotype)
          fieldLayouts <- mapM (liftEither . runtimeComponents constructorEnv) fieldTypes
          resultType <- liftEither (constructorResultType monotype)
          resultRep <- liftEither (runtimeRep constructorEnv resultType)
          case resultRep of
            TupleRep {} -> pure []
            _ -> pure [GrinConstructorDecl (constructorTag name) fieldLayouts index (lowerVis (Fc.conVis constructor))]

-- | The top-level values whose global is a static node in weak-head normal
-- form: a function, or a constructor application that 'lazyNode' does not
-- suspend. A strict field of a static node can name such a global. See
-- 'strictOperand'.
--
-- A constructor application with a strict field is such a value only when
-- the operand of the field is one. Thus the set grows until no more
-- declaration joins it. A declaration joins immediately, so one round is
-- sufficient for a chain of constants that has each constant after its
-- operands. Each check runs the classification of 'lazyNode' and then puts
-- the state back, so it emits no code.
valueGlobalNames :: LowerEnv -> [Fc.ValDecl] -> LowerM (Set Fc.Name)
valueGlobalNames env declarations = grow functions [declaration | declaration <- declarations, not (isFunction declaration)]
  where
    isFunction declaration = Map.member (Fc.valName declaration) (lowerLocalFunctions env)
    functions = Set.fromList [Fc.valName declaration | declaration <- declarations, isFunction declaration]
    grow known pending = do
      saved <- get
      let check (current, rest) declaration = do
            put saved {lowerValueGlobalNames = current}
            isValue <- lazyNodeIsValue env (Fc.valBody declaration)
            pure (if isValue then (Set.insert (Fc.valName declaration) current, rest) else (current, declaration : rest))
      (known', rest) <- foldM check (known, []) pending
      put saved
      if Set.size known' == Set.size known
        then pure known
        else grow known' (reverse rest)

-- | Whether 'lazyNode' gives a node in weak-head normal form for an
-- expression.
lazyNodeIsValue :: LowerEnv -> Fc.Expr -> LowerM Bool
lazyNodeIsValue env0 expression0 =
  case expression of
    Fc.ExLam {} -> pure True
    _ -> do
      shape <- lazyNodeShape env expression
      case shape of
        Just (tag, operands)
          | isValueNodeTag tag -> do
              classified <- mapM (classifyOperand env) operands
              pure (isJust (traverse (settledOperand =<<) classified))
        _ -> pure False
  where
    (env, expression) = stripLazyWrappers env0 expression0

lowerValueDecl :: LowerEnv -> Fc.ValDecl -> LowerM TopParts
lowerValueDecl env declaration = do
  representation <- liftEither (runtimeRep env (Fc.valType declaration))
  if representation /= liftedGrinRep
    then throwLower ("GRIN does not support an unlifted top-level value: " <> show (Fc.valName declaration))
    else do
      -- The node goes unused for a value that gets no global, but building
      -- it is what emits the code: 'makeClosure' names and emits the entry
      -- function of the value, and 'lazyNode' the body of its thunk.
      node <-
        case Map.lookup (Fc.valName declaration) (lowerLocalFunctions env) of
          Just function -> snd <$> makeClosureWith (localFunctionValueParameters function) env (Just (localFunctionEntry function)) (Fc.valBody declaration)
          Nothing -> snd <$> lazyNode env (Fc.nameText (Fc.valName declaration)) (Fc.valBody declaration)
      case Map.lookup (Fc.valName declaration) (lowerPublicEntries env) of
        Just entry
          | (localFunctionEntry <$> Map.lookup (Fc.valName declaration) (lowerLocalFunctions env)) /= Just (publicEntryName entry) ->
              publicWrapper env (Fc.valName declaration) entry
        _ -> pure ()
      if hasGlobal env (Fc.valName declaration)
        then do
          globalName <- lookupGlobalName env (Fc.valName declaration)
          pure mempty {topGlobals = [GrinGlobal globalName node (lowerVis (Fc.valVis declaration))]}
        else pure mempty

-- | The public entry of a value whose code does not have the shape of the
-- entry: a thunk, or a function of other arguments. It applies the value to
-- the arguments of the entry, as a call site in another unit did before it
-- knew the entry.
publicWrapper :: LowerEnv -> Fc.Name -> PublicEntry -> LowerM ()
publicWrapper env name entry =
  emitGlobalApplication env name (publicEntryName entry) (publicEntryLayouts entry) (publicEntryResultRep entry)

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

-- | The public entry of a value with this declared type, or 'Nothing' when
-- the type has no arrow or a parameter or the result has no fixed layout.
-- The program of the value and every program that imports it compute it in
-- the same way, from the type alone.
publicEntry :: LowerEnv -> Fc.Name -> Fc.Type -> Maybe PublicEntry
publicEntry env name sourceType =
  case Fc.nameOrigin name of
    Fc.OriginTop (PackageId packageName) moduleName
      | not (null argumentTypes) -> do
          layouts <- traverse (either (const Nothing) Just . runtimeComponents entryEnv) argumentTypes
          resultRep <- either (const Nothing) Just (typeResultRep entryEnv resultType)
          pure
            PublicEntry
              { publicEntryName = FunctionName (grinScopedName packageName moduleName ("$" <> Fc.nameText name <> "$" <> shapeText layouts resultRep)),
                publicEntryLayouts = layouts,
                publicEntryResultRep = resultRep
              }
    _ -> Nothing
  where
    -- A type binder of an enclosing type lambda must not rename a binder of
    -- the type. An equality in the scope of a call site must not refine a
    -- representation of the type: the declaring unit does not see it.
    (entryEnv, argumentTypes, resultType) =
      splitArrows env {lowerTypes = lowerTopTypes env, lowerTypeSubstitution = Map.empty} sourceType
    splitArrows current ty =
      case reduce current ty of
        Fc.TyForAll binder body -> splitArrows (extendTypeBinder current binder) body
        Fc.TyFun _ _ argument result ->
          let (resultEnv, arguments, final) = splitArrows current result
           in (resultEnv, argument : arguments, final)
        other -> (current, [], other)

-- | The shape of a public entry in its name: the layout of each parameter
-- group, and the result.
shapeText :: [[GrinRep]] -> GrinResultRep -> Text
shapeText layouts resultRep =
  T.intercalate "_" (map (T.concat . map repCode) layouts) <> "$" <> resultCode
  where
    resultCode =
      case resultRep of
        ResultRep representation -> repCode representation
        ResultForwarded -> "x"
    repCode representation =
      case representation of
        BoxedRep Lifted -> "p"
        BoxedRep Unlifted -> "u"
        IntRep -> "i"
        Int8Rep -> "i8"
        Int16Rep -> "i16"
        Int32Rep -> "i32"
        Int64Rep -> "i64"
        WordRep -> "w"
        Word8Rep -> "w8"
        Word16Rep -> "w16"
        Word32Rep -> "w32"
        Word64Rep -> "w64"
        AddrRep -> "a"
        FloatRep -> "f"
        DoubleRep -> "d"
        SumRep fields -> "s" <> T.concat (map repCode fields) <> "e"
        TupleRep fields -> "t" <> T.concat (map repCode fields) <> "e"
        VecRep count element -> "v" <> T.pack (show count) <> T.pack (show element)

-- | GRIN inherits the export visibility of the declaration a global comes
-- from, so that the roots of reachability are the same names another unit
-- can link against.
lowerVis :: Fc.Vis -> GrinVis
lowerVis vis =
  case vis of
    Fc.Pub -> GrinPub
    Fc.Private -> GrinPrivate

isFunctionExpression :: Fc.Expr -> Bool
isFunctionExpression = (> 0) . functionArity

-- | A coercion has no run-time content, so it hides no lambda: an @IO@
-- action that the arity analysis eta expanded is @(λs. ...) ▷ sym co@,
-- and that is a function of one argument, not a thunk.
functionArity :: Fc.Expr -> Int
functionArity expression =
  case expression of
    Fc.ExLam _ body -> 1 + functionArity body
    Fc.ExTyLam _ body -> functionArity body
    Fc.ExCast body _ -> functionArity body
    Fc.ExPack _ _ body -> functionArity body
    _ -> 0

-- | Lower a foreign call. A call that gives every argument of the import
-- lowers to the primitive or C call in place. A call that gives fewer
-- arguments stores a closure of a function that takes every argument. This
-- happens when the source type hides an argument, for example the state
-- token of an @IO@ result.
lowerForeignCallExpr :: LowerEnv -> Fc.ForeignCall -> [Fc.Type] -> [Fc.Expr] -> LowerM GrinExpr
lowerForeignCallExpr env call types arguments
  | Fc.CCall specification <- Fc.foreignCallConvention call,
    Fc.CCallExport <- Fc.ccallTarget specification =
      lowerForeignExport env call specification arguments
  | otherwise =
      lowerForeignCallApplication env (expressionResultRep env (Fc.ExForeignCall call types arguments)) call types arguments

-- | Use the result representation of the original application. Its casts
-- can expose an IO state argument that the foreign source type hides.
-- Do not infer a source type after those casts are removed.
lowerForeignCallApplication :: LowerEnv -> LowerM GrinResultRep -> Fc.ForeignCall -> [Fc.Type] -> [Fc.Expr] -> LowerM GrinExpr
lowerForeignCallApplication env applicationResultRep call types arguments = do
  -- The foreign type is closed. The type arguments go into it directly,
  -- not into the environment: a binder of the foreign type can have the
  -- name of a binder in a constructor header, and a substitution in the
  -- environment would rewrite that header too.
  let name = Fc.foreignCallName call
      (typeBinders, monotype) = splitForAlls (Fc.foreignCallType call)
  when (length types > length typeBinders) $
    throwLower ("GRIN foreign call has too many type arguments: " <> T.unpack (Fc.nameText name))
  let (instantiated, remaining) = splitAt (length types) typeBinders
      substitution = Map.fromList [(Fc.binderName binder, applySubstitution env argument) | (binder, argument) <- zip instantiated types]
      instantiatedType = TypeOf.substTypes substitution monotype
      foreignEnv = defaultRuntimeReps (foldl extendTypeBinder env remaining) remaining
      declaredEnv = defaultRuntimeReps (foldl extendTypeBinder env typeBinders) typeBinders
  axioms <- foreignAxiomDeclarations foreignEnv (Fc.foreignCallDependencies call)
  let constructors = foreignConstructorNames (Fc.foreignCallDependencies call)
  -- The declared type gives the arity. A type argument can be a function
  -- type, and the call does not take the arguments of that function.
  (declaredArguments, _) <- splitOperationalFunctionType declaredEnv axioms monotype
  (argumentTypes, resultType) <- splitOperationalArrows foreignEnv axioms (length declaredArguments) instantiatedType
  case compare (length arguments) (length argumentTypes) of
    -- The result of the call is a function of the remaining arguments, for
    -- example when @unsafeCoerce#@ gives a state transformer.
    GT -> do
      let (callArguments, extraArguments) = splitAt (length argumentTypes) arguments
      resultRep <- applicationResultRep
      evaluated <- freshVar "function_whnf" liftedGrinRep
      functionExpression <- lowerForeignCallExpr env call types callArguments
      rest <- lowerDynamicApplication env resultRep (GrinVarValue evaluated) extraArguments
      pure (GrinBind [evaluated] functionExpression rest)
    EQ
      | Fc.Prim <- Fc.foreignCallConvention call,
        Map.member (Fc.nameText name) specialPrimitiveArities -> do
          -- A call that never returns may forward its result.
          resultRep <- applicationResultRep
          lowerSpecialApplication env resultRep (Fc.nameText name) arguments
      | otherwise -> do
          resultRep <- liftEither (runtimeRep foreignEnv resultType)
          lowerArgumentGroups env arguments $ \valueGroups ->
            lowerForeignCallBody foreignEnv call axioms constructors argumentTypes valueGroups resultType resultRep
    LT -> do
      resultRep <- liftEither (runtimeRep foreignEnv resultType)
      functionName <- foreignFunction foreignEnv call axioms constructors argumentTypes resultType resultRep
      layouts <- mapM (liftEither . runtimeComponents foreignEnv) argumentTypes
      lowerArguments env arguments $ \values ->
        pure (GrinStore (GrinNode (GrinClosure functionName (drop (length arguments) layouts)) values))

-- | Lower arguments from left to right, one group of values for each
-- argument.
lowerArgumentGroups :: LowerEnv -> [Fc.Expr] -> ([[GrinValue]] -> LowerM GrinExpr) -> LowerM GrinExpr
lowerArgumentGroups env = go []
  where
    go groups [] continuation = continuation (reverse groups)
    go groups (argument : arguments) continuation =
      lowerArgument env argument (\values -> go (values : groups) arguments continuation)

-- | The body of a foreign call with the values of every argument.
lowerForeignCallBody :: LowerEnv -> Fc.ForeignCall -> [Fc.AxiomDecl] -> [Fc.Name] -> [Fc.Type] -> [[GrinValue]] -> Fc.Type -> GrinRep -> LowerM GrinExpr
lowerForeignCallBody env call axioms constructors argumentTypes valueGroups resultType resultRep = do
  let name = Fc.foreignCallName call
      arity = length argumentTypes
  case Fc.foreignCallConvention call of
    Fc.Prim -> do
      unless (Fc.nameText name `elem` compilerPrimitives) $
        declarePrimitive (GrinVar (Fc.nameText name) (-2000000000 + arity) resultRep, arity)
      lowerPrimitiveBody resultRep (Fc.nameText name) valueGroups
    Fc.CCall specification
      | Fc.CCallWrapper <- Fc.ccallTarget specification ->
          lowerForeignWrapper env call specification axioms constructors argumentTypes valueGroups resultType
    Fc.CCall specification -> do
      let foreignCall = lowerForeignCall name specification
      declareForeignCall foreignCall
      lowerForeignBody env axioms constructors foreignCall argumentTypes valueGroups resultType

-- | Reverse the checked foreign adapters for a callback.
lowerForeignWrapper :: LowerEnv -> Fc.ForeignCall -> Fc.CCallSpec -> [Fc.AxiomDecl] -> [Fc.Name] -> [Fc.Type] -> [[GrinValue]] -> Fc.Type -> LowerM GrinExpr
lowerForeignWrapper env call specification axioms constructors argumentTypes valueGroups resultType = do
  callbackType <- case argumentTypes of
    first : _ -> pure first
    _ -> throwLower "a wrapper needs a callback"
  let descriptor = lowerForeignCall (Fc.foreignCallName call) specification
      callbackSignature = grinForeignCallSignature descriptor
      rawReps = grinForeignOperandReps callbackSignature
      wrapper = descriptor {grinForeignCallSignature = GrinForeignSignature [GrinForeignClosure] GrinForeignAddr GrinForeignRealWorld}
  declareForeignCall wrapper
  adapter <- foreignCallbackAdapter env axioms constructors callbackType callbackSignature
  closure <- freshVar "callback_adapter" liftedGrinRep
  callback <- case concat valueGroups of
    [one] -> pure one
    _ -> throwLower "a wrapper needs one runtime callback value"
  outputTypes <- sourceValueTypes env resultType
  output <- case outputTypes of
    [(source, representation)] -> adaptForeignResult env axioms constructors source representation AddrRep (GrinForeignCallExpr wrapper [GrinVarValue closure])
    _ -> throwLower "a wrapper must produce a function pointer"
  pure (GrinBind [closure] (GrinStore (GrinNode (GrinClosure adapter [rawReps]) [callback])) output)

-- | The function that a C callback runs: it takes the captured Haskell
-- function and the raw C arguments, boxes the arguments, applies the
-- function, and gives the raw C result. A @wrapper@ import and a foreign
-- export both use it.
foreignCallbackAdapter :: LowerEnv -> [Fc.AxiomDecl] -> [Fc.Name] -> Fc.Type -> GrinForeignSignature -> LowerM FunctionName
foreignCallbackAdapter env axioms constructors callbackType callbackSignature = do
  (sourceArguments, sourceResult) <- splitOperationalFunctionType env axioms callbackType
  let rawReps = grinForeignOperandReps callbackSignature
      resultRep = foreignTypeRuntimeRep (grinForeignResultType callbackSignature)
  adapter <- freshFunction "foreign_callback"
  captured <- freshVar "callback" liftedGrinRep
  raw <- mapM (freshVar "callback_argument") rawReps
  resultTypes <- sourceValueTypes env sourceResult
  (resultSource, resultSourceRep) <- case resultTypes of
    [one] -> pure one
    _ -> throwLower "a callback must produce one source value"
  sourceGroups <- mapM (freshVarsForType env . ("callback_box",)) sourceArguments
  let sourceValues' = map (map GrinVarValue) sourceGroups
  result <- freshVar "callback_result" resultSourceRep
  finish <-
    if resultRep == TupleRep []
      then do
        forced <- freshVar "callback_unit" resultSourceRep
        pure (GrinBind [forced] (GrinEval EvalUpdate resultSourceRep (GrinVarValue result)) (GrinConstant []))
      else adaptForeignOperands env axioms constructors [((resultSource, GrinVarValue result), resultRep)] (pure . GrinConstant)
  body <- applyCallback (GrinVarValue captured) sourceValues' result resultSourceRep finish
  boxedBody <- boxArguments (zip sourceArguments sourceGroups) raw body
  emitFunction (GrinFunction adapter (captured : raw) (ResultRep resultRep) boxedBody)
  pure adapter
  where
    boxArguments [] [] body = pure body
    boxArguments ((_, []) : rest) raw body = boxArguments rest raw body
    boxArguments ((source, [boxed]) : rest) (raw : remaining) body = do
      inner <- boxArguments rest remaining body
      expression <- adaptForeignResult env axioms constructors source (grinVarRuntimeRep boxed) (grinVarRuntimeRep raw) (GrinConstant [GrinVarValue raw])
      pure (GrinBind [boxed] expression inner)
    boxArguments _ _ _ = throwLower "callback argument layouts do not match the C ABI"
    applyCallback function [] result representation finish = pure (GrinBind [result] (GrinEval EvalUpdate representation function) finish)
    applyCallback function groups result representation finish = do
      evaluated <- freshVar "callback_function" liftedGrinRep
      applied <- applyArgumentGroups (ResultRep representation) (GrinVarValue evaluated) groups
      pure (GrinBind [evaluated] (GrinEval EvalUpdate liftedGrinRep function) (GrinBind [result] applied finish))


-- | Lower a foreign export. The C function of the export applies a static
-- closure: the callback adapter with the exported value. The closure is a
-- public global, so no pass drops it, and the foreign call record with the
-- 'GrinForeignExport' target names it. The expression gives the exported
-- value.
lowerForeignExport :: LowerEnv -> Fc.ForeignCall -> Fc.CCallSpec -> [Fc.Expr] -> LowerM GrinExpr
lowerForeignExport env call specification arguments = do
  name <- case arguments of
    [argument] | Just variable <- exportedVariable argument -> pure variable
    _ -> throwLower ("a foreign export must give one top-level value: " <> T.unpack (Fc.ccallSymbol specification))
  exportedType <- case Fc.foreignCallType call of
    Fc.TyFun _ _ argumentType _ -> pure argumentType
    _ -> throwLower "a foreign export call must have a function type"
  axioms <- foreignAxiomDeclarations env (Fc.foreignCallDependencies call)
  let constructors = foreignConstructorNames (Fc.foreignCallDependencies call)
      descriptor = lowerForeignCall name specification
      signature = grinForeignCallSignature descriptor
      globalName = "$fexport$" <> Fc.ccallSymbol specification
  exported <- valueGlobalName env name
  adapter <- foreignCallbackAdapter env axioms constructors exportedType signature
  let node = GrinNode (GrinClosure adapter [grinForeignOperandReps signature]) [GrinGlobalValue exported]
  modify' (\state -> state {lowerExportGlobals = Map.insert globalName node (lowerExportGlobals state)})
  declareForeignCall descriptor {grinForeignCallName = globalName}
  pure (GrinEval EvalUpdate liftedGrinRep (GrinGlobalValue exported))
  where
    exportedVariable expression =
      case expression of
        Fc.ExVar variable -> Just variable
        Fc.ExTyApp inner _ -> exportedVariable inner
        Fc.ExCast inner _ -> exportedVariable inner
        Fc.ExPack _ _ inner -> exportedVariable inner
        _ -> Nothing

-- | The function of a foreign import that takes every argument of the
-- import. The module has one such function for each import that it applies
-- to too few arguments.
foreignFunction :: LowerEnv -> Fc.ForeignCall -> [Fc.AxiomDecl] -> [Fc.Name] -> [Fc.Type] -> Fc.Type -> GrinRep -> LowerM FunctionName
foreignFunction env call axioms constructors argumentTypes resultType resultRep = do
  let name = Fc.foreignCallName call
      key = stableGlobalName name
  known <- gets (Map.lookup key . lowerForeignFunctions)
  case known of
    Just functionName -> pure functionName
    Nothing -> do
      functionName <- freshFunction (Fc.nameText name <> "_foreign")
      modify' (\state -> state {lowerForeignFunctions = Map.insert key functionName (lowerForeignFunctions state)})
      argumentGroups <-
        mapM
          (\(index, argumentType) -> freshVarsForType env ("foreign_argument_" <> T.pack (show index), argumentType))
          (zip [0 :: Int ..] argumentTypes)
      body <- lowerForeignCallBody env call axioms constructors argumentTypes (map (map GrinVarValue) argumentGroups) resultType resultRep
      emitFunction
        GrinFunction
          { grinFunctionName = functionName,
            grinFunctionParameters = concat argumentGroups,
            grinFunctionResultRep = ResultRep resultRep,
            grinFunctionBody = body
          }
      pure functionName

declarePrimitive :: (GrinVar, Int) -> LowerM ()
declarePrimitive primitive@(var, _) =
  modify' (\state -> state {lowerPrimitives = Map.insert (grinVarName var) primitive (lowerPrimitives state)})

declareForeignCall :: GrinForeignCall -> LowerM ()
declareForeignCall foreignCall = do
  known <- gets (Map.lookup (grinForeignCallName foreignCall) . lowerForeignCalls)
  case known of
    Just existing
      | existing /= foreignCall ->
          throwLower ("GRIN module calls two different C functions under one name: " <> T.unpack (grinForeignCallName foreignCall))
    _ -> modify' (\state -> state {lowerForeignCalls = Map.insert (grinForeignCallName foreignCall) foreignCall (lowerForeignCalls state)})

foreignAxiomDeclarations :: LowerEnv -> [Fc.ForeignImportDependency] -> LowerM [Fc.AxiomDecl]
foreignAxiomDeclarations env dependencies =
  mapM lookupAxiom [name | Fc.ForeignAxiom name <- dependencies]
  where
    lookupAxiom name =
      case Map.lookup name (TypeOf.teAxioms (lowerTypes env)) of
        Just axiom -> pure axiom
        Nothing -> throwLower ("GRIN cannot find an explicit foreign axiom: " <> show name)

foreignConstructorNames :: [Fc.ForeignImportDependency] -> [Fc.Name]
foreignConstructorNames dependencies =
  [name | Fc.ForeignConstructor name <- dependencies]

compilerPrimitives :: [Text]
compilerPrimitives = ["aihcExit#", "unsafeCoerce#", "raise#", "raiseIO#", "catch#", "runRW#", "keepAlive#", "seq#"]

-- | A primitive call with the values of every argument. A compiler primitive
-- never comes here: its call is always saturated, so 'lowerSpecialApplication'
-- lowers it from its argument expressions.
lowerPrimitiveBody :: GrinRep -> Text -> [[GrinValue]] -> LowerM GrinExpr
lowerPrimitiveBody resultRep name valueGroups
  | name == "proxy#", null valueGroups = pure (GrinConstant [])
  | name `elem` compilerPrimitives = throwLower ("GRIN cannot lower a compiler primitive from values: " <> T.unpack name)
  | otherwise = pure (GrinPrimitiveCall resultRep name (concat valueGroups))

-- | Apply a state transformer to the real world token. The token has no
-- runtime value, so the transformer gets no argument.
lowerRunRW :: GrinResultRep -> GrinValue -> LowerM GrinExpr
lowerRunRW resultRep action = do
  evaluatedAction <- freshVar "run_rw_action" liftedGrinRep
  pure
    ( GrinBind
        [evaluatedAction]
        (GrinEval EvalUpdate liftedGrinRep action)
        (GrinApply resultRep (GrinVarValue evaluatedAction) [[]])
    )

-- | Lower a foreign call body. Each adapter declares the primitive it
-- emits, so the module carries a declaration for every one of them.
lowerForeignBody :: LowerEnv -> [Fc.AxiomDecl] -> [Fc.Name] -> GrinForeignCall -> [Fc.Type] -> [[GrinValue]] -> Fc.Type -> LowerM GrinExpr
lowerForeignBody env axioms constructors foreignCall argumentTypes valueGroups resultType = do
  operands <- concat <$> zipWithM (sourceValues env) argumentTypes valueGroups
  resultValues <- sourceValueTypes env resultType
  let signature = grinForeignCallSignature foreignCall
      expectedOperands = grinForeignOperandReps signature
      resultReps = grinForeignCallResultReps signature
  if length operands /= length expectedOperands
    then throwLower ("GRIN foreign source arguments do not match the C ABI: " <> T.unpack (grinForeignCallName foreignCall))
    else case (resultValues, resultReps) of
      ([(resultValueType, resultValueRep)], [foreignResultRep]) ->
        adaptForeignOperands env axioms constructors (zip operands expectedOperands) $ \values ->
          adaptForeignResult env axioms constructors resultValueType resultValueRep foreignResultRep (GrinForeignCallExpr foreignCall values)
      -- A C procedure gives no value; the Haskell result is the nullary
      -- constructor of its type, which is the unit type in practice.
      ([(resultValueType, resultValueRep)], [])
        | isLiftedRuntimeRep resultValueRep -> do
            tag <- findNullaryConstructor env axioms constructors resultValueType
            adaptForeignOperands env axioms constructors (zip operands expectedOperands) $ \values ->
              pure (GrinBind [] (GrinForeignCallExpr foreignCall values) (GrinStore (GrinNode (GrinConstructor tag 0) [])))
      _ -> throwLower ("GRIN foreign result does not match the C ABI: " <> T.unpack (grinForeignCallName foreignCall))

-- | The primitive that gives the payload address of a byte array.
byteArrayContentsPrimitive :: Text
byteArrayContentsPrimitive = "byteArrayContents#"

-- | The primitives that rewrite a value from one runtime representation to
-- the other, each with the representation it gives, for a foreign type that
-- GRIN and the C ABI hold at different widths.
--
-- Only @Char#@ is such a type: a code point lives in a word slot, which is
-- what the @Char#@ primops read and write, while C sees a code point as the
-- 32-bit @HsChar@. It is also the only entry of the type checker's
-- @primitiveForeignTypes@ whose C representation differs from its GRIN one,
-- so this pair of representations identifies it. The conversion goes through
-- @Int#@ because that is the representation a @Char#@ converts to.
widthAdapter :: GrinRep -> GrinRep -> Maybe [(Text, GrinRep)]
widthAdapter from to =
  lookup
    (from, to)
    [ ((WordRep, Word32Rep), [("ord#", IntRep), ("wordToWord32#", Word32Rep)]),
      ((Word32Rep, WordRep), [("word32ToWord#", WordRep), ("chr#", WordRep)])
    ]

-- | Whether a value of one representation can cross the C boundary as the
-- other.
adaptableReps :: GrinRep -> GrinRep -> Bool
adaptableReps left right = left == right || isJust (widthAdapter left right) || isJust (widthAdapter right left)

-- | Hand a value to the continuation at the target representation,
-- converting it first when the two differ in width, and declare the
-- primitive that converts it.
adaptForeignWidth :: GrinRep -> GrinRep -> GrinValue -> (GrinValue -> LowerM GrinExpr) -> LowerM GrinExpr
adaptForeignWidth valueRep targetRep value continuation
  | valueRep == targetRep = continuation value
  | otherwise = case widthAdapter valueRep targetRep of
      Nothing -> throwLower ("GRIN cannot convert the foreign representation " <> show valueRep <> " to " <> show targetRep)
      Just steps -> convert value steps
  where
    convert current [] = continuation current
    convert current ((primitive, stepRep) : rest) = do
      declarePrimitive (GrinVar primitive (-2000000000 + 1) stepRep, 1)
      converted <- freshVar "foreign_width" stepRep
      body <- convert (GrinVarValue converted) rest
      pure (GrinBind [converted] (GrinPrimitiveCall stepRep primitive [current]) body)

-- | A byte array value that a foreign call receives as an address.
isByteArrayOperand :: GrinValue -> GrinRep -> Bool
isByteArrayOperand value expectedRep =
  grinValueRuntimeRep value == BoxedRep Unlifted && expectedRep == AddrRep

sourceValues :: LowerEnv -> Fc.Type -> [GrinValue] -> LowerM [(Fc.Type, GrinValue)]
sourceValues env sourceType values = do
  types <- sourceValueTypes env sourceType
  if length types == length values
    then pure (zip (map fst types) values)
    else throwLower ("GRIN cannot match source values to type: " <> show sourceType)

sourceValueTypes :: LowerEnv -> Fc.Type -> LowerM [(Fc.Type, GrinRep)]
sourceValueTypes env sourceType = do
  representation <- liftEither (runtimeRep env sourceType)
  case representation of
    TupleRep fields -> do
      let (_, arguments) = collectTypeApplications (reduce env sourceType)
          fieldTypes = drop (length arguments - length fields) arguments
      if length fieldTypes /= length fields
        then throwLower ("GRIN cannot find unboxed tuple fields for type: " <> show sourceType)
        else fmap concat (zipWithM sourceFieldTypes fieldTypes fields)
    _ -> pure [(sourceType, component) | component <- runtimeRepComponents representation]
  where
    sourceFieldTypes fieldType fieldRep =
      case runtimeRepComponents fieldRep of
        [] -> pure []
        [component] -> pure [(fieldType, component)]
        _ -> throwLower ("GRIN does not support a nested tuple foreign value: " <> show fieldType)

adaptForeignOperands :: LowerEnv -> [Fc.AxiomDecl] -> [Fc.Name] -> [((Fc.Type, GrinValue), GrinRep)] -> ([GrinValue] -> LowerM GrinExpr) -> LowerM GrinExpr
adaptForeignOperands env axioms constructors operands continuation = go [] operands
  where
    go values [] = extract [] (reverse values)
    go values (((sourceType, value), expectedRep) : rest)
      | grinValueRuntimeRep value == expectedRep = go ((value, False) : values) rest
      -- Defer payload addresses until all other operands are ready.
      | isByteArrayOperand value expectedRep = go ((value, True) : values) rest
      -- An unboxed argument that C takes at another width, such as a Char#.
      | isJust (widthAdapter (grinValueRuntimeRep value) expectedRep) =
          adaptForeignWidth (grinValueRuntimeRep value) expectedRep value $ \converted ->
            go ((converted, False) : values) rest
      -- A Bool argument is the index of its constructor: False is 0 and
      -- True is 1.
      | isLiftedRuntimeRep (grinValueRuntimeRep value),
        Just (falseName, trueName) <- findBoolConstructors env axioms constructors sourceType = do
          falseAlt <- dataAlt env falseName
          trueAlt <- dataAlt env trueName
          evaluated <- freshVar "foreign_box" liftedGrinRep
          caseBinder <- freshVar "foreign_box_case" liftedGrinRep
          index <- freshVar "foreign_index" expectedRep
          body <- go ((GrinVarValue index, False) : values) rest
          let literal = GrinConstant . pure . GrinLitValue . GrinLitInt expectedRep
          pure
            ( GrinBind
                [evaluated]
                (GrinEval EvalUpdate liftedGrinRep value)
                ( GrinBind
                    [index]
                    ( GrinCase
                        (GrinVarValue evaluated)
                        caseBinder
                        [GrinAlt falseAlt [] (literal 0), GrinAlt trueAlt [] (literal 1)]
                    )
                    body
                )
            )
      | isLiftedRuntimeRep (grinValueRuntimeRep value) = do
          (constructor, fieldRep) <- findUnaryConstructor env axioms constructors sourceType expectedRep
          alternative <- dataAlt env constructor
          evaluated <- freshVar "foreign_box" liftedGrinRep
          caseBinder <- freshVar "foreign_box_case" liftedGrinRep
          field <- freshVar "foreign_field" fieldRep
          body <- adaptForeignWidth fieldRep expectedRep (GrinVarValue field) $ \converted ->
            go ((converted, False) : values) rest
          pure
            ( GrinBind
                [evaluated]
                (GrinEval EvalUpdate liftedGrinRep value)
                ( GrinCase
                    (GrinVarValue evaluated)
                    caseBinder
                    [GrinAlt alternative [field] body]
                )
            )
      | otherwise = throwLower ("GRIN cannot adapt a foreign argument representation: " <> show sourceType)
    extract addresses [] = continuation (reverse addresses)
    -- A byte array gives the address of its payload. Another unlifted heap
    -- object, such as a ThreadId#, is already the value that C takes.
    extract addresses ((value, payload) : rest)
      | payload = do
          declarePrimitive (GrinVar byteArrayContentsPrimitive (-2000000000 + 1) AddrRep, 1)
          contents <- freshVar "foreign_contents" AddrRep
          body <- extract (GrinVarValue contents : addresses) rest
          pure (GrinBind [contents] (GrinPrimitiveCall AddrRep byteArrayContentsPrimitive [value]) body)
      | otherwise = extract (value : addresses) rest

adaptForeignResult :: LowerEnv -> [Fc.AxiomDecl] -> [Fc.Name] -> Fc.Type -> GrinRep -> GrinRep -> GrinExpr -> LowerM GrinExpr
adaptForeignResult env axioms constructors sourceType sourceRep foreignRep foreignExpression
  | sourceRep == foreignRep = pure foreignExpression
  -- An unboxed result that C gives at another width, such as a Char#.
  | isJust (widthAdapter foreignRep sourceRep) = do
      result <- freshVar "foreign_result" foreignRep
      body <- adaptForeignWidth foreignRep sourceRep (GrinVarValue result) (pure . GrinConstant . (: []))
      pure (GrinBind [result] foreignExpression body)
  -- A Bool result is False for 0 and True for every other value, as GHC
  -- reads an HsBool.
  | isLiftedRuntimeRep sourceRep,
    Just (falseTag, trueTag) <- findBoolConstructors env axioms constructors sourceType = do
      result <- freshVar "foreign_result" foreignRep
      caseBinder <- freshVar "foreign_result_case" foreignRep
      let store name = GrinStore (GrinNode (GrinConstructor (constructorTag name) 0) [])
      pure
        ( GrinBind
            [result]
            foreignExpression
            ( GrinCase
                (GrinVarValue result)
                caseBinder
                [GrinAlt (GrinLitAlt (GrinLitInt foreignRep 0)) [] (store falseTag), GrinAlt GrinDefaultAlt [] (store trueTag)]
            )
        )
  | isLiftedRuntimeRep sourceRep = do
      (tag, fieldRep) <- findUnaryConstructor env axioms constructors sourceType foreignRep
      result <- freshVar "foreign_result" foreignRep
      body <- adaptForeignWidth foreignRep fieldRep (GrinVarValue result) $ \converted ->
        pure (GrinStore (GrinNode (GrinConstructor (constructorTag tag) 0) [converted]))
      pure (GrinBind [result] foreignExpression body)
  | otherwise = throwLower ("GRIN cannot adapt a foreign result representation: " <> show sourceType)

findUnaryConstructor :: LowerEnv -> [Fc.AxiomDecl] -> [Fc.Name] -> Fc.Type -> GrinRep -> LowerM (Fc.Name, GrinRep)
findUnaryConstructor env axioms constructors resultType expectedRep =
  case listToMaybe (mapMaybe matchConstructor (foreignConstructorEntries env constructors)) of
    Just result -> pure result
    Nothing -> throwLower ("GRIN cannot find a unary constructor adapter for type: " <> show resultType <> " among the constructors " <> show constructors)
  where
    matchConstructor (name, constructorType)
      | Fc.nameSort name /= Fc.SortDataConstructor = Nothing
      | otherwise = do
          fieldTypes <- instantiateConstructorFields env axioms constructorType resultType
          case fieldTypes of
            [fieldType] ->
              case runtimeRep env fieldType of
                Right fieldRep
                  | adaptableReps fieldRep expectedRep -> Just (name, fieldRep)
                _ -> Nothing
            _ -> Nothing

-- | The two nullary constructors of a @Bool@ value, in declaration order,
-- when the foreign dependencies name them for the type.
findBoolConstructors :: LowerEnv -> [Fc.AxiomDecl] -> [Fc.Name] -> Fc.Type -> Maybe (Fc.Name, Fc.Name)
findBoolConstructors env axioms constructors sourceType =
  case mapMaybe matchConstructor (foreignConstructorEntries env constructors) of
    [falseName, trueName] -> Just (falseName, trueName)
    _ -> Nothing
  where
    matchConstructor (name, constructorType)
      | Fc.nameSort name /= Fc.SortDataConstructor = Nothing
      | otherwise = do
          fieldTypes <- instantiateConstructorFields env axioms constructorType sourceType
          case fieldTypes of
            [] -> Just name
            _ -> Nothing

-- | The constructor of a type with no fields, such as the unit constructor.
findNullaryConstructor :: LowerEnv -> [Fc.AxiomDecl] -> [Fc.Name] -> Fc.Type -> LowerM Text
findNullaryConstructor env axioms constructors resultType =
  case listToMaybe (mapMaybe matchConstructor (foreignConstructorEntries env constructors)) of
    Just tag -> pure tag
    Nothing -> throwLower ("GRIN cannot find a nullary constructor adapter for type: " <> show resultType)
  where
    matchConstructor (name, constructorType)
      | Fc.nameSort name /= Fc.SortDataConstructor = Nothing
      | otherwise = do
          fieldTypes <- instantiateConstructorFields env axioms constructorType resultType
          case fieldTypes of
            [] -> Just (constructorTag name)
            _ -> Nothing

foreignConstructorEntries :: LowerEnv -> [Fc.Name] -> [(Fc.Name, Fc.Type)]
foreignConstructorEntries env constructors =
  [ (name, constructorType)
  | name <- constructors,
    Just constructorType <- [Map.lookup name (TypeOf.teHeaders (lowerTypes env))]
  ]

instantiateConstructorFields :: LowerEnv -> [Fc.AxiomDecl] -> Fc.Type -> Fc.Type -> Maybe [Fc.Type]
instantiateConstructorFields env axioms constructorType targetType = do
  let (binders, monotype) = splitForAlls constructorType
  (fieldTypes, constructorResult) <- either (const Nothing) Just (splitFunctionType monotype)
  -- The constructor binders are local to the constructor type. A type
  -- argument of the enclosing code can have the same name, so remove those
  -- names from the substitution before the match.
  let binderNames = map Fc.binderName binders
      matchEnv = env {lowerTypeSubstitution = foldr Map.delete (lowerTypeSubstitution env) binderNames}
  substitution <- matchTypeBinders matchEnv (Map.fromList [(name, Nothing) | name <- binderNames]) constructorResult (applySubstitution env (applyForeignAxioms env axioms targetType))
  resolved <- sequenceA substitution
  pure (map (TypeOf.substTypes resolved) fieldTypes)

matchTypeBinders :: LowerEnv -> Map Fc.Name (Maybe Fc.Type) -> Fc.Type -> Fc.Type -> Maybe (Map Fc.Name (Maybe Fc.Type))
matchTypeBinders env substitution patternType actualType =
  case (reduce env patternType, reduce env actualType) of
    (Fc.TyVar name, actual)
      | Just current <- Map.lookup name substitution ->
          case current of
            Nothing -> Just (Map.insert name (Just actual) substitution)
            Just previous
              | TypeOf.typesEqual (lowerTypes env) previous actual -> Just substitution
              | otherwise -> Nothing
    (Fc.TyVar name, Fc.TyVar actualName)
      | name == actualName -> Just substitution
    (Fc.TyCon name, Fc.TyCon actualName)
      | name == actualName -> Just substitution
    (Fc.TyApp function argument, Fc.TyApp actualFunction actualArgument) ->
      matchTypeBinders env substitution function actualFunction
        >>= \next -> matchTypeBinders env next argument actualArgument
    (Fc.TyFun r1 r2 argument result, Fc.TyFun actualR1 actualR2 actualArgument actualResult) ->
      matchTypeBinders env substitution r1 actualR1
        >>= \s1 ->
          matchTypeBinders env s1 r2 actualR2
            >>= \s2 ->
              matchTypeBinders env s2 argument actualArgument
                >>= \s3 -> matchTypeBinders env s3 result actualResult
    (Fc.TyEq left right, Fc.TyEq actualLeft actualRight) ->
      matchTypeBinders env substitution left actualLeft
        >>= \next -> matchTypeBinders env next right actualRight
    _ -> Nothing

collectTypeApplications :: Fc.Type -> (Fc.Type, [Fc.Type])
collectTypeApplications = go []
  where
    go arguments (Fc.TyApp function argument) = go (argument : arguments) function
    go arguments function = (function, arguments)

lowerExpr :: LowerEnv -> Fc.Expr -> LowerM GrinExpr
lowerExpr env expression =
  case expression of
    Fc.ExVar name -> lowerVariable env name
    Fc.ExLit literal _ -> GrinConstant . pure . GrinLitValue <$> lowerLiteral env literal
    Fc.ExApp function argument -> lowerApplication env function argument
    Fc.ExTyApp (Fc.ExTyLam binder body) argument -> lowerExpr (substituteTypeBinder env binder argument) body
    Fc.ExTyApp function _ -> lowerExpr env function
    Fc.ExLam {} -> do
      (environments, node) <- makeClosure env Nothing expression
      storeEnvironments environments <$> nodeValue env node
    Fc.ExTyLam binder body -> lowerExpr (extendTypeBinder env binder) body
    Fc.ExLet binding body -> lowerLet env binding body
    Fc.ExRec bindings body -> lowerRec env bindings body
    Fc.ExCase scrutinee binder (NE.toList -> alternatives) -> lowerCase env scrutinee binder alternatives
    Fc.ExAbsurd scrutinee _ ->
      bindExpression env "absurd_value" scrutinee $ \values -> do
        let value = case values of
              first : _ -> first
              [] -> GrinLitValue (GrinLitInt IntRep 0)
        binder <- freshVar "_absurd" (grinValueRuntimeRep value)
        pure (GrinCase value binder [])
    Fc.ExCoercion _ -> pure (GrinConstant [])
    Fc.ExCast inner _ -> lowerExpr env inner
    -- A package is its payload at run time.
    Fc.ExPack _ _ payload -> lowerExpr env payload
    -- An unpack is a lazy let of the value binder at run time.
    Fc.ExUnpack typeBinder binder package body ->
      lowerLet (extendTypeBinder env typeBinder) (Fc.Bind binder package) body
    Fc.ExForeignCall call types arguments -> lowerForeignCallExpr env call types arguments

lowerVariable :: LowerEnv -> Fc.Name -> LowerM GrinExpr
lowerVariable env name = do
  ty <- lookupNameType env name
  representation <- liftEither (runtimeRep env ty)
  let components = runtimeRepComponents representation
  case Map.lookup name (lowerLocals env) of
    Just variables ->
      if isLiftedRuntimeRep representation
        then case variables of
          -- A variable that points to a value needs no evaluation.
          [variable]
            | Set.member variable (lowerValueVars env) -> pure (GrinConstant [GrinVarValue variable])
            | otherwise -> pure (GrinEval EvalUpdate representation (GrinVarValue variable))
          _ -> throwLower ("GRIN expected one lifted local value: " <> show name)
        else pure (GrinConstant (map GrinVarValue variables))
    Nothing
      | null components -> pure (GrinConstant [])
      | Just arity <- partialConstructorArity env name,
        isLiftedRuntimeRep representation ->
          lowerConstructorApplication env name arity []
      -- The global of a nullary constructor holds a node that is already a
      -- value, so its pointer is the result and needs no evaluation.
      | isNullaryConstructor env name,
        isLiftedRuntimeRep representation ->
          GrinConstant . pure . GrinGlobalValue <$> lookupGlobalName env name
      -- The static closure of a private function is a value already.
      | isJust (privateFunctionNode env name) ->
          GrinConstant . pure . GrinGlobalValue <$> valueGlobalName env name
      | otherwise -> do
          globalName <- lookupGlobalName env name
          pure (GrinEval EvalUpdate representation (GrinGlobalValue globalName))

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

-- | Whether a top-level name of this module gets a global from its
-- declaration.
--
-- Two kinds of name do not. A private function gets one only where a use
-- needs a value, through 'valueGlobalName'; a constructor of one field or
-- more is only ever a node built where it is used. Every declaration form
-- and every use site asks this rather than deciding for itself.
hasGlobal :: LowerEnv -> Fc.Name -> Bool
hasGlobal env name =
  isNothing (partialConstructorArity env name) && isNothing (privateFunctionNode env name)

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

-- | The global that stands for a node in weak-head normal form, when the
-- node has no local value. Examples are the box of a literal and a lambda
-- without captures.
--
-- The code then names a static object, and it allocates nothing. Equal nodes
-- of a module have one object. The global of an evaluated node keeps no more
-- memory alive than its fields do, so this cannot make a space leak. Thus a
-- thunk gets no global. A constructor without fields already has one object.
--
-- A build with optimization lifts these constants in System FC. See
-- "Aihc.Fc.ConstantLift". Here it costs no pass: the module has less code, so
-- a build without optimization becomes faster.
constantNode :: LowerEnv -> GrinNode -> LowerM (Maybe GrinValue)
constantNode env node
  | lowerCompact env,
    isConstantTag (grinNodeTag node),
    all isConstant (grinNodeFields node) = do
      known <- gets (Map.lookup node . lowerConstantNodes)
      Just . GrinGlobalValue <$> maybe addConstant pure known
  | otherwise = pure Nothing
  where
    addConstant = do
      name <- unFunctionName <$> freshFunction "constant"
      modify' $ \state ->
        state
          { lowerConstantNodes = Map.insert node name (lowerConstantNodes state),
            lowerValueGlobals = Map.insert name node (lowerValueGlobals state)
          }
      pure name
    isConstantTag nodeTag =
      case nodeTag of
        GrinThunk {} -> False
        GrinConstructor {} -> not (null (grinNodeFields node))
        GrinClosure {} -> True
    isConstant value =
      case value of
        GrinVarValue {} -> False
        GrinGlobalValue {} -> True
        GrinLitValue {} -> True

-- | The expression that gives a node: its global, or a new object. See
-- 'constantNode'.
nodeValue :: LowerEnv -> GrinNode -> LowerM GrinExpr
nodeValue env node = maybe (GrinStore node) (GrinConstant . pure) <$> constantNode env node

lowerApplication :: LowerEnv -> Fc.Expr -> Fc.Expr -> LowerM GrinExpr
lowerApplication env function argument = do
  let application = Fc.ExApp function argument
  resultRep <- expressionResultRep env application
  case (resultRep, collectApplications application) of
    (_, (Fc.ExVar name, arguments))
      | Just arity <- Map.lookup (Fc.nameText name) specialPrimitiveArities,
        length arguments == arity ->
          lowerSpecialApplication env resultRep (Fc.nameText name) arguments
    (ResultRep (SumRep representations), (Fc.ExVar name, [payload]))
      | Fc.UnboxedSumConstructor alternative arity <- constructorRepresentation env name,
        arity == length representations ->
          lowerSumApplication env representations (alternative - 1) payload
    (ResultRep TupleRep {}, (Fc.ExVar name, arguments))
      | isUnboxedConstructor env name -> lowerTupleArguments env arguments
    (_, (Fc.ExVar name, arguments))
      | resultRep == liftedResultRep,
        not (isUnboxedConstructor env name),
        Just arity <- Map.lookup name (lowerConstructorArities env),
        length arguments <= arity ->
          lowerConstructorApplication env name (arity - length arguments) arguments
    (_, (Fc.ExVar name, arguments))
      | Just localFunction <- Map.lookup name (lowerLocalFunctions env) ->
          lowerLocalFunctionApplication env resultRep name localFunction arguments
    (_, (Fc.ExVar name, arguments))
      | Just entry <- importedEntry env name,
        let arity = length (publicEntryLayouts entry),
        length arguments >= arity,
        publicEntryResultRep entry == ResultForwarded
          || publicEntryResultRep entry == (if length arguments == arity then resultRep else liftedResultRep) ->
          lowerImportedApplication env resultRep name entry arguments
    -- An imported function with too few arguments. See 'partialApplier'.
    (_, (Fc.ExVar name, arguments@(_ : _)))
      | Just entry <- importedEntry env name,
        length arguments < length (publicEntryLayouts entry) -> do
          (applier, appliedFunction) <- partialApplier env name entry (length arguments)
          lowerArgumentGroups env arguments $ \groups -> do
            when (map (map grinValueRuntimeRep) groups /= take (length arguments) (publicEntryLayouts entry)) $
              throwLower ("GRIN arguments do not match the public entry of " <> show name)
            functionValue <- mapM (fmap GrinGlobalValue . lookupGlobalName env) appliedFunction
            pure (GrinCall liftedResultRep applier (maybe id (:) functionValue (concat groups)))
    -- A foreign call whose result is a function of more arguments, such as
    -- an @IO@ action applied to the state token, takes them in one call.
    (_, (Fc.ExForeignCall call types callArguments, arguments)) ->
      lowerForeignCallApplication env (pure resultRep) call types (callArguments <> arguments)
    (_, (callee, arguments)) -> do
      -- The function is needed in weak head normal form right away, so it is
      -- computed directly rather than suspended and then evaluated. A
      -- compiler primitive takes its own arguments. Every other callee is
      -- unknown and gets all the arguments in one application.
      let taken = case callee of
            Fc.ExVar name
              | Just arity <- Map.lookup (Fc.nameText name) specialPrimitiveArities,
                arity < length arguments ->
                  arity
            _ -> 0
      --
      -- The function is evaluated before the arguments are allocated. Then
      -- the argument thunks are not live across the evaluation, and its
      -- continuation frame does not hold them.
      evaluated <- freshVar "function_whnf" liftedGrinRep
      functionExpression <- lowerExpr env (dropValueArguments (length arguments - taken) application)
      applied <- lowerDynamicApplication env resultRep (GrinVarValue evaluated) (drop taken arguments)
      pure (GrinBind [evaluated] functionExpression applied)

-- | The application without its last value arguments. The type
-- applications and the casts after the first of these arguments go with
-- them, as 'collectApplications' looks through both.
dropValueArguments :: Int -> Fc.Expr -> Fc.Expr
dropValueArguments count expression
  | count <= 0 = expression
  | otherwise =
      case expression of
        Fc.ExApp function _ -> dropValueArguments (count - 1) function
        Fc.ExTyApp function _ -> dropValueArguments count function
        Fc.ExCast function _ -> dropValueArguments count function
        Fc.ExPack _ _ function -> dropValueArguments count function
        _ -> expression

collectApplications :: Fc.Expr -> (Fc.Expr, [Fc.Expr])
collectApplications expression = go expression []
  where
    go (Fc.ExApp function argument) arguments = go function (argument : arguments)
    go (Fc.ExTyApp function _) arguments = go function arguments
    go (Fc.ExCast function _) arguments = go function arguments
    go (Fc.ExPack _ _ function) arguments = go function arguments
    go function arguments = (function, arguments)

-- | Constructor semantics come from System FC declarations and imports.
constructorRepresentation :: LowerEnv -> Fc.Name -> Fc.ConRepresentation
constructorRepresentation env name =
  Map.findWithDefault Fc.HeapConstructor name (TypeOf.teConRepresentations (lowerTypes env))

isUnboxedConstructor :: LowerEnv -> Fc.Name -> Bool
isUnboxedConstructor env name = case constructorRepresentation env name of
  Fc.HeapConstructor -> False
  Fc.UnboxedTupleConstructor -> True
  Fc.UnboxedSumConstructor {} -> True

lowerSumApplication :: LowerEnv -> [GrinRep] -> Int -> Fc.Expr -> LowerM GrinExpr
lowerSumApplication env representations alternative payload = do
  let layout = sumLayout representations
  positions <- sumAlternative layout alternative
  lowerArgument env payload $ \values ->
    convertSumValues (map (sumSlots layout !!) positions) values $ \converted -> do
      let fields = Map.fromList (zip positions converted)
          slots = [Map.findWithDefault (sumFiller representation) index fields | (index, representation) <- zip [0 ..] (sumSlots layout)]
          tag = GrinLitValue (GrinLitInt IntRep (toInteger alternative + 1))
      pure (GrinConstant (tag : slots))

sumAlternative :: SumLayout -> Int -> LowerM [Int]
sumAlternative layout alternative =
  case drop alternative (sumAlternativeSlots layout) of
    positions : _ | alternative >= 0 -> pure positions
    _ -> throwLower "invalid unboxed sum alternative"

-- | Unused scalar slots contain zero. The collector accepts null pointer roots.
-- No sum alternative can read a filler slot.
sumFiller :: GrinRep -> GrinValue
sumFiller representation = GrinLitValue (GrinLitInt representation 0)

convertSumValues :: [GrinRep] -> [GrinValue] -> ([GrinValue] -> LowerM GrinExpr) -> LowerM GrinExpr
convertSumValues representations values continuation =
  case (representations, values) of
    ([], []) -> continuation []
    (representation : rest, value : remaining) ->
      convertSumValue representation value $ \converted ->
        convertSumValues rest remaining (continuation . (converted :))
    _ -> throwLower "unboxed sum payload has an invalid slot count"

convertSumValue :: GrinRep -> GrinValue -> (GrinValue -> LowerM GrinExpr) -> LowerM GrinExpr
convertSumValue target value continuation
  | source == target = continuation value
  | otherwise =
      case (toMachine source, fromMachine target) of
        (Just before, Just after) -> convert value (before <> after)
        _ -> throwLower ("incompatible unboxed sum slot: " <> show (source, target))
  where
    source = grinValueRuntimeRep value
    convert current [] = continuation current
    convert current ((primitive, representation) : rest) = do
      declarePrimitive (GrinVar primitive (-1999999999) representation, 1)
      binder <- freshVar "sum_slot" representation
      body <- convert (GrinVarValue binder) rest
      pure (GrinBind [binder] (GrinPrimitiveCall representation primitive [current]) body)
    signed = [(Int8Rep, "int8ToInt#", "intToInt8#"), (Int16Rep, "int16ToInt#", "intToInt16#"), (Int32Rep, "int32ToInt#", "intToInt32#"), (Int64Rep, "int64ToInt#", "intToInt64#")]
    unsigned = [(Word8Rep, "word8ToWord#", "wordToWord8#"), (Word16Rep, "word16ToWord#", "wordToWord16#"), (Word32Rep, "word32ToWord#", "wordToWord32#"), (Word64Rep, "word64ToWord#", "wordToWord64#")]
    toMachine IntRep = Just []
    toMachine WordRep = Just [("word2Int#", IntRep)]
    toMachine representation =
      case [name | (rep, name, _) <- signed, rep == representation] of
        name : _ -> Just [(name, IntRep)]
        [] -> case [name | (rep, name, _) <- unsigned, rep == representation] of
          name : _ -> Just [(name, WordRep), ("word2Int#", IntRep)]
          [] -> Nothing
    fromMachine IntRep = Just []
    fromMachine WordRep = Just [("int2Word#", WordRep)]
    fromMachine representation =
      case [name | (rep, _, name) <- signed, rep == representation] of
        name : _ -> Just [(name, representation)]
        [] -> case [name | (rep, _, name) <- unsigned, rep == representation] of
          name : _ -> Just [("int2Word#", WordRep), (name, representation)]
          [] -> Nothing

lowerTupleArguments :: LowerEnv -> [Fc.Expr] -> LowerM GrinExpr
lowerTupleArguments env = go []
  where
    go values [] = pure (GrinConstant values)
    go values (argument : arguments) =
      lowerArgument env argument (\newValues -> go (values <> newValues) arguments)

lowerConstructorApplication :: LowerEnv -> Fc.Name -> Int -> [Fc.Expr] -> LowerM GrinExpr
lowerConstructorApplication env name remaining arguments =
  lowerCallArguments env "strict_field" (strictOperands env name arguments) $ \groups -> do
    tag <- constructorNodeTag env name (length arguments + remaining) (length arguments)
    nodeValue env (GrinNode tag (concat groups))

-- | Lower the arguments of a constructor or of a local function. Each
-- argument has a flag. With the flag, the argument must point to a value
-- in weak-head normal form: it goes to a strict field, or to a parameter of
-- 'valueParameters'. Such an argument is evaluated here, unless it is known
-- to point to a value. See 'strictOperand'.
lowerCallArguments :: LowerEnv -> Text -> [(Bool, Fc.Expr)] -> ([[GrinValue]] -> LowerM GrinExpr) -> LowerM GrinExpr
lowerCallArguments env hint = go []
  where
    go groups [] continuation = continuation (reverse groups)
    go groups ((isValue, argument) : arguments) continuation = do
      let continue values = go (values : groups) arguments continuation
      operand <- if isValue then strictOperand env argument else pure Nothing
      case operand of
        Just (SettledOperand values) -> continue values
        Just (EagerOperand expression) -> bindExpression env hint expression continue
        _ -> lowerArgument env argument continue

-- | The arguments of a constructor application, each with whether its
-- field is strict.
strictOperands :: LowerEnv -> Fc.Name -> [Fc.Expr] -> [(Bool, Fc.Expr)]
strictOperands env name arguments =
  [(position `IntSet.member` strict, argument) | (position, argument) <- zip [0 :: Int ..] arguments]
  where
    strict = MonoidMap.get name (TypeOf.teConStrictFields (lowerTypes env))

-- | The operand of a lifted strict field of a constructor, or 'Nothing' for
-- an operand that is not lifted.
--
-- A lifted strict field of a node always holds a pointer to a value in
-- weak-head normal form: not a thunk, and not an indirection. Thus the code
-- that reads the field does not evaluate it. See 'lowerAlt'. System FC
-- gives a value to each strict field, but the pointer of that value can
-- be the pointer of an updated thunk, and a top-level value can be a
-- thunk here. Thus the node is built from an operand that points to a
-- value: a variable of 'lowerValueVars', a nullary constructor, the static
-- closure of a private function, or a global whose node is a value. Any
-- other operand is evaluated where the node is built. That evaluation only
-- reads the object when System FC gave a value.
strictOperand :: LowerEnv -> Fc.Expr -> LowerM (Maybe LazyOperand)
strictOperand env expression = do
  representation <- expressionRuntimeRep env expression
  if not (isLiftedRuntimeRep representation)
    then pure Nothing
    else case stripValueWrappers expression of
      Fc.ExVar name
        | Just [variable] <- Map.lookup name (lowerLocals env),
          Set.member variable (lowerValueVars env) ->
            pure (Just (SettledOperand [GrinVarValue variable]))
        | Map.notMember name (lowerLocals env),
          hasValueGlobal env name -> do
            valueGlobals <- gets lowerValueGlobalNames
            if isNullaryConstructor env name || isJust (privateFunctionNode env name) || Set.member name valueGlobals
              then Just . SettledOperand . pure . GrinGlobalValue <$> valueGlobalName env name
              else pure (Just (EagerOperand expression))
      _ -> pure (Just (EagerOperand expression))

-- | The tag of the node of a constructor application that has a number of
-- its arguments.
--
-- A partial application that does not have the argument of a lifted strict
-- field cannot be a constructor node: the application that gives the
-- argument later does not evaluate it. Such an application is the closure
-- of a function that evaluates those arguments and builds the node.
constructorNodeTag :: LowerEnv -> Fc.Name -> Int -> Int -> LowerM GrinNodeTag
constructorNodeTag env name arity supplied
  | supplied >= arity || isNothing (IntSet.lookupGE supplied strict) = pure (GrinConstructor tag (arity - supplied))
  | otherwise = do
      constructorType <- lookupNameType env name
      let (typeBinders, monotype) = splitForAlls constructorType
          constructorEnv = foldl extendTypeBinder env typeBinders
      fieldTypes <- liftEither (constructorArgumentTypes monotype)
      layouts <- mapM (liftEither . runtimeComponents constructorEnv) fieldTypes
      let isStrictLifted position layout =
            position >= supplied && position `IntSet.member` strict && not (null layout) && all isLiftedRuntimeRep layout
      if length layouts /= arity || not (or (zipWith isStrictLifted [0 ..] layouts))
        then pure (GrinConstructor tag (arity - supplied))
        else do
          entry <- freshFunction (Fc.nameText name <> "_strict")
          fields <- mapM (mapM (freshVar "field")) layouts
          values <- forM (zip [0 ..] fields) $ \(position, variables) ->
            if isStrictLifted position (map grinVarRuntimeRep variables)
              then mapM (freshVar "strict_field" . grinVarRuntimeRep) variables
              else pure variables
          let store = GrinStore (GrinNode (GrinConstructor tag 0) (map GrinVarValue (concat values)))
              evaluations =
                [ GrinBind [value] (GrinEval EvalUpdate (grinVarRuntimeRep variable) (GrinVarValue variable))
                | (value, variable) <- zip (concat values) (concat fields),
                  value /= variable
                ]
          emitFunction (GrinFunction entry (concat fields) liftedResultRep (foldr ($) store evaluations))
          pure (GrinClosure entry (drop supplied layouts))
  where
    tag = constructorTag name
    strict = MonoidMap.get name (TypeOf.teConStrictFields (lowerTypes env))

-- | Whether a node with this tag is a value in weak-head normal form.
isValueNodeTag :: GrinNodeTag -> Bool
isValueNodeTag nodeTag =
  case nodeTag of
    GrinThunk {} -> False
    GrinConstructor {} -> True
    GrinClosure {} -> True

lowerLocalFunctionApplication :: LowerEnv -> GrinResultRep -> Fc.Name -> LocalFunction -> [Fc.Expr] -> LowerM GrinExpr
lowerLocalFunctionApplication env resultRep name function arguments
  | length arguments < arity,
    or valueFlags =
      throwLower ("GRIN cannot apply a local function with value parameters to too few arguments: " <> show name)
  | length arguments < arity =
      lowerArguments env arguments $ \argumentValues ->
        nodeValue env (GrinNode (GrinClosure entry (drop (length arguments) (localFunctionLayouts function))) (captures <> argumentValues))
  | directCall =
      lowerCallArguments env "argument" (zip valueFlags saturatedArguments) $ \(concat -> argumentValues) ->
        case remainingArguments of
          [] -> pure (GrinCall resultRep entry (captures <> argumentValues))
          _ -> do
            applied <- freshVar "function_application" liftedGrinRep
            rest <- lowerDynamicApplication env resultRep (GrinVarValue applied) remainingArguments
            pure (GrinBind [applied] (GrinCall liftedResultRep entry (captures <> argumentValues)) rest)
  | Fc.OriginLocal {} <- Fc.nameOrigin name = do
      when (null arguments) $ throwLower "GRIN local function application needs an argument"
      closure <- freshVar "local_function" liftedGrinRep
      body <- lowerCallArguments env "argument" (zip (valueFlags <> repeat False) arguments) (applyArgumentGroups resultRep (GrinVarValue closure))
      pure (GrinBind [closure] (GrinStore (GrinNode (GrinClosure entry (localFunctionLayouts function)) captures)) body)
  -- A private top-level function with value parameters is entered with
  -- each such argument evaluated, as a direct call does.
  | or valueFlags = do
      globalName <- valueGlobalName env name
      lowerCallArguments env "argument" (zip (valueFlags <> repeat False) arguments) (applyArgumentGroups resultRep (GrinGlobalValue globalName))
  | otherwise = do
      globalName <- valueGlobalName env name
      lowerDynamicApplication env resultRep (GrinGlobalValue globalName) arguments
  where
    captures = concatMap (map GrinVarValue . (lowerLocals env Map.!)) (localFunctionCaptures function)
    entry = localFunctionEntry function
    arity = localFunctionArity function
    valueFlags = localFunctionValueParameters function
    (saturatedArguments, remainingArguments) = splitAt arity arguments
    -- A function that forwards its result serves every call site: the
    -- value goes to the continuation this call site provides. A function
    -- with a layout is called directly only for that layout.
    directCall =
      localFunctionResultRep function == ResultForwarded
        || localFunctionResultRep function == directResultRep
    directResultRep
      | null remainingArguments = resultRep
      | otherwise = liftedResultRep

-- | The public entry of a value of another program. See 'PublicEntry'.
importedEntry :: LowerEnv -> Fc.Name -> Maybe PublicEntry
importedEntry env name
  | Fc.nameSort name /= Fc.SortValue = Nothing
  | Set.member name (lowerDeclaredValues env) = Nothing
  | Map.member name (lowerConstructorArities env) = Nothing
  | Map.member (Fc.nameText name) specialPrimitiveArities = Nothing
  | otherwise = TypeOf.lookupHeaderType (lowerTypes env) name >>= publicEntry env name

-- | A call of the public entry of an imported value. It takes the arguments
-- of the entry. The result, if it is a function, takes the rest.
lowerImportedApplication :: LowerEnv -> GrinResultRep -> Fc.Name -> PublicEntry -> [Fc.Expr] -> LowerM GrinExpr
lowerImportedApplication env resultRep name entry arguments = do
  declareImportedEntry env name entry
  let (now, later) = splitAt (length (publicEntryLayouts entry)) arguments
  lowerArgumentGroups env now $ \groups -> do
    when (map (map grinValueRuntimeRep) groups /= publicEntryLayouts entry) $
      throwLower ("GRIN arguments do not match the public entry of " <> show name)
    case later of
      [] -> pure (GrinCall resultRep (publicEntryName entry) (concat groups))
      _ -> do
        applied <- freshVar "function_application" liftedGrinRep
        rest <- lowerDynamicApplication env resultRep (GrinVarValue applied) later
        pure (GrinBind [applied] (GrinCall liftedResultRep (publicEntryName entry) (concat groups)) rest)

-- | Declare the public entry of an imported value as an extern function.
declareImportedEntry :: LowerEnv -> Fc.Name -> PublicEntry -> LowerM ()
declareImportedEntry env name entry = do
  globalName <- lookupGlobalName env name
  let extern = GrinExternFunction (publicEntryName entry) (concat (publicEntryLayouts entry)) (publicEntryResultRep entry) globalName
  modify' (\state -> state {lowerExternFunctions = Map.insert (publicEntryName entry) extern (lowerExternFunctions state)})

-- | The function of this module that applies an imported value to its first
-- arguments, too few for its public entry. All partial applications of the
-- value to this number of arguments share it, so that each of them is one
-- call or one thunk node.
--
-- A closure of the public entry is not correct here. The arity of the entry
-- comes from the type, and the code of the value can do work between its
-- arguments. Such a closure does this work in each call, but the partial
-- application shares it.
--
-- A compact program has one function for all the values with the same number
-- of lifted arguments. The value is then the first argument of the function,
-- and the second result gives it. Without this, each default method of each
-- instance needs a function.
partialApplier :: LowerEnv -> Fc.Name -> PublicEntry -> Int -> LowerM (FunctionName, Maybe Fc.Name)
partialApplier env name entry count
  | lowerCompact env,
    Just single <- traverse singleLayout layouts = do
      applier <- sharedApplier single
      pure (applier, Just name)
  | otherwise = do
      known <- gets (Map.lookup (name, count) . lowerPartialAppliers)
      applier <- maybe ownApplier pure known
      pure (applier, Nothing)
  where
    layouts = take count (publicEntryLayouts entry)
    ownApplier = do
      applier <- freshFunction (Fc.nameText name <> "_partial")
      modify' (\state -> state {lowerPartialAppliers = Map.insert (name, count) applier (lowerPartialAppliers state)})
      emitGlobalApplication env name applier layouts liftedResultRep
      pure applier
-- | The representation of an argument that is one value.
singleLayout :: [GrinRep] -> Maybe GrinRep
singleLayout layout =
  case layout of
    [rep] -> Just rep
    _ -> Nothing

-- | The function of this module that evaluates its first argument and
-- applies it to the other arguments, which have the given layouts. Its
-- thunk node is the lazy form of an application in a compact program.
sharedApplier :: [GrinRep] -> LowerM FunctionName
sharedApplier layouts = do
  known <- gets (Map.lookup layouts . lowerSharedAppliers)
  case known of
    Just applier -> pure applier
    Nothing -> do
      applier <- freshFunction ("apply" <> T.pack (show (length layouts)))
      modify' (\state -> state {lowerSharedAppliers = Map.insert layouts applier (lowerSharedAppliers state)})
      value <- freshVar "function" liftedGrinRep
      emitApplication applier [value] (GrinVarValue value) (map (: []) layouts) liftedResultRep
      pure applier

-- | The most applications that one lazy node of a compact program holds.
-- The node of an application holds the nodes of its arguments, and a
-- program makes all of them together. A larger expression is suspended in a
-- function, and its parts can be nodes there. The limit keeps the cost of
-- an argument that the program does not use small.
compactNodeLimit :: Int
compactNodeLimit = 24

-- | Whether an expression has at most 'compactNodeLimit' applications
-- outside its lambdas, cases, and lets. The check stops at the limit.
isSmallApplication :: Fc.Expr -> Bool
isSmallApplication expression = go compactNodeLimit [expression] >= 0
  where
    go :: Int -> [Fc.Expr] -> Int
    go remaining pending
      | remaining < 0 = remaining
      | otherwise =
          case pending of
            [] -> remaining
            next : rest ->
              case collectApplications next of
                (Fc.ExVar _, []) -> go remaining rest
                (Fc.ExLit _ _, []) -> go remaining rest
                (Fc.ExVar _, arguments) -> go (remaining - 1) (arguments <> rest)
                _ -> go (remaining - 1) rest

-- | Apply a function value in weak-head normal form to arguments. Each
-- argument is one group, and one application takes all the groups, so that
-- the runtime can enter a function of the same arity directly.
lowerDynamicApplication :: LowerEnv -> GrinResultRep -> GrinValue -> [Fc.Expr] -> LowerM GrinExpr
lowerDynamicApplication env resultRep functionValue arguments
  | null arguments = throwLower "GRIN local function application needs an argument"
  | otherwise = lowerArgumentGroups env arguments (applyArgumentGroups resultRep functionValue)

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

lowerArguments :: LowerEnv -> [Fc.Expr] -> ([GrinValue] -> LowerM GrinExpr) -> LowerM GrinExpr
lowerArguments env = go []
  where
    go values [] continuation = continuation values
    go values (argument : arguments) continuation =
      lowerArgument env argument (\newValues -> go (values <> newValues) arguments continuation)

specialPrimitiveArities :: Map Text Int
specialPrimitiveArities = Map.fromList [("aihcExit#", 2), ("unsafeCoerce#", 1), ("raise#", 1), ("raiseIO#", 2), ("catch#", 3), ("runRW#", 1), ("keepAlive#", 3), ("seq#", 2)]

-- | The primitives that convert a word of one representation into a word
-- of another one without a change of its bits, each with the representation
-- of its result. A conversion with no primitive of its own goes through an
-- address. An unlifted box becomes the
-- address of its heap object, as in GHC: @unsafeCoerce# tid@ from
-- @ThreadId#@ to @Addr#@ in @text-show@ gives the thread to a C function.
--
-- A lifted pointer and an unlifted pointer have different layouts, and the
-- lint compares them. Thus a coercion between the two is also a conversion.
-- The pointer does not change. The operand of the conversion to an unlifted
-- pointer must be evaluated, because no code evaluates an unlifted value.
wordConversion :: GrinRep -> GrinRep -> Maybe (NonEmpty (Text, GrinRep))
wordConversion source target =
  case (source, target) of
    (BoxedRep Unlifted, BoxedRep Lifted) -> Just (unliftedToLifted :| [])
    (BoxedRep Lifted, BoxedRep Unlifted) -> Just (("aihcLiftedToUnlifted#", target) :| [])
    (IntRep, WordRep) -> Just (("int2Word#", target) :| [])
    (WordRep, IntRep) -> Just (("word2Int#", target) :| [])
    _
      | source == target -> Nothing
      | otherwise -> do
          before <- toAddress
          after <- fromAddress
          NE.nonEmpty (before <> after)
  where
    toAddress =
      case source of
        AddrRep -> Just []
        BoxedRep Unlifted -> Just [("aihcUnliftedToAddr#", AddrRep)]
        BoxedRep Lifted -> Just [("aihcLiftedToAddr#", AddrRep)]
        IntRep -> Just [("int2Addr#", AddrRep)]
        WordRep -> Just [("word2Int#", IntRep), ("int2Addr#", AddrRep)]
        _ -> Nothing
    fromAddress =
      case target of
        AddrRep -> Just []
        BoxedRep Unlifted -> Just [("aihcAddrToUnlifted#", target)]
        BoxedRep Lifted -> Just [("aihcAddrToLifted#", target)]
        IntRep -> Just [("addr2Int#", IntRep)]
        WordRep -> Just [("addr2Int#", IntRep), ("int2Word#", WordRep)]
        _ -> Nothing

-- | The primitive that gives the lifted layout to an unlifted pointer.
unliftedToLifted :: (Text, GrinRep)
unliftedToLifted = ("aihcUnliftedToLifted#", liftedGrinRep)

-- | The calls of the primitives of 'wordConversion'.
convertWord :: NonEmpty (Text, GrinRep) -> GrinValue -> LowerM GrinExpr
convertWord ((primitive, rep) :| later) value = do
  declarePrimitive (GrinVar primitive (-2000000000 + 1) rep, 1)
  let call = GrinPrimitiveCall rep primitive [value]
  case NE.nonEmpty later of
    Nothing -> pure call
    Just steps -> do
      converted <- freshVar "converted" rep
      GrinBind [converted] call <$> convertWord steps (GrinVarValue converted)

lowerSpecialApplication :: LowerEnv -> GrinResultRep -> Text -> [Fc.Expr] -> LowerM GrinExpr
lowerSpecialApplication env resultRep name arguments =
  case (name, arguments) of
    ("aihcExit#", status : state : _) ->
      lowerArgument env status $ \case
        value : _ -> lowerArgument env state (const (pure (GrinExit value)))
        [] -> throwLower "GRIN process exit requires a status value"
    ("unsafeCoerce#", value : _) -> do
      -- The coercion to a lifted type evaluates its argument. Thus a lifted
      -- argument is the result expression, and needs no thunk. An unlifted
      -- result is a value, so the coercion to it also evaluates a lifted
      -- argument.
      valueRep <- expressionRuntimeRep env value
      let lowerOperand
            | resultRepComponents resultRep == Just [BoxedRep Unlifted] = bindExpression env "argument" value
            | otherwise = lowerArgument env value
      if isLiftedRuntimeRep valueRep && resultRep == liftedResultRep
        then lowerExpr env value
        else lowerOperand $ \values -> case values of
          -- A coercion between two word-sized representations keeps the
          -- bits of the word, as in GHC: @unsafeCoerce# n@ from @Int#@ to
          -- @Addr#@ in @flatparse@. The value then needs the layout of
          -- the result, thus a conversion primitive gives it. An address
          -- or a number can name a thunk, so the coercion of it to a
          -- lifted type evaluates the pointer.
          [result]
            | Just [targetRep] <- resultRepComponents resultRep,
              Just steps <- wordConversion (grinValueRuntimeRep result) targetRep -> do
                converted <- convertWord steps result
                if isLiftedRuntimeRep targetRep && grinValueRuntimeRep result /= BoxedRep Unlifted
                  then do
                    pointer <- freshVar "pointer" liftedGrinRep
                    pure (GrinBind [pointer] converted (GrinEval EvalUpdate liftedGrinRep (GrinVarValue pointer)))
                  else pure converted
            | resultRep == liftedResultRep -> pure (GrinEval EvalUpdate liftedGrinRep result)
          _ -> pure (GrinConstant values)
    ("raise#", exception : _) ->
      lowerLazy env "exception" exception (pure . GrinThrow)
    -- The state token orders the raise inside the @IO@ thread; the throw
    -- itself needs nothing from it.
    ("raiseIO#", exception : state : _) ->
      lowerLazy env "exception" exception $ \thrown ->
        lowerArgument env state (const (pure (GrinThrow thrown)))
    ("catch#", action : handler : state : _) -> do
      placedRep <- placedResult
      lowerLazy env "action" action $ \actionValue ->
        lowerLazy env "handler" handler $ \handlerValue ->
          lowerArgument env state (lowerCatch placedRep actionValue handlerValue)
    ("runRW#", action : _) ->
      lowerLazy env "action" action (lowerRunRW resultRep)
    ("keepAlive#", kept : state : continuation : _) ->
      lowerArgument env kept $ \owners ->
        lowerLazy env "keep_alive_continuation" continuation $ \continuationValue ->
          lowerArgument env state $ const $ do
            let pointers = filter (isPointerRuntimeRep . grinValueRuntimeRep) owners
                touch owner = GrinBind [] (GrinPrimitiveCall (TupleRep []) "touch#" [owner])
            declarePrimitive (GrinVar "touch#" (-1999999999) (TupleRep []), 1)
            resultVars <- mapM (freshVar "keep_alive_result") (fromMaybe [] (resultRepComponents resultRep))
            applied <- lowerRunRW resultRep continuationValue
            let result = case resultRep of
                  ResultForwarded -> GrinForward
                  ResultRep _ -> GrinConstant (map GrinVarValue resultVars)
            pure (if null pointers then applied else GrinBind resultVars applied (foldr touch result pointers))
    ("seq#", value : state : _) -> do
      placedRep <- placedResult
      lowerLazy env "seq_value" value $ \valueThunk ->
        lowerArgument env state (const (pure (GrinEval EvalUpdate placedRep valueThunk)))
    _ -> throwLower ("GRIN cannot lower compiler primitive application: " <> T.unpack name)
  where
    -- The primitives that place their result need its layout.
    placedResult =
      case resultRep of
        ResultRep placedRep -> pure placedRep
        ResultForwarded -> throwLower ("GRIN compiler primitive " <> T.unpack name <> " places a result the function forwards")

lowerCatch :: GrinRep -> GrinValue -> GrinValue -> [GrinValue] -> LowerM GrinExpr
lowerCatch resultRep action handler stateValues = do
  evaluatedHandler <- freshVar "catch_handler" liftedGrinRep
  handlerCapture <- freshVar "catch_handler_capture" liftedGrinRep
  stateCaptures <- mapM (freshVar "catch_state_capture" . grinValueRuntimeRep) stateValues
  exception <- freshVar "catch_exception" liftedGrinRep
  handlerAction <- freshVar "catch_handler_action" liftedGrinRep
  evaluatedAction <- freshVar "catch_evaluated_action" liftedGrinRep
  wrapper <- freshVar "catch_handler_wrapper" liftedGrinRep
  functionName <- freshFunction "catch_handler"
  emitFunction
    GrinFunction
      { grinFunctionName = functionName,
        grinFunctionParameters = handlerCapture : stateCaptures <> [exception],
        grinFunctionResultRep = ResultRep resultRep,
        grinFunctionBody =
          -- The handler is forced here rather than before the protected
          -- action, so that a bottom handler only raises once the action
          -- has raised, as 'catch#' promises.
          GrinBind
            [evaluatedHandler]
            (GrinEval EvalUpdate liftedGrinRep (GrinVarValue handlerCapture))
            ( GrinBind
                [handlerAction]
                (GrinApply liftedResultRep (GrinVarValue evaluatedHandler) [[GrinVarValue exception]])
                ( GrinBind
                    [evaluatedAction]
                    (GrinEval EvalUpdate liftedGrinRep (GrinVarValue handlerAction))
                    (GrinApply (ResultRep resultRep) (GrinVarValue evaluatedAction) [map GrinVarValue stateCaptures])
                )
            )
      }
  pure
    ( GrinBind
        [wrapper]
        ( GrinStore
            ( GrinNode
                (GrinClosure functionName [[liftedGrinRep]])
                (handler : stateValues)
            )
        )
        (GrinCatch resultRep action (GrinVarValue wrapper) stateValues)
    )

lowerArgument :: LowerEnv -> Fc.Expr -> ([GrinValue] -> LowerM GrinExpr) -> LowerM GrinExpr
lowerArgument env expression continuation = do
  representation <- expressionRuntimeRep env expression
  -- An empty representation still requires evaluation. A state argument can
  -- perform writes before it returns its zero-width token.
  case stripValueWrappers expression of
    _ | isLiftedRuntimeRep representation -> lowerLazy env "argument" expression (continuation . (: []))
    Fc.ExLit literal _ -> lowerLiteral env literal >>= continuation . pure . GrinLitValue
    _ -> bindExpression env "argument" expression continuation

-- | Name the value of a lifted expression without evaluating it.
--
-- The lazy form of an expression is the cheapest thing that stands for it
-- without running it: a variable is itself, a lambda is a closure, a
-- constructor application or a call of a known function is a node whose
-- operands are named the same way, and a let floats its bindings out. Only an
-- expression whose lazy form needs code of its own, such as a case or a call
-- of an unknown function, is suspended in a function by 'makeThunk'.
lowerLazy :: LowerEnv -> Text -> Fc.Expr -> (GrinValue -> LowerM GrinExpr) -> LowerM GrinExpr
lowerLazy env0 hint expression0 continuation = do
  transparent <- boxedCoercionSource env expression
  case transparent of
    -- The coercion is the identity on the pointer. Suspending it would hand
    -- on the address of a fresh thunk instead, which
    -- @reallyUnsafePtrEquality#@ can see.
    Just (LiftedSource inner) -> lowerLazy env hint inner continuation
    Just (UnliftedSource value) -> do
      pointer <- freshVar hint liftedGrinRep
      converted <- convertWord (unliftedToLifted :| []) value
      rest <- continuation (GrinVarValue pointer)
      pure (GrinBind [pointer] converted rest)
    Nothing -> lowerLazyExpr
  where
    lowerLazyExpr = case expression of
      -- A partially applied constructor has no global and falls through to
      -- the node shape below, which builds the very node a global would
      -- have held.
      Fc.ExVar name
        | Just variables <- Map.lookup name (lowerLocals env) ->
            case variables of
              [variable] -> continuation (GrinVarValue variable)
              _ -> throwLower ("GRIN expected one lazy local value: " <> show name)
        | hasValueGlobal env name ->
            valueGlobalName env name >>= continuation . GrinGlobalValue
      Fc.ExLam {} -> do
        (environments, node) <- makeClosure env Nothing expression
        storeEnvironments environments <$> storeNode node
      -- The bindings float out only when the body has a lazy form without
      -- code. If the body is suspended, the bindings go into the thunk too.
      -- Then nothing is allocated before the thunk is forced, and a
      -- let-bound join point becomes a direct call in the thunk.
      Fc.ExLet {} -> bindingsOrSuspend
      Fc.ExRec {} -> bindingsOrSuspend
      _ -> do
        shape <- lazyNodeShape env expression
        case shape of
          Just (tag, operands) -> do
            classified <- mapM (classifyOperand env) operands
            case sequence classified of
              Just lazyOperands -> lowerLazyOperands env lazyOperands (storeNode . GrinNode tag)
              Nothing -> suspend
          Nothing -> suspend

    (env, expression) = stripLazyWrappers env0 expression0
    suspend = makeThunk env hint expression >>= storeNode
    bindingsOrSuspend = do
      suspends <- lazyFormSuspends env expression
      if suspends then suspend else floatBindings env expression
    floatBindings bindingEnv0 bindingExpression =
      case stripLazyWrappers bindingEnv0 bindingExpression of
        (bindingEnv, Fc.ExLet binding body) -> lowerLetWith bindingEnv binding body (`floatBindings` body)
        (bindingEnv, Fc.ExRec bindings body) -> lowerRecBindings bindingEnv bindings (`floatBindings` body)
        (bindingEnv, body) -> lowerLazy bindingEnv hint body continuation
    storeNode node =
      constantNode env node >>= \case
        Just constant -> continuation constant
        Nothing -> do
          pointer <- freshVar hint liftedGrinRep
          rest <- continuation (GrinVarValue pointer)
          pure (GrinBind [pointer] (GrinStore node) rest)

-- | Whether 'lowerLazy' suspends an expression with 'makeThunk'. A let
-- counts as suspended when its body is suspended or when it binds an
-- unlifted value. The check emits no code.
lazyFormSuspends :: LowerEnv -> Fc.Expr -> LowerM Bool
lazyFormSuspends env0 expression0 = do
  transparent <- boxedCoercionSource env expression
  case transparent of
    Just (LiftedSource inner) -> lazyFormSuspends env inner
    Just (UnliftedSource _) -> pure False
    Nothing -> case expression of
      Fc.ExVar name
        | Map.member name (lowerLocals env) || hasValueGlobal env name -> pure False
      Fc.ExLam {} -> pure False
      Fc.ExLet binding body -> do
        let binder = Fc.bindBinder binding
        representation <- binderRep env binder
        if isLiftedRuntimeRep representation
          then lazyFormSuspends (bindPlaceholder env (binder, representation)) body
          else pure True
      Fc.ExRec bindings body -> do
        let binders = map Fc.bindBinder bindings
        representations <- mapM (binderRep env) binders
        lazyFormSuspends (foldl bindPlaceholder env (zip binders representations)) body
      _ -> do
        shape <- lazyNodeShape env expression
        case shape of
          Just (_, operands) -> isNothing . sequence <$> mapM (classifyOperand env) operands
          Nothing -> pure True
  where
    (env, expression) = stripLazyWrappers env0 expression0
    -- The check only asks whether a name is local, so the variables are
    -- placeholders that no code uses.
    bindPlaceholder current (binder, representation) =
      bindLocal current binder (map (GrinVar (Fc.nameText (Fc.binderName binder)) 0) (runtimeRepComponents representation))

-- | The operand of an @unsafeCoerce#@ whose lazy form needs no thunk.
data CoercionSource
  = -- | A lifted operand. Its lazy form is also the lazy form of the
    -- coercion, because the evaluation of the coercion evaluates the
    -- operand.
    LiftedSource Fc.Expr
  | -- | The pointer of an unlifted operand that is already a value. A
    -- conversion gives it the lifted layout.
    UnliftedSource GrinValue

-- | The operand of an @unsafeCoerce#@ that turns a box into a lifted one.
-- Such a coercion has no runtime work of its own, so the coerced value is the
-- very same pointer. An unlifted operand that needs code gives 'Nothing':
-- the coercion is then suspended as a whole, and its thunk has a lifted
-- result.
boxedCoercionSource :: LowerEnv -> Fc.Expr -> LowerM (Maybe CoercionSource)
boxedCoercionSource env expression =
  case coercionOperand of
    Just argument -> do
      argumentRep <- expressionRuntimeRep env argument
      case argumentRep of
        BoxedRep Lifted -> pure (Just (LiftedSource argument))
        BoxedRep Unlifted -> do
          operand <- classifyOperand env (False, argument)
          pure
            ( case settledOperand =<< operand of
                Just [value] -> Just (UnliftedSource value)
                _ -> Nothing
            )
        _ -> pure Nothing
    Nothing -> pure Nothing
  where
    coercionOperand =
      case collectApplications expression of
        (Fc.ExVar name, [argument])
          | Fc.nameText name == "unsafeCoerce#" -> Just argument
        (Fc.ExForeignCall call _ callArguments, arguments)
          | Fc.calledPrimitive call == Just "unsafeCoerce#",
            [argument] <- callArguments <> arguments ->
              Just argument
        _ -> Nothing

-- | The node that stands for a lifted expression where no pointer can be
-- bound before it: a recursive binding or a global. The node is direct only
-- when every field is already a value; anything else is suspended.
lazyNode :: LowerEnv -> Text -> Fc.Expr -> LowerM ([(GrinVar, GrinNode)], GrinNode)
lazyNode env0 hint expression0 =
  case expression of
    Fc.ExLam {} -> makeClosure env Nothing expression
    _ -> do
      shape <- lazyNodeShape env expression
      case shape of
        Just (tag, operands) -> do
          classified <- mapM (classifyOperand env) operands
          case traverse (settledOperand =<<) classified of
            Just values -> pure ([], GrinNode tag (concat values))
            Nothing -> (,) [] <$> makeThunk env hint expression
        Nothing -> (,) [] <$> makeThunk env hint expression
  where
    (env, expression) = stripLazyWrappers env0 expression0

-- | The values of an operand that needs no code.
settledOperand :: LazyOperand -> Maybe [GrinValue]
settledOperand operand =
  case operand of
    SettledOperand values -> Just values
    LazyOperand {} -> Nothing
    EagerOperand {} -> Nothing

-- | Drop the type applications, type lambdas and casts that carry no runtime
-- value, keeping the type environment they establish.
stripLazyWrappers :: LowerEnv -> Fc.Expr -> (LowerEnv, Fc.Expr)
stripLazyWrappers env expression =
  case expression of
    Fc.ExTyApp (Fc.ExTyLam binder body) argument -> stripLazyWrappers (substituteTypeBinder env binder argument) body
    Fc.ExTyApp inner _ -> stripLazyWrappers env inner
    Fc.ExTyLam binder body -> stripLazyWrappers (extendTypeBinder env binder) body
    Fc.ExCast inner _ -> stripLazyWrappers env inner
    Fc.ExPack _ _ inner -> stripLazyWrappers env inner
    -- An unpack is a let at run time. The callers then handle it as a let.
    Fc.ExUnpack typeBinder binder package body ->
      (extendTypeBinder env typeBinder, Fc.ExLet (Fc.Bind binder package) body)
    _ -> (env, expression)

-- | The node an application allocates to when it needs no code of its own,
-- with the operands that fill its fields: a constructor application, a
-- saturated call of a known function with a lifted result, or a partial
-- application of a known function. A partial application of an imported
-- function is a call of its 'partialApplier'.
lazyNodeShape :: LowerEnv -> Fc.Expr -> LowerM (Maybe (GrinNodeTag, [(Bool, Fc.Expr)]))
lazyNodeShape env expression =
  case collectApplications expression of
    (Fc.ExVar name, arguments)
      | Map.member (Fc.nameText name) specialPrimitiveArities -> pure Nothing
      | isUnboxedConstructor env name -> pure Nothing
      | Just arity <- Map.lookup name (lowerConstructorArities env),
        length arguments <= arity -> do
          representation <- expressionRuntimeRep env expression
          if isLiftedRuntimeRep representation
            then do
              tag <- constructorNodeTag env name arity (length arguments)
              pure (Just (tag, strictOperands env name arguments))
            else pure Nothing
      | Just function <- Map.lookup name (lowerLocalFunctions env) -> do
          -- The thunk of a call enters the function with its fields as the
          -- arguments, and nothing evaluates them first. Thus each argument
          -- of a value parameter must already point to a value. If not, the
          -- call is suspended in a function of its own, which evaluates the
          -- argument when it runs.
          applied <- if Fc.nameSort name == Fc.SortValue && Fc.isTopName name && not (or (localFunctionValueParameters function)) then compactApplication name arguments else pure Nothing
          settled <- forM (zip (localFunctionValueParameters function) arguments) $ \(isValue, argument) ->
            if isValue then maybe False (isJust . settledOperand) <$> strictOperand env argument else pure True
          pure
            ( case compare (length arguments) (localFunctionArity function) of
                _ | not (and settled) -> Nothing
                LT -> Just (GrinClosure (localFunctionEntry function) (drop (length arguments) (localFunctionLayouts function)), map lazy (map Fc.ExVar (localFunctionCaptures function) <> arguments))
                EQ
                  | localFunctionResultRep function == liftedResultRep ->
                      Just (GrinThunk (localFunctionEntry function), map lazy (map Fc.ExVar (localFunctionCaptures function) <> arguments))
                _ -> applied
            )
      -- Each field must have the layout of its parameter, and an operand
      -- of a lazy node is one lifted value.
      | Just entry <- importedEntry env name,
        let count = length arguments,
        count > 0,
        count < length (publicEntryLayouts entry),
        all (== [liftedGrinRep]) (take count (publicEntryLayouts entry)) -> do
          (applier, function) <- partialApplier env name entry count
          pure (Just (GrinThunk applier, map lazy (maybe id ((:) . Fc.ExVar) function arguments)))
      | Map.member name (lowerLocals env) || (Fc.isTopName name && hasValueGlobal env name) -> compactApplication name arguments
    _ -> pure Nothing
  where
    lazy operand = (False, operand)
    -- In a compact program, the thunk of an application of a function value
    -- is a node with the function and the arguments. All these thunks share
    -- the code of 'sharedApplier'. Without this, most of the functions of a
    -- program are thunks that make one call.
    compactApplication name arguments
      | lowerCompact env,
        not (null arguments),
        length arguments <= grinApplyGroupLimit,
        isSmallApplication expression = do
          layouts <- mapM (fmap runtimeRepComponents . expressionRuntimeRep env) arguments
          case traverse singleLayout layouts of
            Just single -> do
              applier <- sharedApplier single
              pure (Just (GrinThunk applier, map lazy (Fc.ExVar name : arguments)))
            Nothing -> pure Nothing
      | otherwise = pure Nothing

-- | An operand of a lazily allocated node.
data LazyOperand
  = -- | Values that already exist, so naming them costs nothing.
    SettledOperand [GrinValue]
  | -- | A lifted expression that 'lowerLazy' names in its own lazy form.
    LazyOperand Fc.Expr
  | -- | An unlifted primitive call that cannot fail, reads no memory and
    -- has no effect. It runs where the node is built, so the node is a
    -- value and not a thunk: @I# (x +# y)@ in a lazy position computes the
    -- sum and stores the box. The call is cheap, so to run it early costs
    -- no more than the thunk would.
    EagerOperand Fc.Expr

-- | Classify an operand, or fail when it is unlifted and not yet a value
-- and computing it would run code the surrounding node must not run. A
-- safe primitive call is such a computation that can run early. The flag
-- tells that the operand goes to a strict field of a constructor. See
-- 'strictOperand'.
classifyOperand :: LowerEnv -> (Bool, Fc.Expr) -> LowerM (Maybe LazyOperand)
classifyOperand env (_, Fc.ExVar name)
  -- The pointer of a loop environment is a capture that has no type in
  -- System FC. It points to a stored node.
  | Just environment <- List.find ((== name) . loopEnvironmentName) (lowerLoopEnvironments env) =
      pure (Just (SettledOperand [GrinVarValue (loopEnvironmentPointer environment)]))
classifyOperand env (strict, expression) = do
  representation <- expressionRuntimeRep env expression
  case stripValueWrappers expression of
    _ | null (runtimeRepComponents representation) -> pure (Just (SettledOperand []))
    _
      | strict,
        isLiftedRuntimeRep representation ->
          strictOperand env expression
    Fc.ExVar name
      | Just variables <- Map.lookup name (lowerLocals env) -> pure (Just (SettledOperand (map GrinVarValue variables)))
      -- A partially applied constructor has no cell to settle on, so the
      -- operand is built by 'lowerLazy', where a pointer can be bound.
      | not (hasValueGlobal env name) ->
          pure (if isLiftedRuntimeRep representation then Just (LazyOperand expression) else Nothing)
      | isLiftedRuntimeRep representation -> Just . SettledOperand . pure . GrinGlobalValue <$> valueGlobalName env name
      | otherwise -> pure Nothing
    Fc.ExLit literal _
      | not (isLiftedRuntimeRep representation) -> Just . SettledOperand . pure . GrinLitValue <$> lowerLiteral env literal
    _
      | isLiftedRuntimeRep representation -> pure (Just (LazyOperand expression))
      | isJust (safePrimitiveCall (lowerTypes env) expression) -> pure (Just (EagerOperand expression))
      | otherwise -> pure Nothing

lowerLazyOperands :: LowerEnv -> [LazyOperand] -> ([GrinValue] -> LowerM GrinExpr) -> LowerM GrinExpr
lowerLazyOperands env = go []
  where
    go values [] continuation = continuation values
    go values (SettledOperand newValues : operands) continuation = go (values <> newValues) operands continuation
    go values (LazyOperand expression : operands) continuation =
      lowerLazy env "argument" expression (\value -> go (values <> [value]) operands continuation)
    go values (EagerOperand expression : operands) continuation =
      bindExpression env "argument" expression (\newValues -> go (values <> newValues) operands continuation)

bindExpression :: LowerEnv -> Text -> Fc.Expr -> ([GrinValue] -> LowerM GrinExpr) -> LowerM GrinExpr
bindExpression env hint expression continuation = do
  representation <- expressionRuntimeRep env expression
  variables <- freshVars hint representation
  valueExpression <- lowerExpr env expression
  rest <- continuation (map GrinVarValue variables)
  pure (GrinBind variables valueExpression rest)

lowerLet :: LowerEnv -> Fc.Bind -> Fc.Expr -> LowerM GrinExpr
lowerLet env binding body = lowerLetWith env binding body (`lowerExpr` body)

-- | Bind one let binding for a body, and continue with the environment
-- that sees it.
--
-- A lambda that the body only calls with all its arguments is a function
-- with its captured variables as the first parameters, and each call
-- gives them. It gets no closure. A shared match failure and the other
-- join points of System FC are such lambdas. A closure or a thunk that
-- calls one captures its variables, not a pointer to it. Thus a join
-- point that another join point calls also gets no closure.
lowerLetWith :: LowerEnv -> Fc.Bind -> Fc.Expr -> (LowerEnv -> LowerM GrinExpr) -> LowerM GrinExpr
lowerLetWith env binding body continuation
  | arity > 0,
    saturatedUses (Map.singleton name arity) body = do
      let expand other = maybe [other] localFunctionCaptures (Map.lookup other (lowerLocalFunctions env))
          captureNames = lexicalNames (Set.fromList (concatMap expand (Set.toList (freeVariables rhs))))
      (captures, fetchShared) <- shareCaptures env [other | other <- captureNames, Map.member other (lowerLocals env)]
      entry <- freshFunction "closure"
      shape <- closureShape (sourcedBy binder env) rhs
      let bodyEnv = enterFunction (concatMap (lowerLocals env Map.!) captures) (valueParameterEnv (valueParameters env rhs shape) shape)
      loweredBody <- lowerExpr bodyEnv (closureBody shape)
      emitFunctionAt (lowerSource (closureBodyEnv shape))
        GrinFunction
          { grinFunctionName = entry,
            grinFunctionParameters = concatMap (lowerLocals env Map.!) captures <> concat (closureParameters shape),
            grinFunctionResultRep = closureResultRep shape,
            grinFunctionBody = fetchShared loweredBody
          }
      let function = LocalFunction entry (closureLayouts shape) (closureResultRep shape) False captures (valueParameters env rhs shape)
          env' = extendTermBinder binder env
      continuation env' {lowerLocalFunctions = Map.insert name function (lowerLocalFunctions env')}
  | otherwise = lowerLetBinding env binding continuation
  where
    binder = Fc.bindBinder binding
    name = Fc.binderName binder
    rhs = Fc.bindRhs binding
    arity = functionArity rhs

-- | Bind one let binding and continue with the environment that sees it.
lowerLetBinding :: LowerEnv -> Fc.Bind -> (LowerEnv -> LowerM GrinExpr) -> LowerM GrinExpr
lowerLetBinding env binding continuation = do
  let binder = Fc.bindBinder binding
      hint = Fc.nameText (Fc.binderName binder)
      -- The right-hand side has the place of the binding. The body does
      -- not.
      rhsEnv = sourcedBy binder env
  representation <- binderRep env binder
  if isLiftedRuntimeRep representation
    then lowerLazy rhsEnv hint (Fc.bindRhs binding) $ \case
      GrinVarValue variable -> continuation (bindLocal env binder [variable])
      value -> do
        variable <- freshVar hint representation
        rest <- continuation (bindLocal env binder [variable])
        pure (GrinBind [variable] (GrinConstant [value]) rest)
    else do
      variables <- freshVars hint representation
      loweredRhs <- lowerExpr rhsEnv (Fc.bindRhs binding)
      rest <- continuation (bindLocal env binder variables)
      pure (GrinBind variables loweredRhs rest)

binderRep :: LowerEnv -> Fc.Binder -> LowerM GrinRep
binderRep env binder = liftEither (runtimeRep env (applySubstitution env (Fc.binderType binder)))

lowerRec :: LowerEnv -> [Fc.Bind] -> Fc.Expr -> LowerM GrinExpr
lowerRec env bindings body
  | all (isFunctionExpression . Fc.bindRhs) bindings = do
      let typedEnv = foldr (extendTermBinder . Fc.bindBinder) env bindings
      shapes <- mapM (\binding -> closureShape (sourcedBy (Fc.bindBinder binding) typedEnv) (Fc.bindRhs binding)) bindings
      let arities = Map.fromList (zip (map (Fc.binderName . Fc.bindBinder) bindings) (map (length . closureParameters) shapes))
      if all (saturatedUses arities) (body : map Fc.bindRhs bindings)
        then do
          entries <- mapM (const (freshFunction "loop")) bindings
          let names = Map.keysSet arities
              free = Set.unions (map (freeVariables . Fc.bindRhs) bindings) `Set.difference` names
              captureNames = lexicalNames (Set.fromList (concatMap expand (Set.toList free)))
              expand name = maybe [name] localFunctionCaptures (Map.lookup name (lowerLocalFunctions env))
          (shared, fetchShared) <- shareCaptures env [name | name <- captureNames, Map.member name (lowerLocals env)]
          (loopEnv, captures, fetchOwn, storeOwn) <- makeLoopEnvironment env (head entries) shared
          let functions =
                Map.fromList
                  [ (Fc.binderName (Fc.bindBinder binding), LocalFunction entry (closureLayouts shape) (closureResultRep shape) False captures (valueParameters typedEnv (Fc.bindRhs binding) shape))
                  | (binding, entry, shape) <- zip3 bindings entries shapes
                  ]
              -- The functions fetch the pointer of each shared environment
              -- or take it as a parameter.
              withLoop inner =
                inner
                  { lowerLocalFunctions = functions <> lowerLocalFunctions env,
                    lowerLoopEnvironments = lowerLoopEnvironments loopEnv,
                    lowerLocals = Map.union (lowerLocals inner) (lowerLocals loopEnv)
                  }
              fields = concatMap (lowerLocals loopEnv Map.!) captures
          forM_ (zip3 bindings entries shapes) $ \(binding, entry, shape) -> do
            let bodyEnv = enterFunction (fields <> concatMap (lowerLocals env Map.!) shared) (withLoop (valueParameterEnv (valueParameters typedEnv (Fc.bindRhs binding) shape) shape))
            lowered <- lowerExpr bodyEnv (closureBody shape)
            emitFunctionAt (lowerSource (closureBodyEnv shape)) (GrinFunction entry (fields <> concat (closureParameters shape)) (closureResultRep shape) (fetchOwn (fetchShared lowered)))
          storeOwn <$> lowerExpr (withLoop typedEnv) body
        else lowerRecBindings env bindings (`lowerExpr` body)
  | otherwise = lowerRecBindings env bindings (`lowerExpr` body)

-- | The captures of a local function that takes its captured variables as
-- parameters, when an enclosing loop has an environment node.
--
-- A local function with many captured variables takes the pointer of the
-- environment node in place of the variables that the node holds, and it
-- fetches them at its start. The result has the new captures, and the
-- fetches to put before the body of the function. A variable that an
-- alternative replaced by its evaluated value stays a parameter, because
-- the node holds the pointer to the thunk.
shareCaptures :: LowerEnv -> [Fc.Name] -> LowerM ([Fc.Name], GrinExpr -> GrinExpr)
shareCaptures env captures
  | captureCount env captures < loopEnvironmentThreshold = pure (captures, id)
  | otherwise = foldM share (captures, id) (reverse (lowerLoopEnvironments env))
  where
    share (current, fetch) environment
      | length held < 2 = pure (current, fetch)
      | otherwise = do
          fetchHeld <- fetchLoopEnvironment held environment
          pure (loopEnvironmentName environment : filter (`notElem` loopEnvironmentName environment : held) current, fetchHeld . fetch)
      where
        held = [field | (field, variables) <- loopEnvironmentFields environment, field `elem` current, Map.lookup field (lowerLocals env) == Just variables]

-- | The fetch of the given variables from a loop environment. Each other
-- field gets a new name that nothing uses.
fetchLoopEnvironment :: [Fc.Name] -> LoopEnvironment -> LowerM (GrinExpr -> GrinExpr)
fetchLoopEnvironment held environment = do
  binders <- forM (loopEnvironmentFields environment) $ \(field, variables) ->
    if field `elem` held then pure variables else mapM (\variable -> freshVar (grinVarName variable) (grinVarRuntimeRep variable)) variables
  pure (GrinBind (concat binders) (GrinFetch (loopEnvironmentTag environment) (GrinVarValue (loopEnvironmentPointer environment))))

-- | The environment in the body of a function with the given captured
-- variables: a loop environment stays only when the function has the
-- pointer of its node.
enterFunction :: [GrinVar] -> LowerEnv -> LowerEnv
enterFunction captures env =
  env {lowerLoopEnvironments = filter ((`elem` captures) . loopEnvironmentPointer) (lowerLoopEnvironments env)}

captureCount :: LowerEnv -> [Fc.Name] -> Int
captureCount env captures = sum [length (lowerLocals env Map.! capture) | capture <- captures]

-- | The environment node of a recursive group of functions, which take
-- their captured variables as parameters.
--
-- The captured variables of such a group are the same in each turn of the
-- loop. When there are many of them, each call that is not a tail call
-- writes them to a frame and reads them back. Thus a group with many
-- captured variables keeps them in one environment node, and the
-- functions take the pointer of the node. A frame of the loop then holds
-- the pointer. See 'Aihc.Grin.Cps'.
--
-- The result has the environment that sees the node, the captures, the
-- fetch to put before the body of each function, and the store to put
-- before the body of the group.
makeLoopEnvironment :: LowerEnv -> FunctionName -> [Fc.Name] -> LowerM (LowerEnv, [Fc.Name], GrinExpr -> GrinExpr, GrinExpr -> GrinExpr)
makeLoopEnvironment env entry captures
  | captureCount env captures < loopEnvironmentThreshold = pure (env, captures, id, id)
  | otherwise = do
      pointer <- freshVar "env" liftedGrinRep
      let constructorName = unFunctionName entry <> "$env"
          environment =
            LoopEnvironment
              { loopEnvironmentName = Fc.Name constructorName Fc.SortValue (Fc.OriginLocal (Unique 0)),
                loopEnvironmentPointer = pointer,
                loopEnvironmentTag = GrinConstructor constructorName 0,
                loopEnvironmentFields = [(capture, lowerLocals env Map.! capture) | capture <- captures]
              }
          variables = concatMap snd (loopEnvironmentFields environment)
          env' =
            env
              { lowerLocals = Map.insert (loopEnvironmentName environment) [pointer] (lowerLocals env),
                lowerLoopEnvironments = environment : lowerLoopEnvironments env
              }
      modify' (\state -> state {lowerEnvironmentConstructorsRev = GrinConstructorDecl constructorName [[grinVarRuntimeRep variable] | variable <- variables] 0 GrinPrivate : lowerEnvironmentConstructorsRev state})
      fetch <- fetchLoopEnvironment captures environment
      pure (env', [loopEnvironmentName environment], fetch, storeEnvironments [(pointer, GrinNode (loopEnvironmentTag environment) (map GrinVarValue variables))])

-- | The fewest captured variables that put the captures of a loop in an
-- environment node. A call gives fewer variables in registers.
loopEnvironmentThreshold :: Int
loopEnvironmentThreshold = 8

-- Lift only saturated calls. Partial applications can enlarge captured environments.
saturatedUses :: Map Fc.Name Int -> Fc.Expr -> Bool
saturatedUses arities expression =
  case collectApplications expression of
    (Fc.ExVar name, arguments)
      | Just arity <- Map.lookup name arities ->
          length arguments >= arity && all (saturatedUses arities) arguments
    _ -> case expression of
      Fc.ExApp function argument -> check function && check argument
      Fc.ExTyApp inner _ -> check inner
      Fc.ExLam _ inner -> check inner
      Fc.ExTyLam _ inner -> check inner
      Fc.ExLet binding inner -> check (Fc.bindRhs binding) && check inner
      Fc.ExRec bindings inner -> all (check . Fc.bindRhs) bindings && check inner
      Fc.ExCase scrutinee _ alternatives -> check scrutinee && all (check . Fc.altRhs) alternatives
      Fc.ExCast inner _ -> check inner
      Fc.ExPack _ _ inner -> check inner
      Fc.ExUnpack _ _ package inner -> check package && check inner
      Fc.ExAbsurd inner _ -> check inner
      Fc.ExForeignCall _ _ arguments -> all check arguments
      _ -> True
  where
    check = saturatedUses arities

-- | The value parameters of each candidate function that every call of the
-- program gives a value without an evaluation: a case binder, a binder of
-- a strict field, a nullary constructor, or a value parameter of the
-- function that makes the call. A candidate has its parameter names and
-- the parameters that its body evaluates first. The result is the largest
-- set of flags that the calls keep, so a parameter that only recursive
-- calls give stays a value parameter.
settledCallParameters :: LowerEnv -> [Fc.ValDecl] -> Map Fc.Name ([Fc.Name], [Bool]) -> Map Fc.Name [Bool]
settledCallParameters env declarations candidates = loop (Map.map snd candidates)
  where
    loop flags =
      let refuted = foldMap (declarationRefutes flags) declarations
          next = Map.mapWithKey (\name current -> [flag && not (Set.member (name, position) refuted) | (position, flag) <- zip [0 :: Int ..] current]) flags
       in if next == flags then flags else loop next
    declarationRefutes flags declaration =
      let own = case Map.lookup (Fc.valName declaration) candidates of
            Just (names, _) -> Set.fromList [name | (name, True) <- zip names (Map.findWithDefault [] (Fc.valName declaration) flags)]
            Nothing -> Set.empty
       in refutes flags own (Fc.valBody declaration)
    refutes :: Map Fc.Name [Bool] -> Set Fc.Name -> Fc.Expr -> Set (Fc.Name, Int)
    refutes flags settled expression =
      case collectApplications expression of
        (Fc.ExVar name, arguments)
          | Just current <- Map.lookup name flags ->
              Set.fromList [(name, position) | (position, True, argument) <- zip3 [0 ..] current arguments, not (isSettled settled argument)]
                <> foldMap (refutes flags settled) arguments
        _ -> case expression of
          Fc.ExApp function argument -> refutes flags settled function <> refutes flags settled argument
          Fc.ExTyApp inner _ -> refutes flags settled inner
          Fc.ExLam binder inner -> refutes flags (Set.delete (Fc.binderName binder) settled) inner
          Fc.ExTyLam _ inner -> refutes flags settled inner
          Fc.ExLet binding inner -> refutes flags settled (Fc.bindRhs binding) <> refutes flags (Set.delete (Fc.binderName (Fc.bindBinder binding)) settled) inner
          Fc.ExRec bindings inner ->
            let inside = foldr (Set.delete . Fc.binderName . Fc.bindBinder) settled bindings
             in foldMap (refutes flags inside . Fc.bindRhs) bindings <> refutes flags inside inner
          Fc.ExCase scrutinee binder alternatives ->
            refutes flags settled scrutinee
              <> foldMap (\alternative -> refutes flags (alternativeSettled settled binder alternative) (Fc.altRhs alternative)) alternatives
          Fc.ExCast inner _ -> refutes flags settled inner
          Fc.ExPack _ _ inner -> refutes flags settled inner
          Fc.ExUnpack _ binder package inner -> refutes flags settled package <> refutes flags (Set.delete (Fc.binderName binder) settled) inner
          Fc.ExAbsurd inner _ -> refutes flags settled inner
          Fc.ExForeignCall _ _ arguments -> foldMap (refutes flags settled) arguments
          _ -> Set.empty
    -- The binders of an alternative hide the outer names, and the case
    -- binder and the binders of strict fields point to values. See
    -- 'lowerAlt'.
    alternativeSettled settled binder alternative =
      let names = map Fc.binderName (Fc.altBinders alternative)
          strict = case Fc.altCon alternative of
            Fc.AltData name
              | not (isUnboxedConstructor env name) -> MonoidMap.get name (TypeOf.teConStrictFields (lowerTypes env))
            _ -> mempty
          values =
            [ name
            | (position, name) <- zip [0 :: Int ..] names,
              position `IntSet.member` strict
            ]
              <> maybe [] (pure . Fc.binderName) binder
       in foldr Set.insert (foldr Set.delete settled names) values
    isSettled settled argument =
      case stripValueWrappers argument of
        Fc.ExVar name -> Set.member name settled || isNullaryConstructor env name
        _ -> False

-- | The names of the map that the expression uses in any other way than
-- a direct call with all their arguments. See 'saturatedUses'.
unsaturatedUses :: Map Fc.Name Int -> Fc.Expr -> Set Fc.Name
unsaturatedUses arities expression =
  case collectApplications expression of
    (Fc.ExVar name, arguments)
      | Just arity <- Map.lookup name arities ->
          (if length arguments >= arity then id else Set.insert name) (foldMap check arguments)
    _ -> case expression of
      Fc.ExApp function argument -> check function <> check argument
      Fc.ExTyApp inner _ -> check inner
      Fc.ExLam _ inner -> check inner
      Fc.ExTyLam _ inner -> check inner
      Fc.ExLet binding inner -> check (Fc.bindRhs binding) <> check inner
      Fc.ExRec bindings inner -> foldMap (check . Fc.bindRhs) bindings <> check inner
      Fc.ExCase scrutinee _ alternatives -> check scrutinee <> foldMap (check . Fc.altRhs) alternatives
      Fc.ExCast inner _ -> check inner
      Fc.ExPack _ _ inner -> check inner
      Fc.ExUnpack _ _ package inner -> check package <> check inner
      Fc.ExAbsurd inner _ -> check inner
      Fc.ExForeignCall _ _ arguments -> foldMap check arguments
      _ -> Set.empty
  where
    check = unsaturatedUses arities

-- | Allocate a recursive binding group and continue with the environment
-- that sees it.
lowerRecBindings :: LowerEnv -> [Fc.Bind] -> (LowerEnv -> LowerM GrinExpr) -> LowerM GrinExpr
lowerRecBindings env bindings continuation = do
  variables <- mapM makeVariables bindings
  let boundEnv = foldl bindOne env (zip bindings variables)
      -- A binding of a function is a closure, and thus a value, for the
      -- other bindings of the group. The body also sees each binding
      -- whose node is a value.
      functions = concat [vars | (binding, vars) <- zip bindings variables, isFunctionBinding (Fc.bindRhs binding)]
      recursiveEnv = boundEnv {lowerValueVars = foldr Set.insert (lowerValueVars boundEnv) functions}
  made <- mapM (makeBindingNode recursiveEnv) bindings
  let nodes = map snd made
      values = [variable | (variable, node) <- zip (concat variables) nodes, isValueNodeTag (grinNodeTag node)]
  loweredBody <- continuation recursiveEnv {lowerValueVars = foldr Set.insert (lowerValueVars recursiveEnv) values}
  -- An environment node can name a binding of the group, and a binding
  -- names its environment, so they are in one group.
  pure (GrinStoreRec (concatMap fst made <> zip (concat variables) nodes) loweredBody)
  where
    isFunctionBinding rhs =
      case stripValueWrappers rhs of
        Fc.ExLam {} -> True
        _ -> False
    makeVariables binding = do
      let binder = Fc.bindBinder binding
      representation <- binderRep env binder
      if isLiftedRuntimeRep representation
        then (: []) <$> freshVar (Fc.nameText (Fc.binderName binder)) representation
        else throwLower ("GRIN does not support an unlifted recursive binding: " <> show (Fc.binderName binder))
    bindOne current (binding, vars) = bindLocal current (Fc.bindBinder binding) vars
    makeBindingNode recursiveEnv binding = lazyNode (sourcedBy (Fc.bindBinder binding) recursiveEnv) (Fc.nameText (Fc.binderName (Fc.bindBinder binding))) (Fc.bindRhs binding)

lowerCase :: LowerEnv -> Fc.Expr -> Maybe Fc.Binder -> [Fc.Alt] -> LowerM GrinExpr
lowerCase env scrutinee binder alternatives = do
  representation <- expressionRuntimeRep env scrutinee
  case representation of
    SumRep representations -> lowerSumCase env representations scrutinee binder alternatives
    TupleRep _ -> lowerTupleCase env representation scrutinee binder alternatives
    _ ->
      bindExpression env "case_value" scrutinee $ \case
        [value] -> do
          caseBinder <- freshVar (maybe "case_value" (Fc.nameText . Fc.binderName) binder) representation
          valueGlobals <- gets lowerValueGlobalNames
          let -- Whether the node of a global can be a thunk. An imported
              -- global gives no fact, so it can be one.
              isThunkGlobal name =
                hasValueGlobal env name
                  && not (isNullaryConstructor env name)
                  && isNothing (privateFunctionNode env name)
                  && Set.notMember name valueGlobals
              binderEnv = maybe scrutineeEnv (\named -> bindLocal scrutineeEnv named [caseBinder]) binder
              -- System FC takes a lifted scrutinee variable as evaluated in
              -- the alternatives. Its own variable can point to the updated
              -- thunk, so the alternatives read the value of the case. The
              -- global of a top-level thunk points to its value in the same
              -- way, and @reallyUnsafePtrEquality#@ can see the difference.
              scrutineeEnv =
                case scrutineeVariable scrutinee of
                  Just name
                    | isLiftedRuntimeRep representation,
                      maybe (isThunkGlobal name) ((== 1) . length) (Map.lookup name (lowerLocals env)) ->
                        valueEnv {lowerLocals = Map.insert name [caseBinder] (lowerLocals env)}
                  _ -> valueEnv
              -- The value of a lifted case is in weak-head normal form.
              valueEnv
                | isLiftedRuntimeRep representation = env {lowerValueVars = Set.insert caseBinder (lowerValueVars env)}
                | otherwise = env
          scrutineeType <- expressionType env scrutinee
          case onlyConstructorAlternative env scrutineeType alternatives of
            -- The type has one constructor, so the value is that
            -- constructor and its fields need no test of the tag.
            Just alternative -> do
              GrinAlt _ fields body <- lowerAlt binderEnv alternative
              let fetched
                    | null fields = body
                    | otherwise = GrinBind fields (GrinFetch (GrinConstructor (constructorTagOf alternative) 0) (GrinVarValue caseBinder)) body
              pure (GrinBind [caseBinder] (GrinConstant [value]) fetched)
            Nothing -> do
              loweredAlternatives <- mapM (lowerAlt binderEnv) alternatives
              failure <-
                if coversEveryConstructor env scrutineeType alternatives
                  then pure []
                  else (: []) . matchFailureAlternative value <$> freshVar "no_match" representation
              pure (GrinCase value caseBinder (loweredAlternatives <> failure))
        _ -> throwLower "GRIN case expected one scrutinee value"
  where
    constructorTagOf alternative =
      case Fc.altCon alternative of
        Fc.AltData name -> constructorTag name
        _ -> ""
    scrutineeVariable expression =
      case expression of
        Fc.ExVar name -> Just name
        Fc.ExCast inner _ -> scrutineeVariable inner
        Fc.ExPack _ _ inner -> scrutineeVariable inner
        _ -> Nothing

-- | The alternative of a case on a type of one constructor, which every
-- value of the type matches. A default beside it is never taken. A
-- constructor with a representation of its own is not on the heap and is
-- not a candidate.
onlyConstructorAlternative :: LowerEnv -> Fc.Type -> [Fc.Alt] -> Maybe Fc.Alt
onlyConstructorAlternative env scrutineeType alternatives =
  case [alternative | alternative <- alternatives, Fc.altCon alternative /= Fc.AltDefault] of
    [alternative]
      | Fc.AltData name <- Fc.altCon alternative,
        constructorRepresentation env name == Fc.HeapConstructor,
        Set.member name (lowerDeclaredConstructors env),
        Just typeName <- TypeOf.typeHead (reduce env scrutineeType),
        Map.lookup typeName (TypeOf.teDataCons (lowerTypes env)) == Just [name] ->
          Just alternative
    _ -> Nothing

-- | Whether each value of the scrutinee type matches an alternative. A
-- default matches each value. Otherwise the alternatives must name each
-- constructor of the data declaration. A literal never covers its type.
coversEveryConstructor :: LowerEnv -> Fc.Type -> [Fc.Alt] -> Bool
coversEveryConstructor env scrutineeType alternatives
  | any ((== Fc.AltDefault) . Fc.altCon) alternatives = True
  | otherwise =
      case (TypeOf.typeHead (reduce env scrutineeType), traverse dataName alternatives) of
        (Just typeName, Just names)
          | Just constructors <- Map.lookup typeName (TypeOf.teDataCons (lowerTypes env)) ->
              Set.fromList constructors `Set.isSubsetOf` Set.fromList names
        _ -> False
  where
    dataName alternative =
      case Fc.altCon alternative of
        Fc.AltData name -> Just name
        _ -> Nothing

lowerSumCase :: LowerEnv -> [GrinRep] -> Fc.Expr -> Maybe Fc.Binder -> [Fc.Alt] -> LowerM GrinExpr
lowerSumCase env representations scrutinee binder alternatives = do
  let layout = sumLayout representations
  variables <- freshVars (maybe "case_value" (Fc.nameText . Fc.binderName) binder) (SumRep representations)
  case variables of
    tag : slots -> do
      scrutinee' <- lowerExpr env scrutinee
      let binderEnv = maybe env (\named -> bindLocal env named variables) binder
      caseTag <- freshVar "sum_tag" IntRep
      alternatives' <- mapM (lowerSumAlt binderEnv layout slots) alternatives
      failure <-
        if coversEverySumAlternative
          then pure []
          else (: []) . matchFailureAlternative (GrinVarValue tag) <$> freshVar "no_match" IntRep
      pure (GrinBind variables scrutinee' (GrinCase (GrinVarValue tag) caseTag (alternatives' <> failure)))
    [] -> throwLower "unboxed sum has no tag slot"
  where
    -- A sum of n alternatives has the tags 1 to n.
    coversEverySumAlternative =
      any ((== Fc.AltDefault) . Fc.altCon) alternatives
        || Set.fromList [1 .. length representations] `Set.isSubsetOf` Set.fromList [ordinal | Fc.AltData name <- map Fc.altCon alternatives, Fc.UnboxedSumConstructor ordinal _ <- [constructorRepresentation env name]]

lowerSumAlt :: LowerEnv -> SumLayout -> [GrinVar] -> Fc.Alt -> LowerM GrinAlt
lowerSumAlt env layout slots alternative = do
  let typeEnv = foldl extendTypeBinder env (Fc.altTypeBinders alternative)
  case Fc.altCon alternative of
    Fc.AltDefault -> GrinAlt GrinDefaultAlt [] <$> lowerExpr typeEnv (Fc.altRhs alternative)
    Fc.AltData name
      | Fc.UnboxedSumConstructor ordinal arity <- constructorRepresentation env name,
        arity == length (sumAlternativeSlots layout) -> do
          let index = ordinal - 1
          positions <- sumAlternative layout index
          groups <- mapM (freshVarsForBinder typeEnv) (Fc.altBinders alternative)
          let variables = concat groups
              bodyEnv = foldl (\current (field, fields) -> bindLocal current field fields) typeEnv (zip (Fc.altBinders alternative) groups)
              values = map (GrinVarValue . (slots !!)) positions
          body <- lowerExpr bodyEnv (Fc.altRhs alternative)
          converted <- convertSumValues (map grinVarRuntimeRep variables) values $ \fields ->
            pure (GrinBind variables (GrinConstant fields) body)
          pure (GrinAlt (GrinLitAlt (GrinLitInt IntRep (toInteger index + 1))) [] converted)
    _ -> throwLower "invalid unboxed sum case alternative"

-- | Lower a case on an unboxed tuple. The tuple has one constructor, so
-- the case has one alternative that is taken. A default alternative has
-- no field binders, as the @let! _ as p = x@ of a bang pattern on an
-- unlifted newtype of an unboxed tuple. Then the case binder gets fresh
-- variables for each component of the tuple.
lowerTupleCase :: LowerEnv -> GrinRep -> Fc.Expr -> Maybe Fc.Binder -> [Fc.Alt] -> LowerM GrinExpr
lowerTupleCase env representation scrutinee binder alternatives = do
  alternative <-
    case filter ((/= Fc.AltDefault) . Fc.altCon) alternatives <> alternatives of
      first : _ -> pure first
      [] -> throwLower "GRIN cannot lower an empty unboxed tuple case"
  let typeEnv = foldl extendTypeBinder env (Fc.altTypeBinders alternative)
  fieldVariables <- mapM (freshVarsForBinder typeEnv) (Fc.altBinders alternative)
  values <-
    case Fc.altCon alternative of
      Fc.AltDefault -> freshVars (maybe "case_value" (Fc.nameText . Fc.binderName) binder) representation
      _ -> pure (concat fieldVariables)
  let binderEnv = maybe typeEnv (\named -> bindLocal typeEnv named values) binder
      alternativeEnv = foldl bindPair binderEnv (zip (Fc.altBinders alternative) fieldVariables)
  loweredRhs <- lowerExpr alternativeEnv (Fc.altRhs alternative)
  loweredScrutinee <- lowerExpr env scrutinee
  pure (GrinBind values loweredScrutinee loweredRhs)
  where
    bindPair current (fieldBinder, vars) = bindLocal current fieldBinder vars

lowerAlt :: LowerEnv -> Fc.Alt -> LowerM GrinAlt
lowerAlt env alternative = do
  let typeEnv = foldl extendTypeBinder env (Fc.altTypeBinders alternative)
  binderGroups <- mapM (freshVarsForBinder typeEnv) (Fc.altBinders alternative)
  let boundEnv = foldl bindPair typeEnv (zip (Fc.altBinders alternative) binderGroups)
      -- The binder of a lifted strict field points to a value. See
      -- 'strictOperand'.
      strict = case Fc.altCon alternative of
        Fc.AltData name
          | not (isUnboxedConstructor env name) -> MonoidMap.get name (TypeOf.teConStrictFields (lowerTypes env))
        _ -> mempty
      strictVars =
        [ variable
        | (position, [variable]) <- zip [0 :: Int ..] binderGroups,
          position `IntSet.member` strict,
          isLiftedRuntimeRep (grinVarRuntimeRep variable)
        ]
      bodyEnv = boundEnv {lowerValueVars = foldr Set.insert (lowerValueVars boundEnv) strictVars}
  body <- lowerExpr bodyEnv (Fc.altRhs alternative)
  alternativeConstructor <- lowerAltCon typeEnv (Fc.altCon alternative)
  pure
    GrinAlt
      { grinAltCon = alternativeConstructor,
        grinAltBinders = concat binderGroups,
        grinAltRhs = body
      }
  where
    bindPair current (binder, vars) = bindLocal current binder vars

lowerAltCon :: LowerEnv -> Fc.AltCon -> LowerM GrinAltCon
lowerAltCon env alternative =
  case alternative of
    Fc.AltData name -> dataAlt env name
    Fc.AltLit literal -> GrinLitAlt <$> lowerLiteral env literal
    Fc.AltDefault -> pure GrinDefaultAlt

-- | Suspend an expression in a function of its own. This is the last resort
-- of 'lowerLazy': only an expression whose lazy form needs code gets here.
makeThunk :: LowerEnv -> Text -> Fc.Expr -> LowerM GrinNode
makeThunk env hint expression = do
  representation <- expressionRuntimeRep env expression
  if not (isLiftedRuntimeRep representation)
    then throwLower ("GRIN cannot suspend an unlifted expression with representation " <> show representation)
    else do
      let captures = capturedVariables env expression
      functionName <- freshFunction (hint <> "_thunk")
      body <- lowerExpr (enterFunction captures env) expression
      emitFunctionAt (lowerSource env)
        GrinFunction
          { grinFunctionName = functionName,
            grinFunctionParameters = captures,
            grinFunctionResultRep = ResultRep representation,
            grinFunctionBody = body
          }
      pure (GrinNode (GrinThunk functionName) (map GrinVarValue captures))

-- | Drop the type applications and casts that carry no runtime value.
stripValueWrappers :: Fc.Expr -> Fc.Expr
stripValueWrappers expression =
  case expression of
    Fc.ExTyApp inner _ -> stripValueWrappers inner
    Fc.ExCast inner _ -> stripValueWrappers inner
    Fc.ExPack _ _ inner -> stripValueWrappers inner
    _ -> expression

-- | The parameters, result and body of a lambda expression.
data ClosureShape = ClosureShape
  { closureBodyEnv :: !LowerEnv,
    closureParameters :: ![[GrinVar]],
    closureResultRep :: !GrinResultRep,
    closureBody :: !Fc.Expr
  }

closureLayouts :: ClosureShape -> [[GrinRep]]
closureLayouts = map (map grinVarRuntimeRep) . closureParameters

-- | For each parameter of a local function that only has saturated direct
-- calls, whether each call gives a pointer to a value in weak-head normal
-- form.
--
-- The parameter is lifted, and the body evaluates it before it does
-- anything else. Thus each call can evaluate the argument, and the body
-- then does not test it. An argument that already points to a value needs
-- no code: a loop over a structure with strict fields gives such a field
-- to the next iteration. See 'lowerCallArguments'.
valueParameters :: LowerEnv -> Fc.Expr -> ClosureShape -> [Bool]
valueParameters = valueParametersWith headStrictVariables

-- | 'valueParameters' with the walk that finds the variables the body
-- evaluates first.
valueParametersWith :: (Fc.Expr -> Set Fc.Name) -> LowerEnv -> Fc.Expr -> ClosureShape -> [Bool]
valueParametersWith strictVariables env rhs shape
  | length names /= Set.size (Set.fromList names) = map (const False) names
  | otherwise = zipWith isValue names (closureParameters shape)
  where
    (_, binders, body) = collectLambdas env rhs
    names = map Fc.binderName binders
    strict = strictVariables body
    isValue name group =
      case group of
        [variable] -> Set.member name strict && isLiftedRuntimeRep (grinVarRuntimeRep variable)
        _ -> False

-- | The environment of the body of a local function, in which each
-- parameter of 'valueParameters' points to a value.
valueParameterEnv :: [Bool] -> ClosureShape -> LowerEnv
valueParameterEnv flags shape =
  bodyEnv {lowerValueVars = foldr Set.insert (lowerValueVars bodyEnv) (concat [group | (True, group) <- zip flags (closureParameters shape)])}
  where
    bodyEnv = closureBodyEnv shape

-- | The free variables that an expression evaluates before it does
-- anything else: the scrutinee of its first case, and the scrutinee of
-- the first case of the only alternative of that case, and so on.
headStrictVariables :: Fc.Expr -> Set Fc.Name
headStrictVariables = strictVariablesWith False

-- | The free variables that an expression evaluates before it does
-- anything else: the scrutinee of its first case, and each variable that
-- every alternative of that case evaluates before it does anything else,
-- and so on. Unlike 'headStrictVariables', a case of more alternatives
-- does not stop the walk.
pathStrictVariables :: Fc.Expr -> Set Fc.Name
pathStrictVariables = strictVariablesWith True

-- | The walk of 'headStrictVariables' and 'pathStrictVariables'. With the
-- flag, a case of more alternatives gives the variables that every
-- alternative evaluates first. Without it, such a case stops the walk.
strictVariablesWith :: Bool -> Fc.Expr -> Set Fc.Name
strictVariablesWith everyAlternative = go Set.empty
  where
    go bound expression =
      case expression of
        Fc.ExCast inner _ -> go bound inner
        Fc.ExPack _ _ inner -> go bound inner
        Fc.ExCase scrutinee binder alternatives
          | Just name <- variable scrutinee ->
              let inAlternative alternative =
                    go (foldr (Set.insert . Fc.binderName) bound (maybe id (:) binder (Fc.altBinders alternative))) (Fc.altRhs alternative)
                  rest = case alternatives of
                    alternative NE.:| [] -> inAlternative alternative
                    _
                      | everyAlternative -> foldr1 Set.intersection (NE.map inAlternative alternatives)
                      | otherwise -> Set.empty
               in if Set.member name bound then rest else Set.insert name rest
        _ -> Set.empty
    variable expression =
      case expression of
        Fc.ExVar name -> Just name
        Fc.ExCast inner _ -> variable inner
        Fc.ExPack _ _ inner -> variable inner
        _ -> Nothing

closureShape :: LowerEnv -> Fc.Expr -> LowerM ClosureShape
closureShape env expression = do
  let (bodyEnv0, binders, body) = collectLambdas (lambdaSourced expression env) expression
  parameterGroups <- mapM (freshVarsForBinder bodyEnv0) binders
  let bodyEnv = foldl bindPair bodyEnv0 (zip binders parameterGroups)
  bodyRep <- expressionResultRep bodyEnv body
  pure (ClosureShape bodyEnv parameterGroups bodyRep body)
  where
    bindPair current (binder, vars) = bindLocal current binder vars

-- | Emit the entry function of a lambda expression, under the given name when
-- 'localFunctionTable' has already assigned one, and build its closure node.
--
-- A closure stores its captured values, and its entry takes them as its
-- first parameters. Each call then gives every captured value, and each
-- continuation in the entry keeps every captured value that it needs.
-- A closure with many captured values keeps them in a separate
-- environment node instead. The closure stores only the pointer to that
-- node, and the entry takes the pointer and fetches the values from it.
-- Lowering makes each call of such an entry from an @apply@ of the
-- closure, so no caller gives the values themselves. The result has the
-- environment nodes that the closure node needs, with their pointers.
makeClosure :: LowerEnv -> Maybe FunctionName -> Fc.Expr -> LowerM ([(GrinVar, GrinNode)], GrinNode)
makeClosure = makeClosureWith []

-- | 'makeClosure' for a function with value parameters: the body reads
-- each parameter of a set flag as a pointer to a value. See
-- 'valueParameters'.
makeClosureWith :: [Bool] -> LowerEnv -> Maybe FunctionName -> Fc.Expr -> LowerM ([(GrinVar, GrinNode)], GrinNode)
makeClosureWith valueFlags env entry expression = do
  let captures = capturedVariables env expression
  functionName <- maybe (freshFunction "closure") pure entry
  shape <- closureShape env expression
  loweredBody <- lowerExpr (enterFunction captures (valueParameterEnv valueFlags shape)) (closureBody shape)
  if isNothing entry && length captures >= closureEnvironmentThreshold
    then do
      let environmentName = unFunctionName functionName <> "$env"
          environmentTag = GrinConstructor environmentName 0
      parameter <- freshVar "env" liftedGrinRep
      pointer <- freshVar "env" liftedGrinRep
      modify' (\state -> state {lowerEnvironmentConstructorsRev = GrinConstructorDecl environmentName [[grinVarRuntimeRep capture] | capture <- captures] 0 GrinPrivate : lowerEnvironmentConstructorsRev state})
      emitFunctionAt (lowerSource (closureBodyEnv shape))
        GrinFunction
          { grinFunctionName = functionName,
            grinFunctionParameters = parameter : concat (closureParameters shape),
            grinFunctionResultRep = closureResultRep shape,
            grinFunctionBody = GrinBind captures (GrinFetch environmentTag (GrinVarValue parameter)) loweredBody
          }
      pure
        ( [(pointer, GrinNode environmentTag (map GrinVarValue captures))],
          GrinNode (GrinClosure functionName (closureLayouts shape)) [GrinVarValue pointer]
        )
    else do
      emitFunctionAt (lowerSource (closureBodyEnv shape))
        GrinFunction
          { grinFunctionName = functionName,
            grinFunctionParameters = captures <> concat (closureParameters shape),
            grinFunctionResultRep = closureResultRep shape,
            grinFunctionBody = loweredBody
          }
      pure ([], GrinNode (GrinClosure functionName (closureLayouts shape)) (map GrinVarValue captures))

-- | The fewest captured values that put a closure's values in an
-- environment node. See 'makeClosure'.
closureEnvironmentThreshold :: Int
closureEnvironmentThreshold = 8

-- | Store the environment nodes of a closure before the expression that
-- stores the closure.
storeEnvironments :: [(GrinVar, GrinNode)] -> GrinExpr -> GrinExpr
storeEnvironments environments body = foldr (\(pointer, node) rest -> GrinBind [pointer] (GrinStore node) rest) body environments

collectLambdas :: LowerEnv -> Fc.Expr -> (LowerEnv, [Fc.Binder], Fc.Expr)
collectLambdas env expression =
  case expression of
    Fc.ExLam binder body ->
      let (bodyEnv, binders, result) = collectLambdas (extendTypeBinder env binder) body
       in (bodyEnv, binder : binders, result)
    Fc.ExTyLam binder body -> collectLambdas (extendTypeBinder env binder) body
    -- A cast is erased by 'lowerExpr' wherever it stands, and it relates
    -- two types of one representation, so the parameters of the closure
    -- are the same on either side of it. See 'functionArity'.
    Fc.ExCast body _ -> collectLambdas env body
    -- A package is its payload at run time, as for a cast.
    Fc.ExPack _ _ body -> collectLambdas env body
    _ -> (env, [], expression)

-- | Keep closure fields in lexical order, independent of lookup order.
lexicalNames :: Set.Set Fc.Name -> [Fc.Name]
lexicalNames = List.sortOn Fc.lexicalNameKey . Set.toList

capturedVariables :: LowerEnv -> Fc.Expr -> [GrinVar]
capturedVariables env expression =
  concat
    [ variables
    | name <- lexicalNames (Set.fromList (concatMap expand (Set.toList (freeVariables expression)))),
      Just variables <- [Map.lookup name (lowerLocals env)]
    ]
  where
    expand name = maybe [name] localFunctionCaptures (Map.lookup name (lowerLocalFunctions env))

freeVariables :: Fc.Expr -> Set Fc.Name
freeVariables expression =
  case expression of
    Fc.ExVar name -> Set.singleton name
    Fc.ExLit {} -> Set.empty
    Fc.ExApp function argument -> freeVariables function <> freeVariables argument
    Fc.ExTyApp function _ -> freeVariables function
    Fc.ExLam binder body -> Set.delete (Fc.binderName binder) (freeVariables body)
    Fc.ExTyLam _ body -> freeVariables body
    Fc.ExLet binding body -> freeVariables (Fc.bindRhs binding) <> Set.delete (Fc.binderName (Fc.bindBinder binding)) (freeVariables body)
    Fc.ExRec bindings body ->
      let names = Set.fromList (map (Fc.binderName . Fc.bindBinder) bindings)
       in (foldMap (freeVariables . Fc.bindRhs) bindings <> freeVariables body) `Set.difference` names
    Fc.ExCase scrutinee binder (NE.toList -> alternatives) ->
      freeVariables scrutinee
        <> (foldMap freeAltVariables alternatives `Set.difference` foldMap (Set.singleton . Fc.binderName) binder)
    Fc.ExCoercion _ -> Set.empty
    Fc.ExAbsurd scrutinee _ -> freeVariables scrutinee
    Fc.ExCast inner _ -> freeVariables inner
    Fc.ExPack _ _ inner -> freeVariables inner
    Fc.ExUnpack _ binder package body -> freeVariables package <> Set.delete (Fc.binderName binder) (freeVariables body)
    Fc.ExForeignCall _ _ arguments -> foldMap freeVariables arguments

freeAltVariables :: Fc.Alt -> Set Fc.Name
freeAltVariables alternative =
  freeVariables (Fc.altRhs alternative)
    `Set.difference` Set.fromList (map Fc.binderName (Fc.altBinders alternative))

-- | The layout of a value an expression places: one that is bound, stored
-- in a node, scrutinised, or passed as an argument.
expressionRuntimeRep :: LowerEnv -> Fc.Expr -> LowerM GrinRep
expressionRuntimeRep env expression =
  case expression of
    Fc.ExLit literal _ -> literalRep env literal
    _ -> expressionType env expression >>= liftEither . runtimeRep env

-- | What an expression in result position produces: the body of a function,
-- or the call that a body may be. A representation that is still a type
-- variable is a result the function forwards; see 'GrinResultRep'.
expressionResultRep :: LowerEnv -> Fc.Expr -> LowerM GrinResultRep
expressionResultRep env expression =
  case expression of
    Fc.ExLit literal _ -> ResultRep <$> literalRep env literal
    _ -> expressionType env expression >>= liftEither . typeResultRep env

expressionType :: LowerEnv -> Fc.Expr -> LowerM Fc.Type
expressionType env expression =
  case TypeOf.exprTypeWith (lowerTypeSubstitution env) (lowerTypes env) expression of
    Just ty -> pure ty
    Nothing -> throwLower "GRIN cannot determine the checked FC expression type"

-- | The layout of a value of a type. A representation that is still a type
-- variable has no layout, and a value of such a type is never placed: the
-- FC lint rejects the binder, and this refuses the rest.
runtimeRep :: LowerEnv -> Fc.Type -> Either String GrinRep
runtimeRep env sourceType = typeRuntimeRep env sourceType >>= convertRep env

-- | What a function with a result of a type produces where it returns. A
-- representation that contains a type variable, also inside a tuple or a
-- sum, has no fixed layout. Thus, the function forwards the result.
typeResultRep :: LowerEnv -> Fc.Type -> Either String GrinResultRep
typeResultRep env sourceType = do
  representation <- typeRuntimeRep env sourceType
  if repHasVariable env representation
    then Right ResultForwarded
    else ResultRep <$> convertRep env representation

-- | Whether a runtime representation contains a type variable. This reads
-- the same structure as 'convertRep'.
repHasVariable :: LowerEnv -> Fc.Type -> Bool
repHasVariable env sourceRep =
  case reduce env sourceRep of
    Fc.TyVar _ -> True
    Fc.TyApp (Fc.TyCon name) fields
      | Fc.nameText name `elem` ["TupleRep", "SumRep"] -> listHasVariable fields
    _ -> False
  where
    listHasVariable list =
      case reduce env list of
        Fc.TyVar _ -> True
        Fc.TyApp (Fc.TyApp (Fc.TyApp (Fc.TyCon name) _) item) rest
          | Fc.nameText name == ":" -> repHasVariable env item || listHasVariable rest
        _ -> False

typeRuntimeRep :: LowerEnv -> Fc.Type -> Either String Fc.Type
typeRuntimeRep env sourceType =
  maybe
    (Left ("GRIN cannot find a runtime representation for type: " <> show appliedType))
    pure
    (TypeOf.repOf (lowerTypes env) appliedType)
  where
    appliedType = applySubstitution env sourceType

runtimeComponents :: LowerEnv -> Fc.Type -> Either String [GrinRep]
runtimeComponents env sourceType = runtimeRepComponents <$> runtimeRep env sourceType

convertRep :: LowerEnv -> Fc.Type -> Either String GrinRep
convertRep env sourceRep =
  case reduce env sourceRep of
    Fc.TyVar name -> Left ("GRIN does not support a variable runtime representation: " <> show name)
    Fc.TyCon name -> simpleRep (Fc.nameText name)
    Fc.TyApp (Fc.TyCon name) levity
      | Fc.nameText name == "BoxedRep" -> BoxedRep <$> convertLevity levity
    Fc.TyApp (Fc.TyCon name) fields
      | Fc.nameText name == "TupleRep" -> TupleRep <$> convertRepList env fields
      | Fc.nameText name == "SumRep" -> SumRep <$> convertRepList env fields
    Fc.TyApp (Fc.TyApp (Fc.TyCon name) count) element
      | Fc.nameText name == "VecRep" -> VecRep <$> readNamed "vector count" count <*> readNamed "vector element" element
    other -> Left ("GRIN does not support runtime representation: " <> show other)

simpleRep :: Text -> Either String GrinRep
simpleRep name =
  case name of
    "LiftedRep" -> pure liftedGrinRep
    "UnliftedRep" -> pure (BoxedRep Unlifted)
    "IntRep" -> pure IntRep
    "Int8Rep" -> pure Int8Rep
    "Int16Rep" -> pure Int16Rep
    "Int32Rep" -> pure Int32Rep
    "Int64Rep" -> pure Int64Rep
    "WordRep" -> pure WordRep
    "Word8Rep" -> pure Word8Rep
    "Word16Rep" -> pure Word16Rep
    "Word32Rep" -> pure Word32Rep
    "Word64Rep" -> pure Word64Rep
    "AddrRep" -> pure AddrRep
    "FloatRep" -> pure FloatRep
    "DoubleRep" -> pure DoubleRep
    _ -> Left ("GRIN does not know runtime representation: " <> T.unpack name)

convertLevity :: Fc.Type -> Either String GrinLevity
convertLevity levity =
  case levity of
    Fc.TyCon name
      | Fc.nameText name == "Lifted" -> pure Lifted
      | Fc.nameText name == "Unlifted" -> pure Unlifted
    _ -> Left ("GRIN does not support levity: " <> show levity)

convertRepList :: LowerEnv -> Fc.Type -> Either String [GrinRep]
convertRepList env list =
  case reduce env list of
    Fc.TyApp (Fc.TyCon name) _
      | Fc.nameText name == "[]" -> pure []
    Fc.TyApp (Fc.TyApp (Fc.TyApp (Fc.TyCon name) _) item) rest
      | Fc.nameText name == ":" -> (:) <$> convertRep env item <*> convertRepList env rest
    other -> Left ("GRIN does not support this runtime representation list: " <> show other)

readNamed :: (Read value) => String -> Fc.Type -> Either String value
readNamed label ty =
  case ty of
    Fc.TyCon name ->
      maybe (Left ("GRIN does not know " <> label <> ": " <> T.unpack (Fc.nameText name))) pure (readMaybe (T.unpack (Fc.nameText name)))
    _ -> Left ("GRIN does not support " <> label <> ": " <> show ty)

literalRep :: LowerEnv -> Fc.Literal -> LowerM GrinRep
literalRep env literal =
  case literal of
    Fc.LitInt representation _ -> liftEither (convertRep env representation)
    Fc.LitChar representation _ -> liftEither (convertRep env representation)
    Fc.LitAddr {} -> pure AddrRep

lowerLiteral :: LowerEnv -> Fc.Literal -> LowerM GrinLiteral
lowerLiteral env literal =
  case literal of
    Fc.LitInt representation value -> GrinLitInt <$> liftEither (convertRep env representation) <*> pure value
    Fc.LitChar representation value -> GrinLitChar <$> liftEither (convertRep env representation) <*> pure value
    Fc.LitAddr _ value -> pure (GrinLitAddr value)

lowerForeignCall :: Fc.Name -> Fc.CCallSpec -> GrinForeignCall
lowerForeignCall name specification =
  GrinForeignCall
    { grinForeignCallName = stableGlobalName name,
      grinForeignCallSymbol = Fc.ccallSymbol specification,
      grinForeignCallTarget = case Fc.ccallTarget specification of
        Fc.CCallWrapper -> GrinForeignWrapper signature
        Fc.CCallFunction -> if unsafe then GrinForeignUnsafeFunction else GrinForeignFunction
        Fc.CCallDynamic -> if unsafe then GrinForeignUnsafeDynamic else GrinForeignDynamic
        Fc.CCallAddress -> GrinForeignAddress
        Fc.CCallFunctionAddress -> GrinForeignFunctionAddress signature
        Fc.CCallExport -> GrinForeignExport,
      grinForeignCallSignature = case Fc.ccallTarget specification of
        -- The call takes no argument and gives the address.
        Fc.CCallFunctionAddress -> GrinForeignSignature [] GrinForeignAddr GrinForeignPure
        _ -> signature
    }
  where
    unsafe = Fc.ccallSafety specification == Fc.ForeignUnsafe
    signature =
      GrinForeignSignature
        { grinForeignArgumentTypes = map lowerForeignType (Fc.ccallArgumentTypes specification),
          grinForeignResultType = lowerForeignType (Fc.ccallResultType specification),
          grinForeignEffect = case Fc.ccallEffect specification of
            Fc.ForeignPure -> GrinForeignPure
            Fc.ForeignRealWorld -> GrinForeignRealWorld
        }

lowerForeignType :: Fc.CAbiType -> GrinForeignType
lowerForeignType foreignType =
  case foreignType of
    Fc.CAbiInt -> GrinForeignInt
    Fc.CAbiInt8 -> GrinForeignInt8
    Fc.CAbiInt16 -> GrinForeignInt16
    Fc.CAbiInt32 -> GrinForeignInt32
    Fc.CAbiInt64 -> GrinForeignInt64
    Fc.CAbiWord -> GrinForeignWord
    Fc.CAbiWord8 -> GrinForeignWord8
    Fc.CAbiWord16 -> GrinForeignWord16
    Fc.CAbiWord32 -> GrinForeignWord32
    Fc.CAbiWord64 -> GrinForeignWord64
    Fc.CAbiFloat -> GrinForeignFloat
    Fc.CAbiDouble -> GrinForeignDouble
    Fc.CAbiAddr -> GrinForeignAddr
    Fc.CAbiHeapObject -> GrinForeignHeapObject
    Fc.CAbiVoid -> GrinForeignVoid

splitFunctionType :: Fc.Type -> Either String ([Fc.Type], Fc.Type)
splitFunctionType sourceType =
  case sourceType of
    Fc.TyForAll _ body -> splitFunctionType body
    Fc.TyFun _ _ argument result -> do
      (arguments, finalResult) <- splitFunctionType result
      pure (argument : arguments, finalResult)
    _ -> pure ([], sourceType)

splitOperationalFunctionType :: LowerEnv -> [Fc.AxiomDecl] -> Fc.Type -> LowerM ([Fc.Type], Fc.Type)
splitOperationalFunctionType env axioms sourceType =
  case reduce env sourceType of
    Fc.TyForAll binder body -> splitOperationalFunctionType (extendTypeBinder env binder) axioms body
    Fc.TyFun _ _ argument result -> do
      (arguments, finalResult) <- splitOperationalFunctionType env axioms result
      pure (argument : arguments, finalResult)
    other ->
      let unwrapped = applyForeignAxioms env axioms other
       in if TypeOf.typesEqual (lowerTypes env) other unwrapped
            then pure ([], other)
            else splitOperationalFunctionType env axioms unwrapped

-- | Split a fixed number of arrows off an instantiated type. A newtype
-- around a function, such as @IO@, unwraps through its axiom.
splitOperationalArrows :: LowerEnv -> [Fc.AxiomDecl] -> Int -> Fc.Type -> LowerM ([Fc.Type], Fc.Type)
splitOperationalArrows env axioms count sourceType
  | count <= 0 = pure ([], sourceType)
  | otherwise =
      case reduce env sourceType of
        Fc.TyFun _ _ argument result -> do
          (arguments, finalResult) <- splitOperationalArrows env axioms (count - 1) result
          pure (argument : arguments, finalResult)
        other ->
          let unwrapped = applyForeignAxioms env axioms other
           in if TypeOf.typesEqual (lowerTypes env) other unwrapped
                then throwLower ("GRIN foreign call type has too few arrows: " <> show sourceType)
                else splitOperationalArrows env axioms count unwrapped

applyForeignAxioms :: LowerEnv -> [Fc.AxiomDecl] -> Fc.Type -> Fc.Type
applyForeignAxioms env axioms = go Set.empty
  where
    go visited sourceType
      | sourceType `Set.member` visited = sourceType
      | otherwise =
          case listToMaybe (mapMaybe (\axiom -> TypeOf.applyRepresentationalAxiom (lowerTypes env) axiom sourceType) axioms) of
            Just target -> go (Set.insert sourceType visited) target
            Nothing -> sourceType

splitForAlls :: Fc.Type -> ([Fc.Binder], Fc.Type)
splitForAlls sourceType =
  case sourceType of
    Fc.TyForAll binder body ->
      let (binders, result) = splitForAlls body
       in (binder : binders, result)
    _ -> ([], sourceType)

constructorArgumentTypes :: Fc.Type -> Either String [Fc.Type]
constructorArgumentTypes sourceType = fst <$> splitFunctionType sourceType

constructorResultType :: Fc.Type -> Either String Fc.Type
constructorResultType sourceType = snd <$> splitFunctionType sourceType

globalNameTable :: TypeOf.TypeEnv -> Map Fc.Name Text
globalNameTable types =
  Map.fromList
    [ (name, stableGlobalName name)
    | name <- Map.keys (TypeOf.teHeaders types),
      Fc.nameSort name `elem` [Fc.SortValue, Fc.SortDataConstructor]
    ]

-- | The index of each constructor in its data declaration. The type
-- environment has the constructors of each data type that the program
-- declares or imports, in declaration order.
constructorIndexTable :: TypeOf.TypeEnv -> Map Fc.Name Int
constructorIndexTable types =
  Map.fromList
    [ (constructor, index)
    | constructors <- Map.elems (TypeOf.teDataCons types),
      (index, constructor) <- zip [0 ..] constructors
    ]

-- | The case alternative of one constructor.
dataAlt :: LowerEnv -> Fc.Name -> LowerM GrinAltCon
dataAlt env name =
  case Map.lookup name (lowerConstructorIndices env) of
    Just index -> pure (GrinDataAlt (constructorTag name) index)
    Nothing -> throwLower ("GRIN does not know the data declaration of the constructor " <> show name)

constructorArityTable :: TypeOf.TypeEnv -> Map Fc.Name Int
constructorArityTable types =
  Map.mapMaybeWithKey constructorArity (TypeOf.teHeaders types)
  where
    constructorArity name sourceType
      | Fc.nameSort name == Fc.SortDataConstructor =
          either (const Nothing) (Just . length) (constructorArgumentTypes sourceType)
      | otherwise = Nothing

-- | Name the entry function of every top-level function before any code is
-- lowered, so that a call of one compiles to a direct call and a suspension
-- of one to a plain thunk node.
--
-- A private function that the program uses only in saturated direct calls
-- can get value parameters, as a local function does. No other module can
-- name it, and no closure of it exists, so each entry comes from a call
-- that gives a value to each value parameter. Here a parameter is a value
-- parameter only when each call already has a value for it, so that no
-- call evaluates an argument that the function did not evaluate before.
-- See 'valueParameters' and 'settledCallParameters'.
localFunctionTable :: LowerEnv -> Fc.Program -> LowerM (Map Fc.Name LocalFunction)
localFunctionTable env program = do
  shaped <-
    sequence
      [ withLowerContext ("value " <> show (Fc.valName declaration)) $ do
          shape <- closureShape env (Fc.valBody declaration)
          -- A function of the shape of its public entry is that entry.
          entry <- case Map.lookup (Fc.valName declaration) (lowerPublicEntries env) of
            Just public
              | publicEntryLayouts public == closureLayouts shape,
                publicEntryResultRep public == closureResultRep shape ->
                  pure (publicEntryName public)
            _ -> withCurrentValue (Fc.valName declaration) (freshFunction "")
          let public = Fc.valVis declaration == Fc.Pub
              flags
                | public || Set.member (Fc.valName declaration) unsaturated = map (const False) (closureLayouts shape)
                | otherwise = valueParametersWith pathStrictVariables env (Fc.valBody declaration) shape
          pure (declaration, LocalFunction entry (closureLayouts shape) (closureResultRep shape) public [] flags)
      | Fc.DeclVal declaration <- Fc.programDecls program,
        isFunctionExpression (Fc.valBody declaration)
      ]
  let candidates =
        Map.fromList
          [ (Fc.valName declaration, (parameterNames declaration, localFunctionValueParameters function))
          | (declaration, function) <- shaped,
            or (localFunctionValueParameters function)
          ]
      settled = settledCallParameters env [declaration | Fc.DeclVal declaration <- Fc.programDecls program] candidates
  pure
    ( Map.fromList
        [ (Fc.valName declaration, function {localFunctionValueParameters = Map.findWithDefault (localFunctionValueParameters function) (Fc.valName declaration) settled})
        | (declaration, function) <- shaped
        ]
    )
  where
    parameterNames declaration = let (_, binders, _) = collectLambdas env (Fc.valBody declaration) in map Fc.binderName binders
    arities =
      Map.fromList
        [ (Fc.valName declaration, functionArity (Fc.valBody declaration))
        | Fc.DeclVal declaration <- Fc.programDecls program,
          Fc.valVis declaration /= Fc.Pub,
          isFunctionExpression (Fc.valBody declaration)
        ]
    unsaturated = Set.unions [unsaturatedUses arities (Fc.valBody declaration) | Fc.DeclVal declaration <- Fc.programDecls program]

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

defaultRuntimeReps :: LowerEnv -> [Fc.Binder] -> LowerEnv
defaultRuntimeReps = foldl defaultOne
  where
    defaultOne env binder =
      case reduce env (Fc.binderType binder) of
        Fc.TyCon name
          | Fc.nameText name == "RuntimeRep" ->
              env
                { lowerTypeSubstitution =
                    Map.insert
                      (Fc.binderName binder)
                      (Fc.TyCon (Wired.liftedRepName (TypeOf.tePrimPackage (lowerTypes env))))
                      (lowerTypeSubstitution env)
                }
        _ -> env

extendTermBinder :: Fc.Binder -> LowerEnv -> LowerEnv
extendTermBinder binder env = env {lowerTypes = TypeOf.extendBinder (lowerTypes env) binder}

bindLocal :: LowerEnv -> Fc.Binder -> [GrinVar] -> LowerEnv
bindLocal env binder variables =
  (extendTermBinder binder env)
    { lowerLocals = Map.insert (Fc.binderName binder) variables (lowerLocals env)
    }

freshVarsForBinder :: LowerEnv -> Fc.Binder -> LowerM [GrinVar]
freshVarsForBinder env binder = freshVarsForType env (Fc.nameText (Fc.binderName binder), applySubstitution env (Fc.binderType binder))

freshVarsForType :: LowerEnv -> (Text, Fc.Type) -> LowerM [GrinVar]
freshVarsForType env (hint, sourceType) = liftEither (runtimeRep env sourceType) >>= freshVars hint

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

-- | Claim a name that another unit spells too, so it must not get a number.
claimExactFunctionName :: FunctionName -> LowerM ()
claimExactFunctionName name = do
  names <- gets lowerUsedFunctions
  case claimFunctionName (unFunctionName name) names of
    (claimed, names')
      | claimed == name -> modify' (\state -> state {lowerUsedFunctions = names'})
      | otherwise -> throwLower ("GRIN function name is in use: " <> show name)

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
