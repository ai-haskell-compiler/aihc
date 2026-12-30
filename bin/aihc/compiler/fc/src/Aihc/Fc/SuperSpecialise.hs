{-# LANGUAGE OverloadedStrings #-}

-- | Bounded specialization on dictionary and function identities.
module Aihc.Fc.SuperSpecialise (SuperReport (..), superSpecialiseProgram) where

import Aihc.Fc.Name
import Aihc.Fc.Simplify (collectSpine, maxLocalUnique)
import Aihc.Fc.Subst (freshenExprFrom, substExpr, substTypeExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyProgram)
import Aihc.Fc.TypeOf (substType)
import Aihc.Tc.Types (Unique (..))
import Control.Monad.Trans.State.Strict (State, get, modify', runState)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

data SuperReport = SuperReport
  { superCopies :: !Int,
    superCalls :: !Int,
    superLimits :: !Int
  }
  deriving (Eq, Show)

type Arg = Either Type Expr

type Key = (Name, [Maybe Arg])

type Definitions = Map Name Bind

-- | A region owns its copies. Local copies cannot escape their lexical scope.
data Region = Region
  { regionScope :: !(Set Name),
    regionLocal :: !Bool,
    regionCache :: !(Map Key Name),
    regionCopies :: ![Bind]
  }

data Supply = Supply
  { -- | The module that the top-level copies belong to.
    homeModule :: !Home,
    -- | The names of the top-level values of the input. An earlier run of
    -- the pass can leave a copy whose name has the number that this run
    -- gives next. See 'request'.
    topNames :: !(Set Name),
    nextUnique :: !Int,
    remainingNodes :: !Int,
    copyCounts :: !(MonoidMap Name (Sum Int)),
    -- | The functions whose copies the pass walks now. See 'request'.
    activeCopies :: !(Set Name),
    -- | The nesting depth of each local copy. See 'localCopyDepthLimit'.
    copyDepths :: !(Map Name Int),
    -- | The @INLINE@ pragma of each top-level value that has one, and of
    -- each top-level copy of such a value. See 'copyPragma'.
    inlinePragmas :: !(Map Name InlineSpec),
    currentRegion :: !Region,
    report :: !SuperReport,
    -- | The original of each top-level copy. A copy has the location of
    -- its original.
    copyOrigins :: !(Map Name Name)
  }

type SpecM = State Supply

-- | The node budget is the input size, between 256 and 100000 nodes. No
-- copy is larger than 'copySizeLimit'.
-- Each original function permits at most sixteen copies across all regions.
superSpecialiseProgram :: Home -> Program -> (Program, SuperReport)
superSpecialiseProgram home program =
  let (supply, declarations) = List.mapAccumL freshDeclaration (maxLocalUnique program + 1) (programDecls program)
      protected = foldMap ruleNames declarations
      definitions = Map.fromList [(valName val, Bind (Binder (valName val) (valType val)) (valBody val)) | DeclVal val <- declarations, eligible protected val]
      size = sum [nodes (valBody val) | DeclVal val <- declarations]
      pragmas = Map.fromList [(valName val, valInline val) | DeclVal val <- declarations, InlineAlways _ <- [valInline val]]
      initial = Supply home (Set.fromList [valName val | DeclVal val <- declarations]) supply (min 100000 (max 256 size)) MonoidMap.empty Set.empty Map.empty pragmas (Region Set.empty False Map.empty []) (SuperReport 0 0 0) Map.empty
      (rewritten, final) = runState (mapM (onDecl definitions) declarations) initial
      copies = [DeclVal (ValDecl Private (binderName binder) (binderType binder) body (copyPragma (inlinePragmas final) (binderName binder))) | Bind binder body <- reverse (regionCopies (currentRegion final))]
   in (tidyProgram program {programDecls = rewritten <> copies, programLocations = inheritLocations (copyOrigins final) (programLocations program)}, report final)
  where
    -- Distinct lexical functions need distinct cache identities during this pass.
    freshDeclaration supply (DeclVal val) =
      let (body, next) = freshenExprFrom supply (valBody val)
       in (next, DeclVal val {valBody = body})
    freshDeclaration supply decl = (supply, decl)
    onDecl definitions decl = case decl of
      -- An INLINE body is a template. A larger body stops the inliner at
      -- its calls, and each copy is specialised where it lands.
      DeclVal val | InlineAlways _ <- valInline val -> pure decl
      DeclVal val -> do
        body <- walk definitions Set.empty (valBody val)
        pure (DeclVal val {valBody = body})
      _ -> pure decl
    ruleNames (DeclRule rule) = exprFreeNames (ruleLhs rule) <> exprFreeNames (ruleRhs rule)
    ruleNames _ = Set.empty
    eligible protected val =
      Set.notMember (valName val) protected
        && case valInline val of
          InlineDefault -> True
          InlineAlways AlwaysActive -> True
          InlineWhenUseful AlwaysActive -> True
          _ -> False

-- | The pragma of a top-level copy. A copy of an @INLINE@ value is an
-- @INLINE@ value, as a specialisation is in GHC. The pragma asks for a
-- copy of the body at each call, and a known dictionary does not change
-- that. Without the pragma, the worker/wrapper pass splits the copy, and
-- a worker above the callee limit stays a call. @GHC.Arr.!@ at @Int@ was
-- such a copy: each index of an array was a call with a return frame.
copyPragma :: Map Name InlineSpec -> Name -> InlineSpec
copyPragma = flip (Map.findWithDefault InlineDefault)

walk :: Definitions -> Set Name -> Expr -> SpecM Expr
walk definitions scope expression = case expression of
  ExVar {} -> pure expression
  ExLit {} -> pure expression
  ExCoercion {} -> pure expression
  ExApp {} -> application
  ExTyApp {} -> application
  ExLam binder body -> ExLam binder <$> walk definitions (bindScope binder scope) body
  ExTyLam binder body -> ExTyLam binder <$> walk definitions (bindScope binder scope) body
  ExLet binding body -> do
    rhs <- walk definitions scope (bindRhs binding)
    body' <- walk (addDefinition binding definitions) (bindScope (bindBinder binding) scope) body
    pure (ExLet binding {bindRhs = rhs} body')
  -- The package is not a definition, thus the pass makes no copy for it.
  ExUnpack typeBinder binder package body -> do
    package' <- walk definitions scope package
    body' <- walk definitions (bindScope binder (bindScope typeBinder scope)) body
    pure (ExUnpack typeBinder binder package' body')
  ExRec bindings body -> do
    let innerDefinitions = List.foldl' (flip addDefinition) definitions bindings
        innerScope = scope <> Set.fromList (map (binderName . bindBinder) bindings)
    bindings' <- mapM (\binding -> do rhs <- walk innerDefinitions innerScope (bindRhs binding); pure binding {bindRhs = rhs}) bindings
    body' <- walk innerDefinitions innerScope body
    pure (ExRec bindings' body')
  ExCase scrutinee binder alternatives -> do
    scrutinee' <- walk definitions scope scrutinee
    let outer = scope <> foldMap (Set.singleton . binderName) binder
    alternatives' <- mapM (\alt -> do rhs <- walk definitions (outer <> Set.fromList (map binderName (altTypeBinders alt <> altBinders alt))) (altRhs alt); pure alt {altRhs = rhs}) alternatives
    pure (ExCase scrutinee' binder alternatives')
  ExAbsurd scrutinee ty -> (`ExAbsurd` ty) <$> walk definitions scope scrutinee
  ExCast body coercion -> (`ExCast` coercion) <$> walk definitions scope body
  ExPack package witness payload -> ExPack package witness <$> walk definitions scope payload
  ExForeignCall call types arguments -> ExForeignCall call types <$> mapM (walk definitions scope) arguments
  where
    application = do
      let (function, arguments) = collectSpine expression
      function' <- walk definitions scope function
      arguments' <- mapM (either (pure . Left) (fmap Right . walk definitions scope)) arguments
      case function' of
        ExVar name | Just binding <- Map.lookup name definitions -> do
          template <- freshTemplate binding
          (lets, named) <- nameArguments definitions (bindRhs template) arguments'
          call <- specializeCall (List.foldl' (flip addDefinition) definitions lets) (scope <> Set.fromList (map (binderName . bindBinder) lets)) template named
          -- An unchanged call keeps its arguments in place. A named
          -- argument hides a lambda from the inliner at this call.
          pure $
            if call == rebuild function' named
              then rebuild function' arguments'
              else foldr ExLet call lets
        _ -> pure (rebuild function' arguments')

-- | Name an argument once. A local copy can then capture its shared reference.
nameArguments :: Definitions -> Expr -> [Arg] -> SpecM ([Bind], [Arg])
nameArguments definitions (ExTyLam binder body) (Left ty : rest) = do
  (lets, arguments) <- nameArguments definitions (substTypeExpr (Map.singleton (binderName binder) ty) body) rest
  pure (lets, Left ty : arguments)
nameArguments definitions (ExLam binder body) (Right value : rest) = do
  (lets, arguments) <- nameArguments definitions body rest
  if (functionType (binderType binder) || (dictionaryType (binderType binder) && knownValue definitions value)) && staticExpression value
    then do
      state <- get
      let name = (binderName binder) {nameText = "$sf", nameOrigin = OriginLocal (Unique (nextUnique state))}
      modify' (\s -> s {nextUnique = nextUnique s + 1})
      pure (Bind (Binder name (binderType binder)) value : lets, Right (ExVar name) : arguments)
    else pure (lets, Right value : arguments)
  where
    staticExpression ExLam {} = True
    staticExpression ExTyLam {} = True
    staticExpression value' = case collectSpine value' of
      (ExVar name, arguments') -> not (null arguments') && (not (localName name) || Map.member name definitions)
      _ -> False
nameArguments _ _ arguments = pure ([], arguments)

addDefinition :: Bind -> Definitions -> Definitions
addDefinition binding = Map.insert (binderName (bindBinder binding)) binding

bindScope :: Binder -> Set Name -> Set Name
bindScope = Set.insert . binderName

-- | Freshen both the signature and the body before any substitution.
-- Tidy permits the same local name in different functions.
freshTemplate :: Bind -> SpecM Bind
freshTemplate binding = do
  state <- get
  let (expression, supply) = freshenExprFrom (nextUnique state) (ExLet binding (ExVar (binderName (bindBinder binding))))
  modify' (\s -> s {nextUnique = supply})
  case expression of
    ExLet copy _ -> pure copy {bindBinder = (bindBinder copy) {binderName = binderName (bindBinder binding)}}
    _ -> pure binding

specializeCall :: Definitions -> Set Name -> Bind -> [Arg] -> SpecM Expr
-- Dictionary producers retain their shared identities for later consumer specialization.
specializeCall _ _ binding arguments
  | dictionaryResult (binderType (bindBinder binding)) = pure (rebuild (ExVar (binderName (bindBinder binding))) arguments)
specializeCall definitions scope binding arguments =
  case selection definitions scope (bindRhs binding) arguments of
    Just choices -> do
      state <- get
      let region = currentRegion state
          required = Set.filter localName (Set.insert name (foldMap (maybe Set.empty argNames) choices))
      if required `Set.isSubsetOf` regionScope region
        then request definitions binding choices arguments
        else
          if regionLocal region
            then pure original
            else do
              -- The call site contains every captured name, including existential types.
              modify' (\s -> s {currentRegion = Region scope True Map.empty []})
              call <- request definitions binding choices arguments
              local <- currentRegion <$> get
              modify' (\s -> s {currentRegion = region})
              pure $ case reverse (regionCopies local) of
                [] -> call
                copies -> bindCopies copies call
    Nothing -> pure original
  where
    name = binderName (bindBinder binding)
    original = rebuild (ExVar name) arguments

-- | Reserve the copy before its body. Recursive requests then reuse its name.
--
-- A request for a function whose copy the pass walks now, with a different
-- key, makes no copy. Such a request comes from polymorphic recursion, for
-- example a fold over a finger tree that gives @node f@ to its recursive
-- call. Each copy then requests a copy for a larger argument, @node (node
-- f)@, until a limit stops the chain. The copies only unroll the
-- recursion, and the growing inliner expands their nested functions.
request :: Definitions -> Bind -> [Maybe Arg] -> [Arg] -> SpecM Expr
request definitions binding choices arguments = do
  state <- get
  let name = binderName (bindBinder binding)
      key = (name, choices)
      region = currentRegion state
      cost = nodes (bindRhs binding)
      original = rebuild (ExVar name) arguments
      call copy = rebuild (ExVar copy) ([argument | (choice, argument) <- zip choices arguments, isNothing choice] <> drop (length choices) arguments)
      depth = 1 + maximum (0 : [found | reached <- Set.toList (foldMap (either (const Set.empty) (argumentNames definitions)) arguments), Just found <- [Map.lookup reached (copyDepths state)]])
      depths copy
        | regionLocal region = Map.insert copy depth (copyDepths state)
        | otherwise = copyDepths state
      pragmas copy
        | not (regionLocal region), Just pragma <- Map.lookup name (inlinePragmas state) = Map.insert copy pragma (inlinePragmas state)
        | otherwise = inlinePragmas state
  case Map.lookup key (regionCache region) of
    Just copy -> do
      countCall
      pure (call copy)
    Nothing
      | Set.member name (activeCopies state) -> pure original
      | MonoidMap.get name (copyCounts state) >= 16 || cost > min copySizeLimit (remainingNodes state) || (regionLocal region && depth > localCopyDepthLimit) -> do
          modify' (\s -> s {report = (report s) {superLimits = superLimits (report s) + 1}})
          pure original
      | Just ty <- specializeType choices (binderType (bindBinder binding)) -> do
          let topCopy number = derivedTopName (homeModule state) name ("$ss" <> nameText name <> T.pack (show number))
              -- The name of a top-level copy holds its number. The pass can
              -- run two times, and the numbers of the second run can start
              -- below the numbers of the first run. Thus, a number whose
              -- name a top-level value has is not free.
              unique
                | regionLocal region = nextUnique state
                | otherwise = until (\number -> Set.notMember (topCopy number) (topNames state)) (+ 1) (nextUnique state)
              copy
                | regionLocal region = name {nameText = "$ss" <> nameText name <> T.pack (show unique), nameOrigin = OriginLocal (Unique unique)}
                | otherwise = topCopy unique
              body = specializeBody choices (bindRhs binding)
              (freshBody, supply) = freshenExprFrom (unique + 1) body
          modify' (\s -> s {nextUnique = supply, remainingNodes = remainingNodes s - cost, copyCounts = MonoidMap.adjust (+ 1) name (copyCounts s), activeCopies = Set.insert name (activeCopies s), copyDepths = depths copy, inlinePragmas = pragmas copy, currentRegion = region {regionCache = Map.insert key copy (regionCache region)}, report = (report s) {superCopies = superCopies (report s) + 1}, copyOrigins = if regionLocal region then copyOrigins s else Map.insert copy name (copyOrigins s)})
          rewritten <- walk definitions (regionScope region) freshBody
          modify' (\s -> s {activeCopies = Set.delete name (activeCopies s)})
          modify' (\s -> s {currentRegion = (currentRegion s) {regionCopies = Bind (Binder copy ty) rewritten : regionCopies (currentRegion s)}})
          countCall
          pure (call copy)
      | otherwise -> pure original

-- | The size of the largest function that the pass copies.
--
-- One budget serves the complete program, and the pass walks the libraries
-- before the program. A few large copies can thus use the budget before the
-- walk comes to the calls of the program. In the vector scene of
-- @Rasterific@, two copies for one call each had 10,254 and 17,090 nodes,
-- and @renderDrawing@ with 61 nodes got no copy. The limit permits the
-- sorts of @vector-algorithms@, which have 1,841 nodes.
copySizeLimit :: Int
copySizeLimit = 2000

-- | The deepest nesting of local copies that the pass makes.
--
-- A local copy stays at its call site. In code in continuation-passing
-- style, the argument of a call holds the next call, so each call can get
-- its own copy inside the argument of the call before it. A derived
-- 'Read' instance of a record with sixteen fields gave sixteen nested
-- recursive copies of @bindReadResults@. The demand pass finds the
-- strictness of a local recursive group again for each step of the
-- fixpoint of the group around it, so its cost grows exponentially with
-- this depth: it took more than a minute on "GHC.Stats". A copy whose
-- static arguments name a copy at the limit keeps the general function.
localCopyDepthLimit :: Int
localCopyDepthLimit = 4

-- | Each name that an argument mentions, bound or free. For a named
-- argument, see 'nameArguments', it is each name of the value it names.
argumentNames :: Definitions -> Expr -> Set Name
argumentNames definitions argument =
  case argument of
    ExVar name | Just binding <- Map.lookup name definitions -> Set.insert name (mentionedNames (bindRhs binding))
    _ -> mentionedNames argument

-- | Each value name that an expression mentions, bound or free.
mentionedNames :: Expr -> Set Name
mentionedNames expression = case expression of
  ExVar name -> Set.singleton name
  ExApp function argument -> mentionedNames function <> mentionedNames argument
  ExTyApp function _ -> mentionedNames function
  ExLam _ body -> mentionedNames body
  ExTyLam _ body -> mentionedNames body
  ExLet binding body -> mentionedNames (bindRhs binding) <> mentionedNames body
  ExRec bindings body -> foldMap (mentionedNames . bindRhs) bindings <> mentionedNames body
  ExCase scrutinee _ alternatives -> mentionedNames scrutinee <> foldMap (mentionedNames . altRhs) alternatives
  ExAbsurd scrutinee _ -> mentionedNames scrutinee
  ExCast body _ -> mentionedNames body
  ExPack _ _ payload -> mentionedNames payload
  ExUnpack _ _ package body -> mentionedNames package <> mentionedNames body
  ExForeignCall _ _ arguments -> foldMap mentionedNames arguments
  _ -> Set.empty

countCall :: SpecM ()
countCall = modify' (\s -> s {report = (report s) {superCalls = superCalls (report s) + 1}})

-- | Type-only copies have no runtime benefit. Require a static value argument.
-- Only references and type applications are substituted, so shared thunks stay shared.
selection :: Definitions -> Set Name -> Expr -> [Arg] -> Maybe [Maybe Arg]
selection definitions scope body arguments =
  let choices = List.dropWhileEnd isNothing (choose body arguments)
   in if any staticValue choices && sum (map (maybe 0 argumentNodes) choices) <= 256 then Just choices else Nothing
  where
    choose (ExTyLam binder inner) (Left ty : rest)
      | namesInScope (typeNames ty) = Just (Left ty) : choose (substTypeExpr (Map.singleton (binderName binder) ty) inner) rest
      | otherwise = Nothing : choose inner rest
    choose (ExLam binder inner) (Right value : rest) =
      let known = ((dictionaryType (binderType binder) && knownValue definitions value) || functionType (binderType binder)) && knownReference value
       in (if known || closedCoercion value then Just (Right value) else Nothing) : choose inner rest
    choose _ _ = []
    staticValue (Just (Right _)) = True
    staticValue _ = False
    namesInScope = all (\name -> not (localName name) || Set.member name scope)
    -- A coercion argument without a coercion variable is static. A copy on
    -- it makes each cast by the coercion parameter reflexive, and then a
    -- dictionary that the cast hid gives its methods. For example, a
    -- 'Storable (PixelBaseComponent px)' that an equality with 'Word8' gives.
    closedCoercion (ExCoercion coercion) = Set.null (coercionVariables coercion) && namesInScope (coercionTypeNames coercion)
    closedCoercion _ = False
    knownReference (ExVar name) = not (localName name) || Map.member name definitions
    knownReference (ExTyApp inner ty) = knownReference inner && namesInScope (typeNames ty)
    knownReference _ = False

specializeBody :: [Maybe Arg] -> Expr -> Expr
specializeBody (choice : rest) expression = case (choice, expression) of
  (Just (Left ty), ExTyLam binder body) -> specializeBody rest (substTypeExpr (Map.singleton (binderName binder) ty) body)
  (Just (Right value), ExLam binder body) -> specializeBody rest (substExpr (Map.singleton (binderName binder) value) body)
  (Nothing, ExTyLam binder body) -> ExTyLam binder (specializeBody rest body)
  (Nothing, ExLam binder body) -> ExLam binder (specializeBody rest body)
  _ -> expression
specializeBody [] expression = expression

specializeType :: [Maybe Arg] -> Type -> Maybe Type
specializeType (choice : rest) ty = case (choice, ty) of
  (Just (Left argument), TyForAll binder body) -> specializeType rest (substType (binderName binder) argument body)
  (Just (Right _), TyFun _ _ _ result) -> specializeType rest result
  (Nothing, TyForAll binder body) -> TyForAll binder <$> specializeType rest body
  (Nothing, TyFun r1 r2 argument result) -> TyFun r1 r2 argument <$> specializeType rest result
  _ -> Nothing
specializeType [] ty = Just ty

rebuild :: Expr -> [Arg] -> Expr
rebuild = List.foldl' (\function -> either (ExTyApp function) (ExApp function))

localName :: Name -> Bool
localName name = case nameOrigin name of
  OriginLocal {} -> True
  OriginTop {} -> False

argNames :: Arg -> Set Name
argNames = either typeNames referenceNames
  where
    referenceNames (ExVar name) = Set.singleton name
    referenceNames (ExTyApp inner ty) = referenceNames inner <> typeNames ty
    referenceNames (ExCoercion coercion) = coercionTypeNames coercion
    referenceNames _ = Set.empty

-- | The coercion variables of a coercion.
coercionVariables :: Coercion -> Set Name
coercionVariables coercion = case coercion of
  CoVar name -> Set.singleton name
  CoForAll binder inner -> Set.delete (binderName binder) (coercionVariables inner)
  _ -> foldMap coercionVariables (coercionParts coercion)

-- | The type names that a coercion mentions.
coercionTypeNames :: Coercion -> Set Name
coercionTypeNames coercion = case coercion of
  CoVar _ -> Set.empty
  CoRefl ty -> typeNames ty
  CoAxiom _ types -> foldMap typeNames types
  CoForAll binder inner -> typeNames (binderType binder) <> Set.delete (binderName binder) (coercionTypeNames inner)
  _ -> foldMap coercionTypeNames (coercionParts coercion)

coercionParts :: Coercion -> [Coercion]
coercionParts coercion = case coercion of
  CoSym inner -> [inner]
  CoTrans left right -> [left, right]
  CoApp left right -> [left, right]
  CoFun left right -> [left, right]
  CoForAll _ inner -> [inner]
  CoNth _ inner -> [inner]
  CoLeft inner -> [inner]
  CoRight inner -> [inner]
  CoKind inner -> [inner]
  CoTyConApp _ arguments -> arguments
  _ -> []

typeNames :: Type -> Set Name
typeNames ty = case ty of
  TyVar name -> Set.singleton name
  TyApp function argument -> typeNames function <> typeNames argument
  TyFun r1 r2 argument result -> foldMap typeNames [r1, r2, argument, result]
  TyForAll binder body -> typeNames (binderType binder) <> Set.delete (binderName binder) (typeNames body)
  TyExists binder body -> typeNames (binderType binder) <> Set.delete (binderName binder) (typeNames body)
  TyEq left right -> typeNames left <> typeNames right
  _ -> Set.empty

dictionaryType :: Type -> Bool
dictionaryType (TyApp function _) = dictionaryType function
dictionaryType (TyCon name) = "$Dict$" `T.isPrefixOf` nameText name
dictionaryType _ = False

dictionaryResult :: Type -> Bool
dictionaryResult (TyForAll _ body) = dictionaryResult body
dictionaryResult (TyFun _ _ _ result) = dictionaryResult result
dictionaryResult ty = dictionaryType ty

functionType :: Type -> Bool
functionType TyFun {} = True
functionType (TyForAll _ body) = functionType body
functionType _ = False

-- | Count syntax nodes without recursive expansion or representation-dependent costs.
nodes :: Expr -> Int
nodes expression =
  1 + case expression of
    ExApp function argument -> nodes function + nodes argument
    ExTyApp function _ -> nodes function
    ExLam _ body -> nodes body
    ExTyLam _ body -> nodes body
    ExLet binding body -> nodes (bindRhs binding) + nodes body
    ExRec bindings body -> sum (map (nodes . bindRhs) bindings) + nodes body
    ExCase scrutinee _ alternatives -> nodes scrutinee + sum (fmap (nodes . altRhs) alternatives)
    ExAbsurd scrutinee _ -> nodes scrutinee
    ExCast body _ -> nodes body
    ExPack _ _ payload -> nodes payload
    ExUnpack _ _ package body -> nodes package + nodes body
    ExForeignCall _ _ arguments -> sum (map nodes arguments)
    _ -> 0

argumentNodes :: Arg -> Int
argumentNodes = either typeNodes referenceNodes
  where
    referenceNodes (ExTyApp inner ty) = referenceNodes inner + typeNodes ty
    referenceNodes _ = 1

typeNodes :: Type -> Int
typeNodes ty =
  1 + case ty of
    TyApp function argument -> typeNodes function + typeNodes argument
    TyFun r1 r2 argument result -> sum (map typeNodes [r1, r2, argument, result])
    TyForAll binder body -> typeNodes (binderType binder) + typeNodes body
    TyExists binder body -> typeNodes (binderType binder) + typeNodes body
    TyEq left right -> typeNodes left + typeNodes right
    _ -> 0

-- | A dictionary is known only when no unknown value decides it. A copy on a
-- dictionary that a parameter gives cannot select a method, and it makes the
-- enclosing function too large for the inliner.
knownValue :: Definitions -> Expr -> Bool
knownValue definitions = go (16 :: Int)
  where
    go depth expression = case expression of
      ExVar name
        | not (localName name) -> True
        | depth > 0, Just binding <- Map.lookup name definitions -> go (depth - 1) (bindRhs binding)
        | otherwise -> False
      ExTyApp inner _ -> go depth inner
      ExApp function argument -> go depth function && go depth argument
      ExCast inner _ -> go depth inner
      ExPack _ _ inner -> go depth inner
      _ -> False

-- | Bind local copies in dependency order. Only a recursive group gets a
-- recursive binding, because the inliner does not copy a recursive binding.
bindCopies :: [Bind] -> Expr -> Expr
bindCopies copies call = foldr wrap call (stronglyConnComp [(copy, binderName (bindBinder copy), Set.toList (exprFreeNames (bindRhs copy))) | copy <- copies])
  where
    wrap (AcyclicSCC copy) body = ExLet copy body
    wrap (CyclicSCC group) body = ExRec group body
