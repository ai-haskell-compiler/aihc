-- | Translate checked Haskell declarations to Lean 4.
--
-- The input is the tree of "Aihc.Tc.Syntax". The compiler already resolved
-- each name and gave each binder its type.
--
-- The translation has these rules:
--
-- * A data type becomes an inductive type. A type with one constructor and
--   field names becomes a structure.
--
-- * A local function becomes a top-level function. The local variables that
--   it uses become its first parameters.
--
-- * Guards that can fail go to the next alternative through a function
--   @next@, in the order of the source.
--
-- * A function whose recursion is not on a smaller argument is in the
--   'Option' monad. See 'generalRecursion'. Lean defines it with
--   @partial_fixpoint@.
--
-- * Strictness has no effect. All generated functions either have a result
--   or give @none@.
--
-- * The code of a library function comes from the source of the library, unless
--   "Lean.Names" has an entry for it. A method of a class is the function of
--   one instance. See 'classInstance'.
--
-- A construct without a rule is an error. The translator then writes no file.
module Lean.Translate
  ( Generated (..),
    translate,
  )
where

import Aihc.Resolve (GlobalName (..), LocalId (..))
import Aihc.Resolve.Types (Entity (..), Resolved (..))
import Aihc.Tc.Annotations (TcAnnotated (..), TcAnnotation (..), TcInstanceMethodAnnotation (..))
import Aihc.Tc.Syntax
import Aihc.Tc.Types (Pred (..), TcType (..), TyVarId (..), tyConName)
import Control.Monad (forM, when, zipWithM)
import Control.Monad.Trans.State.Strict (State, gets, modify', runState)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Lean.Doc
import Lean.Names

-- | One generated file.
data Generated = Generated
  { generatedModule :: !Text,
    generatedText :: !Text
  }

-- * The source

data DataInfo = DataInfo
  { dataModule :: !Text,
    dataName :: !Text,
    dataConstructors :: ![(Text, [(Maybe Text, Type)])],
    dataDerives :: ![Text]
  }

data FunctionInfo = FunctionInfo
  { functionModule :: !Text,
    functionName :: !Text,
    functionType :: !TcType,
    functionMatches :: ![Match]
  }

data InstanceInfo = InstanceInfo
  { instanceModule :: !Text,
    instanceClass :: !Text,
    instanceType :: !Text,
    instanceMethods :: ![(Text, TcType, [Match])]
  }

data Source = Source
  { sourceData :: !(Map Text DataInfo),
    -- | The type of each constructor.
    sourceConstructors :: !(Map Text (DataInfo, Int)),
    -- | The type that has each field.
    sourceFields :: !(Map Text Text),
    -- | The functions, by their keys. See 'functionKey'.
    sourceFunctions :: !(Map Text FunctionInfo),
    sourceInstances :: ![InstanceInfo],
    -- | The modules of the package to translate.
    sourceModules :: !(Set Text)
  }

-- | The key of a function. A function of the package to translate has its name
-- as the key. A function of a library has its module in front.
functionKey :: Source -> Name -> Maybe Text
functionKey source name =
  case resolvedNameEntity name of
    Just (EntityGlobal global) -> found (if Set.member (globalNameModule global) (sourceModules source) then globalNameText global else libraryKey (globalNameModule global) (globalNameText global))
    _ -> Nothing
  where
    found key = if Map.member key (sourceFunctions source) then Just key else Nothing

libraryKey :: Text -> Text -> Text
libraryKey modu name = modu <> "." <> name

-- | The name of a function in its module.
nameInModule :: Text -> Text -> Text
nameInModule modu key = fromMaybe key (T.stripPrefix (modu <> ".") key)

-- | The functions of the libraries. A method of a class in 'classInstance' is
-- the function of that instance, or the default method.
libraryFunctions :: [Module] -> [(Text, FunctionInfo)]
libraryFunctions modules = functions <> methods
  where
    decls = [(fromMaybe "" (moduleName modu), decl) | modu <- modules, decl <- moduleDecls modu]
    entry modu name ty matches = let key = libraryKey modu name in (key, FunctionInfo modu key ty matches)
    functions = [entry (fromMaybe "" (moduleName modu)) (unqualifiedNameText name) ty matches | modu <- modules, (name, ty, matches) <- functionDecls (moduleDecls modu)]
    methods =
      [ entry modu method ty matches
      | (modu, decl) <- decls,
        DeclClass declaration <- [peelDeclSourceSpan decl],
        let className = unqualifiedNameText (binderHeadName (classDeclHead declaration)),
        Just instanceName <- [Map.lookup className classInstance],
        let defaults = methodMap [bind | item <- classDeclItems declaration, ClassItemDefault annotation value <- [peelClassDeclItemSourceSpan item], Just bind <- [methodBind annotation value]]
            chosen = methodMap (concat [mapMaybe instanceBind (instanceDeclItems found) | (_, other) <- decls, DeclInstance found <- [peelDeclSourceSpan other], instanceOf className instanceName (instanceDeclHead found)]),
        (method, (ty, matches)) <- Map.toList (Map.union chosen defaults)
      ]
    instanceBind item =
      case peelInstanceDeclItemSourceSpan item of
        InstanceItemBind annotation value -> methodBind annotation value
        _ -> Nothing
    methodMap = Map.fromListWith (\(_, later) (ty, first) -> (ty, first <> later))
    methodBind annotation value =
      case functionDecl (DeclValue value) of
        Just (name, ty, matches) -> Just (unqualifiedNameText name, (maybe ty tcInstanceMethodType annotation, matches))
        Nothing -> Nothing
    instanceOf className instanceName headType =
      (nameText <$> instanceHeadName headType) == Just className && map constructorName (instanceHeadTypes headType) == [Just instanceName]
    constructorName ty =
      case peelTypeHead ty of
        TCon name _ -> Just (nameText name)
        TBuiltinCon constructor _ -> Just (builtinName constructor)
        TList _ _ [] -> Just "List"
        _ -> Nothing
    builtinName constructor =
      case constructor of
        BuiltinList -> "List"
        BuiltinTuple _ 2 -> "(,)"
        _ -> T.pack (show constructor)

-- | Read the package to translate, and the libraries that it uses.
readSource :: [Module] -> [Module] -> Source
readSource libraries modules =
  Source
    { sourceData = Map.fromList [(dataName info, info) | info <- datas],
      sourceConstructors = Map.fromList [(constructor, (info, length fields)) | info <- datas, (constructor, fields) <- dataConstructors info],
      sourceFields = Map.fromList [(field, dataName info) | info <- datas, (_, fields) <- dataConstructors info, (Just field, _) <- fields],
      sourceModules = Set.fromList (mapMaybe moduleName modules),
      sourceFunctions =
        Map.fromList $
          libraryFunctions libraries <>
          [ (unqualifiedNameText name, FunctionInfo modu (unqualifiedNameText name) ty matches)
          | modu <- modules,
            (name, ty, matches) <- functionDecls (moduleDecls modu),
            modu <- [fromMaybe "" (moduleName modu)]
          ],
      sourceInstances =
        [ InstanceInfo modu (nameText className) typeName (joinEquations id (mapMaybe method (instanceDeclItems decl)))
        | (modu, DeclInstance decl) <- decls,
          Nothing <- [instanceDeclDerived decl],
          Just className <- [instanceHeadName (instanceDeclHead decl)],
          Just typeName <- [nameText <$> (instanceHeadName =<< firstOf (instanceHeadTypes (instanceDeclHead decl)))]
        ]
    }
  where
    decls = [(fromMaybe "" (moduleName modu), peelDeclSourceSpan decl) | modu <- modules, decl <- moduleDecls modu]
    datas =
      [ DataInfo modu (unqualifiedNameText (binderHeadName (dataDeclHead decl))) (map constructorInfo (dataDeclConstructors decl)) (derived (dataDeclDeriving decl))
      | (modu, DeclData decl) <- decls
      ]
        <> [ DataInfo modu (unqualifiedNameText (binderHeadName (newtypeDeclHead decl))) (map constructorInfo (maybe [] pure (newtypeDeclConstructor decl))) (derived (newtypeDeclDeriving decl))
           | (modu, DeclNewtype decl) <- decls
           ]
    derived clauses = concat [either (pure . nameText) (mapMaybe (fmap nameText . instanceHeadName)) (derivingClasses clause) | clause <- clauses]
    constructorInfo decl =
      case peelDataConSourceSpan decl of
        PrefixCon _ _ _ name fields -> (unqualifiedNameText name, [(Nothing, bangType field) | field <- fields])
        RecordCon _ _ _ name fields -> (unqualifiedNameText name, [(Just (unqualifiedNameText field), bangType (fieldType group)) | group <- fields, field <- fieldNames group])
        other -> error ("unsupported constructor: " <> show other)
    method item =
      case peelInstanceDeclItemSourceSpan item of
        InstanceItemBind _ (FunctionBind name matches) -> Just (unqualifiedNameText name, binderType name, matches)
        _ -> Nothing
    firstOf list =
      case list of
        first : _ -> Just first
        [] -> Nothing

-- | The type that the checker gave to a declaration.
declType :: Decl -> TcType
declType decl =
  case decl of
    DeclSourceSpan _ inner -> declType inner
    DeclTc ty _ -> ty
    DeclValue (FunctionBind name _) -> binderType name
    _ -> TcArrowTy

-- | A declaration of one name. A bind of a variable is a function without
-- parameters.
-- | The functions of a list of declarations.
functionDecls :: [Decl] -> [(UnqualifiedName, TcType, [Match])]
functionDecls = joinEquations unqualifiedNameText . mapMaybe functionDecl

-- | The type checker gives each equation as a separate declaration. Join the
-- equations of one function.
joinEquations :: (name -> Text) -> [(name, TcType, [Match])] -> [(name, TcType, [Match])]
joinEquations text = foldr join []
  where
    join (name, ty, matches) rest =
      case rest of
        (next, _, later) : others | text next == text name -> (name, ty, matches <> later) : others
        _ -> (name, ty, matches) : rest

functionDecl :: Decl -> Maybe (UnqualifiedName, TcType, [Match])
functionDecl decl =
  case peelDeclSourceSpan decl of
    DeclValue (FunctionBind name matches) -> Just (name, declType decl, matches)
    DeclValue (PatternBind _ pat rhs)
      | PVar name <- peelPattern pat -> Just (name, declType decl, [Match noSourceSpan Nothing MatchHeadPrefix [] rhs])
    _ -> Nothing

binderType :: UnqualifiedName -> TcType
binderType name =
  case unqualifiedNameTc name of
    Just annotation -> tcAnnType (toTcAnnotation annotation)
    Nothing -> TcArrowTy

isStructure :: DataInfo -> Bool
isStructure info =
  case dataConstructors info of
    [(_, fields)] -> not (null fields) && all (isJust . fst) fields
    _ -> False

-- * The translation state

-- | A function of the output, with the names of the functions and the types
-- that it uses.
data Output = Output
  { outputModule :: !Text,
    outputName :: !Text,
    outputDoc :: !Doc,
    -- | The termination argument, for a recursive function.
    outputHint :: !Doc,
    outputUses :: !(Set Text)
  }

-- | A local name in scope.
data Local
  = -- | A variable, with its Lean type.
    LocalVariable !Text !Text
  | -- | A lifted function.
    LocalFunction !Text

-- | What the rounds of the translation learn. The rounds end when the facts
-- do not change.
data Facts = Facts
  { -- | The functions in the 'Option' monad.
    factPartial :: !(Set Text),
    -- | The variables that each lifted function takes as first parameters.
    factCaptures :: !(Map Text [LocalId])
  }
  deriving (Eq)

data Work = Work
  { workSource :: !Source,
    workFacts :: !Facts,
    workModule :: !Text,
    -- | The function that the translation is in.
    workFunction :: !Text,
    workLocals :: !(Map LocalId Local),
    -- | The type variables that stand for one Lean type. See
    -- 'specialClass'.
    workSpecial :: !(Map TyVarId Text),
    workUses :: !(Set Text),
    -- | The local variables and lifted functions that the present function
    -- uses.
    workLocalUses :: !(Set LocalId),
    workLiftedUses :: !(Set Text),
    -- | The local variables that the present function binds.
    workBound :: !(Set LocalId),
    workOutputs :: ![Output],
    workNewCaptures :: !(Map Text [LocalId]),
    workNewPartial :: !(Set Text),
    -- | Whether the present expression has a call in the 'Option' monad.
    workEffect :: !Bool,
    workNext :: !Int,
    workErrors :: ![Text]
  }

type M = State Work

unsupported :: Text -> M Doc
unsupported message = do
  function <- gets workFunction
  modify' (\work -> work {workErrors = (function <> ": " <> message) : workErrors work})
  pure ["UNSUPPORTED"]

shorten :: (Show a) => a -> Text
shorten value = T.pack (take 300 (show value))

-- * Entry

-- | Translate the root functions and all that they use.
translate :: [Module] -> [Module] -> Either [Text] [Generated]
translate libraries modules = rounds (12 :: Int) (Facts generalRecursion Map.empty)
  where
    source = readSource libraries modules
    rounds count facts
      | not (null errors) = Left (reverse errors)
      | facts' == facts = Right (files source outputs facts)
      | count == 0 = Left ["the facts about the functions do not settle: " <> shorten (changes facts facts')]
      | otherwise = rounds (count - 1) facts'
      where
        (outputs, errors, facts') = oneRound source facts

    changes old new =
      ( Set.toList (Set.difference (factPartial new) (factPartial old)),
        [(name, Map.lookup name (factCaptures old), captures) | (name, captures) <- Map.toList (factCaptures new), Map.lookup name (factCaptures old) /= Just captures]
      )

oneRound :: Source -> Facts -> ([Output], [Text], Facts)
oneRound source facts = go Set.empty rootFunctions [] [] facts
  where
    go done queue outputs errors current =
      case queue of
        [] -> (outputs, errors, current)
        name : rest
          | Set.member name done -> go done rest outputs errors current
          | Just info <- Map.lookup name (sourceFunctions source) ->
              let (_, work) = runState (topFunction info) (startWork source facts (functionModule info) name)
                  made = workOutputs work
                  needed = Set.toList (Set.unions (map outputUses made))
               in go
                    (Set.insert name done)
                    (rest <> [use | use <- needed, Map.member use (sourceFunctions source)])
                    (outputs <> made)
                    (workErrors work <> errors)
                    Facts
                      { factPartial = factPartial current <> workNewPartial work,
                        factCaptures = Map.union (workNewCaptures work) (factCaptures current)
                      }
          | otherwise -> go (Set.insert name done) rest outputs errors current

startWork :: Source -> Facts -> Text -> Text -> Work
startWork source facts modu name =
  Work
    { workSource = source,
      workFacts = facts,
      workModule = modu,
      workFunction = name,
      workLocals = Map.empty,
      workSpecial = Map.empty,
      workUses = Set.empty,
      workLocalUses = Set.empty,
      workLiftedUses = Set.empty,
      workBound = Set.empty,
      workOutputs = [],
      workNewCaptures = Map.empty,
      workNewPartial = Set.empty,
      workEffect = False,
      workNext = 0,
      workErrors = []
    }

-- * Types

leanType :: TcType -> M Doc
leanType ty =
  case ty of
    TcFunTy argument result -> do
      argument' <- leanType argument
      result' <- leanType result
      let left = case argument of
            TcFunTy {} -> parens argument'
            _ -> argument'
      pure [T.unwords (concat [left, ["→"], result'])]
    TcTyConApp tyCon _ arguments
      | isTuple (tyConName tyCon) -> do
          parts <- mapM leanType arguments
          pure (parens [T.intercalate " × " (concatMap atom parts)])
      | otherwise -> do
          parts <- mapM leanType arguments
          name <- typeName (tyConName tyCon)
          pure (apply name parts)
    TcTyVar variable -> do
      special <- gets (Map.lookup variable . workSpecial)
      pure [fromMaybe (tvName variable) special]
    TcAppTy left right -> apply <$> leanType left <*> (pure <$> leanType right)
    TcQualTy _ inner -> leanType inner
    TcForAllTy _ inner -> leanType inner
    _ -> unsupported ("type " <> shorten ty)

isTuple :: Text -> Bool
isTuple name = "(," `T.isPrefixOf` name || "Tuple" `T.isPrefixOf` name && name /= "Tuple"

typeName :: Text -> M Doc
typeName name = do
  source <- gets workSource
  if Map.member name (sourceData source)
    then do
      useGlobal ("type:" <> name)
      pure [name]
    else maybe (unsupported ("library type " <> name)) (pure . pure) (Map.lookup name libraryType)

-- | A type of a data declaration, from the source.
fieldLeanType :: Type -> M Doc
fieldLeanType ty =
  case ty of
    TSourceSpan _ inner -> fieldLeanType inner
    TParen inner -> fieldLeanType inner
    TCon name _ -> typeName (nameText name)
    TApp function argument -> apply <$> fieldLeanType function <*> (pure <$> fieldLeanType argument)
    TList _ _ [inner] -> apply ["List"] . pure <$> fieldLeanType inner
    TTuple _ _ _ parts -> do
      parts' <- mapM fieldLeanType parts
      pure (parens [T.intercalate " × " (concatMap atom parts')])
    TFun _ argument result -> do
      argument' <- fieldLeanType argument
      result' <- fieldLeanType result
      pure [T.unwords (concat [argument', ["→"], result'])]
    _ -> unsupported ("source type " <> shorten ty)

splitFunction :: Int -> TcType -> ([TcType], TcType)
splitFunction count ty =
  case ty of
    TcForAllTy _ inner -> splitFunction count inner
    TcQualTy _ inner -> splitFunction count inner
    TcFunTy argument result | count > 0 -> let (arguments, final) = splitFunction (count - 1) result in (argument : arguments, final)
    _ -> ([], ty)

-- | The type variables and the class constraints of a function.
typeParameters :: TcType -> M [Text]
typeParameters ty =
  case ty of
    TcForAllTy variable inner -> do
      modify' (\work -> work {workSpecial = Map.fromList [(owner, lean) | (owner, lean) <- specialVariables inner] <> workSpecial work})
      special <- gets workSpecial
      (["{" <> tvName variable <> " : Type}" | not (Map.member variable special)] <>) <$> typeParameters inner
    TcQualTy predicates inner -> do
      special <- gets workSpecial
      constraints <- forM [predicate | predicate <- predicates, not (isSpecial special predicate)] $ \predicate ->
        case predicate of
          ClassPred tyCon [argument]
            | Just classNames <- Map.lookup (tyConName tyCon) constraintClasses -> do
                argument' <- leanType argument
                pure (T.unwords ["[" <> T.unwords (className : atom argument') <> "]" | className <- classNames])
          _ -> T.unwords <$> unsupported ("constraint " <> shorten predicate)
      (constraints <>) <$> typeParameters inner
    _ -> pure []
  where
    isSpecial special predicate =
      case predicate of
        ClassPred _ [TcTyVar variable] -> Map.member variable special
        _ -> False

-- | A local function can get a class constraint from type inference that has
-- no Lean class. The type variable then stands for the one type that the
-- table 'specialClass' gives. If a use has another type, then Lean rejects
-- the generated file.
specialVariables :: TcType -> [(TyVarId, Text)]
specialVariables ty =
  case ty of
    TcForAllTy _ inner -> specialVariables inner
    TcQualTy predicates inner ->
      [ (variable, lean)
      | ClassPred tyCon [TcTyVar variable] <- predicates,
        Just lean <- [Map.lookup (tyConName tyCon) specialClass]
      ]
        <> specialVariables inner
    _ -> []

-- * Functions

useGlobal :: Text -> M ()
useGlobal name = modify' (\work -> work {workUses = Set.insert name (workUses work)})

topFunction :: FunctionInfo -> M ()
topFunction info = function (functionName info) (functionType info) (functionMatches info)

-- | Translate one function, and add it to the output.
function :: Text -> TcType -> [Match] -> M ()
function name ty matches = do
  outer <- gets id
  let captures = Map.findWithDefault [] name (factCaptures (workFacts outer))
      arity = maximum (map (length . matchPats) matches)
      isPartial = Set.member name (factPartial (workFacts outer))
      (argumentTypes, resultType) = splitFunction arity ty
  modify' $ \work ->
    work
      { workFunction = name,
        workUses = Set.empty,
        workLocalUses = Set.empty,
        workLiftedUses = Set.empty,
        workBound = Set.empty,
        workEffect = False,
        workNext = 0
      }
  typeBinders <- typeParameters ty
  argumentDocs <- mapM leanType argumentTypes
  resultDoc <- leanType resultType
  let captureBinders = ["(" <> variable <> " : " <> variableType <> ")" | capture <- captures, Just (LocalVariable variable variableType) <- [Map.lookup capture (workLocals outer)]]
      argumentNames =
        case matches of
          [match] | Just variables <- mapM plainVariable (matchPats match) -> variables
          _ -> ["arg" <> T.pack (show index) | index <- [1 .. arity]]
      argumentBinders = ["(" <> argument <> " : " <> T.unwords doc <> ")" | (argument, doc) <- zip argumentNames argumentDocs]
      header = T.unwords (["def", nameInModule (workModule outer) name] <> typeBinders <> captureBinders <> argumentBinders <> [":", if isPartial then T.unwords ("Option" : atom resultDoc) else T.unwords resultDoc, ":=" <> (if isPartial then " do" else "")])
  body <- alternatives isPartial [[argument] | argument <- argumentNames] argumentDocs [(matchPats match, matchRhs match) | match <- matches]
  inner <- gets id
  let effect = workEffect inner
      lifted = workLiftedUses inner
      -- A lifted function gets the captures of the functions that it uses.
      wanted = workLocalUses inner <> Set.fromList (concat [Map.findWithDefault [] use (factCaptures (workFacts outer)) | use <- Set.toList lifted])
      free = Set.toList (wanted `Set.difference` workBound inner)
      known = Map.lookup name (factCaptures (workFacts outer))
      isLocal = not (Map.member name (sourceFunctions (workSource outer)))
      hint
        | isPartial = ["partial_fixpoint"]
        | otherwise = Map.findWithDefault [] name terminationHint
      doc = ["/-- `" <> workModule outer <> "." <> T.replace "_" "` / `" (nameInModule (workModule outer) name) <> "` -/"] <> [header] <> indent 2 body
  modify' $ \work ->
    work
      { workFunction = workFunction outer,
        workUses = Set.insert name (workUses outer),
        -- A use in the lifted function is also a use in the outer function.
        workLocalUses = workLocalUses outer <> (if isLocal then Set.fromList free else Set.empty),
        workLiftedUses = workLiftedUses outer,
        workBound = workBound outer,
        workEffect = workEffect outer,
        workNext = workNext outer,
        workOutputs = workOutputs work <> [Output (workModule outer) name doc hint (workUses inner)],
        workNewCaptures = if isLocal && known /= Just free then Map.insert name free (workNewCaptures work) else workNewCaptures work,
        workNewPartial = if effect then Set.insert name (workNewPartial work) else workNewPartial work
      }

plainVariable :: Pattern -> Maybe Text
plainVariable pat =
  case peelPattern pat of
    PVar name -> Just (escape (unqualifiedNameText name))
    _ -> Nothing

peelPattern :: Pattern -> Pattern
peelPattern pat =
  case peelPatternSourceSpan pat of
    PParen inner -> peelPattern inner
    PStrict inner -> peelPattern inner
    -- All values are complete, so a lazy pattern is a normal pattern.
    PIrrefutable inner -> peelPattern inner
    PTypeSig inner _ -> peelPattern inner
    other -> other

peel :: Expr -> Expr
peel expression =
  case peelExprSourceSpan expression of
    EParen inner -> peel inner
    ETypeSig inner _ -> peel inner
    other -> other

localId :: UnqualifiedName -> Maybe LocalId
localId name =
  case resolvedBinderEntity name of
    Just (EntityLocal identifier) -> Just identifier
    _ -> Nothing

-- | Bring a variable into scope under a Lean name.
bindAs :: Text -> Text -> UnqualifiedName -> M ()
bindAs lean variableType name =
  case localId name of
    Just identifier ->
      modify' $ \work ->
        work
          { workLocals = Map.insert identifier (LocalVariable lean variableType) (workLocals work),
            workBound = Set.insert identifier (workBound work)
          }
    Nothing -> () <$ unsupported ("binder without an identity: " <> unqualifiedNameText name)

bindVariable :: UnqualifiedName -> M Text
bindVariable name = bindTyped name (binderType name)

bindTyped :: UnqualifiedName -> TcType -> M Text
bindTyped name ty = do
  let lean = escape (unqualifiedNameText name)
  doc <- case ty of
    TcArrowTy -> pure ["_"]
    _ -> leanType ty
  bindAs lean (T.unwords doc) name
  pure lean

-- * Patterns

-- | A pattern as Lean code. It brings the variables into scope.
patternDoc :: Pattern -> M Doc
patternDoc pat =
  case peelPattern pat of
    PVar name -> pure <$> bindVariable name
    PWildcard -> pure ["_"]
    PAs name inner -> do
      variable <- bindVariable name
      inner' <- patternDoc inner
      -- Lean reads "@[" as the start of an attribute.
      pure [variable <> "@" <> T.unwords (if any ("[" `T.isPrefixOf`) inner' then parens inner' else atom inner')]
    PTuple _ parts -> do
      parts' <- mapM patternDoc parts
      pure ["(" <> T.intercalate ", " (map T.unwords parts') <> ")"]
    PList _ parts -> do
      parts' <- mapM patternDoc parts
      pure ["[" <> T.intercalate ", " (map T.unwords parts') <> "]"]
    PCon name _ arguments -> do
      constructor <- patternConstructor (nameText name)
      arguments' <- mapM patternDoc arguments
      pure (apply constructor arguments')
    PBuiltinCon _ _ [] -> pure ["[]"]
    PInfix left name right | nameText name == ":" -> do
      left' <- patternDoc left
      right' <- patternDoc right
      pure [T.unwords (concat [atom left', ["::"], atom right'])]
    PRecord name [] _ -> do
      constructor <- patternConstructor (nameText name)
      pure [T.unwords (constructor <> [".."])]
    PLit _ literal
      | LitInt value _ _ <- peelLiteralSourceSpan literal -> pure [T.pack (show value)]
      | LitString value _ <- peelLiteralSourceSpan literal -> pure [T.pack (show value)]
    other -> unsupported ("pattern " <> shorten other)

patternConstructor :: Text -> M Doc
patternConstructor name = do
  source <- gets workSource
  case Map.lookup name (sourceConstructors source) of
    Just (info, _) -> do
      useGlobal ("type:" <> dataName info)
      pure ["." <> constructorField info name]
    Nothing -> maybe (unsupported ("library constructor " <> name)) (pure . pure) (Map.lookup name libraryConstructor)

constructorField :: DataInfo -> Text -> Text
constructorField info name = if isStructure info then "mk" else name

-- | Whether a pattern matches each value of its type.
irrefutable :: Source -> Pattern -> Bool
irrefutable source pat =
  case peelPattern pat of
    PVar {} -> True
    PWildcard -> True
    PAs _ inner -> irrefutable source inner
    PTuple _ parts -> all (irrefutable source) parts
    PCon name _ parts
      | Just (info, _) <- Map.lookup (nameText name) (sourceConstructors source) -> length (dataConstructors info) == 1 && all (irrefutable source) parts
    _ -> False

-- * Alternatives

type Alternative = ([Pattern], Rhs Expr)

-- | Translate alternatives on scrutinees that are atoms. The result is a
-- term, or the statements of a @do@ block in the 'Option' monad.
alternatives :: Bool -> [Doc] -> [Doc] -> [Alternative] -> M Doc
alternatives monadic scrutinees types alts = do
  source <- gets workSource
  let falls (_, rhs) = fallsThrough rhs
      allVariables (pats, _) = all (isJust . plainVariable) pats
  case alts of
    [(pats, rhs)] | allVariables (pats, rhs), length pats == length scrutinees -> do
      -- The parameters have the names of the variables.
      aliases <- concat <$> sequence (zipWith3 alias scrutinees types pats)
      (aliases <>) <$> rhsDoc monadic rhs noNext
    _
      | not (any falls alts) -> plainMatch monadic scrutinees alts
      | [scrutinee] <- scrutinees,
        Just groups <- constructorGroups source alts ->
          grouped monadic scrutinee groups
      | otherwise -> chain monadic scrutinees alts

noNext :: M Doc
noNext = unsupported "guards that can fail in the last alternative"

-- | Give the variable of a pattern the name of its scrutinee.
alias :: Doc -> Doc -> Pattern -> M Doc
alias scrutinee ty pat =
  case peelPattern pat of
    PVar name
      | isSimpleName scrutinee -> [] <$ bindAs (T.unwords scrutinee) (T.unwords ty) name
      | otherwise -> do
          variable <- bindVariable name
          pure (hang ("let " <> variable <> " :=") scrutinee)
    _ -> pure []

isSimpleName :: Doc -> Bool
isSimpleName doc =
  case doc of
    [line] -> not (T.any (`elem` (" .()[]{}" :: String)) line)
    _ -> False

plainMatch :: Bool -> [Doc] -> [Alternative] -> M Doc
plainMatch monadic scrutinees alts = do
  arms <- forM alts $ \(pats, rhs) -> do
    pats' <- mapM patternDoc pats
    body <- rhsDoc monadic rhs noNext
    pure (hang ("| " <> T.intercalate ", " (map flat pats') <> " =>") body)
  pure (matchHeader scrutinees : concat arms)

matchHeader :: [Doc] -> Text
matchHeader scrutinees = "match " <> T.intercalate ", " (map flat scrutinees) <> " with"

fallsThrough :: Rhs Expr -> Bool
fallsThrough rhs =
  case rhs of
    UnguardedRhs {} -> False
    GuardedRhss _ _ guarded _ -> not (any (all alwaysTrue . guardedRhsGuards) guarded)

alwaysTrue :: GuardQualifier -> Bool
alwaysTrue qualifier =
  case peelGuardQualifierSourceSpan qualifier of
    GuardExpr expression
      | EVar name <- peel expression -> nameText name `elem` ["otherwise", "True"]
    GuardLet {} -> True
    _ -> False

-- | The alternatives of each head constructor, in the order of the source,
-- when more than two head constructors occur. Fewer constructors also give
-- groups when no alternative at the end takes all values. Lean then finds
-- whether the groups are complete.
constructorGroups :: Source -> [Alternative] -> Maybe ([(Text, [Alternative])], [Alternative])
constructorGroups source alts
  | length heads > 2 || not (any (all isWildcard . fst) (take 1 (reverse alts))),
    not (null heads),
    and [all isWildcard pats | alt@(pats, _) <- alts, Nothing <- [headOf alt]] =
      Just ([(name, [alt | alt <- alts, headOf alt `elem` [Just name, Nothing]]) | name <- heads], [alt | alt <- alts, Nothing <- [headOf alt]])
  | otherwise = Nothing
  where
    heads = foldl (\seen name -> if name `elem` seen then seen else seen <> [name]) [] (mapMaybe headOf alts)
    headOf (pats, _) =
      case map peelPattern pats of
        [PCon name _ _] | isJust (constructorArity source (nameText name)) -> Just (nameText name)
        [PRecord name [] _] | isJust (constructorArity source (nameText name)) -> Just (nameText name)
        _ -> Nothing

-- | How many fields a constructor has. @Maybe@ is the only library type.
constructorArity :: Source -> Text -> Maybe Int
constructorArity source name =
  case name of
    "Just" -> Just 1
    "Nothing" -> Just 0
    _ -> snd <$> Map.lookup name (sourceConstructors source)

-- | A match on the head constructor. The alternatives of one constructor
-- then are a chain on the fields.
grouped :: Bool -> Doc -> ([(Text, [Alternative])], [Alternative]) -> M Doc
grouped monadic scrutinee (groups, defaults) = do
  source <- gets workSource
  arms <- forM groups $ \(name, alts) -> do
    let arity = fromMaybe 0 (constructorArity source name)
        fieldsOf pats =
          case map peelPattern pats of
            [PCon _ _ fields] -> Just fields
            [PRecord {}] -> Just (replicate arity PWildcard)
            _ -> Nothing
        named = [fields | (pats, _) <- alts, Just fields <- [fieldsOf pats]]
        fieldName index =
          case [variable | fields <- reverse named, Just variable <- [plainVariable (fields !! index)]] of
            variable : _ -> variable
            [] -> if any (\fields -> not (isWildcard (fields !! index))) named then "field" <> T.pack (show (index + 1)) else "_"
        names = map fieldName [0 .. arity - 1]
        expand (pats, rhs) = (fromMaybe (replicate arity PWildcard) (fieldsOf pats), rhs)
        needed = [index | index <- [0 .. arity - 1], names !! index /= "_"]
        select (fields, rhs) = ([fields !! index | index <- needed], rhs)
    constructor <- patternConstructor name
    body <- chain monadic [[names !! index] | index <- needed] (map (select . expand) alts)
    pure (hang ("| " <> T.unwords (apply constructor (map pure names)) <> " =>") body)
  final <-
    if null defaults
      then pure []
      else hang "| _ =>" <$> chain monadic [scrutinee | (pats, _) <- take 1 defaults, _ <- pats] defaults
  pure (matchHeader [scrutinee] : concat arms <> final)

isWildcard :: Pattern -> Bool
isWildcard pat =
  case peelPattern pat of
    PWildcard -> True
    _ -> False

-- | Try alternatives one after the other.
chain :: Bool -> [Doc] -> [Alternative] -> M Doc
chain monadic scrutinees alts =
  case alts of
    [] -> unsupported "no alternative is left"
    (pats, rhs) : rest -> do
      source <- gets workSource
      let refutable = [(scrutinee, pat) | (scrutinee, pat) <- zip scrutinees pats, not (irrefutable source pat) || needsMatch pat]
          canMiss = not (all (irrefutable source) pats)
          needsMatch pat = case peelPattern pat of
            PVar {} -> False
            PWildcard -> False
            _ -> True
          uses = (if canMiss then 1 else 0) + nextUses rhs
      aliases <- concat <$> mapM (\(scrutinee, pat) -> if needsMatch pat then pure [] else variableAlias scrutinee pat) (zip scrutinees pats)
      if uses == 0
        then (aliases <>) <$> body refutable False rhs noNext
        else do
          -- The rest must not see the variables of this alternative. Their
          -- identities differ, so the scope needs no change.
          restDoc <- chain monadic scrutinees rest
          index <- gets workNext
          let share = uses > 1 && not (isOneLine restDoc)
              next = "next" <> T.pack (show (index + 1))
              nextDoc = if share then [next <> " ()"] else restDoc
          when share (modify' (\work -> work {workNext = index + 1}))
          doc <- body refutable canMiss rhs (pure nextDoc)
          let binding = ["let " <> next <> " := fun (_ : Unit) =>" <> (if monadic then " do" else "")] <> indent 2 restDoc
          pure ((if share then binding else []) <> aliases <> doc)
  where
    body refutable canMiss rhs next
      | null refutable = rhsDoc monadic rhs next
      | otherwise = do
          pats <- mapM (patternDoc . snd) refutable
          doc <- rhsDoc monadic rhs next
          let arm = hang ("| " <> T.intercalate ", " (map flat pats) <> " =>") doc
          miss <- if canMiss then hang ("| " <> T.intercalate ", " ("_" <$ refutable) <> " =>") <$> next else pure []
          pure ([matchHeader (map fst refutable)] <> arm <> miss)

variableAlias :: Doc -> Pattern -> M Doc
variableAlias scrutinee pat =
  case peelPattern pat of
    PVar name
      | isSimpleName scrutinee -> do
          doc <- leanType (binderType name)
          [] <$ bindAs (T.unwords scrutinee) (T.unwords doc) name
      | otherwise -> do
          variable <- bindVariable name
          pure (hang ("let " <> variable <> " :=") scrutinee)
    _ -> pure []

-- | How many places of a right side go to the next alternative.
nextUses :: Rhs Expr -> Int
nextUses rhs =
  case rhs of
    UnguardedRhs {} -> 0
    GuardedRhss _ _ guarded _
      | fallsThrough rhs -> sum [length (filter (not . isLet) (guardedRhsGuards final)) | final <- take 1 (reverse guarded)]
      | otherwise -> 0
  where
    isLet qualifier =
      case peelGuardQualifierSourceSpan qualifier of
        GuardLet {} -> True
        _ -> False

rhsDoc :: Bool -> Rhs Expr -> M Doc -> M Doc
rhsDoc monadic rhs next =
  case rhs of
    UnguardedRhs _ _ body locals -> withDecls monadic (fromMaybe [] locals) (tailDoc monadic body)
    GuardedRhss _ _ guarded locals -> withDecls monadic (fromMaybe [] locals) (guardedDoc monadic guarded next)

guardedDoc :: Bool -> [GuardedRhs Expr] -> M Doc -> M Doc
guardedDoc monadic guarded next =
  case guarded of
    [] -> next
    GuardedRhs _ qualifiers body : rest
      | all alwaysTrue qualifiers -> qualified qualifiers (tailDoc monadic body) next
      | length [() | qualifier <- qualifiers, not (alwaysTrue qualifier)] > 1, not (null rest) -> do
          -- More than one place goes to the rest.
          restDoc <- guardedDoc monadic rest next
          index <- gets workNext
          let name = "next" <> T.pack (show (index + 1))
          if isOneLine restDoc
            then qualified qualifiers (tailDoc monadic body) (pure restDoc)
            else do
              modify' (\work -> work {workNext = index + 1})
              doc <- qualified qualifiers (tailDoc monadic body) (pure [name <> " ()"])
              pure (["let " <> name <> " := fun (_ : Unit) =>" <> (if monadic then " do" else "")] <> indent 2 restDoc <> doc)
      | otherwise -> qualified qualifiers (tailDoc monadic body) (guardedDoc monadic rest next)
  where
    qualified qualifiers body failed =
      case map peelGuardQualifierSourceSpan qualifiers of
        [] -> body
        qualifier : rest
          | alwaysTrue qualifier, GuardExpr {} <- qualifier -> qualified rest body failed
        GuardExpr condition : rest -> do
          condition' <- term condition
          body' <- qualified rest body failed
          failed' <- failed
          pure (ifDoc condition' body' failed')
        GuardPat pat scrutinee : rest -> do
          scrutinee' <- term scrutinee
          pat' <- patternDoc pat
          body' <- qualified rest body failed
          source <- gets workSource
          failed' <- if irrefutable source pat then pure [] else hang "| _ =>" <$> failed
          pure ([matchHeader [scrutinee']] <> hang ("| " <> flat pat' <> " =>") body' <> failed')
        GuardLet decls : rest -> withDecls monadic decls (qualified rest body failed)
        GuardSourceSpan {} : _ -> unsupported "guard"

ifDoc :: Doc -> Doc -> Doc -> Doc
ifDoc condition yes no =
  case no of
    first : rest | "if " `T.isPrefixOf` first -> hang ("if " <> flat condition <> " then") yes <> (("else " <> first) : rest)
    _ -> hang ("if " <> flat condition <> " then") yes <> hang "else" no

-- * Local declarations

withDecls :: Bool -> [Decl] -> M Doc -> M Doc
withDecls monadic decls body
  | null decls = body
  | otherwise = do
      modu <- gets workModule
      parent <- gets workFunction
      let named = functionDecls decls
          functions = [(name, ty, matches) | (name, ty, matches) <- named, any (not . null . matchPats) matches]
          values =
            [(Left (name, ty), matchRhs match) | (name, ty, [match]) <- named, null (matchPats match)]
              <> [(Right pat, rhs) | decl <- decls, Nothing <- [functionDecl decl], DeclValue (PatternBind _ pat rhs) <- [peelDeclSourceSpan decl]]
          lifted name = parent <> "_" <> unqualifiedNameText name
      -- The names are in scope in each declaration of the group.
      forM_' functions $ \(name, _, _) ->
        case localId name of
          Just identifier -> modify' (\work -> work {workLocals = Map.insert identifier (LocalFunction (lifted name)) (workLocals work)})
          Nothing -> () <$ unsupported "local function without an identity"
      forM_' values $ \(target, _) ->
        case target of
          Left (name, ty) -> () <$ bindTyped name ty
          Right pat -> () <$ patternDoc pat
      -- Each value, with the identities that it binds and that it uses.
      docs <- forM (zip [0 :: Int ..] values) $ \(index, (target, rhs)) -> do
        before <- gets workLocalUses
        beforeLifted <- gets workLiftedUses
        beforeEffect <- gets workEffect
        modify' (\work -> work {workLocalUses = Set.empty, workLiftedUses = Set.empty, workEffect = False})
        value <- rhsDoc monadic rhs noNext
        effect <- gets workEffect
        pureValue <- if monadic && not effect then plainAgain rhs else pure value
        target' <- either (fmap pure . uncurry bindTyped) patternDoc target
        uses <- gets workLocalUses
        usesLifted <- gets workLiftedUses
        captures <- gets (factCaptures . workFacts)
        modify' (\work -> work {workLocalUses = workLocalUses work <> before, workLiftedUses = workLiftedUses work <> beforeLifted, workEffect = workEffect work || beforeEffect})
        let needs = uses <> Set.fromList (concat [Map.findWithDefault [] use captures | use <- Set.toList usesLifted])
            binds = either (maybe [] pure . localId . fst) patternIds target
            line
              | effect = hang ("let " <> T.unwords target' <> " ←") (monadicValue value)
              | otherwise = hang ("let " <> T.unwords target' <> " :=") pureValue
        pure (index, line, binds, needs)
      let owner = Map.fromList [(identifier, index) | (index, _, binds, _) <- docs, identifier <- binds]
          ordered = stronglyConnComp [(line, index, mapMaybe (`Map.lookup` owner) (Set.toList needs)) | (index, line, _, needs) <- docs]
      lets <- forM ordered $ \component ->
        case component of
          AcyclicSCC line -> pure line
          CyclicSCC _ -> unsupported ("recursive local values in " <> modu)
      forM_' functions $ \(name, ty, matches) -> function (lifted name) ty matches
      (concat lets <>) <$> body
  where
    forM_' list action = mapM_ action list
    -- A value without effects is a term also in the monad.
    plainAgain rhs = rhsDoc False rhs noNext

-- | A value in the monad after an arrow. One call needs no @do@.
monadicValue :: Doc -> Doc
monadicValue doc
  | [line] <- doc, not ("let " `T.isPrefixOf` line), not ("(← " `T.isInfixOf` line) = doc
  | otherwise = "do" : indent 2 doc

patternIds :: Pattern -> [LocalId]
patternIds pat =
  case peelPattern pat of
    PVar name -> maybe [] pure (localId name)
    PAs name inner -> maybe [] pure (localId name) <> patternIds inner
    PTuple _ parts -> concatMap patternIds parts
    PList _ parts -> concatMap patternIds parts
    PCon _ _ parts -> concatMap patternIds parts
    PInfix left _ right -> patternIds left <> patternIds right
    _ -> []

-- * Expressions

-- | An expression in tail position: a term, or statements in the monad.
tailDoc :: Bool -> Expr -> M Doc
tailDoc monadic expression = do
  source <- gets workSource
  case peel expression of
    ECase _ scrutinee alts | Nothing <- recordUpdate source expression -> caseDoc monadic scrutinee alts
    EIf _ _ condition yes no -> ifDoc <$> term condition <*> tailDoc monadic yes <*> tailDoc monadic no
    ELetDecls decls body -> withDecls monadic decls (tailDoc monadic body)
    EDo _ statements _ | monadic -> maybeStatements statements
    _ | not monadic -> term expression
    _ -> do
      before <- gets workEffect
      modify' (\work -> work {workEffect = False})
      value <- term expression
      effect <- gets workEffect
      modify' (\work -> work {workEffect = effect || before})
      pure $ case value of
        [line] | Just inner <- T.stripPrefix "(← " line, bracketedCall line -> [T.dropEnd 1 inner]
        first : rest | Just inner <- T.stripPrefix "(← " first, not (null rest), closesAll value -> inner : dropLast (map (T.drop 3) rest)
        _ -> apply ["pure"] [value]
  where
    bracketedCall line = length (atom [line]) == 1 && atom [line] == [line]
    closesAll doc = let joined = T.unwords (map T.strip doc) in atom [joined] == [joined]
    dropLast list =
      case reverse list of
        final : before -> reverse (T.dropEnd 1 final : before)
        [] -> []

caseDoc :: Bool -> Expr -> [CaseAlt Expr] -> M Doc
caseDoc monadic scrutinee alts = do
  source <- gets workSource
  let patterns = [caseAltPattern alt | alt <- alts]
      rhss = map caseAltRhs alts
      parts =
        case peel scrutinee of
          ETuple _ _ _ components
            | Just expressions <- sequence components,
              Just split <- mapM (tupleParts (length expressions)) patterns ->
                Just (expressions, split)
          _ -> Nothing
      (scrutinees, patternLists) = fromMaybe ([scrutinee], map pure patterns) parts
      falls = any fallsThrough rhss
  docs <- mapM term scrutinees
  effect <- pure (any (any ("(←" `T.isInfixOf`)) docs)
  -- The chain uses the scrutinee more than one time.
  bound <- forM (zip [1 :: Int ..] docs) $ \(index, doc) ->
    if falls && not (isSimpleName doc)
      then do
        let name = if length docs == 1 then "scrutinee'" else "scrutinee" <> T.pack (show index)
        pure (hang ("let " <> name <> " :=") doc, [name])
      else pure ([], if length doc > 1 then parens doc else doc)
  _ <- pure (source, effect)
  body <- alternatives' (map snd bound) (zip patternLists rhss)
  pure (concatMap fst bound <> body)
  where
    alternatives' scrutinees alts' = do
      source <- gets workSource
      if not (any (fallsThrough . snd) alts')
        then plainMatch monadic scrutinees alts'
        else case (scrutinees, constructorGroups source alts') of
          ([single], Just groups) -> grouped monadic single groups
          _ -> chain monadic scrutinees alts'
    tupleParts count pat =
      case peelPattern pat of
        PTuple _ inner | length inner == count -> Just inner
        PWildcard -> Just (replicate count PWildcard)
        _ -> Nothing

-- | A @do@ block of the 'Maybe' monad inside the 'Option' monad of general
-- recursion. The two monads must not mix, so each bind is a match.
maybeStatements :: [DoStmt Expr] -> M Doc
maybeStatements statements =
  case map peelDoStmtSourceSpan statements of
    [DoExpr _ final] -> tailDoc True final
    DoBind _ pat value : rest -> do
      value' <- term value
      pat' <- patternDoc pat
      rest' <- maybeStatements rest
      pure ([matchHeader [value'], "| .none => pure .none"] <> hang ("| .some " <> T.unwords (atom pat') <> " =>") rest')
    DoLetDecls decls : rest -> withDecls True decls (maybeStatements rest)
    _ -> unsupported "do block"

-- | A statement list of the 'Maybe' monad as a Lean @do@ block.
plainStatements :: [DoStmt Expr] -> M Doc
plainStatements statements = ("do" :) . indent 2 . concat <$> mapM (statement . peelDoStmtSourceSpan) statements
  where
    statement item =
      case item of
        DoBind _ pat value -> do
          value' <- tailDoc False value
          pat' <- patternDoc pat
          pure (hang ("let " <> T.unwords pat' <> " ←") (if any ("let " `T.isPrefixOf`) (take 1 value') then parens value' else value'))
        DoLetDecls decls -> withDecls False decls (pure [])
        DoExpr _ value -> tailDoc False value
        _ -> unsupported "do statement"

-- | An expression as one term. A call in the 'Option' monad becomes a
-- nested action, @(← call)@.
term :: Expr -> M Doc
term expression =
  case peel expression of
    EVar name -> variable name []
    EInt _ _ value _ _ -> pure [T.pack (show value)]
    EString _ _ value _ -> pure [T.pack (show value)]
    EApp {} -> application expression
    EInfix left name right -> infixTerm left name right
    ECase {} -> do
      source <- gets workSource
      case recordUpdate source expression of
        Just (record, fields) -> do
          record' <- term record
          fields' <- forM fields $ \(field, value) -> hang (field <> " :=") <$> term value
          pure (recordDoc (T.unwords record' <> " with") fields' "")
        Nothing -> nested
    EIf {} -> nested
    ELetDecls {} -> nested
    EDo _ statements _ -> plainStatements statements
    ELambdaPats _ pats body -> do
      pats' <- mapM patternDoc pats
      before <- gets workEffect
      body' <- tailDoc False body
      after <- gets workEffect
      when (after && not before) (() <$ unsupported "general recursion in a lambda")
      pure (hang ("fun " <> T.unwords (concatMap atom pats') <> " =>") body')
    ETuple _ _ _ parts
      | Just components <- sequence parts -> do
          docs <- mapM term components
          pure (tupleDoc docs)
    EList _ _ _ elements -> do
      docs <- mapM term elements
      pure (listDoc docs)
    ERecordUpd value fields -> do
      value' <- term value
      fields' <- mapM fieldValue fields
      pure (recordDoc (T.unwords value' <> " with") fields' "")
    ERecordCon name fields _ -> do
      source <- gets workSource
      fields' <- mapM fieldValue fields
      case Map.lookup (nameText name) (sourceConstructors source) of
        Just (info, 0) -> typed info []
        Just (info, _) -> do
          useGlobal ("type:" <> dataName info)
          pure (parens (recordDoc "" fields' (" : " <> dataName info)))
        Nothing -> unsupported ("record " <> nameText name)
    ESectionL _ left name -> do
      left' <- term left
      operator <- operatorText name
      pure ["(" <> T.unwords (atom left') <> " " <> operator <> " ·)"]
    ESectionR _ name right -> do
      right' <- term right
      case Map.lookup (nameText name) operatorTerm of
        Just operator -> pure ["(· " <> operator <> " " <> T.unwords (atom right') <> ")"]
        Nothing -> hang "fun item =>" <$> variable name [["item"], right']
    EListComp _ element statements -> comprehension element statements
    other -> unsupported ("expression " <> shorten other)
  where
    typed info fields = do
      useGlobal ("type:" <> dataName info)
      pure (apply [dataName info <> "." <> "mk"] fields)
    -- A case, a condition, or a let that is not in tail position.
    nested = do
      before <- gets workEffect
      modify' (\work -> work {workEffect = False})
      plain <- tailDoc False expression
      effect <- gets workEffect
      if effect
        then do
          -- A branch has a call in the monad, so the branches are blocks.
          block <- tailDoc True expression
          pure (parens (prefixed "← " ("do" : indent 2 block)))
        else do
          modify' (\work -> work {workEffect = before})
          pure plain

-- | The type checker changes a record update to a case with one alternative.
-- The alternative binds each field and builds the record again. This function
-- finds the record and the changed fields.
recordUpdate :: Source -> Expr -> Maybe (Expr, [(Text, Expr)])
recordUpdate source expression =
  case peel expression of
    ECase _ record [alt]
      | PCon name _ pats <- peelPattern (caseAltPattern alt),
        Just (info, arity) <- Map.lookup (nameText name) (sourceConstructors source),
        isStructure info,
        Just binders <- mapM variableId pats,
        length binders == arity,
        UnguardedRhs _ _ body Nothing <- caseAltRhs alt,
        (EVar constructor, arguments) <- spine body [],
        nameText constructor == nameText name,
        length arguments == arity ->
          Just (record, [(field, argument) | ((Just field, _), binder, argument) <- zip3 (concatMap snd (dataConstructors info)) binders arguments, not (isVariable binder argument)])
    _ -> Nothing
  where
    variableId pat =
      case peelPattern pat of
        PVar name -> localId name
        _ -> Nothing
    spine current arguments =
      case peel current of
        EApp function' argument -> spine function' (argument : arguments)
        other -> (other, arguments)
    isVariable binder argument =
      case peel argument of
        EVar name | Just (EntityLocal identifier) <- resolvedNameEntity name -> identifier == binder
        _ -> False

fieldValue :: RecordField Expr -> M Doc
fieldValue field = do
  value <- term (recordFieldValue field)
  pure (hang (nameText (recordFieldName field) <> " :=") value)

recordDoc :: Text -> [Doc] -> Text -> Doc
recordDoc before fields after
  | all isOneLine fields && T.length joined <= 100 = [joined]
  | otherwise = ("{" <> (if T.null before then "" else " " <> before)) : indent 4 (commas fields) <> ["  " <> T.strip (after <> " }")]
  where
    joined = T.unwords (filter (not . T.null) ["{", before, T.intercalate ", " (concat fields), T.strip after, "}"])

commas :: [Doc] -> Doc
commas docs =
  case docs of
    [] -> []
    [final] -> final
    first : rest ->
      case reverse first of
        final : before -> reverse ((final <> ",") : before) <> commas rest
        [] -> commas rest

tupleDoc :: [Doc] -> Doc
tupleDoc docs
  | all isOneLine docs && T.length joined <= 100 = [joined]
  | otherwise = parens (commas docs)
  where
    joined = "(" <> T.intercalate ", " (concat docs) <> ")"

listDoc :: [Doc] -> Doc
listDoc docs
  | all isOneLine docs && T.length joined <= 100 = [joined]
  | otherwise =
      case commas docs of
        lines' -> case reverse (prefixed "[" lines') of
          final : before -> reverse ((final <> "]") : before)
          [] -> ["[]"]
  where
    joined = "[" <> T.intercalate ", " (concat docs) <> "]"

comprehension :: Expr -> [CompStmt] -> M Doc
comprehension element statements =
  case map peelCompStmtSourceSpan statements of
    [CompGen _ pat list] -> do
      source <- gets workSource
      if irrefutable source pat
        then do
          list' <- term list
          pat' <- patternDoc pat
          element' <- term element
          callee <- libraryCallee "GHC.Internal.Base.map"
          pure (apply callee [hang ("fun " <> T.unwords (atom pat') <> " =>") element', list'])
        else step (CompGen Nothing pat list) []
    first : rest -> step first rest
    [] -> listDoc . pure <$> term element
  where
    step first rest =
      case first of
        CompGen _ pat list -> do
          source <- gets workSource
          list' <- term list
          pat' <- patternDoc pat
          rest' <- comprehension element rest
          let miss = ["| _ => []" | not (irrefutable source pat)]
          callee <- libraryCallee "GHC.Internal.Data.Foldable.concatMap"
          pure (apply callee ["fun item => match item with" : indent 2 (hang ("| " <> flat pat' <> " =>") rest' <> miss), list'])
        CompGuard _ condition -> do
          condition' <- term condition
          rest' <- comprehension element rest
          pure (ifDoc condition' rest' ["[]"])
        CompLetDecls _ decls -> withDecls False decls (comprehension element rest)
        _ -> unsupported "list comprehension"

operatorText :: Name -> M Text
operatorText name =
  case Map.lookup (nameText name) operatorTerm of
    Just operator -> pure operator
    Nothing -> T.unwords <$> unsupported ("operator " <> nameText name)

infixTerm :: Expr -> Name -> Expr -> M Doc
infixTerm left name right
  | nameText name == "$" = application (EApp left right)
  | nameText name == "." = do
      let argument = "x"
      inner <- applyTo right [[argument]]
      outer <- applyTo left [inner]
      pure (hang ("fun " <> argument <> " =>") outer)
  | nameText name `Map.member` operatorTerm = do
      left' <- term left
      right' <- term right
      operator <- operatorText name
      pure (infixed operator left' right')
  | otherwise = do
      left' <- term left
      right' <- term right
      variable name [left', right']

application :: Expr -> M Doc
application expression = go expression []
  where
    go current arguments =
      case peel current of
        EApp function' argument -> go function' (argument : arguments)
        EInfix function' name argument | nameText name == "$" -> go function' (argument : arguments)
        EVar name
          | Just monadicName <- Map.lookup (rendered name) partialFunctional -> do
              isEffect <- or <$> mapM isPartialFunction arguments
              if isEffect
                then do
                  docs <- mapM functionArgument arguments
                  effectful (apply [monadicName] docs)
                else applyTo current =<< mapM term arguments
        _ -> applyTo current =<< mapM term arguments
    functionArgument argument = do
      isEffect <- isPartialFunction argument
      if isEffect then partialFunction argument else term argument

-- | Whether an argument is a function in the monad that lacks arguments.
isPartialFunction :: Expr -> M Bool
isPartialFunction expression = do
  work <- gets id
  let headOf current =
        case peel current of
          EApp inner _ -> headOf inner
          EVar name -> Just name
          _ -> Nothing
  pure $ case headOf expression of
    Just name
      | Just (EntityLocal identifier) <- resolvedNameEntity name,
        Just (LocalFunction lifted) <- Map.lookup identifier (workLocals work) ->
          Set.member lifted (factPartial (workFacts work))
      | Just key <- functionKey (workSource work) name -> Set.member key (factPartial (workFacts work))
    _ -> False

partialFunction :: Expr -> M Doc
partialFunction expression = go expression []
  where
    go current arguments =
      case peel current of
        EApp inner argument -> go inner (argument : arguments)
        EVar name -> do
          docs <- mapM term arguments
          (callee, _) <- calleeDoc name
          pure (apply callee docs)
        _ -> unsupported "function argument"

effectful :: Doc -> M Doc
effectful doc = do
  modify' (\work -> work {workEffect = True})
  pure (parens (prefixed "← " doc))

-- | Apply an expression to translated arguments.
applyTo :: Expr -> [Doc] -> M Doc
applyTo expression arguments =
  case peel expression of
    EVar name -> variable name arguments
    EApp function' argument -> do
      argument' <- term argument
      applyTo function' (argument' : arguments)
    ETuple _ _ _ [Nothing, Nothing] ->
      case arguments of
        [left, right] -> pure (tupleDoc [left, right])
        [left] -> pure ["(" <> T.unwords (atom left) <> ", ·)"]
        _ -> pure ["Prod.mk"]
    _ -> do
      function' <- term expression
      pure (apply function' arguments)

rendered :: Name -> Text
rendered = renderName

-- | The Lean code of a function of the source with its captures, and
-- whether it is in the monad.
calleeDoc :: Name -> M (Doc, Bool)
calleeDoc name = do
  work <- gets id
  case resolvedNameEntity name of
    Just (EntityLocal identifier)
      | Just (LocalFunction lifted) <- Map.lookup identifier (workLocals work) -> do
          let captures = Map.findWithDefault [] lifted (factCaptures (workFacts work))
          modify' (\current -> current {workUses = Set.insert lifted (workUses current), workLiftedUses = Set.insert lifted (workLiftedUses current), workLocalUses = workLocalUses current <> Set.fromList captures})
          docs <- forM captures $ \capture ->
            case Map.lookup capture (workLocals work) of
              Just (LocalVariable variable' _) -> pure [variable']
              _ -> unsupported "captured variable that is not in scope"
          pure (apply [nameInModule (workModule work) lifted] docs, Set.member lifted (factPartial (workFacts work)))
    _ -> do
      let key = fromMaybe (nameText name) (functionKey (workSource work) name)
      callee <- libraryCallee key
      pure (callee, Set.member key (factPartial (workFacts work)))

-- | The Lean name of a function, by its key.
libraryCallee :: Text -> M Doc
libraryCallee key = do
  modu <- gets workModule
  useGlobal key
  pure [nameInModule modu key]

-- | A name applied to arguments.
variable :: Name -> [Doc] -> M Doc
variable name arguments = do
  work <- gets id
  let source = workSource work
      text = nameText name
      call = do
        (callee, isPartial) <- calleeDoc name
        let doc = case callee of
              [line] | null arguments -> [line]
              _ -> apply' callee arguments
            -- Lean finds the termination argument only when the call has all
            -- its arguments.
            lacksOne = case (`Map.lookup` sourceFunctions source) =<< functionKey source name of
              Just info -> Map.member text terminationHint && length arguments + 1 == maximum (map (length . matchPats) (functionMatches info))
              Nothing -> False
        if isPartial
          then effectful doc
          else pure (if lacksOne then hang "fun item =>" (apply' callee (arguments <> [["item"]])) else doc)
      apply' callee arguments' =
        case (callee, arguments') of
          ([line], _) | all isOneLine arguments', T.length (T.unwords (line : concatMap atom arguments')) <= 100 -> [T.unwords (line : concatMap atom arguments')]
          _ -> callee <> indent 2 (concatMap atom arguments')
  case resolvedNameEntity name of
    Just (EntityLocal identifier) ->
      case Map.lookup identifier (workLocals work) of
        Just (LocalVariable lean _) -> do
          modify' (\current -> current {workLocalUses = Set.insert identifier (workLocalUses current)})
          pure (apply [lean] arguments)
        Just (LocalFunction _) -> call
        Nothing -> unsupported ("local name " <> text)
    _
      | text == "otherwise" -> pure ["true"]
      | text `elem` identityFunctions, [argument] <- arguments -> pure argument
      | Just owner <- Map.lookup text (sourceFields source) -> do
          useGlobal ("type:" <> owner)
          case arguments of
            [] -> pure [owner <> "." <> text]
            value : rest -> pure (apply [field value text] rest)
      | Just (info, _) <- Map.lookup text (sourceConstructors source) -> do
          useGlobal ("type:" <> dataName info)
          pure (apply [dataName info <> "." <> constructorField info text] arguments)
      | Just _ <- functionKey source name, Nothing <- Map.lookup (rendered name) libraryTerm, Map.notMember text operatorTerm -> call
      | text == "pure", [argument] <- arguments -> pure (apply [".some"] [argument])
      | Just constructor <- Map.lookup text libraryConstructor -> pure (apply [constructor] arguments)
      | Just lean <- Map.lookup (rendered name) libraryTerm -> pure (apply [lean] arguments)
      | Just operator <- Map.lookup text operatorTerm, [left, right] <- arguments -> pure (infixed operator left right)
      | Just operator <- Map.lookup text operatorTerm, [] <- arguments -> pure ["(· " <> operator <> " ·)"]
      | otherwise -> unsupported ("library name " <> rendered name <> origin)
      where
        origin = case resolvedNameEntity name of
          Just (EntityGlobal global) -> " of " <> globalNameModule global
          _ -> ""
        field value text' = T.unwords (atom value) <> "." <> text'

-- * Data types

-- | The code of a group of data types that use each other.
dataGroup :: Source -> [DataInfo] -> State Work Doc
dataGroup _ infos = do
  docs <- mapM declaration infos
  equalities <- if all (elem "Eq" . dataDerives) infos then equalityGroup infos else pure []
  orders <- concat <$> mapM order infos
  let body = concat docs
  pure ((if isMutual then ["mutual"] <> body <> ["end"] <> concat [["deriving instance Repr for " <> T.intercalate ", " (map dataName infos)]] else body) <> equalities <> orders)
  where
    isMutual = length infos > 1
    declaration info
      | isStructure info = do
          fields <- concat <$> forM (concatMap snd (dataConstructors info)) (\(name, ty) -> do
            doc <- fieldLeanType ty
            pure [fromMaybe "_" name <> " : " <> T.unwords doc])
          pure (docComment info <> ["structure " <> dataName info <> " where"] <> indent 2 fields <> derivingRepr info)
      | otherwise = do
          constructors <- forM (dataConstructors info) $ \(name, fields) -> do
            docs <- mapM (fieldLeanType . snd) fields
            pure ("| " <> name <> " : " <> T.concat [T.unwords (arrowAtom doc) <> " → " | doc <- docs] <> dataName info)
          pure (docComment info <> ["inductive " <> dataName info <> " where"] <> indent 2 constructors <> derivingRepr info)
    arrowAtom doc = if any ("→" `T.isInfixOf`) doc then parens doc else doc
    docComment info = ["/-- `" <> dataModule info <> "." <> dataName info <> "` -/"]
    derivingRepr info = ["  deriving Repr" | not isMutual, "Show" `elem` dataDerives info]
    order info
      | "Ord" `elem` dataDerives info,
        [(_, [(Just field, _)])] <- dataConstructors info =
          pure ["", "instance : Ord " <> dataName info <> " where", "  compare left right := compare left." <> field <> " right." <> field]
      | otherwise = pure []

-- | The functions for a derived 'Eq'. Lean can derive them, but for a nested
-- type it makes functions that a proof cannot unfold.
equalityGroup :: [DataInfo] -> State Work Doc
equalityGroup infos = do
  functions <- mapM equality infos
  let lists = Set.toList (Set.unions (map listElements infos))
      listFunctions =
        [ [ "def " <> name <> ".beqList : List " <> name <> " → List " <> name <> " → Bool",
            "  | [], [] => true",
            "  | left :: lefts, right :: rights => " <> name <> ".beq left right && " <> name <> ".beqList lefts rights",
            "  | _, _ => false"
          ]
        | name <- lists
        ]
      total = concat functions <> concat listFunctions
      isMutual = length infos > 1 || not (null lists)
  pure ([""] <> (if isMutual then ["mutual"] <> total <> ["end"] else total) <> concat [["", "instance : BEq " <> dataName info <> " := ⟨" <> dataName info <> ".beq⟩"] | info <- infos])
  where
    names = Set.fromList (map dataName infos)
    listElements info = Set.fromList [name | (_, fields) <- dataConstructors info, (_, ty) <- fields, Just name <- [listOf ty]]
    listOf ty =
      case peelTypeHead ty of
        TList _ _ [inner] | Just name <- plain inner -> Just name
        _ -> Nothing
    plain ty =
      case peelTypeHead ty of
        TCon name _ | Set.member (nameText name) names -> Just (nameText name)
        _ -> Nothing
    equality info = do
      arms <- forM (dataConstructors info) $ \(name, fields) -> do
        comparisons <- zipWithM (compareField info) [1 :: Int ..] (map snd fields)
        let constructor = "." <> constructorField info name
            variables side = [side <> T.pack (show index) | index <- [1 .. length fields]]
        pure ("  | " <> T.unwords (constructor : variables "l") <> ", " <> T.unwords (constructor : variables "r") <> " => " <> (if null comparisons then "true" else T.intercalate " && " comparisons))
      pure (["def " <> dataName info <> ".beq : " <> dataName info <> " → " <> dataName info <> " → Bool"] <> arms <> ["  | _, _ => false" | length (dataConstructors info) > 1])
    compareField info index ty
      | Just name <- plain ty = pure (name <> ".beq " <> left <> " " <> right)
      | Just name <- listOf ty = pure (name <> ".beqList " <> left <> " " <> right)
      | mentions ty = do
          _ <- unsupported ("derived equality of " <> dataName info)
          pure "false"
      | otherwise = pure ("(" <> left <> " == " <> right <> ")")
      where
        left = "l" <> T.pack (show index)
        right = "r" <> T.pack (show index)
    mentions ty = not (Set.disjoint names (typeNames ty))

typeNames :: Type -> Set Text
typeNames ty =
  case ty of
    TSourceSpan _ inner -> typeNames inner
    TParen inner -> typeNames inner
    TCon name _ -> Set.singleton (nameText name)
    TApp left right -> typeNames left <> typeNames right
    TList _ _ parts -> foldMap typeNames parts
    TTuple _ _ _ parts -> foldMap typeNames parts
    TFun _ left right -> typeNames left <> typeNames right
    _ -> Set.empty

-- * Files

files :: Source -> [Output] -> Facts -> [Generated]
files source outputs facts =
  [ Generated modu (render (fileHeader (sourceModules source) modu (importsOf modu) <> typeDocs modu <> functionDocs modu <> ["", "end " <> modu]))
  | modu <- modules
  ]
  where
    usedTypes = closeTypes (Set.fromList [name | output <- outputs, use <- Set.toList (outputUses output), Just name <- [T.stripPrefix "type:" use]])
    closeTypes names =
      let below = Set.fromList [name | info <- infosOf names, (_, fields) <- dataConstructors info, (_, ty) <- fields, name <- Set.toList (typeNames ty), Map.member name (sourceData source)]
       in if below `Set.isSubsetOf` names then names else closeTypes (names <> below)
    infosOf names = mapMaybe (`Map.lookup` sourceData source) (Set.toList names)
    typeInfos = infosOf usedTypes
    moduleOfFunction = Map.fromList [(outputName output, outputModule output) | output <- outputs]
    needs modu =
      Set.fromList $
        [dataModule info | output <- outputs, outputModule output == modu, use <- Set.toList (outputUses output), Just name <- [T.stripPrefix "type:" use], Just info <- [Map.lookup name (sourceData source)]]
          <> [other | output <- outputs, outputModule output == modu, use <- Set.toList (outputUses output), Just other <- [Map.lookup use moduleOfFunction]]
          <> [dataModule info | mine <- typeInfos, dataModule mine == modu, (_, fields) <- dataConstructors mine, (_, ty) <- fields, name <- Set.toList (typeNames ty), Just info <- [Map.lookup name (sourceData source)]]
    importsOf modu = Set.toList (Set.delete modu (needs modu))
    allModules = Set.toList (Set.fromList (map outputModule outputs <> map dataModule typeInfos))
    modules = concat [componentItems component | component <- stronglyConnComp [(modu, modu, importsOf modu) | modu <- allModules]]
    typeDocs modu =
      concat
        [ "" : fst (runState (dataGroup source (sortOn dataName infos)) (startWork source facts modu "a data type")) <> instances modu (map dataName infos)
        | component <- stronglyConnComp [(info, dataName info, concat [Set.toList (typeNames ty) | (_, fields) <- dataConstructors info, (_, ty) <- fields]) | info <- typeInfos, dataModule info == modu],
          let infos = componentItems component
        ]
    -- An instance comes directly after its type.
    instances modu names =
      concat
        [ "" : ("instance : " <> className <> " " <> instanceType info <> " where") : indent 2 (concat methods)
        | info <- sourceInstances source,
          instanceType info `elem` names,
          Just (className, classMethods) <- [Map.lookup (instanceClass info) libraryClass],
          let methods =
                [ fst (runState (methodDoc leanName matches) (startWork source facts modu ("instance " <> className)))
                | (name, _, matches) <- instanceMethods info,
                  Just leanName <- [Map.lookup name classMethods]
                ]
        ]
    methodDoc leanName matches =
      case matches of
        [match] -> do
          pats <- mapM patternDoc (matchPats match)
          body <- rhsDoc False (matchRhs match) noNext
          pure (hang (T.unwords (leanName : map T.unwords pats) <> " :=") body)
        _ -> unsupported "instance method with more than one equation"
    functionDocs modu =
      concat
        [ case component of
            AcyclicSCC output -> "" : outputDoc output
            CyclicSCC [output] -> "" : recursive output
            CyclicSCC group -> ["", "mutual"] <> concatMap ((<> [""]) . recursive) group <> ["end"]
        | component <- stronglyConnComp [(output, outputName output, Set.toList (outputUses output)) | output <- outputs, outputModule output == modu]
        ]
    recursive output = outputDoc output <> outputHint output

componentItems :: SCC a -> [a]
componentItems component =
  case component of
    AcyclicSCC item -> [item]
    CyclicSCC items -> items

fileHeader :: Set Text -> Text -> [Text] -> Doc
fileHeader package modu imports =
  [if Set.member modu package then "import Hs.Termination" else "import Hs"]
    <> map ("import " <>) imports
    <> [ "",
         "/-!",
         "# The Lean translation of `" <> modu <> "`",
         "",
         "`aihc-lean` wrote this file from the Haskell module. Do not edit it.",
         "Run `scripts/regenerate.sh` to write it again.",
         "-/",
         "",
         "set_option linter.unusedVariables false",
         "",
         "namespace " <> modu
       ]
    <> ["open " <> T.unwords opened | not (null opened)]
  where
    -- A name of a library has its module in front.
    opened = filter (`Set.member` package) imports
