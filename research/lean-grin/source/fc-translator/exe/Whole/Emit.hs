-- | Write a reduced System FC program as Lean code.
--
-- The translation evaluates an argument before a call. @Option@ models an
-- evaluation that can fail: @none@ is an error. The type of a function
-- @a -> b@ is @A → Option B@. A type application and a cast do nothing at run
-- time, and a newtype is an abbreviation, so a cast has no Lean code.
--
-- A named function takes all its parameters in one step. A function that calls
-- only functions that cannot fail has no @Option@ in its result.
--
-- A @let@ that the program does not always evaluate is a @Lazy@ value.
module Whole.Emit (LeanModule (..), emitProgram) where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf
import Aihc.Fc.Views (Arg, castedSpine)
import Aihc.Fc.Wired (unboxedTupleArity)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Data.ByteString qualified as BS
import Data.Char (chr, isAlpha, isAlphaNum, isAscii)
import Data.Foldable (toList)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Lean.Doc
import Whole.Reduce (typeEnvironment)
import Whole.Strict
import Whole.Term

data LeanModule = LeanModule
  { moduleName :: Text,
    moduleImports :: [Text],
    moduleText :: Text
  }

data Function = Function
  { functionName :: !Text,
    functionParameters :: ![Parameter],
    -- | The function cannot fail, so its result has no @Option@.
    functionTotal :: !Bool,
    -- | A recursive constant takes a parameter of type @Unit@.
    functionUnit :: !Bool
  }

data Parameter
  = TypeParameter !Binder
  | ValueParameter !Binder

data Constructor = Constructor
  { constructorName :: !Text,
    -- | The number of constructors of the type.
    constructorSiblings :: !Int,
    constructorFunction :: !Function
  }

data Local
  = -- | A value or a type.
    Plain !Text
  | -- | A value that the program can ignore.
    Delayed !Text
  | LocalFunction !Function

data Env = Env
  { envTypes :: !TypeEnv,
    envFunctions :: !(Map Name Function),
    envConstructors :: !(Map Name Constructor),
    envDemands :: !Signatures,
    envLocals :: !(Map Name Local),
    envUsed :: !(Set Text),
    -- | The functions of the recursive group, and the local values that use them.
    envRecursive :: !(Set Name)
  }

-- * Names

component :: Text -> Text
component text
  | simple && Set.notMember text keywords = text
  | otherwise = "«" <> text <> "»"
  where
    simple =
      case T.uncons text of
        Just (first, rest) -> (isAscii first && isAlpha first || first == '_' && T.length text > 1) && T.all (\c -> isAscii c && isAlphaNum c || c == '_' || c == '\'') rest
        Nothing -> False

keywords :: Set Text
keywords = Set.fromList ["abbrev", "at", "by", "class", "def", "deriving", "do", "else", "end", "example", "export", "extends", "extern", "for", "from", "fun", "have", "if", "import", "in", "inductive", "infix", "instance", "let", "local", "macro", "match", "matches", "mut", "mutual", "namespace", "nat_lit", "notation", "open", "opaque", "partial", "prefix", "private", "protected", "public", "rec", "return", "section", "set_option", "show", "structure", "syntax", "then", "theorem", "unsafe", "universe", "variable", "where", "with", "Type", "Prop", "Sort", "meta", "module", "finally", "try", "catch", "throw", "unless", "using", "calc", "suffices", "initialize", "noncomputable", "nomatch", "nofun", "break", "continue", "repeat", "while", "include", "omit", "elab", "attribute", "axiom", "forall", "exists", "mod_cast", "only", "leading_parser", "decreasing_by", "termination_by", "binder_predicate", "postfix", "infixl", "infixr", "scoped", "alias"]

-- | The names of Lean that the output uses.
reserved :: Set Text
reserved = Set.fromList ["some", "none", "Option", "Primop", "Lazy", "Unit", "true", "false", "share"]

nameModule :: Name -> Text
nameModule name =
  case nameOrigin name of
    OriginTop _ text -> text
    OriginLocal {} -> ""

leanModule :: Text -> Text
leanModule = T.intercalate "." . map component . T.splitOn "."

globalName :: Name -> Text
globalName name = leanModule (nameModule name) <> "." <> component (nameText name)

-- | Choose a Lean name for a local name.
bindText :: Env -> Text -> (Text, Env)
bindText env text = (chosen, env {envUsed = Set.insert chosen (envUsed env)})
  where
    base = case T.filter (\c -> isAscii c && isAlphaNum c || c == '_' || c == '\'') text of
      "" -> "v"
      other
        | T.all (`elem` ("_'0123456789" :: String)) (T.take 1 other) -> "x" <> other
        | otherwise -> other
    chosen = head (filter (`Set.notMember` envUsed env) (component base : [component (base <> "_" <> T.pack (show index)) | index <- [1 :: Int ..]]))

bindLocal :: (Text -> Local) -> Env -> Binder -> (Text, Env)
bindLocal local env binder =
  let (text, env') = bindText env (nameText (binderName binder))
   in (text, bindAs (local text) binder env')

bindAs :: Local -> Binder -> Env -> Env
bindAs local binder env =
  env
    { envLocals = Map.insert (binderName binder) local (envLocals env),
      envTypes = extendBinder (envTypes env) binder
    }

-- * Types

-- | A kind of runtime representations. Lean has no such types.
isErasedKind :: Type -> Bool
isErasedKind kind =
  case kind of
    TyCon name -> nameText name `elem` ["RuntimeRep", "Levity", "VecCount", "VecElem", "Multiplicity"]
    _ -> False

isErasedType :: Env -> Type -> Bool
isErasedType env ty =
  case ty of
    TyVar name -> maybe False isErasedKind (lookupBinderType (envTypes env) name)
    TyCon name -> nameSort name == SortDataConstructor || nameText name `elem` ["LiftedRep", "UnliftedRep", "ZeroBitRep"]
    TyApp function _ -> isErasedType env function
    _ -> False

leanKind :: Type -> Text
leanKind kind =
  case kind of
    TyFun _ _ argument result -> "(" <> leanKind argument <> " → " <> leanKind result <> ")"
    _ -> "Type"

leanType :: Env -> Type -> Text
leanType env ty = typeText env (reduceType (envTypes env) ty)

typeText :: Env -> Type -> Text
typeText env ty =
  case ty of
    TyVar name ->
      case Map.lookup name (envLocals env) of
        Just (Plain text) -> text
        _ -> "unsupported_type_variable_" <> nameText name
    TyCon name -> globalType name
    TyApp {} ->
      let (function, arguments) = typeSpine ty []
          kept = filter (not . isErasedType env) arguments
       in if null kept then typeText env function else "(" <> T.unwords (map (typeText env) (function : kept)) <> ")"
    TyFun _ _ argument result -> "(" <> typeText env argument <> " → Option " <> typeText env result <> ")"
    TyForAll binder body
      | isErasedKind (binderType binder) -> typeText (bindAs (Plain "_") binder env) body
      | otherwise ->
          let (text, inner) = bindLocal Plain env binder
           in "(∀ (" <> text <> " : " <> leanKind (binderType binder) <> "), " <> typeText inner body <> ")"
    TyEq {} -> "Unit"
    TyLit {} -> "Unit"

typeSpine :: Type -> [Type] -> (Type, [Type])
typeSpine ty arguments =
  case ty of
    TyApp function argument -> typeSpine function (argument : arguments)
    _ -> (ty, arguments)

globalType :: Name -> Text
globalType name
  | isPrimitiveType name = "Primop." <> component (nameText name)
  | otherwise = globalName name

-- | A type that the primitives file declares.
isPrimitiveType :: Name -> Bool
isPrimitiveType name = nameModule name == "GHC.Prim" || isJust (unboxedTupleArity name) || nameModule name == "GHC.Types" && nameText name == "Tuple1#"

-- | A primitive that gives an @Option@, because it fails for some arguments.
canFail :: ForeignCall -> Bool
canFail call = nameText (foreignCallName call) == "indexArray#"

-- * Expressions

-- | A term of the type of the expression, if the evaluation cannot fail.
total :: Env -> Expr -> Maybe Doc
total env expr =
  case expr of
    ExLit literal _ -> Just (leanLiteral env literal)
    ExCoercion {} -> Just ["()"]
    ExCast body _ -> total env body
    ExLam binder body ->
      let (text, inner) = bindLocal Plain env binder
       in Just (hang ("fun (" <> text <> " : " <> leanType env (binderType binder) <> ") =>") (tailTerm inner body))
    ExTyLam binder body
      | isErasedKind (binderType binder) -> total (bindAs (Plain "_") binder env) body
      | otherwise ->
          let (text, inner) = bindLocal Plain env binder
              header = "fun (" <> text <> " : " <> leanKind (binderType binder) <> ") =>"
           in case total inner body of
                Just term -> Just (hang header term)
                Nothing -> hang header <$> expand inner body
    ExLet (Bind binder rhs) body
      | not (used binder body) -> total env body
      | Just function <- localFunction env rhs -> do
          let (text, function', term) = function (nameText (binderName binder))
              inner = bindAs (LocalFunction function') binder env {envUsed = Set.insert text (envUsed env)}
          body' <- total inner body
          Just (hang ("let " <> text <> " :=") term <> body')
      | otherwise -> do
          term <- total env rhs
          letValue env binder term (`total` body)
    ExRec {} -> Nothing
    ExCase scrutinee binder alternatives -> do
      term <- total env scrutinee
      matchTerm env Nothing term binder alternatives total
    ExAbsurd {} -> Nothing
    ExForeignCall call types arguments
      | nameText (foreignCallName call) == "raise#" || canFail call -> Nothing
      | otherwise -> primitive env call types <$> mapM (total env) arguments
    ExVar {} -> spine
    ExApp {} -> spine
    ExTyApp {} -> spine
  where
    spine = do
      let (function, arguments) = castedSpine expr
          kept = filter (either (not . isErasedType env) (const True)) arguments
      arguments' <- mapM (either (Just . Left . leanType env) (fmap Right . total env)) kept
      case headOf env function of
        Known known ->
          case match known arguments' of
            Saturated term [] | functionTotal known -> Just term
            Saturated term rest | functionTotal known, all isLeft' rest -> Just (applyAll term rest)
            Partial term -> Just term
            _ -> Nothing
        Term term | all isLeft' arguments' -> Just (applyAll term arguments')
        _ -> Nothing
    isLeft' = either (const True) (const False)
    applyAll term rest = apply term [[ty] | Left ty <- rest]

-- | A type function whose body is not a value. If the body gives a function,
-- the Lean value takes the argument first.
expand :: Env -> Expr -> Maybe Doc
expand env body = do
  ty <- exprType (envTypes env) body
  argument <- functionArgument (envTypes env) ty
  let name = Name "s" SortValue (OriginLocal (Unique (negate (Set.size (envUsed env)))))
      binder = Binder name argument
      (text, inner) = bindLocal Plain env binder
  Just (hang ("fun (" <> text <> " : " <> leanType env argument <> ") =>") (tailTerm inner (ExApp body (ExVar name))))

-- | The argument of a function type, also below a newtype.
functionArgument :: TypeEnv -> Type -> Maybe Type
functionArgument types ty
  | Just (_, _, argument, _) <- viewFun types ty = Just argument
  | otherwise =
      case mapMaybe (\axiom -> applyRepresentationalAxiom types axiom ty) candidates of
        inner : _ -> functionArgument types inner
        [] -> Nothing
  where
    candidates = [axiom | axiom <- Map.elems (teAxioms types), axiomRole axiom == Representational, typeHead (axiomLeft axiom) == typeHead ty]

used :: Binder -> Expr -> Bool
used binder = exprMentionsFree (binderName binder)

data Head
  = Known !Function
  | Term !Doc
  | Lazily !Name !Text
  | Other

headOf :: Env -> Expr -> Head
headOf env function =
  case function of
    ExVar name ->
      case Map.lookup name (envLocals env) of
        Just (Plain text) -> Term [text]
        Just (Delayed text) -> Lazily name text
        Just (LocalFunction known) -> Known known
        Nothing
          | Just known <- Map.lookup name (envFunctions env) -> Known known
          | Just con <- Map.lookup name (envConstructors env) -> Known (constructorFunction con)
          | otherwise -> Term ["unsupported_name_" <> globalName name]
    _ -> Other

data Matched
  = -- | A call with all its arguments, and the arguments for its result.
    Saturated !Doc ![Either Text Doc]
  | -- | A function that waits for more arguments.
    Partial !Doc

-- | Give arguments to a function that has a name.
match :: Function -> [Either Text Doc] -> Matched
match function = go [] (functionParameters function)
  where
    call given = apply [functionName function] ([["()"] | functionUnit function] <> reverse given)
    go given parameters arguments =
      case (parameters, arguments) of
        ([], _) -> Saturated (call given) arguments
        (_ : rest, argument : others) -> go (either pure id argument : given) rest others
        (_, []) -> Partial (atom (missing given parameters))
    -- The Lean function takes one argument at a time.
    missing given parameters =
      case parameters of
        [] -> if functionTotal function then prefixed "some " (atom (call given)) else call given
        parameter : rest ->
          let text = "a" <> T.pack (show (length given))
           in case (parameter, rest) of
                (TypeParameter {}, _) -> hang ("fun " <> text <> " =>") (missing' ([text] : given) rest)
                (ValueParameter {}, []) -> hang ("fun " <> text <> " =>") (missing ([text] : given) [])
                (ValueParameter {}, _) -> hang ("fun " <> text <> " =>") (prefixed "some " (atom (missing ([text] : given) rest)))
    missing' given parameters =
      case parameters of
        [] | functionTotal function -> call given
        _ -> missing given parameters

-- | An @Option@ term for an expression.
tailTerm :: Env -> Expr -> Doc
tailTerm env expr =
  case expr of
    ExCast body _ -> tailTerm env body
    ExLet bind body -> letTerm env bind body tailTerm
    ExCase scrutinee binder alternatives ->
          value env scrutinee $ \env' term ->
            fromMaybe ["unsupported_case"] (matchTerm env' (Just ["none"]) term binder alternatives (\inner rhs -> Just (tailTerm inner rhs)))
    ExForeignCall call _ arguments
      | nameText (foreignCallName call) == "raise#" -> ["none"]
      | Nothing <- total env expr ->
          values env (map Right arguments) $ \env' terms ->
            let term = primitive env' call (foreignTypes expr) [argument | Right argument <- terms]
             in if canFail call then term else prefixed "some " (atom term)
    ExAbsurd scrutinee _ -> value env scrutinee (\_ _ -> ["none"])
    ExRec {} -> ["unsupported_rec"]
    _
      | Just term <- total env expr -> prefixed "some " (atom term)
      | otherwise -> application env expr
  where
    foreignTypes current =
      case current of
        ExForeignCall _ types _ -> types
        _ -> []

application :: Env -> Expr -> Doc
application env expr =
  case headOf env function of
    Known known ->
      values env arguments $ \_ terms ->
        case match known terms of
          Saturated term rest -> finish (functionTotal known) term rest
          Partial term -> prefixed "some " (atom term)
    Term term -> values env arguments (\_ terms -> curried term terms)
    Lazily {} -> value env function (\env' term -> values env' arguments (\_ terms -> curried term terms))
    Other -> value env function (\env' term -> values env' arguments (\_ terms -> curried term terms))
  where
    (function, allArguments) = castedSpine expr
    arguments = filter (either (not . isErasedType env) (const True)) allArguments
    finish isTotal term rest =
      case rest of
        []
          | isTotal -> prefixed "some " (atom term)
          | otherwise -> term
        _
          | isTotal -> curried (atom term) rest
          | otherwise -> bindTerm term "f" (curried ["f"] rest)
    curried term terms =
      case terms of
        [] -> prefixed "some " (atom term)
        [Right argument] -> apply term [argument]
        Left ty : rest -> curried (atom (apply term [[ty]])) rest
        Right argument : rest -> bindTerm (apply term [argument]) "f" (curried ["f"] rest)

bindTerm :: Doc -> Text -> Doc -> Doc
bindTerm term text body
  | isOneLine term = ("Option.bind " <> T.concat (atom term) <> " fun " <> text <> " =>") : body
  | otherwise = ["Option.bind"] <> indent 2 (parens term) <> ["  fun " <> text <> " =>"] <> body

-- | Evaluate the arguments from the first to the last.
values :: Env -> [Arg] -> (Env -> [Either Text Doc] -> Doc) -> Doc
values env arguments next = go env arguments []
  where
    go current rest done =
      case rest of
        [] -> next current (reverse done)
        Left ty : others -> go current others (Left (leanType current ty) : done)
        Right argument : others -> value current argument (\env' term -> go env' others (Right term : done))

-- | Evaluate an expression, and use its value.
value :: Env -> Expr -> (Env -> Doc -> Doc) -> Doc
value env expr next
  | Just term <- total env expr = next env term
  | otherwise =
      case expr of
        ExCast body _ -> value env body next
        ExVar name
          | Just (Delayed text) <- Map.lookup name (envLocals env) ->
              let (text', env') = bindText env (T.filter (/= '«') (T.filter (/= '»') text))
               in bindTerm [text <> ".force"] text' (next env' {envLocals = Map.insert name (Plain text') (envLocals env')} [text'])
        ExLet bind body -> letTerm env bind body (\inner rest -> value inner rest next)
        ExCase scrutinee binder alternatives
          | [_] <- toList alternatives -> single scrutinee binder alternatives
        ExForeignCall call types arguments
          | nameText (foreignCallName call) == "raise#" -> ["none"]
          | canFail call -> evaluated (tailTerm env expr)
          | otherwise -> values env (map Right arguments) $ \env' terms -> next env' (primitive env' call types [term | Right term <- terms])
        ExAbsurd {} -> tailTerm env expr
        _ -> evaluated (tailTerm env expr)
  where
    single scrutinee binder alternatives =
      value env scrutinee $ \env' term ->
        fromMaybe ["unsupported_case"] (matchTerm env' (Just ["none"]) term binder alternatives (\inner rhs -> Just (value inner rhs next)))
    evaluated term =
      let (text, env') = bindText env "v"
       in bindTerm term text (next env' [text])

-- | A @let@, and what comes after it.
letTerm :: Env -> Bind -> Expr -> (Env -> Expr -> Doc) -> Doc
letTerm env (Bind binder rhs) body next
  | not (used binder body) = next env body
  | Just function <- localFunction env rhs =
      let (text, function', term) = function (nameText (binderName binder))
          inner = bindAs (LocalFunction function') binder (recursiveToo env {envUsed = Set.insert text (envUsed env)})
       in define text "" term <> next inner body
  | Just term <- total env rhs = fromMaybe [] (letValue env binder term (\inner -> Just (next inner body)))
  | isForced =
      value env rhs $ \env' term -> fromMaybe [] (letValue env' binder term (\inner -> Just (next inner body)))
  | otherwise =
      let (text, inner) = bindLocal Delayed (recursiveToo env) binder
       in define text (" : Lazy " <> leanType env (binderType binder)) (hang "Lazy.delay fun _ =>" (tailTerm env rhs)) <> next inner body
  where
    recursion = not (Set.disjoint (envRecursive env) (valueNames rhs))
    recursiveToo inner
      | recursion = inner {envRecursive = Set.insert (binderName binder) (envRecursive inner)}
      | otherwise = inner
    -- Lean accepts a recursive call in a @let@ only below a function that keeps
    -- the order of partial results.
    define text ty term
      | recursion = ["share"] <> indent 2 (parens term) <> ["  fun " <> (if T.null ty then text else "(" <> text <> ty <> ")") <> " =>"]
      | otherwise = hang ("let " <> text <> ty <> " :=") term
    isForced =
      case demand (envDemands env) body of
        Diverges -> False
        Forces names -> Set.member (binderName binder) names

-- | Give a name to a term, if it has none.
letValue :: Env -> Binder -> Doc -> (Env -> Maybe Doc) -> Maybe Doc
letValue env binder term next
  | [line] <- term, isName line = next (bindAs (Plain line) binder env)
  | otherwise = do
      let (text, inner) = bindLocal Plain env binder
      body <- next inner
      Just (hang ("let " <> text <> " : " <> leanType env (binderType binder) <> " :=") term <> body)

isName :: Text -> Bool
isName = T.all (\c -> c `notElem` (" ()[]:,\"" :: String))

-- | A local function that takes all its parameters in one step.
localFunction :: Env -> Expr -> Maybe (Text -> (Text, Function, Doc))
localFunction env rhs
  | null [() | ValueParameter {} <- parameters] = Nothing
  | otherwise = Just $ \name ->
      let (text, env') = bindText env name
          (binders, inner) = bindParameters env' parameters
          term = total inner body
          function = Function text parameters (isJust term) False
          header = "fun " <> T.unwords binders <> " =>"
       in (text, function, hang header (fromMaybe (tailTerm inner body) term))
  where
    (parameters, body) = parametersOf rhs

-- | The parameters of a function, up to its last leading lambda.
parametersOf :: Expr -> ([Parameter], Expr)
parametersOf expr
  | null [() | ValueParameter {} <- parameters] = typeOnly expr
  | otherwise = trim parameters (length (dropWhileEnd' isType parameters))
  where
    parameters = fst (prefix expr)
    isType parameter = case parameter of
      TypeParameter {} -> True
      ValueParameter {} -> False
    dropWhileEnd' = List.dropWhileEnd
    trim _ count = takePrefix count expr
    typeOnly current = prefix current
    prefix current =
      case current of
        ExLam binder body -> let (rest, inner) = prefix body in (ValueParameter binder : rest, inner)
        ExTyLam binder body -> let (rest, inner) = prefix body in ([TypeParameter binder | not (isErasedKind (binderType binder))] <> rest, inner)
        _ -> ([], current)
    takePrefix :: Int -> Expr -> ([Parameter], Expr)
    takePrefix count current
      | count == 0 = ([], current)
      | otherwise =
          case current of
            ExLam binder body -> let (rest, inner) = takePrefix (count - 1) body in (ValueParameter binder : rest, inner)
            ExTyLam binder body
              | isErasedKind (binderType binder) -> takePrefix count body
              | otherwise -> let (rest, inner) = takePrefix (count - 1) body in (TypeParameter binder : rest, inner)
            _ -> ([], current)

bindParameters :: Env -> [Parameter] -> ([Text], Env)
bindParameters env parameters =
  case parameters of
    [] -> ([], env)
    TypeParameter binder : rest ->
      let (text, inner) = bindLocal Plain env binder
          (others, final) = bindParameters inner rest
       in (("(" <> text <> " : " <> leanKind (binderType binder) <> ")") : others, final)
    ValueParameter binder : rest ->
      let (text, inner) = bindLocal Plain env binder
          (others, final) = bindParameters inner rest
       in (("(" <> text <> " : " <> leanType env (binderType binder) <> ")") : others, final)

-- | Select an alternative for a value. The second argument is the term for a
-- constructor or a literal without an alternative. 'Nothing' means that the
-- result has no term for an error.
matchTerm :: Env -> Maybe Doc -> Doc -> Maybe Binder -> NonEmpty Alt -> (Env -> Expr -> Maybe Doc) -> Maybe Doc
matchTerm env missing term binder alternatives next =
  case binder of
    Just named | any (used named . altRhs) alternatives -> letValue env named term (\inner -> select inner (nameTerm inner named))
    _ -> select env term
  where
    nameTerm inner named =
      case Map.lookup (binderName named) (envLocals inner) of
        Just (Plain text) -> [text]
        _ -> term
    select inner scrutinee
      | [_] <- scrutinee = branch inner scrutinee
      | not (any isLiteral (toList alternatives)) = branch inner scrutinee
      | otherwise =
          let (text, inner') = bindText inner "scrut"
           in (hang ("let " <> text <> " :=") scrutinee <>) <$> branch inner' [text]
    branch inner scrutinee =
      case toList alternatives of
        [alternative] | AltDefault <- altCon alternative -> next inner (altRhs alternative)
        all'
          | any isLiteral all' -> choose inner scrutinee all'
          | otherwise -> do
              arms <- mapM (arm inner) (complete all')
              absent <- if covers all' then Just [] else hang "| _ =>" <$> missing
              Just (header scrutinee <> concat arms <> absent)
    header scrutinee
      | [line] <- scrutinee = [keyword <> " " <> line <> " with"]
      | otherwise = [keyword] <> indent 2 (suffixed " with" (parens scrutinee))
    -- If the scrutinee is a variable, Lean can give the local functions to the
    -- alternatives as new variables. Then it does not find the recursive calls.
    keyword
      | Set.disjoint (envRecursive env) (Map.keysSet (envLocals env)) = "match"
      | otherwise = "match (generalizing := false)"
    isLiteral alternative = case altCon alternative of
      AltLit {} -> True
      _ -> False
    -- A default alternative that nothing can reach is an error in Lean.
    covers all' = any ((== AltDefault) . altCon) all' || null all' || isComplete all'
    isComplete all' =
      let named = [con | AltData con <- map altCon all']
       in any (<= length named) [constructorSiblings con | Just con <- map (`Map.lookup` envConstructors env) named]
    complete all'
      | isComplete all' = [alternative | alternative <- all', altCon alternative /= AltDefault]
      | otherwise = all'
    choose inner scrutinee all' =
      case all' of
        [] -> missing
        alternative : rest ->
          case altCon alternative of
            AltDefault -> next inner (altRhs alternative)
            AltLit literal -> do
              yes <- next inner (altRhs alternative)
              no <- choose inner scrutinee (filter (not . isDefault) rest <> filter isDefault rest)
              Just (["if " <> flat (atom scrutinee) <> " = " <> flat (leanLiteral env literal) <> " then"] <> indent 2 (guarded yes) <> ["else"] <> indent 2 no)
            AltData {} -> Just ["unsupported_alternative"]
    isDefault alternative = altCon alternative == AltDefault
    arm inner alternative =
      case altCon alternative of
        AltData con -> do
          let (typeTexts, typed) = List.mapAccumL (\current one -> let (text, new) = bindLocal Plain current one in (new, text)) inner (altTypeBinders alternative) `swapped` ()
              (texts, scoped) = List.mapAccumL (field (altRhs alternative)) typed (altBinders alternative) `swapped` ()
          body <- next scoped (altRhs alternative)
          let name = maybe ("unsupported_constructor_" <> nameText con) constructorName (Map.lookup con (envConstructors env))
          Just (hang ("| " <> T.unwords (name : typeTexts <> texts) <> " =>") (guarded body))
        _ -> do
          body <- next inner (altRhs alternative)
          Just (hang "| _ =>" (guarded body))
    swapped (new, list) () = (list, new)
    field rhs current one
      | used one rhs = let (text, new) = bindLocal Plain current one in (new, text)
      | otherwise = (bindAs (Plain "_") one current, "_")
    -- The alternatives of an inner match must not end up in the outer one.
    guarded body
      | any ("match" `T.isInfixOf`) body = parens body
      | otherwise = body

primitive :: Env -> ForeignCall -> [Type] -> [Doc] -> Doc
primitive env call types arguments
  | nameText (foreignCallName call) == "dataToTagLarge#",
    ty : _ <- filter (not . isErasedType env) types,
    (TyCon name, _) <- typeSpine (reduceType (envTypes env) ty) [] =
      ["(Primop.tag (" <> globalName name <> ".ctorIdx " <> T.unwords (concatMap atom arguments) <> "))"]
  | CCall spec <- foreignCallConvention call = apply ["External." <> component (ccallSymbol spec)] arguments
  | otherwise =
      apply
        ["Primop." <> component (nameText (foreignCallName call))]
        ([[leanType env ty] | ty <- types, not (isErasedType env ty)] <> arguments)

leanLiteral :: Env -> Literal -> Doc
leanLiteral env literal =
  case literal of
    LitInt ty number -> ["(" <> T.pack (show number) <> " : " <> leanType env (representation ty "Int#") <> ")"]
    LitChar _ character -> ["(" <> T.pack (show (fromEnum character)) <> " : Primop.«Char#»)"]
    LitAddr _ bytes
      | BS.all (\byte -> byte >= 32 && byte < 127) bytes -> ["(Primop.addr " <> T.pack (show (map (chr . fromIntegral) (BS.unpack bytes))) <> ")"]
      | otherwise -> ["(Primop.addrBytes " <> T.pack (show (BS.unpack bytes)) <> ")"]
  where
    -- The literal has the runtime representation, and not the type.
    representation ty _ =
      case ty of
        TyCon name -> TyCon name {nameText = primitiveOf (nameText name), nameSort = SortTypeConstructor, nameOrigin = primOrigin name}
        _ -> ty
    primOrigin name = case nameOrigin name of
      OriginTop package _ -> OriginTop package "GHC.Prim"
      other -> other
    primitiveOf text = maybe text (<> "#") (T.stripSuffix "Rep" text)

-- * Declarations

-- | The first argument has the recursive functions that Lean cannot unfold.
emitProgram :: Set Text -> PackageId -> Map Name Type -> Program -> [LeanModule]
emitProgram partials package external program =
  [ LeanModule
      { moduleName = "Fc." <> name,
        moduleImports = "Primop.Recursion" : ["External.Foreign" | any (callsC . valBody) [declaration | declaration <- values', nameModule (valName declaration) == name]] <> importsOf name,
        moduleText = render (List.intercalate [""] (typeDocs name <> valueDocs name))
      }
  | name <- Set.toList modules
  ]
  where
    values' = [declaration | DeclVal declaration <- programDecls program]
    typeDecls = [declaration | DeclType declaration <- programDecls program, isWritten (typeName declaration)]
    isWritten name = not (isPrimitiveType name) && not (isErasedKind (TyCon name)) && nameText name `notElem` ["TYPE", "CONSTRAINT"]
    axioms = Map.fromList [(name, declaration) | DeclAxiom declaration <- programDecls program, axiomRole declaration == Representational, Just name <- [typeHead (axiomLeft declaration)]]
    modules = Set.fromList (map (nameModule . valName) values' <> map (nameModule . typeName) typeDecls)
    types = typeEnvironment package program
    base =
      Env
        { envTypes = types,
          envFunctions = Map.empty,
          envConstructors = Map.fromList (concatMap constructorsOf [declaration | DeclType declaration <- programDecls program]),
          envDemands = signatures values',
          envLocals = Map.empty,
          envUsed = reserved,
          envRecursive = Set.empty
        }
    externals = Map.fromList [(name, Function (globalName name) (typeParameters ty) False False) | (name, ty) <- Map.toList external]
    typeParameters ty =
      case ty of
        TyForAll binder body
          | isErasedKind (binderType binder) -> typeParameters body
          | otherwise -> TypeParameter binder : typeParameters body
        TyFun _ _ argument result -> ValueParameter (Binder (Name "x" SortValue (OriginLocal (Unique 0))) argument) : typeParameters result
        _ -> []
    valueGroups = stronglyConnComp [(declaration, valName declaration, Set.toList (valueNames (valBody declaration))) | declaration <- values']
    -- The functions, in the order of their dependencies.
    (written, _) = List.foldl' group ([], base {envFunctions = externals}) valueGroups
    group (done, env) component' =
      case component' of
        AcyclicSCC declaration ->
          let (parameters, body) = parametersOf (valBody declaration)
              (_, inner) = bindParameters env parameters
              function = Function (globalName (valName declaration)) parameters (isJust (total inner body)) False
              env' = env {envFunctions = Map.insert (valName declaration) function (envFunctions env)}
           in ((nameModule (valName declaration), valueDoc env' "def " declaration) : done, env')
        CyclicSCC declarations ->
          let functions =
                Map.fromList
                  [ (valName declaration, Function (globalName (valName declaration)) parameters False (null [() | ValueParameter {} <- parameters]))
                  | declaration <- declarations,
                    let (parameters, _) = parametersOf (valBody declaration)
                  ]
              env' = env {envFunctions = functions <> envFunctions env}
              recursion = env' {envRecursive = Map.keysSet functions}
              isPartial = any ((`Set.member` partials) . T.filter (`notElem` ("«»" :: String)) . globalName . valName) declarations
              docs
                | isPartial = map (valueDoc recursion "partial def ") declarations
                | otherwise = map ((<> ["partial_fixpoint"]) . valueDoc recursion "def ") declarations
              whole =
                case docs of
                  [doc] -> doc
                  _ -> ["mutual", ""] <> List.intercalate [""] docs <> ["", "end"]
           in ((nameModule (valName (head declarations)), whole) : done, env')
    valueDocs name = [doc | (moduleText', doc) <- reverse written, moduleText' == name]
    valueDoc env keyword declaration =
      let function = envFunctions env Map.! valName declaration
          (parameters, body) = parametersOf (valBody declaration)
          (texts, inner) = bindParameters env parameters
          result = leanType inner (resultType inner parameters (valType declaration))
          header =
            keyword
              <> functionName function
              <> T.concat (map (" " <>) (["(_ : Unit)" | functionUnit function] <> texts))
              <> " : "
              <> (if functionTotal function then result else "Option " <> result)
              <> " :="
          term = if functionTotal function then fromMaybe ["unsupported_total"] (total inner body) else tailTerm inner body
       in header : indent 2 term
    resultType env parameters ty =
      case parameters of
        [] | Just (binder, body) <- viewForAll (envTypes env) ty, isErasedKind (binderType binder) -> resultType env [] body
        [] -> ty
        parameter : rest ->
          case (viewForAll (envTypes env) ty, viewFun (envTypes env) ty) of
            (Just (binder, body), _)
              | isErasedKind (binderType binder) -> resultType env parameters body
              | TypeParameter own <- parameter -> resultType env rest (substType (binderName binder) (TyVar (binderName own)) body)
            (_, Just (_, _, _, result)) -> resultType env rest result
            _ -> ty
    constructorsOf declaration =
      [ ( conName con,
          Constructor
            { constructorName = name,
              constructorSiblings = length (typeCons declaration),
              constructorFunction = Function (if any isTypeParameter parameters then "@" <> name else name) parameters True False
            }
        )
      | con <- typeCons declaration,
        let name = globalType (typeName declaration) <> "." <> component (nameText (conName con))
            parameters = typeParameters (conType con)
      ]
    isTypeParameter parameter = case parameter of
      TypeParameter {} -> True
      ValueParameter {} -> False
    typeDocs name = concatMap typeGroup (stronglyConnComp [(declaration, typeName declaration, typeUses declaration) | declaration <- typeDecls, nameModule (typeName declaration) == name])
    typeUses declaration = Set.toList (foldMap (typeNames . conType) (typeCons declaration) <> maybe Set.empty (typeNames . axiomRight) (Map.lookup (typeName declaration) axioms))
    typeGroup component' =
      case component' of
        AcyclicSCC declaration -> [typeDoc declaration]
        CyclicSCC [declaration] -> [typeDoc declaration]
        CyclicSCC declarations -> [["mutual", ""] <> List.intercalate [""] (map typeDoc declarations) <> ["", "end"]]
    typeDoc declaration =
      case Map.lookup (typeName declaration) axioms of
        Just axiom ->
          let binders = [binder | binder <- axiomBinders axiom, not (isErasedKind (binderType binder))]
              (texts, inner) = bindParameters base (map TypeParameter binders)
           in ["abbrev " <> T.unwords (globalName (typeName declaration) : texts) <> " := " <> leanType inner (axiomRight axiom)]
        Nothing ->
          let binders = [binder | binder <- typeBinders declaration, not (isErasedKind (binderType binder))]
              (texts, inner) = bindParameters base (map TypeParameter binders)
           in ("inductive " <> T.unwords (globalName (typeName declaration) : texts) <> " where")
                : map (("  | " <>) . constructorDoc inner declaration) (typeCons declaration)
    constructorDoc env declaration con = go env (map binderName (typeBinders declaration)) (component (nameText (conName con))) (conType con)
      where
        go inner universal text ty =
          case ty of
            TyForAll binder body ->
              case universal of
                own : rest -> go inner rest text (substType (binderName binder) (TyVar own) body)
                []
                  | isErasedKind (binderType binder) -> go (bindAs (Plain "_") binder inner) [] text body
                  | otherwise ->
                      let (name, inner') = bindLocal Plain inner binder
                       in go inner' [] (text <> " (" <> name <> " : " <> leanKind (binderType binder) <> ")") body
            TyFun _ _ argument result -> go inner [] (text <> " (_ : " <> leanType inner argument <> ")") result
            _ -> text
    -- The modules that a module needs.
    importsOf name =
      Set.toList . Set.delete "" . Set.delete ("Fc." <> name) . Set.fromList $
        concat
          [ map importOf (Set.toList (typeNames ty) <> Set.toList valueReferences)
          | (ty, valueReferences) <-
              [(valType declaration, valueNames (valBody declaration)) | declaration <- values', nameModule (valName declaration) == name]
                <> [(ty, Set.empty) | declaration <- values', nameModule (valName declaration) == name, ty <- typesIn (valBody declaration)]
                <> [(conType con, Set.empty) | declaration <- typeDecls, nameModule (typeName declaration) == name, con <- typeCons declaration]
                <> [(axiomRight axiom, Set.empty) | declaration <- typeDecls, nameModule (typeName declaration) == name, Just axiom <- [Map.lookup (typeName declaration) axioms]]
          ]
    importOf name
      | isLocal name || nameSort name /= SortValue && isPrimitiveType name = ""
      | name `Map.member` external = "External." <> nameModule name
      | nameModule name `Set.member` modules = "Fc." <> nameModule name
      | otherwise = ""

callsC :: Expr -> Bool
callsC expr =
  case expr of
    ExForeignCall call _ _ | CCall {} <- foreignCallConvention call -> True
    _ -> any callsC (children expr)

typeNames :: Type -> Set Name
typeNames ty =
  case ty of
    TyCon name -> Set.singleton name
    TyVar {} -> Set.empty
    TyLit {} -> Set.empty
    TyApp function argument -> typeNames function <> typeNames argument
    TyFun _ _ argument result -> typeNames argument <> typeNames result
    TyForAll _ body -> typeNames body
    TyEq left right -> typeNames left <> typeNames right

-- | The types that an expression names.
typesIn :: Expr -> [Type]
typesIn expr = here <> concatMap typesIn (children expr)
  where
    here =
      case expr of
        ExTyApp _ ty -> [ty]
        ExLam binder _ -> [binderType binder]
        ExLet bind _ -> [binderType (bindBinder bind)]
        ExForeignCall _ types _ -> types
        _ -> []
