{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The names that the syntax uses with no name in the source: the methods
-- of literals, do blocks, lists, and arrow commands.
module Aihc.Resolve.SyntaxName
  ( noMethodBindingErrorName,
    overloadedIntegerSyntax,
    overloadedFractionalSyntax,
    primitiveOrOverloaded,
    numDecimalsIntegralValue,
    limitedFloatValue,
    overloadedStringConversion,
    exprSyntaxTermName,
    overloadedListsTermName,
    builtinSyntaxName,
    primitiveTypeName,
    rebindableIfName,
    resolvePatternLiteral,
    resolveNPlusKPattern,
    MatchSpan (..),
    matchName,
    syntaxTermAnnotation,
    monadCompSyntaxVar,
    overloadedListPattern,
    procMethods,
    doRecMethods,
    doMethodName,
    DoQualifier,
    doBindMethods,
  )
where

import Aihc.Parser.Syntax
import Aihc.Resolve.Monad
import Aihc.Resolve.Scope
import Aihc.Resolve.Span
import Aihc.Resolve.Syntax (primitiveLiteralTypeName)
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Types
import Control.Applicative ((<|>))
import Data.Char (isAlpha)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import Data.Text qualified as T

-- | The function that a missing instance method calls, as GHC does. Only
-- the built-in scope gives it. A module that cannot see it, such as a low
-- module of the base package, gets no name and no error here. The type
-- checker reports an error only if an instance needs the function.
noMethodBindingErrorName :: ResolveM (Maybe R.Name)
noMethodBindingErrorName = do
  info <- currentModuleInfo
  case builtinSyntaxTerm info name of
    found@(Found _) -> do
      at <- exprMatchSpan
      Just . matchName at NameVarId name <$> resolution (matchResolutionSpan at) (IdentifierNamed name) ResolutionNamespaceTerm found
    NotFound _ -> pure Nothing
  where
    name = "noMethodBindingError"

-- | An overloaded integer literal applies fromInteger to an Integer.
--
-- The literal also gets the Integer type, when the built-in scope has it.
overloadedIntegerSyntax :: ResolveM R.LiteralSyntax
overloadedIntegerSyntax = do
  at <- exprMatchSpan
  R.LiteralSyntaxOverloaded <$> integerTypeName at <*> syntaxTermName at "fromInteger"

-- | An overloaded fractional literal applies fromRational to a Rational.
--
-- The type of the Rational comes from the type of the method, so the
-- literal gets only the fromRational term.
overloadedFractionalSyntax :: ResolveM R.LiteralSyntax
overloadedFractionalSyntax = R.LiteralSyntaxOverloaded Nothing <$> exprSyntaxTermName "fromRational"

-- | The primitive type of a literal, if it has one. Else the literal is
-- overloaded.
primitiveOrOverloaded :: Maybe Text -> ResolveM R.LiteralSyntax -> ResolveM R.LiteralSyntax
primitiveOrOverloaded typeName overloaded =
  maybe overloaded (fmap R.LiteralSyntaxPrimitive . primitiveTypeName) typeName

-- | The integer value of a fractional literal under NumDecimals.
--
-- GHC's renamer changes a fractional literal with an integral value, such
-- as @1e12@, into an integer literal. The literal then has the type
-- @Num a => a@. The result is 'Nothing' without the extension or for a
-- value that is not integral.
numDecimalsIntegralValue :: FloatValue -> ResolveM (Maybe Integer)
numDecimalsIntegralValue value = do
  info <- currentModuleInfo
  let rational = floatValueToRational value
  pure $
    if NumDecimals `elem` moduleInfoExtensions info && denominator rational == 1
      then Just (numerator rational)
      else Nothing

-- | The value of a fractional literal with the given source text. The later
-- phases compute the exact number, and its size increases with the
-- exponent. Thus, a very large exponent is an error here, and the literal
-- becomes zero.
limitedFloatValue :: FloatValue -> Text -> ResolveM FloatValue
limitedFloatValue value text =
  direct $ \() -> case value of
    FloatValue _ expo base | abs expo > maxFloatExponent -> do
      sp <- currentSpan
      _ <- resolveFailure sp (IdentifierNamed text) ResolutionNamespaceTerm "the exponent of the literal is too large"
      pure (FloatValue 0 0 base)
    _ -> pure value
  where
    maxFloatExponent = 100000

-- | A fractional literal in a pattern with the limit of
-- 'limitedFloatValue' and the NumDecimals change of
-- 'numDecimalsIntegralValue'. The annotations of the literal stay.
numDecimalsLiteral :: Literal -> ResolveM Literal
numDecimalsLiteral lit =
  case lit of
    LitSourceSpan ann inner -> LitSourceSpan ann <$> numDecimalsLiteral inner
    LitFloat source TFractional text -> do
      value <- limitedFloatValue source text
      maybe (LitFloat value TFractional text) (\integer -> LitInt integer TInteger text) <$> numDecimalsIntegralValue value
    LitFloat source floatType text -> (\value -> LitFloat value floatType text) <$> limitedFloatValue source text
    _ -> pure lit

-- | OverloadedStrings applies fromString to a String literal.
--
-- The argument type comes from the type of the method, so the literal gets
-- only the fromString term. Without the extension a string literal keeps
-- its [Char] type and gets no name.
overloadedStringConversion :: ResolveM (Maybe R.Name)
overloadedStringConversion = do
  info <- currentModuleInfo
  if moduleInfoOverloadedStrings info
    then Just <$> exprSyntaxTermName "fromString"
    else pure Nothing

-- | The resolution of the Integer type in the built-in scope.
--
-- The result is 'Nothing' when the built-in scope does not have Integer.
-- A module without Integer then gives the literal only the fromInteger term.
integerTypeAnnotation :: Maybe SourceSpan -> ResolveM (Maybe ResolutionResult)
integerTypeAnnotation sp = do
  info <- currentModuleInfo
  case builtinIntegerType (moduleInfoBuiltins info) of
    NotFound _ -> pure Nothing
    resolved -> Just <$> resolution sp (IdentifierNamed "Integer") ResolutionNamespaceType resolved

-- | The name of a syntax term that the desugaring of an expression or a
-- statement applies.
--
-- The term comes from the built-in scope.
-- RebindableSyntax takes the term from the lexical scope instead.
exprSyntaxTermName :: Text -> ResolveM R.Name
exprSyntaxTermName name = do
  at <- exprMatchSpan
  syntaxTermName at name

-- | The spans of a syntax name of an expression: the current span for the
-- resolution and for the name.
exprMatchSpan :: ResolveM MatchSpan
exprMatchSpan = do
  sp <- currentSpan
  pure (MatchSpan sp sp)

-- | A syntax term that only OverloadedLists applies.
overloadedListsTermName :: Text -> ResolveM (Maybe R.Name)
overloadedListsTermName name = do
  info <- currentModuleInfo
  if moduleInfoOverloadedLists info
    then Just <$> exprSyntaxTermName name
    else pure Nothing

-- | The name of built-in list or tuple syntax.
builtinSyntaxName :: ResolutionNamespace -> Identifier -> ResolveM R.Name
builtinSyntaxName namespace identifier = do
  at <- exprMatchSpan
  matchName at NameConSym (displayIdentifier identifier)
    <$> resolution (matchResolutionSpan at) identifier namespace (Found EntitySyntax)

-- | The name of the type of a primitive literal.
primitiveTypeName :: Text -> ResolveM R.Name
primitiveTypeName name = do
  at <- exprMatchSpan
  matchName at NameConId name <$> primitiveLiteralTypeAnnotation (matchResolutionSpan at) name

-- | The resolution that names the type of a primitive literal.
primitiveLiteralTypeAnnotation :: Maybe SourceSpan -> Text -> ResolveM ResolutionResult
primitiveLiteralTypeAnnotation sp name = do
  info <- currentModuleInfo
  resolution sp (IdentifierNamed name) ResolutionNamespaceType (builtinType name (moduleInfoBuiltins info))

-- | RebindableSyntax gives an if expression the in-scope ifThenElse.
-- An ordinary if expression uses the built-in Bool and gets no name.
rebindableIfName :: ResolveM (Maybe R.Name)
rebindableIfName = do
  info <- currentModuleInfo
  if moduleInfoRebindableSyntax info
    then Just <$> exprSyntaxTermName "ifThenElse"
    else pure Nothing

-- | Resolve a literal pattern, or a negated literal pattern.
--
-- An overloaded integer pattern gets the syntax terms that compare it.
-- A string pattern gets them only under OverloadedStrings.
-- A primitive literal pattern gets the resolution of its primitive type.
resolvePatternLiteral :: Bool -> Literal -> ResolveM R.Pattern
resolvePatternLiteral negated sourceLit = do
  lit <- numDecimalsLiteral sourceLit
  patternSpan <- currentSpan
  let sp = literalSpan lit <|> patternSpan
      at = MatchSpan sp (patternSpan <|> sp)
  match <-
    case primitiveLiteralTypeName lit of
      Just typeName ->
        R.LiteralMatchPrimitive . matchName at NameConId typeName <$> primitiveLiteralTypeAnnotation sp typeName
      Nothing ->
        case peelLiteralSourceSpan lit of
          LitInt _ TInteger _ -> do
            integerType <- integerTypeName at
            overloaded at integerType "fromInteger"
          LitFloat _ TFractional _ -> overloaded at Nothing "fromRational"
          LitString _ _ -> do
            info <- currentModuleInfo
            if moduleInfoOverloadedStrings info
              then overloaded at Nothing "fromString"
              else pure R.LiteralMatchFixed
          _ -> pure R.LiteralMatchFixed
  pure ((if negated then R.PNegLit else R.PLit) match lit)
  where
    -- A negated literal pattern also negates the converted literal.
    overloaded at literalType conversion = do
      conversion' <- syntaxTermName at conversion
      negation <- if negated then Just <$> syntaxTermName at "negate" else pure Nothing
      equality <- syntaxTermName at "=="
      pure (R.LiteralMatchOverloaded (R.OverloadedLiteralMatch literalType conversion' negation equality))

-- | Resolve an n+k pattern with the names that its match uses.
--
-- The Haskell 98 Report gives the match of @n+k@ against @v@ as the test
-- @v >= fromInteger k@, and then @n@ binds to @v - fromInteger k@.
resolveNPlusKPattern :: R.UnqualifiedName -> Literal -> ResolveM R.Pattern
resolveNPlusKPattern name sourceLit = do
  lit <- numDecimalsLiteral sourceLit
  patternSpan <- currentSpan
  let sp = literalSpan lit <|> patternSpan
      at = MatchSpan sp (patternSpan <|> sp)
  match <-
    R.NPlusKMatch
      <$> integerTypeName at
      <*> syntaxTermName at "fromInteger"
      <*> syntaxTermName at ">="
      <*> syntaxTermName at "-"
  pure (R.PNPlusK match name lit)

-- | The spans of a syntax name that a pattern or an expression uses.
data MatchSpan = MatchSpan
  { -- | The span of the resolution: the literal, if it has a span.
    matchResolutionSpan :: Maybe SourceSpan,
    -- | The span of the name: the whole pattern or expression, which uses
    -- the name.
    matchNameSpan :: Maybe SourceSpan
  }

-- | The name of a syntax term that a pattern or an expression uses.
syntaxTermName :: MatchSpan -> Text -> ResolveM R.Name
syntaxTermName at name =
  matchName at kind name <$> syntaxTermAnnotation (matchResolutionSpan at) name
  where
    kind = if T.any isAlpha name then NameVarId else NameVarSym

-- | The name of the built-in Integer type, when the built-in scope has it.
integerTypeName :: MatchSpan -> ResolveM (Maybe R.Name)
integerTypeName at = fmap (matchName at NameConId "Integer") <$> integerTypeAnnotation (matchResolutionSpan at)

-- | A name that the resolver adds to a pattern or an expression for its
-- desugaring.
matchName :: MatchSpan -> NameType -> Text -> ResolutionResult -> R.Name
matchName at kind name result =
  R.Name Nothing kind name (fromMaybe noSourceSpan (matchNameSpan at)) Nothing (Just result)

-- | The innermost source span a literal's annotations carry.
literalSpan :: Literal -> Maybe SourceSpan
literalSpan = go Nothing
  where
    go ambient (LitSourceSpan ann inner) = go (pushSourceSpan ambient ann) inner
    go ambient _ = ambient

syntaxTermAnnotation :: Maybe SourceSpan -> Text -> ResolveM ResolutionResult
syntaxTermAnnotation sp name = do
  resolved <- resolveSyntaxTerm name
  resolution sp (IdentifierNamed name) ResolutionNamespaceTerm resolved

resolveSyntaxTerm :: Text -> ResolveM Resolution
resolveSyntaxTerm name = do
  scope <- currentScope
  info <- currentModuleInfo
  pure $
    if moduleInfoRebindableSyntax info
      then rebindableSyntaxTerm info scope name
      else builtinSyntaxTerm info name

builtinSyntaxTerm :: ModuleInfo -> Text -> Resolution
builtinSyntaxTerm info name =
  fromMaybe
    (NotFound "unknown built-in syntax term")
    (Map.lookup name (builtinSyntaxTerms (moduleInfoBuiltins info)))

rebindableSyntaxTerm :: ModuleInfo -> Scope -> Text -> Resolution
rebindableSyntaxTerm info scope name =
  case lookupTerm name scope of
    Found (EntityGlobal global)
      | globalNameModule global == "Prelude",
        not (moduleInfoExplicitPreludeImport info) ->
          NotFound "unbound"
    resolved -> resolved

-- | A variable that names a syntax term of a monad comprehension.
monadCompSyntaxVar :: Text -> ResolveM R.Expr
monadCompSyntaxVar name = do
  sp <- currentSpan
  ann <- syntaxTermAnnotation sp name
  pure (R.EVar ((R.mkName Nothing NameVarId name) {R.nameResolution = Just ann}))

-- | Under OverloadedLists, a list pattern @[p1, ..., pn]@ matches through
-- @toList@, as in GHC. The resolver only records the syntax terms: @toList@
-- for a match, and @fromListN@ for the expression of a bidirectional
-- pattern synonym. The type checker and the desugarer do the conversion.
overloadedListPattern :: [R.Pattern] -> ResolveM R.Pattern
overloadedListPattern items = do
  info <- currentModuleInfo
  if moduleInfoOverloadedLists info
    then do
      sp <- currentSpan
      let at = MatchSpan sp sp
      match <- R.ListMatch <$> syntaxTermName at "toList" <*> syntaxTermName at "fromListN"
      pure (R.PList (Just match) items)
    else pure (R.PList Nothing items)

-- | The methods of the desugaring of a @proc@ expression. Each proc
-- expression uses @arr@, @>>>@, and @first@. The other methods are only
-- for the commands that use them, as in GHC. Thus, with RebindableSyntax,
-- a module binds only the methods that its commands use.
procMethods :: Cmd -> ResolveM R.ProcMethods
procMethods command =
  R.ProcMethods
    <$> exprSyntaxTermName "arr"
    <*> exprSyntaxTermName ">>>"
    <*> exprSyntaxTermName "first"
    <*> method usesApp "app"
    <*> choice
    <*> method usesLoop "loop"
  where
    commands = subCommands command
    choice
      | any usesChoice commands =
          fmap Just (R.ProcChoice <$> exprSyntaxTermName "|||" <*> choiceConstructor "Left" <*> choiceConstructor "Right")
      | otherwise = pure Nothing
    -- A constructor is not rebindable syntax. Thus, it comes from the
    -- built-in scope, also with RebindableSyntax.
    choiceConstructor name = do
      at <- exprMatchSpan
      info <- currentModuleInfo
      matchName at NameConId name
        <$> resolution (matchResolutionSpan at) (IdentifierNamed name) ResolutionNamespaceTerm (builtinTerm name (moduleInfoBuiltins info))
    method uses name
      | any uses commands = Just <$> exprSyntaxTermName name
      | otherwise = pure Nothing
    usesApp part =
      case part of
        CmdArrApp _ HsHigherOrderApp _ -> True
        _ -> False
    usesChoice part =
      case part of
        CmdIf {} -> True
        CmdCase {} -> True
        _ -> False
    usesLoop part =
      case part of
        CmdDo stmts -> any (isRecStmt . peelDoStmtSourceSpan) stmts
        _ -> False
    isRecStmt stmt =
      case stmt of
        DoRecStmt {} -> True
        _ -> False

-- | A command and all the commands in it. A @proc@ expression in an
-- expression of the command has its own methods, thus its command is not
-- in the list.
subCommands :: Cmd -> [Cmd]
subCommands command =
  command : case command of
    CmdSourceSpan _ inner -> subCommands inner
    CmdArrApp {} -> []
    CmdInfix left _ right -> subCommands left <> subCommands right
    CmdDo stmts -> concatMap stmtCommands stmts
    CmdIf _ thenCommand elseCommand -> subCommands thenCommand <> subCommands elseCommand
    CmdCase _ alts -> concatMap (rhsCommands . caseAltRhs) alts
    CmdLet _ body -> subCommands body
    CmdLam _ body -> subCommands body
    CmdApp inner _ -> subCommands inner
    CmdPar inner -> subCommands inner
    CmdArrForm _ commands -> concatMap subCommands commands
  where
    stmtCommands stmt =
      case stmt of
        DoSourceSpan _ inner -> stmtCommands inner
        DoBind _ body -> subCommands body
        DoExpr body -> subCommands body
        DoLetDecls _ -> []
        DoRecStmt stmts -> concatMap stmtCommands stmts
    rhsCommands rhs =
      case rhs of
        UnguardedRhs _ body _ -> subCommands body
        GuardedRhss _ guardedRhss _ -> concatMap (subCommands . guardedRhsBody) guardedRhss

-- | The methods of the desugaring of a @rec@ statement: @mfix@ ties the
-- knot, @return@ gives the tuple of the group variables, and @>>=@ binds
-- that tuple for the statements that follow.
doRecMethods :: DoQualifier -> ResolveM R.DoRecMethods
doRecMethods qualifier =
  R.DoRecMethods
    <$> doSyntaxTermName qualifier "mfix"
    <*> doSyntaxTermName qualifier "return"
    <*> doSyntaxTermName qualifier ">>="

-- | The method that sequences a do statement.
--
-- A bind statement uses @>>=@ and an expression statement uses @>>@.
-- The last statement is the result of the block and gets no method.
-- Ordinary do notation uses the built-in Monad methods.
-- RebindableSyntax uses lexical lookup instead.
-- A qualified do block uses the methods of its module qualifier.
doMethodName :: DoQualifier -> Bool -> Text -> ResolveM (Maybe R.Name)
doMethodName qualifier isLast name
  | isLast = pure Nothing
  | otherwise = Just <$> doSyntaxTermName qualifier name

-- | The module qualifier of a qualified do block such as @M.do@. It is
-- 'Nothing' for an unqualified do block.
type DoQualifier = Maybe Text

-- | The name of a method of a do statement. An unqualified do block gets
-- the syntax term. QualifiedDo gives the block @M.do@ the term @M.name@
-- of the lexical scope, as in GHC. RebindableSyntax does not change this.
doSyntaxTermName :: DoQualifier -> Text -> ResolveM R.Name
doSyntaxTermName qualifier name =
  case qualifier of
    Nothing -> exprSyntaxTermName name
    Just moduleQualifier -> do
      at <- exprMatchSpan
      scope <- currentScope
      let resolved = resolveTermName scope (mkName (Just moduleQualifier) kind name)
      result <- resolution (matchResolutionSpan at) (IdentifierNamed name) ResolutionNamespaceTerm resolved
      pure (matchName at kind name result) {R.nameQualifier = Just moduleQualifier}
  where
    kind = if T.any isAlpha name then NameVarId else NameVarSym

-- | The methods of a bind statement. The statement gets the @fail@ method
-- when its pattern can fail to match. The type checker drops the method
-- when the constructors of the pattern make it irrefutable.
doBindMethods :: DoQualifier -> Bool -> R.Pattern -> ResolveM (Maybe R.DoBindMethods)
doBindMethods qualifier isLast pat
  | isLast = pure Nothing
  | otherwise = do
      failure <-
        if patternMayFail pat
          then Just <$> doSyntaxTermName qualifier "fail"
          else pure Nothing
      method <- doSyntaxTermName qualifier ">>="
      pure (Just (R.DoBindMethods method failure))

-- | Whether a pattern can fail to match, as far as its syntax tells. A
-- constructor pattern can fail here; the type checker knows the other
-- constructors of its type and makes the final decision.
patternMayFail :: R.Pattern -> Bool
patternMayFail pat =
  case pat of
    R.PSourceSpan _ inner -> patternMayFail inner
    R.PParen inner -> patternMayFail inner
    R.PAs _ inner -> patternMayFail inner
    R.PStrict inner -> patternMayFail inner
    R.PTypeSig inner _ -> patternMayFail inner
    R.PView _ inner -> patternMayFail inner
    R.PVar {} -> False
    R.PWildcard -> False
    R.PIrrefutable {} -> False
    R.PTypeBinder {} -> False
    R.PTypeSyntax {} -> False
    R.PTuple _ items -> any patternMayFail items
    R.PBuiltinCon (BuiltinTuple _ _) _ items -> any patternMayFail items
    _ -> True
