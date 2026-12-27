{-# LANGUAGE OverloadedStrings #-}

-- | Parse System FC text.
module Aihc.Fc.Parser
  ( FcParseError,
    parseProgram,
    renderParseError,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Pretty (globalReferences, reservedWords)
import Aihc.Fc.Syntax
import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Types (Unique (..))
import Control.Applicative ((<|>))
import Control.Monad (when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT, ask, local, runReaderT)
import Data.ByteString qualified as BS
import Data.Char (chr, digitToInt, isAlpha, isAlphaNum, isHexDigit, isSpace, ord)
import Data.Either (isLeft, lefts, partitionEithers)
import Data.Functor (($>))
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.MonoidMap qualified as MonoidMap
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import Data.Word (Word8)
import Text.Megaparsec (ParseErrorBundle, Parsec)
import Text.Megaparsec qualified as MP
import Text.Megaparsec.Char qualified as MPC
import Text.Megaparsec.Char.Lexer qualified as L

data ParserEnv = ParserEnv
  { -- | The package and module of each scope id in the text.
    parserScopes :: Map.Map Int (PackageId, Text),
    parserGlobals :: Map.Map Text Name,
    parserPrimitives :: Map.Map Name ForeignCall,
    parserCollect :: Bool
  }

type Parser = ReaderT ParserEnv (Parsec Void Text)

type FcParseError = ParseErrorBundle Text Void

parseProgram :: Text -> Either FcParseError Program
parseProgram input = do
  (scopes, body) <- parseScopeHeader input
  initial <- parseWith (ParserEnv scopes Map.empty Map.empty True) (space *> program <* MP.eof) "<system-fc>" body
  parseWith (ParserEnv scopes (globalReferences initial) Map.empty False) (space *> program <* MP.eof) "<system-fc>" body

renderParseError :: FcParseError -> String
renderParseError = MP.errorBundlePretty

parseWith :: ParserEnv -> Parser value -> String -> Text -> Either FcParseError value
parseWith scopes parser = MP.parse (runReaderT parser scopes)

parseScopeHeader :: Text -> Either FcParseError (Map.Map Int (PackageId, Text), Text)
parseScopeHeader = MP.parse parser "<system-fc-scope>"
  where
    parser = ((,) . toScopeTable <$> runReaderT (MP.many scopeDeclaration) (ParserEnv Map.empty Map.empty Map.empty True)) <*> MP.takeRest
    toScopeTable entries = Map.fromList [(scopeId, (package, moduleName)) | (scopeId, package, moduleName) <- entries]

scopeDeclaration :: Parser (Int, PackageId, Text)
scopeDeclaration =
  (,,)
    <$> (keyword "scope" *> int)
    <*> (PackageId <$> (symbol "=" *> stringLiteral))
    <*> qualifiedModuleName

program :: Parser Program
program = do
  primitives <- MP.option [] (MP.try (keyword "import" *> keyword "prims") *> importEntries primitiveEntry)
  let table = Map.fromList primitives
  when (Map.size table /= length primitives) (fail "duplicate primitive alias")
  local (\environment -> environment {parserPrimitives = table}) $ do
    imports <- foldr ($) emptyImports . concat <$> MP.many importGroup
    (\decls -> Program imports decls Map.empty) <$> MP.many declaration
  where
    emptyImports = Imports Map.empty Map.empty Map.empty Map.empty Map.empty MonoidMap.empty Map.empty Map.empty Map.empty

primitiveEntry :: Parser (Name, ForeignCall)
primitiveEntry = do
  alias <- localBinderName SortValue
  _ <- symbol "="
  dependencies <- MP.option [] parseForeignImportDependencies
  name <- topName SortValue
  ty <- symbol "::" *> fcType
  pure (alias, ForeignCall name Prim dependencies ty)

primitiveCallExpr :: Parser Expr
primitiveCallExpr = do
  _ <- keyword "prim"
  alias <- localBinderName SortValue
  primitives <- parserPrimitives <$> ask
  case Map.lookup alias primitives of
    Nothing -> fail "unknown primitive alias"
    Just call -> foreignCallArguments call

importGroup :: Parser [Imports -> Imports]
importGroup = do
  _ <- keyword "import"
  MP.choice
    [ keyword "headers" *> importEntries importedHeader,
      keyword "synonyms" *> importEntries importedSynonym,
      keyword "axioms" *> importEntries importedAxiom,
      keyword "type-binders" *> importEntries (importedBinder SortTypeVariable),
      keyword "value-binders" *> importEntries (importedBinder SortValue),
      keyword "strict-parameters" *> importEntries importedStrictParameters
    ]

importEntries :: Parser entry -> Parser [entry]
importEntries entry = entry `MP.sepBy1` symbol ";"

importedHeader :: Parser (Imports -> Imports)
importedHeader = do
  family <- MP.optional (keyword "family" *> brackets int)
  dataCons <- MP.optional (keyword "constructors" *> brackets (topName SortDataConstructor `MP.sepBy` symbol ","))
  strictFields <- constructorStrictFields
  representation <- constructorRepresentation
  name <- importedHeaderName
  ty <- symbol "::" *> fcType
  pure
    ( \imports ->
        imports
          { importHeaders = Map.insert name ty (importHeaders imports),
            importConRepresentations = if representation == HeapConstructor then importConRepresentations imports else Map.insert name representation (importConRepresentations imports),
            importConStrictFields =
              MonoidMap.adjust (strictFields <>) name (importConStrictFields imports),
            importDataCons = maybe (importDataCons imports) (\constructors -> Map.insert name constructors (importDataCons imports)) dataCons,
            importFamilies = maybe (importFamilies imports) (\arity -> Map.insert name arity (importFamilies imports)) family
          }
    )

importedStrictParameters :: Parser (Imports -> Imports)
importedStrictParameters = do
  name <- topName SortValue
  parameters <- brackets (((True <$ keyword "strict") MP.<|> (False <$ keyword "lazy")) `MP.sepBy` symbol ",")
  pure (\imports -> imports {importStrictParameters = Map.insert name parameters (importStrictParameters imports)})

importedSynonym :: Parser (Imports -> Imports)
importedSynonym = do
  name <- topName SortSynonym
  ty <- symbol "=" *> fcType
  pure (\imports -> imports {importSynonyms = Map.insert name ty (importSynonyms imports)})

importedBinder :: Sort -> Parser (Imports -> Imports)
importedBinder sort = do
  name <- localNameWithSort sort
  ty <- symbol "::" *> fcType
  pure (\imports -> imports {importBinders = Map.insert name ty (importBinders imports)})

importedAxiom :: Parser (Imports -> Imports)
importedAxiom = do
  name <- topName SortAxiom
  binders <- MP.many openPiBinder
  _ <- symbol ":"
  left <- fcType
  role <- parseAxiomRole
  right <- fcType
  let axiom = AxiomDecl Private name binders role left right
  pure (\imports -> imports {importAxioms = Map.insert name axiom (importAxioms imports)})

importedHeaderName :: Parser Name
importedHeaderName = topNameWithSort

declaration :: Parser Decl
declaration =
  MP.choice
    [ MP.try typeOrSynonym,
      MP.try axiomDeclaration,
      ruleDeclaration,
      valDeclaration
    ]

typeOrSynonym :: Parser Decl
typeOrSynonym = do
  vis <- optionalPub
  _ <- keyword "type"
  family <- MP.option False (True <$ keyword "family")
  name <- topName SortTypeConstructor
  binders <- MP.many openPiBinder
  _ <- symbol "::"
  result <- fcType
  roles <- MP.option [] roleList
  MP.choice
    [ do
        when family (fail "a type family has no right-hand side")
        _ <- symbol "="
        DeclSynonym
          . SynonymDecl vis name {nameSort = SortSynonym} binders result
          <$> fcType,
      DeclType
        . TypeDecl vis family name binders result (defaultRoles binders roles)
        <$> constructorBlock
    ]

constructorBlock :: Parser [ConDecl]
constructorBlock = braces (MP.many (constructorDecl <* MP.optional (symbol ";")))

constructorDecl :: Parser ConDecl
constructorDecl = do
  vis <- optionalPub
  strictFields <- constructorStrictFields
  representation <- constructorRepresentation
  name <- topName SortDataConstructor
  ty <- symbol "::" *> fcType
  pure (ConDecl vis name ty representation strictFields)

-- | The strict fields of a constructor: @strict [0, 2]@, or nothing when
-- every field is lazy.
constructorStrictFields :: Parser IntSet
constructorStrictFields =
  IntSet.fromList
    <$> MP.option [] (keyword "strict" *> brackets (int `MP.sepBy` symbol ","))

constructorRepresentation :: Parser ConRepresentation
constructorRepresentation =
  MP.choice
    [ UnboxedTupleConstructor <$ keyword "unboxed-tuple",
      keyword "unboxed-sum" *> (UnboxedSumConstructor <$> int <*> int),
      pure HeapConstructor
    ]

axiomDeclaration :: Parser Decl
axiomDeclaration = do
  vis <- optionalPub
  _ <- keyword "axiom"
  name <- topName SortAxiom
  binders <- MP.option [] (MP.try (MP.some openPiBinder))
  _ <- symbol ":"
  left <- fcType
  role <- parseAxiomRole
  DeclAxiom . AxiomDecl vis name binders role left <$> fcType

-- | A foreign call: @foreign {convention deps name :: type} @ty... arg...@.
-- Every type argument comes before the value arguments.
foreignCallExpr :: Parser Expr
foreignCallExpr = do
  _ <- keyword "foreign"
  call <- MP.between (symbol "{") (symbol "}") foreignCall
  foreignCallArguments call

foreignCallArguments :: ForeignCall -> Parser Expr
foreignCallArguments call = do
  arguments <- MP.many appArgument
  let (types, rest) = span isLeft arguments
  case partitionEithers rest of
    ([], values) -> pure (ExForeignCall call (lefts types) values)
    _ -> fail "a foreign call takes its type arguments before its value arguments"

foreignCall :: Parser ForeignCall
foreignCall = do
  convention <- callingConvention
  dependencies <- MP.option [] parseForeignImportDependencies
  name <- topName SortValue
  _ <- symbol "::"
  ForeignCall name convention dependencies <$> fcType

parseForeignImportDependencies :: Parser [ForeignImportDependency]
parseForeignImportDependencies =
  keyword "using"
    *> MP.between
      (symbol "[")
      (symbol "]")
      (foreignImportDependency `MP.sepBy1` symbol ",")

foreignImportDependency :: Parser ForeignImportDependency
foreignImportDependency =
  MP.choice
    [ ForeignAxiom <$> (keyword "axiom" *> topName SortAxiom),
      ForeignConstructor <$> (keyword "constructor" *> topName SortDataConstructor)
    ]

callingConvention :: Parser CallingConvention
callingConvention =
  MP.choice
    [ keyword "prim" $> Prim,
      makeCCall
        <$> (keyword "ccall" *> callTarget)
        <*> foreignSafety
        <*> stringLiteral
        <*> MP.between (symbol "[") (symbol "]") foreignSignature
    ]
  where
    makeCCall target safety foreignSymbol (arguments, result, effect) =
      CCall
        CCallSpec
          { ccallSymbol = foreignSymbol,
            ccallTarget = target,
            ccallSafety = safety,
            ccallArgumentTypes = arguments,
            ccallResultType = result,
            ccallEffect = effect
          }

callTarget :: Parser CCallTarget
callTarget = MP.option CCallFunction (MP.choice [keyword "address" $> CCallAddress, keyword "dynamic" $> CCallDynamic, keyword "wrapper" $> CCallWrapper, keyword "function-address" $> CCallFunctionAddress, keyword "export" $> CCallExport])

foreignSafety :: Parser ForeignSafety
foreignSafety =
  (keyword "unsafe" $> ForeignUnsafe)
    <|> (keyword "safe" $> ForeignSafe)
    <|> (keyword "interruptible" $> ForeignInterruptible)

foreignSignature :: Parser ([CAbiType], CAbiType, ForeignEffect)
foreignSignature =
  (,,)
    <$> cAbiType `MP.sepBy` symbol ","
    <*> (symbol "→" *> cAbiType)
    <*> (symbol ";" *> foreignEffect)

foreignEffect :: Parser ForeignEffect
foreignEffect = (keyword "pure" $> ForeignPure) <|> (keyword "real-world" $> ForeignRealWorld)

cAbiType :: Parser CAbiType
cAbiType =
  MP.choice
    [ keyword "Int8" $> CAbiInt8,
      keyword "Int16" $> CAbiInt16,
      keyword "Int32" $> CAbiInt32,
      keyword "Int64" $> CAbiInt64,
      keyword "Int" $> CAbiInt,
      keyword "Word8" $> CAbiWord8,
      keyword "Word16" $> CAbiWord16,
      keyword "Word32" $> CAbiWord32,
      keyword "Word64" $> CAbiWord64,
      keyword "Word" $> CAbiWord,
      keyword "Float" $> CAbiFloat,
      keyword "Double" $> CAbiDouble,
      keyword "Addr" $> CAbiAddr,
      keyword "HeapObject" $> CAbiHeapObject,
      keyword "Void" $> CAbiVoid
    ]

valDeclaration :: Parser Decl
valDeclaration = do
  vis <- optionalPub
  _ <- keyword "val"
  name <- topName SortValue
  spec <- inlineSpec
  _ <- symbol "::"
  ty <- fcType
  _ <- symbol "="
  body <- expression
  pure (DeclVal (ValDecl vis name ty body spec))

-- | @inline [2]@, @inlinable@, @noinline [~1]@, or nothing.
inlineSpec :: Parser InlineSpec
inlineSpec =
  MP.option InlineDefault $
    MP.choice
      [ keyword "inlinable" *> (InlineWhenUseful <$> activation),
        keyword "inline" *> (InlineAlways <$> activation),
        keyword "noinline" *> (InlineNever <$> MP.option NeverActive ruleActivationParser)
      ]
  where
    activation = MP.option AlwaysActive ruleActivationParser

-- | @rule "name" [2] Λ(a : k). λ(x : t). lhs = rhs :: type@.
ruleDeclaration :: Parser Decl
ruleDeclaration = do
  _ <- keyword "rule"
  name <- stringLiteral
  activation <- MP.option AlwaysActive ruleActivationParser
  typeBinders <- MP.many (MP.try (symbol "Λ" *> openTermBinder SortTypeVariable <* symbol "."))
  binders <- MP.many (MP.try (symbol "λ" *> openTermBinder SortValue <* symbol "."))
  lhs <- expression
  _ <- symbol "="
  rhs <- expression
  _ <- symbol "::"
  ty <- fcType
  pure (DeclRule (RuleDecl name activation typeBinders binders ty lhs rhs))

ruleActivationParser :: Parser RuleActivation
ruleActivationParser =
  MP.between (symbol "[") (symbol "]") $
    MP.choice
      [ symbol "~" *> (ActiveBefore <$> phaseNumber <|> pure NeverActive),
        ActiveAfter <$> phaseNumber
      ]
  where
    phaseNumber = lexeme (read <$> MP.some MPC.digitChar)

optionalPub :: Parser Vis
optionalPub = MP.option Private (keyword "pub" $> Pub)

roleList :: Parser [Role]
roleList = MP.some (symbol "@" *> roleTag)

roleTag :: Parser Role
roleTag =
  MP.choice
    [ symbol "N" $> Nominal,
      symbol "R" $> Representational,
      symbol "P" $> Phantom
    ]

parseAxiomRole :: Parser Role
parseAxiomRole =
  MP.choice
    [ symbol "~N" $> Nominal,
      symbol "~R" $> Representational,
      symbol "~P" $> Phantom
    ]

fcType :: Parser Type
fcType = forallType

forallType :: Parser Type
forallType =
  MP.choice
    [ flip (foldr TyForAll)
        <$> (symbol "∀" *> MP.some openPiBinder <* symbol ".")
        <*> forallType,
      flip (foldr TyExists)
        <$> (symbol "∃" *> MP.some openPiBinder <* symbol ".")
        <*> forallType,
      funType
    ]

funType :: Parser Type
funType = do
  left <- eqType
  MP.option left $ do
    representation <- scopedArrow
    TyFun representation representation left <$> funType

-- | An arrow on the @LiftedRep@ synonym. Like another name of the synonym,
-- it has a scope prefix, or no prefix when the short name is unambiguous.
scopedArrow :: Parser Type
scopedArrow = lexeme $ do
  scope <- MP.optional (MP.try scopeReference)
  _ <- MPC.string "→" <|> MPC.string "->"
  case scope of
    Just (package, moduleName) -> pure (TyCon (Name "LiftedRep" SortSynonym (OriginTop package moduleName)))
    Nothing -> do
      environment <- ask
      case Map.lookup "sLiftedRep" (parserGlobals environment) of
        Just name -> pure (TyCon name)
        Nothing
          | parserCollect environment -> pure (TyCon (Name "LiftedRep" SortSynonym (OriginLocal (Unique 0))))
          | otherwise -> fail "an arrow with no scope needs an unambiguous LiftedRep"

eqType :: Parser Type
eqType = do
  left <- appType
  MP.option left $ do
    _ <- MP.try (symbol "~" <* MP.notFollowedBy axiomRoleLetter)
    TyEq left <$> appType

axiomRoleLetter :: Parser Char
axiomRoleLetter = do
  letter <- MP.satisfy (`elem` ("NRP" :: String))
  following <- MP.optional (MP.lookAhead MP.anySingle)
  case following of
    Just character
      | identContinue character -> fail "role prefix"
    _ -> pure letter

appType :: Parser Type
appType = MP.try explicitFun <|> (foldl TyApp <$> typeAtom <*> MP.many (MP.try typeAtom))

explicitFun :: Parser Type
explicitFun =
  TyFun
    <$> (keyword "FUN" *> symbol "@" *> typeAtom)
    <*> (symbol "@" *> typeAtom)
    <*> typeAtom
    <*> typeAtom

typeAtom :: Parser Type
typeAtom =
  MP.choice
    [ parens fcType,
      typeLiteral,
      namedType
    ]
  where
    namedType = do
      name <- referenceName SortTypeVariable
      pure $ case nameOrigin name of
        OriginTop {} -> TyCon name
        OriginLocal {} -> TyVar name

-- | A type-level literal: its kind, then its value.
typeLiteral :: Parser Type
typeLiteral =
  TyLit <$> (keyword "lit" *> topReference) <*> tyLit

tyLit :: Parser TyLit
tyLit =
  MP.choice
    [ TyLitNat <$> integerLiteral,
      TyLitSymbol <$> stringLiteral,
      TyLitChar <$> charLiteral
    ]

openPiBinder :: Parser Binder
openPiBinder = parens (Binder <$> localBinderName SortTypeVariable <*> (symbol ":" *> fcType))

expression :: Parser Expr
expression =
  MP.choice
    [ lambdaExpr,
      typeLambdaExpr,
      strictLetExpr,
      letExpr,
      recExpr,
      caseExpr,
      absurdExpr,
      unpackExpr,
      castOrApp
    ]

lambdaExpr :: Parser Expr
lambdaExpr = flip (foldr ExLam) <$> (symbol "λ" *> MP.some (openTermBinder SortValue)) <*> (symbol "." *> expression)

typeLambdaExpr :: Parser Expr
typeLambdaExpr = flip (foldr ExTyLam) <$> (symbol "Λ" *> MP.some (openTermBinder SortTypeVariable)) <*> (symbol "." *> expression)

openTermBinder :: Sort -> Parser Binder
openTermBinder sort = parens (Binder <$> (MP.optional unusedMark *> localBinderName sort) <*> (symbol ":" *> fcType))

-- | The mark of a binder that its scope does not use: @(unused x : t)@.
-- The mark does not change the binder. The word is reserved, so a name
-- with this text has its unique, @unused{0}@, and is not the mark.
unusedMark :: Parser ()
unusedMark =
  MP.try . lexeme $ do
    _ <- MPC.string "unused"
    MP.notFollowedBy (MP.satisfy (\character -> identContinue character || character == '{'))

letExpr :: Parser Expr
letExpr = do
  _ <- keyword "let"
  bind <- (braces openBind <* keyword "in") <|> (openBind <* symbol ";")
  ExLet bind <$> expression

-- | A strict pattern binding is a case with one alternative:
-- @let! C (x : t) as (s : u) = e; body@.
strictLetExpr :: Parser Expr
strictLetExpr = do
  _ <- MP.try (symbol "let!")
  makeAlt <- altPattern
  binder <- MP.optional (keyword "as" *> openTermBinder SortValue)
  scrutinee <- symbol "=" *> expression <* symbol ";"
  body <- expression
  pure (ExCase scrutinee binder (makeAlt body NE.:| []))

recExpr :: Parser Expr
recExpr = ExRec <$> (keyword "rec" *> braces (MP.sepBy openBind (symbol ";"))) <*> (keyword "in" *> expression)

openBind :: Parser Bind
openBind = makeBind <$> localBinderName SortValue <*> (symbol ":" *> fcType) <*> (symbol "=" *> expression)
  where
    makeBind name ty = Bind (Binder name ty)

caseExpr :: Parser Expr
caseExpr =
  ExCase
    <$> (keyword "case" *> expression)
    <*> MP.optional (keyword "as" *> openTermBinder SortValue)
    <*> (keyword "of" *> braces ((NE.:|) <$> caseAlt <*> MP.many (symbol ";" *> caseAlt)))

absurdExpr :: Parser Expr
absurdExpr = ExAbsurd <$> (keyword "absurd" *> expression) <*> (keyword "return" *> parens fcType)

caseAlt :: Parser Alt
caseAlt = altPattern <*> (caseArrow *> expression)

-- | The head of an alternative, which waits for its right-hand side.
altPattern :: Parser (Expr -> Alt)
altPattern =
  MP.choice
    [ Alt AltDefault [] [] <$ symbol "_",
      Alt
        <$> (MP.try (AltLit <$> literal) <|> (AltData <$> topReference))
        <*> MP.many (symbol "@" *> openTermBinder SortTypeVariable)
        <*> MP.many (openTermBinder SortValue)
    ]

caseArrow :: Parser Text
caseArrow = symbol "→" <|> symbol "->"

castOrApp :: Parser Expr
castOrApp = do
  function <- appExpr
  MP.option function $ do
    _ <- symbol "▷"
    ExCast function <$> coercion

-- | Make a package of an existential type: @pack (∃(a : k). t) \@w e@.
packExpr :: Parser Expr
packExpr = ExPack <$> (keyword "pack" *> parens fcType) <*> (symbol "@" *> typeAtom) <*> exprAtom

-- | Open a package of an existential type:
-- @unpack (a : k) (x : t) = e; body@.
unpackExpr :: Parser Expr
unpackExpr =
  ExUnpack
    <$> (keyword "unpack" *> openPiBinder)
    <*> openTermBinder SortValue
    <*> (symbol "=" *> expression)
    <*> (symbol ";" *> expression)

literalExpr :: Parser Expr
literalExpr = ExLit <$> (keyword "lit" *> parens literal) <*> (symbol "::" *> typeAtom)

appExpr :: Parser Expr
appExpr = primitiveCallExpr <|> foreignCallExpr <|> packExpr <|> (foldl applyArg <$> exprAtom <*> MP.many appArgument)
  where
    applyArg function argument =
      case argument of
        Left ty -> ExTyApp function ty
        Right expr -> ExApp function expr

appArgument :: Parser (Either Type Expr)
appArgument =
  MP.choice
    [ Left <$> (symbol "@" *> typeAtom),
      Right <$> exprAtom
    ]

exprAtom :: Parser Expr
exprAtom =
  MP.choice
    [ ExCoercion <$> (keyword "coercion" *> parens coercion),
      parens expression,
      literalExpr,
      ExVar <$> referenceName SortValue
    ]

coercion :: Parser Coercion
coercion =
  MP.choice
    [ CoRefl <$> (keyword "refl" *> typeAtom),
      CoSym <$> (keyword "sym" *> parens coercion),
      CoTrans <$> (keyword "trans" *> parens coercion) <*> parens coercion,
      CoApp <$> (keyword "app-co" *> parens coercion) <*> parens coercion,
      CoNth <$> (keyword "nth-co" *> int) <*> parens coercion,
      CoLeft <$> (keyword "left-co" *> parens coercion),
      CoRight <$> (keyword "right-co" *> parens coercion),
      CoKind <$> (keyword "kind-co" *> parens coercion),
      CoFun <$> (keyword "fun-co" *> parens coercion) <*> parens coercion,
      CoForAll <$> (keyword "forall-co" *> openPiBinder) <*> parens coercion,
      CoTyConApp <$> (keyword "tycon-co" *> topReference) <*> MP.many (parens coercion),
      CoAxiom <$> (keyword "axiom-co" *> topReference) <*> MP.many (symbol "@" *> typeAtom),
      CoVar <$> referenceName SortValue
    ]

literal :: Parser Literal
literal =
  MP.choice
    [ flip LitInt <$> signedIntegerLiteral <*> (MPC.char '#' *> representationType),
      flip LitChar <$> charLiteral <*> (MPC.char '#' *> representationType),
      flip LitAddr <$> addrLiteral <*> (MPC.char '#' *> representationType)
    ]

representationType :: Parser Type
representationType = TyCon <$> referenceName SortValue

-- | Explicit local uniques distinguish locals from short global references.
referenceName :: Sort -> Parser Name
referenceName sort = MP.try topNameWithSort <|> MP.try unqualifiedTopName <|> MP.try (localNameWithSort sort)

topReference :: Parser Name
topReference = MP.try topNameWithSort <|> unqualifiedTopName

unqualifiedTopName :: Parser Name
unqualifiedTopName = lexeme $ do
  offset <- MP.getOffset
  start <- MP.getInput
  (raw, sort) <- printedName SortValue
  end <- MP.getOffset
  MP.notFollowedBy (MPC.char '{')
  environment <- ask
  let token = T.take (end - offset) start
  when (token `elem` reservedWords) (fail "reserved word")
  case Map.lookup token (parserGlobals environment) of
    Just name -> pure name
    Nothing
      | parserCollect environment -> pure (Name raw sort (OriginLocal (Unique 0)))
      | otherwise -> fail ("unknown or ambiguous global name " <> T.unpack token)

topNameWithSort :: Parser Name
topNameWithSort = topName SortValue

topName :: Sort -> Parser Name
topName defaultSort = lexeme (makeName <$> scopeReference <*> printedName defaultSort)
  where
    makeName (package, moduleName) (printed, sort) = Name printed sort (OriginTop package moduleName)

scopeReference :: Parser (PackageId, Text)
scopeReference = do
  scopeId <- L.decimal <* MPC.char '.'
  scopes <- parserScopes <$> ask
  case Map.lookup scopeId scopes of
    Just scope -> pure scope
    Nothing -> fail ("unknown scope " <> show scopeId)

-- | A printed top name. The letter before the name says its sort; see
-- 'Aihc.Fc.Pretty.prettyPrintedName'. An axiom name has no letter, and a
-- name with neither takes the sort of its position.
printedName :: Sort -> Parser (Text, Sort)
printedName defaultSort = do
  prefix <- MP.optional (MP.satisfy (`elem` ("tsvc" :: String)))
  -- The sort prefix sets a top name apart from a keyword, so a reserved
  -- word is a name after it.
  raw <- rawNameWith (isJust prefix)
  let sort =
        case prefix of
          Just 't' -> SortTypeConstructor
          Just 's' -> SortSynonym
          Just 'v' -> SortValue
          Just 'c' -> SortDataConstructor
          _ | "$ax$" `T.isPrefixOf` raw -> SortAxiom
          _ -> defaultSort
  pure (raw, sort)

rawName :: Parser Text
rawName = rawNameWith False

-- | A printed name. The flag says whether a reserved word is a name here.
rawNameWith :: Bool -> Parser Text
rawNameWith reservedAllowed =
  MP.choice
    [ "[]" <$ MPC.string "[]",
      MP.try tupleName,
      MP.try parenthesizedOperatorName,
      MP.try (identNameWith reservedAllowed),
      operatorName
    ]

-- | The name of a type constructor that is an operator, such as @(->)@,
-- carries its parentheses. Inside them a reserved operator is a name.
parenthesizedOperatorName :: Parser Text
parenthesizedOperatorName = do
  operator <- MP.between (MPC.char '(') (MPC.char ')') (MP.some (MP.satisfy (`elem` operatorNameCharacters)))
  pure (T.pack ('(' : operator <> ")"))

-- | Only a boxed tuple has a name of its own shape. An unboxed one is named
-- after its type constructor, @Tuple2#@ and so on, which lexes as an
-- identifier.
tupleName :: Parser Text
tupleName = boxedTupleName

boxedTupleName :: Parser Text
boxedTupleName = makeTuple <$> MP.between (MPC.char '(') (MPC.char ')') (MP.many (MPC.char ','))
  where
    makeTuple commas = T.pack ('(' : commas <> ")")

identName :: Parser Text
identName = identNameWith False

identNameWith :: Bool -> Parser Text
identNameWith reservedAllowed = do
  first <- MP.satisfy identStart
  rest <- MP.many (MP.satisfy identContinue)
  listSuffix <- MP.option "" (MPC.string "[]")
  let value = T.pack (first : rest) <> listSuffix
  following <- MP.optional (MP.lookAhead MP.anySingle)
  case following of
    Just next
      | first == '$' && next `elem` operatorNameCharacters && value == "$" -> fail "operator"
      -- A local named after a reserved word always carries its unique.
      | value `elem` reservedWords && next == '{' -> pure value
    _
      | value `elem` reservedWords && not reservedAllowed -> fail "reserved word"
      | first == '$' -> (value <>) <$> generatedNameTail
      | otherwise -> pure value

-- | The rest of a generated name. The compiler builds such a name from the
-- names it stands for, so @$fFunctor(->)r@, @$c==@, and
-- @$ax$aihc-base-4.21.2.0:GHC.IsList.Item$ByteArray@ all occur. The tail
-- runs over identifier characters, operator characters, and balanced
-- parentheses, and stops at white space or an unbalanced delimiter.
generatedNameTail :: Parser Text
generatedNameTail = T.concat <$> MP.many segment
  where
    segment =
      MP.choice
        [ T.pack <$> MP.some (MP.satisfy identContinue),
          T.pack <$> MP.some (MP.satisfy (`elem` operatorNameCharacters)),
          "[]" <$ MPC.string "[]",
          group
        ]
    group = (\inner -> "(" <> inner <> ")") <$> MP.between (MPC.char '(') (MPC.char ')') (T.concat <$> MP.many groupSegment)
    groupSegment =
      MP.choice
        [ T.pack <$> MP.some (MP.satisfy (\character -> character `notElem` ("()" :: String) && not (isSpace character))),
          group
        ]

operatorName :: Parser Text
operatorName = do
  value <- T.pack <$> MP.some (MP.satisfy (`elem` operatorNameCharacters))
  if value `elem` reservedOperators
    then fail "reserved operator"
    else pure value

reservedOperators :: [Text]
reservedOperators = ["=", "::", "→", "->", "~", "@", "▷", "|"]

localBinderName :: Sort -> Parser Name
localBinderName = localNameWithSort

localNameWithSort :: Sort -> Parser Name
localNameWithSort sort = lexeme (makeName <$> rawName <*> MP.option 0 bracesInt)
  where
    makeName text unique = Name text sort (OriginLocal (Unique unique))

bracesInt :: Parser Int
bracesInt = MP.between (MPC.char '{') (MPC.char '}') L.decimal

defaultRoles :: [Binder] -> [Role] -> [Role]
defaultRoles binders roles
  | null roles && not (null binders) = replicate (length binders) Representational
  | otherwise = roles

-- Lexer

space :: Parser ()
space = lift (L.space MPC.space1 (L.skipLineComment "--") (L.skipBlockComment "{-" "-}"))

lexeme :: Parser a -> Parser a
lexeme parser = parser <* space

symbol :: Text -> Parser Text
symbol value = lexeme (MPC.string value)

-- | A keyword only matches when the identifier stops there. The whole
-- match backtracks, as a longer identifier may begin with a keyword:
-- @case letter as ...@ opens with the keyword @let@ but names a binder.
keyword :: Text -> Parser Text
keyword value = MP.try . lexeme $ do
  _ <- MPC.string value
  following <- MP.optional (MP.lookAhead MP.anySingle)
  case following of
    Just character
      | identContinue character -> fail "keyword prefix"
      -- A local name with the text of a keyword has its unique, as
      -- @pack{0}@. It is a name and not the keyword.
      | character == '{' -> fail "keyword prefix"
    _ -> pure value

int :: Parser Int
int = lexeme L.decimal

integerLiteral :: Parser Integer
integerLiteral = lexeme L.decimal

-- | An integer literal with an optional leading minus, as the printer
-- writes a negative @Int#@ that constant folding produced.
signedIntegerLiteral :: Parser Integer
signedIntegerLiteral = lexeme (MP.option id (negate <$ MPC.char '-') <*> L.decimal)

stringLiteral :: Parser Text
stringLiteral = lexeme (T.pack <$> MP.between (MPC.char '"') (MPC.char '"') (MP.many stringChar))

addrLiteral :: Parser BS.ByteString
addrLiteral = lexeme (BS.pack <$> MP.between (MPC.char '"') (MPC.char '"') (MP.many addrByte))

charLiteral :: Parser Char
charLiteral = lexeme (MP.between (MPC.char '\'') (MPC.char '\'') charLiteralValue)

charLiteralValue :: Parser Char
charLiteralValue =
  MP.choice
    [ bracedHexChar,
      MP.satisfy (\character -> character /= '\'' && character /= '\\'),
      MPC.string "\\\\" $> '\\',
      MPC.string "\\'" $> '\'',
      MPC.string "\\n" $> '\n'
    ]

bracedHexChar :: Parser Char
bracedHexChar = do
  _ <- MPC.string "\\x{"
  value <- L.hexadecimal
  _ <- MPC.char '}'
  if value <= fromEnum (maxBound :: Char)
    then pure (chr value)
    else fail "character literal is outside the character range"

stringChar :: Parser Char
stringChar =
  MP.choice
    [ -- A symbol literal holds any character, so a string carries the
      -- braced escape that a character literal uses as well as the
      -- two-digit byte escape that an address literal writes.
      MP.try bracedHexChar,
      hexChar,
      MP.satisfy (\character -> character /= '"' && character /= '\\'),
      MPC.string "\\\\" $> '\\',
      MPC.string "\\\"" $> '"',
      MPC.string "\\'" $> '\'',
      MPC.string "\\n" $> '\n'
    ]

addrByte :: Parser Word8
addrByte =
  MP.choice
    [ hexByte,
      fromIntegral . ord <$> MP.satisfy (\character -> character /= '"' && character /= '\\'),
      MPC.string "\\\\" $> 92,
      MPC.string "\\\"" $> 34,
      MPC.string "\\n" $> 10
    ]

hexChar :: Parser Char
hexChar = chr . fromIntegral <$> hexByte

hexByte :: Parser Word8
hexByte = makeByte <$> (MPC.string "\\x" *> MP.satisfy isHexDigit) <*> MP.satisfy isHexDigit
  where
    makeByte high low = fromIntegral (digitToInt high * 16 + digitToInt low)

qualifiedModuleName :: Parser Text
qualifiedModuleName = lexeme (T.intercalate "." <$> ((:) <$> identName <*> MP.many (MPC.char '.' *> identName)))

parens :: Parser a -> Parser a
parens = MP.between (symbol "(") (symbol ")")

braces :: Parser a -> Parser a
braces = MP.between (symbol "{") (symbol "}")

brackets :: Parser a -> Parser a
brackets = MP.between (symbol "[") (symbol "]")

identStart :: Char -> Bool
identStart character = isAlpha character || character == '_' || character == '$'

identContinue :: Char -> Bool
identContinue character = isAlphaNum character || character `elem` ("_$#'" :: String)

operatorNameCharacters :: [Char]
operatorNameCharacters = "!#$%&*+./<=>?@\\^|-~:"
