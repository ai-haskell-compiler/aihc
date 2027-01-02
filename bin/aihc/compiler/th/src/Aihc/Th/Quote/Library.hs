{-# LANGUAGE OverloadedStrings #-}

-- | The modules of the quote library, and the calls of its functions.
module Aihc.Th.Quote.Library
  ( quoteAlias,
    quoteBaseAlias,
    quoteLibraryModules,
    quoteImports,
    qualifiedImport,
    unsupportedQuote,
    invisibleSpecificity,
    patternLiteral,
    fractionalLiteralFunction,
    rationalExpression,
    byteList,
    nonEmpty,
    builder,
    isConstructorType,
    literal,
    integer,
    stringLiteral,
    constructorText,
    call,
    library,
    maybeConstructor,
    libraryConstructor,
    withoutAnnotations,
  )
where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Pretty ()
import Aihc.Parser.Syntax
import Aihc.Resolve.Syntax qualified as R
import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Prettyprinter (layoutCompact, pretty)
import Prettyprinter.Render.Text (renderStrict)

-- | The alias of the modules that the new expressions refer to.
quoteAlias :: Text
quoteAlias = "AihcQuoteLibrary"

-- | The alias of the module that gives the constructors of @Maybe@. Some
-- functions of the library take an optional argument.
quoteMaybeAlias :: Text
quoteMaybeAlias = "AihcQuoteMaybe"

-- | The alias of the import that gives the function that stops a quote
-- outside the subset.
quoteErrorAlias :: Text
quoteErrorAlias = "AihcQuoteError"

-- | The alias of the module that gives @asTypeOf@. The expression that
-- replaces a quote outside the subset uses it.
quoteBaseAlias :: Text
quoteBaseAlias = "AihcQuoteBase"

-- | The modules of the quote library. They are in @aihc-internal@, as the
-- names that GHC gives to a quote are in @ghc-internal@. Thus, a package
-- can use a quote when @aihc-internal@ is below it, also when it does not
-- depend on @template-haskell@. An example is @quote-quot@, which depends
-- only on @template-haskell-lift@.
quoteLibraryModules :: [Text]
quoteLibraryModules =
  [ "GHC.Internal.TH.Lib",
    "GHC.Internal.TH.Syntax",
    "GHC.Internal.TH.Lift"
  ]

-- | The package of 'quoteLibraryModules'.
quoteLibraryPackage :: Text
quoteLibraryPackage = "aihc-internal"

-- | The imports that give the names of the new expressions. The functions
-- of @GHC.Internal.TH.Lib@ have the types of
-- @Language.Haskell.TH.Lib.Internal@, not of the public module.
--
-- The imports of the quote library name its package. A different package
-- can have modules with the same names, as @ghc-lib-parser@ has.
quoteImports :: [ImportDecl]
quoteImports =
  [(qualified quoteAlias name) {importDeclPackage = Just quoteLibraryPackage} | name <- quoteLibraryModules]
    <> [ qualified quoteMaybeAlias "Data.Maybe",
         qualified quoteErrorAlias "GHC.Err",
         qualified quoteBaseAlias "GHC.Base"
       ]
  where
    qualified = qualifiedImport . Just

-- | A qualified import of a whole module, with an optional alias.
qualifiedImport :: Maybe Text -> Text -> ImportDecl
qualifiedImport alias name =
  ImportDecl
    { importDeclSourceSpan = noSourceSpan,
      importDeclLevel = Nothing,
      importDeclPackage = Nothing,
      importDeclSourcePragma = Nothing,
      importDeclSafe = False,
      importDeclQualified = True,
      importDeclQualifiedPost = False,
      importDeclModule = name,
      importDeclAs = alias,
      importDeclSpec = Nothing
    }

-- | The expression that replaces a quote outside the subset. When the
-- program uses the quote, it stops with a message that names the construct
-- outside the subset and shows the quote.
-- The program can have such a quote and not use it, as with GHC.
--
-- The original quote stays as the second argument of @asTypeOf@. The
-- program does not evaluate it. But the type checker gives the quote and
-- its splices the same monad. Thus, a splice can fix the monad of a local
-- binding that only the splice uses, as with GHC.
unsupportedQuote :: Text -> Expr -> Expr
unsupportedQuote construct quote =
  EApp
    ( EApp
        (EVar (mkName (Just quoteBaseAlias) NameVarId "asTypeOf"))
        ( EParen
            ( EApp
                (EVar (mkName (Just quoteErrorAlias) NameVarId "errorWithoutStackTrace"))
                (stringLiteral ("The compiler does not support " <> construct <> " in the quote " <> shortened))
            )
        )
    )
    (EParen quote)
  where
    source = T.unwords (T.words (renderStrict (layoutCompact (pretty quote))))
    shortened
      | T.length source > 200 = T.take 200 source <> " ..."
      | otherwise = source

-- | The syntax tree of the specificity of a binder of an invisible forall.
invisibleSpecificity :: R.TyVarBinder -> Expr
invisibleSpecificity tyVarBinder =
  libraryConstructor $
    case R.tyVarBinderSpecificity tyVarBinder of
      TyVarBInferred -> "InferredSpec"
      TyVarBSpecified -> "SpecifiedSpec"

-- | The syntax tree of a literal pattern. When the flag is true, the
-- literal is negative. A literal of a sized primitive type, as @1#Int8@,
-- has no syntax tree in Template Haskell.
patternLiteral :: Bool -> Literal -> Maybe Expr
patternLiteral negative literal' =
  case literal' of
    LitSourceSpan _ inner -> patternLiteral negative inner
    LitInt number TInteger _ -> Just (pattern' "integerL" (integer (sign number)))
    LitInt number TIntHash _ -> Just (pattern' "intPrimL" (integer (sign number)))
    LitInt number TWordHash _ | not negative -> Just (pattern' "wordPrimL" (integer number))
    LitFloat value floatType source
      | negative -> Just (pattern' (fractionalLiteralFunction floatType) (ENegate (rationalExpression value source)))
      | otherwise -> Just (pattern' (fractionalLiteralFunction floatType) (rationalExpression value source))
    LitChar char source | not negative -> Just (pattern' "charL" (EChar char source))
    LitCharHash char _ | not negative -> Just (pattern' "charPrimL" (EChar char (T.show char)))
    LitString string _ | not negative -> Just (pattern' "stringL" (stringLiteral string))
    LitStringHash string _ | not negative -> Just (pattern' "stringPrimL" (byteList string))
    _ -> Nothing
  where
    sign number = if negative then negate number else number
    pattern' constructor value = call "litP" [call constructor [value]]

-- | The function of the library that makes a literal of a fractional
-- type.
fractionalLiteralFunction :: FloatType -> Text
fractionalLiteralFunction floatType =
  case floatType of
    TFractional -> "rationalL"
    TFloatHash -> "floatPrimL"
    TDoubleHash -> "doublePrimL"

-- | An expression of the type @Rational@ with the value of a fractional
-- literal. The source text of the literal has the exact value, with no
-- suffix of a primitive literal.
rationalExpression :: FloatValue -> Text -> Expr
rationalExpression value source = EFloat value TFractional (T.dropWhileEnd (== '#') source)

-- | The list of the bytes of a primitive string literal. The literal has
-- one character for each byte.
byteList :: Text -> Expr
byteList = EList . map (integer . toInteger . fromEnum) . T.unpack

-- | A non-empty list, as @NonEmpty@ of the base library.
nonEmpty :: [Expr] -> Expr
nonEmpty items =
  case items of
    first : rest -> EInfix first (mkName (Just quoteBaseAlias) NameConSym ":|") (EList rest)
    [] -> EList []

builder :: NameType -> Text
builder nameType'
  | isConstructorType nameType' = "conE"
  | otherwise = "varE"

isConstructorType :: NameType -> Bool
isConstructorType nameType' = nameType' `elem` [NameConId, NameConSym]

literal :: Text -> Expr -> Expr
literal constructor value = call "litE" [call constructor [value]]

integer :: Integer -> Expr
integer number
  | number < 0 = ENegate (EInt (negate number) TInteger (T.show (negate number)))
  | otherwise = EInt number TInteger (T.show number)

stringLiteral :: Text -> Expr
stringLiteral string = EString string (T.show (T.unpack string))

-- | The name of the constructor of a syntax tree, for a message.
constructorText :: (Show syntax) => syntax -> Text
constructorText = T.pack . takeWhile (not . isSpace) . dropWhile (== '(') . show

-- | An application of a function of the Template Haskell library.
call :: Text -> [Expr] -> Expr
call function = foldl EApp (library function)

library :: Text -> Expr
library function = EVar (mkName (Just quoteAlias) NameVarId function)

-- | A data constructor of @Maybe@.
maybeConstructor :: Text -> Expr
maybeConstructor name = EVar (mkName (Just quoteMaybeAlias) NameConId name)

-- | A data constructor of the Template Haskell library.
libraryConstructor :: Text -> Expr
libraryConstructor name = EVar (mkName (Just quoteAlias) NameConId name)

withoutAnnotations :: R.Expr -> R.Expr
withoutAnnotations expr =
  case expr of
    R.ESourceSpan _ inner -> withoutAnnotations inner
    _ -> expr
