{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The conversion of literals.
module Aihc.Fc.Desugar.Value.Literal
  ( stringLiteralCharacters,
    negateFoldsIntoLiteral,
    knownIntegerLiteral,
    negatableIntegerLiteral,
    syntaxResolved,
    desugarString,
    compactStringValues,
    desugarOverloadedInteger,
    desugarOverloadedString,
    desugarRationalLiteral,
    primitiveFloatLiteral,
  )
where

import Aihc.Fc.Convert
import Aihc.Fc.Desugar.Value.Monad (ValueM, ValueState (..), boxedCharConstructor, convertCheckedType, convertRuntimeRep, failValue, listExpr, primitiveName, valueKinds)
import Aihc.Fc.Desugar.Value.Evidence (desugarIntegerLiteral, desugarPackedString, desugarStringCharacters, isSurrogate)
import Aihc.Fc.Desugar.Value.Reference (desugarResolvedOccurrence)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Resolve (Entity (..), GlobalName (..), Identifier (..), PackageId (..), ResolutionNamespace (..), Resolved (..), resolvedOf)
import Aihc.Tc.Annotations
  ( TcAnnotated (..),
    TcAnnotation (..),
  )
import Aihc.Fc.Traverse (traverseSubexpressions)
import Aihc.Parser.Syntax (floatValueToRational)
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (TcKinds, TcType (..), doubleRep, floatRep, intRep, mkTyConWithOrigin, tyConModuleName, tyConName, tyConPackageId, wordRep)
import Control.Monad.Trans.State.Strict (gets)
import Data.Char (isSpace, readLitChar)
import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Float (castDoubleToWord64, castFloatToWord32)

-- | The characters of a string literal, from its text and its source.
--
-- A 'Text' cannot hold a surrogate, thus the parser puts U+FFFD in its place.
-- A surrogate in a literal is always a numeric escape. Thus the source gives
-- the character for each U+FFFD of the text.
stringLiteralCharacters :: Text -> Text -> [Char]
stringLiteralCharacters value source
  | T.any (== '\xFFFD') value = restore (T.unpack value) (filter replaced (sourceCharacters (T.unpack source)))
  | otherwise = T.unpack value
  where
    replaced character = character == '\xFFFD' || isSurrogate character
    restore ('\xFFFD' : rest) (original : originals) = original : restore rest originals
    restore (character : rest) originals = character : restore rest originals
    restore [] _ = []
    sourceCharacters text =
      case text of
        [] -> []
        '\\' : '&' : rest -> sourceCharacters rest
        '\\' : space : rest | isSpace space -> sourceCharacters (drop 1 (dropWhile isSpace rest))
        character : rest ->
          case readLitChar text of
            (decoded, rest') : _ -> decoded : sourceCharacters rest'
            [] -> character : sourceCharacters rest

-- | A negated integer literal is one literal when 'negate' and
-- 'fromInteger' are the class methods at Integer or Int. The instances of
-- these two types give @negate (fromInteger n) == fromInteger (negate n)@,
-- also for the minimum Int. Other instances can break this law, so they
-- keep the call.
negateFoldsIntoLiteral :: PackageId -> TcAnnotation -> Resolved -> Resolved -> Bool
negateFoldsIntoLiteral primPackage annotation negateResolution literalResolution =
  primNumMethod primPackage "negate" negateResolution
    && primNumMethod primPackage "fromInteger" literalResolution
    && case knownLiteralType primPackage annotation of
      Just KnownInteger -> True
      Just KnownInt -> True
      _ -> False

-- | Whether a resolution is the method of the Num class of the primitive
-- package.
primNumMethod :: PackageId -> Text -> Resolved -> Bool
primNumMethod primPackage method resolution =
  case resolutionTarget resolution of
    EntityGlobal global ->
      globalNamePackage global == primPackage
        && globalNameModule global == "GHC.Prim.Num"
        && globalNameText global == method
    _ -> False

-- | A type that has an integer literal with a known value representation.
data KnownLiteralType = KnownInteger | KnownNatural | KnownInt | KnownWord

-- | The known type of a Num method occurrence. The type checker gives the
-- class type as the one type argument of the method.
knownLiteralType :: PackageId -> TcAnnotation -> Maybe KnownLiteralType
knownLiteralType primPackage annotation =
  case tcAnnTypeArgs annotation of
    [TcTyCon tyCon []]
      | null (tcAnnTypeBinders annotation),
        null (tcAnnEvidenceBinders annotation),
        tyConPackageId tyCon == primPackage ->
          case (tyConModuleName tyCon, tyConName tyCon) of
            ("GHC.Prim.Integer", "Integer") -> Just KnownInteger
            ("GHC.Prim.Natural", "Natural") -> Just KnownNatural
            ("GHC.Types", "Int") -> Just KnownInt
            ("GHC.Types", "Word") -> Just KnownWord
            _ -> Nothing
    _ -> Nothing

-- | The value of @fromInteger n@ at Integer, Natural, Int, or Word, without
-- the call. The instances of these types give @fromInteger n == n@ for each
-- value in the range of the type. A value out of the range keeps the call,
-- because the instance wraps it. A Natural above the range of a word also
-- keeps the call. Each other type keeps the call.
knownIntegerLiteral :: TcAnnotation -> Resolved -> Integer -> ValueM (Maybe Expr)
knownIntegerLiteral annotation resolution value = do
  primPackage <- gets (cePrimPackage . vsConvertEnv)
  kinds <- valueKinds
  let boxed constructorModule constructorName hashName representation = do
        constructor <- primitiveName constructorModule constructorName SortDataConstructor
        hashType <- TyCon <$> primitiveName "GHC.Prim" hashName SortTypeConstructor
        representation' <- convertRuntimeRep representation
        pure (Just (ExApp (ExVar constructor) (ExLit (LitInt representation' value) hashType)))
  if not (primNumMethod primPackage "fromInteger" resolution)
    then pure Nothing
    else case knownLiteralType primPackage annotation of
      Just KnownInteger -> Just <$> desugarIntegerLiteral value
      Just KnownInt
        | value >= -(2 ^ (63 :: Int)) && value < 2 ^ (63 :: Int) ->
            boxed "GHC.Types" "I#" "Int#" (intRep kinds)
      Just KnownWord
        | value >= 0 && value < 2 ^ (64 :: Int) ->
            boxed "GHC.Types" "W#" "Word#" (wordRep kinds)
      Just KnownNatural
        | value >= 0 && value < 2 ^ (64 :: Int) ->
            boxed "GHC.Prim.Natural" "NS" "Word#" (wordRep kinds)
      _ -> pure Nothing

-- | The checked overloaded integer literal that a negation applies to.
negatableIntegerLiteral :: Syn.Expr -> Maybe (TcAnnotation, Resolved, Integer)
negatableIntegerLiteral expression =
  case expression of
    Syn.EParen inner -> negatableIntegerLiteral inner
    Syn.EInt (Just (toTcAnnotation -> tcAnnotation)) (Syn.LiteralSyntaxOverloaded _ conversion) value Syn.TInteger _
      | Just resolution <- syntaxResolved conversion,
        null (tcAnnTypeBinders tcAnnotation),
        null (tcAnnEvidenceBinders tcAnnotation),
        resolutionNamespace resolution == ResolutionNamespaceTerm,
        resolutionIdentifier resolution == IdentifierNamed "fromInteger" ->
          Just (tcAnnotation, resolution, value)
    -- Source spans above the checked literal do not change it.
    Syn.ESourceSpan _ inner -> negatableIntegerLiteral inner
    _ -> Nothing

-- | The resolution of a syntax name, when the resolver found it.
syntaxResolved :: Syn.Name -> Maybe Resolved
syntaxResolved name = Syn.nameResolution name >>= resolvedOf

desugarString :: TcAnnotation -> [Char] -> ValueM Expr
desugarString annotation value = do
  charHashType <- TyCon <$> primitiveName "GHC.Prim" "Char#" SortTypeConstructor
  elementType <-
    case tcAnnType annotation of
      TcTyCon tyCon [ty]
        | tyConName tyCon == "[]" -> pure ty
      ty -> failValue ("string literal has non-list type " <> show ty)
  primPackage <- gets (cePrimPackage . vsConvertEnv)
  case elementType of
    TcTyCon tyCon []
      | tyConPackageId tyCon == primPackage,
        tyConModuleName tyCon == "GHC.Types",
        tyConName tyCon == "Char" ->
          desugarStringCharacters value
    _ -> do
      -- Spell the list out when the type checker recorded some other element
      -- type, so the desugared term keeps that type.
      kinds <- valueKinds
      convertedType <- convertCheckedType elementType
      charConstructor <- boxedCharConstructor
      representation <- convertRuntimeRep (wordRep kinds)
      let boxedChar character = ExApp (ExVar charConstructor) (ExLit (LitChar representation character) charHashType)
      listExpr convertedType (map boxedChar value)

-- | Compact constant character prefixes, including the lists from derived Show.
-- Keep empty and single-character prefixes as constructors, as for source literals.
-- Inspect each complete prefix before its children, so one literal contains the whole prefix.
compactStringValues :: [Decl] -> ValueM [Decl]
compactStringValues declarations = do
  package <- gets (cePrimPackage . vsConvertEnv)
  let name text sort = Name text sort (OriginTop package "GHC.Types")
      charType = TyCon (name "Char" SortTypeConstructor)
      cons = ExTyApp (ExVar (name ":" SortDataConstructor)) charType
      nil = ExTyApp (ExVar (name "[]" SortDataConstructor)) charType
      charConstructor = name "C#" SortDataConstructor
      wordRepresentation = TyCon (name "WordRep" SortDataConstructor)
      stringPrefix expression =
        case expression of
          ExApp (ExApp constructor (ExApp (ExVar boxed) (ExLit (LitChar representation character) _))) rest
            | constructor == cons,
              boxed == charConstructor,
              representation == wordRepresentation ->
                let (characters, suffix) = stringPrefix rest
                 in (character : characters, suffix)
          _ -> ([], expression)
      compact expression
        | (characters@(_ : _ : _), rest) <- stringPrefix expression = do
            suffix <- if rest == nil then pure Nothing else Just <$> compact rest
            desugarPackedString characters suffix
        | otherwise =
            traverseSubexpressions compact expression
      compactDecl declaration =
        case declaration of
          DeclVal value -> do
            body <- compact (valBody value)
            pure (DeclVal value {valBody = body})
          _ -> pure declaration
  mapM compactDecl declarations

desugarOverloadedInteger :: TcAnnotation -> Resolved -> Integer -> ValueM Expr
desugarOverloadedInteger annotation resolution value = do
  known <- knownIntegerLiteral annotation resolution value
  case known of
    Just literal -> pure literal
    Nothing -> do
      fromIntegerExpression <- desugarResolvedOccurrence annotation resolution
      integer <- desugarIntegerLiteral value
      pure (ExApp fromIntegerExpression integer)

-- | An overloaded string literal applies fromString to a String.
--
-- The argument type is the String of the method, so the literal is the
-- ordinary [Char] desugaring.
desugarOverloadedString :: TcAnnotation -> Resolved -> [Char] -> ValueM Expr
desugarOverloadedString annotation resolution value = do
  fromStringExpression <- desugarResolvedOccurrence annotation resolution
  string <- desugarStringCharacters value
  pure (ExApp fromStringExpression string)

-- | A Rational is the ratio of the numerator and the denominator of the
-- literal. Both are Integer literals.
desugarRationalLiteral :: Rational -> ValueM Expr
desugarRationalLiteral value = do
  constructor <- primitiveName "GHC.Prim.Real" ":%" SortDataConstructor
  package <- gets (cePrimPackage . vsConvertEnv)
  integerType <- convertCheckedType (TcTyCon (mkTyConWithOrigin package "GHC.Prim.Integer" "Integer" 0) [])
  numeratorExpression <- desugarIntegerLiteral (numerator value)
  denominatorExpression <- desugarIntegerLiteral (denominator value)
  pure (ExApp (ExApp (ExTyApp (ExVar constructor) integerType) numeratorExpression) denominatorExpression)

-- | The representation and the IEEE 754 bits of a 'Float#' or 'Double#'
-- literal. A floating-point literal holds its bits, as the GRIN literals
-- do. The value rounds to the nearest float, as in GHC.
primitiveFloatLiteral :: Syn.FloatType -> Syn.FloatValue -> Maybe (TcKinds -> TcType, Integer)
primitiveFloatLiteral floatType value =
  case floatType of
    Syn.TFractional -> Nothing
    Syn.TFloatHash -> Just (floatRep, toInteger (castFloatToWord32 (fromRational (floatValueToRational value))))
    Syn.TDoubleHash -> Just (doubleRep, toInteger (castDoubleToWord64 (fromRational (floatValueToRational value))))
