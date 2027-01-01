{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The application of desugared functions, and the expressions that stand
-- for an error or a quote.
module Aihc.Fc.Desugar.Value.Expr.Application
  ( isSigmaType,
    annotatedVariable,
    isGetFieldResolution,
    shareSectionOperand,
    applyDesugared,
    arithSeqArguments,
    isTemplateHaskellQuote,
    desugarTemplateHaskellQuote,
    desugarQuasiQuote,
    tupleConstructorName,
    missingFieldCall,
    desugarStaticSite,
    desugarOverloadedRational,
    isApplicationExpression,
  )
where

import Aihc.Fc.Convert
import Aihc.Fc.Coverage (tickPrimitive)
import Aihc.Fc.Desugar.Value.Coverage (withTick)
import Aihc.Fc.Desugar.Value.Evidence (desugarStringValue, runtimeErrorCall)
import Aihc.Fc.Desugar.Value.Group (requiredExprType)
import Aihc.Fc.Desugar.Value.Literal (desugarRationalLiteral)
import Aihc.Fc.Desugar.Value.Match (hasFixedRuntimeRep, isAtom)
import Aihc.Fc.Desugar.Value.Monad
  ( RuntimeErrorFunctions (..),
    ValueM,
    ValueState (..),
    checkedRuntimeRep,
    convertCheckedType,
    convertRuntimeRep,
    freshBinder,
    primitiveName,
    renderSpan,
    tupleConstructorText,
    valueKinds,
  )
import Aihc.Fc.Desugar.Value.Reference (desugarResolvedOccurrence)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Resolve (Identifier (..), PackageId (..), ResolutionNamespace (..), Resolved (..), packageIdText, spanLocation)
import Aihc.Resolve.Location qualified as Source
import Aihc.Tc.Annotations (TcAnnotation (..))
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (TcModuleIdentity (..), TcType (..), addrRep, tyConModuleName, tyConPackageId)
import Control.Monad.Trans.State.Strict (gets)
import Data.ByteString qualified as BS
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | Whether a type quantifies type variables or has a context at the top.
isSigmaType :: TcType -> Bool
isSigmaType ty = case ty of
  TcForAllTy {} -> True
  TcQualTy {} -> True
  _ -> False

annotatedVariable :: Syn.Expr -> Maybe Syn.Name
annotatedVariable expression =
  case expression of
    Syn.ESourceSpan _ inner -> annotatedVariable inner
    Syn.ETc _ inner -> annotatedVariable inner
    Syn.EParen inner -> annotatedVariable inner
    Syn.EPragma _ inner -> annotatedVariable inner
    Syn.EVar name -> Just name
    _ -> Nothing

-- | Whether a resolution names the getField syntax term of record dot
-- syntax.
isGetFieldResolution :: Resolved -> Bool
isGetFieldResolution resolution =
  resolutionNamespace resolution == ResolutionNamespaceTerm
    && resolutionIdentifier resolution == IdentifierNamed "getField"

-- | Bind the operand of a section outside the lambda of the section, as
-- GHC does. Each application of the section then uses one value of the
-- operand, and does not evaluate the operand again.
shareSectionOperand :: Syn.Expr -> Expr -> (Expr -> Expr) -> ValueM Expr
shareSectionOperand operand operand' section
  | isAtom operand' = pure (section operand')
  | otherwise = do
      operandType <- requiredExprType operand
      fixed <- hasFixedRuntimeRep operandType
      if not fixed
        then pure (section operand')
        else do
          binder <- freshBinder "_operand" operandType
          pure (ExLet (Bind binder operand') (section (ExVar (binderName binder))))

-- | Apply a desugared function to a desugared argument. See
-- 'applyDirectly'.
applyDesugared :: Expr -> Expr -> ValueM Expr
applyDesugared function argument = do
  package <- gets (cePrimPackage . vsConvertEnv)
  pure (applyDirectly package function argument)

-- | Apply a desugared function to a desugared argument. Some applications
-- get a direct form. The first two forms are as in GHC (see its Note
-- [Desugaring seq]):
--
-- * @f $ x@ becomes @f x@. The library @($)@ is @($) f = f@.
--
-- * A saturated @seq a b@ becomes @case a of _ -> b@.
--
-- * @a && b@ becomes a case on @a@, and also @a || b@. See
--   'booleanConnective'.
--
-- Thus @seq a $ b@ also becomes @case a of _ -> b@. Without these forms,
-- @b@ is the lazy argument of an unknown call. At -O0, no System FC pass
-- removes the call. Then @b@ is a thunk, and its evaluation is not a tail
-- call: each evaluation keeps an update frame on the stack. A loop in
-- continuation-passing style, such as the token parser of @parsec@
-- (@seq newpos $ seq newstate $ cok ...@), then uses stack in proportion to
-- its input.
--
-- With @--coverage@, a tick box can be around the operator. The direct
-- form then keeps the ticks of the operator around the result.
applyDirectly :: PackageId -> Expr -> Expr -> Expr
applyDirectly primPackage function argument =
  case function of
    ExApp (peelTicks -> (ticks, operator)) left
      | isLibraryDollar operator -> foldr withTick (applyDirectly primPackage left argument) ticks
      | Just connective <- booleanConnective primPackage operator -> foldr withTick (connective left argument) ticks
    ExApp (peelTicks -> (ticks, ExLam first (ExLam second (peelTicks -> (innerTicks, ExCase (ExVar scrutinee) evaluated (Alt AltDefault [] [] (ExVar result) :| [])))))) value
      | scrutinee == binderName first,
        result == binderName second,
        nameText (binderName first) == "seq_first",
        nameText (binderName second) == "seq_second" ->
          foldr withTick (ExCase value evaluated (Alt AltDefault [] [] argument :| [])) (ticks <> innerTicks)
    _ -> ExApp function argument

-- | The direct form of the library operators @&&@ and @||@ with two
-- operands: a case on the first operand.
--
-- A call of the operator makes a thunk for its second operand. Most
-- conditions have such a thunk, and no System FC pass of -O0 removes it,
-- because -O0 does not read the body of the operator. The case evaluates the
-- second operand in place. The other levels inline the two operators, so
-- they get the same case.
booleanConnective :: PackageId -> Expr -> Maybe (Expr -> Expr -> Expr)
booleanConnective primPackage operator =
  case operator of
    ExVar name
      | nameOrigin name == OriginTop primPackage "GHC.Classes" ->
          case nameText name of
            "&&" -> Just (\left right -> booleanCase left right (constructor "False"))
            "||" -> Just (\left right -> booleanCase left (constructor "True") right)
            _ -> Nothing
    _ -> Nothing
  where
    constructorName name = Name name SortDataConstructor (OriginTop primPackage "GHC.Types")
    constructor = ExVar . constructorName
    booleanCase condition onTrue onFalse =
      ExCase condition Nothing (Alt (AltData (constructorName "True")) [] [] onTrue :| [Alt (AltData (constructorName "False")) [] [] onFalse])

-- | The tick calls around an expression, outermost first, and the
-- expression inside them.
peelTicks :: Expr -> ([Expr], Expr)
peelTicks expression =
  case expression of
    ExCase tick Nothing (Alt AltDefault [] [] inner :| [])
      | ExForeignCall call _ _ <- tick,
        nameText (foreignCallName call) == tickPrimitive ->
          let (ticks, rest) = peelTicks inner in (tick : ticks, rest)
    _ -> ([], expression)

-- | Whether the expression is a use of the library @($)@. Its type
-- arguments do not change it.
isLibraryDollar :: Expr -> Bool
isLibraryDollar expr =
  case expr of
    ExTyApp inner _ -> isLibraryDollar inner
    ExVar name
      | nameText name == "$",
        OriginTop _ moduleName' <- nameOrigin name ->
          moduleName' `elem` ["GHC.Base", "GHC.Internal.Base"]
    _ -> False

arithSeqArguments :: Syn.ArithSeq -> [Syn.Expr]
arithSeqArguments arithSeq =
  case arithSeq of
    Syn.ArithSeqSourceSpan _ inner -> arithSeqArguments inner
    Syn.ArithSeqFrom _ from -> [from]
    Syn.ArithSeqFromThen _ from thenExpression -> [from, thenExpression]
    Syn.ArithSeqFromTo _ from to -> [from, to]
    Syn.ArithSeqFromThenTo _ from thenExpression to -> [from, thenExpression, to]

-- | A Template Haskell quote such as @[| e |]@, @[t| ty |]@, or @'name@.
isTemplateHaskellQuote :: Syn.Expr -> Bool
isTemplateHaskellQuote expression =
  case expression of
    Syn.ETHExpQuote {} -> True
    Syn.ETHTypedQuote {} -> True
    Syn.ETHDeclQuote {} -> True
    Syn.ETHTypeQuote {} -> True
    Syn.ETHPatQuote {} -> True
    Syn.ETHNameQuote {} -> True
    Syn.ETHTypeNameQuote {} -> True
    _ -> False

-- | Template Haskell is not supported. A quote compiles to a call of
-- @raise#@ with a message, so code that only defines quotes still
-- compiles.
desugarTemplateHaskellQuote :: TcType -> ValueM Expr
desugarTemplateHaskellQuote quoteType = raiseErrorValue quoteType "TH is unsupported"

-- | Quasi-quotes are not supported. A quasi-quote expression compiles to
-- a call of @raise#@ with a message, so code that only defines
-- quasi-quotes still compiles.
desugarQuasiQuote :: TcType -> ValueM Expr
desugarQuasiQuote quoteType = raiseErrorValue quoteType "quasi-quoting is unsupported"

-- | @raise# \@rep \@String \@ty message@: a value of any type that throws
-- when it is forced.
raiseErrorValue :: TcType -> Text -> ValueM Expr
raiseErrorValue resultType message = do
  convertedResult <- convertCheckedType resultType
  representation <- checkedRuntimeRep resultType
  raiseName <- primitiveName "GHC.Prim" "raise#" SortValue
  listName <- primitiveName "GHC.Types" "[]" SortTypeConstructor
  charName <- primitiveName "GHC.Types" "Char" SortTypeConstructor
  messageValue <- desugarStringValue message
  let stringType = TyApp (TyCon listName) (TyCon charName)
      raise = foldl ExTyApp (ExVar raiseName) [representation, stringType, convertedResult]
  pure (ExApp raise messageValue)

tupleConstructorName :: TcAnnotation -> Syn.TupleFlavor -> Int -> ValueM Name
tupleConstructorName annotation flavor arity = do
  primPackage <- gets (cePrimPackage . vsConvertEnv)
  pure (Name constructorText SortDataConstructor (origin primPackage))
  where
    constructorText = tupleConstructorText flavor arity
    origin primPackage =
      case sectionResultType (tcAnnType annotation) of
        TcTyCon tyCon _ -> OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon)
        _ ->
          case flavor of
            Syn.Boxed -> OriginTop (PackageId "") "GHC.Tuple"
            Syn.Unboxed -> OriginTop primPackage "GHC.Types"
    -- A tuple section has a function type whose result is the tuple.
    sectionResultType ty =
      case ty of
        TcFunTy _ result -> sectionResultType result
        _ -> ty

-- | The value of a field that a record construction leaves out. The type
-- checker gives it as an empty case on the character @\\0@, and the source
-- text of the character is the name of the field. A character literal of a
-- program always has a source text that starts with a quote. As in GHC, the
-- value calls @recConError@ with the location of the construction and the
-- name of the field.
missingFieldCall :: TcType -> Syn.Expr -> ValueM (Maybe Expr)
missingFieldCall resultType scrutinee =
  case peel scrutinee of
    Syn.EChar _ '\0' label
      | not ("'" `T.isPrefixOf` label) -> do
          function <- gets (recordConstructionErrorFunction . vsRuntimeErrors)
          location <- renderSpan =<< gets vsExprSpan
          case function of
            Just global -> runtimeErrorCall global resultType (fromMaybe "<unknown>" location <> "|" <> label)
            Nothing -> pure Nothing
    _ -> pure Nothing
  where
    peel expr =
      case expr of
        Syn.ESourceSpan _ inner -> peel inner
        Syn.ETc _ inner -> peel inner
        Syn.EParen inner -> peel inner
        _ -> expr

-- | The site of a static form, as an @Addr#@ literal with four lines: the
-- unit, the module, the line, and the column. The staticForm function of
-- @GHC.StaticPtr.Internal@ reads it. A process that runs the same program
-- gets the same site, thus the static pointer gets the same key.
desugarStaticSite :: Maybe Syn.SourceSpan -> ValueM Expr
desugarStaticSite span' = do
  addrHashType <- TyCon <$> primitiveName "GHC.Prim" "Addr#" SortTypeConstructor
  kinds <- valueKinds
  representation <- convertRuntimeRep (addrRep kinds)
  TcModuleIdentity currentPackage currentModule <- gets vsModuleOrigin
  source <- gets vsModuleSource
  let (line, column) = maybe (0, 0) (\at -> (Source.locationStartLine at, Source.locationStartCol at)) (span' >>= spanLocation source)
      site = T.intercalate "\n" [packageIdText currentPackage, currentModule, T.show line, T.show column]
      bytes = BS.pack (map (fromIntegral . fromEnum) (T.unpack site))
  pure (ExLit (LitAddr representation bytes) addrHashType)

-- | An overloaded fractional literal applies fromRational to a Rational.
desugarOverloadedRational :: TcAnnotation -> Resolved -> Rational -> ValueM Expr
desugarOverloadedRational annotation resolution value = do
  fromRationalExpression <- desugarResolvedOccurrence annotation resolution
  rational <- desugarRationalLiteral value
  pure (ExApp fromRationalExpression rational)

-- | Whether an expression is an application, whose type the type checker
-- can instantiate at an enclosing application.
isApplicationExpression :: Syn.Expr -> Bool
isApplicationExpression expression =
  case expression of
    Syn.ESourceSpan _ inner -> isApplicationExpression inner
    Syn.ETc _ inner -> isApplicationExpression inner
    Syn.EParen inner -> isApplicationExpression inner
    Syn.EPragma _ inner -> isApplicationExpression inner
    Syn.EApp {} -> True
    Syn.EInfix {} -> True
    _ -> False
