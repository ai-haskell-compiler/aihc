{-# LANGUAGE OverloadedStrings #-}

module Test.Grin.Arbitrary
  ( prop_grinPrettyRoundTrip,
  )
where

import Aihc.Grin.Parser (parseProgram, renderParseError)
import Aihc.Grin.Pretty (prettyProgram)
import Aihc.Grin.Syntax
import Data.ByteString qualified as BS
import Data.Function (on)
import Data.List (nubBy)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Hedgehog (Gen, Property, annotate, failure, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Prettyprinter (defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.String (renderString)

prop_grinPrettyRoundTrip :: Property
prop_grinPrettyRoundTrip = property $ do
  program <- forAll genGrinProgram
  let rendered = T.pack (renderString (layoutPretty defaultLayoutOptions (prettyProgram program)))
  case parseProgram rendered of
    Left err -> do
      annotate ("failed to parse generated GRIN:\n" <> T.unpack rendered <> "\n\n" <> renderParseError err)
      failure
    Right reparsed -> do
      -- GrinVar's semantic Eq instance intentionally ignores runtime
      -- representations, so compare the complete derived structure.
      annotate ("rendered GRIN:\n" <> T.unpack rendered)
      show reparsed === show program

genGrinProgram :: Gen GrinProgram
genGrinProgram = do
  constructors <- smallList genConstructorDecl
  primitives <- smallList ((,) <$> genVar <*> genInt)
  foreignCalls <- smallList genForeignCall
  globals <- smallList genGlobal
  -- The text marks an exported function at its definition, so the program
  -- exports some of its own functions, in the order of their definitions.
  --
  -- The generator leaves out a program that gives two functions one name,
  -- because a GRIN program names each function once. 'Aihc.Grin.Lower'
  -- keys its function tables by name, and 'Aihc.Grin.Lint' reports
  -- 'GrinLintDuplicateFunction' for a repeated name.
  functions <- nubBy ((==) `on` functionName) <$> smallList ((,) <$> genVis <*> genFunction)
  externs <- smallList genExternFunction
  pure
    GrinProgram
      { grinConstructors = constructors,
        grinPrimitives = primitives,
        grinForeignCalls = foreignCalls,
        grinGlobals = globals,
        grinFunctions = map snd functions,
        grinExternFunctions = externs,
        grinExportedFunctions = [grinFunctionName function | (GrinPub, function) <- functions],
        grinSourceLocations = Map.empty,
        grinImportedConstructors = Map.empty
      }
  where
    functionName (_, function) = grinFunctionName function

genExternFunction :: Gen GrinExternFunction
genExternFunction =
  GrinExternFunction
    <$> genFunctionName
    <*> smallList genRuntimeRep
    <*> genResultRep
    <*> genName

genConstructorDecl :: Gen GrinConstructorDecl
genConstructorDecl =
  GrinConstructorDecl
    <$> genName
    <*> smallList (smallList genRuntimeRep)
    <*> Gen.int (Range.linear 0 300)
    <*> genVis

genVis :: Gen GrinVis
genVis = Gen.element [GrinPub, GrinPrivate]

genGlobal :: Gen GrinGlobal
genGlobal =
  GrinGlobal
    <$> genName
    <*> genNode
    <*> genVis

genFunction :: Gen GrinFunction
genFunction =
  GrinFunction
    <$> genFunctionName
    <*> smallList genVar
    <*> genResultRep
    <*> genExpr

genExpr :: Gen GrinExpr
genExpr =
  Gen.recursive
    Gen.choice
    [ GrinConstant <$> smallList genValue,
      GrinStore <$> genNode,
      GrinEnsureHeap <$> genValue <*> smallList genValue,
      GrinAllocate <$> genValue <*> genValue <*> smallList genValue,
      GrinStoreUnchecked <$> genNode,
      GrinUpdate <$> genValue <*> genValue,
      GrinEval <$> genEvalUpdate <*> genRuntimeRep <*> genValue,
      GrinCpsEval <$> genEvalUpdate <*> genRuntimeRep <*> genValue <*> genValue,
      GrinFetch <$> genNodeTag <*> genValue,
      GrinCall <$> genResultRep <*> genFunctionName <*> smallList genValue,
      GrinPrimitiveCall <$> genRuntimeRep <*> genText <*> smallList genValue,
      GrinCpsPrimitiveCall <$> genRuntimeRep <*> genText <*> smallList genValue <*> genValue,
      GrinApply <$> genResultRep <*> genValue <*> genArgumentGroups,
      GrinCpsApply <$> genResultRep <*> genValue <*> genArgumentGroups <*> genValue,
      GrinContinue <$> genValue <*> smallList genValue,
      GrinCpsRaise <$> genValue <*> genValue,
      GrinUpdateBlackhole <$> genValue <*> genValue,
      GrinCpsUpdate <$> genFunctionName <*> smallList genValue <*> genNode,
      GrinHalt <$> smallList genValue,
      GrinExit <$> genValue,
      GrinThrow <$> genValue,
      GrinCatch <$> genRuntimeRep <*> genValue <*> genValue <*> smallList genValue,
      GrinForeignCallExpr <$> genForeignCall <*> smallList genValue
    ]
    [ GrinBind <$> smallList genVar <*> genExpr <*> genExpr,
      GrinStoreRec <$> smallList ((,) <$> genVar <*> genNode) <*> genExpr,
      GrinStoreRecUnchecked <$> smallList ((,) <$> genVar <*> genNode) <*> genExpr,
      GrinIfWhnf <$> genValue <*> genExpr <*> genExpr,
      GrinCase <$> genValue <*> genVar <*> smallList (genAlt genExpr)
    ]

genEvalUpdate :: Gen GrinEvalUpdate
genEvalUpdate = Gen.choice [pure EvalUpdate, pure EvalSingleEntry, EvalEnter <$> genFunctionName]

genAlt :: Gen GrinExpr -> Gen GrinAlt
genAlt rhs = GrinAlt <$> genAltCon <*> smallList genVar <*> rhs

genAltCon :: Gen GrinAltCon
genAltCon =
  Gen.choice
    [ GrinDataAlt <$> genName <*> Gen.int (Range.linear 0 300),
      GrinTagAlt <$> genNodeTag,
      GrinLitAlt <$> genLiteral,
      pure GrinDefaultAlt
    ]

genValue :: Gen GrinValue
genValue = Gen.choice [GrinVarValue <$> genVar, GrinGlobalValue <$> genName, GrinLitValue <$> genLiteral]

genNode :: Gen GrinNode
genNode = GrinNode <$> genNodeTag <*> smallList genValue

genNodeTag :: Gen GrinNodeTag
genNodeTag =
  Gen.choice
    [ GrinConstructor <$> genName <*> genInt,
      GrinClosure <$> genFunctionName <*> smallList (smallList genRuntimeRep),
      GrinThunk <$> genFunctionName
    ]

genLiteral :: Gen GrinLiteral
genLiteral =
  Gen.choice
    [ GrinLitInt <$> genRuntimeRep <*> Gen.integral (Range.linearFrom 0 (-100000) 100000),
      GrinLitChar <$> genRuntimeRep <*> Gen.unicodeAll,
      GrinLitAddr . BS.pack <$> smallList (Gen.word8 Range.constantBounded)
    ]

genVar :: Gen GrinVar
genVar = GrinVar <$> genText <*> genInt <*> genRuntimeRep

genFunctionName :: Gen FunctionName
genFunctionName = FunctionName <$> genText

genForeignCall :: Gen GrinForeignCall
genForeignCall =
  GrinForeignCall
    <$> genText
    <*> genText
    <*> genForeignTarget
    <*> (GrinForeignSignature <$> smallList genForeignType <*> genForeignType <*> genForeignEffect)

genForeignTarget :: Gen GrinForeignTarget
genForeignTarget =
  Gen.choice
    [ Gen.element [GrinForeignFunction, GrinForeignAddress, GrinForeignDynamic, GrinForeignUnsafeFunction, GrinForeignUnsafeDynamic],
      GrinForeignWrapper <$> (GrinForeignSignature <$> smallList genForeignType <*> genForeignType <*> genForeignEffect)
    ]

genForeignEffect :: Gen GrinForeignEffect
genForeignEffect = Gen.element [GrinForeignPure, GrinForeignRealWorld]

genForeignType :: Gen GrinForeignType
genForeignType = Gen.element [minBound .. maxBound]

genResultRep :: Gen GrinResultRep
genResultRep = Gen.frequency [(1, pure ResultForwarded), (7, ResultRep <$> genRuntimeRep)]

genRuntimeRep :: Gen GrinRep
genRuntimeRep =
  Gen.recursive
    Gen.choice
    [ VecRep <$> Gen.element allVecCounts <*> Gen.element allVecElems,
      BoxedRep <$> Gen.element [Lifted, Unlifted],
      Gen.element
        [ IntRep,
          Int8Rep,
          Int16Rep,
          Int32Rep,
          Int64Rep,
          WordRep,
          Word8Rep,
          Word16Rep,
          Word32Rep,
          Word64Rep,
          AddrRep,
          FloatRep,
          DoubleRep
        ]
    ]
    [ TupleRep <$> smallList genRuntimeRep,
      SumRep <$> smallList genRuntimeRep
    ]

allVecCounts :: [GrinVecCount]
allVecCounts = [Vec2, Vec4, Vec8, Vec16, Vec32, Vec64]

allVecElems :: [GrinVecElem]
allVecElems =
  [ Int8ElemRep,
    Int16ElemRep,
    Int32ElemRep,
    Int64ElemRep,
    Word8ElemRep,
    Word16ElemRep,
    Word32ElemRep,
    Word64ElemRep,
    FloatElemRep,
    DoubleElemRep
  ]

-- | A top-level name. Half of these names have a scope, so that the printer
-- and the parser meet numbered scopes often.
genName :: Gen Text
genName =
  Gen.choice
    [ genText,
      grinScopedName <$> genText <*> genText <*> genText
    ]

genText :: Gen Text
genText = T.pack <$> Gen.string (Range.linear 0 8) Gen.unicodeAll

genInt :: Gen Int
genInt = Gen.int (Range.linearFrom 0 (-1000) 1000)

genArgumentGroups :: Gen [[GrinValue]]
genArgumentGroups = Gen.list (Range.linear 1 3) (smallList genValue)

smallList :: Gen value -> Gen [value]
smallList = Gen.list (Range.linear 0 3)
