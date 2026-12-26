-- | Human-readable GRIN rendering for diagnostics and golden tests.
module Aihc.Grin.Pretty
  ( prettyProgram,
    prettyProgramSections,
  )
where

import Aihc.Grin.Syntax
import Data.ByteString qualified as BS
import Data.Char (chr, isPrint, isSpace)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Prettyprinter (Doc, comma, hardline, hsep, indent, parens, pretty, punctuate, space, vsep, (<+>))

-- | The number that the printed program gives to each scope. A name from a
-- numbered scope prints as @number.name@, so that the package and the module
-- occur one time only.
newtype Scopes = Scopes (Map GrinScope Int)

programScopes :: GrinProgram -> Scopes
programScopes program = Scopes (Map.fromList (zip (grinProgramScopes program) [1 ..]))

prettyProgram :: GrinProgram -> Doc ann
prettyProgram = vsep . punctuate hardline . map snd . prettyProgramSections

-- | The documents of a program in sections, in the order of
-- 'prettyProgram': the scopes, the primitives and the foreign calls have no
-- name, and a constructor, a global or a function has its scoped name.
prettyProgramSections :: GrinProgram -> [(Maybe T.Text, Doc ann)]
prettyProgramSections program =
  map (Nothing,) (prettyScopes scopes)
    <> [(Just (grinConstructorName constructor), prettyConstructor scopes constructor) | constructor <- grinConstructors program]
    <> map ((Nothing,) . prettyPrimitive) (grinPrimitives program)
    <> map ((Nothing,) . prettyForeign scopes) (grinForeignCalls program)
    <> map ((Nothing,) . prettyExtern scopes) (grinExternFunctions program)
    <> [(Just (grinGlobalName global), prettyGlobal scopes global) | global <- grinGlobals program]
    <> [(Just (unFunctionName (grinFunctionName function)), prettyFunction scopes (exportVis function) function) | function <- grinFunctions program]
  where
    scopes = programScopes program
    exported = Set.fromList (grinExportedFunctions program)
    exportVis function
      | grinFunctionName function `Set.member` exported = GrinPub
      | otherwise = GrinPrivate

prettyScopes :: Scopes -> [Doc ann]
prettyScopes (Scopes numbers) =
  [ "scope" <+> pretty number <+> "=" <+> prettyQuoted (grinScopePackage scope) <+> prettyBareName (grinScopeModule scope)
  | (scope, number) <- Map.toAscList numbers
  ]

prettyConstructor :: Scopes -> GrinConstructorDecl -> Doc ann
prettyConstructor scopes constructor =
  prettyVis (grinConstructorVis constructor)
    <> "constructor"
    <+> prettyName scopes (grinConstructorName constructor)
    <> prettyIndex (grinConstructorIndex constructor)
    <+> "["
    <> hsep (punctuate comma (map prettyLayout (grinConstructorLayouts constructor)))
    <> "]"
  where
    prettyLayout layout =
      case layout of
        [runtimeRep] -> prettyShow runtimeRep
        _ -> "[" <> hsep (punctuate comma (map prettyShow layout)) <> "]"

-- | The index of a constructor in its data declaration. Index zero has no
-- text, and the parser reads a name without an index as index zero.
prettyIndex :: Int -> Doc ann
prettyIndex index
  | index == 0 = mempty
  | otherwise = "%" <> pretty index

prettyPrimitive :: (GrinVar, Int) -> Doc ann
prettyPrimitive (var, arity) =
  "primitive" <+> prettyVar var <> "/" <> pretty arity

prettyForeign :: Scopes -> GrinForeignCall -> Doc ann
prettyForeign scopes foreignCall =
  "foreign" <+> prettyForeignCall scopes foreignCall

-- | @extern name [reps] -> result for global@.
prettyExtern :: Scopes -> GrinExternFunction -> Doc ann
prettyExtern scopes extern =
  "extern"
    <+> prettyFunctionName scopes (grinExternName extern)
    <+> "["
    <> hsep (punctuate comma (map prettyShow (grinExternParameters extern)))
    <> "]"
    <+> "->"
    <+> prettyResultRep (grinExternResultRep extern)
    <+> "for"
    <+> prettyName scopes (grinExternGlobal extern)

prettyGlobal :: Scopes -> GrinGlobal -> Doc ann
prettyGlobal scopes global =
  prettyVis (grinGlobalVis global)
    <> "global"
    <+> prettyName scopes (grinGlobalName global)
    <+> "="
    <+> prettyNode scopes (grinGlobalNode global)

-- | A public global carries the keyword; a private one is the default, so it
-- carries nothing and a program with no visibility reads back as private.
prettyVis :: GrinVis -> Doc ann
prettyVis vis =
  case vis of
    GrinPub -> "pub" <> space
    GrinPrivate -> mempty

prettyFunction :: Scopes -> GrinVis -> GrinFunction -> Doc ann
prettyFunction scopes vis function =
  prettyVis vis
    <> prettyFunctionName scopes (grinFunctionName function)
    <> foldMap ((space <>) . prettyVarAtom) (grinFunctionParameters function)
    <+> "->"
    <+> prettyResultRep (grinFunctionResultRep function)
    <+> "="
    <> hardline
    <> indent 2 (prettyExprWith scopes (grinFunctionBody function))

-- | Print one expression without a scope table. Diagnostics use this, where a
-- name has no numbered scope to refer to.
prettyExprWith :: Scopes -> GrinExpr -> Doc ann
prettyExprWith scopes expr =
  case expr of
    GrinConstant values -> "constant" <> prettyValues scopes values
    GrinBind vars valueExpr body ->
      prettyBinders vars
        <+> "<-"
        <> hardline
        <> indent 2 (prettyExprWith scopes valueExpr)
        <> hardline
        <> prettyExprWith scopes body
    GrinStore node -> "store" <+> prettyNode scopes node
    GrinEnsureHeap requiredWords roots ->
      "ensure-heap" <+> prettyValue scopes requiredWords <> prettyValues scopes roots
    GrinAllocate requiredWords pinned roots ->
      "allocate" <+> prettyValue scopes requiredWords <+> prettyValue scopes pinned <> prettyValues scopes roots
    GrinSafepoint top roots ->
      "safepoint" <> maybe mempty (\value -> " pause" <+> prettyValue scopes value) top <> prettyValues scopes roots
    GrinStoreUnchecked node -> "store-unchecked" <+> prettyNode scopes node
    GrinStoreRec bindings body ->
      prettyStoreRec scopes "store-rec" bindings body
    GrinStoreRecUnchecked bindings body ->
      prettyStoreRec scopes "store-rec-unchecked" bindings body
    GrinUpdate pointer value ->
      "update" <+> prettyValue scopes pointer <+> prettyValue scopes value
    GrinUpdateBlackhole pointer value ->
      "update-blackhole" <+> prettyValue scopes pointer <+> prettyValue scopes value
    GrinCpsUpdate functionName place node ->
      "cps-update" <+> prettyFunctionName scopes functionName <> prettyValues scopes place <+> "<-" <+> prettyNode scopes node
    GrinEval update runtimeRep value ->
      evalKeyword scopes update "eval" <+> "@" <> prettyRuntimeRepArgument runtimeRep <+> prettyValue scopes value
    GrinCpsEval update runtimeRep value continuation ->
      evalKeyword scopes update "cps-eval"
        <+> "@"
        <> prettyRuntimeRepArgument runtimeRep
        <+> hsep (map (prettyValue scopes) [value, continuation])
    GrinCall resultRep functionName arguments ->
      "call"
        <+> "@"
        <> prettyResultRepArgument resultRep
        <+> prettyFunctionName scopes functionName
        <> prettyValues scopes arguments
    GrinPrimitiveCall runtimeRep name arguments ->
      "primitive-call"
        <+> "@"
        <> prettyRuntimeRepArgument runtimeRep
        <+> prettyName scopes name
        <> prettyValues scopes arguments
    GrinCpsPrimitiveCall runtimeRep name arguments continuation ->
      "cps-primitive-call"
        <+> "@"
        <> prettyRuntimeRepArgument runtimeRep
        <+> prettyName scopes name
        <> prettyValues scopes arguments
        <+> "->"
        <+> prettyValue scopes continuation
    GrinApply resultRep function arguments ->
      "apply"
        <+> "@"
        <> prettyResultRepArgument resultRep
        <+> prettyValue scopes function
        <> foldMap (prettyArgument scopes) arguments
    GrinForward -> "forward"
    GrinCpsApply resultRep function arguments continuation ->
      "cps-apply"
        <+> "@"
        <> prettyResultRepArgument resultRep
        <+> prettyValue scopes function
        <> foldMap (prettyArgument scopes) arguments
        <+> "->"
        <+> prettyValue scopes continuation
    GrinContinue continuation values ->
      "continue" <+> prettyValue scopes continuation <> prettyArgument scopes values
    GrinCpsRaise exception continuation ->
      "raise-cps" <+> prettyValue scopes exception <+> prettyValue scopes continuation
    GrinHalt values -> "halt" <> prettyValues scopes values
    GrinExit status -> "exit" <+> prettyValue scopes status
    GrinIfWhnf value ready slow ->
      "if-whnf"
        <+> prettyValue scopes value
        <> hardline
        <> indent 2 (prettyExprWith scopes ready)
        <> hardline
        <> "else"
        <> hardline
        <> indent 2 (prettyExprWith scopes slow)
    GrinCase scrutinee binder alternatives ->
      "case"
        <+> prettyValue scopes scrutinee
        <+> "as"
        <+> prettyVar binder
        <+> "of"
        <> hardline
        <> case alternatives of
          [] -> mempty
          _ -> indent 2 (vsep (map (prettyAlt scopes) alternatives))
    GrinThrow exception -> "throw" <+> prettyValue scopes exception
    GrinCatch runtimeRep action handler state ->
      "catch"
        <+> "@"
        <> prettyRuntimeRepArgument runtimeRep
        <+> hsep (map (prettyValue scopes) [action, handler])
        <> prettyValues scopes state
    GrinFetch tag value ->
      "fetch" <+> parens (prettyNodeTag scopes tag) <+> prettyValue scopes value
    GrinForeignCallExpr foreignCall arguments ->
      "foreign-call"
        <+> prettyForeignCall scopes foreignCall
        <+> "with"
        <> prettyValues scopes arguments

-- | A single-entry evaluation prints with the suffix @-once@.
evalKeyword :: Scopes -> GrinEvalUpdate -> Doc ann -> Doc ann
evalKeyword scopes update keyword =
  case update of
    EvalUpdate -> keyword
    EvalSingleEntry -> keyword <> "-once"
    EvalEnter name -> keyword <> "-enter" <+> prettyFunctionName scopes name

prettyStoreRec :: Scopes -> Doc ann -> [(GrinVar, GrinNode)] -> GrinExpr -> Doc ann
prettyStoreRec scopes name bindings body =
  name
    <> hardline
    <> indent 2 (vsep (map prettyBinding bindings))
    <> hardline
    <> prettyExprWith scopes body
  where
    prettyBinding (var, node) = prettyVar var <+> "=" <+> prettyNode scopes node

prettyValues :: Scopes -> [GrinValue] -> Doc ann
prettyValues scopes = foldMap ((space <>) . prettyValue scopes)

prettyArgument :: Scopes -> [GrinValue] -> Doc ann
prettyArgument scopes values =
  space
    <> case values of
      [] -> "()"
      [value] -> prettyValue scopes value
      _ -> parens (hsep (map (prettyValue scopes) values))

prettyBinders :: [GrinVar] -> Doc ann
prettyBinders vars =
  case vars of
    [] -> "()"
    _ -> hsep (punctuate comma (map prettyVar vars))

prettyAlt :: Scopes -> GrinAlt -> Doc ann
prettyAlt scopes alt =
  prettyAltCon scopes (grinAltCon alt)
    <> foldMap ((space <>) . prettyVarAtom) (grinAltBinders alt)
    <+> "->"
    <> hardline
    <> indent 2 (prettyExprWith scopes (grinAltRhs alt))

prettyAltCon :: Scopes -> GrinAltCon -> Doc ann
prettyAltCon scopes altCon =
  case altCon of
    GrinDataAlt name index -> "data" <+> prettyName scopes name <> prettyIndex index
    GrinTagAlt tag -> "tag" <+> parens (prettyNodeTag scopes tag)
    GrinLitAlt literal -> prettyLiteral literal
    GrinDefaultAlt -> "_"

prettyValue :: Scopes -> GrinValue -> Doc ann
prettyValue scopes value =
  case value of
    GrinVarValue var -> prettyVarAtom var
    GrinGlobalValue name -> "global-ref" <+> prettyName scopes name
    GrinLitValue literal -> prettyLiteral literal

prettyNode :: Scopes -> GrinNode -> Doc ann
prettyNode scopes node =
  parens
    ( prettyNodeTag scopes (grinNodeTag node)
        <> foldMap ((space <>) . prettyValue scopes) (grinNodeFields node)
    )

prettyNodeTag :: Scopes -> GrinNodeTag -> Doc ann
prettyNodeTag scopes nodeTag =
  case nodeTag of
    GrinConstructor name remaining ->
      "C" <> prettyName scopes name <> if remaining == 0 then mempty else "/" <> pretty remaining
    GrinClosure functionName argumentLayouts ->
      "P"
        <> prettyFunctionName scopes functionName
        <> "/"
        <> if all (== [BoxedRep Lifted]) argumentLayouts
          then pretty (length argumentLayouts)
          else prettyLayouts argumentLayouts
    GrinThunk functionName -> "F" <> prettyFunctionName scopes functionName

prettyLiteral :: GrinLiteral -> Doc ann
prettyLiteral literal =
  case literal of
    GrinLitInt runtimeRep value -> parens (pretty value <+> "::" <+> prettyShow runtimeRep)
    GrinLitChar runtimeRep value -> parens (pretty (show value) <+> "::" <+> prettyShow runtimeRep)
    GrinLitAddr value -> pretty (show (map (chr . fromIntegral) (BS.unpack value))) <> "#"

-- | A variable's number only disambiguates same-named binders, so the common
-- case of a single binder for a name prints without one.
prettyVar :: GrinVar -> Doc ann
prettyVar var =
  prettyBareName (grinVarName var)
    <> prettyNumber
    <+> "::"
    <+> prettyShow (grinVarRuntimeRep var)
  where
    number = grinVarUnique var
    prettyNumber
      | number == 0 && not (grinVarNameNeedsNumber (grinVarName var)) = mempty
      | otherwise = "%" <> pretty number

prettyVarAtom :: GrinVar -> Doc ann
prettyVarAtom = parens . prettyVar

-- | A result representation after a function's parameters.
prettyResultRep :: GrinResultRep -> Doc ann
prettyResultRep resultRep =
  case resultRep of
    ResultRep runtimeRep -> prettyShow runtimeRep
    ResultForwarded -> "forwarded"

-- | A result representation after the @\@@ of a call.
prettyResultRepArgument :: GrinResultRep -> Doc ann
prettyResultRepArgument resultRep =
  case resultRep of
    ResultRep runtimeRep -> prettyRuntimeRepArgument runtimeRep
    ResultForwarded -> "forwarded"

prettyRuntimeRepArgument :: GrinRep -> Doc ann
prettyRuntimeRepArgument runtimeRep =
  case runtimeRep of
    VecRep {} -> parenthesized
    TupleRep {} -> parenthesized
    SumRep {} -> parenthesized
    BoxedRep {} -> parenthesized
    _ -> prettyShow runtimeRep
  where
    parenthesized = parens (prettyShow runtimeRep)

prettyLayouts :: [[GrinRep]] -> Doc ann
prettyLayouts layouts =
  "[" <> hsep (punctuate comma (map prettyLayout layouts)) <> "]"
  where
    prettyLayout layout = "[" <> hsep (punctuate comma (map prettyShow layout)) <> "]"

prettyForeignCall :: Scopes -> GrinForeignCall -> Doc ann
prettyForeignCall scopes foreignCall =
  prettyName scopes (grinForeignCallName foreignCall)
    <+> "="
    <+> prettyForeignTarget (grinForeignCallTarget foreignCall)
    <> pretty (show (T.unpack (grinForeignCallSymbol foreignCall)))
    <+> "::"
    <+> prettyForeignSignature (grinForeignCallSignature foreignCall)

prettyForeignTarget :: GrinForeignTarget -> Doc ann
prettyForeignTarget target =
  case target of
    GrinForeignFunction -> mempty
    GrinForeignAddress -> "address "
    GrinForeignDynamic -> "dynamic "
    GrinForeignUnsafeFunction -> "unsafe "
    GrinForeignUnsafeDynamic -> "unsafe-dynamic "
    GrinForeignWrapper signature -> "wrapper " <> prettyForeignSignature signature <> " "
    GrinForeignFunctionAddress signature -> "function-address " <> prettyForeignSignature signature <> " "
    GrinForeignExport -> "export "

prettyForeignSignature :: GrinForeignSignature -> Doc ann
prettyForeignSignature signature =
  parens (hsep (punctuate comma (map prettyForeignType (grinForeignArgumentTypes signature))))
    <+> "->"
    <+> prettyForeignType (grinForeignResultType signature)
    <+> "!"
    <+> case grinForeignEffect signature of
      GrinForeignPure -> "pure"
      GrinForeignRealWorld -> "real-world"

prettyForeignType :: GrinForeignType -> Doc ann
prettyForeignType foreignType =
  case foreignType of
    GrinForeignInt -> "int"
    GrinForeignInt8 -> "int8"
    GrinForeignInt16 -> "int16"
    GrinForeignInt32 -> "int32"
    GrinForeignInt64 -> "int64"
    GrinForeignWord -> "word"
    GrinForeignWord8 -> "word8"
    GrinForeignWord16 -> "word16"
    GrinForeignWord32 -> "word32"
    GrinForeignWord64 -> "word64"
    GrinForeignFloat -> "float"
    GrinForeignDouble -> "double"
    GrinForeignAddr -> "addr"
    GrinForeignHeapObject -> "heap"
    GrinForeignClosure -> "closure"
    GrinForeignVoid -> "void"

prettyFunctionName :: Scopes -> FunctionName -> Doc ann
prettyFunctionName scopes = prettyName scopes . unFunctionName

-- | Print one top-level name. A name whose scope has a number prints as
-- @number.name@. Every other name prints in full.
prettyName :: Scopes -> T.Text -> Doc ann
prettyName (Scopes numbers) name =
  case grinNameScope name of
    Just (scope, baseName)
      | Just number <- Map.lookup scope numbers ->
          pretty number <> "." <> prettyBareName baseName
    _ -> prettyBareName name

prettyBareName :: T.Text -> Doc ann
prettyBareName name
  | not (T.null name) && T.all isBareNameCharacter name = pretty name
  | otherwise = prettyQuoted name
  where
    isBareNameCharacter character =
      isPrint character
        && not (isSpace character)
        && character `notElem` ['"', '(', ')', '[', ']', ',', '=', '/', '%']

prettyQuoted :: T.Text -> Doc ann
prettyQuoted = pretty . show . T.unpack

prettyShow :: (Show value) => value -> Doc ann
prettyShow = pretty . show
