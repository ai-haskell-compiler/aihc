{-# LANGUAGE OverloadedStrings #-}

-- | Compile one checked program through the shared compiler modules.
module Aihc.Play.Compile (compileProgram, compileCheckedModule, desugarExpression) where

import Aihc.Fc.Desugar qualified as Fc
import Aihc.Fc.Name (nameText)
import Aihc.Fc.Pretty (renderExpr)
import Aihc.Fc.Syntax qualified as Fc
import Aihc.Grin.Cps qualified as Grin
import Aihc.Grin.Gc qualified as Grin
import Aihc.Grin.Lower qualified as Grin
import Aihc.Lir.Lower qualified as Lir
import Aihc.Parser.Syntax (Extension)
import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Play.Json (Json (..))
import Aihc.Play.Session
import Aihc.Resolve (ModuleSource)
import Aihc.Tc (TcInterface, mkTcKinds, tcModuleBindings)
import Aihc.Tc.Syntax (Module)
import Aihc.Wasm.Lir qualified as Wasm
import Data.Text (Text)
import Data.Text qualified as T

-- | Compile the module of the reader, with the results of its splices, and
-- the entry of the program. The result has the assembly for the assembler and
-- linker of the browser.
compileProgram :: Session -> Syntax.Module -> ModuleSource -> [Extension] -> Json
compileProgram session modu source extensions =
  case checkProgram session modu source extensions >>= compile of
    Left problems -> JObject [("ok", JBool True), ("errors", JArray (map problemJson problems))]
    Right assembly -> JObject [("ok", JBool True), ("errors", JArray []), ("assembly", JArray (map JString assembly))]
  where
    compile (modules, interface) = do
      sources <- mapM (compileCheckedModule Wasm.Static session interface) modules
      entry <- failure "lir" (Lir.lowerEntry Lir.wasip3Target False [])
      entrySource <- failure "wasm" (Wasm.compileLirModule entry)
      pure (sources <> [entrySource])
    failure stage = either (Left . problem stage . T.pack . show) Right
    problem stage message = [Problem stage Nothing message]

-- | Compile one checked module to assembly with a code model.
compileCheckedModule :: Wasm.CodeModel -> Session -> TcInterface -> Module -> Either [Problem] Text
compileCheckedModule model session interface checked = do
  program <- desugarCheckedModule session interface checked
  plain <- either (Left . problem "grin" . T.pack) Right (Grin.lowerProgram (sessionPrim session) program)
  cps <- failure "grin" (Grin.toCpsGrin plain)
  lir <- failure "lir" (Lir.lowerModule Lir.wasip3Target Lir.defaultModuleSettings (Grin.lowerGc cps))
  failure "wasm" (Wasm.compileLirModuleFor model lir)
  where
    problem stage message = [Problem stage Nothing message]
    failure stage = either (Left . problem stage . T.pack . show) Right

desugarCheckedModule :: Session -> TcInterface -> Module -> Either [Problem] Fc.Program
desugarCheckedModule session interface checked =
  if Fc.dsSuccess result
    then Right (Fc.dsProgram result)
    else Left (map (Problem "fc" Nothing . T.pack) (Fc.dsErrors result))
  where
    wiring = sessionWiring session
    config = Fc.allPublicDesugarConfig (mkTcKinds wiring) (sessionPrim session)
    result = Fc.desugarModuleFc config (tcModuleBindings wiring checked) interface checked

-- | Show the System FC body of the expression binding.
desugarExpression :: Session -> Syntax.Module -> ModuleSource -> [Extension] -> Either [Problem] Text
desugarExpression session modu source extensions = do
  (modules, interface) <- checkModules session userPackage [(modu, source, extensions)]
  programs <- mapM (desugarCheckedModule session interface) modules
  case [renderExpr program (Fc.valBody value) | program <- programs, Fc.DeclVal value <- Fc.programDecls program, nameText (Fc.valName value) == expressionName] of
    [body] -> Right body
    _ -> Left [Problem "fc" Nothing "The compiler did not produce the expression."]
