{-# LANGUAGE OverloadedStrings #-}

-- | The commands of the helper.
--
-- Each command takes Haskell source and gives one JSON value.
module Aihc.Play
  ( Command (..),
    parseCommand,
    runCommand,
    Session,
    bundleSession,
    sessionBundleStats,
    SpliceHost (..),
    noSpliceHost,
  )
where

import Aihc.Play.Compile (compileProgram, desugarExpression)
import Aihc.Play.Json (Json (..))
import Aihc.Play.Names (occurrenceJson, occurrences)
import Aihc.Play.Session
import Aihc.Play.Splices (SpliceHost (..), expandUserSplices, noSpliceHost)
import Aihc.Play.Tree (abridgedTree, treeJson)
import Aihc.Play.Types (inferredSignatures, signatureJson, withSignatures)
import Aihc.Resolve (Package (..), PackageId (..), ResolveFailure (..), ResolvedModule (..), resolvedModules)
import Data.Text (Text)

data Command
  = -- | The abridged parse tree.
    CommandParse
  | -- | Every name occurrence with its entity.
    CommandNames
  | -- | The source with the inferred signatures.
    CommandTypes
  | -- | The System FC form of one expression.
    CommandFc
  | -- | The WASM assembly of an executable.
    CommandCompile
  deriving (Eq, Show)

parseCommand :: Text -> Maybe Command
parseCommand name =
  case name of
    "parse" -> Just CommandParse
    "names" -> Just CommandNames
    "types" -> Just CommandTypes
    "fc" -> Just CommandFc
    "compile" -> Just CommandCompile
    _ -> Nothing

-- | Run a command. Each command apart from @parse@ runs the Template
-- Haskell splices of the module first, with the host.
runCommand :: Session -> SpliceHost -> Command -> Text -> IO Json
runCommand session host command source =
  case command of
    CommandParse -> pure (result [("tree", treeJson (abridgedTree parsed))] parseProblems)
    CommandFc ->
      case parseUserExpression source of
        Left problems -> pure (result [] problems)
        Right (modu, expressionSource, expressionExtensions) ->
          withSplices userPackage modu expressionSource expressionExtensions [] $ \expandedModule ->
            case desugarExpression session expandedModule expressionSource expressionExtensions of
              Left problems -> result [] problems
              Right body -> result [("fc", JString body)] []
    CommandCompile
      | not (null parseProblems) -> pure (result [] parseProblems)
      | otherwise -> expanded (Package "exe" (PackageId "exe")) [] $ \modu -> compileProgram session modu moduleSource extensions
    CommandNames
      | not (null parseProblems) -> pure (result [("names", JArray [])] parseProblems)
      | otherwise -> expanded userPackage [("names", JArray [])] $ \modu ->
          let outcome = resolveUserModule session modu moduleSource extensions
              problems = either (map resolveProblem . failureErrors) (const []) outcome
              names = concatMap (\resolved -> occurrences (resolvedModuleSource resolved) (resolvedModuleSyntax resolved)) (either failureModules resolvedModules outcome)
           in result [("names", JArray (map occurrenceJson names))] problems
    CommandTypes
      | not (null parseProblems) -> pure (result noSignatures parseProblems)
      | otherwise -> expanded userPackage noSignatures $ \modu ->
          case resolveUserModule session modu moduleSource extensions of
            Left failure -> result noSignatures (map resolveProblem (failureErrors failure))
            Right resolved ->
              let (problems, checked) = typecheckUserModule session resolved
                  signatures = concatMap (inferredSignatures (sessionWiring session)) checked
               in result
                    [ ("source", JString (withSignatures source signatures)),
                      ("signatures", JArray (map signatureJson signatures))
                    ]
                    problems
  where
    (parseProblems, parsed, moduleSource, extensions) = parseUserModule source
    noSignatures = [("source", JString source), ("signatures", JArray [])]
    -- Run the splices, then the command. A problem of a splice gives the
    -- empty fields of the command.
    expanded package = withSplices package parsed moduleSource extensions
    withSplices package modu spans exts empty continue = do
      outcome <- expandUserSplices session host package (withQuoteImports modu) spans exts
      pure $ case outcome of
        Left problems -> result empty problems
        Right expandedModule -> continue expandedModule
    result fields problems =
      JObject (("ok", JBool True) : fields <> [("errors", JArray (map problemJson problems))])
