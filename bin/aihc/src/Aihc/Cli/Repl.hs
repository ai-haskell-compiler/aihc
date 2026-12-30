{-# LANGUAGE OverloadedStrings #-}

-- | Read Haskell inputs and evaluate each of them in one engine.
--
-- A session has one engine of "Aihc.Wasm.Engine". The image of the engine
-- has the guest program and the packages that an input can import. The
-- engine is one of these:
--
-- * The native engine, which is the default on a host that aihc supports.
--   The image is a native program, and the packages are native code. The
--   compiler loads the code of each input into the memory of the program.
--   No linker runs for an input. The code has all the access of the user.
-- * The WebAssembly engine. The image is a WebAssembly instance in Node.js,
--   with a sandbox. The engine also runs where a native program cannot run.
--
-- For each input, the session does these steps:
--
-- 1. Write one module with the code of the input. The module imports the
--    modules of the earlier inputs, so it can use their names.
-- 2. Compile the module as a module of the session package. For the
--    WebAssembly engine, the compiler uses the position-independent code
--    model.
-- 3. Load the object of the module into the engine. For the WebAssembly
--    engine, the session first links the object as a shared module.
-- 4. Run the closure of the module, if the input is a statement or an
--    expression.
--
-- The engine stays alive between the inputs. Thus, a value that an input
-- binds stays in the memory of the engine, and a later input can use it.
--
-- An input is one of these:
--
-- * Declarations, such as @f x = x + 1@ or @data T = A | B@. The form
--   @let x = 1@ is also a declaration.
-- * A bind statement, such as @x <- readFile "notes.txt"@.
-- * An expression. The session shows its value. If the expression is an
--   action, the session runs it and shows its result. The name @it@ gets
--   the value or the result.
-- * An import declaration.
-- * A command that starts with a colon. See 'helpText'. The command
--   @:doc@ shows the documentation comment of a name, see
--   'showDocumentation'.
--
-- A new definition of a name hides the earlier definition. The session
-- puts the name in the @hiding@ list of each import that can supply the
-- earlier definition. An import with an import list has no @hiding@ list,
-- so a name from such an import and a later definition of the same name
-- give an ambiguous name.
--
-- The session finds the kind of an expression by compilation. It tries
-- these forms in order and uses the first form that compiles: a value with
-- a @Show@ instance, an action with the result @()@, an action with a
-- result that has a @Show@ instance, and an action with a different
-- result.
--
-- The result of an action is in a mutable cell of the module, because the
-- action must run one time only. The name of the result reads the cell.
-- The type of the name comes from the type of the action. A result with a
-- type variable, such as the result of @newIORef []@, gets a polymorphic
-- type. This is not safe for a mutable value, so give such an action a
-- type annotation.
module Aihc.Cli.Repl
  ( ReplStreams (..),
    runReplWith,
    replSession,
  )
where

import Aihc.Cli.Build (buildWithCaches)
import Aihc.Cli.CommandCaches (CommandCaches, newCommandCaches)
import Aihc.Cli.Install (ModuleCompileConfig (..), SessionCompiler, compileSessionModule, newSessionCompiler, planInstall, sessionModuleDocs, sessionScope)
import Aihc.Cli.LineEdit (newLineEditor, readEditedLine)
import Aihc.Cli.ModuleProvider (newProviderCache)
import Aihc.Cli.OptimizationPlan (ObjectModel (..))
import Aihc.Cli.Options (BuildOptions (..), InstallOptions (..), PlanOptions (..), ReplEngine (..), ReplOptions (..), defaultPlanOptions)
import Aihc.Cli.Progress (ProgressReporter, quietProgress, withProgress)
import Aihc.Doc.Table (DocNamespace (..), lookupDeclDoc)
import Aihc.Native (NativeTarget (..), OptimizationLevel (..), hostNativeTarget)
import Aihc.Parser (ParserConfig (..), defaultConfig)
import Aihc.Parser.Flat (parseModule)
import Aihc.Parser.Syntax (Decl (..), Extension, LanguageEdition (..), Module (..), effectiveExtensions, nameFromText, parseExtensionSettingName)
import Aihc.Resolve (ExportEntry (..), GlobalName (..), ModuleUnit (..), Package (..), PackageId (..), ResolutionNamespace (..), exportsEntries, noModuleSource, moduleDeclarationExports)
import Aihc.Wasm.Engine (Engine, EngineStream (..), engineGuestPath, guestIsRunning, linkSharedModule, loadNativeObject, loadSharedModule, nativeGuestPaths, nativeLoaderPath, newNativeLoader, startGuest, tryRunClosure, tryRunNativeClosure, withNativeReplEngine, withOutputEngine)
import Control.Exception (IOException, bracket, catch, finally, try)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isAlpha, isAlphaNum, isSpace)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import System.Directory (copyFile, createDirectoryIfMissing, getFileSize, getTemporaryDirectory, makeAbsolute, removePathForcibly)
import System.Environment (lookupEnv)
import System.FilePath (makeRelative, takeDirectory, (<.>), (</>))
import System.IO (hFlush, hIsTerminalDevice, isEOF, stderr, stdin, stdout)
import System.IO.Error (ioeGetErrorString, isUserError)
import System.Posix.Temp (mkdtemp)

-- | The streams of a session.
data ReplStreams = ReplStreams
  { -- | The next line of the input, or 'Nothing' at the end of the input.
    -- The argument is the prompt for the line.
    replReadLine :: Text -> IO (Maybe Text),
    -- | Write bytes to the standard output.
    replWriteOutput :: ByteString -> IO (),
    -- | Write bytes to the standard error.
    replWriteError :: ByteString -> IO ()
  }

-- | Run a session on the standard streams of the process. A prompt shows
-- only when the standard input is a terminal. When the standard input and
-- the standard output are both terminals, the line editor of
-- "Aihc.Cli.LineEdit" reads the lines. A terminal with @TERM@ set to
-- @dumb@ cannot move the cursor, so it gets no line editor.
runReplWith :: (ModuleCompileConfig -> ModuleCompileConfig) -> ReplOptions -> IO ()
runReplWith adjust options = do
  interactive <- hIsTerminalDevice stdin
  outputTerminal <- hIsTerminalDevice stdout
  term <- lookupEnv "TERM"
  editor <- newLineEditor
  let plainLine prompt = do
        when interactive (TIO.putStr prompt >> hFlush stdout)
        end <- isEOF
        if end then pure Nothing else Just <$> TIO.getLine
      readLine
        | interactive && outputTerminal && term /= Just "dumb" = readEditedLine editor
        | otherwise = plainLine
      streams =
        ReplStreams
          { replReadLine = readLine,
            replWriteOutput = \bytes -> BS.hPut stdout bytes >> hFlush stdout,
            replWriteError = \bytes -> BS.hPut stderr bytes >> hFlush stderr
          }
  replSession (withProgress stderr) adjust options streams

-- | What a session does with an engine.
data Backend = Backend
  { -- | The target of the code of the inputs.
    backendTarget :: !NativeTarget,
    -- | Make the file that the engine loads from the object of a module.
    -- The second path is the base of the name of the file.
    backendPrepare :: !(FilePath -> FilePath -> IO FilePath),
    -- | Load a file of 'backendPrepare' into the engine.
    backendLoad :: !(FilePath -> IO ()),
    -- | Run the closure of the module with the number. The failure is the
    -- text of an exception, or of a fatal error of the engine.
    backendRun :: !(Int -> IO (Either String ())),
    -- | If the engine can run more code.
    backendIsRunning :: !(IO Bool)
  }

-- | The backend of the WebAssembly engine. The engine loads a shared
-- module for each module.
wasmBackend :: Engine -> Backend
wasmBackend engine =
  Backend
    { backendTarget = Wasm32Wasip3,
      backendPrepare = \object base -> do
        let shared = base <.> "wasm"
        linkSharedModule shared [object] []
        pure shared,
      backendLoad = loadSharedModule engine,
      backendRun = \number -> fmap (const ()) <$> tryRunClosure engine noRequest sessionPackageId (moduleName number) (runName number),
      backendIsRunning = guestIsRunning engine
    }

-- | The answer to a request of the code of a session. A session has no
-- requests.
noRequest :: ByteString -> IO ByteString
noRequest _ = ioError (userError "the code sent a request, and a session has no requests")

-- | The backend of the native engine. The engine loads the object of each
-- module. If the program of the engine stops, the engine cannot run more
-- code.
nativeBackend :: NativeTarget -> Engine -> IO Backend
nativeBackend target engine = do
  loader <- newNativeLoader engine
  pure
    Backend
      { backendTarget = target,
        backendPrepare = \object _ -> pure object,
        backendLoad = loadNativeObject loader,
        backendRun = \number ->
          (fmap (const ()) <$> tryRunNativeClosure loader noRequest sessionPackageId (moduleName number) (runName number))
            `catch` \failure -> pure (Left (describeEngineFailure failure)),
        backendIsRunning = guestIsRunning engine `catch` \failure -> const (pure False) (failure :: IOException)
      }
  where
    describeEngineFailure :: IOException -> String
    describeEngineFailure failure
      | isUserError failure = ioeGetErrorString failure
      | otherwise = show failure

-- | The state of a session.
data Session = Session
  { sessionBackend :: !Backend,
    sessionStreams :: !ReplStreams,
    sessionCaches :: !CommandCaches,
    sessionAdjust :: !(ModuleCompileConfig -> ModuleCompileConfig),
    sessionOptions :: !ReplOptions,
    -- | The directory with the files of the session.
    sessionRoot :: !FilePath,
    -- | The number of the next module.
    sessionNext :: !(IORef Int),
    -- | The modules that a new module imports, with the newest module
    -- first.
    sessionModules :: !(IORef [SessionModule]),
    -- | The import declarations of the user, in the order of the inputs.
    sessionImports :: !(IORef [Text]),
    -- | The settings of language extensions, in the order of the inputs. An
    -- example is @NoImplicitPrelude@.
    sessionExtensions :: !(IORef [Text]),
    -- | The compiler of the modules of the session, after the first
    -- input. The first input installs the session package, which has no
    -- modules, and its dependencies. Each module then compiles in this
    -- process. The session package does not get the modules.
    sessionCompiler :: !(IORef (Maybe SessionCompiler))
  }

-- | A module of an earlier input.
data SessionModule = SessionModule
  { sessionModuleNumber :: !Int,
    -- | The names that the module defines.
    sessionModuleNames :: ![Text],
    -- | If the module has declarations of the user. Such a module can have
    -- instances, so a new module imports it also when a later input hides
    -- each of its names.
    sessionModuleDeclarations :: !Bool
  }

-- | Run a session. The first argument supplies the reporter that shows the
-- build of the image. The reporter must stop before the first prompt,
-- because a live view erases the lines below it.
replSession :: ((ProgressReporter -> IO FilePath) -> IO FilePath) -> (ModuleCompileConfig -> ModuleCompileConfig) -> ReplOptions -> ReplStreams -> IO ()
replSession withReporter given options streams =
  case replBuildRoot options of
    Just root -> run root
    Nothing -> bracket (getTemporaryDirectory >>= \directory -> mkdtemp (directory </> "aihc-repl-")) removePathForcibly run
  where
    run directory = do
      root <- makeAbsolute directory
      createDirectoryIfMissing True (root </> "session" </> "src")
      -- The build of the image and the compiler of the inputs share one
      -- cache, so the session decodes the facts of a store package one
      -- time. The session does not change a store package.
      cache <- newProviderCache
      caches <- newCommandCaches
      let adjust config = (given config) {compileProviderCache = Just cache}
      let write stream =
            case stream of
              EngineStdout -> replWriteOutput streams
              EngineStderr -> replWriteError streams
          start backend = do
            session <- Session backend streams caches adjust options root <$> newIORef 1 <*> newIORef [] <*> newIORef [] <*> newIORef [] <*> newIORef Nothing
            loop session
      case replEngine options of
        ReplEngineWasm -> do
          image <- withReporter (\reporter -> buildWasmImage caches reporter adjust options root)
          readable <- makeAbsolute "."
          withOutputEngine write (Just readable) image $ \engine -> do
            startGuest engine
            start (wasmBackend engine)
        ReplEngineNative -> do
          target <- maybe (ioError (userError "The native engine of the repl needs a host that aihc supports: ARM64 macOS or AMD64 Linux. Use --engine=wasm on this host.")) pure hostNativeTarget
          image <- withReporter (\reporter -> buildNativeImage caches reporter adjust options root target)
          withNativeReplEngine write image $ \engine ->
            nativeBackend target engine >>= start

-- | Read inputs until the end of the input or the command @:quit@.
loop :: Session -> IO ()
loop session = do
  next <- readInput (sessionStreams session)
  case next of
    Nothing -> pure ()
    Just text -> do
      continue <- runInput session (classifyInput text)
      when continue (loop session)

-- | Read one input. The lines between @:{@ and @:}@ are one input.
readInput :: ReplStreams -> IO (Maybe Text)
readInput streams = do
  line <- replReadLine streams "aihc> "
  case line of
    Just text | T.strip text == ":{" -> Just . T.intercalate "\n" <$> block []
    _ -> pure line
  where
    block previous = do
      line <- replReadLine streams "aihc| "
      case line of
        Just text | T.strip text /= ":}" -> block (text : previous)
        _ -> pure (reverse previous)

-- | The kinds of input.
data Input
  = InputEmpty
  | -- | A command and its argument.
    InputCommand !Text !Text
  | InputImport !Text
  | InputDeclarations !Text
  | -- | The pattern and the action of a bind statement.
    InputBind !Text !Text
  | InputExpression !Text

-- | The kind of an input. An input that the parser accepts as the
-- declarations of a module is declarations. The parser gives an expression
-- at the top level of a module as a splice, so such an input is not
-- declarations.
classifyInput :: Text -> Input
classifyInput given
  | T.null text = InputEmpty
  | Just command <- T.stripPrefix ":" text =
      let (name, argument) = T.break isSpace command
       in InputCommand name (T.strip argument)
  | firstWord == "import" = InputImport text
  | firstWord == "let" = InputDeclarations (withoutLet text)
  | isDeclarations text = InputDeclarations text
  | Just (pattern', action) <- splitBind text = InputBind pattern' action
  | otherwise = InputExpression text
  where
    text = T.dropWhileEnd isSpace (dropBlankLines given)
    firstWord = T.takeWhile (not . isSpace) text
    dropBlankLines = T.intercalate "\n" . dropWhile (T.null . T.strip) . T.lines

-- | The declarations of a @let@ input. The declarations start in the
-- first column, so the function removes the indentation that the word
-- @let@ gave to the later lines. Declarations in braces lose the braces,
-- because a module can have semicolons between its declarations.
withoutLet :: Text -> Text
withoutLet text =
  case T.lines (T.drop 3 text) of
    [] -> ""
    _
      | Just inner <- T.stripPrefix "{" (T.strip (T.drop 3 text)) >>= T.stripSuffix "}" -> T.strip inner
    first : rest ->
      let indentation = T.length first - T.length (T.stripStart first) + 3
          dedent line = fromMaybe (T.stripStart line) (T.stripPrefix (T.replicate indentation " ") line)
       in T.intercalate "\n" (T.stripStart first : map dedent rest)

isDeclarations :: Text -> Bool
isDeclarations text =
  case parseModule probeConfig ("module AihcReplProbe where\n" <> text) of
    ([], modu) -> not (null (moduleDecls modu)) && not (any isSplice (moduleDecls modu))
    _ -> False
  where
    isSplice decl =
      case decl of
        DeclSourceSpan _ inner -> isSplice inner
        DeclSplice _ -> True
        _ -> False

probeConfig :: ParserConfig
probeConfig = defaultConfig {parserSourceName = "<interactive>", parserExtensions = probeExtensions}

-- | The extensions of the probes. A probe only finds the kind of an input
-- and the names that it defines, so the settings of the session do not
-- change it.
probeExtensions :: [Extension]
probeExtensions = effectiveExtensions GHC2021Edition []

-- | The pattern and the action of a bind statement. The arrow of the
-- statement is the first arrow that is not in brackets, in a string, in a
-- character, or in a line comment.
splitBind :: Text -> Maybe (Text, Text)
splitBind text = go (0 :: Int) (0 :: Int) ' '
  where
    size = T.length text
    at index = if index < size then T.index text index else ' '
    isSymbol = (`elem` ("!#$%&*+./<=>?@\\^|-~:" :: String))
    go depth index previous
      | index >= size = Nothing
      | otherwise =
          let current = at index
           in case current of
                '"' -> go depth (skipString (index + 1)) current
                '\''
                  | isAlphaNum previous || previous == '_' || previous == '\'' -> go depth (index + 1) current
                  | at (index + 1) == '\\' -> go depth (skipCharacter (index + 2)) current
                  | at (index + 2) == '\'' -> go depth (index + 3) current
                _
                  | current `elem` ("([{" :: String) -> go (depth + 1) (index + 1) current
                  | current `elem` (")]}" :: String) -> go (depth - 1) (index + 1) current
                  | current == '-' && at (index + 1) == '-' && not (isSymbol previous) && not (isSymbol (at (index + 2))) ->
                      go depth (skipLine index) ' '
                  | depth == 0 && current == '<' && at (index + 1) == '-' && not (isSymbol previous) && not (isSymbol (at (index + 2))) ->
                      Just (T.strip (T.take index text), T.strip (T.drop (index + 2) text))
                  | otherwise -> go depth (index + 1) current
    skipString index
      | index >= size = size
      | at index == '\\' = skipString (index + 2)
      | at index == '"' = index + 1
      | otherwise = skipString (index + 1)
    skipCharacter index
      | index >= size = size
      | at index == '\'' = index + 1
      | otherwise = skipCharacter (index + 1)
    skipLine index
      | index >= size || at index == '\n' = index
      | otherwise = skipLine (index + 1)

-- | The names that declarations define: the terms, the types, and the
-- members of the types and the classes.
definedNames :: Text -> [Text]
definedNames declarations =
  nub (concatMap names (exportsEntries (moduleDeclarationExports mempty (ModuleUnit package probeExtensions modu mempty [] noModuleSource))))
  where
    (_, modu) = parseModule probeConfig ("module AihcReplProbe where\n" <> declarations)
    package = Package sessionPackage (PackageId sessionPackageId)
    names entry =
      case entry of
        ExportTerm name _ -> [name]
        ExportType name _ -> [name]
        ExportConstructors _ members -> members
        ExportRecordFields _ members -> members
        ExportMethods _ members -> members
        ExportAssociatedTypes _ members -> members
        ExportFixity _ _ -> []
        ExportTypeFixity _ _ -> []
        ExportMethodClass _ _ -> []

-- | Do one input. The result is 'False' when the session must stop.
runInput :: Session -> Input -> IO Bool
runInput session input =
  case input of
    InputEmpty -> pure True
    InputCommand name argument -> runCommand session name argument
    InputImport declaration -> do
      checked <- checkSettings session (\imports extensions -> (imports <> [declaration], extensions))
      when checked (modifyIORef' (sessionImports session) (<> [declaration]))
      pure True
    InputDeclarations declarations -> do
      outcome <- compileForm session (declarationsForm declarations)
      case outcome of
        Left message -> writeError session message >> pure True
        Right (number, loadable) -> do
          mapM_ (backendLoad (sessionBackend session)) loadable
          keepModule session number (definedNames declarations) True
          pure True
    InputBind pattern' action -> do
      let names = definedNames ("(" <> pattern' <> ") = ()")
      outcome <- compileForm session (cellForm names (Just pattern') AfterNothing action)
      case outcome of
        Left message -> writeError session message >> pure True
        Right compiled -> runModule session names compiled
    InputExpression expression -> do
      outcome <- firstForm session [valueForm expression, unitActionForm expression, cellForm ["it"] Nothing AfterShow expression, cellForm ["it"] Nothing AfterNothing expression]
      case outcome of
        Left message -> writeError session message >> pure True
        Right (names, compiled) -> runModule session names compiled

-- | Compile the forms in order and give the first form that compiles, with
-- the names that it defines. If no form compiles, the result is the
-- message of the first form.
firstForm :: Session -> [Form] -> IO (Either String ([Text], (Int, Maybe FilePath)))
firstForm session forms = go forms Nothing
  where
    go remaining failure =
      case remaining of
        [] -> pure (Left (fromMaybe "The input has no form." failure))
        form : rest -> do
          outcome <- compileForm session form
          case outcome of
            Right compiled -> pure (Right (formNames form, compiled))
            Left message -> go rest (Just (fromMaybe message failure))

-- | Load a compiled module and run its closure. A module that defines
-- names stays in the session. An exception in the closure is a message,
-- and the session continues. A trap stops the guest of the WebAssembly
-- engine, and a fatal error stops the program of the native engine. Then
-- the engine cannot run more code. Thus, such a failure is an error of the
-- command.
runModule :: Session -> [Text] -> (Int, Maybe FilePath) -> IO Bool
runModule session names (number, loadable) = do
  let backend = sessionBackend session
  mapM_ (backendLoad backend) loadable
  outcome <- backendRun backend number
  unless (null names) (keepModule session number names False)
  case outcome of
    Right _ -> pure True
    Left failure -> do
      running <- backendIsRunning backend
      if running
        then writeError session ("*** Exception: " <> failure) >> pure True
        else ioError (userError ("The code of the input had a fatal error, and the session cannot continue: " <> failure))

keepModule :: Session -> Int -> [Text] -> Bool -> IO ()
keepModule session number names declarations =
  modifyIORef' (sessionModules session) (SessionModule number names declarations :)

writeError :: Session -> String -> IO ()
writeError session message =
  replWriteError (sessionStreams session) (TE.encodeUtf8 (T.pack message <> "\n"))

writeOutput :: Session -> Text -> IO ()
writeOutput session message =
  replWriteOutput (sessionStreams session) (TE.encodeUtf8 (message <> "\n"))

-- | Do a command. The result is 'False' when the session must stop.
runCommand :: Session -> Text -> Text -> IO Bool
runCommand session name argument
  | name `elem` ["quit", "q"] = pure False
  | name `elem` ["help", "?"] = writeOutput session helpText >> pure True
  | name == "set",
    Just extension <- T.stripPrefix "-X" argument,
    Just _ <- parseExtensionSettingName extension = do
      checked <- checkSettings session (\imports extensions -> (imports, extensions <> [extension]))
      when checked (modifyIORef' (sessionExtensions session) (<> [extension]))
      pure True
  | name == "doc" = showDocumentation session argument >> pure True
  | otherwise = do
      writeError session ("The command :" <> T.unpack name <> " is not known or has an argument that is not correct. Use :help for the commands.")
      pure True

-- | Do the command @:doc@. The session finds the name in the scope of the
-- subsequent input, in the namespace of the terms and in the namespace of
-- the types. For each entity, it shows the documentation comment from the
-- documentation table of the module of that entity. An operator can be in
-- brackets.
showDocumentation :: Session -> Text -> IO ()
showDocumentation session argument
  | T.null requested = writeError session "The command :doc needs a name. An example is :doc map."
  | otherwise = do
      outcome <- try $ do
        compiler <- sessionModuleCompiler session
        scope <- probeScope compiler
        let entities = [(namespace, global) | namespace <- [ResolutionNamespaceTerm, ResolutionNamespaceType], Just global <- [scope namespace (nameFromText requested)]]
        texts <- mapM (documentation compiler) entities
        pure (entities, [text | Just text <- texts])
      case outcome of
        Left failure -> writeError session (describeFailure [] failure)
        Right ([], _) -> writeError session ("The name " <> T.unpack requested <> " is not in scope.")
        Right (_, []) -> writeError session ("The name " <> T.unpack requested <> " has no documentation comment.")
        Right (_, texts) -> writeOutput session (T.intercalate "\n\n" texts)
  where
    requested = fromMaybe argument (T.stripPrefix "(" argument >>= T.stripSuffix ")")
    documentation compiler (namespace, global) = do
      docs <- sessionModuleDocs compiler (globalNamePackage global) (globalNameModule global)
      pure (docs >>= lookupDeclDoc (if namespace == ResolutionNamespaceType then DocType else DocTerm) (globalNameText global))
    -- The scope of a module that has only the imports of the session and
    -- the imports of the earlier modules.
    probeScope compiler = do
      number <- readIORef (sessionNext session)
      writeIORef (sessionNext session) (number + 1)
      extensions <- readIORef (sessionExtensions session)
      imports <- readIORef (sessionImports session)
      modules <- readIORef (sessionModules session)
      let source = sessionRoot session </> "session" </> "src" </> T.unpack (moduleName number) <.> "hs"
      TIO.writeFile source (moduleText extensions imports modules number (Form [] (\_ _ -> "")))
      -- The scope keeps the tree of the module and not its file.
      sessionScope compiler source `finally` removePathForcibly source

-- | The text of the command @:help@.
helpText :: Text
helpText =
  T.intercalate
    "\n"
    [ "An input is declarations, a bind statement, an expression, an import, or a command.",
      "  :{                Start an input of more than one line. The line :} is its end.",
      "  :set -XNAME       Set a language extension for the subsequent inputs.",
      "  :doc NAME         Show the documentation comment of a name.",
      "  :help, :?         Show this text.",
      "  :quit, :q         Stop the session."
    ]

-- | Compile a module that has only the settings that the function gives
-- from the imports and the extensions of the session. The settings are
-- correct if the module compiles.
checkSettings :: Session -> ([Text] -> [Text] -> ([Text], [Text])) -> IO Bool
checkSettings session change = do
  imports <- readIORef (sessionImports session)
  extensions <- readIORef (sessionExtensions session)
  let (newImports, newExtensions) = change imports extensions
  writeIORef (sessionImports session) newImports
  writeIORef (sessionExtensions session) newExtensions
  outcome <- compileForm session (Form [] (\_ _ -> ""))
  writeIORef (sessionImports session) imports
  writeIORef (sessionExtensions session) extensions
  case outcome of
    Left message -> writeError session message >> pure False
    Right _ -> pure True

-- | The code of a module for one input.
data Form = Form
  { -- | The names that the code defines.
    formNames :: ![Text],
    -- | The code, from the number of the module and the older definitions.
    formCode :: !(Int -> Older -> Text)
  }

-- | The number of the newest earlier module that defines a name.
type Older = Text -> Maybe Int

declarationsForm :: Text -> Form
declarationsForm declarations = Form (definedNames declarations) (\_ _ -> declarations)

-- | An expression with a value that has a @Show@ instance. The name @it@
-- gets the value.
valueForm :: Text -> Form
valueForm expression =
  Form ["it"] $ \number older ->
    T.unlines
      [ "it =",
        indented (withOlder older ["it"] expression),
        runDefinition number "AihcReplP.print it"
      ]

-- | An action with the result @()@.
unitActionForm :: Text -> Form
unitActionForm expression =
  Form [] $ \number _ ->
    runDefinition number ("(AihcReplP.>>=)\n" <> bracketed expression <> "\n    (\\() -> AihcReplP.pure ())")

-- | What a module does with the result of its action, after it puts the
-- result in the cell.
data After
  = AfterNothing
  | AfterShow

-- | An action with a result that the given names get. With a pattern, the
-- names are the variables of the pattern. Without a pattern, there is one
-- name, and it gets the result.
--
-- The action runs in the closure of the module, and the closure puts the
-- result in a cell. The value of the module reads the cell. The cell has
-- no type, so the value gets its type from a second copy of the action,
-- which no code evaluates.
cellForm :: [Text] -> Maybe Text -> After -> Text -> Form
cellForm names pattern' after action =
  Form names $ \number older ->
    let name base = base <> T.pack (show number)
        scoped = withOlder older names action
        cell = name "aihcReplCell"
        result = name "aihcReplResult"
        proxy = name "aihcReplType"
        value = name "aihcReplValue"
        bound = name "aihcReplBound"
        selector variable =
          case pattern' of
            Just given -> bindingName variable <> " = case " <> value <> " of { " <> given <> " -> " <> bindingName variable <> " }"
            Nothing -> bindingName variable <> " = " <> value
        check =
          case pattern' of
            Just given -> "(case " <> bound <> " of { " <> given <> " -> AihcReplP.pure () })"
            Nothing -> "(AihcReplP.pure ())"
        finish =
          case after of
            AfterNothing -> check
            AfterShow -> "(AihcReplP.print " <> bound <> ")"
     in T.unlines
          ( [ "{-# NOINLINE " <> cell <> " #-}",
              cell <> " :: AihcReplR.IORef ()",
              cell <> " = AihcReplU.unsafePerformIO (AihcReplR.newIORef ())",
              result <> " :: AihcReplP.IO a -> a",
              result <> " _ = AihcReplP.undefined",
              proxy <> " = " <> result,
              bracketed scoped,
              value <> " = AihcReplP.asTypeOf (AihcReplC.unsafeCoerce (AihcReplU.unsafePerformIO (AihcReplR.readIORef " <> cell <> "))) " <> proxy
            ]
              <> map selector names
              <> [ runDefinition
                     number
                     ( "(AihcReplP.>>=)\n"
                         <> bracketed scoped
                         <> "\n    (\\"
                         <> bound
                         <> " -> AihcReplR.writeIORef "
                         <> cell
                         <> " (AihcReplC.unsafeCoerce (AihcReplP.asTypeOf "
                         <> bound
                         <> " "
                         <> value
                         <> ")) AihcReplP.>> "
                         <> finish
                         <> ")"
                     )
                 ]
          )

-- | Code that defines names and can refer to the older definitions of the
-- same names. In a bind statement such as @x <- pure (x + 1)@, the second
-- @x@ is the older definition. The code becomes the body of a function
-- with these names as parameters, and the function gets the older
-- definitions.
withOlder :: Older -> [Text] -> Text -> Text
withOlder older names code =
  case [(name, number) | name <- names, Just number <- [older name]] of
    [] -> code
    found ->
      T.intercalate
        "\n"
        [ "(\\" <> T.unwords (map (bindingName . fst) found) <> " ->",
          indented code,
          "  ) " <> T.unwords [qualifierName number <> "." <> name | (name, number) <- found]
        ]

-- | The definition of the closure of a module. The closure does the
-- action and then writes the buffers of the standard streams.
runDefinition :: Int -> Text -> Text
runDefinition number action =
  T.intercalate
    "\n"
    [ runName number <> " :: AihcReplP.IO ()",
      runName number <> " = AihcReplE.finally",
      bracketed action,
      "    (AihcReplIO.hFlush AihcReplIO.stdout AihcReplP.>> AihcReplIO.hFlush AihcReplIO.stderr)"
    ]

-- | Code in brackets, as an argument on lines of its own. Each line of the
-- code gets the same indentation, so the layout of the code does not
-- change.
bracketed :: Text -> Text
bracketed code = "    (\n" <> indented code <> "\n    )"

indented :: Text -> Text
indented = T.intercalate "\n" . map ("      " <>) . T.lines

-- | A name as an import or a binder has it: an operator is in brackets.
bindingName :: Text -> Text
bindingName name =
  case T.uncons name of
    Just (first, _) | isAlpha first || first == '_' -> name
    _ -> "(" <> name <> ")"

sessionPackage :: Text
sessionPackage = "aihc-repl"

sessionPackageId :: Text
sessionPackageId = "aihc-repl-0"

-- | The qualifier of the names of a module of the session.
qualifierName :: Int -> Text
qualifierName number = "AihcReplM" <> T.pack (show number)

moduleName :: Int -> Text
moduleName number = "AihcRepl" <> T.pack (show number)

runName :: Int -> Text
runName number = "aihcReplRun" <> T.pack (show number)

-- | The text of the module of a form. The module hides each name that the
-- form or an earlier module defines from the imports that can supply an
-- older definition of the name.
moduleText :: [Text] -> [Text] -> [SessionModule] -> Int -> Form -> Text
moduleText extensions imports modules number form =
  T.unlines
    ( ["{-# LANGUAGE " <> extension <> " #-}" | extension <- extensions]
        <> [ "module " <> moduleName number <> " where",
             "import Prelude" <> hiding allNames,
             "import qualified Prelude as AihcReplP",
             "import qualified Control.Exception as AihcReplE",
             "import qualified Data.IORef as AihcReplR",
             "import qualified System.IO as AihcReplIO",
             "import qualified System.IO.Unsafe as AihcReplU",
             "import qualified Unsafe.Coerce as AihcReplC"
           ]
        <> map userImport imports
        <> earlierImports (formNames form) modules
        <> [formCode form number older]
    )
  where
    older name =
      case [sessionModuleNumber modu | modu <- modules, name `elem` sessionModuleNames modu] of
        found : _ -> Just found
        [] -> Nothing
    -- The modules with the older definitions of the names of the form.
    -- The code of the form refers to them with a qualifier.
    qualified = nub [found | name <- formNames form, Just found <- [older name]]
    allNames = nub (formNames form <> concatMap sessionModuleNames modules)
    hiding names
      | null names = ""
      | otherwise = " hiding (" <> T.intercalate ", " (map bindingName names) <> ")"
    -- An import with an import list, or a qualified import, gets no
    -- hiding list.
    userImport declaration
      | any (`T.isInfixOf` declaration) ["(", "qualified", "hiding"] = declaration
      | otherwise = declaration <> hiding allNames
    -- The modules have the newest module first. A module hides the names
    -- that the form and the newer modules define.
    earlierImports _ [] = []
    earlierImports newer (modu : rest) =
      let visible = filter (`notElem` newer) (sessionModuleNames modu)
          name = moduleName (sessionModuleNumber modu)
          plain = "import " <> name <> hiding (filter (`elem` sessionModuleNames modu) newer)
       in [plain | sessionModuleDeclarations modu || not (null visible)]
            <> ["import qualified " <> name <> " as " <> qualifierName (sessionModuleNumber modu) | sessionModuleNumber modu `elem` qualified]
            <> earlierImports (nub (newer <> sessionModuleNames modu)) rest

-- | Compile the module of a form and make the file that the engine loads.
-- The result is the number of the module and the path of the file, or the
-- message of the compiler. A module without code, such as a module with
-- only a type synonym, has no file.
compileForm :: Session -> Form -> IO (Either String (Int, Maybe FilePath))
compileForm session form = do
  number <- readIORef (sessionNext session)
  writeIORef (sessionNext session) (number + 1)
  extensions <- readIORef (sessionExtensions session)
  imports <- readIORef (sessionImports session)
  modules <- readIORef (sessionModules session)
  let root = sessionRoot session
      source = root </> "session" </> "src" </> T.unpack (moduleName number) <.> "hs"
  TIO.writeFile source (moduleText extensions imports modules number form)
  outcome <- try $ do
    compiler <- sessionModuleCompiler session
    compileSessionModule compiler source
  case outcome of
    Left failure -> do
      removePathForcibly source
      pure (Left (describeFailure [source, makeRelative (root </> "session") source] failure))
    Right object -> do
      let base = root </> "modules" </> T.unpack (moduleName number)
      size <- getFileSize object
      if size == 0
        then pure (Right (number, Nothing))
        else do
          createDirectoryIfMissing True (takeDirectory base)
          Right . (number,) . Just <$> backendPrepare (sessionBackend session) object base

-- | The compiler of the modules of the session. The first input installs
-- the session package and makes the compiler. The session package has no
-- modules, so the plan and the install do not change for a later input.
sessionModuleCompiler :: Session -> IO SessionCompiler
sessionModuleCompiler session = do
  known <- readIORef (sessionCompiler session)
  case known of
    Just compiler -> pure compiler
    Nothing -> do
      let root = sessionRoot session
          reporter = quietProgress stderr
          options = packageOptions (backendTarget (sessionBackend session)) (sessionOptions session) root
      writeFile (root </> "session" </> T.unpack sessionPackage <.> "cabal") (packageDescription (sessionOptions session))
      plan <- planInstall (sessionCaches session) reporter options
      compiler <- newSessionCompiler (sessionCaches session) reporter options (sessionAdjust session) plan (Just sessionLanguage)
      writeIORef (sessionCompiler session) (Just compiler)
      pure compiler

-- | The message of a failure of the compiler. Each name of the generated
-- file becomes @<interactive>@. The first name must be the longest.
describeFailure :: [FilePath] -> IOException -> String
describeFailure names failure =
  T.unpack (T.strip (foldl (\text name -> T.replace (T.pack name) "<interactive>" text) (T.pack message) names))
  where
    message
      | isUserError failure = ioeGetErrorString failure
      | otherwise = show failure

-- | The language of the modules of the session.
sessionLanguage :: String
sessionLanguage = "GHC2021"

-- | The Cabal file of the session package. The package has no modules.
packageDescription :: ReplOptions -> String
packageDescription options =
  unlines
    ( [ "cabal-version: 3.0",
        "name: " <> T.unpack sessionPackage,
        "version: 0",
        "build-type: Simple",
        "",
        "library",
        "  hs-source-dirs: src",
        "  default-language: " <> sessionLanguage,
        "  build-depends:",
        "    base,"
      ]
        <> ["    " <> constraint <> "," | constraint <- replPackageConstraints options]
    )

-- | Build the image of the WebAssembly engine of the session and give its
-- path. The image has the guest program and the packages of the options.
buildWasmImage :: CommandCaches -> ProgressReporter -> (ModuleCompileConfig -> ModuleCompileConfig) -> ReplOptions -> FilePath -> IO FilePath
buildWasmImage caches reporter adjust options root = do
  guest <- engineGuestPath
  images <-
    buildWithCaches
      caches
      reporter
      (imageOptions Wasm32Wasip3 options root)
        { buildInput = guest,
          buildSourceDirectories = [takeDirectory guest],
          buildOutput = Just (root </> "image.wasm")
        }
      adjust
  case images of
    [image] -> pure image
    _ -> ioError (userError "the image build gave no image")

-- | Build the image of the native engine of the session and give its
-- path. The image is a package with the guest program and its C file. The
-- package depends on the packages of the options.
buildNativeImage :: CommandCaches -> ProgressReporter -> (ModuleCompileConfig -> ModuleCompileConfig) -> ReplOptions -> FilePath -> NativeTarget -> IO FilePath
buildNativeImage caches reporter adjust options root target = do
  (guest, engineSource) <- nativeGuestPaths
  loaderSource <- nativeLoaderPath
  let directory = root </> "guest"
  createDirectoryIfMissing True directory
  copyFile guest (directory </> "Guest.hs")
  copyFile engineSource (directory </> "aihc_repl_engine.c")
  copyFile loaderSource (directory </> "aihc_native_loader.c")
  writeFile (directory </> nativeGuestName <.> "cabal") (nativeGuestDescription options)
  images <-
    buildWithCaches
      caches
      reporter
      (imageOptions target options root)
        { buildInput = directory,
          buildOutput = Just (root </> "bin"),
          buildExecutables = [nativeGuestName]
        }
      adjust
  case images of
    [image] -> makeAbsolute image
    _ -> ioError (userError "the image build gave no image")

-- | The name of the package and of the executable of the native image.
nativeGuestName :: String
nativeGuestName = "aihc-repl-guest"

-- | The Cabal file of the native image.
nativeGuestDescription :: ReplOptions -> String
nativeGuestDescription options =
  unlines
    ( [ "cabal-version: 3.0",
        "name: " <> nativeGuestName,
        "version: 0",
        "build-type: Simple",
        "",
        "executable " <> nativeGuestName,
        "  main-is: Guest.hs",
        "  c-sources:",
        "    aihc_repl_engine.c",
        "    aihc_native_loader.c",
        "  default-language: Haskell2010",
        "  build-depends:",
        "    base,"
      ]
        <> ["    " <> constraint <> "," | constraint <- replPackageConstraints options]
    )

-- | The options of the build of an image for the target.
imageOptions :: NativeTarget -> ReplOptions -> FilePath -> BuildOptions
imageOptions target options root =
  BuildOptions
    { buildInput = root,
      buildSourceDirectories = [],
      buildPackageConstraints = replPackageConstraints options,
      buildTarget = target,
      buildStoreRoot = replStoreRoot options,
      buildBuildRoot = Just (root </> "image"),
      buildWorkspace = Nothing,
      buildKeepCore = False,
      buildRemarks = False,
      buildKeepGrin = False,
      buildKeepLir = False,
      buildKeepNative = False,
      buildLint = False,
      buildCheckPrimBounds = False,
      buildProfileAllocations = False,
      buildTicky = False,
      buildCoverage = False,
      buildProfile = False,
      buildDebugSymbols = False,
      buildInfoTableMap = False,
      buildLto = False,
      buildOptimization = O0,
      buildObjectModel = EnumeratedObjects,
      buildNoLink = False,
      buildOnlyDependencies = False,
      buildNoPie = False,
      buildEngineImage = True,
      buildVerbose = False,
      buildPrintTimings = False,
      buildTimingReport = Nothing,
      buildOutput = Nothing,
      buildExecutables = [],
      buildPlanOptions = sessionPlanOptions
    }

-- | The options that install the session package for the target. The
-- WebAssembly engine loads shared modules, so its code is position
-- independent.
packageOptions :: NativeTarget -> ReplOptions -> FilePath -> InstallOptions
packageOptions target options root =
  InstallOptions
    { installPackageTarget = root </> "session",
      installStoreRoot = replStoreRoot options,
      installBuildRoot = Just (root </> "session-build"),
      installImmutable = False,
      installKeepCore = False,
      installRemarks = False,
      installKeepGrin = False,
      installKeepNative = False,
      installLint = False,
      installCheckPrimBounds = False,
      installLto = False,
      installOptimization = O0,
      installReinstall = False,
      installNoCode = False,
      installPositionIndependent = target == Wasm32Wasip3,
      installVerbose = False,
      installPrintTimings = False,
      installTimingReport = Nothing,
      installTarget = target,
      installWorkspace = Nothing,
      installPlanOptions = sessionPlanOptions
    }

-- | The plan options of the builds of a session. The builds use no lock,
-- because a lock would be in the working directory of the user.
sessionPlanOptions :: PlanOptions
sessionPlanOptions = defaultPlanOptions {planUseLock = False}
