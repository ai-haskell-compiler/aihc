{-# LANGUAGE OverloadedStrings #-}

-- | Run one splice and convert its result.
--
-- This module does not know how the closure of a splice runs. The caller
-- gives a function that runs the closure, for example in a WebAssembly
-- engine or in a native engine. The caller also gives the facts of the
-- names that are not local to the module. Thus, the command line and a
-- different host can use the same code.
--
-- The body of a splice can use the modules of its own package. The splice
-- package has a copy of these modules. The quotes of the copies give their
-- names the package id of the original package, and each reply gives a
-- name with that id. Thus, a name that a splice keeps in the code that it
-- makes is correct in the original package. The compiler also changes the
-- id of the splice package to the id of the original package in each
-- message from the splice.
module Aihc.Th.Run
  ( SpliceEnvironment (..),
    runSpliceClosure,
    spliceAt,
    convertResult,
    resultTrees,
    docsTree,
    docsFromTree,
    foreignFilesTree,
    foreignFilesFromTree,
    renamePackageId,
    describeFailure,
  )
where

import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Resolve (OperatorFixity, SourceLocation (..), spanLocation)
import Aihc.Resolve.Types (GlobalName (..), PackageId (..), ResolutionNamespace (..))
import Aihc.Th.Convert (declarationsFromTree, expressionFromTree, patternResultFromTree, typeResultFromTree)
import Aihc.Th.Reify (fixityTree, reifyConStrictness, reifyInfo, reifyRoles, reifyType)
import Aihc.Th.Request (ForeignSourceLanguage, Request (..), RequestName (..), extensionsReply, foreignLanguageConstructor, foreignLanguageFromConstructor, globalNameTree, lookupNameReply, reportedFailure, requestFromTree, requestName)
import Aihc.Th.Splices (FactsAnswer, LocalFacts, LocalFixity, NameLookup, ScopedName (..), Splice (..), SpliceRequest (..), SpliceResult (..))
import Aihc.Th.Wire (Tree (..), decodeTree, encodeTree)
import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Control.Monad (forM_, join)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isUpper)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import System.IO.Error (ioeGetErrorString, isUserError)

-- | The facts that the splices of one request use, apart from the facts
-- of the module itself.
data SpliceEnvironment = SpliceEnvironment
  { -- | The request of the module.
    spliceEnvironmentRequest :: !SpliceRequest,
    -- | The package id of the splice package, then the package id of the
    -- original package.
    spliceEnvironmentPackageIds :: !(Text, Text),
    -- | The package id of the @aihc-prim@ package, if the splice can use
    -- it.
    spliceEnvironmentPrimPackage :: !(Maybe PackageId),
    -- | The package of a module of GHC's @ghc-internal@, by the name of
    -- the module, if the splice can use such a package.
    spliceEnvironmentGhcInternal :: !(Text -> Maybe PackageId),
    -- | The facts of a name that the local facts do not have.
    spliceEnvironmentFacts :: !(FactsAnswer -> GlobalName -> IO (Either Text Tree)),
    -- | The fixity of a name that the local fixities do not have.
    spliceEnvironmentFixity :: !(GlobalName -> IO (Either Text (Maybe OperatorFixity))),
    -- | Show a warning that a splice reported.
    spliceEnvironmentWarn :: !(Text -> IO ()),
    -- | Keep the documentation that a splice added with @putDoc@. The tree
    -- is the location, with the global name of the declaration.
    spliceEnvironmentPutDoc :: !(Tree -> Text -> IO ()),
    -- | The documentation that a splice of another module added at a
    -- location, for @getDoc@. The tree is as for 'spliceEnvironmentPutDoc'.
    spliceEnvironmentGetDoc :: !(Tree -> IO (Maybe Text)),
    -- | Give the path of a new temporary file with a suffix, for
    -- @addTempFile@, or the cause when the splice cannot write a file.
    spliceEnvironmentTempFile :: !(Text -> IO (Either Text FilePath)),
    -- | Keep a foreign source file that a splice added to the module: the
    -- language and the text of the file. The result is the cause when the
    -- host cannot compile a foreign source file.
    spliceEnvironmentForeignSource :: !(ForeignSourceLanguage -> Text -> IO (Either Text ())),
    -- | Keep the path of a file that a splice gave to @addDependentFile@.
    spliceEnvironmentAddDependentFile :: !(FilePath -> IO ())
  }

-- | Run the closure of the splice at a position of the request. The first
-- argument runs the closure of that splice. It gets the function that
-- answers each request of the closure, and it gives the messages that the
-- closure sent. The result is the tree that the splice sent, with the
-- package ids of the original package, and its conversion to the surface
-- syntax.
runSpliceClosure :: ((ByteString -> IO ByteString) -> IO [ByteString]) -> SpliceEnvironment -> Int -> NameLookup -> LocalFacts -> LocalFixity -> IO (Tree, SpliceResult)
runSpliceClosure runClosure environment index lookupName localFacts localFixity = do
  splice <- spliceAt request index
  let reify answer global = localFacts answer global >>= maybe (spliceEnvironmentFacts environment answer global) pure
      fixity global = localFixity global >>= maybe (spliceEnvironmentFixity environment global) (pure . Right)
  requests <- newIORef []
  let location = spliceLocation request (join (lookup index (zip [0 ..] (spliceRequestSpans request))))
  outcome <- try (runClosure (answerRequest fromGuest toGuest lookupName reify fixity (spliceEnvironmentPutDoc environment) (spliceEnvironmentGetDoc environment) (spliceEnvironmentTempFile environment) (spliceEnvironmentForeignSource environment) (spliceEnvironmentAddDependentFile environment) request location requests))
  made <- reverse <$> readIORef requests
  forM_ [message | RequestReport False message <- made] (spliceEnvironmentWarn environment)
  -- A report of an error is the cause of a failure of the closure, so the
  -- report comes before the failure itself.
  case (reportedFailure made, outcome) of
    (Just message, _) -> ioError (userError (T.unpack message))
    (Nothing, Left failure) -> ioError (userError ("splice " <> show index <> describeRequests made <> ": " <> describeFailure failure))
    (Nothing, Right [message]) -> do
      resultTree <- either (ioError . userError . T.unpack) (pure . fromGuest) (decodeTree message)
      -- The declarations of @addTopDecls@ go with the result of the
      -- splice, so the file of splice results also has them.
      let tree =
            case [declarations | RequestTopDecls declarations <- made] of
              [] -> resultTree
              added -> TreeNode "AddedTopDecls" [TreeNode "TopDecls" added, resultTree]
      result <- either (ioError . userError . T.unpack) pure (convertResult splice tree)
      pure (tree, result)
    (Nothing, Right messages) -> ioError (userError ("a splice sent " <> show (length messages) <> " messages"))
  where
    request = spliceEnvironmentRequest environment
    packageIds = spliceEnvironmentPackageIds environment
    fromGuest = fromSplice packageIds (spliceEnvironmentPrimPackage environment) (spliceEnvironmentGhcInternal environment)
    toGuest = toSplice (spliceEnvironmentPrimPackage environment)

-- | The splice at a position of the request.
spliceAt :: SpliceRequest -> Int -> IO Splice
spliceAt request index =
  maybe (ioError (userError ("The request has no splice " <> show index <> "."))) pure (lookup index (zip [0 ..] (spliceRequestSplices request)))

-- | The result of a splice from its tree.
convertResult :: Splice -> Tree -> Either Text SpliceResult
convertResult splice tree =
  case tree of
    TreeNode "AddedTopDecls" [TreeNode "TopDecls" added, result] ->
      AddedTopDecls . concat <$> mapM declarationsFromTree added <*> convertResult splice result
    _ ->
      case splice of
        ExpressionSplice _ -> ExpressionResult <$> expressionFromTree tree
        TypeSplice _ -> TypeResult <$> typeResultFromTree tree
        PatternSplice _ -> PatternResult <$> patternResultFromTree tree
        DeclarationSplice _ -> DeclarationResult <$> declarationsFromTree tree

-- | The trees of a file of splice results, by the position of the splice.
resultTrees :: Tree -> Either Text (Map Int Tree)
resultTrees tree =
  case tree of
    TreeNode "Results" entries -> Map.fromList <$> mapM entry entries
    _ -> Left "The file of splice results is not correct."
  where
    entry value =
      case value of
        TreeNode "Result" [TreeInteger index, result] -> Right (fromInteger index, result)
        _ -> Left "The file of splice results is not correct."

-- | The tree of a file of documentation: the location of each entry, as
-- 'spliceEnvironmentPutDoc' gets it, and its text.
docsTree :: [(Tree, Text)] -> Tree
docsTree entries = TreeNode "Docs" [TreeNode "Doc" [place, TreeString text] | (place, text) <- entries]

-- | The entries of a file of documentation, as 'docsTree' gives them.
docsFromTree :: Tree -> Either Text [(Tree, Text)]
docsFromTree tree =
  case tree of
    TreeNode "Docs" entries -> mapM entry entries
    _ -> Left "The file of documentation is not correct."
  where
    entry value =
      case value of
        TreeNode "Doc" [place, TreeString text] -> Right (place, text)
        _ -> Left "The file of documentation is not correct."

-- | The tree of a file of foreign source files: the language and the text
-- of each file, in the order of addition.
foreignFilesTree :: [(ForeignSourceLanguage, Text)] -> Tree
foreignFilesTree files =
  TreeNode "ForeignFiles" [TreeNode "ForeignFile" [TreeString (foreignLanguageConstructor language), TreeString text] | (language, text) <- files]

-- | The entries of a file of foreign source files, as 'foreignFilesTree'
-- gives them.
foreignFilesFromTree :: Tree -> Either Text [(ForeignSourceLanguage, Text)]
foreignFilesFromTree tree =
  case tree of
    TreeNode "ForeignFiles" entries -> mapM entry entries
    _ -> Left "The file of foreign source files is not correct."
  where
    entry value =
      case value of
        TreeNode "ForeignFile" [TreeString language, TreeString text]
          | Just found <- foreignLanguageFromConstructor language -> Right (found, text)
        _ -> Left "The file of foreign source files is not correct."

-- | Change the package id of the splice package to the package id of the
-- original package, in each name of a tree from the splice. The first id
-- of the pair is the id of the splice package.
--
-- The library gives the package @ghc-prim@ to some built-in names, as GHC
-- does. An example is the name that @tupleTypeName@ gives. The function
-- changes that package to the given id of the @aihc-prim@ package, which
-- has these names. The built-in names of 'builtinNames' get the package
-- @ghc-prim@ first.
--
-- A splice can also make a name of GHC's package @ghc-internal@ with
-- @mkNameG@. An example is @text-show@, which names @FdKey@ of
-- @GHC.Internal.Event.Manager@ in this way. The function changes that
-- package to the package that the given function gives for the module of
-- the name. The compiler does not change the package back in a reply,
-- because the quotes of the guest give the aihc package.
fromSplice :: (Text, Text) -> Maybe PackageId -> (Text -> Maybe PackageId) -> Tree -> Tree
fromSplice (splice, original) prim ghcInternal =
  renameGhcInternal ghcInternal
    . maybe id (renamePackageId "ghc-prim" . packageIdText) prim
    . renamePackageId splice original
    . builtinNames

-- | Change the package @ghc-internal@ of each name of a tree to the
-- package that the function gives for the module of the name. A name
-- stays the same if the function gives no package.
renameGhcInternal :: (Text -> Maybe PackageId) -> Tree -> Tree
renameGhcInternal ghcInternal = go
  where
    go tree =
      case tree of
        TreeNode "NameG" [space, TreeNode "PkgName" [TreeString "ghc-internal"], home@(TreeNode "ModName" [TreeString moduleName])]
          | Just identity <- ghcInternal moduleName ->
              TreeNode "NameG" [space, TreeNode "PkgName" [TreeString (packageIdText identity)], home]
        TreeNode constructor fields -> TreeNode constructor (map go fields)
        _ -> tree

-- | Change the given id of the @aihc-prim@ package to @ghc-prim@, in each
-- name of a tree for the splice. This is the inverse of the change of
-- 'fromSplice'. The library gives the package @ghc-prim@ to the built-in
-- names, as GHC does. Thus, a name from @reify@ must have that package
-- too. If not, the name of a built-in type from @reify@ and the name from
-- the library are different, for example the two names of @()@.
toSplice :: Maybe PackageId -> Tree -> Tree
toSplice prim = maybe id (\identity -> renamePackageId (packageIdText identity) "ghc-prim") prim

-- | Change the built-in syntax of a tree to names of @ghc-prim@:
--
-- * The kinds @StarT@ and @ConstraintT@ become the type constructors
--   @Type@ and @Constraint@ of @GHC.Types@.
-- * A boxed tuple with one element is a 'Solo' of @GHC.Tuple@, as in GHC.
--   @TupE [Just e]@ becomes @MkSolo (e)@, @TupP [p]@ becomes
--   @MkSolo (p)@, and @TupleT 1@ becomes @Solo@. The parentheses keep
--   an operator chain in the element apart from the application.
-- * The constructor @(#,#)@ of an unboxed tuple of @GHC.Types@ becomes
--   @Tuple2#@, the name that the core library gives it.
-- * The type constructor @->@ of @GHC.Types@, which @''(->)@ gives,
--   becomes @ArrowT@. The core library does not declare that name.
builtinNames :: Tree -> Tree
builtinNames tree =
  case tree of
    TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], flavour@(TreeNode "NameG" [TreeNode "DataName" [], _, TreeNode "ModName" [TreeString "GHC.Types"]])]
      | Just commas <- T.stripSuffix "#)" =<< T.stripPrefix "(#" occurrence,
        not (T.null commas),
        T.all (== ',') commas ->
          TreeNode "Name" [TreeNode "OccName" [TreeString ("Tuple" <> T.pack (show (T.length commas + 1)) <> "#")], flavour]
    TreeNode "ConT" [name] | name == primName "TcClsName" "GHC.Types" "->" -> TreeNode "ArrowT" []
    TreeNode "StarT" [] -> TreeNode "ConT" [primName "TcClsName" "GHC.Types" "Type"]
    TreeNode "ConstraintT" [] -> TreeNode "ConT" [primName "TcClsName" "GHC.Types" "Constraint"]
    TreeNode "TupleT" [TreeInteger 1] -> TreeNode "ConT" [primName "TcClsName" "GHC.Tuple" "Solo"]
    TreeNode "TupE" [TreeNode "(:)" [TreeNode "Just" [element], TreeNode "[]" []]] ->
      TreeNode "AppE" [TreeNode "ConE" [mkSolo], TreeNode "ParensE" [builtinNames element]]
    TreeNode "TupP" [TreeNode "(:)" [element, TreeNode "[]" []]] ->
      TreeNode "ConP" [mkSolo, TreeNode "[]" [], TreeNode "(:)" [TreeNode "ParensP" [builtinNames element], TreeNode "[]" []]]
    TreeNode constructor fields -> TreeNode constructor (map builtinNames fields)
    _ -> tree
  where
    mkSolo = primName "DataName" "GHC.Tuple" "MkSolo"
    primName space home name =
      TreeNode
        "Name"
        [ TreeNode "OccName" [TreeString name],
          TreeNode "NameG" [TreeNode space [], TreeNode "PkgName" [TreeString "ghc-prim"], TreeNode "ModName" [TreeString home]]
        ]

-- | Change a package id to a different package id, in each name of a tree.
renamePackageId :: Text -> Text -> Tree -> Tree
renamePackageId from to = go
  where
    go tree =
      case tree of
        TreeNode "PkgName" [TreeString identity] | identity == from -> TreeNode "PkgName" [TreeString to]
        TreeNode constructor fields -> TreeNode constructor (map go fields)
        _ -> tree

-- | The message of a failure. A failure of a file operation also names
-- the file and the operation.
describeFailure :: IOException -> String
describeFailure failure
  | isUserError failure = ioeGetErrorString failure
  | otherwise = show failure

-- | The names that a splice asked @reify@ for, for a failure message.
describeRequests :: [Request] -> String
describeRequests made =
  case [name | request <- made, Just name <- [reifiedName request]] of
    [] -> ""
    names -> " (after reify of " <> intercalate ", " (map T.unpack names) <> ")"
  where
    reifiedName request =
      case request of
        RequestReify name _ -> Just name
        RequestReifyRoles name _ -> Just name
        RequestReifyConStrictness name _ -> Just name
        RequestReifyFixity name _ -> Just name
        RequestReifyType name _ -> Just name
        RequestReport {} -> Nothing
        RequestReifyModule {} -> Nothing
        RequestLocation -> Nothing
        RequestPackageRoot -> Nothing
        RequestLookupName {} -> Nothing
        RequestExtensions -> Nothing
        RequestTempFile {} -> Nothing
        RequestTopDecls {} -> Nothing
        RequestForeignSource {} -> Nothing
        RequestPutDoc {} -> Nothing
        RequestGetDoc {} -> Nothing
        RequestAddDependentFile {} -> Nothing

-- | Do the request of a splice and give the bytes of the reply. Each
-- request goes to the list. The reply to a report has no bytes. The reply
-- to @reify@ is an @Either String Info@ value. The reply to @reifyRoles@ is
-- an @Either String [Role]@ value. The reply to @reifyConStrictness@ is an
-- @Either String [DecidedStrictness]@ value. The reply to @reifyFixity@ is
-- an @Either String (Maybe Fixity)@ value. The reply to @reifyType@ is an
-- @Either String Type@ value. A name that the compiler cannot
-- find has no fixity declaration that the compiler knows, so it gives
-- 'Nothing'. The reply to @location@ is the @Loc@ value of the splice.
-- The reply to @getPackageRoot@ is a @FilePath@ value: the directory of
-- the Cabal file of the package.
-- The reply to @extsEnabled@ is a @[String]@ value with the name of each
-- extension that is on in the module of the request. The reply to
-- @putDoc@ has no bytes. The reply to @getDoc@ is a @Maybe String@ value.
-- The reply to @reifyModule@ is an @Either String ModuleInfo@ value.
-- The reply to @addTempFile@ is an @Either String FilePath@ value. The
-- reply to a foreign source file is an @Either String ()@ value. The
-- reply to @addDependentFile@ has no bytes.
answerRequest :: (Tree -> Tree) -> (Tree -> Tree) -> NameLookup -> (FactsAnswer -> GlobalName -> IO (Either Text Tree)) -> (GlobalName -> IO (Either Text (Maybe OperatorFixity))) -> (Tree -> Text -> IO ()) -> (Tree -> IO (Maybe Text)) -> (Text -> IO (Either Text FilePath)) -> (ForeignSourceLanguage -> Text -> IO (Either Text ())) -> (FilePath -> IO ()) -> SpliceRequest -> Tree -> IORef [Request] -> ByteString -> IO ByteString
answerRequest fromGuest toGuest lookupName reify fixity putDoc getDoc tempFile foreignSource addDependentFile request location requests bytes =
  case decodeTree bytes >>= requestFromTree . fromGuest of
    Right made -> do
      modifyIORef' requests (made :)
      case made of
        RequestReport {} -> pure BS.empty
        RequestReify name global -> facts reifyInfo name global
        RequestReifyRoles name global -> facts reifyRoles name global
        RequestReifyConStrictness name global -> facts reifyConStrictness name global
        RequestReifyType name global -> facts reifyType name global
        RequestReifyFixity name requested -> do
          answer <- case requested of
            RequestGlobal global -> fixity global
            RequestScoped scoped -> maybe (pure (Right Nothing)) fixity (scopedName name scoped)
            RequestUnknown -> pure (Right Nothing)
          pure (encodeReply (fixityTree <$> answer))
        -- The compiler knows the imports of the module of the splice only.
        -- GHC also gives the imports of a module of a different package
        -- from its interface.
        RequestReifyModule _ name
          | name == spliceRequestModule request ->
              pure (encodeReply (Right (moduleInfoTree (spliceRequestModuleImports request))))
          | otherwise ->
              pure (encodeReply (Left ("The compiler can only give the imports of the module of the splice, and " <> name <> " is a different module.")))
        RequestLocation -> pure (encodeTree location)
        RequestPackageRoot -> pure (encodeTree (TreeString (T.pack (spliceRequestPackageRoot request))))
        RequestLookupName isType scoped ->
          let namespace = if isType then ResolutionNamespaceType else ResolutionNamespaceTerm
           in pure (encodeTree (toGuest (lookupNameReply scoped (lookupName namespace scoped))))
        RequestExtensions -> pure (encodeTree (extensionsReply (spliceRequestEnabledExtensions request)))
        RequestPutDoc place text -> do
          mapM_ (`putDoc` text) (docKey place)
          pure BS.empty
        RequestGetDoc place -> do
          found <- maybe (pure Nothing) getDoc (docKey place)
          pure (encodeTree (maybe (TreeNode "Nothing" []) (\text -> TreeNode "Just" [TreeString text]) found))
        RequestTopDecls {} -> pure BS.empty
        RequestAddDependentFile path -> BS.empty <$ addDependentFile path
        RequestTempFile suffix -> reply (fmap (TreeString . T.pack) <$> tempFile suffix)
        RequestForeignSource language text -> reply (fmap (const (TreeNode "()" [])) <$> foreignSource language text)
    Left message -> ioError (userError (T.unpack message))
  where
    -- The location of documentation with the global name of its
    -- declaration. The location of a module and of an instance has no
    -- name, so it does not change.
    docKey place =
      case place of
        TreeNode "DeclDoc" [name] -> (\global -> TreeNode "DeclDoc" [globalNameTree global]) <$> docName name
        TreeNode "ArgDoc" [name, position] -> (\global -> TreeNode "ArgDoc" [globalNameTree global, position]) <$> docName name
        TreeNode "ModuleDoc" [] -> Just place
        TreeNode "InstDoc" [_] -> Just place
        _ -> Nothing
    docName tree =
      case tree of
        TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], flavour] ->
          case requestName occurrence flavour of
            RequestGlobal global -> Just global
            RequestScoped scoped -> scopedName occurrence scoped <|> ownName occurrence scoped
            RequestUnknown -> Nothing
        _ -> Nothing
    -- A splice can add documentation to a declaration of its own result.
    -- That declaration is not in scope at the splice. Thus, a name with no
    -- module qualifier that is not in scope is a name of the module of the
    -- splice.
    ownName occurrence scoped =
      case guessedNamespaces occurrence of
        namespace : _
          | isNothing (Syntax.nameQualifier scoped) ->
              Just (GlobalName occurrence (PackageId (spliceRequestPackageId request)) (spliceRequestModule request) namespace)
        _ -> Nothing
    facts question name requested =
      case requested of
        RequestGlobal global -> reply (reify question global)
        RequestScoped scoped ->
          case scopedName name scoped of
            Just global -> reply (reify question global)
            Nothing -> reply (pure (Left (name <> " is not in scope at the splice.")))
        RequestUnknown -> reply (pure (Left ("The compiler can only give the facts of a name with a package and a module, or of a name in scope at the splice, and " <> name <> " is not such a name.")))
    -- A local variable has no facts, as a name not in scope.
    scopedName name scoped = listToMaybe (mapMaybe (\namespace -> globalOf =<< lookupName namespace scoped) (guessedNamespaces name))
    globalOf found =
      case found of
        ScopedGlobal global -> Just global
        ScopedLocal -> Nothing
    reply ask = encodeReply <$> ask
    encodeReply answer =
      encodeTree $ case answer of
        Right value -> TreeNode "Right" [toGuest value]
        Left message -> TreeNode "Left" [TreeString message]

-- | The @ModuleInfo@ value with the name and the package id of each
-- imported module.
moduleInfoTree :: [(Text, Text)] -> Tree
moduleInfoTree imported =
  TreeNode "ModuleInfo" [foldr (\item rest -> TreeNode "(:)" [moduleTree item, rest]) (TreeNode "[]" []) imported]
  where
    moduleTree (name, package) = TreeNode "Module" [TreeNode "PkgName" [TreeString package], TreeNode "ModName" [TreeString name]]

-- | The namespaces where the compiler looks for a name with no package, in
-- order. As with GHC, a name that starts with an upper-case letter or a
-- colon is first a type constructor or a class, and then a data
-- constructor.
guessedNamespaces :: Text -> [ResolutionNamespace]
guessedNamespaces name =
  case T.uncons name of
    Just (first, _)
      | isUpper first || first == ':' -> [ResolutionNamespaceType, ResolutionNamespaceTerm]
    _ -> [ResolutionNamespaceTerm]

-- | The @Loc@ value of a splice: the source file, the package id, the
-- module, and the start and the end of the splice. A splice with no source
-- span gets the position 1:1. GHC gives the column after the last
-- character as the end, as the source span does.
spliceLocation :: SpliceRequest -> Maybe Syntax.SourceSpan -> Tree
spliceLocation request span' =
  TreeNode
    "Loc"
    [ TreeString (T.pack (spliceRequestSourceFile request)),
      TreeString (spliceRequestPackageId request),
      TreeString (spliceRequestModule request),
      position start,
      position end
    ]
  where
    (start, end) =
      case span' >>= spanLocation (spliceRequestSource request) of
        Just (SourceLocation _ startLine startColumn endLine endColumn) -> ((startLine, startColumn), (endLine, endColumn))
        Nothing -> ((1, 1), (1, 1))
    position (line, column) = TreeNode "(,)" [TreeInteger (toInteger line), TreeInteger (toInteger column)]
