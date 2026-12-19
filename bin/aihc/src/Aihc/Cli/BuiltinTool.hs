-- |
-- Module      : Aihc.Cli.BuiltinTool
-- Description : The hsc2hs that aihc downloads from aihc-bootstrap
--
-- hsc2hs needs hsc2hs to build: the @unix@ package has @.hsc@ files, and
-- hsc2hs needs @unix@ through @process@. Thus, aihc cannot easily build
-- hsc2hs on a clean system. The aihc-bootstrap repository builds hsc2hs
-- with aihc, and releases it for each host that aihc supports. aihc
-- downloads that release the first time that a package needs hsc2hs. Then
-- it keeps the release in its cache directory.
--
-- The option @--hsc2hs@ selects the hsc2hs. With @builtin@, the default,
-- aihc uses its own hsc2hs. With @system@, aihc uses the hsc2hs on the
-- search path. Any other value is the path of an hsc2hs. Without the
-- option, the variable @AIHC_HSC2HS@ can give the path.
--
-- A command makes one 'Hsc2hsLocator' and gives it to each build. The
-- locator finds hsc2hs only when a package needs it, and only one time.
module Aihc.Cli.BuiltinTool
  ( Hsc2hsSource (..),
    parseHsc2hsSource,
    renderHsc2hsSource,
    hsc2hsSourceWithEnvironment,
    Hsc2hsLocator,
    newHsc2hsLocator,
    defaultHsc2hsLocator,
    builtinHsc2hsVersion,
    builtinHsc2hsUrl,
  )
where

import Aihc.Cli.Hackage (toolArchiveFetch)
import Aihc.Cli.Memo (newMemo)
import Aihc.Native (NativeTarget (..), hostNativeTarget, renderNativeTarget)
import System.Directory (XdgDirectory (XdgCache), doesFileExist, findExecutable, getXdgDirectory, makeAbsolute)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

-- | Where hsc2hs comes from.
data Hsc2hsSource
  = -- | The release of aihc-bootstrap, downloaded when a package needs it.
    Hsc2hsBuiltin
  | -- | The hsc2hs on the search path.
    Hsc2hsSystem
  | -- | The hsc2hs at this path.
    Hsc2hsPath FilePath
  deriving (Eq, Show)

-- | Read a value of @--hsc2hs@. A value that is not @builtin@ or @system@
-- is the path of an hsc2hs.
parseHsc2hsSource :: String -> Either String Hsc2hsSource
parseHsc2hsSource value =
  case value of
    "builtin" -> Right Hsc2hsBuiltin
    "system" -> Right Hsc2hsSystem
    "" -> Left "expected builtin, system, or the path of an hsc2hs"
    path -> Right (Hsc2hsPath path)

renderHsc2hsSource :: Hsc2hsSource -> String
renderHsc2hsSource source =
  case source of
    Hsc2hsBuiltin -> "builtin"
    Hsc2hsSystem -> "system"
    Hsc2hsPath path -> path

-- | The source that the command line selects. Without @--hsc2hs@, a
-- value of @AIHC_HSC2HS@ is the path of an hsc2hs. Otherwise the source is
-- the hsc2hs of aihc.
hsc2hsSourceWithEnvironment :: Maybe Hsc2hsSource -> IO Hsc2hsSource
hsc2hsSourceWithEnvironment (Just source) = pure source
hsc2hsSourceWithEnvironment Nothing = do
  variable <- lookupEnv hsc2hsVariable
  pure $ case variable of
    Just path | not (null path) -> Hsc2hsPath path
    _ -> Hsc2hsBuiltin

-- | The variable that names an hsc2hs when the command line does not.
hsc2hsVariable :: String
hsc2hsVariable = "AIHC_HSC2HS"

-- | Find the path of hsc2hs. The argument shows a progress message, for
-- example the message of a download. The first call does the work, and
-- each later call gets its result or its error.
type Hsc2hsLocator = (String -> IO ()) -> IO FilePath

-- | A locator for a source. When the second argument is 'True', the
-- locator does not use the network: the hsc2hs of aihc must then be in the
-- cache.
newHsc2hsLocator :: Hsc2hsSource -> Bool -> IO Hsc2hsLocator
newHsc2hsLocator source offline = do
  memo <- newMemo
  pure (\message -> memo () (locate message))
  where
    locate message =
      case source of
        Hsc2hsPath path -> makeAbsolute path
        Hsc2hsSystem -> searchPath
        Hsc2hsBuiltin ->
          case hostNativeTarget of
            Just host | Just digest <- builtinHsc2hsDigest host -> builtin message host digest
            -- aihc has no hsc2hs for this host.
            _ -> searchPath
    searchPath = do
      found <- findExecutable "hsc2hs"
      maybe
        (failWith "The package has a source that needs hsc2hs, which is not on the PATH. Install it, or give its path with --hsc2hs=PATH.")
        pure
        found
    builtin message host digest = do
      cache <- getXdgDirectory XdgCache "aihc"
      let directory = cache </> "tools" </> builtinHsc2hsName host
          executable = directory </> "bin" </> "hsc2hs"
      present <- doesFileExist executable
      if present
        then pure executable
        else case toolArchiveFetch of
          Nothing -> cannotGet "This aihc has no network code, so it cannot download its hsc2hs."
          Just _
            | offline -> cannotGet ("The cache of aihc does not have hsc2hs " <> builtinHsc2hsVersion <> ", and --offline does not let aihc download it.")
          Just download -> do
            message ("Downloading hsc2hs " <> builtinHsc2hsVersion <> " from aihc-bootstrap...")
            download (builtinHsc2hsUrl host) digest directory
            pure executable
    cannotGet reason =
      failWith
        ( "The package has a source that needs hsc2hs, and aihc cannot get its own hsc2hs. "
            <> reason
            <> " To use the hsc2hs on the PATH, give --hsc2hs=system. To use a different hsc2hs, give --hsc2hs=PATH."
        )
    failWith = ioError . userError

-- | The locator of a build that has no @--hsc2hs@ option, such as the
-- build of a Template Haskell splice package: the source that
-- 'hsc2hsSourceWithEnvironment' gives, with the network.
defaultHsc2hsLocator :: IO Hsc2hsLocator
defaultHsc2hsLocator = do
  source <- hsc2hsSourceWithEnvironment Nothing
  newHsc2hsLocator source False

-- | The version of hsc2hs in the release.
builtinHsc2hsVersion :: String
builtinHsc2hsVersion = "0.68.10"

-- | The release of aihc-bootstrap that has the hsc2hs archives.
builtinHsc2hsRelease :: String
builtinHsc2hsRelease = "v1.0.2-bootstrap"

-- | The SHA-256 digest of the hsc2hs archive for a host. The release has an
-- archive only for the hosts that aihc supports.
builtinHsc2hsDigest :: NativeTarget -> Maybe String
builtinHsc2hsDigest host =
  case host of
    AppleArm64 -> Just "8c0c75639ca9eb222538260b78d0d7d88c01525dd2494f6fb2628583fb50de51"
    LinuxAmd64 -> Just "946eb1789440530c9ad48fa58e9fda6f78f19610193f32501c574e8a2132a7c9"
    _ -> Nothing

-- | The name of the hsc2hs archive for a host, without its suffix. It is
-- also the name of the directory in the cache.
builtinHsc2hsName :: NativeTarget -> String
builtinHsc2hsName host = "hsc2hs-" <> builtinHsc2hsVersion <> "-" <> renderNativeTarget host

-- | The URL of the hsc2hs archive for a host.
builtinHsc2hsUrl :: NativeTarget -> String
builtinHsc2hsUrl host =
  "https://github.com/ai-haskell-compiler/aihc-bootstrap/releases/download/"
    <> builtinHsc2hsRelease
    <> "/"
    <> builtinHsc2hsName host
    <> ".tar.gz"
