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
-- search path. The variable @AIHC_HSC2HS@ names an hsc2hs, and it applies
-- with each value of the option.
module Aihc.Cli.BuiltinTool
  ( Hsc2hsSource (..),
    parseHsc2hsSource,
    renderHsc2hsSource,
    builtinHsc2hs,
    builtinHsc2hsVersion,
    builtinHsc2hsUrl,
  )
where

import Aihc.Cli.Hackage (toolArchiveFetch)
import Aihc.Native (NativeTarget (..), hostNativeTarget, renderNativeTarget)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (displayException, try)
import System.Directory (XdgDirectory (XdgCache), doesFileExist, getXdgDirectory)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)

-- | Where hsc2hs comes from.
data Hsc2hsSource
  = -- | The release of aihc-bootstrap, downloaded when a package needs it.
    Hsc2hsBuiltin
  | -- | The hsc2hs on the search path.
    Hsc2hsSystem
  deriving (Eq, Show)

parseHsc2hsSource :: String -> Either String Hsc2hsSource
parseHsc2hsSource value =
  case value of
    "builtin" -> Right Hsc2hsBuiltin
    "system" -> Right Hsc2hsSystem
    _ -> Left ("unknown hsc2hs source " <> show value <> ", expected builtin or system")

renderHsc2hsSource :: Hsc2hsSource -> String
renderHsc2hsSource source =
  case source of
    Hsc2hsBuiltin -> "builtin"
    Hsc2hsSystem -> "system"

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

-- | The path of the hsc2hs of aihc. If the cache does not have it, the
-- function downloads it, unless the first argument is 'True'. The second
-- argument shows a progress message.
--
-- The result is 'Nothing' when aihc has no hsc2hs for this host. Then the
-- caller uses the hsc2hs on the search path. The result is a 'Left' when
-- the download is not possible or fails.
--
-- One process tries the download one time. Each later call gets the
-- result of the first call, also when the first call failed.
builtinHsc2hs :: Bool -> (String -> IO ()) -> IO (Maybe (Either String FilePath))
builtinHsc2hs offline message =
  case hostNativeTarget of
    Nothing -> pure Nothing
    Just host
      | Just digest <- builtinHsc2hsDigest host -> Just <$> modifyMVar builtinHsc2hsResult (fetch host digest)
      | otherwise -> pure Nothing
  where
    fetch _ _ (Just known) = pure (Just known, known)
    fetch host digest _ = do
      cache <- getXdgDirectory XdgCache "aihc"
      let directory = cache </> "tools" </> builtinHsc2hsName host
          executable = directory </> "bin" </> "hsc2hs"
      present <- doesFileExist executable
      result <-
        if present
          then pure (Right executable)
          else case toolArchiveFetch of
            Nothing -> pure (Left "This aihc has no network code, so it cannot download its hsc2hs.")
            Just _
              | offline -> pure (Left ("The cache of aihc does not have hsc2hs " <> builtinHsc2hsVersion <> ", and --offline does not let aihc download it."))
            Just download -> do
              message ("Downloading hsc2hs " <> builtinHsc2hsVersion <> " from aihc-bootstrap...")
              outcome <- try (download (builtinHsc2hsUrl host) digest directory)
              pure $ case outcome of
                Left err -> Left (displayException (err :: IOError))
                Right () -> Right executable
      pure (Just result, result)

-- | The result of the first call of 'builtinHsc2hs' in this process. One
-- lock covers the download, so that the workers of a build that need
-- hsc2hs at the same time download it one time.
builtinHsc2hsResult :: MVar (Maybe (Either String FilePath))
builtinHsc2hsResult = unsafePerformIO (newMVar Nothing)
{-# NOINLINE builtinHsc2hsResult #-}
