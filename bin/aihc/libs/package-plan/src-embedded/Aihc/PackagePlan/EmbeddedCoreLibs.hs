{-# LANGUAGE TemplateHaskell #-}

-- |
-- Module      : Aihc.PackagePlan.EmbeddedCoreLibs
-- Description : The core-libs sources in the executable
--
-- A release build puts the files under @core-libs@ into the executable, so
-- that the compiler needs no checkout and no download to find its core
-- libraries. The @embed-core-libs@ flag selects this module.
--
-- In the repository, @libs/package-plan/core-libs@ is a symbolic link to
-- the @core-libs@ directory. The source archive of the package has the files
-- of that directory at the same path. The path is not @core-libs@ in the
-- package root, because a development build looks for that name in the
-- current directory and in each parent directory.
--
-- 'embedDir' gives the files in the order of their paths. It does not
-- include a file or a directory with a name that starts with a dot.
--
-- A second build in the same build root finds a changed file, but it does
-- not find a new file. Thus, a release must use an empty build root, as
-- @scripts/self-compile-stage.sh@ does.
module Aihc.PackagePlan.EmbeddedCoreLibs
  ( embeddedCoreLibs,
  )
where

import Data.ByteString (ByteString)
import Data.FileEmbed (embedDir, makeRelativeToProject)

-- | Each file under @core-libs@, with its path relative to that directory.
embeddedCoreLibs :: Maybe [(FilePath, ByteString)]
embeddedCoreLibs = Just $(makeRelativeToProject "libs/package-plan/core-libs" >>= embedDir)
