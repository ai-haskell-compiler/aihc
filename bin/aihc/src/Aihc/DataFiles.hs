-- | The runtime files of the compiler, such as the program of the repl
-- engine and the WIT world of a WebAssembly link.
--
-- The files are under @core-libs/aihc-data@. Thus a release executable
-- carries them with the core-libs sources, and it needs no installed data
-- directory. See 'coreLibsFilePath'.
module Aihc.DataFiles
  ( getDataFileName,
  )
where

import Aihc.PackagePlan (coreLibsFilePath)
import System.FilePath ((</>))

-- | The path of a file or a directory under @core-libs/aihc-data@.
getDataFileName :: FilePath -> IO FilePath
getDataFileName relative = coreLibsFilePath ("aihc-data" </> relative)
