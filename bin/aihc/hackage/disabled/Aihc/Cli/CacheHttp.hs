-- |
-- Module      : Aihc.Cli.CacheHttp
-- Description : The HTTP client of the build cache, with the Cabal flag -hackage
--
-- The Cabal flag @hackage@ selects this module or the one under
-- @hackage/enabled@. Both have the same interface. This build has no
-- network code, so the build cache cannot use an HTTP or S3 server.
module Aihc.Cli.CacheHttp
  ( cacheHttpRequest,
  )
where

import Aihc.Cli.SecondTry (RequestFailure)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS

-- | No HTTP client.
cacheHttpRequest :: Maybe (IO (BS.ByteString -> String -> [(String, BS.ByteString)] -> BS.ByteString -> IO (Either RequestFailure (Int, LBS.ByteString))))
cacheHttpRequest = Nothing
