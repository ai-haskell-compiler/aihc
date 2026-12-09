-- |
-- Module      : Aihc.Cli.CacheHttp
-- Description : The HTTP client of the build cache, with the Cabal flag +hackage
--
-- The Cabal flag @hackage@ selects this module or the one under
-- @hackage/disabled@. Both have the same interface.
module Aihc.Cli.CacheHttp
  ( cacheHttpRequest,
  )
where

import Aihc.Http (httpRequest)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS

-- | Make one request: the method, the URL, the headers, and the body. The
-- result is the status and the body of the answer.
cacheHttpRequest :: Maybe (BS.ByteString -> String -> [(String, BS.ByteString)] -> BS.ByteString -> IO (Either String (Int, LBS.ByteString)))
cacheHttpRequest = Just httpRequest
