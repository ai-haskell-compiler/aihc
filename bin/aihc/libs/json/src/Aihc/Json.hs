{-# LANGUAGE OverloadedStrings #-}

-- | A small and strict JSON library.
--
-- * "Aihc.Json.Value" has the value type.
-- * "Aihc.Json.Parse" has the strict parser.
-- * "Aihc.Json.Encode" has the encoders.
-- * "Aihc.Json.Decode" has the decoders. Import it qualified.
-- * "Aihc.Yaml" reads the YAML subset of the test fixtures.
module Aihc.Json
  ( module Aihc.Json.Value,
    module Aihc.Json.Parse,
    module Aihc.Json.Encode,
  )
where

import Aihc.Json.Encode
import Aihc.Json.Parse
import Aihc.Json.Value
