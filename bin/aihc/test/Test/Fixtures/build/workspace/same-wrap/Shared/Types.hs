{-# LANGUAGE PackageImports #-}

-- | A module with the name of a module of its dependency @same-a@, as
-- @Prelude.Compat@ of @base-compat-batteries@ has the name of a module of
-- @base-compat@.
module Shared.Types (module Base) where

import "same-a" Shared.Types as Base
