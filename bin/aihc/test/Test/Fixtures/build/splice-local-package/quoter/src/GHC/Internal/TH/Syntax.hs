-- | A module with the name of a module of @aihc-internal@. The package
-- @ghc-lib-parser@ also has a module with this name. The imports that aihc
-- adds to the splices of the package user must not name this module.
module GHC.Internal.TH.Syntax () where
