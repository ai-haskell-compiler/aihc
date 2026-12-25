{-# LANGUAGE TemplateHaskell #-}

module Accessor (accessor) where

import Language.Haskell.TH

-- | Declare a function with the name of the field of a quoted record. The
-- equation also has a parameter with a new name of the same text.
--
-- The package @structs@ makes its field slots in this way.
accessor :: Q [Dec] -> Q [Dec]
accessor quoted = do
  declarations <- quoted
  field <- case declarations of
    [DataD _ _ _ _ [RecC _ [(field, _, _)]] _] -> pure field
    _ -> fail "The quote is not a record with one field."
  parameter <- newName (nameBase field)
  sequence
    [ valD (varP field) (normalB [|"field"|]) [],
      funD (mkName "withField") [clause [varP parameter] (normalB [|($(varE field), $(varE parameter))|]) []]
    ]
