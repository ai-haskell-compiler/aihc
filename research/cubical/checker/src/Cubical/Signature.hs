-- | The definitions and the data types that the program has.
module Cubical.Signature
  ( Signature (..),
    Entry (..),
    DataInfo (..),
    ConInfo (..),
    ArgInfo (..),
    emptySignature,
    lookupData,
    constructorIndex,
  )
where

import Cubical.Core
import Data.List (findIndex)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

newtype Signature = Signature {entries :: Map Name Entry}

data Entry
  = -- | The type and the value of a definition.
    Definition Term Term
  | DataType DataInfo
  | -- | A constructor, with the name of its data type.
    ConstructorOf Name

data DataInfo = DataInfo
  { -- | The type of each parameter, as a function of the parameters before it.
    dataParameters :: [(Hint, Term)],
    dataLevel :: Int,
    dataConstructors :: [ConInfo]
  }

data ConInfo = ConInfo
  { conName :: Name,
    conArguments :: [ArgInfo]
  }

data ArgInfo = ArgInfo
  { argHint :: Hint,
    -- | The type, as a function of the parameters and of the arguments before it.
    argType :: Term,
    -- | Does the type use an argument before it?
    argDependent :: Bool,
    -- | For a recursive argument, the number of its function arguments.
    argRecursive :: Maybe Int
  }

emptySignature :: Signature
emptySignature = Signature Map.empty

-- | The elaborator puts only declared data types into terms.
lookupData :: Signature -> Name -> DataInfo
lookupData signature name =
  case Map.lookup name (entries signature) of
    Just (DataType info) -> info
    _ -> error ("aihc-cubical: no data type " <> name)

constructorIndex :: DataInfo -> Name -> Int
constructorIndex info name =
  case findIndex ((== name) . conName) (dataConstructors info) of
    Just index -> index
    Nothing -> error ("aihc-cubical: no constructor " <> name)
