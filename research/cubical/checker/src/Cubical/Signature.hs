-- | The definitions and the data types that the program has.
module Cubical.Signature
  ( Signature (..),
    Entry (..),
    DataInfo (..),
    ConInfo (..),
    ArgInfo (..),
    emptySignature,
    runTimeProgram,
    insertEntry,
    insertData,
    lookupData,
    lookupConstructor,
    constructorIndex,
    argumentTypes,
    argumentBinder,
    boundaryAt,
  )
where

import Cubical.Code (Code, Program (..))
import Cubical.Core
import Data.List (findIndex)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

newtype Signature = Signature {entries :: Map Name Entry}

data Entry
  = -- | The type and the value of a definition, and its code. An erased
    -- definition has no code.
    Definition Term Term (Maybe Code)
  | -- | The type of a partial definition, and its code. Types cannot use its
    -- value. There is no code while the checker reads the definition.
    PartialDefinition Term (Maybe Code)
  | DataType DataInfo
  | -- | A constructor, with the name of its data type.
    ConstructorOf Name

data DataInfo = DataInfo
  { -- | The type of each parameter, as a function of the parameters before it.
    dataParameters :: [(Mode, Hint, Term)],
    dataLevel :: Int,
    -- | Is it possible that the evaluation of a value does not stop?
    dataPartial :: Bool,
    -- | Does the data type have a constructor of paths? Then @hcom@ in the data
    -- type is a value. In other data types, @hcom@ goes into the constructors.
    dataHigher :: Bool,
    dataConstructors :: [ConInfo]
  }

data ConInfo = ConInfo
  { conName :: Name,
    conArguments :: [ArgInfo],
    -- | The interval variables. Only a constructor of paths has them.
    conDims :: [Hint],
    -- | The value on each face. Its free variables have the numbers 0, 1, and so
    -- on: first the parameters, then the arguments, and then the interval variables.
    conBoundary :: System Term
  }

data ArgInfo = ArgInfo
  { argMode :: Mode,
    argHint :: Hint,
    -- | The type, as a function of the parameters and of the arguments before it.
    argType :: Term,
    -- | Does the type use an argument before it?
    argDependent :: Bool,
    -- | Is the argument recursive? Then the type is the data type, or it is a
    -- function type or a path type that ends in the data type.
    argRecursive :: Bool
  }

emptySignature :: Signature
emptySignature = Signature Map.empty

-- | The definitions and the constructors that exist at run time.
runTimeProgram :: Signature -> Program
runTimeProgram signature =
  Program
    { programDefinitions = [(name, code) | (name, entry) <- Map.toList (entries signature), Just code <- [codeOf entry]],
      programConstructors =
        [ (conName constructor, map argMode (conArguments constructor))
        | DataType info <- Map.elems (entries signature),
          constructor <- dataConstructors info,
          null (conDims constructor)
        ]
    }
  where
    codeOf entry =
      case entry of
        Definition _ _ code -> code
        PartialDefinition _ code -> code
        _ -> Nothing

insertEntry :: Name -> Entry -> Signature -> Signature
insertEntry name entry = Signature . Map.insert name entry . entries

-- | Add a data type and its constructors.
insertData :: Name -> DataInfo -> Signature -> Signature
insertData name info signature =
  foldr (\constructor -> insertEntry (conName constructor) (ConstructorOf name)) (insertEntry name (DataType info) signature) (dataConstructors info)

-- | The elaborator puts only declared data types into terms.
lookupData :: Signature -> Name -> DataInfo
lookupData signature name =
  case Map.lookup name (entries signature) of
    Just (DataType info) -> info
    _ -> error ("aihc-cubical: no data type " <> name)

-- | The data type of a constructor, and the information about the constructor.
lookupConstructor :: Signature -> Name -> (Name, ConInfo)
lookupConstructor signature name =
  case Map.lookup name (entries signature) of
    Just (ConstructorOf owner) ->
      let info = lookupData signature owner
       in (owner, dataConstructors info !! constructorIndex info name)
    _ -> error ("aihc-cubical: no constructor " <> name)

constructorIndex :: DataInfo -> Name -> Int
constructorIndex info name =
  case findIndex ((== name) . conName) (dataConstructors info) of
    Just index -> index
    Nothing -> error ("aihc-cubical: no constructor " <> name)

-- | The mode, the name, and the type of an argument.
argumentBinder :: ArgInfo -> (Mode, Hint, Term)
argumentBinder info = (argMode info, argHint info, argType info)

-- | The type of each argument, for the given parameters and arguments.
argumentTypes :: ConInfo -> [Term] -> [Term] -> [Term]
argumentTypes constructor parameters arguments =
  [ instantiate (argType info) (parameters <> take index arguments)
  | (index, info) <- zip [0 ..] (conArguments constructor)
  ]

-- | The boundary of a constructor for the given parameters and arguments.
boundaryAt :: ConInfo -> [Term] -> [Term] -> [Dim] -> System Term
boundaryAt constructor parameters arguments dims =
  [ ([(restrictDim dimValues left, restrictDim dimValues right) | (left, right) <- face], replaceVariables terms dimValues body)
  | (face, body) <- conBoundary constructor
  ]
  where
    terms = Map.fromList (zip [0 ..] (parameters <> arguments))
    dimValues = Map.fromList (zip [length parameters + length arguments ..] dims)
