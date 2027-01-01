-- | The program text as a tree, before name resolution and type checks.
module Cubical.Surface
  ( Position (..),
    Declaration (..),
    Binder (..),
    Constructor (..),
    Totality (..),
    Form (..),
    Branch (..),
    Expr (..),
    Shape (..),
    Equation,
  )
where

import Cubical.Core (Mode, Name)

data Position = Position {positionLine :: !Int, positionColumn :: !Int}

data Declaration
  = Define Position Totality Form Name [Binder] Expr Expr
  | Declare Position Totality Name [Binder] Int [Constructor]
  | Evaluate Position Expr
  | Execute Position Expr

-- | A partial definition can use its own name. The evaluation of a value of a
-- partial data type possibly does not stop.
data Totality = Total | Partial
  deriving (Eq)

-- | How can a definition run? Only a univalent definition can use @Glue@ when it
-- runs, and an erased definition cannot run.
data Form = Usual | Univalent | NotRun
  deriving (Eq)

-- | One name and its type.
data Binder = Binder Mode Name Expr

-- | A constructor and its arguments. A constructor of paths also has interval
-- variables, and a boundary: its value on each face.
data Constructor = Constructor Position Name [Binder] [Name] [([Equation], Expr)]

-- | A constructor, its names, and the result for it.
data Branch = Branch Position Name [Name] Expr

data Expr = Expr {exprPosition :: Position, exprShape :: Shape}

-- | An equation of two interval expressions.
type Equation = (Expr, Expr)

data Shape
  = Variable Name
  | Endpoint Bool
  | UniverseAt Int
  | Function Mode Name Expr Expr
  | Lambda Name Expr
  | Apply Expr Expr
  | Product Name Expr Expr
  | Tuple Expr Expr
  | FirstOf Expr
  | SecondOf Expr
  | -- | The type line, and the two ends.
    PathOver Name Expr Expr Expr
  | -- | A path in one type. The type comes from the left end.
    Equal Expr Expr
  | Reflexivity
  | Annotated Expr Expr
  | -- | The value, the motive, and the branches.
    Eliminate Expr (Maybe (Name, Expr)) [Branch]
  | Coercion Expr Expr Name Expr Expr
  | Composition Expr Expr Expr [([Equation], Name, Expr)] Expr
  | GlueType Expr [([Equation], Expr, Expr)]
  | GlueValue Expr [([Equation], Expr)]
  | UnglueValue Expr
