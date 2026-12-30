-- | The text of a core term. The result uses the syntax of the surface language
-- where that is possible.
module Cubical.Pretty
  ( prettyTerm,
    prettyFace,
  )
where

import Cubical.Core
import Data.List (intercalate)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | The strength of the position, from the weakest to the strongest.
data Precedence = Open | ProductSide | EqualSide | Head | Atom
  deriving (Eq, Ord)

-- | Print a term. The map has the names of the free variables, and the number
-- is larger than each free variable.
prettyTerm :: Map Int Name -> Int -> Term -> String
prettyTerm = pretty Open

pretty :: Precedence -> Map Int Name -> Int -> Term -> String
pretty precedence names next term =
  case term of
    Bound index -> "?" <> show index
    Free variable -> variableName variable
    Global name -> name
    Universe level -> "U " <> show level
    Pi Run hint domain codomain
      | unused codomain -> wrap Open (go ProductSide domain <> " -> " <> below hint codomain)
      | otherwise -> wrap Open (binder "" hint domain <> " -> " <> below hint codomain)
    Pi Erased hint domain codomain -> wrap Open (binder "erased " hint domain <> " -> " <> below hint codomain)
    Sigma hint left right
      | unused right -> wrap Open (go EqualSide left <> " * " <> below hint right)
      | otherwise -> wrap Open (binder "" hint left <> " * " <> below hint right)
    Lam _ hint body -> wrap Open ("\\" <> fresh hint <> ". " <> below hint body)
    PathLam hint body -> wrap Open ("\\" <> fresh hint <> ". " <> belowDim hint body)
    App _ function argument -> wrap Head (go Head function <> " " <> go Atom argument)
    PathApp _ _ path dim -> wrap Head (go Head path <> " " <> prettyDim names dim)
    Pair left right -> "(" <> go Open left <> ", " <> go Open right <> ")"
    First pair -> go Atom pair <> ".1"
    Second pair -> go Atom pair <> ".2"
    Path hint line left right
      | openDim Zero line == openDim (DimFree next) line -> wrap EqualSide (go Head left <> " = " <> go Head right)
      | otherwise -> wrap Head (unwords ["Path", lineText hint line, go Atom left, go Atom right])
    Data name parameters -> applied name parameters
    Con name _ arguments dims
      | null dims -> applied name arguments
      | otherwise -> wrap Head (unwords (name : map (go Atom) arguments <> map (prettyDim names) dims))
    Elim _ _ motive methods value ->
      wrap Head ("elim " <> go Atom value <> " return " <> go Atom motive <> " {" <> intercalate "; " (map (go Open) methods) <> "}")
    Coe from to hint line value ->
      wrap Head (unwords ["coe", prettyDim names from, prettyDim names to, lineText hint line, go Atom value])
    HCom from to ty tubes value ->
      wrap Head (unwords ["hcom", prettyDim names from, prettyDim names to, go Atom ty, system tube tubes, go Atom value])
    Glue base covers -> wrap Head (unwords ["Glue", go Atom base, system cover covers])
    GlueTerm parts base -> wrap Head (unwords ["glue", go Atom base, system (\face (_, value) -> face <> ". " <> go Open value) parts])
    Unglue _ value -> wrap Head ("unglue " <> go Atom value)
  where
    go inner = pretty inner names next
    wrap own text = if precedence > own then "(" <> text <> ")" else text
    variableName variable = Map.findWithDefault ("?" <> show variable) variable names
    applied name [] = name
    applied name arguments = wrap Head (unwords (name : map (go Atom) arguments))
    binder mark hint ty = "(" <> mark <> fresh hint <> " : " <> go Open ty <> ")"
    lineText hint line = "(" <> fresh hint <> ". " <> belowDim hint line <> ")"
    system body branches = "[" <> intercalate "; " [body (prettyFace names face) content | (face, content) <- branches] <> "]"
    tube face body = face <> " " <> fresh (Hint "i") <> ". " <> belowDim (Hint "i") body
    cover face (Cover ty equiv) = face <> ". " <> go Open ty <> ", " <> go Open equiv
    unused body = not (mentionsTerm [next] (openTerm (Free next) body))
    below hint body = pretty Open (Map.insert next (fresh hint) names) (next + 1) (openTerm (Free next) body)
    belowDim hint body = pretty Open (Map.insert next (fresh hint) names) (next + 1) (openDim (DimFree next) body)
    -- The name of a binder, with a mark for each other use of the name.
    fresh (Hint "_") = "_"
    fresh (Hint name)
      | name `elem` Map.elems names = fresh (Hint (name <> "'"))
      | otherwise = name

prettyDim :: Map Int Name -> Dim -> String
prettyDim names dim =
  case dim of
    Zero -> "0"
    One -> "1"
    DimBound index -> "?" <> show index
    DimFree variable -> Map.findWithDefault ("?" <> show variable) variable names

prettyFace :: Map Int Name -> Face -> String
prettyFace names face =
  intercalate "," [prettyDim names left <> "=" <> prettyDim names right | (left, right) <- face]
