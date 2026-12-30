-- | The core terms, and the operations on their variables.
--
-- A bound variable is an index, and a free variable is a number. Terms and
-- interval expressions share the binders, thus they share the indices. A term
-- that an operation gets never has an index without its binder.
module Cubical.Core
  ( Name,
    Mode (..),
    Hint (..),
    Dim (..),
    Face,
    System,
    Scope (..),
    Cover (..),
    Term (..),
    openTerm,
    openDim,
    closeTerm,
    closeDim,
    bindTerm,
    bindDim,
    instantiate,
    apply,
    constantScope,
    arrow,
    Restriction,
    restrictDim,
    restrictTerm,
    restrictScope,
    restrictCover,
    restrictSystem,
    replaceDim,
    replaceVariables,
    solveFace,
    activeBranch,
    liveBranches,
    faceMentions,
    mentionsNames,
    mentionsEliminator,
    mentionsTerm,
  )
where

import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)

type Name = String

-- | The name of a binder, for messages only. All hints are equal, thus the
-- derived equality of terms does not look at the names of binders.
newtype Hint = Hint Name

instance Eq Hint where
  _ == _ = True

-- | Does an argument exist when the program runs? Evaluation does not use the
-- mode. Only the rules for run-time code use it.
data Mode = Run | Erased
  deriving (Eq)

-- | An expression of the interval. There are no connections and no reversal.
data Dim = Zero | One | DimBound !Int | DimFree !Int
  deriving (Eq)

-- | A conjunction of equations. The empty face is always true.
type Face = [(Dim, Dim)]

-- | Partial data: each branch exists only on its face.
type System a = [(Face, a)]

-- | A term below one binder, for a term or for an interval expression.
newtype Scope = Scope Term
  deriving (Eq)

-- | One branch of a @Glue@ type: a type, and its equivalence with the base.
data Cover = Cover {coverType :: Term, coverEquiv :: Term}
  deriving (Eq)

data Term
  = Bound !Int
  | Free !Int
  | Global Name
  | Universe !Int
  | Pi Mode Hint Term Scope
  | Lam Mode Hint Scope
  | App Mode Term Term
  | Sigma Hint Term Scope
  | Pair Term Term
  | First Term
  | Second Term
  | -- | The type line, and the two ends.
    Path Hint Scope Term Term
  | PathLam Hint Scope
  | -- | The two ends of the path come first. Thus an unknown path at 0 or 1
    -- has a value.
    PathApp Term Term Term Dim
  | -- | A data type and its parameters.
    Data Name [Term]
  | -- | A constructor, the parameters of its type, its arguments, and its
    -- interval arguments. With interval arguments, it is a path or a square.
    Con Name [Term] [Term] [Dim]
  | -- | The data type, its parameters, the motive, one method for each
    -- constructor, and the value to examine.
    Elim Name [Term] Term [Term] Term
  | Coe Dim Dim Hint Scope Term
  | HCom Dim Dim Term (System Scope) Term
  | Glue Term (System Cover)
  | GlueTerm (System (Cover, Term)) Term
  | Unglue (System Cover) Term
  deriving (Eq)

-- | Change each variable of a term. The functions get the number of binders
-- around the variable.
mapVariables :: (Int -> Term -> Term) -> (Int -> Dim -> Dim) -> Int -> Term -> Term
mapVariables onTerm onDim = go
  where
    go depth term =
      case term of
        Bound _ -> onTerm depth term
        Free _ -> onTerm depth term
        Global _ -> term
        Universe _ -> term
        Pi mode hint domain codomain -> Pi mode hint (go depth domain) (below depth codomain)
        Lam mode hint body -> Lam mode hint (below depth body)
        App mode function argument -> App mode (go depth function) (go depth argument)
        Sigma hint left right -> Sigma hint (go depth left) (below depth right)
        Pair left right -> Pair (go depth left) (go depth right)
        First pair -> First (go depth pair)
        Second pair -> Second (go depth pair)
        Path hint line left right -> Path hint (below depth line) (go depth left) (go depth right)
        PathLam hint body -> PathLam hint (below depth body)
        PathApp left right path dim -> PathApp (go depth left) (go depth right) (go depth path) (onDim depth dim)
        Data name parameters -> Data name (map (go depth) parameters)
        Con name parameters arguments dims ->
          Con name (map (go depth) parameters) (map (go depth) arguments) (map (onDim depth) dims)
        Elim name parameters motive methods value ->
          Elim name (map (go depth) parameters) (go depth motive) (map (go depth) methods) (go depth value)
        Coe from to hint line value -> Coe (onDim depth from) (onDim depth to) hint (below depth line) (go depth value)
        HCom from to ty tubes value ->
          HCom (onDim depth from) (onDim depth to) (go depth ty) (system below depth tubes) (go depth value)
        Glue base covers -> Glue (go depth base) (system cover depth covers)
        GlueTerm parts base -> GlueTerm (system part depth parts) (go depth base)
        Unglue covers value -> Unglue (system cover depth covers) (go depth value)
    below depth (Scope body) = Scope (go (depth + 1) body)
    cover depth (Cover ty equiv) = Cover (go depth ty) (go depth equiv)
    part depth (piece, value) = (cover depth piece, go depth value)
    system :: (Int -> a -> a) -> Int -> System a -> System a
    system change depth branches =
      [([(onDim depth left, onDim depth right) | (left, right) <- face], change depth body) | (face, body) <- branches]

-- | Replace the variable of the binder with a term.
openTerm :: Term -> Scope -> Term
openTerm value (Scope body) = mapVariables onTerm (const id) 0 body
  where
    onTerm depth term
      | term == Bound depth = value
      | otherwise = term

-- | Replace the variable of the binder with an interval expression.
openDim :: Dim -> Scope -> Term
openDim value (Scope body) = mapVariables (const id) onDim 0 body
  where
    onDim depth dim
      | dim == DimBound depth = value
      | otherwise = dim

-- | Make a binder for a free term variable.
closeTerm :: Int -> Term -> Scope
closeTerm variable = Scope . mapVariables onTerm (const id) 0
  where
    onTerm depth term
      | term == Free variable = Bound depth
      | otherwise = term

-- | Make a binder for a free interval variable.
closeDim :: Int -> Term -> Scope
closeDim variable = Scope . mapVariables (const id) onDim 0
  where
    onDim depth dim
      | dim == DimFree variable = DimBound depth
      | otherwise = dim

-- | Make a scope with a new term variable. The first argument is a number that
-- is larger than each free variable. The function gets the next such number.
bindTerm :: Int -> (Int -> Term -> Term) -> Scope
bindTerm next body = closeTerm next (body (next + 1) (Free next))

-- | Make a scope with a new interval variable, as 'bindTerm' does.
bindDim :: Int -> (Int -> Dim -> Term) -> Scope
bindDim next body = closeDim next (body (next + 1) (DimFree next))

-- | Apply a chain of lambda terms to the arguments.
instantiate :: Term -> [Term] -> Term
instantiate = foldl (apply Run)

-- | Apply a function, and do the step immediately if it is a lambda term.
apply :: Mode -> Term -> Term -> Term
apply mode function argument =
  case function of
    Lam _ _ body -> openTerm argument body
    _ -> App mode function argument

-- | A scope that does not use its variable.
constantScope :: Term -> Scope
constantScope = Scope

arrow :: Term -> Term -> Term
arrow domain codomain = Pi Run (Hint "_") domain (constantScope codomain)

-- | The values of interval variables on a face.
type Restriction = Map Int Dim

restrictDim :: Restriction -> Dim -> Dim
restrictDim values dim =
  case dim of
    DimFree variable -> Map.findWithDefault dim variable values
    _ -> dim

restrictTerm :: Restriction -> Term -> Term
restrictTerm values
  | Map.null values = id
  | otherwise = mapVariables (const id) (const (restrictDim values)) 0

restrictScope :: Restriction -> Scope -> Scope
restrictScope values (Scope body) = Scope (restrictTerm values body)

restrictCover :: Restriction -> Cover -> Cover
restrictCover values (Cover ty equiv) = Cover (restrictTerm values ty) (restrictTerm values equiv)

restrictSystem :: (Restriction -> a -> a) -> Restriction -> System a -> System a
restrictSystem change values branches =
  [([(restrictDim values left, restrictDim values right) | (left, right) <- face], change values body) | (face, body) <- branches]

-- | Replace one free interval variable.
replaceDim :: Int -> Dim -> Restriction
replaceDim = Map.singleton

-- | Replace free variables with terms and with interval expressions. The
-- function does not examine the new terms again.
replaceVariables :: Map Int Term -> Restriction -> Term -> Term
replaceVariables terms dims = mapVariables onTerm (const (restrictDim dims)) 0
  where
    onTerm _ term =
      case term of
        Free variable -> Map.findWithDefault term variable terms
        _ -> term

-- | The most general values that make the face true. A face that is never true
-- gives no result. Thus a face in the context is a replacement of variables.
solveFace :: Face -> Maybe Restriction
solveFace = go Map.empty
  where
    go values [] = Just values
    go values ((left, right) : rest) =
      case (restrictDim values left, restrictDim values right) of
        (one, other) | one == other -> go values rest
        (DimFree one, DimFree other) -> go (add (max one other) (DimFree (min one other)) values) rest
        (DimFree variable, dim) -> go (add variable dim values) rest
        (dim, DimFree variable) -> go (add variable dim values) rest
        _ -> Nothing
    add variable dim values = Map.insert variable dim (Map.map (restrictDim (Map.singleton variable dim)) values)

-- | The first branch with a face that is true.
activeBranch :: System a -> Maybe a
activeBranch = fmap snd . find (all (uncurry (==)) . fst)

-- | Remove the branches with a face that is never true.
liveBranches :: System a -> System a
liveBranches = filter (isJust . solveFace . fst)

faceMentions :: Int -> Face -> Bool
faceMentions variable = any (\(left, right) -> left == DimFree variable || right == DimFree variable)

-- | Does the term contain one of these data types or constructors?
mentionsNames :: [Name] -> Term -> Bool
mentionsNames names = anySubterm mentions
  where
    mentions term =
      case term of
        Data name _ -> name `elem` names
        Con name _ _ _ -> name `elem` names
        Elim name _ _ _ _ -> name `elem` names
        _ -> False

-- | Does the term contain the eliminator of the data type?
mentionsEliminator :: Name -> Term -> Bool
mentionsEliminator name = anySubterm mentions
  where
    mentions term =
      case term of
        Elim other _ _ _ _ -> other == name
        _ -> False

-- | Does the term contain one of the free variables?
mentionsTerm :: [Int] -> Term -> Bool
mentionsTerm variables = anySubterm mentions
  where
    mentions term =
      case term of
        Free variable -> variable `elem` variables
        _ -> False

anySubterm :: (Term -> Bool) -> Term -> Bool
anySubterm found = go
  where
    go term = found term || any go (children term)
    children term =
      case term of
        Bound _ -> []
        Free _ -> []
        Global _ -> []
        Universe _ -> []
        Pi _ _ domain codomain -> [domain, body codomain]
        Lam _ _ scope -> [body scope]
        App _ function argument -> [function, argument]
        Sigma _ left right -> [left, body right]
        Pair left right -> [left, right]
        First pair -> [pair]
        Second pair -> [pair]
        Path _ line left right -> [body line, left, right]
        PathLam _ scope -> [body scope]
        PathApp left right path _ -> [left, right, path]
        Data _ parameters -> parameters
        Con _ parameters arguments _ -> parameters <> arguments
        Elim _ parameters motive methods value -> parameters <> [motive] <> methods <> [value]
        Coe _ _ _ line value -> [body line, value]
        HCom _ _ ty tubes value -> [ty, value] <> map (body . snd) tubes
        Glue base covers -> base : concatMap (cover . snd) covers
        GlueTerm parts base -> base : concatMap (\(_, (piece, value)) -> value : cover piece) parts
        Unglue covers value -> value : concatMap (cover . snd) covers
    body (Scope term) = term
    cover (Cover ty equiv) = [ty, equiv]
