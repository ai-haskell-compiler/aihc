-- | Run-time code in which a value can depend on interval variables.
--
-- An interval variable has a number. The stage is a number that is larger than
-- each interval variable that the code can see, and each function gets the
-- stage as its first argument. Thus the code can always make a new variable.
--
-- The library function @$replace@ replaces an interval variable in a value. It
-- cannot look into a function of "Cubical.Code", thus a function is a node with
-- two operations:
--
-- * the call of the function
-- * the same function, but with a replacement in each value that it captures.
--
-- This module makes the second operation. For this purpose, each function
-- becomes a definition, and its free variables become parameters.
module Cubical.Open
  ( Open (..),
    closedDefinition,
    usualDefinition,
    directDefinition,
  )
where

import Control.Monad.Trans.State.Strict (State, modify', runState, state)
import Cubical.Code
import Cubical.Core (Mode (..), Name)
import Data.Foldable (foldlM)
import Data.List (elemIndex)
import Data.Set (Set)
import Data.Set qualified as Set

data Open
  = Var Name
  | -- | The value of a closed definition.
    Known Name
  | -- | The number of the stage, and an expression at a different stage.
    Stage
  | AtStage Open Open
  | -- | The call of a definition that gets the stage, and then the arguments.
    Direct Name [Open]
  | -- | The call of an operation in a node. It also gets the stage first.
    Enter Open [Open]
  | -- | An operation of a node.
    Operation [Name] Open
  | -- | A function, a path, or a line of types. The argument is a term, or it is
    -- an interval expression.
    Lambda Name Open
  | At Open Open
  | -- | A constructor and its run-time arguments. A pair has the name @$pair@.
    Node Name [Open]
  | -- | The alternatives have only the constructors that are possible.
    Match Open [(Name, [Name], Open)]
  | Let Name Open Open
  | -- | A recursive function, its argument, its body, and the first argument. In
    -- the body, 'Direct' calls the function.
    Repeat Name Name Open Open
  | -- | Partial data: a value for each face. In a value, the variables have the
    -- replacements of the face.
    System [([(Open, Open)], Open)]
  | -- | A function of usual code, and its call. The body starts at stage 0.
    UsualFunction Mode Name Open
  | UsualCall Open (Maybe Open)
  | Impossible

-- | The definitions that the translation adds, and their number.
type Make = State (Int, [(Name, Code)])

-- | The definitions for a closed value. The first one has the given name.
closedDefinition :: Name -> Open -> [(Name, Code)]
closedDefinition name = collect name . AtStage (Node "$zero" [])

-- | The definitions for a value of usual code.
usualDefinition :: Name -> Open -> [(Name, Code)]
usualDefinition name open =
  case open of
    UsualFunction {} -> collect name open
    _ -> closedDefinition name open

-- | The definitions for a function that 'Direct' calls.
directDefinition :: Name -> [Name] -> Open -> [(Name, Code)]
directDefinition name parameters = collect name . Operation parameters

collect :: Name -> Open -> [(Name, Code)]
collect name open = (name, code) : added
  where
    (code, (_, added)) = runState (translate name [] open) (1, [])

-- | Add a definition. Its name comes from the name of its owner.
define :: Name -> (Name -> Make Code) -> Make Name
define owner make = do
  number <- state (\(number, added) -> (number, (number + 1, added)))
  let name = owner <> "$" <> show number
  code <- make name
  modify' (fmap ((name, code) :))
  pure name

-- | The code of an expression. The names are those of the variables, and the
-- nearest one is first.
translate :: Name -> [Name] -> Open -> Make Code
translate owner = go
  where
    go names open =
      case open of
        Var name -> pure (local names name)
        Known name -> pure (Call name)
        Stage -> pure (local names stage)
        AtStage number body -> bind names stage number body
        Let name value body -> bind names name value body
        Direct name arguments -> applyTo names (Call name) (Stage : arguments)
        Enter operation arguments -> do
          operation' <- go names operation
          applyTo names operation' (Stage : arguments)
        Operation parameters body -> function (stage : parameters) <$> go (reverse (stage : parameters) <> names) body
        Lambda name body -> do
          let captured = Set.toList (Set.delete name (freeVariables body))
              again own = foldl (\made variable -> UsualCall made (Just (changed variable))) (Known own) captured
              changed variable = Direct "$replace" [Var "number", Var "dim", Var variable]
          own <- define owner $ \own ->
            function captured <$> go (reverse captured) (Node "$function" [Operation [name] body, Operation ["number", "dim"] (again own)])
          applyTo names (Call own) (map Var captured)
        At value argument -> go names (Match value [("$function", ["call", "again"], Enter (Var "call") [argument])])
        Node "$pair" [left, right] -> Both <$> go names left <*> go names right
        Node name arguments -> Make name . map Just <$> traverse (go names) arguments
        Match value alternatives -> Fold <$> traverse (alternative names) alternatives <*> go names value
        Repeat name argument body value -> do
          let captured = Set.toList (Set.delete argument (freeVariables body))
          own <- define owner $ \own ->
            function (stage : captured <> [argument])
              <$> go (reverse (stage : captured <> [argument])) (redirect name own (map Var captured) body)
          go names (Direct own (map Var captured <> [value]))
        System branches -> foldr (branch names) (go names (Node "$none" [])) branches
        UsualFunction Run name body -> Function Run name <$> go (name : names) (AtStage (Node "$zero" []) body)
        UsualFunction Erased name body -> Function Erased name <$> go names (AtStage (Node "$zero" []) body)
        UsualCall value argument -> Apply <$> go names value <*> traverse (go names) argument
        Impossible -> pure Unreachable
    bind names name value body = do
      body' <- go (name : names) body
      Apply (Function Run name body') . Just <$> go names value
    applyTo names = foldlM (\code argument -> Apply code . Just <$> go names argument)
    alternative names (name, fields, body) = Method name [] . function fields <$> go (reverse fields <> names) body
    -- The body of a branch is a function of its free variables. Thus the face
    -- can replace interval variables in the values of these variables.
    branch names (face, body) rest = do
      let captured = Set.toList (freeVariables body)
      own <- define owner $ \_ -> function (stage : captured) <$> go (reverse (stage : captured)) body
      let equations = foldr (\(left, right) more -> Node "$equal" [left, right, more]) (Node "$always" []) face
          onFace = Operation ["face"] (Direct own [Direct "$replaceAll" [Var "face", Var variable] | variable <- captured])
      rest' <- rest
      code <- applyTo names (Call "$extend") [Stage, equations, onFace]
      pure (Apply code (Just rest'))

function :: [Name] -> Code -> Code
function names body = foldr (Function Run) body names

stage :: Name
stage = "stage"

local :: [Name] -> Name -> Code
local names name =
  case elemIndex name names of
    Just index -> Local index
    Nothing -> error ("aihc-cubical: no variable " <> name)

-- | The free variables, without the stage.
freeVariables :: Open -> Set Name
freeVariables open =
  case open of
    Var name -> Set.singleton name
    Known _ -> Set.empty
    Stage -> Set.empty
    AtStage number body -> freeVariables number <> freeVariables body
    Direct _ arguments -> foldMap freeVariables arguments
    Enter operation arguments -> foldMap freeVariables (operation : arguments)
    Operation parameters body -> without parameters body
    Lambda name body -> without [name] body
    At value argument -> freeVariables value <> freeVariables argument
    Node _ arguments -> foldMap freeVariables arguments
    Match value alternatives -> freeVariables value <> foldMap (\(_, fields, body) -> without fields body) alternatives
    Let name value body -> freeVariables value <> without [name] body
    Repeat _ argument body value -> freeVariables value <> without [argument] body
    System branches -> foldMap (\(face, body) -> foldMap (\(left, right) -> freeVariables left <> freeVariables right) face <> freeVariables body) branches
    UsualFunction _ name body -> without [name] body
    UsualCall value argument -> freeVariables value <> foldMap freeVariables argument
    Impossible -> Set.empty
  where
    without names body = foldr Set.delete (freeVariables body) names

-- | Replace the calls of a recursive function with calls of its definition.
redirect :: Name -> Name -> [Open] -> Open -> Open
redirect name own captured = go
  where
    go open =
      case open of
        Direct found arguments
          | found == name -> Direct own (captured <> map go arguments)
          | otherwise -> Direct found (map go arguments)
        AtStage number body -> AtStage (go number) (go body)
        Enter operation arguments -> Enter (go operation) (map go arguments)
        Operation parameters body -> Operation parameters (go body)
        Lambda variable body -> Lambda variable (go body)
        At value argument -> At (go value) (go argument)
        Node node arguments -> Node node (map go arguments)
        Match value alternatives -> Match (go value) [(node, fields, go body) | (node, fields, body) <- alternatives]
        Let variable value body -> Let variable (go value) (go body)
        -- In the body of an inner function with the same name, the name is that
        -- of the inner function.
        Repeat inner argument body value -> Repeat inner argument (if inner == name then body else go body) (go value)
        System branches -> System [([(go left, go right) | (left, right) <- face], go body) | (face, body) <- branches]
        UsualFunction mode variable body -> UsualFunction mode variable (go body)
        UsualCall value argument -> UsualCall (go value) (go <$> argument)
        _ -> open
