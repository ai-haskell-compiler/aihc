-- | Run-time programs. They have no types, no paths, and no proofs. The
-- evaluator below is lazy, and it shows what a compiled program must do.
module Cubical.Code
  ( Program (..),
    Code (..),
    Argument,
    Method (..),
    Result (..),
    pairNode,
    withErased,
    runCode,
  )
where

import Cubical.Core (Mode (..), Name)
import Data.List (find)

data Program = Program
  { -- | The usual definitions that can run.
    programDefinitions :: [(Name, Code)],
    -- | The definitions of univalent code. A usual value never contains a
    -- function of these definitions.
    programUnivalent :: [(Name, Code)],
    -- | The constructors, with the mode of each argument.
    programConstructors :: [(Name, [Mode])]
  }

data Code
  = -- | A variable, as the number of variables between it and this position.
    -- An erased argument is not a variable.
    Local Int
  | -- | A definition.
    Call Name
  | -- | A function, with the mode and the name of its argument.
    Function Mode Name Code
  | Apply Code Argument
  | Make Name [Argument]
  | Fold [Method] Code
  | Both Code Code
  | FirstPart Code
  | SecondPart Code
  | -- | The value for a type. It has no content.
    Token
  | -- | A program never evaluates this code, because its type has no value.
    Unreachable

-- | The name of a pair in a 'Fold'. The library for univalent code uses it.
pairNode :: Name
pairNode = "$pair"

-- | An argument of a function or of a constructor. An erased argument has no code.
type Argument = Maybe Code

-- | The code for one constructor. It is a function of the arguments of the
-- constructor, and then of the results for its recursive arguments.
data Method = Method Name [Result] Code

-- | How to get the result for a recursive argument.
data Result
  = ErasedResult
  | -- | The position of the argument. The argument is a function of arguments
    -- with these modes, and the function gives a value of the data type.
    ResultOf Int [Mode]

-- | Add the erased arguments to code that has only the run-time arguments of the
-- constructors. An erased argument is not a variable, thus the numbers of the
-- variables stay correct.
withErased :: (Name -> [Mode]) -> Code -> Code
withErased modesOf = go
  where
    go code =
      case code of
        Function mode name body -> Function mode name (go body)
        Apply function argument -> Apply (go function) (go <$> argument)
        Make name arguments -> Make name (add (modesOf name) (map (fmap go) arguments))
        Fold methods value -> Fold [Method name results (under (modesOf name) (go body)) | Method name results body <- methods] (go value)
        Both left right -> Both (go left) (go right)
        FirstPart pair -> FirstPart (go pair)
        SecondPart pair -> SecondPart (go pair)
        _ -> code
    add modes arguments =
      case (modes, arguments) of
        (Erased : rest, _) -> Nothing : add rest arguments
        (Run : rest, argument : others) -> argument : add rest others
        _ -> arguments
    under modes body =
      case (modes, body) of
        (Erased : rest, _) -> Function Erased "_" (under rest body)
        (Run : rest, Function mode name inner) -> Function mode name (under rest inner)
        _ -> body

data Value
  = Closure (Maybe Value -> Value)
  | Made Name [Maybe Value]
  | Couple Value Value
  | NoContent

-- | Evaluate code, and show its value.
runCode :: Program -> Code -> String
runCode program = display False . evaluate []
  where
    -- Each definition has one value, thus the program evaluates it one time.
    values = [(name, evaluate [] code) | (name, code) <- programDefinitions program <> programUnivalent program]

    evaluate locals code =
      case code of
        Local index -> locals !! index
        Call name -> maybe (stop ("no code for " <> name)) snd (find ((== name) . fst) values)
        Function mode _ body -> Closure $ \argument ->
          case (mode, argument) of
            (Run, Just value) -> evaluate (value : locals) body
            (Erased, Nothing) -> evaluate locals body
            _ -> stop "the function and its argument have different modes"
        Apply function argument -> apply (evaluate locals function) (evaluate locals <$> argument)
        Make name arguments -> Made name (map (fmap (evaluate locals)) arguments)
        Fold methods value -> fold [(name, results, evaluate locals body) | Method name results body <- methods] (evaluate locals value)
        Both left right -> Couple (evaluate locals left) (evaluate locals right)
        FirstPart pair -> fst (parts (evaluate locals pair))
        SecondPart pair -> snd (parts (evaluate locals pair))
        Token -> NoContent
        Unreachable -> stop "the program evaluates code that it cannot reach"

    fold methods value =
      case value of
        Made name arguments
          | Just (_, results, body) <- find (\(found, _, _) -> found == name) methods ->
              foldl apply body (arguments <> map (resultFor methods arguments) results)
        Couple left right -> fold methods (Made pairNode [Just left, Just right])
        Made name _ -> stop ("there is no method for " <> name)
        _ -> stop "the value to examine has no constructor"
    resultFor methods arguments result =
      case result of
        ErasedResult -> Nothing
        ResultOf index modes -> under modes (fold methods) <$> (arguments !! index)
    under modes change value =
      case modes of
        [] -> change value
        _ : rest -> Closure (under rest change . apply value)

apply :: Value -> Maybe Value -> Value
apply function argument =
  case function of
    Closure body -> body argument
    _ -> stop "the value to apply is not a function"

parts :: Value -> (Value, Value)
parts pair =
  case pair of
    Couple left right -> (left, right)
    _ -> stop "the value has no parts"

-- | The erased program needs a value that it does not have. This is always an
-- error in the rules for run-time code.
stop :: String -> a
stop reason = error ("aihc-cubical: " <> reason)

display :: Bool -> Value -> String
display inside value =
  case value of
    Closure _ -> "<function>"
    Made name [] -> name
    Made name arguments
      | inside -> "(" <> text <> ")"
      | otherwise -> text
      where
        text = unwords (name : map (maybe "_" (display True)) arguments)
    Couple left right -> "(" <> display False left <> ", " <> display False right <> ")"
    NoContent -> "_"
