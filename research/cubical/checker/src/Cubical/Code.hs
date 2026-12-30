-- | Run-time programs. They have no types, no paths, and no proofs. The
-- evaluator below is lazy, and it shows what a compiled program must do.
module Cubical.Code
  ( Code (..),
    Method (..),
    Result (..),
    runCode,
  )
where

import Cubical.Core (Name)
import Data.List (find)

data Code
  = -- | A variable, as the number of functions between it and its own function.
    Local Int
  | -- | A definition.
    Call Name
  | Function Code
  | Apply Code Code
  | Make Name [Code]
  | Fold [Method] Code
  | Both Code Code
  | FirstPart Code
  | SecondPart Code
  | -- | The value for an erased term, and for a type. It has no content.
    Token
  | -- | A program never evaluates this code, because its type has no value.
    Unreachable

-- | The code for one constructor. It is a function of the arguments of the
-- constructor, and then of the results for its recursive arguments.
data Method = Method Name [Result] Code

-- | How to get the result for a recursive argument.
data Result
  = ErasedResult
  | -- | The position of the argument. The argument is a function with this
    -- number of arguments, and the function gives a value of the data type.
    ResultOf Int Int

data Value
  = Closure (Value -> Value)
  | Made Name [Value]
  | Couple Value Value
  | NoContent

-- | Evaluate a program, and show its value. The first argument gives the code
-- of a definition.
runCode :: [(Name, Code)] -> Code -> String
runCode definitions = display False . evaluate []
  where
    -- Each definition has one value, thus the program evaluates it one time.
    values = [(name, evaluate [] code) | (name, code) <- definitions]

    evaluate locals code =
      case code of
        Local index -> locals !! index
        Call name -> maybe (stop ("no code for " <> name)) snd (find ((== name) . fst) values)
        Function body -> Closure (\argument -> evaluate (argument : locals) body)
        Apply function argument -> apply (evaluate locals function) (evaluate locals argument)
        Make name arguments -> Made name (map (evaluate locals) arguments)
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
        _ -> stop "the value to examine has no constructor"
    resultFor methods arguments result =
      case result of
        ErasedResult -> NoContent
        ResultOf index depth -> under depth (fold methods) (arguments !! index)
    under :: Int -> (Value -> Value) -> Value -> Value
    under 0 change value = change value
    under depth change value = Closure (under (depth - 1) change . apply value)

apply :: Value -> Value -> Value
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
        text = unwords (name : map (display True) arguments)
    Couple left right -> "(" <> display False left <> ", " <> display False right <> ")"
    NoContent -> "_"
