-- | GRIN values as Lean terms.
--
-- Each translation has its own types for lists, texts, and maps. The terms use
-- small functions such as @list@ and @entries@, and the file @Check.lean@ of
-- each comparison defines them.
module Lean
  ( Lean (..),
    plainList,
  )
where

import Aihc.Grin.Syntax
import Data.ByteString qualified as BS
import Data.Char (isAscii, isPrint, ord)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showHex)
import SimplifyUnderTest (BoxWorker (..), Env (..), Unfolding (..))

-- | The result is an atom: it needs no parentheses as an argument.
class Lean a where
  lean :: a -> String

con :: String -> [String] -> String
con name fields
  | null fields = "." <> name
  | otherwise = "(." <> name <> concatMap (' ' :) fields <> ")"

-- | A list of Lean.
plainList :: [String] -> String
plainList items = "[" <> commas items <> "]"

call :: String -> [String] -> String
call function arguments = "(" <> unwords (function : arguments) <> ")"

commas :: [String] -> String
commas items =
  case items of
    [] -> ""
    first : rest -> first <> concatMap (", " <>) rest

instance Lean Int where
  lean = lean . toInteger

instance Lean Integer where
  lean number
    | number < 0 = "(" <> show number <> ")"
    | otherwise = show number

instance Lean Text where
  lean text = "\"" <> concatMap escape (T.unpack text) <> "\""
    where
      escape character
        | character `elem` ['"', '\\'] = ['\\', character]
        | isAscii character && isPrint character = [character]
        | otherwise = "\\u" <> replicate (4 - length (hex character)) '0' <> hex character
      hex character = showHex (ord character) ""

instance (Lean a) => Lean [a] where
  lean items = call "list" [plainList (map lean items)]

instance (Lean a, Lean b) => Lean (a, b) where
  lean (left, right) = call "pair" [lean left, lean right]

instance (Lean a) => Lean (Maybe a) where
  lean = maybe "nothing" (\value -> call "just" [lean value])

instance (Lean k, Lean v) => Lean (Map k v) where
  lean entries = call "entries" [plainList (map lean (Map.toList entries))]

instance (Lean a) => Lean (Set a) where
  lean elements = call "elements" [plainList (map lean (Set.toList elements))]

instance Lean GrinRep where
  lean rep =
    case rep of
      BoxedRep levity -> con "BoxedRep" [con (show levity) []]
      SumRep reps -> con "SumRep" [lean reps]
      TupleRep reps -> con "TupleRep" [lean reps]
      VecRep count element -> con "VecRep" [con (show count) [], con (show element) []]
      _ -> con (show rep) []

instance Lean GrinResultRep where
  lean result =
    case result of
      ResultRep rep -> con "ResultRep" [lean rep]
      ResultForwarded -> con "ResultForwarded" []

instance Lean FunctionName where
  lean (FunctionName name) = call "functionName" [lean name]

instance Lean GrinVar where
  lean var = "⟨" <> commas [lean (grinVarName var), lean (grinVarUnique var), lean (grinVarRuntimeRep var)] <> "⟩"

instance Lean GrinLiteral where
  lean literal =
    case literal of
      GrinLitInt rep value -> con "GrinLitInt" [lean rep, lean value]
      GrinLitChar rep value -> con "GrinLitChar" [lean rep, call "character" [show (ord value)]]
      GrinLitAddr bytes -> con "GrinLitAddr" [call "bytes" [plainList (map show (BS.unpack bytes))]]

instance Lean GrinValue where
  lean value =
    case value of
      GrinVarValue var -> con "GrinVarValue" [lean var]
      GrinGlobalValue name -> con "GrinGlobalValue" [lean name]
      GrinLitValue literal -> con "GrinLitValue" [lean literal]

instance Lean GrinNodeTag where
  lean tag =
    case tag of
      GrinConstructor name remaining -> con "GrinConstructor" [lean name, lean remaining]
      GrinClosure name layouts -> con "GrinClosure" [lean name, lean layouts]
      GrinThunk name -> con "GrinThunk" [lean name]

instance Lean GrinNode where
  lean node = "⟨" <> commas [lean (grinNodeTag node), lean (grinNodeFields node)] <> "⟩"

instance Lean GrinAltCon where
  lean altCon =
    case altCon of
      GrinDataAlt name index -> con "GrinDataAlt" [lean name, lean index]
      GrinLitAlt literal -> con "GrinLitAlt" [lean literal]
      GrinDefaultAlt -> con "GrinDefaultAlt" []

instance Lean GrinAlt where
  lean alternative = "⟨" <> commas [lean (grinAltCon alternative), lean (grinAltBinders alternative), lean (grinAltRhs alternative)] <> "⟩"

instance Lean GrinEvalUpdate where
  lean mode = con (show mode) []

instance Lean GrinExpr where
  lean expression =
    case expression of
      GrinConstant values -> con "GrinConstant" [lean values]
      GrinBind vars value body -> con "GrinBind" [lean vars, lean value, lean body]
      GrinStore node -> con "GrinStore" [lean node]
      GrinStoreRec bindings body -> con "GrinStoreRec" [lean bindings, lean body]
      GrinEval mode rep value -> con "GrinEval" [lean mode, lean rep, lean value]
      GrinFetch tag value -> con "GrinFetch" [lean tag, lean value]
      GrinCall rep name arguments -> con "GrinCall" [lean rep, lean name, lean arguments]
      GrinPrimitiveCall rep name arguments -> con "GrinPrimitiveCall" [lean rep, lean name, lean arguments]
      GrinApply rep callee groups -> con "GrinApply" [lean rep, lean callee, lean groups]
      GrinCase scrutinee binder alternatives -> con "GrinCase" [lean scrutinee, lean binder, lean alternatives]
      GrinThrow exception -> con "GrinThrow" [lean exception]
      GrinForward -> con "GrinForward" []
      GrinExit status -> con "GrinExit" [lean status]
      _ -> error ("the comparison has no Lean form for: " <> show expression)

instance Lean GrinFunction where
  lean function =
    "⟨"
      <> commas
        [ lean (grinFunctionName function),
          lean (grinFunctionParameters function),
          lean (grinFunctionResultRep function),
          lean (grinFunctionBody function)
        ]
      <> "⟩"

instance Lean Unfolding where
  lean (Unfolding parameters result body) = con "Unfolding" [lean parameters, lean result, lean body]

instance Lean BoxWorker where
  lean worker = "⟨" <> commas [lean (boxWorkerConstructor worker), lean (boxWorkerFieldRep worker), lean (boxWorkerFunction worker)] <> "⟩"

instance Lean Env where
  lean env =
    "⟨"
      <> commas
        [ lean (envFunctions env),
          lean (envUnfoldings env),
          lean (envConstructors env),
          lean (envStatics env),
          lean (envKnown env),
          lean (envEvaluated env),
          lean (envPointers env),
          lean (envPointerVars env),
          lean (envBoxWorkers env),
          lean (envDiverging env),
          lean (envUniqueOffset env)
        ]
      <> "⟩"
