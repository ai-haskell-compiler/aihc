-- | The tables that connect Haskell library names to Lean names.
--
-- The tables are part of the trusted base. A name that has no entry stops
-- the translation.
module Lean.Names
  ( libraryTerm,
    libraryConstructor,
    libraryType,
    libraryClass,
    specialClass,
    operatorTerm,
    partialFunctional,
    escape,
    generalRecursion,
    terminationHint,
    rootFunctions,
  )
where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | The functions that the translation starts from.
rootFunctions :: [Text]
rootFunctions = ["simplifyExpr", "functionUnfolding"]

-- | Functions whose recursion is not on a smaller argument. The generated
-- function is in the 'Option' monad. The result @none@ stands for a
-- Haskell computation that does not end. A function that calls such a
-- function is also in the monad. The translator finds these callers.
generalRecursion :: Set Text
generalRecursion = Set.fromList ["simplifyExpr", "inlineCall", "fieldTails_go", "simplifyStoreRec_allocate"]

-- | The termination argument of a function whose recursion goes through a
-- list function, such as @foldMap@ on the alternatives of a case.
terminationHint :: Map Text [Text]
terminationHint =
  Map.fromList
    [ ("freeExprVars", ["termination_by (sizeOf expression, 0)", "decreasing_by all_goals hs_decreasing"]),
      ("freeStoreRecVars", ["termination_by (sizeOf body, 1)", "decreasing_by all_goals hs_decreasing"]),
      ("freeAlternativeVars", ["termination_by (sizeOf alternative, 0)", "decreasing_by cases alternative; hs_decreasing"]),
      ("doesNotReturn", ["termination_by sizeOf expression", "decreasing_by all_goals hs_decreasing"])
    ]

-- | A library function, by its name. The key is the source name, because
-- the module that defines it is an internal module of a package.
libraryTerm :: Map Text Text
libraryTerm =
  Map.fromList
    [ ("Map.empty", "Hs.Map.empty"),
      ("Map.lookup", "Hs.Map.lookup"),
      ("Map.insert", "Hs.Map.insert"),
      ("Map.delete", "Hs.Map.delete"),
      ("Map.member", "Hs.Map.member"),
      ("Map.notMember", "Hs.Map.notMember"),
      ("Map.findWithDefault", "Hs.Map.findWithDefault"),
      ("Map.filterWithKey", "Hs.Map.filterWithKey"),
      ("Map.toList", "Hs.Map.toList"),
      ("Map.fromList", "Hs.Map.fromList"),
      ("Set.empty", "Hs.Set.empty"),
      ("Set.singleton", "Hs.Set.singleton"),
      ("Set.insert", "Hs.Set.insert"),
      ("Set.delete", "Hs.Set.delete"),
      ("Set.member", "Hs.Set.member"),
      ("Set.notMember", "Hs.Set.notMember"),
      ("Set.fromList", "Hs.Set.fromList"),
      ("Set.toList", "Hs.Set.toList"),
      ("Set.difference", "Hs.Set.difference"),
      ("Set.intersection", "Hs.Set.intersection"),
      ("Set.disjoint", "Hs.Set.disjoint"),
      ("List.foldl'", "Hs.foldl'"),
      ("List.find", "Hs.find"),
      ("Text.pack", "Hs.pack"),
      ("map", "Hs.map"),
      ("all", "Hs.all"),
      ("any", "Hs.any"),
      ("and", "Hs.and"),
      ("null", "Hs.null"),
      ("length", "Hs.length"),
      ("elem", "Hs.elem"),
      ("notElem", "Hs.notElem"),
      ("concat", "Hs.concat"),
      ("take", "Hs.take"),
      ("drop", "Hs.drop"),
      ("zip", "Hs.zip"),
      ("zipWith", "Hs.zipWith"),
      ("foldr", "Hs.foldr"),
      ("foldMap", "Hs.foldMap"),
      ("concatMap", "Hs.concatMap"),
      ("traverse", "Hs.traverse"),
      ("flip", "Hs.flip"),
      ("first", "Hs.first"),
      ("fst", "Prod.fst"),
      ("snd", "Prod.snd"),
      ("maybe", "Hs.maybe"),
      ("show", "Hs.show"),
      ("not", "Bool.not"),
      ("compare", "compare"),
      ("stronglyConnComp", "Hs.stronglyConnComp")
    ]

-- | A library function that takes a function, with its form for a function
-- in the 'Option' monad. The effects go from left to right.
partialFunctional :: Map Text Text
partialFunctional =
  Map.fromList
    [ ("map", "List.mapM"),
      ("List.foldl'", "List.foldlM")
    ]

libraryConstructor :: Map Text Text
libraryConstructor =
  Map.fromList
    [ ("Just", ".some"),
      ("Nothing", ".none"),
      ("True", "true"),
      ("False", "false"),
      ("AcyclicSCC", ".AcyclicSCC"),
      ("CyclicSCC", ".CyclicSCC")
    ]

-- | A binary operator. The function of a pair gives the Lean operator.
operatorTerm :: Map Text Text
operatorTerm =
  Map.fromList
    [ ("==", "=="),
      ("/=", "!="),
      ("<=", "<="),
      (">=", ">="),
      ("<", "<"),
      (">", ">"),
      ("&&", "&&"),
      ("||", "||"),
      ("+", "+"),
      ("-", "-"),
      ("*", "*"),
      ("<>", "++"),
      ("<$>", "<$>"),
      (">>=", ">>="),
      ("=<<", "=<<"),
      ("<|>", "<|>"),
      (":", "::")
    ]

libraryType :: Map Text Text
libraryType =
  Map.fromList
    [ ("Map", "Hs.Map"),
      ("Set", "Hs.Set"),
      ("Text", "Hs.Text"),
      ("ByteString", "Hs.ByteString"),
      ("Int", "Int"),
      ("Integer", "Int"),
      ("Char", "Char"),
      ("Bool", "Bool"),
      ("Maybe", "Option"),
      ("List", "List"),
      ("[]", "List"),
      ("SCC", "Hs.SCC"),
      ("Ordering", "Ordering")
    ]

libraryClass :: Map Text (Text, Map Text Text)
libraryClass =
  Map.fromList
    [ ("Eq", ("BEq", Map.fromList [("==", "beq")])),
      ("Ord", ("Ord", Map.fromList [("compare", "compare")]))
    ]

-- | The Lean type for a type variable with a class that has no Lean class.
-- The literals of the source are integers, and the containers are lists.
specialClass :: Map Text Text
specialClass = Map.fromList [("Num", "Int"), ("Foldable", "List")]

-- | Quote a name that is a Lean keyword.
escape :: Text -> Text
escape name
  | Set.member name keywords = "«" <> name <> "»"
  | otherwise = name

keywords :: Set Text
keywords =
  Set.fromList
    [ "abbrev", "at", "axiom", "by", "calc", "class", "constant", "def", "deriving", "do", "else", "end", "example",
      "exists", "export", "extends", "for", "from", "fun", "have", "if", "import", "in", "inductive", "infix",
      "instance", "let", "local", "macro", "match", "mutual", "namespace", "notation", "open", "postfix", "prefix",
      "private", "protected", "return", "section", "set_option", "show", "structure", "suffices", "syntax", "then",
      "theorem", "try", "universe", "unless", "using", "variable", "where", "while", "with", "partial", "unsafe"
    ]
