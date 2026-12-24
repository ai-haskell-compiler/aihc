-- | The tables that connect Haskell library names to Lean names.
--
-- The tables are part of the trusted base. The translator reads a function that
-- has no entry from the source of @aihc-base@. If it is not there, then the
-- translation stops.
module Lean.Names
  ( libraryTerm,
    libraryConstructor,
    libraryType,
    libraryClass,
    constraintClasses,
    specialClass,
    classInstance,
    identityFunctions,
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

-- | A library function that has a definition by hand, or a definition in Lean.
-- The key is the source name, because the module that defines it is an
-- internal module of a package. The translator reads all other library functions
-- from the source of @aihc-base@.
libraryTerm :: Map Text Text
libraryTerm =
  Map.fromList
    [ ("Map.lookup", "Hs.Map.lookup"),
      ("Map.insert", "Hs.Map.insert"),
      ("Map.delete", "Hs.Map.delete"),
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
      ("Text.pack", "Hs.pack"),
      ("show", "Hs.show"),
      ("fst", "Prod.fst"),
      ("snd", "Prod.snd"),
      ("not", "Bool.not"),
      ("compare", "compare"),
      ("mempty", "∅"),
      ("fmap", "Option.map"),
      ("stronglyConnComp", "Hs.stronglyConnComp")
    ]

-- | Functions that give their argument. The constructor @I#@ makes an 'Int'
-- from a machine integer, and the two are the same type in Lean.
identityFunctions :: [Text]
identityFunctions = ["id", "I#"]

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
      ("<*>", "<*>"),
      ("++", "++"),
      ("+#", "+"),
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
      ("Int#", "Int"),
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

-- | The Lean classes for a class constraint.
constraintClasses :: Map Text [Text]
constraintClasses = Map.insert "Monoid" ["Append", "EmptyCollection"] (fmap (pure . fst) libraryClass)

-- | The Lean type for a type variable with a class that has no Lean class.
-- The literals of the source are integers, and the containers are lists. The
-- only applicative functor is 'Maybe', and the only bifunctor is the pair.
specialClass :: Map Text Text
specialClass = Map.fromList [("Num", "Int"), ("Foldable", "List"), ("Traversable", "List"), ("Applicative", "Option"), ("Bifunctor", "Prod")]

-- | The instance that gives the methods of a library class.
classInstance :: Map Text Text
classInstance = Map.fromList [("Foldable", "List"), ("Traversable", "List"), ("Bifunctor", "(,)")]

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
