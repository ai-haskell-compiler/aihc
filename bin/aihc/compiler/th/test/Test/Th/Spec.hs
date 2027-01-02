{-# LANGUAGE OverloadedStrings #-}

-- | The result of a splice: the message decoder and the conversion to the
-- surface syntax.
module Test.Th.Spec (tests) where

import Aihc.Parser (ParserConfig (..), defaultConfig)
import Aihc.Parser.Flat (parseModule)
import Aihc.Parser.Pretty ()
import Aihc.Parser.Syntax
import Aihc.Resolve (mkModuleSource)
import Aihc.Resolve.Types (GlobalName (..), PackageId (..), ResolutionNamespace (..), exactTerm, exactType, nameOccurrence)
import Aihc.Th.Convert (declarationsFromTree, expressionFromTree, typeResultFromTree)
import Aihc.Th.Flatten (FlatScope (..), HiddenName (..), flattenModule, hiddenNameLine, hiddenNames, parseHiddenNameLine, plainStars)
import Aihc.Th.Request (Request (..), RequestName (..), reportedFailure, requestFromTree)
import Aihc.Th.Run (SpliceEnvironment (..), runSpliceClosure)
import Aihc.Th.Splices (Splice (..), SpliceRequest (..), SpliceResult (..), moduleSplices, replaceModuleSplices, spliceModuleText)
import Aihc.Th.Wire (Tree (..), decodeTree, encodeTree)
import Control.Exception (try)
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Prettyprinter (Pretty, defaultLayoutOptions, layoutPretty, pretty)
import Prettyprinter.Render.Text (renderStrict)
import System.IO.Error (ioeGetErrorString)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
  testGroup
    "aihc-th"
    [ testCase "decodes the message of a splice" decodeTest,
      testCase "rejects a message that is not one complete tree" rejectTest,
      testCase "converts expressions to the surface syntax" convertTest,
      testCase "gives a package-bound name its term or its type" exactNameTest,
      testCase "converts a type to the surface syntax" typeTest,
      testCase "gives a built-in constructor from mkName its special syntax" specialNameTest,
      testCase "converts declarations to the surface syntax" declarationsTest,
      testCase "converts an instance declaration to the surface syntax" instanceTest,
      testCase "converts a forall type and leaves out a pragma" forallTest,
      testCase "converts a class declaration to the surface syntax" classTest,
      testCase "converts an equality and a type instance" equalityAndTypeInstanceTest,
      testCase "converts a data and a newtype declaration" dataDeclarationTest,
      testCase "converts a type synonym" typeSynonymTest,
      testCase "converts a standalone kind signature" standaloneKindSignatureTest,
      testCase "converts a fixity declaration" fixityTest,
      testCase "converts a closed, an open, and an associated type family" typeFamilyTest,
      testCase "converts a data and a newtype family instance" dataInstanceTest,
      testCase "converts a foreign import and a foreign export" foreignTest,
      testCase "converts a do expression, a comprehension, and an operator chain" statementsTest,
      testCase "converts a view pattern" viewPatternTest,
      testCase "converts a negative literal pattern" negativeLiteralPatternTest,
      testCase "converts a field selection and a projection" recordDotTest,
      testCase "converts the constructs of a total conversion" totalTest,
      testCase "names a construct that it does not support" unsupportedTest,
      testCase "decodes the requests of a splice" requestTest,
      testCase "finds and replaces the splices of a module" splicesTest,
      testCase "gives the message of a splice that fails after a request" failedSpliceTest,
      testCase "writes the splice module" spliceModuleTest,
      testCase "writes the result of a splice as plain Haskell" flattenTest,
      testCase "keeps the binder of each name of a flat module" flattenCaptureTest,
      testCase "names a splice name that no module exports" flattenProblemTest,
      testCase "writes a splice name that no module exports" flattenHiddenTest,
      testCase "writes the kind Type by its name below an operator *" flattenStarTest,
      testCase "writes the promoted list, unit, and tuple constructors" flattenPromotedTest
    ]

-- | The message that the guest sent for @appE (varE (mkName "negate"))
-- (litE (integerL (-7)))@.
applicationMessage :: BS.ByteString
applicationMessage =
  "\0\4AppE\2\0\4VarE\1\0\4Name\2\0\7OccName\1\3\6negate\0\5NameS\0\0\4LitE\1\0\8IntegerL\1\1\2-7"

applicationTree :: Tree
applicationTree =
  TreeNode
    "AppE"
    [ TreeNode "VarE" [name "negate"],
      TreeNode "LitE" [TreeNode "IntegerL" [TreeInteger (-7)]]
    ]

decodeTest :: IO ()
decodeTest = do
  assertEqual "an application" (Right applicationTree) (decodeTree applicationMessage)
  -- The count 300 has two bytes, and the character is U+00E9.
  assertEqual "a text of 300 bytes" (Right (TreeString (T.replicate 300 "a"))) (decodeTree ("\3\172\2" <> BS.replicate 300 97))
  assertEqual "a character" (Right (TreeChar '\233')) (decodeTree "\2\233\1")
  assertEqual "a ratio" (Right (TreeRatio 0.75)) (decodeTree "\4\1\&3\1\&4")

rejectTest :: IO ()
rejectTest = do
  assertBool "a message without its last byte" (isLeft (decodeTree (BS.init applicationMessage)))
  assertBool "a message with one more byte" (isLeft (decodeTree (applicationMessage <> "\0")))
  assertBool "a constructor with more fields than bytes" (isLeft (decodeTree "\0\1A\255\255\255\127"))
  assertBool "a ratio with the denominator zero" (isLeft (decodeTree "\4\1\&1\1\&0"))
  assertBool "an empty message" (isLeft (decodeTree ""))

convertTest :: IO ()
convertTest = do
  assertEqual
    "a negative integer has parentheses"
    (Right (EApp (EVar "negate") (EParen (ENegate (EInt 7 TInteger "7")))))
    (expressionFromTree applicationTree)
  assertEqual
    "an application in an argument has parentheses"
    (Right (EApp (EVar "f") (EParen (EApp (EVar "g") (EVar "x")))))
    (expressionFromTree (TreeNode "AppE" [variable "f", TreeNode "AppE" [variable "g", variable "x"]]))
  -- Template Haskell gives (a + b) * c with no fixity. The parentheses keep
  -- that structure when name resolution applies the fixity of each operator.
  assertEqual
    "an infix operand keeps its structure"
    (Right (EInfix (EParen (EInfix (EVar "a") "+" (EVar "b"))) "*" (EVar "c")))
    (expressionFromTree (infixTree (Just (infixTree (Just (variable "a")) "+" (Just (variable "b")))) "*" (Just (variable "c"))))
  assertEqual
    "a section has parentheses"
    (Right (EParen (ESectionR "+" (EVar "x"))))
    (expressionFromTree (infixTree Nothing "+" (Just (variable "x"))))
  assertEqual
    "a lambda"
    (Right (ELambdaPats [PVar (mkUnqualifiedName NameVarId "x"), PWildcard] (EVar "x")))
    (expressionFromTree (TreeNode "LamE" [list [TreeNode "VarP" [name "x"], TreeNode "WildP" []], variable "x"]))
  assertEqual
    "a tuple with a string, a character, and a qualified constructor"
    (Right (ETuple Boxed [Just (EString "h\233llo" "\"h\\233llo\""), Just (EChar 'x' "'x'"), Just (EVar (mkName (Just "Data.Maybe") NameConId "Nothing"))]))
    ( expressionFromTree
        ( TreeNode
            "TupE"
            [ list
                [ TreeNode "Just" [TreeNode "LitE" [TreeNode "StringL" [TreeString "h\233llo"]]],
                  TreeNode "Just" [TreeNode "LitE" [TreeNode "CharL" [TreeChar 'x']]],
                  TreeNode "Just" [TreeNode "ConE" [TreeNode "Name" [TreeNode "OccName" [TreeString "Nothing"], TreeNode "NameQ" [TreeNode "ModName" [TreeString "Data.Maybe"]]]]]
                ]
            ]
        )
    )
  -- A derived Lift of a Float# or a Double# field gives these literals.
  assertEqual
    "a primitive float and a negative primitive double"
    (Right (ETuple Boxed [Just (EFloat (FloatValue 15 (-1) FloatBase10) TFloatHash "1.5#"), Just (EFloat (FloatValue (-25) (-1) FloatBase10) TDoubleHash "-2.5##")]))
    ( expressionFromTree
        ( TreeNode
            "TupE"
            [ list
                [ TreeNode "Just" [TreeNode "LitE" [TreeNode "FloatPrimL" [TreeNode ":%" [TreeInteger 3, TreeInteger 2]]]],
                  TreeNode "Just" [TreeNode "LitE" [TreeNode "DoublePrimL" [TreeNode ":%" [TreeInteger (-5), TreeInteger 2]]]]
                ]
            ]
        )
    )

typeTest :: IO ()
typeTest = do
  let apply function argument = TreeNode "AppT" [function, argument]
      constructor text = TreeNode "ConT" [name text]
      variableType text = TreeNode "VarT" [name text]
  assertEqual
    "a promoted constructor applied to a type-level literal"
    (Right (TApp (TCon "Just" Promoted) (TTypeLit (TypeLitInteger 255 "255"))))
    (typeResultFromTree (TreeNode "AppT" [TreeNode "PromotedT" [name "Just"], TreeNode "LitT" [TreeNode "NumTyLit" [TreeInteger 255]]]))
  -- The package generic-deriving gives the list constructor with no
  -- argument, as in @Functor []@.
  assertEqual
    "the list constructor with no argument"
    (Right "Functor []")
    (render <$> typeResultFromTree (apply (constructor "Functor") (TreeNode "ListT" [])))
  assertEqual
    "a pair constructor and an arrow with one argument"
    (Right "Either ((,) a) ((->) a)")
    (render <$> typeResultFromTree (apply (apply (constructor "Either") (apply (TreeNode "TupleT" [TreeInteger 2]) (variableType "a"))) (apply (TreeNode "ArrowT" []) (variableType "a"))))
  -- The defunctionalization splices of singletons-th give visible kind
  -- applications. A kind that is not known is a wildcard.
  assertEqual
    "a visible kind application with a variable and with a wildcard"
    (Right "Apply @a @_ Sym x")
    (render <$> typeResultFromTree (apply (apply (TreeNode "AppKindT" [TreeNode "AppKindT" [constructor "Apply", variableType "a"], TreeNode "WildCardT" []]) (constructor "Sym")) (variableType "x")))
  assertEqual
    "a promoted cons and a promoted pair constructor with fewer arguments than the arity"
    (Right "Either ('(:) a) '(,)")
    (render <$> typeResultFromTree (apply (apply (constructor "Either") (apply (TreeNode "PromotedConsT" []) (variableType "a"))) (TreeNode "PromotedTupleT" [TreeInteger 2])))
  -- The package linear-generics gives @Applicative (f :.: g)@ as an
  -- infix type.
  assertEqual
    "an infix type"
    (Right "Applicative (f :.: g)")
    (render <$> typeResultFromTree (apply (constructor "Applicative") (TreeNode "InfixT" [variableType "f", name ":.:", variableType "g"])))
  assertEqual
    "an infix type with a variable operator"
    (Right "C (f a b)")
    (render <$> typeResultFromTree (apply (constructor "C") (TreeNode "InfixT" [variableType "a", name "f", variableType "b"])))

-- | As in GHC, @mkName "()"@, @mkName "(,)"@, and @mkName "[]"@ are the
-- built-in constructors. The library haskell-src-meta makes these names.
-- The declarations are for:
--
-- > pair :: (,) Int ()
-- > pair ((,) x ()) = (,) x []
specialNameTest :: IO ()
specialNameTest = do
  let constructor text = TreeNode "ConT" [name text]
      apply function argument = TreeNode "AppT" [function, argument]
      pattern' text fields = TreeNode "ConP" [name text, list [], list fields]
      tree =
        list
          [ TreeNode "SigD" [name "pair", apply (apply (constructor "(,)") (constructor "Int")) (constructor "()")],
            TreeNode
              "FunD"
              [ name "pair",
                list
                  [ TreeNode
                      "Clause"
                      [ list [pattern' "(,)" [TreeNode "VarP" [name "x"], pattern' "()" []]],
                        TreeNode "NormalB" [TreeNode "AppE" [TreeNode "AppE" [TreeNode "ConE" [name "(,)"], variable "x"], TreeNode "ConE" [name "[]"]]],
                        list []
                      ]
                  ]
              ]
          ]
  assertEqual
    "a tuple constructor, the unit, and the empty list"
    (Right "pair :: (,) Int () pair (x, ()) = (, ) x []")
    (T.unwords . map render <$> declarationsFromTree tree)

-- | The declarations for:
--
-- > swap :: (a, Int) -> [Maybe a]
-- > swap (x, 0) = [Just x]
-- > swap _ = none
-- >   where
-- >     none = []
declarationsTest :: IO ()
declarationsTest = do
  let binder = mkUnqualifiedName NameVarId
      constructor text = TreeNode "ConT" [name text]
      apply function argument = TreeNode "AppT" [function, argument]
      tree =
        list
          [ TreeNode
              "SigD"
              [ name "swap",
                apply
                  (apply (TreeNode "ArrowT" []) (apply (apply (TreeNode "TupleT" [TreeInteger 2]) (TreeNode "VarT" [name "a"])) (constructor "Int")))
                  (apply (TreeNode "ListT" []) (apply (constructor "Maybe") (TreeNode "VarT" [name "a"])))
              ],
            TreeNode
              "FunD"
              [ name "swap",
                list
                  [ TreeNode
                      "Clause"
                      [ list [TreeNode "TupP" [list [TreeNode "VarP" [name "x"], TreeNode "LitP" [TreeNode "IntegerL" [TreeInteger 0]]]]],
                        TreeNode "NormalB" [TreeNode "ListE" [list [TreeNode "AppE" [TreeNode "ConE" [name "Just"], variable "x"]]]],
                        list []
                      ],
                    TreeNode
                      "Clause"
                      [ list [TreeNode "WildP" []],
                        TreeNode "NormalB" [variable "none"],
                        list [TreeNode "ValD" [TreeNode "VarP" [name "none"], TreeNode "NormalB" [TreeNode "ListE" [list []]], list []]]
                      ]
                  ]
              ]
          ]
  assertEqual
    "a signature and a function with two clauses"
    ( Right
        [ DeclTypeSig
            [binder "swap"]
            ( TFun
                ArrowUnrestricted
                (TTuple Boxed Unpromoted [TVar (binder "a"), TCon "Int" Unpromoted])
                (TList Unpromoted [TApp (TCon "Maybe" Unpromoted) (TVar (binder "a"))])
            ),
          DeclValue
            ( FunctionBind
                (binder "swap")
                [ Match noSourceSpan MatchHeadPrefix [PTuple Boxed [PVar (binder "x"), PLit (LitInt 0 TInteger "0")]] (UnguardedRhs noSourceSpan (EList [EApp (EVar "Just") (EVar "x")]) Nothing),
                  Match
                    noSourceSpan
                    MatchHeadPrefix
                    [PWildcard]
                    (UnguardedRhs noSourceSpan (EVar "none") (Just [DeclValue (FunctionBind (binder "none") [Match noSourceSpan MatchHeadPrefix [] (UnguardedRhs noSourceSpan (EList []) Nothing)])]))
                ]
            )
        ]
    )
    (declarationsFromTree tree)
  assertEqual
    "a data declaration"
    (Left "The compiler does not support the declaration DataD in a splice result.")
    (declarationsFromTree (list [TreeNode "DataD" []]))

-- | A name that a quote bound to its package and module keeps that term in
-- each scope.
exactNameTest :: IO ()
exactNameTest = do
  let tree =
        TreeNode
          "VarE"
          [ TreeNode
              "Name"
              [ TreeNode "OccName" [TreeString "length"],
                TreeNode "NameG" [TreeNode "VarName" [], TreeNode "PkgName" [TreeString "aihc-base-4.21.2.0"], TreeNode "ModName" [TreeString "GHC.Internal.Foldable"]]
              ]
          ]
  case expressionFromTree tree of
    Right (EVar variableName) -> do
      assertEqual "the occurrence of the name" "length" (nameOccurrence variableName)
      assertEqual
        "the term of the name"
        (Just (GlobalName "length" (PackageId "aihc-base-4.21.2.0") "GHC.Internal.Foldable" ResolutionNamespaceTerm))
        (exactTerm variableName)
    other -> assertFailure ("expected a variable, got " <> show other)
  let typeTree =
        list
          [ TreeNode
              "SigD"
              [ name "x",
                TreeNode
                  "ConT"
                  [ TreeNode
                      "Name"
                      [ TreeNode "OccName" [TreeString "Int"],
                        TreeNode "NameG" [TreeNode "TcClsName" [], TreeNode "PkgName" [TreeString "aihc-prim-0.13.0"], TreeNode "ModName" [TreeString "GHC.Types"]]
                      ]
                  ]
              ]
          ]
  case declarationsFromTree typeTree of
    Right [DeclTypeSig _ (TCon typeName Unpromoted)] ->
      assertEqual
        "the type of the name"
        (Just (GlobalName "Int" (PackageId "aihc-prim-0.13.0") "GHC.Types" ResolutionNamespaceType))
        (exactType typeName)
    other -> assertFailure ("expected a signature with a type constructor, got " <> show other)
  -- A field name from mkNameG_fld has the name of its parent.
  let fieldTree =
        TreeNode
          "VarE"
          [ TreeNode
              "Name"
              [ TreeNode "OccName" [TreeString "asInt"],
                TreeNode "NameG" [TreeNode "FldName" [TreeString "Unique"], TreeNode "PkgName" [TreeString "p-1"], TreeNode "ModName" [TreeString "M"]]
              ]
          ]
  case expressionFromTree fieldTree of
    Right (EVar variableName) ->
      assertEqual
        "the term of the field name"
        (Just (GlobalName "asInt" (PackageId "p-1") "M" ResolutionNamespaceTerm))
        (exactTerm variableName)
    other -> assertFailure ("expected a variable, got " <> show other)

-- | A report is a request, and a report of an error makes the splice fail.
requestTest :: IO ()
requestTest = do
  let report isError message = TreeNode "Report" [TreeNode isError [], TreeString message]
  assertEqual "a warning" (Right (RequestReport False "w")) (requestFromTree (report "False" "w"))
  assertEqual "an error" (Right (RequestReport True "e")) (requestFromTree (report "True" "e"))
  assertEqual "an unknown request" (Left "The compiler does not know the splice request Lookup.") (requestFromTree (TreeNode "Lookup" []))
  let reify flavour = TreeNode "Reify" [TreeNode "Name" [TreeNode "OccName" [TreeString "T"], flavour]]
      bound space = TreeNode "NameG" [TreeNode space [], TreeNode "PkgName" [TreeString "p-1"], TreeNode "ModName" [TreeString "M"]]
  assertEqual
    "the facts of a type"
    (Right (RequestReify "T" (RequestGlobal (GlobalName "T" (PackageId "p-1") "M" ResolutionNamespaceType))))
    (requestFromTree (reify (bound "TcClsName")))
  assertEqual
    "the facts of a data constructor"
    (Right (RequestReify "T" (RequestGlobal (GlobalName "T" (PackageId "p-1") "M" ResolutionNamespaceTerm))))
    (requestFromTree (reify (bound "DataName")))
  assertEqual "the facts of a name with no module" (Right (RequestReify "T" (RequestScoped (mkName Nothing NameConId "T")))) (requestFromTree (reify (TreeNode "NameS" [])))
  assertEqual "only warnings" Nothing (reportedFailure [RequestReport False "w"])
  assertEqual
    "two errors and a warning"
    (Just "first\nsecond")
    (reportedFailure [RequestReport True "first", RequestReport False "w", RequestReport True "second"])

-- | An instance as a derived instance of a library gives it: a method with
-- a case expression, a record pattern, a guard, and a primitive literal,
-- and an @INLINE@ pragma that the conversion leaves out.
instanceTest :: IO ()
instanceTest = do
  let apply function argument = TreeNode "AppT" [function, argument]
      applyE function argument = TreeNode "AppE" [function, argument]
      clause patterns body = TreeNode "Clause" [list patterns, body, list []]
      match pattern' body = TreeNode "Match" [pattern', body, list []]
      tree =
        list
          [ TreeNode
              "InstanceD"
              [ TreeNode "Nothing" [],
                list [apply (TreeNode "ConT" [name "Eq"]) (TreeNode "VarT" [name "a"])],
                apply (TreeNode "ConT" [name "Eq"]) (apply (TreeNode "ConT" [name "Box"]) (TreeNode "VarT" [name "a"])),
                list
                  [ TreeNode "PragmaD" [TreeNode "InlineP" [name "==", TreeNode "Inline" [], TreeNode "FunLike" [], TreeNode "AllPhases" []]],
                    TreeNode
                      "FunD"
                      [ name "==",
                        list
                          [ clause
                              [TreeNode "RecP" [name "Box", list [TreeNode "(,)" [name "unBox", TreeNode "VarP" [name "x"]]]], TreeNode "VarP" [name "y"]]
                              ( TreeNode
                                  "NormalB"
                                  [ TreeNode
                                      "CaseE"
                                      [ variable "y",
                                        list
                                          [ match
                                              (TreeNode "ConP" [name "Box", list [], list [TreeNode "VarP" [name "z"]]])
                                              (TreeNode "GuardedB" [list [TreeNode "(,)" [TreeNode "NormalG" [applyE (applyE (variable "==") (variable "x")) (variable "z")], TreeNode "ConE" [name "True"]]]]),
                                            match (TreeNode "WildP" []) (TreeNode "NormalB" [TreeNode "ConE" [name "False"]])
                                          ]
                                      ]
                                  ]
                              )
                          ]
                      ]
                  ]
              ],
            TreeNode "ValD" [TreeNode "VarP" [name "zero"], TreeNode "NormalB" [TreeNode "LitE" [TreeNode "IntPrimL" [TreeInteger 0]]], list []]
          ]
  assertEqual
    "an instance with a case expression, a record pattern, and a guard"
    (Right "instance Eq a => Eq (Box a) where (==) Box {unBox = x} y = case y of Box z | (==) x z -> True _ -> False zero = 0#")
    (T.unwords . map render <$> declarationsFromTree tree)
  assertEqual
    "an instance with an overlap pragma"
    (Right "instance {-# OVERLAPPING #-} C")
    (T.unwords . map render <$> declarationsFromTree (list [TreeNode "InstanceD" [TreeNode "Just" [TreeNode "Overlapping" []], list [], TreeNode "ConT" [name "C"], list []]]))

-- | A signature with an explicit forall, a binder with a kind, and a
-- context, as a library that makes a function signature gives it. A
-- top-level @INLINE@ pragma does not change the meaning, and the
-- conversion leaves it out.
forallTest :: IO ()
forallTest = do
  let apply function argument = TreeNode "AppT" [function, argument]
      tree =
        list
          [ TreeNode "PragmaD" [TreeNode "InlineP" [name "f", TreeNode "Inline" [], TreeNode "FunLike" [], TreeNode "AllPhases" []]],
            TreeNode
              "SigD"
              [ name "f",
                TreeNode
                  "ForallT"
                  [ list [TreeNode "PlainTV" [name "a", TreeNode "SpecifiedSpec" []], TreeNode "KindedTV" [name "m", TreeNode "SpecifiedSpec" [], apply (apply (TreeNode "ArrowT" []) (TreeNode "ConT" [name "Type"])) (TreeNode "ConT" [name "Type"])]],
                    list [apply (TreeNode "ConT" [name "Show"]) (TreeNode "VarT" [name "a"])],
                    apply (apply (TreeNode "ArrowT" []) (TreeNode "VarT" [name "a"])) (apply (TreeNode "VarT" [name "m"]) (TreeNode "ConT" [name "String"]))
                  ]
              ]
          ]
  assertEqual
    "a signature with a forall and a context"
    (Right "f :: forall a (m :: Type -> Type). Show a => a -> m String")
    (T.unwords . map render <$> declarationsFromTree tree)
  -- The lenses of lens for a data family instance have this signature. The
  -- plain binder a and the binder newName "a" are two type variables.
  let unique = TreeNode "Name" [TreeNode "OccName" [TreeString "a"], TreeNode "NameU" [TreeInteger 0]]
      maybeOf variable' = apply (TreeNode "ConT" [name "Maybe"]) (TreeNode "VarT" [variable'])
      binders = [TreeNode "PlainTV" [name "a", TreeNode "SpecifiedSpec" []], TreeNode "PlainTV" [unique, TreeNode "SpecifiedSpec" []]]
      body = apply (apply (TreeNode "ArrowT" []) (maybeOf (name "a"))) (maybeOf unique)
  assertEqual
    "a forall with a plain binder and a unique binder of the same name"
    (Right "forall a a#u0. Maybe a -> Maybe a#u0")
    (render <$> typeResultFromTree (TreeNode "ForallT" [list binders, list [], body]))
  assertEqual
    "a forall with a unique binder before a plain binder of the same name"
    (Right "forall a#u0 a. Maybe a -> Maybe a#u0")
    (render <$> typeResultFromTree (TreeNode "ForallT" [list (reverse binders), list [], body]))

-- | A class as makeClassy of lens gives it: a superclass context, a
-- functional dependency, a method signature, a default method, and a
-- pragma that the conversion leaves out.
classTest :: IO ()
classTest = do
  let apply function argument = TreeNode "AppT" [function, argument]
      tree =
        list
          [ TreeNode
              "ClassD"
              [ list [apply (TreeNode "ConT" [name "Show"]) (TreeNode "VarT" [name "c"])],
                name "HasBox",
                list [TreeNode "PlainTV" [name "c", TreeNode "()" []], TreeNode "PlainTV" [name "e", TreeNode "()" []]],
                list [TreeNode "FunDep" [list [name "c"], list [name "e"]]],
                list
                  [ TreeNode "SigD" [name "box", apply (apply (TreeNode "ArrowT" []) (TreeNode "VarT" [name "c"])) (TreeNode "VarT" [name "e"])],
                    TreeNode "PragmaD" [TreeNode "InlineP" [name "box", TreeNode "Inline" [], TreeNode "FunLike" [], TreeNode "AllPhases" []]],
                    TreeNode "ValD" [TreeNode "VarP" [name "label"], TreeNode "NormalB" [TreeNode "LitE" [TreeNode "StringL" [TreeString "box"]]], list []]
                  ]
              ]
          ]
  assertEqual
    "a class with a context, a dependency, a signature, and a default"
    (Right "class Show c => HasBox c e | c -> e where box :: c -> e label = \"box\"")
    (T.unwords . map render <$> declarationsFromTree tree)

-- | The @makeWrapped@ of @lens@ gives an instance with an equality in its
-- context and an instance with an associated type instance.
equalityAndTypeInstanceTest :: IO ()
equalityAndTypeInstanceTest = do
  let apply function argument = TreeNode "AppT" [function, argument]
      equality left = apply (apply (TreeNode "EqualityT" []) left)
      equation left right = TreeNode "TySynEqn" [TreeNode "Nothing" [], left, right]
      tree =
        list
          [ TreeNode
              "InstanceD"
              [ TreeNode "Nothing" [],
                list [equality (TreeNode "VarT" [name "t"]) (TreeNode "ConT" [name "Box"])],
                apply (apply (TreeNode "ConT" [name "Rewrapped"]) (TreeNode "ConT" [name "Box"])) (TreeNode "VarT" [name "t"]),
                list []
              ],
            TreeNode
              "InstanceD"
              [ TreeNode "Nothing" [],
                list [],
                apply (TreeNode "ConT" [name "Wrapped"]) (TreeNode "ConT" [name "Box"]),
                list [TreeNode "TySynInstD" [equation (apply (TreeNode "ConT" [name "Unwrapped"]) (TreeNode "ConT" [name "Box"])) (TreeNode "ConT" [name "Int"])]]
              ],
            TreeNode "TySynInstD" [equation (apply (TreeNode "ConT" [name "F"]) (TreeNode "ConT" [name "Box"])) (apply (TreeNode "EqualityT" []) (TreeNode "ConT" [name "Int"]))]
          ]
  assertEqual
    "an equality in a context, an associated type instance, and a type instance"
    (Right "instance (t ~ Box) => Rewrapped Box t instance Wrapped Box where type Unwrapped Box = Int type instance F Box = (~) Int")
    (T.unwords . map render <$> declarationsFromTree tree)

-- | Fields with each strictness, a record, an infix constructor, a
-- constructor with a forall and a context, and deriving clauses.
dataDeclarationTest :: IO ()
dataDeclarationTest = do
  let apply function argument = TreeNode "AppT" [function, argument]
      bang unpackedness strictness fieldType = TreeNode "(,)" [TreeNode "Bang" [TreeNode unpackedness [], TreeNode strictness []], fieldType]
      plain = bang "NoSourceUnpackedness" "NoSourceStrictness"
      required occurrence = TreeNode "PlainTV" [name occurrence, TreeNode "BndrReq" []]
      deriving' strategy classes = TreeNode "DerivClause" [strategy, list classes]
      tree =
        list
          [ TreeNode
              "DataD"
              [ list [],
                name "Shape",
                list [required "a"],
                TreeNode "Nothing" [],
                list
                  [ TreeNode "NormalC" [name "Circle", list [bang "SourceUnpack" "SourceStrict" (TreeNode "ConT" [name "Int"]), plain (TreeNode "VarT" [name "a"])]],
                    TreeNode "RecC" [name "Box", list [TreeNode "(,,)" [name "width", TreeNode "Bang" [TreeNode "NoSourceUnpackedness" [], TreeNode "SourceLazy" []], TreeNode "VarT" [name "a"]]]],
                    TreeNode "InfixC" [plain (TreeNode "VarT" [name "a"]), name ":+", plain (TreeNode "VarT" [name "a"])],
                    TreeNode "ForallC" [list [TreeNode "PlainTV" [name "b", TreeNode "SpecifiedSpec" []]], list [apply (TreeNode "ConT" [name "Show"]) (TreeNode "VarT" [name "b"])], TreeNode "NormalC" [name "Some", list [plain (TreeNode "VarT" [name "b"])]]]
                  ],
                list [deriving' (TreeNode "Nothing" []) [TreeNode "ConT" [name "Eq"]], deriving' (TreeNode "Just" [TreeNode "StockStrategy" []]) [TreeNode "ConT" [name "Show"]]]
              ],
            TreeNode
              "NewtypeD"
              [ list [],
                name "Wrap",
                list [],
                TreeNode "Nothing" [],
                TreeNode "NormalC" [name "Wrap", list [plain (TreeNode "ConT" [name "Int"])]],
                list [deriving' (TreeNode "Just" [TreeNode "NewtypeStrategy" []]) [TreeNode "ConT" [name "Num"]]]
              ]
          ]
  assertEqual
    "a data declaration and a newtype declaration"
    (Right "data Shape a = Circle {-# UNPACK #-} !Int a | Box {width :: ~a} | a :+ a | forall b. Show b => Some b deriving (Eq) deriving stock (Show) newtype Wrap = Wrap Int deriving newtype (Num)")
    (T.unwords . map render <$> declarationsFromTree tree)

-- | The splice of @ngx-export@ gives a type synonym.
typeSynonymTest :: IO ()
typeSynonymTest = do
  let apply function argument = TreeNode "AppT" [function, argument]
      tree = list [TreeNode "TySynD" [name "Pair", list [TreeNode "PlainTV" [name "a", TreeNode "BndrReq" []]], apply (apply (TreeNode "TupleT" [TreeInteger 2]) (TreeNode "VarT" [name "a"])) (TreeNode "VarT" [name "a"])]]
  assertEqual
    "a type synonym"
    (Right "type Pair a = (a, a)")
    (T.unwords . map render <$> declarationsFromTree tree)

-- | A closed type family, an open type family with an injectivity
-- annotation, and a class with an associated type family and its default
-- instance. The promotion splices of @singletons-th@ give these forms.
typeFamilyTest :: IO ()
typeFamilyTest = do
  let apply function argument = TreeNode "AppT" [function, argument]
      plain binder = TreeNode "PlainTV" [name binder, TreeNode "()" []]
      kinded binder kind = TreeNode "KindedTV" [name binder, TreeNode "()" [], kind]
      star = TreeNode "ConT" [name "Type"]
      familyHead family binders result injectivity = TreeNode "TypeFamilyHead" [name family, list binders, result, injectivity]
      equation left right = TreeNode "TySynEqn" [TreeNode "Nothing" [], left, right]
      tree =
        list
          [ TreeNode
              "ClosedTypeFamilyD"
              [ familyHead "Not" [plain "a"] (TreeNode "KindSig" [TreeNode "ConT" [name "Bool"]]) (TreeNode "Nothing" []),
                list
                  [ equation (apply (TreeNode "ConT" [name "Not"]) (TreeNode "PromotedT" [name "True"])) (TreeNode "PromotedT" [name "False"]),
                    equation (apply (TreeNode "ConT" [name "Not"]) (TreeNode "VarT" [name "a"])) (TreeNode "PromotedT" [name "True"])
                  ]
              ],
            TreeNode "ClosedTypeFamilyD" [familyHead "Empty" [] (TreeNode "NoSig" []) (TreeNode "Nothing" []), list []],
            TreeNode
              "OpenTypeFamilyD"
              [ familyHead
                  "Wrap"
                  [kinded "a" star]
                  (TreeNode "TyVarSig" [plain "r"])
                  (TreeNode "Just" [TreeNode "InjectivityAnn" [name "r", list [name "a"]]])
              ],
            TreeNode
              "ClassD"
              [ list [],
                name "PEq",
                list [plain "a"],
                list [],
                list
                  [ TreeNode "OpenTypeFamilyD" [familyHead "Same" [plain "x"] (TreeNode "KindSig" [TreeNode "ConT" [name "Bool"]]) (TreeNode "Nothing" [])],
                    TreeNode "TySynInstD" [equation (apply (TreeNode "ConT" [name "Same"]) (TreeNode "VarT" [name "x"])) (TreeNode "PromotedT" [name "True"])]
                  ]
              ]
          ]
  assertEqual
    "type family declarations"
    ( Right
        [ "type family Not a :: Bool where Not 'True = 'False Not a = 'True",
          "type family Empty where { }",
          "type family Wrap (a :: Type) = r | r -> a",
          "class PEq a where type family Same x :: Bool type instance Same x = 'True"
        ]
    )
    (map render <$> declarationsFromTree tree)
  -- The binders of a family head can have unique names, and a reference to
  -- them can have a plain name. As for the other declaration heads, a
  -- unique binder captures the plain references in the result signature
  -- and in the injectivity annotation. A unique variable of the left side
  -- of an equation captures the plain references in the equation.
  let unique occurrence = TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], TreeNode "NameU" [TreeInteger 0]]
      uniqueTree =
        list
          [ TreeNode
              "OpenTypeFamilyD"
              [ TreeNode
                  "TypeFamilyHead"
                  [ name "Pick",
                    list [TreeNode "KindedTV" [unique "k", TreeNode "()" [], TreeNode "ConT" [name "Type"]]],
                    TreeNode "TyVarSig" [TreeNode "KindedTV" [unique "r", TreeNode "()" [], TreeNode "VarT" [name "k"]]],
                    TreeNode "Just" [TreeNode "InjectivityAnn" [name "r", list [name "k"]]]
                  ]
              ],
            TreeNode
              "DataFamilyD"
              [ name "Box",
                list [TreeNode "KindedTV" [unique "k", TreeNode "()" [], TreeNode "ConT" [name "Type"]]],
                TreeNode "Just" [TreeNode "AppT" [TreeNode "AppT" [TreeNode "ArrowT" [], TreeNode "VarT" [name "k"]], TreeNode "ConT" [name "Type"]]]
              ],
            TreeNode
              "ClosedTypeFamilyD"
              [ TreeNode "TypeFamilyHead" [name "Id", list [], TreeNode "NoSig" [], TreeNode "Nothing" []],
                list [TreeNode "TySynEqn" [TreeNode "Nothing" [], TreeNode "AppT" [TreeNode "ConT" [name "Id"], TreeNode "VarT" [unique "a"]], TreeNode "VarT" [name "a"]]]
              ],
            -- A plain variable of the left side is a variable of the
            -- equation. A unique variable with the same occurrence name
            -- does not capture it.
            TreeNode
              "TySynInstD"
              [ TreeNode
                  "TySynEqn"
                  [ TreeNode "Nothing" [],
                    TreeNode "AppT" [TreeNode "AppT" [TreeNode "ConT" [name "F"], TreeNode "VarT" [name "m"]], TreeNode "VarT" [unique "m"]],
                    TreeNode "AppT" [TreeNode "AppT" [TreeNode "ConT" [name "G"], TreeNode "VarT" [name "m"]], TreeNode "VarT" [unique "m"]]
                  ]
              ]
          ]
  assertEqual
    "a type family head, a data family head, and equations with unique binders"
    ( Right
        [ "type family Pick (k#u0 :: Type) = (r#u0 :: k#u0) | r#u0 -> k#u0",
          "data family Box (k#u0 :: Type) :: k#u0 -> Type",
          "type family Id where Id a#u0 = a#u0",
          "type instance F m m#u0 = G m m#u0"
        ]
    )
    (map render <$> declarationsFromTree uniqueTree)

-- | Fixity declarations at the top level and in a class, as the
-- promotion splices of @singletons-th@ give them for promoted operators.
fixityTest :: IO ()
fixityTest = do
  let fixity precedence direction namespace operator = TreeNode "InfixD" [TreeNode "Fixity" [TreeInteger precedence, TreeNode direction []], TreeNode namespace [], name operator]
      tree =
        list
          [ fixity 4 "InfixN" "NoNamespaceSpecifier" "==",
            fixity 6 "InfixL" "TypeNamespaceSpecifier" "+",
            fixity 5 "InfixR" "DataNamespaceSpecifier" ":|",
            TreeNode "ClassD" [list [], name "PEq", list [TreeNode "PlainTV" [name "a", TreeNode "()" []]], list [], list [fixity 4 "InfixN" "NoNamespaceSpecifier" "=="]]
          ]
  assertEqual
    "fixity declarations"
    (Right ["infix 4 ==", "infixl 6 type +", "infixr 5 data :|", "class PEq a where infix 4 =="])
    (map render <$> declarationsFromTree tree)

-- | A standalone kind signature, as the @genDefunSymbols@ splice of
-- @singletons-th@ gives it.
standaloneKindSignatureTest :: IO ()
standaloneKindSignatureTest = do
  let arrow argument result = TreeNode "AppT" [TreeNode "AppT" [TreeNode "ArrowT" [], argument], result]
      tree = list [TreeNode "KiSigD" [name "Pair", arrow (TreeNode "VarT" [name "k"]) (TreeNode "VarT" [name "k"])]]
  assertEqual
    "a standalone kind signature"
    (Right ["type Pair :: k -> k"])
    (map render <$> declarationsFromTree tree)

-- | A foreign import with a header and a C name in its entity, as the
-- @genNative@ splice of @h-raylib@ gives it, and a foreign export.
foreignTest :: IO ()
foreignTest = do
  let arrow argument result = TreeNode "AppT" [TreeNode "AppT" [TreeNode "ArrowT" [], argument], result]
      io = TreeNode "AppT" [TreeNode "ConT" [name "IO"], TreeNode "TupleT" [TreeInteger 0]]
      tree =
        list
          [ TreeNode "ForeignD" [TreeNode "ImportF" [TreeNode "CCall" [], TreeNode "Safe" [], TreeString "raylib.h InitWindow", name "c'initWindow", arrow (TreeNode "ConT" [name "CInt"]) io]],
            TreeNode "ForeignD" [TreeNode "ImportF" [TreeNode "CApi" [], TreeNode "Unsafe" [], TreeString "&counter", name "counter", TreeNode "ConT" [name "Ptr"]]],
            TreeNode "ForeignD" [TreeNode "ExportF" [TreeNode "CCall" [], TreeString "", name "callback", io]]
          ]
  assertEqual
    "two foreign imports and a foreign export"
    ( Right
        [ "foreign import ccall safe \"raylib.h InitWindow\" c'initWindow :: CInt -> IO ()",
          "foreign import capi unsafe \"&counter\" counter :: Ptr",
          "foreign export ccall callback :: IO ()"
        ]
    )
    (map render <$> declarationsFromTree tree)

-- | A data family instance and a newtype family instance, at the top
-- level and in an instance body, as the @derivingUnbox@ splice of
-- @vector-th-unbox@ gives them.
dataInstanceTest :: IO ()
dataInstanceTest = do
  let apply function argument = TreeNode "AppT" [function, argument]
      plain fieldType = TreeNode "(,)" [TreeNode "Bang" [TreeNode "NoSourceUnpackedness" [], TreeNode "NoSourceStrictness" []], fieldType]
      vector = apply (TreeNode "ConT" [name "Vector"]) (TreeNode "ConT" [name "Point"])
      newtypeInstance =
        TreeNode
          "NewtypeInstD"
          [ list [],
            TreeNode "Nothing" [],
            vector,
            TreeNode "Nothing" [],
            TreeNode "NormalC" [name "V_Point", list [plain (apply (TreeNode "ConT" [name "Vector"]) (TreeNode "ConT" [name "Int"]))]],
            list []
          ]
      tree =
        list
          [ TreeNode "DataFamilyD" [name "Family", list [TreeNode "PlainTV" [name "f", TreeNode "BndrReq" []]], TreeNode "Nothing" []],
            TreeNode "InstanceD" [TreeNode "Nothing" [], list [], apply (TreeNode "ConT" [name "Unbox"]) (TreeNode "ConT" [name "Point"]), list [newtypeInstance]],
            TreeNode
              "DataInstD"
              [ list [],
                TreeNode "Just" [list [TreeNode "PlainTV" [name "a", TreeNode "()" []]]],
                apply (TreeNode "ConT" [name "Family"]) (apply (TreeNode "ConT" [name "Maybe"]) (TreeNode "VarT" [name "a"])),
                TreeNode "Nothing" [],
                list [TreeNode "NormalC" [name "FamilyNone", list []], TreeNode "NormalC" [name "FamilyJust", list [plain (TreeNode "VarT" [name "a"])]]],
                list [TreeNode "DerivClause" [TreeNode "Nothing" [], list [TreeNode "ConT" [name "Eq"]]]]
              ]
          ]
  assertEqual
    "a data family, a newtype instance in an instance body, and a data instance"
    (Right "data family Family f instance Unbox Point where newtype Vector Point = V_Point (Vector Int) data instance forall a. Family (Maybe a) = FamilyNone | FamilyJust a deriving (Eq)")
    (T.unwords . map render <$> declarationsFromTree tree)

-- | The @deriveJSON@ of @aeson@ gives a do expression in its parsers.
statementsTest :: IO ()
statementsTest = do
  let apply function argument = TreeNode "AppE" [function, argument]
      bind binder value = TreeNode "BindS" [TreeNode "VarP" [name binder], value]
      valueDecl binder value = TreeNode "ValD" [TreeNode "VarP" [name binder], TreeNode "NormalB" [value], list []]
      statements =
        list
          [ bind "x" (variable "m"),
            TreeNode "LetS" [list [valueDecl "y" (variable "x")]],
            TreeNode "NoBindS" [apply (variable "f") (variable "y")]
          ]
      chain left operator right = TreeNode "UInfixE" [left, variable operator, right]
      convert = fmap render . expressionFromTree
  assertEqual
    "a do expression"
    (Right "do x <- m let y = x f y")
    (convert (TreeNode "DoE" [TreeNode "Nothing" [], statements]))
  assertEqual
    "a qualified mdo expression"
    (Right "M.mdo x <- m let y = x f y")
    (convert (TreeNode "MDoE" [TreeNode "Just" [TreeNode "ModName" [TreeString "M"]], statements]))
  assertEqual
    "a list comprehension"
    (Right "[f x | x <- xs, p x]")
    (convert (TreeNode "CompE" [list [bind "x" (variable "xs"), TreeNode "NoBindS" [apply (variable "p") (variable "x")], TreeNode "NoBindS" [apply (variable "f") (variable "x")]]]))
  assertEqual
    "an arithmetic sequence"
    (Right "[a .. b]")
    (convert (TreeNode "ArithSeqE" [TreeNode "FromToR" [variable "a", variable "b"]]))
  -- The operands of a chain have no parentheses, so name resolution gives
  -- the fixity. An operand from InfixE keeps its parentheses.
  assertEqual
    "an operator chain"
    (Right "a + b * (c - d)")
    (convert (chain (chain (variable "a") "+" (variable "b")) "*" (infixTree (Just (variable "c")) "-" (Just (variable "d")))))

-- | The packages hledger-web and yesod-test give a view pattern. The
-- declaration is for:
--
-- > f (g -> Just x) = x
viewPatternTest :: IO ()
viewPatternTest =
  assertEqual
    "a function with a view pattern"
    (Right "f (g -> Just x) = x")
    (T.unwords . map render <$> declarationsFromTree tree)
  where
    tree =
      list
        [ TreeNode
            "FunD"
            [ name "f",
              list
                [ TreeNode
                    "Clause"
                    [ list [TreeNode "ViewP" [variable "g", TreeNode "ConP" [name "Just", list [], list [TreeNode "VarP" [name "x"]]]]],
                      TreeNode "NormalB" [variable "x"],
                      list []
                    ]
                ]
            ]
        ]

-- | The package data-dword gives a negative integer literal in a pattern.
-- GHC accepts it as a negative literal pattern. The declaration is for:
--
-- > f (-1) (-0.5) = x
negativeLiteralPatternTest :: IO ()
negativeLiteralPatternTest =
  assertEqual
    "a function with negative literal patterns"
    (Right "f (-1) (-0.5) = x")
    (T.unwords . map render <$> declarationsFromTree tree)
  where
    tree =
      list
        [ TreeNode
            "FunD"
            [ name "f",
              list
                [ TreeNode
                    "Clause"
                    [ list
                        [ TreeNode "LitP" [TreeNode "IntegerL" [TreeInteger (-1)]],
                          TreeNode "LitP" [TreeNode "RationalL" [TreeNode ":%" [TreeInteger (-1), TreeInteger 2]]]
                        ],
                      TreeNode "NormalB" [variable "x"],
                      list []
                    ]
                ]
            ]
        ]

-- | The package shakespeare gives a field selection of
-- @OverloadedRecordDot@ in the result of a quasi-quote.
recordDotTest :: IO ()
recordDotTest = do
  assertEqual
    "a field selection in an argument"
    (Right "fromEnum z.field2")
    (render <$> expressionFromTree (TreeNode "AppE" [variable "fromEnum", TreeNode "GetFieldE" [variable "z", TreeString "field2"]]))
  assertEqual
    "a projection with two fields"
    (Right "(.outer.inner)")
    (render <$> expressionFromTree (TreeNode "ProjectionE" [TreeNode ":|" [TreeString "outer", list [TreeString "inner"]]]))

unsupportedTest :: IO ()
unsupportedTest = do
  -- A unique name has its number in its text, so two names with the same
  -- text from two calls of newName are different names.
  assertEqual
    "a name that Template Haskell made unique"
    (Right (EVar "x#u7"))
    (expressionFromTree (TreeNode "VarE" [TreeNode "Name" [TreeNode "OccName" [TreeString "x"], TreeNode "NameU" [TreeInteger 7]]]))
  assertEqual
    "a forall in an expression"
    (Left "The compiler does not support the expression ForallE in a splice result.")
    (expressionFromTree (TreeNode "ForallE" [list [], variable "x"]))

-- | The constructs that the conversion did not have before. Each package
-- in a comment failed with a message of 'unsupportedTest' before.
totalTest :: IO ()
totalTest = do
  let apply function argument = TreeNode "AppT" [function, argument]
      constructor text = TreeNode "ConT" [name text]
      variableType text = TreeNode "VarT" [name text]
      wildcard = TreeNode "WildCardT" []
      expression' = fmap render . expressionFromTree
      type' = fmap render . typeResultFromTree
      declarations' = fmap (map render) . declarationsFromTree . list
  -- fcf-family applies a wildcard to a type.
  assertEqual "an applied wildcard" (Right "Eval ((_) a)") (type' (apply (constructor "Eval") (apply wildcard (variableType "a"))))
  assertEqual
    "a chain of operators with no fixity"
    (Right "a :+ b :* c")
    (type' (TreeNode "UInfixT" [TreeNode "UInfixT" [variableType "a", name ":+", variableType "b"], name ":*", variableType "c"]))
  assertEqual "an unboxed tuple type" (Right "(# a, b #)") (type' (apply (apply (TreeNode "UnboxedTupleT" [TreeInteger 2]) (variableType "a")) (variableType "b")))
  assertEqual "a function type with a multiplicity" (Right "a %m -> b") (type' (apply (apply (apply (TreeNode "MulArrowT" []) (variableType "m")) (variableType "a")) (variableType "b")))
  assertEqual "an implicit parameter type" (Right "(?x :: Int)") (type' (TreeNode "ImplicitParamT" [TreeString "x", constructor "Int"]))
  assertEqual
    "a name that is local to the compiler"
    (Right (EVar "x#l1"))
    (expressionFromTree (TreeNode "VarE" [TreeNode "Name" [TreeNode "OccName" [TreeString "x"], TreeNode "NameL" [TreeInteger 1]]]))
  assertEqual "a static expression" (Right "static x") (expression' (TreeNode "StaticE" [variable "x"]))
  assertEqual "an overloaded label" (Right "#field") (expression' (TreeNode "LabelE" [TreeString "field"]))
  assertEqual "an implicit parameter" (Right "?x") (expression' (TreeNode "ImplicitParamVarE" [TreeString "x"]))
  assertEqual "an unboxed sum" (Right "(# | x #)") (expression' (TreeNode "UnboxedSumE" [variable "x", TreeInteger 2, TreeInteger 2]))
  assertEqual
    "a pattern with a type argument and a chain of operators with no fixity"
    (Right "f (Proxy @a) (x : y : z) = x")
    ( fmap mconcat
        ( declarations'
            [ TreeNode
                "FunD"
                [ name "f",
                  list
                    [ TreeNode
                        "Clause"
                        [ list
                            [ TreeNode "ConP" [name "Proxy", list [variableType "a"], list []],
                              TreeNode "UInfixP" [TreeNode "VarP" [name "x"], name ":", TreeNode "UInfixP" [TreeNode "VarP" [name "y"], name ":", TreeNode "VarP" [name "z"]]]
                            ],
                          TreeNode "NormalB" [variable "x"],
                          list []
                        ]
                    ]
                ]
            ]
        )
    )
  -- cairo-image and glib-stopgap give a pattern synonym and its signature.
  assertEqual
    "a pattern synonym and its signature"
    (Right ["pattern P :: Int", "pattern P = 1"])
    ( declarations'
        [ TreeNode "PatSynSigD" [name "P", constructor "Int"],
          TreeNode "PatSynD" [name "P", TreeNode "PrefixPatSyn" [list []], TreeNode "ImplBidir" [], TreeNode "LitP" [TreeNode "IntegerL" [TreeInteger 1]]]
        ]
    )
  assertEqual
    "a role annotation, a default declaration, and a type data declaration"
    (Right ["type role T nominal _", "default (Integer)", "type data D = A"])
    ( declarations'
        [ TreeNode "RoleAnnotD" [name "T", list [TreeNode "NominalR" [], TreeNode "InferR" []]],
          TreeNode "DefaultD" [list [constructor "Integer"]],
          TreeNode "TypeDataD" [name "D", list [], TreeNode "Nothing" [], list [TreeNode "NormalC" [name "A", list []]]]
        ]
    )

-- | A module with a splice in each position that matters: with and
-- without parentheses, in a quote, in the body of a splice, and in the
-- position of a declaration, with and without the splice syntax.
spliceSource :: Text
spliceSource =
  T.unlines
    [ "module M where",
      "import Data.List (sort)",
      "import Own.Module",
      "x = $(a 1) + f $b [| $(c) |]",
      "$(g 2)",
      "y = $(d $(e))",
      "z = 0 :: $(t)",
      "h"
    ]

parseSpliceSource :: IO Module
parseSpliceSource = do
  let (errors, modu) = parseModule spliceParserConfig spliceSource
  assertEqual "parse errors" [] errors
  pure modu

spliceParserConfig :: ParserConfig
spliceParserConfig = defaultConfig {parserExtensions = [TemplateHaskell]}

-- | The text of a syntax tree with one space between its words. The
-- layout of the pretty-printer is not the subject of these tests.
render :: (Pretty syntax) => syntax -> Text
render = T.unwords . T.words . renderStrict . layoutPretty defaultLayoutOptions . pretty

splicesTest :: IO ()
splicesTest = do
  modu <- parseSpliceSource
  -- The splice in the quote and the splice in the body of a splice do not
  -- run for this module.
  assertEqual
    "the splices, in source order"
    [("expression", "(a 1)"), ("expression", "b"), ("declaration", "(g 2)"), ("expression", "(d $(e))"), ("type", "(t)"), ("declaration", "h")]
    (map kindAndBody (moduleSplices modu))
  signature <- declarationOf "s :: T"
  value <- declarationOf "s = t"
  let replaced =
        replaceModuleSplices
          [ExpressionResult (EVar "p"), ExpressionResult (EVar "q"), DeclarationResult [signature, value], ExpressionResult (EVar "r"), TypeResult (TCon "Int" Unpromoted), DeclarationResult []]
          modu
  assertEqual "no splice is left outside the quote" [] (map kindAndBody (moduleSplices replaced))
  assertEqual
    "an expression and a type have parentheses, declarations take the position of their splice, and the quote keeps its splice"
    "module M where import Data.List (sort) import Own.Module x = (p) + f (q) [| $(c) |] s :: T s = t y = (r) z = 0 :: (Int)"
    (render replaced)
  where
    kindAndBody splice =
      case splice of
        ExpressionSplice body -> ("expression" :: Text, render body)
        TypeSplice body -> ("type", render body)
        PatternSplice body -> ("pattern", render body)
        DeclarationSplice body -> ("declaration", render body)
    declarationOf source =
      case parseModule defaultConfig (T.unlines ["module D where", source]) of
        ([], Module {moduleDecls = [decl]}) -> pure decl
        other -> assertFailure ("expected one declaration, got " <> show other)

-- | A request for the splices of a module of a small package.
demoRequest :: Module -> SpliceRequest
demoRequest modu =
  SpliceRequest
    { spliceRequestPackage = "demo",
      spliceRequestPackageId = "demo-0",
      spliceRequestModule = "M",
      spliceRequestStoreRoot = "store",
      spliceRequestBuildRoot = "build",
      spliceRequestPackageBuildRoot = "build",
      spliceRequestPackageRoot = ".",
      spliceRequestDependencies = [("base", [4, 21, 2, 0])],
      spliceRequestMixins = [],
      spliceRequestPlanConstraints = [],
      spliceRequestPlanPins = [],
      spliceRequestPlanLocals = [],
      spliceRequestExtensions = [],
      spliceRequestLanguage = Nothing,
      spliceRequestPragmas = [EnableExtension TemplateHaskell],
      spliceRequestEnabledExtensions = [TemplateHaskell],
      spliceRequestImports = take 1 (moduleImports modu),
      spliceRequestModuleImports = [],
      spliceRequestPackageFiles = mempty,
      spliceRequestOwnModules = [],
      spliceRequestUnavailableImports = [],
      spliceRequestSplices = moduleSplices modu,
      spliceRequestOwnResults = [],
      spliceRequestSourceFile = "Main.hs",
      spliceRequestSpans = [],
      spliceRequestSource = mkModuleSource spliceParserConfig spliceSource,
      spliceRequestNative = False,
      spliceRequestStagedPackages = Map.empty,
      spliceRequestOnce = \_ action -> action,
      spliceRequestDocs = \_ _ -> pure Nothing,
      spliceRequestAddDependentFile = \_ -> pure ()
    }

-- | A splice that fails after a request gives its own message. Before, the
-- request to add or to give documentation had no case in the function that
-- describes the requests. Thus, the message was an internal error of the
-- compiler.
failedSpliceTest :: IO ()
failedSpliceTest = do
  modu <- parseSpliceSource
  let request = demoRequest modu
      environment =
        SpliceEnvironment
          { spliceEnvironmentRequest = request,
            spliceEnvironmentPackageIds = ("splice-0", "demo-0"),
            spliceEnvironmentPrimPackage = Nothing,
            spliceEnvironmentGhcInternal = const Nothing,
            spliceEnvironmentFacts = \_ _ -> pure (Left "no facts"),
            spliceEnvironmentFixity = \_ -> pure (Right Nothing),
            spliceEnvironmentWarn = \_ -> pure (),
            spliceEnvironmentPutDoc = \_ _ -> pure (),
            spliceEnvironmentGetDoc = \_ -> pure Nothing,
            spliceEnvironmentTempFile = \_ -> pure (Left "no files"),
            spliceEnvironmentForeignSource = \_ _ -> pure (Left "no C compiler"),
            spliceEnvironmentAddDependentFile = \_ -> pure ()
          }
      failAfter made answer = do
        _ <- answer (encodeTree made)
        ioError (userError "the cause")
      messageAfter made = do
        outcome <- try (runSpliceClosure (failAfter made) environment 0 (\_ _ -> Nothing) (\_ _ -> pure Nothing) (\_ -> pure Nothing))
        pure (either ioeGetErrorString (const "no failure") outcome)
      location = TreeNode "ModuleDoc" []
  forM_ [TreeNode "PutDoc" [location, TreeString "text"], TreeNode "GetDoc" [location], TreeNode "AddDependentFile" [TreeString "file"]] $ \made ->
    messageAfter made >>= assertEqual ("the message after " <> show made) "splice 0: the cause"

spliceModuleTest :: IO ()
spliceModuleTest = do
  modu <- parseSpliceSource
  assertEqual
    "one closure for each splice, and the last closure runs the module finalizers"
    "{-# LANGUAGE TemplateHaskell #-} module AihcSplice where import Data.List (sort) import qualified \"aihc-internal\" GHC.Internal.TH.Lib as AihcQuoteLibrary import qualified \"aihc-internal\" GHC.Internal.TH.Syntax as AihcQuoteLibrary import qualified \"aihc-internal\" GHC.Internal.TH.Lift as AihcQuoteLibrary import qualified Data.Maybe as AihcQuoteMaybe import qualified GHC.Err as AihcQuoteError import qualified GHC.Base as AihcQuoteBase import qualified Aihc.TH.Splice aihcSplice0 :: Aihc.TH.Splice.SpliceClosure aihcSplice0 = Aihc.TH.Splice.runExpressionSplice (a 1) aihcSplice1 :: Aihc.TH.Splice.SpliceClosure aihcSplice1 = Aihc.TH.Splice.runExpressionSplice (b) aihcSplice2 :: Aihc.TH.Splice.SpliceClosure aihcSplice2 = Aihc.TH.Splice.runDeclarationsSplice (g 2) aihcSplice3 :: Aihc.TH.Splice.SpliceClosure aihcSplice3 = Aihc.TH.Splice.runExpressionSplice (d $(Aihc.TH.Splice.locatedSplice \"Main.hs\" \"demo-0\" \"M\" 6 9 6 13 ((e)))) aihcSplice4 :: Aihc.TH.Splice.SpliceClosure aihcSplice4 = Aihc.TH.Splice.runTypeSplice (t) aihcSplice5 :: Aihc.TH.Splice.SpliceClosure aihcSplice5 = Aihc.TH.Splice.lastSplice (Aihc.TH.Splice.runDeclarationsSplice (h) )"
    (T.unwords (T.words (spliceModuleText (demoRequest modu))))

name :: Text -> Tree
name occurrence = TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], TreeNode "NameS" []]

variable :: Text -> Tree
variable occurrence = TreeNode "VarE" [name occurrence]

infixTree :: Maybe Tree -> Text -> Maybe Tree -> Tree
infixTree left operator right = TreeNode "InfixE" [optional left, variable operator, optional right]
  where
    optional = maybe (TreeNode "Nothing" []) (\value -> TreeNode "Just" [value])

list :: [Tree] -> Tree
list = foldr (\first rest -> TreeNode "(:)" [first, rest]) (TreeNode "[]" [])

-- | The flat scope of a module @M@ of the package @m-1.0@. The Prelude and
-- @GHC.Types@ export @Int@, @Dep@ exports @g@, and no module exports
-- @hidden@.
flatScope :: FlatScope
flatScope =
  FlatScope
    { flatPackage = PackageId "m-1.0",
      flatModule = "M",
      flatExporters = \global ->
        case globalNameText global of
          "Int" -> ["Prelude", "GHC.Types"]
          "g" -> ["Dep"]
          "C" -> ["Dep"]
          _ -> [],
      flatImplicitPrelude = True,
      flatAllowHidden = False
    }

-- | A module with a declaration @x_1@, the result of a typed splice, and
-- the declarations of a splice for:
--
-- > f :: Int -> Int
-- > f x = g x
--
-- @Int@ and @g@ are bound to their modules, and @x@ is from @newName@.
flatInput :: Text -> IO Module
flatInput global = do
  let (errors, modu) =
        parseModule
          defaultConfig
          ( T.unlines
              [ "module M where",
                "import qualified GHC.Internal.TH.Lib as AihcQuoteLibrary",
                "x_1 = ()",
                "y = AihcQuoteLibrary.typedSpliceResult (e) (r)"
              ]
          )
      bound space package home occurrence = TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], TreeNode "NameG" [TreeNode space [], TreeNode "PkgName" [TreeString package], TreeNode "ModName" [TreeString home]]]
      int = TreeNode "ConT" [bound "TcClsName" "aihc-prim-0.13.0" "GHC.Types" "Int"]
      unique occurrence number = TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], TreeNode "NameU" [TreeInteger number]]
      fresh = unique "x" 5
      tree =
        list
          [ TreeNode "SigD" [name "f", TreeNode "AppT" [TreeNode "AppT" [TreeNode "ArrowT" [], int], int]],
            TreeNode
              "FunD"
              [ name "f",
                list
                  [ TreeNode
                      "Clause"
                      [ list [TreeNode "VarP" [fresh]],
                        TreeNode "NormalB" [TreeNode "AppE" [TreeNode "VarE" [bound "VarName" "dep-1.0" "Dep.Internal" global], TreeNode "VarE" [fresh]]],
                        list []
                      ]
                  ]
              ],
            TreeNode
              "InstanceD"
              [ TreeNode "Nothing" [],
                list [],
                TreeNode "AppT" [TreeNode "ConT" [bound "TcClsName" "dep-1.0" "Dep.Internal" "C"], int],
                list [TreeNode "ValD" [TreeNode "VarP" [bound "VarName" "dep-1.0" "Dep.Internal" "g"], TreeNode "NormalB" [TreeNode "VarE" [name "y"]], list []]]
              ],
            TreeNode
              "FunD"
              [ name "h",
                list
                  [ TreeNode
                      "Clause"
                      [ list [TreeNode "ConP" [bound "DataName" "aihc-prim-0.13.0" "GHC.Tuple" "(,)", list [], list [TreeNode "WildP" [], TreeNode "WildP" []]]],
                        TreeNode "NormalB" [TreeNode "AppE" [TreeNode "VarE" [name "h"], TreeNode "LamCaseE" [list [TreeNode "Match" [TreeNode "WildP" [], TreeNode "NormalB" [TreeNode "VarE" [name "y"]], list []]]]]],
                        list []
                      ]
                  ]
              ],
            TreeNode
              "ClosedTypeFamilyD"
              [ TreeNode "TypeFamilyHead" [unique "F" 6, list [TreeNode "PlainTV" [unique "a#u7" 8, TreeNode "BndrReq" []]], TreeNode "NoSig" [], TreeNode "Nothing" []],
                list [TreeNode "TySynEqn" [TreeNode "Nothing" [], TreeNode "AppT" [TreeNode "ConT" [name "F"], int], int]]
              ]
          ]
  assertEqual "the parse errors" [] errors
  case declarationsFromTree tree of
    Right decls -> pure modu {moduleDecls = moduleDecls modu <> decls}
    Left message -> assertFailure (T.unpack message)

-- | The defects that the test finds: a name of a module that the module
-- does not import has no import, a name from @newName@ gets a name that
-- the module already has, the added import of the Prelude stops the
-- implicit import of the Prelude, the result of a typed splice keeps a
-- function of the quote library of aihc, a method of an instance keeps the
-- text that binds it to its package and its module, a tuple pattern with
-- the name of its constructor gets a form that is not a pattern, the
-- module does not have the extensions of the syntax of the splice, a type
-- family with a unique name gets a different name than its equations, and
-- the text of a name with two unique marks is not legal.
flattenTest :: IO ()
flattenTest = do
  modu <- flatInput "g"
  assertEqual
    "the flat module"
    ( Right
        "{-# LANGUAGE BlockArguments #-} {-# LANGUAGE LambdaCase #-} module M where import Prelude import qualified Dep as Flat.Dep import qualified Prelude as Flat.Prelude x_1 = () y = (r) f :: Flat.Prelude.Int -> Flat.Prelude.Int f x_2 = Flat.Dep.g x_2 instance Flat.Dep.C Flat.Prelude.Int where g = y h ((_, _)) = h \\case _ -> y type family F a_1 where F Flat.Prelude.Int = Flat.Prelude.Int"
    )
    (render <$> flattenModule flatScope modu)

-- | A splice for these declarations, with the text @#u@ and a number for a
-- name from @newName@, below a declaration of the source that uses @left@:
--
-- > left#u1 = ()
-- > update = \x#u2 -> case x#u2 of { C { field = field#u3 } -> C { field = field }; C { field = left } -> left#u1 }
-- > local = \y#u4 -> \y -> (y, y#u4)
-- > instance C K where { method = \ -> \((a : b) : c) -> a }
--
-- The defects that the test finds: a plain name loses the unique binder
-- that captures it, a field name gets the name of a variable, a local
-- variable hides a top-level value, the source does not find a top-level
-- value of a splice, the method of an instance has no import, a lambda has
-- no patterns, the parts of a nested infix pattern move, and a constructor
-- in a type names the type @K@.
flattenCaptureTest :: IO ()
flattenCaptureTest = do
  let (errors, modu) = parseModule defaultConfig "module M (left) where\nsource = left"
      unique occurrence number = TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], TreeNode "NameU" [TreeInteger number]]
      depName space occurrence = TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], TreeNode "NameG" [TreeNode space [], TreeNode "PkgName" [TreeString "dep-1.0"], TreeNode "ModName" [TreeString "Dep.Internal"]]]
      use = TreeNode "VarE" . pure
      var = TreeNode "VarP" . pure
      lambda patterns body = TreeNode "LamE" [list patterns, body]
      pair left right = TreeNode "TupE" [list [TreeNode "Just" [left], TreeNode "Just" [right]]]
      value binder body = TreeNode "ValD" [var binder, TreeNode "NormalB" [body], list []]
      match binder body = TreeNode "Match" [TreeNode "RecP" [name "C", list [TreeNode "(,)" [name "field", var binder]]], TreeNode "NormalB" [body], list []]
      cons left right = TreeNode "InfixP" [left, name ":", right]
      tree =
        list
          [ value (unique "left" 1) (TreeNode "ConE" [name "()"]),
            value (name "update") (lambda [var (unique "x" 2)] (TreeNode "CaseE" [use (unique "x" 2), list [match (unique "field" 3) (TreeNode "RecConE" [name "C", list [TreeNode "(,)" [name "field", variable "field"]]]), match (name "left") (use (unique "left" 1))]])),
            value (name "local") (lambda [var (unique "y" 4)] (lambda [var (name "y")] (pair (variable "y") (use (unique "y" 4))))),
            TreeNode
              "InstanceD"
              [ TreeNode "Nothing" [],
                list [],
                TreeNode "AppT" [TreeNode "ConT" [depName "TcClsName" "C"], TreeNode "ConT" [depName "DataName" "K"]],
                list [value (depName "VarName" "method") (lambda [] (lambda [cons (cons (var (name "a")) (var (name "b"))) (var (name "c"))] (variable "a")))]
              ]
          ]
      scope = flatScope {flatExporters = \global -> [if globalNameText global == "method" then "Dep.Methods" else "Dep"]}
  assertEqual "the parse errors" [] errors
  decls <- either (assertFailure . T.unpack) pure (declarationsFromTree tree)
  assertEqual
    "the flat module"
    ( Right
        "module M (left) where import qualified Dep as Flat.Dep import qualified Dep.Methods as Flat.Dep.Methods source = left left = () update = \\ x_1 -> case x_1 of C {field = field_1} -> C {field = field_1} C {field = left} -> M.left local = \\ y_1 -> \\ y -> (y, y_1) instance Flat.Dep.C 'Flat.Dep.K where method = \\ ((a : b) : c) -> a"
    )
    (render <$> flattenModule scope modu {moduleDecls = moduleDecls modu <> decls})

-- | The source of the module uses @*@ as a kind, and a splice declares a
-- type operator @*@. The defect that the test finds: the flat text reads the
-- operator as the kind @Type@.
flattenStarTest :: IO ()
flattenStarTest = do
  let (errors, modu) = parseModule defaultConfig {parserExtensions = [StarIsType]} "module M where\ntype K = *"
      tree = list [TreeNode "TySynD" [name "*", list [TreeNode "PlainTV" [name "a", TreeNode "BndrReq" []]], TreeNode "VarT" [name "a"]]]
      scope = flatScope {flatExporters = const ["GHC.Types"]}
  assertEqual "the parse errors" [] errors
  decls <- either (assertFailure . T.unpack) pure (declarationsFromTree tree)
  assertEqual
    "the flat module"
    (Right "{-# LANGUAGE NoStarIsType #-} module M where import qualified GHC.Types as Flat.GHC.Types type K = Flat.GHC.Types.Type type (*) a = a")
    (render <$> flattenModule scope (plainStars (PackageId "aihc-prim-0.13.0") modu {moduleDecls = moduleDecls modu <> decls}))

-- | A splice can name the promoted constructors of a list, a unit, and a
-- tuple. The defect that the test finds: the flat text has such a name in
-- parentheses after the tick, as in @'([])@, and this text is not legal.
flattenPromotedTest :: IO ()
flattenPromotedTest = do
  let (errors, modu) = parseModule defaultConfig "module M where"
      constructor space home occurrence = TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], TreeNode "NameG" [TreeNode space [], TreeNode "PkgName" [TreeString "aihc-prim-0.13.0"], TreeNode "ModName" [TreeString home]]]
      arguments =
        [ TreeNode "PromotedT" [constructor "DataName" "GHC.Types" "[]"],
          TreeNode "ConT" [constructor "DataName" "GHC.Tuple" "()"],
          TreeNode "PromotedT" [constructor "DataName" "GHC.Tuple" "(,)"]
        ]
      apply function argument = TreeNode "AppT" [function, argument]
      tree = list [TreeNode "TySynD" [name "A", list [TreeNode "PlainTV" [name "f", TreeNode "BndrReq" []]], foldl apply (TreeNode "VarT" [name "f"]) arguments]]
  assertEqual "the parse errors" [] errors
  decls <- either (assertFailure . T.unpack) pure (declarationsFromTree tree)
  assertEqual
    "the flat module"
    (Right "module M where type A f = f '[] '() '(,)")
    (render <$> flattenModule flatScope modu {moduleDecls = decls})

-- | With 'flatAllowHidden', a name that no module exports comes from the
-- module that defines it. The line of the name gives the same name again.
-- The program aihc-dev reads this line.
flattenHiddenTest :: IO ()
flattenHiddenTest = do
  modu <- flatInput "hidden"
  let scope = flatScope {flatAllowHidden = True}
      hidden = hiddenNames scope modu
      kinds = map HiddenByModule hidden <> map HiddenByPackage hidden
  assertEqual "the lines of the hidden names" ["hidden-name: term dep-1.0 Dep.Internal hidden"] (map (hiddenNameLine . HiddenByModule) hidden)
  assertEqual "the names of the lines" (map Just kinds) (map (parseHiddenNameLine . ("-- " <>) . hiddenNameLine) kinds)
  assertBool "the flat module imports the module of the name" (either (const False) (("import qualified Dep.Internal as Flat.Dep.Internal" `T.isInfixOf`) . render) (flattenModule scope modu))

flattenProblemTest :: IO ()
flattenProblemTest = do
  modu <- flatInput "hidden"
  assertEqual
    "the message"
    (Left ["No module that the module can import exports hidden of the module Dep.Internal of the package dep-1.0."])
    (render <$> flattenModule flatScope modu)
