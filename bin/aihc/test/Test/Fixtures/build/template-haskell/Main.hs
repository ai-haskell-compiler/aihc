{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE PolyKinds, TypeAbstractions, TypeApplications, TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Main (main) where

import Data.Array.Byte (ByteArray)
import qualified Data.Kind as Kind
import qualified GHC.Exts as Exts
import Data.Proxy (Proxy (..))
import Data.Tuple (Solo (..))
import Data.Word (Word8)
import GHC.Generics (datatypeName, from)
import Helper (Couple (..), Describe (..), Loud, Size (..), Tally (..), builtinConstructors, coupleSum, deriveDescribe, deriveLabel, isMode, labelText, loudness, newForms, pathVariable, patternSplices, plusHelper, quoteDescribe, quoteLoud, quoteOverlappable, quoteShowVia, sixtySix, twiceHelper, typedNested, typedOffset, typedParsed, typedSteps, typedWrap, warmType)
import Language.Haskell.TH
import Hidden (hiddenValue)
import Groups (Held (..), groupAnswer, groupNumber, made, madeCount, madeName, sameField, second)
import Lower (Commented, Fam (..), Holder (..), Holds (..), Index (..), Keeper (..), Kinded, Linked (..), Mode (..), Mood (..), Op (..), PolyFam (..), Signed (..), lowerCommented, lowerDocumented, lowerFile)
-- The code outside the splices uses this package, and the splices do not.
-- The C code of the package does not compile for WebAssembly, so the
-- splice builds must not compile the package.
import NativeOnly (nativeAnswer)
-- The code outside the splices uses this package too. The module Gated
-- names its version macro.
import MacroGate (gateSeven)
import Gated (gatedNumber, gatedValue)
import Quasi (quasiLines)
import Forms (importedModules, quoteForms)
import Language.Haskell.TH.Syntax (Lift (..), Name (..), NameFlavour (..), mkNameG_tc, mkNameG_v, pkgString)

-- A quote in a module that also has a do block in an operand of an infix
-- expression. Name resolution runs two times on such a module, and the
-- second time must not see the annotations of the first time.
triple :: Q Exp
triple = [|\x -> (x, 'c', "s")|]

withUnit :: (() -> IO a) -> IO a
withUnit action = action ()

-- The program builds the syntax tree of the quote when it runs.
showTriple :: IO ()
showTriple =
  withUnit $ \_ -> do
    tree <- runQ triple
    print (case tree of LamE [VarP name] (TupE (Just (VarE use) : rest)) | name == use -> LamE [VarP (mkName (nameBase name))] (TupE (Just (VarE (mkName (nameBase use))) : rest)); _ -> tree)

-- A quote in the body of a splice of a quote uses a variable that the
-- outer quote binds.
nested :: Q Exp
nested = [|\y -> $([|y|])|]

-- | A case quote with variables that are not in scope. GHC accepts them,
-- and the syntax tree has unbound variables.
holeCase :: Q Exp
holeCase = [|case _ of { "a" -> missing; _ -> 'c' }|]

-- | A quote with a constructor that is not in scope. GHC accepts it, and
-- the syntax tree has an unbound variable.
holeConstructor :: Q Exp
holeConstructor = [|Missing|]

-- | A type operator of this module.
type a :+ b = Either a b

infixr 5 :+

-- | A type quote with a type operator. GHC gives an application of the
-- operator.
operatorQuote :: Q Type
operatorQuote = [t|Int :+ Bool :+ Char|]

-- | Whether the tree of 'operatorQuote' has the expected form.
operatorQuoteForm :: Type -> Bool
operatorQuoteForm ty =
  case ty of
    AppT (AppT (ConT plus) (ConT int)) (AppT (AppT (ConT plus') (ConT bool)) (ConT char)) ->
      plus == ''(:+) && plus' == ''(:+) && int == ''Int && bool == ''Bool && char == ''Char
    _ -> False

-- | A type quote with a forall, a context, and a type variable that the
-- forall binds. The names of the tree are the names of the program.
forallQuote :: Q Type
forallQuote = [t|forall a. Show a => Maybe a -> [a]|]

-- | A type quote with a kind signature. The program does not run it, but
-- the module must compile.
kindQuote :: Q Type
kindQuote = [t|Maybe (Int :: Kind.Type)|]

-- | A type quote with a data constructor with no tick. With DataKinds, the
-- constructor is promoted.
promotedQuote :: Q Type
promotedQuote = [t|Proxy True|]

-- | Whether the tree of 'promotedQuote' has the expected form.
promotedQuoteForm :: Type -> Bool
promotedQuoteForm ty =
  case ty of
    AppT (ConT proxy) (PromotedT true) -> proxy == ''Proxy && true == 'True
    _ -> False

-- | A type quote with type splices. The tree has the type of each splice.
spliceQuote :: Q Type
spliceQuote = [t|Either $(conT ''Int) $([t|Bool|])|]

-- | Whether the tree of 'spliceQuote' has the expected form.
spliceQuoteForm :: Type -> Bool
spliceQuoteForm ty =
  case ty of
    AppT (AppT (ConT either') (ConT int)) (ConT bool) -> either' == ''Either && int == ''Int && bool == ''Bool
    _ -> False

-- | A type splice gives a promoted list.
promotedList :: Proxy $(pure (AppT (AppT PromotedConsT (ConT ''Int)) PromotedNilT))
promotedList = Proxy

-- | A type splice gives a promoted constructor of a module that this module
-- does not import.
warmProxy :: $(warmType)
warmProxy = Proxy

-- | Whether the tree of 'forallQuote' has the expected form.
forallQuoteForm :: Type -> Bool
forallQuoteForm ty =
  case ty of
    ForallT [PlainTV binder SpecifiedSpec] [AppT (ConT showClass) (VarT inContext)] (AppT (AppT ArrowT (AppT (ConT maybeType) (VarT argument))) (AppT ListT (VarT element))) ->
      showClass == ''Show && maybeType == ''Maybe && all (== binder) [inContext, argument, element]
    _ -> False

-- A declaration splice gives a signature and a function. The function has
-- a local declaration.
$( pure
     [ SigD (mkName "twice") (AppT (AppT ArrowT (ConT (mkName "Int"))) (ConT (mkName "Int"))),
       FunD
         (mkName "twice")
         [ Clause
             [VarP (mkName "x")]
             (NormalB (InfixE (Just (VarE (mkName "x"))) (VarE (mkName "+")) (Just (VarE (mkName "same")))))
             [ValD (VarP (mkName "same")) (NormalB (VarE (mkName "x"))) []]
         ]
     ]
 )

-- A declaration splice with name quotes. Each name keeps its package and
-- its module.
$( pure
     [ SigD (mkName "minus") (AppT (AppT ArrowT (ConT ''Int)) (ConT ''Int)),
       ValD (VarP (mkName "minus")) (NormalB (VarE 'negate)) []
     ]
 )

-- A declaration splice without the splice syntax, with no declarations.
pure []

-- A type splice gives the type of a signature. The module does not type
-- check when the splice does not run.
answer :: $(conT ''Int)
answer = 42

-- A type of this module, above a declaration splice.
data Shape = Circle Int | Square Int Int
  deriving (Show)

-- | A value of this module that the module does not export.
secret :: Int
secret = 41

-- | A quote in a splice names the argument, which has the name of a
-- top-level value. The name keeps the meaning that it has at the splice.
localSecret :: Int -> Int
localSecret secret = $([|secret|])

-- | The same for an argument with the name of an imported function.
localId :: Int -> Int
localId id = $([|id|])

-- A declaration splice reads the facts of a type of its own module with
-- reify, and makes declarations that use the type and its constructors.
$( do
     TyConI (DataD _ _ _ _ constructors _) <- reify ''Shape
     let names = [nameBase name | NormalC name _ <- constructors]
     pure
       [ SigD (mkName "shapeNames") (AppT ListT (ConT ''String)),
         ValD (VarP (mkName "shapeNames")) (NormalB (ListE (map (LitE . StringL) names))) [],
         SigD (mkName "firstShape") (ConT ''Shape),
         ValD (VarP (mkName "firstShape")) (NormalB (AppE (ConE 'Circle) (LitE (IntegerL 3)))) []
       ]
 )

-- A type of this module, with an instance that a splice makes.
data Box a = Box a | Pair a a
  deriving (Eq, Show)

-- A declaration splice makes an instance of a class that the program does
-- not import, and a function of the module of the class. The splice names
-- them with their package and their module, as a derived instance of a
-- library does. ByteArray is in the package of the class, base.
$( do
     let classes make occurrence =
           case ''ByteArray of
             Name _ (NameG _ package _) -> make (pkgString package) "Data.Functor.Classes" occurrence
             _ -> error "The name ByteArray has no package."
     f <- newName "f"
     x <- newName "x"
     y <- newName "y"
     a <- newName "a"
     b <- newName "b"
     let call function first second = AppE (AppE (VarE function) (VarE first)) (VarE second)
         box = AppT (ConT ''Box) (ConT ''Int)
     pure
       [ InstanceD
           Nothing
           []
           (AppT (ConT (classes mkNameG_tc "Eq1")) (ConT ''Box))
           [ FunD
               (classes mkNameG_v "liftEq")
               [ Clause [VarP f, ConP 'Box [] [VarP x], ConP 'Box [] [VarP y]] (NormalB (call f x y)) [],
                 Clause
                   [VarP f, ConP 'Pair [] [VarP x, VarP a], ConP 'Pair [] [VarP y, VarP b]]
                   (GuardedB [(NormalG (call f x y), call f a b), (NormalG (VarE 'otherwise), ConE 'False)])
                   [],
                 Clause [WildP, WildP, WildP] (NormalB (ConE 'False)) []
               ]
           ],
         SigD (mkName "sameBox") (AppT (AppT ArrowT box) (AppT (AppT ArrowT box) (ConT ''Bool))),
         ValD (VarP (mkName "sameBox")) (NormalB (VarE (classes mkNameG_v "eq1"))) []
       ]
 )

-- A function of a different module of the program derives instances for
-- a type of this module and for a type of a different module.
-- | A data type with a phantom parameter and a representational one.
data Tagged tag value = Tagged value

-- | A constructor with a strict field, a lazy field, and an unpacked field.
data Fields = Fields !(Maybe Int) Bool {-# UNPACK #-} !Point

data Point = Point !Int !Int

-- | An infix constructor with a fixity declaration.
data Joined = Int :+: Int

infixr 6 :+:

$(deriveDescribe ''Shape)

$(deriveDescribe ''Mode)

-- A splice makes an instance of a class of a module of the program that
-- this module does not import.
$(deriveLabel ''Shape)

data Colour = Red

$(quoteDescribe ''Colour)

newtype Weight = Weight Int

$(quoteShowVia [t|Int|] [t|Weight|])

-- A declaration quote in a splice body, with a signature and a value.
$( [d|
     quotedNumber :: Int
     quotedNumber = 6 * 7
     |]
 )

$( do
     signature <- [t|Int -> (Int, String)|]
     pure
       [ SigD (mkName "pairWithText") signature,
         FunD (mkName "pairWithText") [Clause [VarP (mkName "n")] (NormalB (TupE [Just (VarE (mkName "n")), Just (AppE (VarE 'show) (VarE (mkName "n")))])) []]
       ]
 )

newtype Wrapped a = Wrapped a

-- A declaration splice makes an instance with a type variable from
-- newName in the head and a type variable from mkName in a method. As in
-- GHC, the binder in the head captures the variable of the same
-- occurrence name, as the instances of the package store need.
$( do
     a <- newName "a"
     let x = mkName "x"
     pure
       [ InstanceD
           Nothing
           [AppT (ConT ''Show) (VarT a)]
           (AppT (ConT ''Show) (AppT (ConT ''Wrapped) (VarT a)))
           [FunD 'show [Clause [ConP 'Wrapped [] [VarP x]] (NormalB (AppE (VarE 'show) (SigE (VarE x) (VarT (mkName "a"))))) []]]
       ]
 )

$(quoteOverlappable [t|Weight|])
$(fmap pure (funD_doc (mkName "documented") [clause [] (normalB [|7 :: Int|]) []] (Just "A documented value.") []))
$(quoteLoud ''Weight)

main :: IO ()
main = do
  -- Splices that build the syntax tree with functions.
  print ($(litE (integerL 42)) :: Int)
  print ($(appE (varE (mkName "negate")) (litE (integerL 7))) + 1 :: Int)
  putStrLn $(litE (stringL (concat (replicate 3 "ab"))))
  -- Splices that build the syntax tree with quotes.
  print ($([|length "abc" + 1|]) :: Int)
  -- The quote lifts the value of a variable from outside the quote.
  print ($(let n = 5 :: Int in [|n * 2|]) :: Int)
  print ($([|\x -> x + 1|]) (41 :: Int))
  -- A local binder around the splice binds the name of the quote, as in
  -- GHC.
  let length = const (0 :: Int) in print ($([|length "abcd"|]) :: Int)
  print $([|(if True then 'a' else 'b', [length "x", 2])|])
  print (twice 21)
  print (minus 5)
  -- The program makes the names of name quotes when it runs.
  putStrLn (nameBase 'negate ++ " " ++ nameBase ''Maybe)
  -- A splice makes a unique name, and a splice recovers from a failure.
  print ($(do x <- newName "x"; lamE [varP x] (varE x)) (7 :: Int))
  print ($(recover (litE (integerL 1)) (fail "no")) :: Int)
  -- A splice reads the facts of imported names with reify: a data type, a
  -- data constructor, and a type synonym. The fields of the constructors
  -- use the type variables of the data type.
  putStrLn
    $( do
         TyConI (DataD _ _ binders _ constructors _) <- reify ''Either
         DataConI _ _ parent <- reify 'Just
         TyConI (TySynD _ [] (AppT ListT (ConT element))) <- reify ''String
         let describe constructor =
               case constructor of
                 NormalC name fields -> nameBase name ++ "/" ++ show (length fields)
                 _ -> "?"
             variables = [name | KindedTV name _ _ <- binders]
             fieldVariables = [name | NormalC _ [(_, VarT name)] <- constructors]
         litE (stringL (unwords ([show (length binders)] ++ map describe constructors ++ [show (fieldVariables == variables), nameBase parent, nameBase element])))
     )
  -- The declarations of this module above it, and the results of the
  -- splice above, are in the declaration group before this splice.
  print shapeNames
  print firstShape
  print ($(do TyConI (DataD _ _ _ _ constructors _) <- reify ''Shape; litE (integerL (fromIntegral (length constructors)))) :: Int)
  print (sameBox (Pair 1 2) (Pair 1 2), sameBox (Box 1) (Pair 1 1), sameBox (Pair 1 2) (Pair 1 3))
  showTriple
  runQ nested >>= \tree -> print (case tree of LamE [VarP name] (VarE use) | name == use -> LamE [VarP (mkName (nameBase name))] (VarE (mkName (nameBase use))); _ -> tree)
  runQ holeCase >>= print
  runQ holeConstructor >>= print
  -- A splice uses a function of a different module of the program.
  print $(plusHelper 1)
  putStrLn (describe (Circle 1))
  putStrLn (describe Fast)
  -- A name from reify and a name quote of the same type are equal, in a
  -- splice of this module and in a function of a different module.
  print $(do TyConI (DataD _ name _ _ _ _) <- reify ''Shape; if name == ''Shape then [|True|] else [|False|])
  print $(isMode ''Mode)
  -- A splice reads the roles of a type of this module and of an
  -- imported type.
  putStrLn $(do local <- reifyRoles ''Tagged; imported <- reifyRoles ''Maybe; litE (stringL (show (local, imported))))
  -- A splice reads the decided strictness of the fields of a constructor
  -- of this module and of an imported constructor.
  putStrLn $(do local <- reifyConStrictness 'Fields; imported <- reifyConStrictness 'Just; litE (stringL (show (local, imported))))
  -- A splice reads the fixity of a constructor of this module, of an
  -- imported operator, and of a name with no fixity declaration.
  putStrLn $(do local <- reifyFixity '(:+:); imported <- reifyFixity '(++); none <- reifyFixity 'id; litE (stringL (show (local, imported, none))))
  -- A splice reads the facts of the unit type, a tuple type, and the list
  -- type. The name quote of a tuple type is the name that the library gives.
  putStrLn $(do TyConI (DataD _ _ unit _ _ _) <- reify ''(); TyConI (DataD _ _ pair _ _ _) <- reify ''(,); TyConI (DataD _ _ _ _ list _) <- reify ''[]; litE (stringL (show (length unit, length pair, length list, ''(,) == tupleTypeName 2))))
  -- The name quote of the function type is the name that GHC gives. A
  -- splice result with that name is the function type.
  print ($(sigE [|negate|] (appT (appT (conT ''(->)) [t|Int|]) [t|Int|])) 5, show ''(->))
  -- A type quote in a splice gives the type of a signature.
  print (pairWithText 4)
  runQ forallQuote >>= print . forallQuoteForm
  runQ promotedQuote >>= print . promotedQuoteForm
  runQ operatorQuote >>= print . operatorQuoteForm
  runQ spliceQuote >>= print . spliceQuoteForm
  -- An expression quote with a type signature. The signature has a type
  -- splice.
  print $([|minBound :: $(conT ''Int)|])
  print promotedList
  print warmProxy
  putStrLn (labelText (Square 1 2))
  -- A quote in a splice body names a value and a constructor of this
  -- module that the module does not export, and a constructor in a
  -- pattern.
  print ($([|secret + 1|]) :: Int)
  print $([|Circle 7|])
  print ($([|\(Circle radius) -> radius|]) (Circle 9))
  -- A variable that the splice body binds stays local in the quote: the
  -- quote lifts its value, and the top-level value with the same name is
  -- not used.
  print ($(let secret = 1 :: Int in [|secret|]) :: Int)
  -- A quote with a tuple pattern.
  print ($([|\(left, right) -> left + right|]) (2, 3 :: Int))
  print (localSecret 1)
  print (localId 2)
  -- A splice lifts a syntax tree of Template Haskell. The program gets
  -- the same tree.
  print $(lift (LamE [VarP (mkName "z")] (TupE [Just (AppE (VarE (mkName "f")) (LitE (StringL "s"))), Nothing])))
  -- The reify of a class gives the instances that the module can see.
  putStrLn
    $( do
         ClassI _ instances <- reify ''Lift
         let heads = [name | InstanceD _ _ (AppT _ (ConT name)) _ <- instances]
         litE (stringL (show (''Exp `elem` heads, ''Bool `elem` heads)))
     )
  -- A splice reads its source location. The start is the position of the
  -- dollar sign. The directory of the file depends on the build, so the
  -- program only shows the file name.
  putStrLn $(do loc <- location; litE (stringL (unwords [reverse (takeWhile (/= '/') (reverse (loc_filename loc))), loc_module loc, show (loc_start loc), show (loc_end loc)])))
  -- A splice in the body of a splice gets its location in this module, as
  -- with GHC. The compiler runs it when it builds the splice module.
  putStrLn $(litE (stringL $(do loc <- location; litE (stringL (unwords [loc_module loc, show (loc_start loc), show (loc_end loc)])))))
  -- A splice gets the documentation that a splice of "Lower" added.
  putStrLn $(getDoc (DeclDoc 'lowerDocumented) >>= litE . stringL . show)
  -- A splice reads the facts of an imported data family and of a
  -- constructor of its instance. The parent of the constructor is the
  -- family, and the family gives its instance.
  putStrLn $(do DataConI _ _ parent <- reify 'FamInt; FamilyI (DataFamilyD _ binders _) instances <- reify ''Fam; litE (stringL (show (parent == ''Fam, length binders, [(nameBase name, length fields) | DataInstD _ _ _ _ constructors _ <- instances, NormalC name fields <- constructors]))))
  -- The instance of a poly-kinded data family gives the kind of an
  -- argument at a poly-kinded parameter, as GHC gives it.
  putStrLn $(do FamilyI _ [DataInstD _ _ (AppT _ argument) _ _ _] <- reify ''PolyFam; litE (stringL (case argument of SigT (VarT _) StarT -> "kinded"; _ -> show argument)))
  -- A quote of a different module names a function that its module does
  -- not export.
  print ($twiceHelper (21 :: Int))
  -- A quote with a record construction and a record update.
  let size = $([|(Size {width = 1, height = 2}) {height = 5}|])
  print (width size, height size)
  print ($(litE (stringL lowerFile)) == lowerFile)
  -- A splice gets the facts of a name from mkName in the scope of the
  -- splice: a type, a function, and a data constructor of the module.
  print $(do TyConI (DataD _ _ _ _ constructors _) <- reify (mkName "Shape"); VarI _ _ _ <- reify (mkName "answer"); DataConI _ _ parent <- reify (mkName "Circle"); tupE [litE (integerL (fromIntegral (length constructors))), if parent == ''Shape then [|True|] else [|False|]])
  -- A splice lifts a byte array, as the derived instance of a type with a
  -- byte array field does. The program gets the same bytes.
  print (Exts.toList ($(lift (Exts.fromList [1, 2, 255] :: ByteArray)) :: ByteArray))
  -- A splice finds names in its scope: a type and a data constructor of
  -- the module, a name with a module qualifier, and a name that is not in
  -- scope.
  putStrLn $(do Just shape <- lookupTypeName "Shape"; Just circle <- lookupValueName "Circle"; qualified <- lookupValueName "Exts.toList"; missing <- lookupValueName "noSuchName"; litE (stringL (show (shape == ''Shape, circle == 'Circle, qualified /= Nothing, missing))))
  -- A splice lifts constructors of base types. The names of the
  -- constructors are the names in these libraries.
  print ($(lift (Nothing :: Maybe Int, Just 'j', Left 3 :: Either Int Bool)) :: (Maybe Int, Maybe Char, Either Int Bool))
  mapM_ putStrLn quasiLines
  -- Typed splices of typed quotes.
  print ($$(typedSteps 3) 5, $$(typedOffset 41), $$(typedParsed "four" :: Code Q Int))
  -- The result of a typed splice has the type of the body of the splice.
  -- Without that type, the result has the type Integer, and gives 256.
  print (toInteger ($$typedWrap 255))
  putStrLn (describe Red)
  print quotedNumber
  print (Weight 8)
  -- A quote with a do expression, a let statement, and a let expression.
  $( [|
       do
         number <- pure (2 :: Int)
         let twice = number * 2
         print (let more = 1 in twice + more)
       |]
   )
  -- A pattern quote. The variable of the pattern binds the variable of a
  -- different quote.
  putStrLn ($(lamE [[p|(Just letter, _)|]] [|[letter]|]) (Just 'p', True))
  putStrLn $pathVariable
  -- A function of a package that only the code outside the splices uses.
  print nativeAnswer
  -- A splice uses a module that hides an import behind the version macro
  -- of a package. The splices do not import that package, but the splice
  -- package must keep it. Without it, the macro is not defined, and the
  -- hidden import becomes active.
  print $(lift gatedValue)
  print gateSeven
  -- A quote with a visible type application. The type argument selects
  -- the instance.
  print $([|maxBound @Word8|])
  -- A chain of UInfixE that nests on the right. The nesting has no
  -- meaning, so the operators get their fixity: (1 - 2) - 3.
  print ($(pure (UInfixE (LitE (IntegerL 1)) (VarE '(-)) (UInfixE (LitE (IntegerL 2)) (VarE '(-)) (LitE (IntegerL 3))))) :: Integer)
  -- The extensions of the module. The pragmas turn on TypeApplications and
  -- TemplateHaskell. No pragma turns on OverloadedStrings.
  print $(do
            typeApplications <- isExtEnabled TypeApplications
            overloadedStrings <- isExtEnabled OverloadedStrings
            enabled <- extsEnabled
            lift (typeApplications, overloadedStrings, TemplateHaskell `elem` enabled))
  -- The module has no documentation, so the splice finds none.
  putStrLn $(getDoc ModuleDoc >>= lift . maybe "none" id)
  -- The declarations of a declaration quote with a data declaration and a
  -- newtype declaration.
  print (coupleSum (Couple 2 3), Tally 4, coupleLeft (Couple 'a' 'b'))
  -- The reify of a GADT constructor gives the result type that the
  -- declaration writes, Op s s, with no equality in the context, as GHC
  -- does. Template Haskell code reads the indices from the result type.
  putStrLn $(do
               DataConI _ constructorType _ <- reify 'Get
               let (context, result) = case constructorType of
                     ForallT _ predicates body -> (predicates, body)
                     body -> ([], body)
               case result of
                 AppT (AppT _ first) second -> lift (show (first == second, length context))
                 _ -> fail "Get has an unknown result type")
  -- A declaration from funD_doc, which adds its documentation with
  -- addModFinalizer.
  print documented
  -- A splice finds a local variable around it with lookupValueName, as
  -- the quasi-quoter of neat-interpolation does. The argument of a method
  -- of an instance is also such a variable.
  print (localLookup (methodLookup 5))
  -- The reify of an imported class gives the instances that the
  -- declarations above the splice derive, as GHC does.
  putStrLn $(do ClassI _ instances <- reify ''Show; lift (show (or [name == ''Shape | InstanceD _ _ (AppT _ (ConT name)) _ <- instances])))
  -- The reify of a primitive type gives a primitive type constructor.
  putStrLn $(do info <- reify ''Exts.Int#; lift (case info of PrimTyConI _ arity unlifted -> show (arity, unlifted); _ -> "not primitive"))
  -- The types of Template Haskell have Generic instances, as in GHC.
  putStrLn (datatypeName (from (mkName "x")))
  putStrLn (show (Wrapped 'w'))
  -- A boxed tuple with one element is a Solo, as in GHC. This is true for
  -- an expression, a pattern, and a type. The package OneTuple uses this.
  print ($(sigE (lamE [tupP [varP (mkName "v")]] (tupE [[|v + 1|]])) (appT (appT arrowT (appT (tupleT 1) [t|Int|])) (appT (tupleT 1) [t|Int|]))) (MkSolo 4))
  -- A quote with pattern splices.
  print $(patternSplices True)
  -- The package of a name of the program: from a name quote, from reify,
  -- and from a quote of a different module of the program. A splice can
  -- keep such a name in the code that it makes, as deriveLift does.
  print $(do
            TyConI (DataD _ _ _ _ [RecC constructor _] _) <- reify ''Size
            InfixE (Just (VarE helper)) _ _ <- plusHelper 1
            lift (map namePackage ['Size, constructor, helper]))
  -- A splice in the body of a splice. The name quote in the body of the
  -- inner splice gives the package id of the program. The outer splice
  -- runs in a splice package with a copy of "Helper", so the name in the
  -- result of the inner splice must resolve to that copy.
  print ($($(varE 'sixtySix)) :: Int)
  -- A splice in the body of a splice sees the instances of the modules of
  -- the package that the module imports, as in GHC. No splice body names
  -- a name of "Hidden", but the inner splice finds the instance of
  -- "Hidden".
  print hiddenValue
  print ($(lift ($(do instances <- reifyInstances ''Show [VarT (mkName "a")]; lift [nameBase name | InstanceD _ _ (AppT _ (ConT name)) _ <- instances, nameBase name == "Hidden"]) :: [String])) :: [String])
  -- A quote with the forms of 'newForms'.
  print (map $(newForms) [1, 3, 20, 200])
  putStrLn (describe (Weight 1))
  -- 'reifyInstances' with an instance of this module, an imported
  -- instance, a type variable, a type with no instance, and a boxed tuple
  -- with one element, which is the type @Solo@.
  print
    $( do
         local <- isInstance ''Describe [ConT ''Weight]
         imported <- isInstance ''Show [AppT ListT (ConT ''Int)]
         variable <- reifyInstances ''Show [AppT (ConT ''Maybe) (VarT (mkName "a"))]
         missing <- isInstance ''Describe [ConT ''Bool]
         solo <- isInstance ''Show [AppT (TupleT 1) (ConT ''Int)]
         lift (local, imported, length variable, missing, solo)
     )
  -- Name quotes of the built-in data constructors.
  print $(builtinConstructors)
  print ($(conE '[]) :: [Bool], $(conE '(,,)) 'x' () "y")
  print (loudness (Weight 1))
  -- The reify of a data type gives each constructor in GADT syntax as a
  -- GADT constructor, as GHC does. The result type has the index.
  putStrLn $(do
               TyConI (DataD _ _ _ _ constructors _) <- reify ''Index
               let index result = case result of
                     AppT (ConT _) (ConT name) -> nameBase name
                     AppT (ConT _) (VarT _) -> "variable"
                     _ -> "other"
                   form constructor = case constructor of
                     GadtC [name] [] result -> nameBase name <> " " <> index result
                     ForallC [_] [] (GadtC [name] [] result) -> "forall " <> nameBase name <> " " <> index result
                     _ -> "other"
               lift (unwords (map form constructors)))
  -- A local binder from newName captures a use from mkName with the same
  -- occurrence name, as in GHC. The package persistent copies record
  -- fields in this way. Without the capture, the use names Prelude.fst.
  print ($(do v <- newName "fst"; lamE [varP v] (varE (mkName "fst"))) (5 :: Int))
  -- A declaration quote gives GADT constructors as GHC does: a plain
  -- constructor, a constructor with a forall and a context, and a record.
  -- The variables that a signature binds implicitly are not in the result.
  putStrLn $(do
               [DataD _ _ _ _ constructors _] <-
                 [d|
                   data Gadt a where
                     GadtPlain :: a -> Int -> Gadt Int
                     GadtShown :: forall b. (Show b) => b -> Gadt String
                     GadtRecord :: {gadtFlag :: Bool} -> Gadt Bool
                   |]
               let form constructor = case constructor of
                     GadtC [name] fields _ -> "plain " <> nameBase name <> " " <> show (length fields)
                     ForallC [PlainTV _ SpecifiedSpec] [_] (GadtC [name] [_] _) -> "forall " <> nameBase name
                     RecGadtC [name] [(field, _, ConT _)] _ -> "record " <> nameBase name <> " " <> nameBase field
                     _ -> "other"
               lift (unwords (map form constructors)))
  -- Each signature of a quote binds its own type variable. The package
  -- singletons-th takes two equal names for one variable.
  print $(do
            [SigD _ (AppT _ (VarT first)), SigD _ (AppT _ (VarT second))] <-
              [d|
                signedFirst :: Maybe a
                signedSecond :: Maybe a
                |]
            lift (nameBase first == nameBase second && first /= second))
  -- A declaration quote gives a data family, and data instances and
  -- newtype instances at the top level and in an instance.
  putStrLn $(do
               decls <-
                 [d|
                   data family QuotedFam a
                   data instance Fam Bool = FamBool Int | FamFlag {famFlag :: Bool} deriving (Show)
                   newtype instance Fam Char = FamChar Char
                   data instance Fam Double where
                     FamDouble :: Fam Double
                   instance Holder Int where
                     data Held Int = HeldInt
                   |]
               let form decl = case decl of
                     DataFamilyD family [PlainTV _ BndrReq] Nothing -> "family " <> nameBase family
                     DataInstD [] Nothing (AppT (ConT family) (ConT _)) Nothing [NormalC name [_], RecC _ [_]] [DerivClause Nothing [ConT _]] -> "data " <> nameBase family <> " " <> nameBase name
                     NewtypeInstD [] Nothing (AppT (ConT family) (ConT _)) Nothing (NormalC name [_]) [] -> "newtype " <> nameBase family <> " " <> nameBase name
                     DataInstD [] Nothing (AppT (ConT family) (ConT _)) Nothing [GadtC [name] [] _] [] -> "gadt " <> nameBase family <> " " <> nameBase name
                     InstanceD Nothing [] _ [DataInstD [] Nothing (AppT (ConT family) (ConT _)) Nothing [NormalC name []] []] -> "instance " <> nameBase family <> " " <> nameBase name
                     _ -> "other"
               lift (unwords (map form decls)))
  -- A declaration quote gives an associated type instance, a type
  -- instance, inline pragmas in an instance and at the top level, a
  -- fixity declaration, and a class, as GHC does. The class and the
  -- family are in this module. The splice module does not have them,
  -- thus the quote must name them as this module does.
  putStrLn $(do
               decls <-
                 [d|
                   instance Stacked Int where
                     type Stack Int = Bool
                     stacked _ = 1
                     {-# INLINE stacked #-}
                   type instance Loose Bool = Int
                   quotedInline :: Int
                   quotedInline = 1
                   {-# NOINLINE [~2] quotedInline #-}
                   infixr 5 `quotedInline`
                   class QuotedClass a where
                     quotedMethod :: a -> Bool
                     quotedMethod _ = True
                     {-# INLINE quotedMethod #-}
                     infixl `quotedMethod`
                   |]
               let form decl = case decl of
                     InstanceD Nothing [] _ [TySynInstD (TySynEqn Nothing (AppT (ConT family) (ConT _)) (ConT _)), FunD method [_], PragmaD (InlineP inlined Inline FunLike AllPhases)] ->
                       unwords ["instance", nameBase family, nameBase method, nameBase inlined]
                     TySynInstD (TySynEqn Nothing (AppT (ConT family) (ConT _)) (ConT _)) -> "family " <> nameBase family
                     PragmaD (InlineP name NoInline FunLike (BeforePhase 2)) -> "pragma " <> nameBase name
                     InfixD (Fixity 5 InfixR) NoNamespaceSpecifier name -> "fixity " <> nameBase name
                     ClassD [] name [PlainTV _ BndrReq] [] [SigD _ _, FunD _ [_], PragmaD (InlineP _ Inline FunLike AllPhases), InfixD (Fixity 9 InfixL) NoNamespaceSpecifier _] -> "class " <> nameBase name
                     SigD _ _ -> "signature"
                     ValD _ _ _ -> "value"
                     _ -> "other"
               lift (unwords (map form decls)))
  -- A default method of a quoted class uses the fixity that the class
  -- gives a method. It also keeps a value that the splice binds around
  -- the quote, as GHC does.
  putStrLn $(do
               let captured = 7 :: Int
               [ClassD _ _ _ _ items] <-
                 [d|
                   class Chained a where
                     (%%) :: a -> a -> a
                     infixr 5 %%
                     chained :: a -> a
                     chained x = x %% x %% x
                     kept :: a -> Int
                     kept y = captured
                   |]
               let form item = case item of
                     FunD _ [Clause _ (NormalB (InfixE (Just (VarE _)) (VarE _) (Just (InfixE {})))) []] -> "right"
                     FunD _ [Clause _ (NormalB (InfixE (Just (InfixE {})) (VarE _) (Just (VarE _)))) []] -> "left"
                     FunD _ [Clause _ (NormalB (LitE (IntegerL 7))) []] -> "kept"
                     FunD _ [Clause _ (NormalB (VarE name)) []] -> "free " <> nameBase name
                     SigD {} -> "signature"
                     InfixD {} -> "fixity"
                     _ -> "other"
               lift (unwords (map form items)))
  -- A declaration quote gives one FunD with all the equations of a
  -- function: at the top level, in a where clause, in a class, and in an
  -- instance. The library th-desugar keeps only the last FunD of a name.
  putStrLn $(do
               decls <-
                 [d|
                   quotedSum :: [Int] -> Int
                   quotedSum = go
                     where
                       go [] = 0
                       go (n : rest) = n + go rest

                   quotedEmpty [] = True
                   quotedEmpty (_ : _) = False

                   class QuotedSized a where
                     quotedSize :: [a] -> Int
                     quotedSize [] = 0
                     quotedSize (_ : rest) = quotedSize rest

                   instance Stacked Bool where
                     stacked True = 1
                     stacked False = 0
                   |]
               let form decl = case decl of
                     FunD name clauses -> (nameBase name <> " " <> show (length clauses)) : concat [concatMap form locals | Clause _ _ locals <- clauses]
                     ValD _ _ locals -> concatMap form locals
                     ClassD _ _ _ _ items -> concatMap form items
                     InstanceD _ _ _ items -> concatMap form items
                     _ -> []
               lift (unwords (concatMap form decls)))
  -- The binding of a method with no argument has the name of the signature
  -- of the method. The library singletons-th looks for that signature.
  putStrLn $(do
               decls <-
                 [d|
                   class QuotedJoin a where
                     quotedJoin :: a -> a -> a
                     quotedJoin = const

                   instance QuotedJoin Bool where
                     quotedJoin = (&&)
                   |]
               let methods decl = case decl of
                     ClassD _ _ _ _ items -> items
                     InstanceD _ _ _ items -> items
                     _ -> []
                   bound = [name | ValD (VarP name) _ _ <- concatMap methods decls]
               lift ("methods " <> unwords (map show bound)))
  -- The reify of a class gives each method signature with no class
  -- variables and no class constraint, as GHC does. The deriveVia of
  -- deriving-compat uses these signatures in instances. The reify of a
  -- method gives the class variable and the class constraint one time.
  putStrLn $(do
               ClassI (ClassD _ _ _ _ declarations) _ <- reify ''Eq
               ClassOpI _ methodType _ <- reify '(==)
               let shape ty = case ty of
                     ForallT binders context _ -> show (length binders, length context)
                     _ -> "plain"
               lift (unwords ([shape signature | SigD name signature <- declarations, name == '(==)] <> [shape methodType])))
  -- The binder of a forall in a type quote has a name from newName, as in
  -- GHC. Thus it does not capture a variable with the same occurrence
  -- name in a reified signature that a splice puts the result into.
  putStrLn $(do ForallT [PlainTV binder _] _ _ <- [t|forall a. a|]; lift (show (nameBase binder, binder == mkName "a")))
  -- The reify of a class gives its associated families, as GHC does. The
  -- parameter of the family has the name of the class variable. The
  -- deriveVia of deriving-compat uses this name in a family instance.
  putStrLn $(do
               ClassI (ClassD _ _ [KindedTV classVariable _ _] _ declarations) _ <- reify ''Keeper
               lift (show [(nameBase family, map (\(KindedTV variable _ _) -> variable == classVariable) familyBinders) | OpenTypeFamilyD (TypeFamilyHead family familyBinders _ _) <- declarations]))
  -- The kinds of an associated family have the name of the class variable,
  -- in the reify of the class and in the reify of the family. The
  -- instances of singletons-th substitute for this name.
  putStrLn $(do
               ClassI (ClassD _ _ [KindedTV classVariable _ _] _ [OpenTypeFamilyD inClass]) _ <- reify ''Linked
               FamilyI (OpenTypeFamilyD alone) _ <- reify ''Link
               let kindsOf (TypeFamilyHead _ binders (KindSig result) _) = result : [kind | KindedTV _ _ kind <- binders]
                   kindsOf _ = []
               lift (show (map (map (== VarT classVariable) . kindsOf) [inClass, alone])))
  -- A quote gives kinds as GHC does: a result kind with a star, a
  -- parameter with a kind, an invisible parameter, a visible forall, a
  -- binder with a kind, and a type application.
  putStrLn $(do
               decls <-
                 [d|
                   data Shelf a (f :: * -> *) :: * -> * where
                     MkShelf :: forall a f (x :: *). f x -> Shelf a f x
                   data Tagged @k (a :: k)
                   data Visible :: forall k -> k -> Kind.Type
                   |]
               ty <- [t|Proxy @Bool True|]
               let star = AppT (AppT ArrowT StarT) StarT
                   form decl = case decl of
                     DataD [] _ [PlainTV _ BndrReq, KindedTV _ BndrReq kind] (Just result) [ForallC [PlainTV _ SpecifiedSpec, PlainTV _ SpecifiedSpec, KindedTV _ SpecifiedSpec StarT] [] (GadtC _ [_] _)] []
                       | kind == star && result == star -> "result"
                     DataD [] _ [PlainTV _ BndrInvis, KindedTV _ BndrReq (VarT _)] Nothing [] [] -> "invisible"
                     DataD [] _ [] (Just (ForallVisT [PlainTV _ ()] (AppT (AppT ArrowT (VarT _)) (ConT _)))) [] [] -> "visible"
                     _ -> "other"
                   typeForm = case ty of
                     AppT (AppKindT (ConT _) (ConT _)) (PromotedT _) -> "application"
                     _ -> "other"
               lift (unwords (map form decls <> [typeForm])))
  -- Reify gives types as GHC does: the kind of a type constructor, a kind
  -- signature on a constructor whose arguments do not give its kind, the
  -- forms of the promoted list constructors, a type data declaration, and
  -- the name of the constructor of an unboxed tuple.
  putStrLn $(do
               kind <- reifyType ''Maybe
               TyConI (DataD _ _ _ _ [NormalC _ [(_, field)]] _) <- reify ''Holds
               TyConI (TypeDataD _ [] Nothing [NormalC calm []]) <- reify ''Mood
               DataConI _ (ConT parent) _ <- reify ''Calm
               DataConI tuple _ _ <- reify (unboxedTupleDataName 2)
               let kindForm = case kind of
                     AppT (AppT ArrowT StarT) StarT -> "arrow"
                     _ -> "other"
                   fieldForm = case field of
                     AppT (ConT _) (AppT (AppT PromotedConsT (PromotedT _)) (SigT PromotedNilT (AppT ListT (ConT _)))) -> "list"
                     _ -> "other"
               lift (unwords [kindForm, fieldForm, nameBase calm, nameBase parent, nameBase tuple]))
  -- A type quote with the built-in type constructors @[]@, @(,)@, and
  -- @(->)@ with no arguments. GHC gives ListT, TupleT 2, and ArrowT.
  runQ builtinQuote >>= print . builtinQuoteForm
  -- A splice gets the documentation comments of the source files: of a
  -- declaration, of an argument, of a class, and of an instance of a
  -- different module, and of a declaration of this module.
  putStrLn
    $( do
         function <- getDoc (DeclDoc 'lowerCommented)
         argument <- getDoc (ArgDoc 'lowerCommented 0)
         klass <- getDoc (DeclDoc ''Commented)
         instanceHead <- [t|Commented Mode|]
         instance' <- getDoc (InstDoc instanceHead)
         own <- getDoc (DeclDoc (mkName "mainCommented"))
         litE (stringL (show [function, argument, klass, instance', own]))
     )
  -- A name of a declaration group does not name a declaration of a group
  -- below it.
  print groupAnswer
  -- A splice quotes a type that a declaration splice above it declares.
  putStrLn (madeName <> seq made "")
  print madeCount
  print sameField
  -- Two modules get different numbers from newName. The package singletons-th
  -- makes the text of an exported name from such a number.
  print (groupNumber /= gatedNumber)
  print (held 'x' (Just (7 :: Int)))
  print (second 'x' (8 :: Int))
  -- A quoted tuple constructor is a constructor, not a tuple section.
  print $(do constructor <- [|(,)|]; lift (constructor == ConE '(,)))
  -- The instances of a type family that unify with the types of
  -- reifyInstances, as the package data-dword asks for them.
  putStrLn $(do
               instances <- reifyInstances ''SignedOf [ConT ''Int]
               lift (show [nameBase result | TySynInstD (TySynEqn _ _ (ConT result)) <- instances]))
  -- The head of an instance of a family with a kind variable is in a kind
  -- signature.
  putStrLn $(do
               instances <- reifyInstances ''Kinded [ConT ''Int]
               lift (show [nameBase result | TySynInstD (TySynEqn _ _ (ConT result)) <- instances]))
  -- A built-in name of the library, the same name from reify, and the
  -- same name from a quote are equal, as in GHC. The package singletons-th
  -- compares these names.
  print $(do
            TyConI (DataD _ unit _ _ _ _) <- reify ''()
            TyConI (DataD _ list _ _ _ _) <- reify ''[]
            ConE true <- lift True
            lift (unit == ''(), list == ''[], unit == tupleTypeName 0, true == 'True))
  -- A declaration quote gives a standalone kind signature, as GHC does.
  -- The package singletons-base quotes a class with one.
  putStrLn $(do
               decls <-
                 [d|
                   type QuotedKinded :: Kind.Type -> Kind.Type
                   data QuotedKinded a = QuotedKinded a
                   |]
               let form decl = case decl of
                     KiSigD name _ -> "kind " <> nameBase name
                     DataD {} -> "data"
                     _ -> "other"
               lift (unwords (map form decls)))
  -- A quote gives a record pattern with no fields, as GHC does. The
  -- package singletons-base quotes a pattern such as Just{}.
  putStrLn $(do
               lambda <- [| \x -> case x of { Just {} -> True; Nothing -> False } |]
               let form expr = case expr of
                     LamE _ (CaseE _ (Match (RecP name []) _ _ : _)) -> "record " <> nameBase name
                     _ -> "other"
               lift (form lambda))
  -- A splice gives a constructor with no promotion mark. As in GHC, the
  -- name is the constructor, not the type with the same name.
  print (Proxy :: Proxy QuotedTwin)
  -- Quotes with constructs that the quote change did not have before, and
  -- the imports of a module from reifyModule.
  quoteForms >>= putStrLn . unwords
  print importedModules
  -- A typed quote in a typed splice of a typed quote uses a variable of
  -- the outer quote.
  print $$typedNested
  -- A typed quote in a typed splice uses a function of this module.
  print $$([||localLookup 4||])
  -- The printer of Template Haskell gives the layout of GHC. The
  -- alternatives of the case are at the column of the keyword case.
  putStrLn (pprint (FunD (mkName "f") [Clause [VarP (mkName "x")] (NormalB (CaseE (VarE (mkName "x")) [Match (LitP (IntegerL number)) (NormalB (LitE (IntegerL (number + 1)))) [] | number <- [1, 2]])) []]))

-- | A class with an associated type family and a method, for a
-- declaration quote in a splice of this module.
class Stacked a where
  type Stack a
  stacked :: a -> Int

-- | An open type family, for a declaration quote in a splice of this
-- module.
type family Loose a

-- | The comment of a declaration of this module.
mainCommented :: Int
mainCommented = 1

-- | A type quote with built-in type constructors that have no arguments.
builtinQuote :: Q Type
builtinQuote = [t|(,) ([] Int) ((->) Bool ())|]

-- | Whether the tree of 'builtinQuote' has the expected form.
builtinQuoteForm :: Type -> Bool
builtinQuoteForm ty =
  case ty of
    AppT (AppT (TupleT 2) (AppT ListT (ConT int))) (AppT (AppT ArrowT (ConT bool)) (TupleT 0)) -> int == ''Int && bool == ''Bool
    _ -> False

localLookup :: Int -> Int
localLookup local = $(do Just name <- lookupValueName "local"; varE name)

class MethodLookup a where
  methodLookup :: a -> a

instance MethodLookup Int where
  methodLookup argument = $(do Just name <- lookupValueName "argument"; varE name)

-- | A type with a constructor of the same name.
data Twin a = Twin a

-- | The package singletons-th gives a promoted constructor as 'ConT' with
-- the name of the constructor.
type QuotedTwin :: Twin Bool
type QuotedTwin = $(pure (AppT (ConT 'Twin) (PromotedT 'True)))
