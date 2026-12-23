{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}

-- | A module of the program that the splices of "Main" use.
module Helper (Couple (..), Describe (..), Loud, Size (..), Tally (..), builtinConstructors, coupleSum, deriveDescribe, deriveLabel, fraction, helperValue, isMode, labelText, loudness, newForms, pathVariable, patternSplices, plusHelper, quoteDescribe, quoteLoud, quoteOverlappable, quoteShowVia, sixtySix, twiceHelper, typedNested, typedOffset, typedParsed, typedSteps, typedWrap, unsupportedSpliceMonad, warmType) where

import Data.Proxy (Proxy)
import Data.Ratio ((%))
import Data.Word (Word8)
import Language.Haskell.TH
import Language.Haskell.TH.Quote (QuasiQuoter (..))
import Language.Haskell.TH.Syntax (Lift, lift)
import System.Environment (lookupEnv)
import Lower (Mode, lowerValue)
import Tone (Label (..), Loud (..), Tone (..))

helperValue :: Int
helperValue = lowerValue + 3

-- | A quote that names a value of this module.
plusHelper :: Int -> Q Exp
plusHelper n = [|helperValue + n|]

-- | A function that this module does not export. A quote of this module
-- names it, so the code from the quote in a different module calls it.
privateTwice :: Int -> Int
privateTwice n = n * 2

-- | A quote that names a function that this module does not export.
twiceHelper :: Q Exp
twiceHelper = [|privateTwice|]

-- | A splice that a splice in the body of a splice of "Main" names.
sixtySix :: Q Exp
sixtySix = litE (integerL 66)

-- | A quote with pattern splices: the binder of a let, the argument of a
-- constructor pattern, and the pattern of a case alternative. The quote
-- in @chosen@ has no signature. Only its splice in the outer quote fixes
-- its monad.
patternSplices :: Bool -> Q Exp
patternSplices flag = do
  value <- newName "value"
  let chosen = if flag then [|True|] else [|False|]
  [|
    let $(varP value) = Just (5 :: Int)
     in case $(varE value) of
          Just $(varP value) -> ($(varE value), $(chosen))
          $(wildP) -> (0, $(chosen))
    |]

-- | A record type of a different module than the quotes that use it.
data Size = Size {width :: Int, height :: Int}

class Describe a where
  describe :: a -> String

-- | An instance of 'Describe' for a data type. The instance head names the
-- class of this module and the type that the caller gives.
deriveDescribe :: Name -> Q [Dec]
deriveDescribe name = do
  TyConI (DataD _ _ _ _ constructors _) <- reify name
  let names = unwords [nameBase constructor | NormalC constructor _ <- constructors]
  pure
    [ InstanceD
        Nothing
        []
        (AppT (ConT ''Describe) (ConT name))
        [FunD 'describe [Clause [WildP] (NormalB (LitE (StringL names))) []]]
    ]

-- | A typed quote of a function with the type Word8. The syntax tree of the
-- quote does not have the type.
typedWrap :: Code Q (Word8 -> Word8)
typedWrap = [||\x -> x + 1||]

-- | A typed quote with sections, a variable of the function, and a typed
-- splice of a different typed quote.
typedSteps :: Int -> Code Q (Int -> Int)
typedSteps 0 = [||id||]
typedSteps k = [||(`subtract` k) . (* 2) . $$(typedSteps (k - 1))||]

-- | A typed quote with a typed splice of a value that has no signature.
-- Only the type of the quote fixes the monad of that value.
typedOffset :: Int -> Code Q Int
typedOffset k = [||(1 +) $$(unsafeCodeCoerce offset)||]
  where
    offset = litE (integerL (fromIntegral k))

-- | A typed quote with a typed splice whose body has a typed quote. The
-- inner quote uses a variable that the outer quote binds.
typedNested :: Code Q Int
typedNested = [||let base = 40 :: Int in $$(typedSuccessor [||base||]) + 1||]
  where
    typedSuccessor :: Code Q Int -> Code Q Int
    typedSuccessor code = [||$$code + 1||]

-- | A class with a method whose result type only the caller fixes.
class Parsed a where
  parsed :: String -> Maybe a

instance Parsed Int where
  parsed = Just . length

-- | A typed quote of a variable that only the quote uses. Only the type
-- of the quote fixes the type of the variable, as in @valid@ of @ttc@.
typedParsed :: (Parsed a, Lift a) => String -> Code Q a
typedParsed text = case parsed text of
  Just value -> [||value||]
  Nothing -> error "typedParsed: no value"

-- | A declaration quote with a class declaration. The quote change does
-- not support a class declaration, thus the quote stays as a stub. The
-- quote in @result@ has no signature. Only its splice in the outer quote
-- fixes its monad.
unsupportedSpliceMonad :: Q [Dec]
unsupportedSpliceMonad =
  let result = [t|Int|]
   in [d|
        class Shown a where
          shown :: a -> $result
        |]

-- | An instance of 'Describe' from a declaration quote. The instance head
-- has a splice, and the method has guards and local values.
quoteDescribe :: Name -> Q [Dec]
quoteDescribe name =
  [d|
    instance Describe $(conT name) where
      describe _
        | null text = "none"
        | otherwise = text ++ suffix
        where
          suffix = "!"
          text = $(stringE (nameBase name))
    |]

-- | A quote with a lambda case, guarded alternatives, a where clause of
-- an alternative, a pattern guard, a let guard, a multi-way if, a list
-- comprehension, arithmetic sequences, and local functions with infix
-- constructor patterns, list patterns, an as pattern, a lazy pattern, a
-- bang pattern, and a pattern with a signature.
newForms :: Q Exp
newForms =
  [|
    let classify n
          | Just m <- lookup n table, let doubled = m * 2 = doubled
          | otherwise = 0
        table = [(k, k + 1) | k <- [1 .. 5 :: Int], odd k]
        firstTwo (a : b : _) = [a, b]
        firstTwo [single] = [single]
        firstTwo none@[] = none
        sizeOf ~(_, !(x :: Int)) = x
     in \case
          k
            | k > large -> (if | k > large * 10 -> "big" | otherwise -> "large", [])
            | otherwise -> (show (classify k + sizeOf (k, k)), firstTwo [k, 7 ..] ++ firstTwo [k .. 2] ++ take 1 [k ..] ++ [k, k - 1 .. 0])
            where
              large = 10
    |]

-- | An instance with an overlap pragma from a declaration quote.
quoteOverlappable :: Q Type -> Q [Dec]
quoteOverlappable target =
  [d|
    instance {-# OVERLAPPABLE #-} Describe $target where
      describe _ = "overlappable"
    |]

-- | A standalone deriving declaration with a via strategy and a context
-- from a declaration quote. The types come from splices.
quoteShowVia :: Q Type -> Q Type -> Q [Dec]
quoteShowVia via target =
  [d|
    deriving via
      $via
      instance
        (Show $via) => Show $target
    |]

-- | The value of the environment variable PATH in a splice. A library
-- can look for a program in PATH, and the variable is always in the
-- environment of a process. The splice cannot start a program, thus the
-- value is empty.
pathVariable :: Q Exp
pathVariable = runIO (maybe "no PATH" show <$> lookupEnv "PATH") >>= lift

-- | Whether a name is the name of 'Mode'. The name quote of this module
-- and the name quote of the caller must give the same name.
isMode :: Name -> Q Exp
isMode name = if name == ''Mode then [|True|] else [|False|]

-- | A type with a promoted constructor of "Tone". The module of the splice
-- does not import "Tone".
warmType :: Q Type
warmType = [t|Proxy 'Warm|]

-- | An instance of the class of "Tone" for a data type. The module of the
-- splice does not import "Tone".
deriveLabel :: Name -> Q [Dec]
deriveLabel name =
  pure
    [ InstanceD
        Nothing
        []
        (AppT (ConT ''Label) (ConT name))
        [FunD 'label [Clause [WildP] (NormalB (LitE (StringL (nameBase name)))) []]]
    ]

labelText :: (Label a) => a -> String
labelText = label

-- | A quasi-quoter for the four positions of a quasi-quote. The text of an
-- expression or a pattern is a fraction, such as @1/4@. The text of a
-- declaration is a name and a fraction. Each type is 'Double'.
fraction :: QuasiQuoter
fraction =
  QuasiQuoter
    { quoteExp = litE . rationalL . parseFraction,
      quotePat = litP . rationalL . parseFraction,
      quoteType = const [t|Double|],
      quoteDec = \text -> case words text of
        [name, value] ->
          sequence
            [ sigD (mkName name) [t|Double|],
              valD (varP (mkName name)) (normalB (litE (rationalL (parseFraction value)))) []
            ]
        _ -> fail "fraction: a declaration needs a name and a fraction"
    }
  where
    parseFraction text =
      case break (== '/') text of
        (top, '/' : bottom) -> read top % read bottom
        _ -> fromInteger (read text)

-- A declaration quote with a data declaration, a newtype declaration, and
-- a function that uses their constructors.
$( [d|
     data Couple a = Couple {coupleLeft :: a, coupleRight :: !a} deriving (Show)
     newtype Tally = Tally Int deriving stock (Show)
     coupleSum :: Couple Int -> Int
     coupleSum (Couple left right) = left + right
     |]
 )

-- | The built-in data constructors from name quotes.
builtinConstructors :: Q Exp
builtinConstructors =
  tupE [sigE (conE '[]) [t|[Int]|], conE '(), appsE [conE '(,), [|'a'|], [|True|]]]

-- | 'loud' for a module that has only the class 'Loud' in scope.
loudness :: (Loud a) => a -> Int
loudness = loud

-- | An instance of 'Loud' that binds 'hushed' with a function and 'loud'
-- with a value. The module of the splice has no method of 'Loud' in scope.
quoteLoud :: Name -> Q [Dec]
quoteLoud name =
  pure
    [ InstanceD
        Nothing
        []
        (AppT (ConT ''Loud) (ConT name))
        [ FunD 'hushed [Clause [WildP] (NormalB (LitE (IntegerL 21))) []],
          ValD (VarP 'loud) (NormalB (AppE (VarE 'const) (LitE (IntegerL 43)))) []
        ]
    ]
