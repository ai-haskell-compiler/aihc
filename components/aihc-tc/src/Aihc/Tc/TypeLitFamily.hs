{-# LANGUAGE OverloadedStrings #-}

-- | The type families the compiler computes itself: the comparison of
-- each sort of literal and the arithmetic on naturals. What @CmpNat@ or
-- @+@ mean is not something a library can say, so the solver and the
-- System FC type checker share this one definition, and each reduces an
-- application only when every argument is a literal.
--
-- Each built-in family has one 'BuiltinFamily' record with all its rules:
-- the reduction at literal arguments, the identities at other arguments,
-- and the improvement rules. A new rule of a family goes into its record.
module Aihc.Tc.TypeLitFamily
  ( typeLitFamilyModules,
    isTypeLitFamilyModule,
    typeLitClassModules,
    TypeLitValue (..),
    BuiltinFamily (..),
    ArgumentView (..),
    builtinFamily,
    evaluateTypeLitFamily,
    simplifyTypeLitFamily,
  )
where

import Aihc.Tc.Types (TyLit (..))
import Data.Char (chr, ord)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Unsafe qualified as T (lengthWord8)

-- | The modules that declare the built-in families. A family of one of
-- these names declared anywhere else is an ordinary family. Like the
-- recognized classes these carry no package. The core libraries declare
-- the families in @GHC.Internal.TypeNats@, @GHC.Internal.TypeLits@ and
-- @GHC.Internal.Data.Type.Ord@, the module names of GHC's @ghc-internal@.
typeLitFamilyModules :: [Text]
typeLitFamilyModules =
  [ "GHC.TypeNats",
    "GHC.TypeLits",
    "Data.Type.Ord",
    "GHC.Internal.TypeNats",
    "GHC.Internal.TypeLits",
    "GHC.Internal.Data.Type.Ord"
  ]

-- | Whether a name is in 'typeLitFamilyModules'. The two definitions must
-- have the same names. System FC tests the head of each type that it
-- reduces, so this test is explicit: most names fail the test of the
-- length, which reads no byte and no top-level value.
isTypeLitFamilyModule :: Text -> Bool
isTypeLitFamilyModule name =
  case T.lengthWord8 name of
    12 -> name == "GHC.TypeNats" || name == "GHC.TypeLits"
    13 -> name == "Data.Type.Ord"
    21 -> name == "GHC.Internal.TypeNats" || name == "GHC.Internal.TypeLits"
    26 -> name == "GHC.Internal.Data.Type.Ord"
    _ -> False

-- | The modules that declare the classes of the type-level literals:
-- @KnownNat@, @KnownSymbol@ and @KnownChar@. A class of one of these names
-- declared anywhere else is an ordinary class. Like the families, these
-- carry no package. The core libraries declare them in the modules with
-- the names of GHC's @ghc-internal@.
typeLitClassModules :: [Text]
typeLitClassModules = ["GHC.TypeNats", "GHC.TypeLits", "GHC.Internal.TypeNats", "GHC.Internal.TypeLits"]

-- | What a built-in family application reduces to.
data TypeLitValue
  = TypeLitNatural !Integer
  | TypeLitSymbol !Text
  | TypeLitChar !Char
  | TypeLitOrdering !Ordering
  deriving (Eq, Show)

-- | How a rule reads and builds the arguments of an application. The
-- solver and System FC have different type representations, and the rules
-- work on both.
data ArgumentView a = ArgumentView
  { -- | The literal that an argument is, if it is one.
    argumentLiteral :: a -> Maybe TyLit,
    -- | The argument that is a literal.
    literalArgument :: TyLit -> a,
    -- | Whether two arguments are the same type.
    sameArgument :: a -> a -> Bool
  }

-- | The rules of one built-in family.
data BuiltinFamily = BuiltinFamily
  { -- | The value of the family at literal arguments, or 'Nothing' when
    -- the application does not reduce.
    builtinEvaluate :: [TyLit] -> Maybe TypeLitValue,
    -- | An identity that does not need all arguments to be literals, as
    -- @AppendSymbol \"\" b = b@.
    builtinSimplify :: forall a. ArgumentView a -> [a] -> Maybe a,
    -- | Improvement from two equal applications of the family: the
    -- arguments of the first application and of the second. 'Nothing'
    -- means that the family has no such rule. 'Just' gives the equalities
    -- that follow, which can be none.
    builtinInteractInert :: forall a. ArgumentView a -> [a] -> [a] -> Maybe [(a, a)],
    -- | Improvement from an application that is equal to a literal: the
    -- arguments and the literal. 'Nothing' means that no rule applies.
    builtinInteractTop :: forall a. ArgumentView a -> [a] -> TyLit -> Maybe [(a, a)]
  }

-- | A family with no identities and no improvement rules.
evaluatedFamily :: ([TyLit] -> Maybe TypeLitValue) -> BuiltinFamily
evaluatedFamily evaluate =
  BuiltinFamily
    { builtinEvaluate = evaluate,
      builtinSimplify = \_ _ -> Nothing,
      builtinInteractInert = \_ _ _ -> Nothing,
      builtinInteractTop = \_ _ _ -> Nothing
    }

-- | The rules of the built-in family with this name.
builtinFamily :: Text -> Maybe BuiltinFamily
builtinFamily name = Map.lookup name builtinFamilies

builtinFamilies :: Map Text BuiltinFamily
builtinFamilies =
  Map.fromList
    [ -- GHC selects @Compare@ by the kind of its arguments, with one
      -- instance per sort. The literal itself tells its sort, so the
      -- comparison is computed and no kind-indexed instance is needed.
      ("Compare", evaluatedFamily compareFamily),
      ("CmpNat", evaluatedFamily (binary natArgument natArgument (\left right -> ordering (compare left right)))),
      ("CmpSymbol", evaluatedFamily (binary symbolArgument symbolArgument (\left right -> ordering (compare left right)))),
      ("CmpChar", evaluatedFamily (binary charArgument charArgument (\left right -> ordering (compare left right)))),
      ("AppendSymbol", appendSymbolFamily),
      ("ConsSymbol", consSymbolFamily),
      -- "GHC.TypeLits" defines @UnconsSymbol@ with these two families. They
      -- do not reduce at the empty symbol.
      ("UnconsSymbolHead", evaluatedFamily (unary symbolArgument (fmap (TypeLitChar . fst) . T.uncons))),
      ("UnconsSymbolTail", evaluatedFamily (unary symbolArgument (fmap (TypeLitSymbol . snd) . T.uncons))),
      ("CharToNat", evaluatedFamily (unary charArgument (natural . toInteger . ord))),
      ("NatToChar", evaluatedFamily (unary natArgument natToChar)),
      ("+", additionFamily),
      ("*", multiplicationFamily),
      ("-", subtractionFamily),
      ("^", powerFamily),
      ("Div", evaluatedFamily (binary natArgument natArgument (\left right -> if right /= 0 then natural (left `div` right) else Nothing))),
      ("Mod", evaluatedFamily (binary natArgument natArgument (\left right -> if right /= 0 then natural (left `mod` right) else Nothing))),
      ("Log2", evaluatedFamily (unary natArgument (\value -> if value > 0 then natural (integerLog2 value) else Nothing)))
    ]
  where
    compareFamily arguments =
      case arguments of
        [TyLitNat a, TyLitNat b] -> ordering (compare a b)
        [TyLitSymbol a, TyLitSymbol b] -> ordering (compare a b)
        [TyLitChar a, TyLitChar b] -> ordering (compare a b)
        _ -> Nothing
    natToChar value
      | value >= 0 && value <= 0x10ffff = Just (TypeLitChar (chr (fromInteger value)))
      | otherwise = Nothing
    integerLog2 value = toInteger (length (takeWhile (<= value) (iterate (* 2) 2)))

appendSymbolFamily :: BuiltinFamily
appendSymbolFamily =
  (evaluatedFamily (binary symbolArgument symbolArgument (\left right -> Just (TypeLitSymbol (left <> right)))))
    { builtinSimplify = \view arguments ->
        case arguments of
          [left, right]
            | argumentLiteral view left == Just (TyLitSymbol "") -> Just right
            | argumentLiteral view right == Just (TyLitSymbol "") -> Just left
          _ -> Nothing
    }

-- | The symbol with a first character. The family is injective, thus two
-- equal applications have equal arguments: @ConsSymbol c s ~ ConsSymbol c
-- \"\"@ gives @s ~ \"\"@. An application that equals a symbol literal that
-- is not empty gives its two arguments: @ConsSymbol c s ~ \"ab\"@ gives @c ~
-- 'a'@ and @s ~ \"b\"@. GHC uses the same rules.
consSymbolFamily :: BuiltinFamily
consSymbolFamily =
  (evaluatedFamily (binary charArgument symbolArgument (\first rest -> Just (TypeLitSymbol (T.cons first rest)))))
    { builtinInteractInert = \_ left right ->
        case (left, right) of
          ([leftFirst, leftRest], [rightFirst, rightRest]) -> Just [(leftFirst, rightFirst), (leftRest, rightRest)]
          _ -> Nothing,
      builtinInteractTop = \view arguments result ->
        case (arguments, result) of
          ([first, rest], TyLitSymbol symbol)
            | Just (firstChar, restSymbol) <- T.uncons symbol ->
                Just [(first, literalArgument view (TyLitChar firstChar)), (rest, literalArgument view (TyLitSymbol restSymbol))]
          _ -> Nothing
    }

-- | Addition on naturals. Equal sums with one argument in common also
-- have the other argument in common: @a + b ~ a + c@ gives @b ~ c@. A sum
-- with one literal argument that equals a literal gives the other
-- argument: @m + 1 ~ 2@ gives @m ~ 1@. GHC uses the same rules.
additionFamily :: BuiltinFamily
additionFamily =
  (evaluatedFamily (binary natArgument natArgument (\left right -> natural (left + right))))
    { builtinSimplify = \view arguments ->
        case arguments of
          [left, right]
            | isNatural view 0 left -> Just right
            | isNatural view 0 right -> Just left
          _ -> Nothing,
      builtinInteractInert = cancellation,
      builtinInteractTop = \view arguments result ->
        case (arguments, result) of
          ([first, second], TyLitNat total)
            | Just (TyLitNat known) <- argumentLiteral view second,
              known <= total ->
                Just [(first, naturalArgument view (total - known))]
            | Just (TyLitNat known) <- argumentLiteral view first,
              known <= total ->
                Just [(second, naturalArgument view (total - known))]
          _ -> Nothing
    }

-- | Subtraction on naturals. A difference is defined only when it is a
-- natural number, thus @a - b ~ a - c@ gives @b ~ c@. A difference with one
-- literal argument that equals a literal gives the other argument: @m - 1
-- ~ 2@ gives @m ~ 3@, and @7 - m ~ 4@ gives @m ~ 3@. When no natural number
-- is a solution, no rule applies, and the equality itself is unsolved.
subtractionFamily :: BuiltinFamily
subtractionFamily =
  (evaluatedFamily (binary natArgument natArgument (\left right -> if left >= right then natural (left - right) else Nothing)))
    { builtinSimplify = \view arguments ->
        case arguments of
          [left, right] | isNatural view 0 right -> Just left
          _ -> Nothing,
      builtinInteractInert = cancellation,
      builtinInteractTop = \view arguments result ->
        case (arguments, result) of
          ([first, second], TyLitNat total)
            | Just (TyLitNat known) <- argumentLiteral view second ->
                Just [(first, naturalArgument view (total + known))]
            | Just (TyLitNat known) <- argumentLiteral view first,
              total <= known ->
                Just [(second, naturalArgument view (known - total))]
          _ -> Nothing
    }

-- | Multiplication on naturals. It does not cancel, because zero absorbs
-- the other argument.
multiplicationFamily :: BuiltinFamily
multiplicationFamily =
  (evaluatedFamily (binary natArgument natArgument (\left right -> natural (left * right))))
    { builtinSimplify = \view arguments ->
        case arguments of
          [left, right]
            | isNatural view 0 left || isNatural view 0 right -> Just (naturalArgument view 0)
            | isNatural view 1 left -> Just right
            | isNatural view 1 right -> Just left
          _ -> Nothing
    }

powerFamily :: BuiltinFamily
powerFamily =
  (evaluatedFamily (binary natArgument natArgument (\left right -> if right <= exponentLimit then natural (left ^ right) else Nothing)))
    { builtinSimplify = \view arguments ->
        case arguments of
          [_, right] | isNatural view 0 right -> Just (naturalArgument view 1)
          [left, right] | isNatural view 1 right -> Just left
          _ -> Nothing
    }
  where
    -- A literal exponent large enough to exhaust memory is left stuck
    -- rather than evaluated. GHC has no such bound; nothing that reaches
    -- here needs one this large.
    exponentLimit = 10000

-- | The improvement of a family with two arguments that cancels: when the
-- two applications have one argument in common, the other arguments are
-- equal too.
cancellation :: ArgumentView a -> [a] -> [a] -> Maybe [(a, a)]
cancellation view left right =
  case (left, right) of
    ([leftFirst, leftSecond], [rightFirst, rightSecond])
      | sameArgument view leftFirst rightFirst -> Just [(leftSecond, rightSecond)]
      | sameArgument view leftSecond rightSecond -> Just [(leftFirst, rightFirst)]
      | otherwise -> Just []
    _ -> Nothing

-- | The value of a built-in family at literal arguments, or 'Nothing'
-- when the family is not one, or the application does not reduce.
evaluateTypeLitFamily :: Text -> [TyLit] -> Maybe TypeLitValue
evaluateTypeLitFamily family arguments = do
  rules <- builtinFamily family
  builtinEvaluate rules arguments

-- | Apply identities that do not require all arguments to be literals.
simplifyTypeLitFamily :: Text -> (a -> Maybe TyLit) -> (TyLit -> a) -> [a] -> Maybe a
simplifyTypeLitFamily family literal build arguments = do
  rules <- builtinFamily family
  -- The identities do not compare two arguments.
  builtinSimplify rules (ArgumentView literal build (\_ _ -> False)) arguments

unary :: (TyLit -> Maybe a) -> (a -> Maybe TypeLitValue) -> [TyLit] -> Maybe TypeLitValue
unary argument evaluate arguments =
  case arguments of
    [value] -> argument value >>= evaluate
    _ -> Nothing

binary :: (TyLit -> Maybe a) -> (TyLit -> Maybe b) -> (a -> b -> Maybe TypeLitValue) -> [TyLit] -> Maybe TypeLitValue
binary leftArgument rightArgument evaluate arguments =
  case arguments of
    [left, right] -> do
      leftValue <- leftArgument left
      rightValue <- rightArgument right
      evaluate leftValue rightValue
    _ -> Nothing

natArgument :: TyLit -> Maybe Integer
natArgument literal = case literal of
  TyLitNat value -> Just value
  _ -> Nothing

symbolArgument :: TyLit -> Maybe Text
symbolArgument literal = case literal of
  TyLitSymbol value -> Just value
  _ -> Nothing

charArgument :: TyLit -> Maybe Char
charArgument literal = case literal of
  TyLitChar value -> Just value
  _ -> Nothing

natural :: Integer -> Maybe TypeLitValue
natural = Just . TypeLitNatural

ordering :: Ordering -> Maybe TypeLitValue
ordering = Just . TypeLitOrdering

isNatural :: ArgumentView a -> Integer -> a -> Bool
isNatural view number argument = argumentLiteral view argument == Just (TyLitNat number)

naturalArgument :: ArgumentView a -> Integer -> a
naturalArgument view = literalArgument view . TyLitNat
