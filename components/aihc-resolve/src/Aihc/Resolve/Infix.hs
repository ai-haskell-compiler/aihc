-- | Infix chains, fixity validation, and tree construction.
module Aihc.Resolve.Infix
  ( InfixChain (..),
    ResolvedInfixOp (..),
    flattenInfix,
    traverseOperators,
    prepareInfix,
    ambiguousInfixOp,
    buildLeftInfix,
    rebuildInfix,
    absorbNegations,
  )
where

import Aihc.Parser.Syntax (FixityAssoc (..))
import Aihc.Resolve.Scope (OperatorFixity (..))
import Data.List qualified as List
import Data.Maybe (isJust)

-- | A first operand and operator/operand pairs prevent empty or mismatched chains.
-- 'traverse' visits operands in source order and keeps the operators unchanged.
data InfixChain op a = InfixChain a [(op, a)]
  deriving (Functor, Foldable, Traversable)

data ResolvedInfixOp op = ResolvedInfixOp
  { resolvedInfixIndex :: !Int,
    resolvedInfixName :: !op,
    resolvedInfixFixity :: !OperatorFixity
  }

-- | Collect an infix chain without repeated list append operations.
-- The caller selects infix nodes. Parentheses and annotations remain operand boundaries.
flattenInfix :: (a -> Maybe (a, op, a)) -> a -> InfixChain op a
flattenInfix split = uncurry InfixChain . go []
  where
    go rest value =
      case split value of
        Just (left, op, right) ->
          let (firstRight, remaining) = go rest right
           in go ((op, firstRight) : remaining) left
        Nothing -> (value, rest)

traverseOperators :: (Applicative f) => (op -> f op') -> InfixChain op a -> f (InfixChain op' a)
traverseOperators f (InfixChain first rest) =
  InfixChain first <$> traverse (\(op, operand) -> (,operand) <$> f op) rest

prepareInfix :: (op -> OperatorFixity) -> InfixChain op a -> InfixChain (ResolvedInfixOp op) a
prepareInfix lookupFixity (InfixChain first rest) =
  InfixChain
    first
    [ (ResolvedInfixOp index name (lookupFixity name), operand)
    | (index, (name, operand)) <- zip [0 ..] rest
    ]

-- | Find the ambiguous pair with the first left operator in source order.
-- Higher-precedence operators do not separate a pair. Lower-precedence operators do.
-- The stack retains the nearest operator at each active precedence.
-- Each operator enters and leaves the stack at most once.
ambiguousInfixOp :: InfixChain (ResolvedInfixOp op) a -> Maybe (ResolvedInfixOp op)
ambiguousInfixOp (InfixChain _ rest) =
  let (_, conflict) = List.foldl' step ([], Nothing) rest
   in snd <$> conflict
  where
    step (stack, previous) (right, _) =
      case dropWhile ((> infixPrecedence right) . infixPrecedence) stack of
        left : below
          | infixPrecedence left == infixPrecedence right ->
              let candidate
                    | incompatibleSamePrecedence left right = firstPair previous (resolvedInfixIndex left, right)
                    | otherwise = previous
               in candidate `seq` (right : below, candidate)
        below -> (right : below, previous)

    firstPair Nothing candidate = Just candidate
    firstPair previous@(Just (index, _)) candidate@(candidateIndex, _)
      | candidateIndex < index = Just candidate
      | otherwise = previous

incompatibleSamePrecedence :: ResolvedInfixOp op -> ResolvedInfixOp op -> Bool
incompatibleSamePrecedence left right =
  infixAssoc left /= infixAssoc right || infixAssoc left == Infix || infixAssoc right == Infix

infixAssoc :: ResolvedInfixOp op -> FixityAssoc
infixAssoc = operatorFixityAssoc . resolvedInfixFixity

infixPrecedence :: ResolvedInfixOp op -> Int
infixPrecedence = operatorFixityPrecedence . resolvedInfixFixity

buildLeftInfix :: (a -> op -> a -> a) -> InfixChain op a -> a
buildLeftInfix build (InfixChain first rest) =
  List.foldl' (\left (op, right) -> build left op right) first rest

-- | Give each prefix negation its operand, as the Haskell report tells.
-- Prefix negation has the fixity @infixl 6@.
-- The parser gives a negation only the application that follows it.
-- Thus, @-xs !! 1@ arrives as the chain @(-xs) !! 1@.
-- A negation at the start of the chain, or after an operator below precedence 6,
-- takes the operators above precedence 6 that follow it, with their operands.
-- The result for @-xs !! 1@ is @-(xs !! 1)@.
-- Other negations stay closed operands.
-- The split function gives a rewrap function and the operand of a negation.
absorbNegations ::
  (op -> OperatorFixity) ->
  (a -> Maybe (a -> a, a)) ->
  (a -> op -> a -> a) ->
  InfixChain op a ->
  InfixChain op a
absorbNegations fixityOf splitNegate build chain@(InfixChain first rest)
  -- Most chains have no negation, and then the fixities are not necessary.
  | not (any (isJust . splitNegate) chain) = chain
  | otherwise =
      let (first', rest') = absorbAt first rest
       in InfixChain first' (go rest')
  where
    precedenceOf = operatorFixityPrecedence . fixityOf
    go [] = []
    go ((op, operand) : remaining)
      | precedenceOf op < negatePrecedence =
          let (operand', remaining') = absorbAt operand remaining
           in (op, operand') : go remaining'
      | otherwise = (op, operand) : go remaining
    absorbAt operand remaining =
      case splitNegate operand of
        Just (rewrap, inner) ->
          let (taken, remaining') = span ((> negatePrecedence) . precedenceOf . fst) remaining
           in (rewrap (buildLeftInfix build (InfixChain inner taken)), remaining')
        Nothing -> (operand, remaining)

negatePrecedence :: Int
negatePrecedence = 6

-- | Construct a tree from a chain with valid fixities.
rebuildInfix :: (a -> op -> a -> a) -> InfixChain (ResolvedInfixOp op) a -> a
rebuildInfix build (InfixChain first rest) = fst (parseInfix build 0 first rest)

parseInfix :: (a -> op -> a -> a) -> Int -> a -> [(ResolvedInfixOp op, a)] -> (a, [(ResolvedInfixOp op, a)])
parseInfix build minPrec lhs rest =
  case rest of
    (op, rhsOperand) : remaining
      | infixPrecedence op >= minPrec ->
          let nextMinPrec =
                case infixAssoc op of
                  InfixR -> infixPrecedence op
                  Infix -> infixPrecedence op + 1
                  InfixL -> infixPrecedence op + 1
              (rhs, remaining') = parseInfix build nextMinPrec rhsOperand remaining
           in parseInfix build minPrec (build lhs (resolvedInfixName op) rhs) remaining'
    _ -> (lhs, rest)
