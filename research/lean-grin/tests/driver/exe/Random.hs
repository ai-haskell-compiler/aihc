-- | Random GRIN expressions. The generator makes no effort to give a program
-- that runs without an error, because the simplifier must give the same
-- result in Haskell and in Lean for each input. It takes the names from a
-- small set, so that the rules apply often and binders can shadow.
module Random
  ( randomExpressions,
    Gen,
    below,
    choose,
    pick,
    upTo,
  )
where

import Aihc.Grin.Syntax
import Control.Monad.Trans.State.Strict (State, evalState, state)
import Data.Text (Text)

-- | A linear congruential generator, so that each run gives the same cases.
type Gen = State Integer

below :: Int -> Gen Int
below bound = state $ \seed ->
  let next = (seed * 6364136223846793005 + 1442695040888963407) `mod` (2 ^ (64 :: Int))
   in (fromInteger ((next `div` (2 ^ (33 :: Int))) `mod` toInteger bound), next)

choose :: [Gen a] -> Gen a
choose options = below (length options) >>= (options !!)

pick :: [a] -> Gen a
pick options = (options !!) <$> below (length options)

upTo :: Int -> Gen a -> Gen [a]
upTo bound item = below (bound + 1) >>= \count -> sequence (replicate count item)

-- | The expressions for one program, from its functions, its constructors
-- with their field counts, and its globals.
randomExpressions :: Int -> [FunctionName] -> [(Text, Int)] -> [Text] -> [GrinExpr]
randomExpressions count functions constructors globals =
  evalState (sequence [expression (1 + index `mod` 6) | index <- [0 .. count - 1]]) 20261223
  where
    rep = pick [liftedGrinRep, liftedGrinRep, liftedGrinRep, IntRep, BoxedRep Unlifted]
    var = GrinVar <$> pick ["a", "b", "c", "d"] <*> below 3 <*> rep
    literal = choose [GrinLitInt IntRep . toInteger <$> below 3, GrinLitChar WordRep <$> pick "xy", pure (GrinLitAddr "s")]
    value = choose [GrinVarValue <$> var, GrinVarValue <$> var, GrinVarValue <$> var, GrinGlobalValue <$> pick globals, GrinLitValue <$> literal]
    tag =
      choose
        [ (\(name, _) -> GrinConstructor name 0) <$> pick constructors,
          (\(name, _) -> GrinConstructor name 0) <$> pick constructors,
          (\(name, arity) -> GrinConstructor name arity) <$> pick constructors,
          GrinClosure <$> pick functions <*> upTo 2 (upTo 2 rep),
          GrinThunk <$> pick functions
        ]
    node = GrinNode <$> tag <*> upTo 3 value
    resultRep = choose [ResultRep <$> rep, pure ResultForwarded]
    mode = pick [EvalUpdate, EvalUpdate, EvalSingleEntry]
    vars = choose [(: []) <$> var, (: []) <$> var, (: []) <$> var, upTo 3 var]
    simple =
      choose
        [ GrinConstant <$> choose [(: []) <$> value, upTo 3 value],
          GrinStore <$> node,
          GrinEval <$> mode <*> rep <*> value,
          GrinEval <$> mode <*> rep <*> value,
          GrinFetch <$> tag <*> value,
          GrinCall <$> resultRep <*> pick functions <*> upTo 3 value,
          GrinPrimitiveCall <$> rep <*> pick ["+#", "seq"] <*> upTo 2 value,
          GrinApply <$> resultRep <*> value <*> ((:) <$> upTo 2 value <*> upTo 1 (upTo 2 value)),
          GrinThrow <$> value
        ]
    alternative depth =
      choose
        [ GrinAlt <$> ((\(name, _) -> GrinDataAlt name 0) <$> pick constructors) <*> upTo 3 var <*> expression depth,
          GrinAlt . GrinLitAlt <$> literal <*> pure [] <*> expression depth,
          GrinAlt GrinDefaultAlt [] <$> expression depth
        ]
    expression :: Int -> Gen GrinExpr
    expression depth
      | depth <= 0 = simple
      | otherwise =
          choose
            [ simple,
              GrinBind <$> vars <*> simple <*> expression (depth - 1),
              GrinBind <$> vars <*> simple <*> expression (depth - 1),
              GrinBind <$> vars <*> simple <*> expression (depth - 1),
              GrinBind <$> vars <*> expression (depth - 1) <*> expression (depth - 1),
              GrinStoreRec <$> upTo 3 ((,) <$> var <*> node) <*> expression (depth - 1),
              GrinCase <$> value <*> var <*> upTo 3 (alternative (depth - 1)),
              -- The pattern of 'unboxedCase'.
              do
                box <- var
                (name, _) <- pick constructors
                field <- var
                GrinBind [box]
                  <$> (GrinCase <$> value <*> var <*> upTo 2 (alternative (depth - 1)))
                  <*> (GrinBind [field] (GrinFetch (GrinConstructor name 0) (GrinVarValue box)) <$> expression (depth - 1))
            ]
