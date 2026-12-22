-- | Functions for monads and for the classes close to them.
module Control.Monad
  ( Functor (..),
    Monad (..),
    MonadFail (..),
    MonadPlus (..),
    ap,
    liftM,
    liftM2,
    liftM3,
    liftM4,
    liftM5,
    (=<<),
    (>=>),
    (<=<),
    (<$!>),
    mapM,
    mapM_,
    forM,
    forM_,
    sequence,
    sequence_,
    when,
    unless,
    foldM,
    foldM_,
    forever,
    void,
    join,
    replicateM,
    replicateM_,
    zipWithM,
    zipWithM_,
    mapAndUnzipM,
    filterM,
    guard,
    msum,
    mfilter,
  )
where

import Control.Applicative (Alternative (..), WrappedMonad (..))
import Control.Arrow (ArrowPlus (..), ArrowZero (..), Kleisli (..))
import Control.Monad.Fail (MonadFail (..))
import Data.Functor (void)
import GHC.Internal.Base (Applicative (..), Functor (..), Monad (..), const, flip, id, (<$>), (=<<))
import GHC.Internal.Base (MonadPlus (..))
import GHC.Internal.Classes (Ord (..))
import GHC.Internal.Control.Monad.Fail (MonadFail (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Foldable (Foldable (..), mapM_, sequence_)
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.List (unzip)
import GHC.Internal.Num (Num (..))
import GHC.Prim (seq)

-- | These combinators bind and return, as GHC defines them: an instance
-- defines @fmap = liftM@ and @(<*>) = ap@ in terms of them, so they must not
-- call 'fmap' or '(<*>)' themselves.
ap :: (Monad m) => m (a -> b) -> m a -> m b
ap function argument = do
  selected <- function
  value <- argument
  return (selected value)

-- | Apply a function to the result of an action.
-- Use only the 'Monad' methods.
liftM :: (Monad m) => (a -> b) -> m a -> m b
liftM function action = do
  value <- action
  return (function value)

-- | Run two actions from left to right.
-- Apply the function to the two results.
liftM2 :: (Monad m) => (a -> b -> c) -> m a -> m b -> m c
liftM2 function left right = do
  leftValue <- left
  rightValue <- right
  return (function leftValue rightValue)

-- | Run three actions from left to right.
-- Apply the function to the three results.
liftM3 :: (Monad m) => (a -> b -> c -> d) -> m a -> m b -> m c -> m d
liftM3 function first second third = do
  firstValue <- first
  secondValue <- second
  thirdValue <- third
  return (function firstValue secondValue thirdValue)

-- | Run four actions from left to right.
-- Apply the function to the four results.
liftM4 :: (Monad m) => (a -> b -> c -> d -> e) -> m a -> m b -> m c -> m d -> m e
liftM4 function first second third fourth = do
  firstValue <- first
  secondValue <- second
  thirdValue <- third
  fourthValue <- fourth
  return (function firstValue secondValue thirdValue fourthValue)

-- | Run five actions from left to right.
-- Apply the function to the five results.
liftM5 :: (Monad m) => (a -> b -> c -> d -> e -> f) -> m a -> m b -> m c -> m d -> m e -> m f
liftM5 function first second third fourth fifth = do
  firstValue <- first
  secondValue <- second
  thirdValue <- third
  fourthValue <- fourth
  fifthValue <- fifth
  return (function firstValue secondValue thirdValue fourthValue fifthValue)

-- GHC declares these instances beside 'Kleisli'. 'Control.Arrow' cannot
-- import this module, so they live beside 'MonadPlus'.
instance (MonadPlus m) => MonadPlus (Kleisli m a)

instance (MonadPlus m) => ArrowZero (Kleisli m) where
  zeroArrow = Kleisli (const mzero)

instance (MonadPlus m) => ArrowPlus (Kleisli m) where
  Kleisli f <+> Kleisli g = Kleisli (\x -> f x `mplus` g x)

-- GHC declares this instance beside 'WrappedMonad'. 'Control.Applicative'
-- cannot import this module, so it lives beside 'MonadPlus'.
instance (MonadPlus m) => Alternative (WrappedMonad m) where
  empty = WrapMonad mzero
  WrapMonad left <|> WrapMonad right = WrapMonad (left `mplus` right)

instance (MonadPlus m) => MonadPlus (WrappedMonad m)

-- | Compose two monadic functions from left to right.
-- Run the first function. Then run the second function on its result.
(>=>) :: (Monad m) => (a -> m b) -> (b -> m c) -> a -> m c
(>=>) first second value = first value >>= second

infixr 1 >=>

-- | Compose two monadic functions from right to left.
-- This is '>=>' with the arguments in the other order.
(<=<) :: (Monad m) => (b -> m c) -> (a -> m b) -> a -> m c
(<=<) = flip (>=>)

infixr 1 <=<

-- | Apply a function to the result of an action.
-- Evaluate the result of the function with 'seq' before it is returned.
(<$!>) :: (Monad m) => (a -> b) -> m a -> m b
function <$!> action = do
  value <- action
  let result = function value
  result `seq` return result

infixl 4 <$!>

-- | 'mapM' with the arguments in the other order.
forM :: (Traversable t, Monad m) => t a -> (a -> m b) -> m (t b)
forM = flip mapM

-- | 'mapM_' with the arguments in the other order.
forM_ :: (Foldable t, Monad m) => t a -> (a -> m b) -> m ()
forM_ = flip mapM_

-- | Run the action if the condition is 'True'.
-- If the condition is 'False', do nothing.
when :: (Applicative f) => Bool -> f () -> f ()
when True action = action
when False _ = pure ()

-- | Run the action if the condition is 'False'.
-- If the condition is 'True', do nothing.
unless :: (Applicative f) => Bool -> f () -> f ()
unless True _ = pure ()
unless False action = action

-- | Fold a structure with a monadic function from left to right.
-- Run the actions in order. Pass the accumulator to the next step.
-- For an empty structure, return the initial value.
foldM :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m b
foldM combine initial values = foldr step return values initial
  where
    step value continue accumulator = combine accumulator value >>= continue

-- | Like 'foldM', but discard the final result.
foldM_ :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m ()
foldM_ combine initial values = void (foldM combine initial values)

-- | Repeat an action without end. As in GHC, an 'Applicative' is sufficient.
forever :: (Applicative f) => f a -> f b
forever action = loop
  where
    loop = action *> loop

-- | Remove one level of monadic structure.
-- This is '>>= id'.
join :: (Monad m) => m (m a) -> m a
join action = action >>= id

-- | Run the action a number of times and collect the results in a list.
-- For a count of zero or less, return the empty list and run nothing.
replicateM :: (Applicative m) => Int -> m a -> m [a]
replicateM count action =
  if count <= 0
    then pure []
    else liftA2 (:) action (replicateM (count - 1) action)

-- | Run the action a number of times and discard the results.
-- For a count of zero or less, run nothing.
replicateM_ :: (Applicative m) => Int -> m a -> m ()
replicateM_ count action =
  if count <= 0
    then pure ()
    else action *> replicateM_ (count - 1) action

-- | Apply the function to pairs from the two lists and run the actions from left to right.
-- Collect the results in a list.
-- Stop at the end of the shorter list.
zipWithM :: (Applicative m) => (a -> b -> m c) -> [a] -> [b] -> m [c]
zipWithM combine (left : lefts) (right : rights) =
  liftA2 (:) (combine left right) (zipWithM combine lefts rights)
zipWithM _ _ _ = pure []

-- | Like 'zipWithM', but discard the results.
zipWithM_ :: (Applicative m) => (a -> b -> m c) -> [a] -> [b] -> m ()
zipWithM_ combine (left : lefts) (right : rights) =
  combine left right *> zipWithM_ combine lefts rights
zipWithM_ _ _ _ = pure ()

-- | Apply the function to each element and run the actions from left to right.
-- Split the pairs of results into two lists.
mapAndUnzipM :: (Applicative m) => (a -> m (b, c)) -> [a] -> m ([b], [c])
mapAndUnzipM function values = unzip <$> traverse function values

-- | Run the action for each element from left to right.
-- Keep the elements for which the action gives 'True'.
filterM :: (Applicative m) => (a -> m Bool) -> [a] -> m [a]
filterM _ [] = pure []
filterM keep (value : values) =
  (\selected rest -> if selected then value : rest else rest) <$> keep value <*> filterM keep values

-- | Give 'pure ()' if the condition is 'True'.
-- Give 'empty' if the condition is 'False'.
guard :: (Alternative f) => Bool -> f ()
guard True = pure ()
guard False = empty

-- | Combine the actions in a structure with 'mplus'.
-- For an empty structure, give 'mzero'.
msum :: (Foldable t, MonadPlus m) => t (m a) -> m a
msum = foldr mplus mzero

-- | Keep the result of the action when it satisfies the predicate. Give
-- 'mzero' when it does not.
mfilter :: (MonadPlus m) => (a -> Bool) -> m a -> m a
mfilter keep action = do
  value <- action
  if keep value then return value else mzero
