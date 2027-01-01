{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Prim.Base
  ( List (..),
    String,
    Maybe (..),
    Applicative (..),
    Functor (..),
    Monad (..),
    IO (..),
    divInt#,
    bindIO,
    returnIO,
    thenIO,
  )
where

import GHC.Prim (RealWorld, State#, divInt#)
import GHC.Prim.IO (IO (..))
import GHC.Types (Char, List (..), Type)

-- | A list of characters. Text values use this type.
type String = [Char]

-- | A value that can be absent. Use it for a result that can fail.
data Maybe a
  = -- | No value.
    Nothing
  | -- | A value of type @a@.
    Just a

-- | A type constructor that supports the application of a function to the
-- values inside it. An instance must obey these laws:
--
-- > fmap id == id
-- > fmap (f . g) == fmap f . fmap g
class Functor (f :: Type -> Type) where
  -- | Apply a function to each value inside the structure. The shape of the
  -- structure does not change.
  fmap :: (a -> b) -> f a -> f b

  -- | Replace each value inside the structure with the given value.
  (<$) :: a -> f b -> f a
  value <$ functor = fmap (\_ -> value) functor

infixl 4 <$

-- | A functor that can hold a plain value and can apply a function that is
-- inside the structure. An instance must obey these laws:
--
-- > pure id <*> v == v
-- > pure (.) <*> u <*> v <*> w == u <*> (v <*> w)
-- > pure f <*> pure x == pure (f x)
-- > u <*> pure y == pure ($ y) <*> u
class (Functor f) => Applicative (f :: Type -> Type) where
  -- | Put a value into the structure with no other effect.
  pure :: a -> f a

  -- | Apply the function inside the first structure to the value inside the
  -- second structure. Do the effects from left to right.
  (<*>) :: f (a -> b) -> f a -> f b

  -- | Do the first action, then the second action. Return the result of the
  -- second action.
  (*>) :: f a -> f b -> f b

  -- | Do the first action, then the second action. Return the result of the
  -- first action.
  (<*) :: f a -> f b -> f a

  -- | Apply a function of two arguments to the values inside two structures.
  -- Do the effects from left to right.
  liftA2 :: (a -> b -> c) -> f a -> f b -> f c
  {-# MINIMAL pure, ((<*>) | liftA2) #-}
  (<*>) = liftA2 (\function -> function)
  first *> second = fmap (\_ value -> value) first <*> second
  liftA2 function left right = fmap function left <*> right
  first <* second = fmap (\value _ -> value) first <*> second

infixl 4 <*>, *>, <*

-- | An applicative functor whose next action can depend on the result of the
-- previous action. An instance must obey these laws:
--
-- > return a >>= k == k a
-- > m >>= return == m
-- > m >>= (\x -> k x >>= h) == (m >>= k) >>= h
class (Applicative m) => Monad (m :: Type -> Type) where
  -- | Do the first action. Give its result to the function. Then do the
  -- action that the function returns.
  (>>=) :: m a -> (a -> m b) -> m b

  -- | Do the first action. Then do the second action. The second action does
  -- not use the result of the first action.
  (>>) :: m a -> m b -> m b

  -- | Put a value into the monad. It has the same meaning as 'pure'.
  return :: a -> m a
  action >> next = action >>= \_ -> next
  return = pure

infixl 1 >>=, >>

instance Functor IO where
  fmap f (IO action) =
    IO
      ( \state ->
          case action state of
            (# nextState, value #) -> (# nextState, f value #)
      )

instance Applicative IO where
  pure = returnIO

  IO function <*> IO argument =
    IO
      ( \state ->
          case function state of
            (# functionState, f #) ->
              case argument functionState of
                (# resultState, value #) -> (# resultState, f value #)
      )

instance Monad IO where
  (>>=) = bindIO
  {-# INLINE (>>=) #-}
  (>>) = thenIO
  {-# INLINE (>>) #-}
  return = returnIO
  {-# INLINE return #-}

-- | Do an IO action. Give its result to the function.
-- Then do the IO action that the function returns.
bindIO :: IO a -> (a -> IO b) -> IO b
bindIO (IO action) next =
  IO
    ( \state ->
        case action state of
          (# nextState, value #) ->
            case next value of
              IO nextAction -> nextAction nextState
    )
{-# INLINE bindIO #-}

-- | Do the first IO action. Then do the second IO action.
-- The result of the first action is not used.
thenIO :: IO a -> IO b -> IO b
thenIO (IO action) (IO nextAction) =
  IO
    ( \state ->
        case action state of
          (# nextState, _ #) -> nextAction nextState
    )
{-# INLINE thenIO #-}

-- | Make an IO action that returns the given value.
-- The action has no other effect.
returnIO :: a -> IO a
returnIO value = IO (returnIOState value)
{-# INLINE returnIO #-}

returnIOState :: a -> State# RealWorld -> (# State# RealWorld, a #)
returnIOState value state = (# state, value #)
