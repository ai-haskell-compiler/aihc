{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UnboxedTuples #-}

-- | The lazy state-thread monad. An action runs only when its result or its
-- final state is demanded. Thus a state thread can make a lazy result, such
-- as a list that its consumer reads one element at a time.
module GHC.Internal.Control.Monad.ST.Lazy
  ( ST,
    runST,
    fixST,
    strictToLazyST,
    lazyToStrictST,
    RealWorld,
    stToIO,
  )
where

import GHC.Internal.IO (IO)
import GHC.Internal.IO qualified as Strict (stToIO)
import GHC.Internal.Base (Applicative (..), Functor (..), Monad (..), (.))
import GHC.Prim (RealWorld, State#, realWorld#)
import GHC.Prim.MonadFix (MonadFix (..))
import GHC.Internal.ST qualified as Strict

-- | A lazy state thread. The state is boxed, so an action can give its
-- result before the actions that follow it run.
newtype ST s a = ST (State s -> (a, State s))

-- | The boxed state token.
data State s = S# (State# s)

unST :: ST s a -> State s -> (a, State s)
unST (ST action) = action

instance Functor (ST s) where
  fmap f action =
    ST
      ( \state ->
          let (value, nextState) = unST action state
           in (f value, nextState)
      )

instance Applicative (ST s) where
  pure value = ST (\state -> (value, state))

  function <*> argument =
    ST
      ( \state ->
          let (f, functionState) = unST function state
              (value, resultState) = unST argument functionState
           in (f value, resultState)
      )

  first *> second =
    ST
      ( \state ->
          let (_, nextState) = unST first state
           in unST second nextState
      )

instance Monad (ST s) where
  action >>= next =
    ST
      ( \state ->
          let (value, nextState) = unST action state
           in unST (next value) nextState
      )

  (>>) = (*>)

  return = pure

instance MonadFix (ST s) where
  mfix = fixST

-- | Give an action its own lazy result.
fixST :: (a -> ST s a) -> ST s a
fixST function =
  ST
    ( \state ->
        let result = unST (function value) state
            (value, _) = result
         in result
    )

-- | Run a lazy state thread and return its result.
runST :: (forall s. ST s a) -> a
runST action = runSTRealWorld action

runSTRealWorld :: ST RealWorld a -> a
runSTRealWorld (ST action) =
  case action (S# realWorld#) of
    (value, _) -> value

-- | Convert a strict 'Strict.ST' action to a lazy 'ST' action. The strict
-- action runs when the state that comes before it is demanded.
strictToLazyST :: Strict.ST s a -> ST s a
strictToLazyST (Strict.ST action) =
  ST
    ( \(S# state) ->
        case action state of
          (# nextState, value #) -> (value, S# nextState)
    )

-- | Convert a lazy 'ST' action to a strict 'Strict.ST' action.
lazyToStrictST :: ST s a -> Strict.ST s a
lazyToStrictST (ST action) =
  Strict.ST
    ( \state ->
        case action (S# state) of
          (value, S# nextState) -> (# nextState, value #)
    )

-- | Run a lazy state thread in the 'IO' monad.
stToIO :: ST RealWorld a -> IO a
stToIO = Strict.stToIO . lazyToStrictST
