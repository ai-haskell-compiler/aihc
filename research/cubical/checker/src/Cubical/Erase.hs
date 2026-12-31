-- | The rules for run-time code, and the change of a term to run-time code.
--
-- The rules are those of Abel, Danielsson, and Vezzosi in "Compiling Programs
-- with Erased Univalence". A type has no content at run time, but it must
-- frequently obey the rules for run-time code. If not, a change of the type
-- could need work at run time, and 'Coe' would not be equal to its value.
module Cubical.Erase
  ( eraseTerm,
  )
where

import Control.Monad (unless, void, when)
import Cubical.Code
import Cubical.Core
import Cubical.Signature
import Data.Map.Strict qualified as Map

-- | The binders around a term. The first one is the nearest.
data Binder
  = Variable Mode Hint
  | Interval

-- | The code of a closed term, or the reason that the term cannot run.
eraseTerm :: Signature -> Term -> Either [String] Code
eraseTerm signature = go []
  where
    go :: [Binder] -> Term -> Either [String] Code
    go binders term =
      case term of
        Bound index ->
          case drop index binders of
            Variable Run _ : _ -> Right (Local (length [() | Variable Run _ <- take index binders]))
            Variable Erased (Hint name) : _ -> fault ("The variable `" <> name <> "` is erased.")
            _ -> error "aihc-cubical: a term variable has no binder"
        Free _ -> error "aihc-cubical: the term to erase is not closed"
        Global name ->
          case Map.lookup name (entries signature) of
            Just (Definition _ _ Nothing) -> fault ("The definition `" <> name <> "` is erased.")
            _ -> Right (Call name)
        Universe _ -> Right Token
        Pi mode hint domain codomain -> do
          when (mode == Run) $ runs binders domain
          runs (Variable mode hint : binders) (body codomain)
          Right Token
        Lam mode hint@(Hint name) scope -> Function mode name <$> go (Variable mode hint : binders) (body scope)
        App mode function argument -> Apply <$> go binders function <*> argumentCode binders (mode, argument)
        Sigma hint left right -> do
          runs binders left
          runs (Variable Run hint : binders) (body right)
          Right Token
        Pair left right -> Both <$> go binders left <*> go binders right
        First pair -> FirstPart <$> go binders pair
        Second pair -> SecondPart <$> go binders pair
        Path _ line left right -> do
          runs (Interval : binders) (body line)
          runs binders left
          runs binders right
          Right Token
        -- At run time, a path has the same value at each point.
        PathLam _ scope -> go (Interval : binders) (body scope)
        PathApp _ _ path _ -> go binders path
        Data name parameters -> do
          let modes = [mode | (mode, _, _) <- dataParameters (lookupData signature name)]
          mapM_ (argumentCode binders) (zip modes parameters)
          Right Token
        Con name _ arguments dims -> do
          unless (null dims) $ fault ("`" <> name <> "` is a constructor of paths.")
          let modes = map argMode (conArguments (snd (lookupConstructor signature name)))
          Make name <$> traverse (argumentCode binders) (zip modes arguments)
        Elim name _ motive methods value
          -- The value of a partial data type must be evaluated, because its
          -- evaluation possibly does not stop.
          | null constructors, not (dataPartial info) -> Right Unreachable
          | otherwise -> do
              -- Here `hcom` is a value, and its result is a `coe` along the motive.
              when (dataHigher info) $
                note ("The result type of `elim` for `" <> name <> "` must be run-time code.") (runs binders motive)
              methods' <-
                sequence
                  [ Method (conName constructor) (results constructor) <$> go binders method
                  | (constructor, method) <- zip constructors methods,
                    null (conDims constructor)
                  ]
              Fold methods' <$> go binders value
          where
            info = lookupData signature name
            constructors = dataConstructors info
        Coe _ _ _ line value -> do
          note "The type line of a `coe` that runs must be run-time code." (runs (Interval : binders) (body line))
          go binders value
        HCom _ _ ty tubes base -> do
          note "The type of a `hcom` that runs must be run-time code." (runs binders ty)
          mapM_ (runs (Interval : binders) . body . snd) tubes
          go binders base
        Glue _ _ -> fault "`Glue` is a type that only erased code can use."
        GlueTerm _ _ -> fault "`glue` makes a value that only erased code can use."
        Unglue _ _ -> fault "`unglue` is an operation that only erased code can use."

    runs binders = void . go binders
    argumentCode binders (mode, argument) =
      case mode of
        Run -> Just <$> go binders argument
        Erased -> Right Nothing
    body (Scope term) = term
    fault reason = Left [reason]
    -- Give more information about the innermost position of the fault.
    note text = either (\reasons -> Left (if length reasons > 1 then reasons else reasons <> [text])) Right
    results constructor =
      [ case argMode argument of
          Run -> ResultOf index (functions (argType argument))
          Erased -> ErasedResult
      | (index, argument) <- zip [0 ..] (conArguments constructor),
        argRecursive argument
      ]

-- | The modes of the arguments that a recursive argument has. Its type is below
-- the parameters and the arguments before it.
functions :: Term -> [Mode]
functions term =
  case term of
    Lam _ _ (Scope body) -> functions body
    Path _ (Scope line) _ _ -> functions line
    Pi mode _ _ (Scope codomain) -> mode : functions codomain
    _ -> []
