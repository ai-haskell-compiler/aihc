{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The body of a worker that returns the fields of its result.
module Aihc.Fc.WorkerWrapper.Return
  ( returnFields,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.Views (collectSpine)
import Aihc.Fc.WorkerWrapper.Fresh (FreshM, fresh)
import Aihc.Fc.WorkerWrapper.Result
  ( Component (..),
    FieldShape (..),
    Payload (..),
    ResultProduct (..),
    Returned (..),
    Shape (..),
    SumAlternative (..),
    construct,
  )
import Aihc.Fc.WorkerWrapper.Tail (joinWith, tailJoins)
import Control.Monad (zipWithM)
import Data.Either (rights)
import Data.List.NonEmpty qualified as NE
import Data.Set (Set)
import Data.Set qualified as Set

-- | Each tail of the worker returns the fields of the constructor. A
-- tail that is the constructor gives its arguments. Another tail is
-- taken apart by a case.
returnFields :: Name -> Type -> ResultProduct -> Maybe Type -> Expr -> FreshM Expr
returnFields workerName result resultShape returnedRep =
  case resultShape of
    ResultProduct con arguments fields returned -> \body -> returnProduct result con arguments fields returned returnedRep (tailJoins body) body
    ResultNested tupleCon _ components returnedCon returnedArguments returnedType -> \body -> returnNested workerName tupleCon components returnedCon returnedArguments returnedType returnedRep (tailJoins body) body
    ResultSum alternatives sumArguments returnedType -> \body -> returnSum workerName result alternatives sumArguments returnedType returnedRep (tailJoins body) body

-- | The tails of an expression of the worker, each changed by the given
-- function. A call that the predicate keeps and a call of a join point
-- return the fields already.
returnTails :: (Name -> Bool) -> Type -> Maybe Type -> Set Name -> (Expr -> FreshM Expr) -> Expr -> FreshM Expr
returnTails keepsCall returnedType returnedRep joins returnTail = go
  where
    go expr =
      case expr of
        ExAbsurd scrutinee _ -> pure (ExAbsurd scrutinee returnedType)
        ExCase scrutinee binder (NE.toList -> alternatives) -> caseFromList scrutinee binder returnedType <$> traverse (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> go (altRhs alternative)) alternatives
        -- A join point returns the fields too, and its calls stay.
        ExLet bind body
          | Just joined <- joinWith go returnedRep returnedType joins bind -> ExLet <$> joined <*> go body
        ExLet bind body -> ExLet bind <$> go body
        ExRec binds body -> ExRec binds <$> go body
        _
          | (ExVar head', _) <- collectSpine expr,
            keepsCall head' || Set.member head' joins ->
              pure expr
          | otherwise -> returnTail expr

returnSum :: Name -> Type -> [SumAlternative] -> [Type] -> Type -> Maybe Type -> Set Name -> Expr -> FreshM Expr
returnSum workerName result alternatives sumArguments returnedType returnedRep joins = returnTails (== workerName) returnedType returnedRep joins returnTail
  where
    returnTail expr
      | (ExVar head', spine) <- collectSpine expr,
        found : _ <- [alternative | alternative@(SumAlternative _ (Shape con _ _) _) <- alternatives, con == head'] =
          alternativeValue found (rights spine)
      | otherwise = do
          caseBinder <- (`Binder` result) <$> fresh "result"
          caseFromList expr (Just caseBinder) returnedType <$> traverse takeAlternative alternatives
    takeAlternative alternative@(SumAlternative _ (Shape con _ fields) _) = do
      binders <- traverse (\(FieldShape ty _ _) -> (`Binder` ty) <$> fresh "field") fields
      Alt (AltData con) [] binders <$> alternativeValue alternative (map (ExVar . binderName) binders)
    alternativeValue (SumAlternative sumCon (Shape _ _ fields) payload) values = do
      (wrap, flat) <- takeFields returnedType fields values
      pure . wrap . construct sumCon sumArguments $ case (payload, flat) of
        (PayloadTuple tupleCon arguments, _) -> [construct tupleCon arguments flat]
        (PayloadField _, _) -> flat

returnProduct :: Type -> Name -> [Type] -> [(Type, Type)] -> Returned -> Maybe Type -> Set Name -> Expr -> FreshM Expr
returnProduct result con arguments fields returned returnedRep joins = returnTails (const False) returnedType returnedRep joins returnTail
  where
    returnedType = case (returned, fields) of
      (ReturnTuple _ ty, _) -> ty
      (ReturnField, (ty, _) : _) -> ty
      (ReturnField, []) -> result
    returnTail expr
      | (ExVar head', spine) <- collectSpine expr,
        head' == con,
        length (rights spine) == length fields =
          pure (returnedValue con arguments fields returned (rights spine))
      | otherwise = do
          binders <- traverse (\(ty, _) -> (`Binder` ty) <$> fresh "field") fields
          caseBinder <- (`Binder` result) <$> fresh "result"
          pure (caseFromList expr (Just caseBinder) returnedType [Alt (AltData con) [] binders (returnedValue con arguments fields returned (map (ExVar . binderName) binders))])

-- | Each tail of the worker returns the larger tuple. A tail that is the
-- tuple gives its components, with the fields of each product in place
-- of the product: the arguments of the constructor, or the binders of
-- a case on an evaluated value. Another tail, such as a recursive
-- call, is taken apart by a case.
returnNested :: Name -> Name -> [Component] -> Name -> [Type] -> Type -> Maybe Type -> Set Name -> Expr -> FreshM Expr
returnNested workerName tupleCon components returnedCon returnedArguments returnedType returnedRep joins = returnTails (== workerName) returnedType returnedRep joins returnTail
  where
    returnTail expr
      | (ExVar head', spine) <- collectSpine expr,
        head' == tupleCon,
        length (rights spine) == length components =
          flatten (rights spine)
      | otherwise = do
          binders <- traverse (\(Component ty _ _) -> (`Binder` ty) <$> fresh "component") components
          inner <- flatten (map (ExVar . binderName) binders)
          pure (caseFromList expr Nothing returnedType [Alt (AltData tupleCon) [] binders inner])
    flatten values = do
      pieces <- zipWithM piece components values
      pure (foldr (\(wrap, _) inner -> wrap inner) (construct returnedCon returnedArguments (concatMap snd pieces)) pieces)
    piece (Component _ _ shape) value = maybe (pure (id, [value])) (\taken -> takeShape returnedType taken value) shape

-- | What the worker returns for the fields. A result with one field
-- gives one value, so the last case does not happen.
returnedValue :: Name -> [Type] -> [(Type, Type)] -> Returned -> [Expr] -> Expr
returnedValue con arguments fields returned values =
  case (returned, values) of
    (ReturnTuple tupleCon _, _) -> construct tupleCon (map snd fields <> map fst fields) values
    (ReturnField, [value]) -> value
    (ReturnField, _) -> construct con arguments values

-- | The fields of a product: the arguments of the constructor, or
-- the binders of a case on the value. A nested product in a field
-- is taken apart in the same way.
takeShape :: Type -> Shape -> Expr -> FreshM (Expr -> Expr, [Expr])
takeShape returnedType (Shape con _ fields) value
  | (ExVar head', spine) <- collectSpine value,
    head' == con,
    length (rights spine) == length fields =
      takeFields returnedType fields (rights spine)
  | otherwise = do
      binders <- traverse (\(FieldShape ty _ _) -> (`Binder` ty) <$> fresh "field") fields
      (wrap, values) <- takeFields returnedType fields (map (ExVar . binderName) binders)
      pure (\inner -> caseFromList value Nothing returnedType [Alt (AltData con) [] binders (wrap inner)], values)

takeFields :: Type -> [FieldShape] -> [Expr] -> FreshM (Expr -> Expr, [Expr])
takeFields returnedType fields values = do
  results <- zipWithM (\(FieldShape _ _ nested) value -> maybe (pure (id, [value])) (\shape -> takeShape returnedType shape value) nested) fields values
  pure (foldr ((.) . fst) id results, concatMap snd results)
