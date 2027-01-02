-- | The kinds of the two sides of an equality.
module Aihc.Tc.Solve.Equality.Kind
  ( alignProvedKinds,
    keepKindArguments,
    alignFamilyKindArguments,
    alignStuckKinds,
  )
where

import Aihc.Parser.Syntax (SourceSpan)
import Aihc.Tc.Env (TyConFlavor (..), TyConInfo (..))
import Aihc.Tc.Kind (tcTypeKind, unifyKindsAt)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkType)
import Control.Monad (unless, zipWithM, zipWithM_)

-- | Unify the open kinds of two types that a given proves equal.
--
-- The proof compares types up to their kinds. The kind arguments of a
-- poly-kinded type constructor are not visible arguments, thus a proof of
-- @Shape '[] ~ Shape xs@ from the given @xs ~ '[]@ does not relate the
-- kinds. Two equal types have one kind, as in GHC, where the decomposition
-- of @Shape \@k1 '[] ~ Shape \@k xs@ also gives @k1 ~ k@. Without this
-- step, the kind @k1@ of a use of the constructor @ShapeNil@ stays open.
--
-- Only a kind with a meta-variable is unified. A rigid kind can differ, as
-- in a heterogeneous given @a :~~: b@.
alignProvedKinds :: TcType -> TcType -> TcM ()
alignProvedKinds left right
  -- One object has the same kinds as itself.
  | sameObject left right = pure ()
  | typeMentionsMeta left || typeMentionsMeta right = go left right
  | otherwise = pure ()
  where
    go leftType rightType | sameObject leftType rightType = pure ()
    go leftType@(TcTyConApp leftCon leftKinds leftArgs) rightType@(TcTyConApp rightCon rightKinds rightArgs)
      | leftCon == rightCon,
        isKindedTyCon leftType == isKindedTyCon rightType,
        length leftArgs == length rightArgs = do
          -- A type family is not injective. Two applications of a family
          -- with different arguments can be equal because the two reduce
          -- to one type: @Apply (K f g) x@ and @Apply f (Apply g x)@. The
          -- arguments at one position are then not equal types, and their
          -- kinds can differ. Only the two applications have one kind.
          -- The arguments after the family arity are the arguments of an
          -- application spine, and they are related.
          arity <- familyArity leftCon
          case arity of
            Just count
              | not (and (zipWith sameType (take count leftArgs) (take count rightArgs))) -> do
                  alignLeaves (TcTyConApp leftCon leftKinds (take count leftArgs)) (TcTyConApp rightCon rightKinds (take count rightArgs))
                  zipWithM_ go (drop count leftArgs) (drop count rightArgs)
            _ -> do
              mapM_ (uncurry unifyOpen) (pairedKindArguments leftKinds rightKinds)
              zipWithM_ go leftArgs rightArgs
    go (TcFunTy leftArg leftResult) (TcFunTy rightArg rightResult) =
      go leftArg rightArg >> go leftResult rightResult
    -- A partial application keeps the kind arguments of its constructor:
    -- @Const \@k a@ in @All (Const a)@.
    go (TcAppTy leftFunction leftArg) (TcAppTy rightFunction rightArg) =
      go leftFunction rightFunction >> go leftArg rightArg
    go leftLeaf rightLeaf = alignLeaves leftLeaf rightLeaf
    alignLeaves leftLeaf rightLeaf
      | sameType leftLeaf rightLeaf = pure ()
      | otherwise = do
          leftKind <- tcTypeKind leftLeaf >>= zonkType
          rightKind <- tcTypeKind rightLeaf >>= zonkType
          unifyOpen leftKind rightKind
    -- The arity of a type family. A different type constructor gives
    -- 'Nothing'.
    familyArity tyCon = do
      maybeInfo <- lookupTypeFamilyByIdentity tyCon
      pure $ case maybeInfo of
        Just info | tciFlavor info == TypeFamilyTyCon -> Just (tciArity info)
        _ -> Nothing
    unifyOpen leftKind rightKind = unless (sameObject leftKind rightKind) $ do
      leftKind' <- zonkType leftKind
      rightKind' <- zonkType rightKind
      unless (sameType leftKind' rightKind' || not (typeMentionsMeta leftKind' || typeMentionsMeta rightKind')) $
        unifyKindsAt Nothing leftKind' rightKind'

-- | Give the parts of a rewritten type the kind arguments of the written
-- type. A part that one of the given source types replaces stays as it is.
--
-- This is correct only if each rewrite gives a type with the same kind.
-- With the given @a ~~ b@ for @a :: k@ and @b :: j@, the type @T \@k a@
-- becomes @T \@j b@.
keepKindArguments :: [TcType] -> TcType -> TcType -> TcType
keepKindArguments sources = go
  where
    go written rewritten
      | any (equalType written) sources = rewritten
      | otherwise = case (written, rewritten) of
          (TcTyConApp tyCon kindArguments arguments, TcTyConApp tyCon' kindArguments' arguments')
            | tyCon == tyCon',
              length kindArguments == length kindArguments',
              length arguments == length arguments' ->
                TcTyConApp tyCon' kindArguments (zipWith go arguments arguments')
          (TcFunTy argument result, TcFunTy argument' result') -> TcFunTy (go argument argument') (go result result')
          (TcAppTy function argument, TcAppTy function' argument') -> TcAppTy (go function function') (go argument argument')
          _ -> rewritten

-- | Whether two applications of a type family are the same type. When
-- they differ only in open kind arguments, unify these kind arguments
-- first.
--
-- The two sides of an equality have one kind. The kind of @Any \@k@ is
-- @k@, thus @Any \@k1 ~ Any \@k2@ gives @k1 ~ k2@, as in GHC. Without
-- this step, two signatures that each write @MutVar# RealWorld Any@ give
-- two applications of @Any@ with different open levities in their kinds.
-- Nothing else relates these levities before the module boundary
-- defaults them, thus the equality of the two types stays unsolved.
--
-- The step applies only when the visible arguments are the same. A rigid
-- kind argument that differs from the other side does not unify.
alignFamilyKindArguments :: Maybe SourceSpan -> TcType -> TcType -> TcM Bool
alignFamilyKindArguments loc left right
  | sameType left right = pure True
  | otherwise = case (left, right) of
      (TcTyConApp leftCon leftKinds leftArguments, TcTyConApp rightCon rightKinds rightArguments)
        | leftCon == rightCon,
          length leftArguments == length rightArguments,
          and (zipWith sameType leftArguments rightArguments),
          all openOrSame pairs -> do
            mapM_ (uncurry (unifyKindsAt loc)) [(leftKind, rightKind) | (leftKind, rightKind) <- pairs, not (sameType leftKind rightKind)]
            sameType <$> zonkType left <*> zonkType right
        where
          pairs = pairedKindArguments leftKinds rightKinds
      _ -> pure False
  where
    openOrSame (leftKind, rightKind) =
      sameType leftKind rightKind || typeMentionsMeta leftKind || typeMentionsMeta rightKind

-- | Unify the open kinds of the two sides of an equality that waits for a
-- type family application. The result says whether a kind meta-variable
-- got a solution.
--
-- The two sides of an equality have one kind. An equation can match only
-- when it knows the kind arguments of the application. Thus the kind of the
-- other side can be necessary to reduce the application. With
-- @FromInteger :: Natural -> k@, the wanted @FromInteger \@k0 1 ~ FromEnum
-- x@ gives @k0 := Natural@. As in GHC, the wanted @Sing \@k0 (FromInteger
-- \@k0 1) ~ SNat (FromEnum x)@ gives this wanted as one of its parts.
--
-- Only an open kind at the same position of the two kinds gets a solution.
-- Rigid kinds that differ give no error here, because a given can prove
-- that they are equal.
--
-- An application without kind arguments, as a constructor @D@ in the
-- declaration group of a family that reduces to @D a@, gets new kind
-- meta-variables each time that its kind is read. The unification of a
-- variable with such a new variable tells nothing about the kind, thus it
-- is not progress. Otherwise the solver would try the equality again
-- without end.
alignStuckKinds :: Maybe SourceSpan -> TcType -> TcType -> TcM Bool
alignStuckKinds loc left right
  | hasOpenKindArgument left || hasOpenKindArgument right = do
      boundary <- getUniqueBoundary
      leftKind <- tcTypeKind left
      rightKind <- tcTypeKind right
      -- The kind of the right side can solve a meta-variable of the left.
      goZonked (>= boundary) leftKind rightKind
  | otherwise = pure False
  where
    hasOpenKindArgument ty =
      case ty of
        TcTyConApp _ kindArguments _ -> any typeMentionsMeta kindArguments
        TcKindedTyCon _ kindArguments -> any typeMentionsMeta kindArguments
        TcAppTy function _ -> hasOpenKindArgument function
        _ -> False
    go isNew leftKind rightKind
      | sameType leftKind rightKind = pure False
      | otherwise =
          case (leftKind, rightKind) of
            (TcMetaTv leftMeta, TcMetaTv rightMeta)
              -- The older variable can get the solution when only the new one
              -- is tracked. Thus it must not belong to an outer scope.
              | isNew leftMeta || isNew rightMeta -> do
                  untouchable <- (||) <$> isUntouchableMeta leftMeta <*> isUntouchableMeta rightMeta
                  unless untouchable (unifyKindsAt loc leftKind rightKind)
                  pure False
            (TcMetaTv unique, _) -> solve isNew unique rightKind
            (_, TcMetaTv unique) -> solve isNew unique leftKind
            (TcTyConApp leftCon _ leftArguments, TcTyConApp rightCon _ rightArguments)
              | leftCon == rightCon,
                length leftArguments == length rightArguments -> do
                  isFamily <- isTypeFamilyTyCon
                  if isFamily leftCon then pure False else goAll isNew leftArguments rightArguments
            (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
              goAll isNew [leftArgument, leftResult] [rightArgument, rightResult]
            _ -> pure False
    goAll isNew leftKinds rightKinds = or <$> zipWithM (goZonked isNew) leftKinds rightKinds
    -- An earlier pair can solve a meta-variable of this pair.
    goZonked isNew leftKind rightKind = do
      leftKind' <- zonkType leftKind
      rightKind' <- zonkType rightKind
      go isNew leftKind' rightKind'
    solve isNew unique kind = do
      untouchable <- isUntouchableMeta unique
      if untouchable || metaOccursIn unique kind
        then pure False
        else not (isNew unique) <$ unifyKindsAt loc (TcMetaTv unique) kind
