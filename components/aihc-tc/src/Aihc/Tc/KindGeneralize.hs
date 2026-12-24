{-# LANGUAGE OverloadedStrings #-}

-- | The generalization of open kind meta variables to kind variables.
--
-- A declaration, an instance head, and a deriving plan use the same rules.
-- Thus the instance checker and the deriving plan give the same kinds to the
-- same head.
module Aihc.Tc.KindGeneralize
  ( GeneralizedKindMetas (..),
    generalizeKindMetas,
    generalizeKindMetasExcept,
    generalizeMetasOfKinds,
    reservedKindMetas,
  )
where

import Aihc.Tc.Env (TyConInfo (..))
import Aihc.Tc.Generalize (collectMetaVars)
import Aihc.Tc.Kind (closedDataKind, kindMentionsMeta, quantifiableKind, zonkKind)
import Aihc.Tc.Monad
import Aihc.Tc.Types
import Control.Monad (forM, void)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

-- | Which open kind meta-variables a binder quantifies.
data GeneralizedKindMetas
  = -- | Only the metas that the declaration allocated. A use-site meta
    -- can still get a solution from the rest of the declaration.
    DeclarationKindMetas
  | -- | Also the metas of the use sites in the declaration. An instance
    -- head or a top-level signature is complete after its check, so a kind
    -- argument that it leaves open is a kind variable of it: in
    -- @instance Category (Rift p p)@ the middle kind of @p@ is free.
    AllKindMetas
  deriving (Eq)

-- | Skolemize the open kind metas of the kinds of these type variables.
generalizeKindMetas :: GeneralizedKindMetas -> [TyVarId] -> TcM ()
generalizeKindMetas = generalizeKindMetasExcept []

-- | 'generalizeKindMetas', except for the given meta-variables, which
-- stay open.
generalizeKindMetasExcept :: [Unique] -> GeneralizedKindMetas -> [TyVarId] -> TcM ()
generalizeKindMetasExcept excluded scope variables = do
  variableKinds <- mapM (zonkKind . tvKind) variables
  void (generalizeMetasOfKinds excluded scope variableKinds)

-- | Skolemize the open kind metas of these kinds and return the new kind
-- variables.
generalizeMetasOfKinds :: [Unique] -> GeneralizedKindMetas -> [TcType] -> TcM [TyVarId]
generalizeMetasOfKinds excluded scope kindTypes = do
  kinds <- getKinds
  let candidates = zip [0 :: Int ..] (filter (`notElem` excluded) (nub (concatMap collectMetaVars kindTypes)))
  -- An empty candidate list needs no scan of the component's kinds.
  if null candidates
    then pure []
    else do
      reserved <- reservedKindMetas
      fmap concat . forM candidates $ \(index, Unique meta) -> do
        metaKind <- readMetaTvKind (Unique meta) >>= zonkKind
        tracked <- isTrackedKindMeta (Unique meta)
        let quantified = tracked || scope == AllKindMetas
        if quantified && (quantifiableKind kinds metaKind || closedDataKind metaKind || isKindVariable metaKind) && not (IntSet.member meta reserved)
          then do
            variable <- freshSkolemTvOfKind ("k" <> T.pack (show index)) metaKind
            writeMetaTv (Unique meta) (TcTyVar variable)
            pure [variable]
          else pure []
  where
    -- A meta of the kind @k@ is a variable too. In @instance C ('Const
    -- (n :: a))@ with @newtype Const a (b :: k) = Const a@, the constructor
    -- has the arguments @k@, @a@, and @b@. The instance quantifies @k@ and
    -- @b :: k@, as in GHC.
    isKindVariable metaKind =
      case metaKind of
        TcTyVar _ -> True
        _ -> False

-- | The kind meta-variables the component's own type constructors still
-- hold in their kind schemes, as they stand now. Unification rewrites
-- them as the module is checked, so this is read afresh each time rather
-- than snapshotted. A scheme with no meta-variable has nothing to give.
-- Most schemes are such, so they are not zonked: each instance of the
-- component asks this question again.
reservedKindMetas :: TcM IntSet
reservedKindMetas = do
  keys <- getComponentTyCons
  tyCons <- getsDeclarations tcsGlobalTyCons
  let owned = Map.restrictKeys tyCons keys
  kinds <- mapM zonkKind (filter kindMentionsMeta (map (typeSchemeBody . tciKindScheme) (Map.elems owned)))
  pure (IntSet.fromList [key | Unique key <- concatMap collectMetaVars kinds])
