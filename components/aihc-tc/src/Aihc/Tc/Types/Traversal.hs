
-- | The walks over the parts of a type, and the variables that a type or a
-- predicate mentions.
module Aihc.Tc.Types.Traversal
  ( metaOccursIn,
    foldMapTypeParts,
    foldMapPredParts,
    traversePredParts,
    mapPredTypes,
    anyTypePart,
    anyPredPart,
    typeMetas,
    predMetas,
    typeFreeTyVars,
    predFreeTyVars,
    typeMentionsMeta,
    predicateMentionsMeta,
    isUnknownConstraint,
    typeMentionsTyVar,
    typesMentionedUniques,
    tyVarUniquesOf,
    predicateMentionsTyVar,
    kindMentionsUnique,
  )
where

import Aihc.Tc.Types.Core (Pred (..), TcType (..), TyVarId (..), Unique (..), sameTyVar, tvKind)
import Data.Functor.Identity (Identity (..))
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Monoid (Any (..))
import Data.Set (Set)
import Data.Set qualified as Set

-- | Occurs check: does meta-variable u appear in the type?
metaOccursIn :: Unique -> TcType -> Bool
metaOccursIn u = go
  where
    go (TcMetaTv u') = u == u'
    go TcArrowTy = False
    go (TcTyLit _) = False
    go (TcTyVar _) = False
    go (TcKindedTyCon _ kindArgs) = any go kindArgs
    go (TcTyConApp _ kindArgs args) = any go kindArgs || any go args
    go (TcFunTy a b) = go a || go b
    go (TcForAllTy _ body) = go body
    go (TcQualTy preds body) = any goPred preds || go body
    go (TcAppTy f a) = go f || go a

    goPred (ClassPredApp _ classKindArguments args) = any go (classKindArguments <> args)
    goPred (EqPred a b) = go a || go b
    goPred (IParamPred _ payload) = go payload
    goPred (IrredPred constraint) = go constraint
    goPred (QuantifiedPred variables antecedents consequent) =
      any (go . tvKind) variables || any goPred antecedents || goPred consequent

-- | Combine the results of the direct parts of a type. The parts are the
-- predicates of a context and the types, with the kind arguments of a type
-- constructor. The kind of a variable is not a part.
--
-- A function that collects something from a type has a case for each form
-- that it treats in a special way, and uses this function for the other
-- forms. A new form of 'TcType' then changes only this function.
foldMapTypeParts :: (Monoid result) => (Pred -> result) -> (TcType -> result) -> TcType -> result
foldMapTypeParts ofPred ofType ty =
  case ty of
    TcTyVar {} -> mempty
    TcMetaTv {} -> mempty
    TcArrowTy -> mempty
    TcTyLit {} -> mempty
    TcTyConApp _ kindArguments arguments -> foldMap ofType kindArguments <> foldMap ofType arguments
    TcFunTy argument result -> ofType argument <> ofType result
    TcForAllTy _ body -> ofType body
    TcQualTy predicates body -> foldMap ofPred predicates <> ofType body
    TcAppTy function argument -> ofType function <> ofType argument
{-# INLINE foldMapTypeParts #-}

-- | Combine the results of the direct parts of a predicate. The variables
-- of a quantified predicate are not parts. See 'foldMapTypeParts'.
foldMapPredParts :: (Monoid result) => (Pred -> result) -> (TcType -> result) -> Pred -> result
foldMapPredParts ofPred ofType predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> foldMap ofType classKindArguments <> foldMap ofType arguments
    EqPred left right -> ofType left <> ofType right
    IParamPred _ payload -> ofType payload
    IrredPred constraint -> ofType constraint
    QuantifiedPred _ antecedents consequent -> foldMap ofPred antecedents <> ofPred consequent
{-# INLINE foldMapPredParts #-}

-- | Rewrite the parts of a predicate: the variables that it binds, the kind
-- arguments of its classes, and its types. A quantified predicate also has
-- the parts of its antecedents and of its consequent.
traversePredParts :: (Applicative f) => (TyVarId -> f TyVarId) -> (TcType -> f TcType) -> (TcType -> f TcType) -> Pred -> f Pred
traversePredParts onVariable onKindArgument onType = go
  where
    go predicate =
      case predicate of
        ClassPredApp className classKindArguments arguments -> ClassPredApp className <$> traverse onKindArgument classKindArguments <*> traverse onType arguments
        EqPred left right -> EqPred <$> onType left <*> onType right
        IParamPred name payload -> IParamPred name <$> onType payload
        IrredPred constraint -> IrredPred <$> onType constraint
        QuantifiedPred variables antecedents consequent -> QuantifiedPred <$> traverse onVariable variables <*> traverse go antecedents <*> go consequent
{-# INLINE traversePredParts #-}

-- | Rewrite the types of a predicate, but not the kinds of the variables
-- that it binds. See 'traversePredParts'.
mapPredTypes :: (TcType -> TcType) -> Pred -> Pred
mapPredTypes onType = runIdentity . traversePredParts pure (Identity . onType) (Identity . onType)
{-# INLINE mapPredTypes #-}

-- | Whether one of the direct parts of a type has a property. See
-- 'foldMapTypeParts'.
anyTypePart :: (Pred -> Bool) -> (TcType -> Bool) -> TcType -> Bool
anyTypePart ofPred ofType = getAny . foldMapTypeParts (Any . ofPred) (Any . ofType)
{-# INLINE anyTypePart #-}

-- | Whether one of the direct parts of a predicate has a property. See
-- 'foldMapPredParts'.
anyPredPart :: (Pred -> Bool) -> (TcType -> Bool) -> Pred -> Bool
anyPredPart ofPred ofType = getAny . foldMapPredParts (Any . ofPred) (Any . ofType)
{-# INLINE anyPredPart #-}

-- | The meta-variables of a type, with the meta-variables of its kind
-- arguments. A meta-variable can occur more than one time.
typeMetas :: TcType -> [Unique]
typeMetas ty =
  case ty of
    TcMetaTv unique -> [unique]
    _ -> foldMapTypeParts predMetas typeMetas ty

-- | The meta-variables of a predicate. See 'typeMetas'.
predMetas :: Pred -> [Unique]
predMetas = foldMapPredParts predMetas typeMetas

-- | The uniques of the type variables of a type that no forall of the type
-- binds.
typeFreeTyVars :: TcType -> Set Unique
typeFreeTyVars ty =
  case ty of
    TcTyVar tyVar -> Set.insert (tvUnique tyVar) (typeFreeTyVars (tvKind tyVar))
    TcForAllTy tyVar body -> Set.delete (tvUnique tyVar) (typeFreeTyVars body)
    _ -> foldMapTypeParts predFreeTyVars typeFreeTyVars ty

-- | The uniques of the type variables of a predicate that no quantifier of
-- the predicate binds.
predFreeTyVars :: Pred -> Set Unique
predFreeTyVars predicate =
  case predicate of
    QuantifiedPred variables antecedents consequent ->
      foldr
        (Set.delete . tvUnique)
        (Set.unions (predFreeTyVars consequent : map predFreeTyVars antecedents))
        variables
    _ -> foldMapPredParts predFreeTyVars typeFreeTyVars predicate

-- | Whether a type mentions a meta-variable, without building the list of
-- them. A caller that only asks whether there are any pays for the walk
-- alone; 'Aihc.Tc.Generalize.collectMetaVars' answers the same question
-- with a list, and these two must agree on where they look.
typeMentionsMeta :: TcType -> Bool
typeMentionsMeta ty =
  case ty of
    TcMetaTv {} -> True
    TcTyVar {} -> False
    TcArrowTy -> False
    TcTyLit {} -> False
    TcKindedTyCon _ kindArguments -> any typeMentionsMeta kindArguments
    TcTyConApp _ kindArguments arguments -> any typeMentionsMeta kindArguments || any typeMentionsMeta arguments
    TcFunTy argument result -> typeMentionsMeta argument || typeMentionsMeta result
    TcForAllTy _ body -> typeMentionsMeta body
    TcQualTy predicates body -> any predicateMentionsMeta predicates || typeMentionsMeta body
    TcAppTy function argument -> typeMentionsMeta function || typeMentionsMeta argument

-- | Whether a predicate mentions a meta-variable.
predicateMentionsMeta :: Pred -> Bool
predicateMentionsMeta predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> any typeMentionsMeta (classKindArguments <> arguments)
    EqPred left right -> typeMentionsMeta left || typeMentionsMeta right
    IParamPred _ payload -> typeMentionsMeta payload
    IrredPred constraint -> typeMentionsMeta constraint
    QuantifiedPred variables antecedents consequent ->
      any (typeMentionsMeta . tvKind) variables
        || any predicateMentionsMeta antecedents
        || predicateMentionsMeta consequent

-- | Whether a predicate is still an unknown constraint: a meta variable,
-- or an application of one. Such a predicate gets its form only when the
-- meta variable gets a solution. The @c@ of @(\\) :: HasDict c e => (c =>
-- r) -> e -> r@ is an example.
isUnknownConstraint :: Pred -> Bool
isUnknownConstraint predicate =
  case predicate of
    IrredPred constraint -> metaHead constraint
    _ -> False
  where
    metaHead ty = case ty of
      TcMetaTv {} -> True
      TcAppTy function _ -> metaHead function
      _ -> False

-- | Whether a type mentions one type variable.
--
-- A type variable can occur in the kind of another type variable. An
-- escape check must find that occurrence, so the walk looks in each kind
-- that it finds.
typeMentionsTyVar :: TyVarId -> TcType -> Bool
typeMentionsTyVar target ty =
  case ty of
    TcTyVar tyVar -> sameTyVar tyVar target || kindMentionsUnique (tvUnique target) (tvKind tyVar)
    TcMetaTv {} -> False
    TcArrowTy -> False
    TcTyLit {} -> False
    TcKindedTyCon _ kindArguments -> any (typeMentionsTyVar target) kindArguments
    TcTyConApp _ kindArguments arguments -> any (typeMentionsTyVar target) kindArguments || any (typeMentionsTyVar target) arguments
    TcFunTy argument result -> typeMentionsTyVar target argument || typeMentionsTyVar target result
    TcForAllTy tyVar body -> not (sameTyVar tyVar target) && typeMentionsTyVar target body
    TcQualTy predicates body -> any (predicateMentionsTyVar target) predicates || typeMentionsTyVar target body
    TcAppTy function argument -> typeMentionsTyVar target function || typeMentionsTyVar target argument

-- | The keys of the uniques of all variables that the types mention. Use
-- this set to test many variables against the same types. A test of each
-- variable with 'typeMentionsTyVar' reads the types again.
--
-- 'typeMentionsTyVar' also compares the names. The unique is sufficient:
-- the unique supply gives each number to one variable. The checker can give
-- a variable another name and keep its unique, but it is then the same
-- variable. A substitution also finds a variable by its unique only.
typesMentionedUniques :: [TcType] -> IntSet
typesMentionedUniques = List.foldl' mentioned IntSet.empty
  where
    mentioned seen ty =
      case ty of
        TcTyVar tyVar -> mentioned (IntSet.insert (uniqueKey tyVar) seen) (tvKind tyVar)
        TcMetaTv {} -> seen
        TcArrowTy -> seen
        TcTyLit {} -> seen
        TcKindedTyCon _ kindArguments -> List.foldl' mentioned seen kindArguments
        TcTyConApp _ kindArguments arguments -> List.foldl' mentioned (List.foldl' mentioned seen kindArguments) arguments
        TcFunTy argument result -> mentioned (mentioned seen argument) result
        TcForAllTy tyVar body -> seen <> IntSet.delete (uniqueKey tyVar) (mentioned IntSet.empty body)
        TcQualTy predicates body -> mentioned (List.foldl' mentionedPred seen predicates) body
        TcAppTy function argument -> mentioned (mentioned seen function) argument
    mentionedPred seen predicate =
      case predicate of
        ClassPredApp _ classKindArguments arguments -> List.foldl' mentioned (List.foldl' mentioned seen classKindArguments) arguments
        EqPred left right -> mentioned (mentioned seen left) right
        IParamPred _ payload -> mentioned seen payload
        IrredPred constraint -> mentioned seen constraint
        QuantifiedPred variables antecedents consequent ->
          seen <> List.foldl' (flip (IntSet.delete . uniqueKey)) (List.foldl' mentionedPred IntSet.empty (consequent : antecedents)) variables
    uniqueKey tyVar = let Unique key = tvUnique tyVar in key

-- | The uniques of the type variables that occur in a type, not in the
-- kinds of the variables. A variable can occur more than one time.
tyVarUniquesOf :: TcType -> [Unique]
tyVarUniquesOf ty =
  case ty of
    TcTyVar tyVar -> [tvUnique tyVar]
    TcMetaTv {} -> []
    TcArrowTy -> []
    TcTyLit {} -> []
    TcTyConApp _ kindArguments arguments -> concatMap tyVarUniquesOf kindArguments <> concatMap tyVarUniquesOf arguments
    TcFunTy argument result -> tyVarUniquesOf argument <> tyVarUniquesOf result
    TcForAllTy tyVar body -> filter (/= tvUnique tyVar) (tyVarUniquesOf body)
    TcQualTy _ body -> tyVarUniquesOf body
    TcAppTy function argument -> tyVarUniquesOf function <> tyVarUniquesOf argument

-- | Whether a predicate mentions one type variable.
predicateMentionsTyVar :: TyVarId -> Pred -> Bool
predicateMentionsTyVar target predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> any (typeMentionsTyVar target) (classKindArguments <> arguments)
    EqPred left right -> typeMentionsTyVar target left || typeMentionsTyVar target right
    IParamPred _ payload -> typeMentionsTyVar target payload
    IrredPred constraint -> typeMentionsTyVar target constraint
    QuantifiedPred variables antecedents consequent ->
      not (any (sameTyVar target) variables)
        && (any (predicateMentionsTyVar target) antecedents || predicateMentionsTyVar target consequent)

-- | Whether a kind mentions one unique. A type variable matches by its
-- unique alone, because a kind can hold a different copy of it.
kindMentionsUnique :: Unique -> TcType -> Bool
kindMentionsUnique target kind =
  case kind of
    TcTyVar tyVar -> tvUnique tyVar == target || kindMentionsUnique target (tvKind tyVar)
    TcMetaTv unique -> unique == target
    TcArrowTy -> False
    TcTyLit {} -> False
    TcKindedTyCon _ kindArguments -> any (kindMentionsUnique target) kindArguments
    TcTyConApp _ kindArguments arguments -> any (kindMentionsUnique target) kindArguments || any (kindMentionsUnique target) arguments
    TcFunTy argument result -> kindMentionsUnique target argument || kindMentionsUnique target result
    TcForAllTy tyVar body -> tvUnique tyVar /= target && kindMentionsUnique target body
    TcQualTy predicates body -> any (predicateMentionsUnique target) predicates || kindMentionsUnique target body
    TcAppTy function argument -> kindMentionsUnique target function || kindMentionsUnique target argument
  where
    predicateMentionsUnique unique predicate =
      case predicate of
        ClassPredApp _ classKindArguments arguments -> any (kindMentionsUnique unique) (classKindArguments <> arguments)
        EqPred left right -> kindMentionsUnique unique left || kindMentionsUnique unique right
        IParamPred _ payload -> kindMentionsUnique unique payload
        IrredPred constraint -> kindMentionsUnique unique constraint
        QuantifiedPred variables antecedents consequent ->
          all ((/= unique) . tvUnique) variables
            && (any (predicateMentionsUnique unique) antecedents || predicateMentionsUnique unique consequent)
