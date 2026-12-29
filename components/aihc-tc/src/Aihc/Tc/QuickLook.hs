-- | Quick Look instantiation for applications.
--
-- An application @f a1 .. an@ instantiates the quantifiers of @f@ with
-- fresh /instantiation variables/. Before any argument is checked, the
-- arguments whose types are cheap to know are looked at, and what they
-- reveal about the instantiation variables is recorded. An instantiation
-- variable may thereby stand for a polytype, so an argument that expects
-- one, such as the right operand of @runST $ do ...@, is then checked
-- against that polytype instead of being inferred.
--
-- This follows "A quick look at impredicativity" (Serrano, Hage, Peyton
-- Jones, Vytiniotis, ICFP 2020), which is how GHC types @$@ without a
-- special rule. Here the quick look is on for every application.
module Aihc.Tc.QuickLook
  ( quickLookUnify,
    metaVariables,
    predicateMetaVariables,
  )
where

import Aihc.Tc.Kind (kindMentionsMeta, kindedPartialTyCon, refineGivenTyVarKinds, tcTypeKind, zonkKind)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Congruence (applyGivenSubst)
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality)
import Aihc.Tc.Solve.Equality (givenRewrites)
import Aihc.Tc.Solve.Family (reduceTypeFamilies)
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyTypes)
import Aihc.Tc.Zonk (zonkType)
import Control.Monad (unless)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map

-- | Record what an argument type reveals about the instantiation
-- variables of an application.
--
-- This is a one-way unifier. It binds instantiation variables only, and
-- it may bind them to polytypes. It never fails: any part of the two
-- types it cannot match is left to the ordinary wanted equality that the
-- caller emits afterwards. An ordinary meta-variable is never bound here,
-- so a polytype cannot leak into one.
quickLookUnify :: IntSet -> TcType -> TcType -> TcM ()
quickLookUnify instantiationVariables expectedType actualType =
  unless (IntSet.null instantiationVariables) (go False expectedType False actualType)
  where
    -- A given can say what a rigid variable of the expected type is: in the
    -- branch @SCons@ of @case sList :: SList xs of@, the given @xs ~ (x1 ':
    -- xs1)@ makes the expected @NP g xs@ the type @NP g (x1 ': xs1)@. Only
    -- that form matches the result @NP f (x ': ys)@ of @(:*)@. The ordinary
    -- wanted equality still relates the two types, and its proof uses the
    -- given.
    --
    -- Only a variable that a given equates with a constructor application
    -- is rewritten. A rewrite of one variable to another variable gives no
    -- new shape to match.
    --
    -- The rewrite applies only where the two types have different shapes.
    -- Otherwise an instantiation variable gets a type that is not the
    -- written one. Under the given @k ~ Type@, the expected @W c x@ with @x
    -- :: LoT (k -> Type)@ would give the kind argument @Type -> Type@, and
    -- @x@ does not have the kind @LoT (Type -> Type)@.
    rewriteExpected ty = do
      allRewrites <- getGivenPredicates >>= givenRewrites
      let rewrites = [(from, to) | (from@(TcTyVar _), to@(TcTyCon _ (_ : _))) <- allRewrites]
      pure (if null rewrites then ty else applyGivenSubst rewrites ty)

    -- A side is settled when it is a part of a type that this function
    -- zonked and reduced, and that type has no meta variable. A bind
    -- cannot change such a part, so a zonk and a reduction of the part
    -- give the part back. Without this, each level of a decomposition
    -- walks all of each part again: the work for a balanced type of
    -- size n is n log n, with a lookup at each type constructor.
    go = goWith False

    -- The flag says that the expected type is the result of a rewrite. A
    -- second rewrite of one type does not occur, thus a given that contains
    -- its own variable cannot cause a loop.
    goWith rewritten expectedSettled expected actualSettled actual = do
      expected' <-
        if expectedSettled
          then pure expected
          else zonkType expected >>= reduceTypeFamilies
      actual' <-
        if actualSettled
          then pure actual
          else zonkType actual >>= reduceTypeFamilies
      let -- The decomposition of these shapes gives the parts of the two
          -- types as they are. For other shapes, it makes new types.
          sameParts =
            case (expected', actual') of
              (TcTyConApp {}, TcTyConApp {}) -> True
              (TcFunTy {}, TcFunTy {}) -> True
              (TcAppTy {}, TcAppTy {}) -> True
              _ -> False
          settledBelow settled ty = sameParts && (settled || not (kindMentionsMeta ty))
          expectedBelow = settledBelow expectedSettled expected'
          actualBelow = settledBelow actualSettled actual'
      case (expected', actual') of
        -- One object has no part to bind. A bind shares its solution
        -- with each type that has the variable, so after a bind the two
        -- sides often have the same large part, as the representation of a
        -- large sum.
        _ | sameObject expected' actual' -> pure ()
        -- Two types with no meta variable have no instantiation variable.
        _ | expectedSettled && actualSettled -> pure ()
        (TcMetaTv left, TcMetaTv right)
          | left == right -> pure ()
        (TcMetaTv unique, _)
          | isInstantiationVariable unique -> bind unique actual'
        (_, TcMetaTv unique)
          | isInstantiationVariable unique -> bind unique expected'
        (TcMetaTv _, _) -> pure ()
        (_, TcMetaTv _) -> pure ()
        (TcForAllTy leftVar leftBody, TcForAllTy rightVar rightBody) ->
          go False leftBody False (applySubst (Map.singleton (tvUnique rightVar) (TcTyVar leftVar)) rightBody)
        (TcQualTy leftPredicates leftBody, TcQualTy rightPredicates rightBody)
          | length leftPredicates == length rightPredicates -> go False leftBody False rightBody
        _ -> do
          children <- decomposeNominalEquality expected' actual'
          case children of
            Just pairs -> mapM_ (\(left, right) -> go expectedBelow left actualBelow right) pairs
            Nothing -> unless (rewritten || sameType expected' actual') $ do
              other <- rewriteExpected expected'
              unless (sameType other expected') (goWith True False other actualSettled actual')

    isInstantiationVariable (Unique key) = IntSet.member key instantiationVariables

    -- A binding must respect the occurs check and the declared kind. When
    -- the kinds do not agree the binding is skipped; the ordinary solver
    -- reports the mismatch. The kinds are zonked as kinds first, which
    -- gives a wired-in constructor its configured identity, so a kind from
    -- an installed interface compares equal to the wired-in kind.
    --
    -- A bare poly-kinded constructor gets the kind of the variable as its
    -- kind arguments, as in 'Aihc.Tc.Unify.unifyMetaTv'. Quick Look of
    -- @t g xs@ against @P f xs@ binds @t@ to @P@. Without its kind
    -- arguments, a later family reduction of @Prod t@ uses the variable of
    -- the kind scheme of @P@, and that variable leaves its scope.
    bind unique rawType = do
      metaKind <- readMetaTvKind unique
      refined <- refineGivenTyVarKinds metaKind rawType
      unless (unique `elem` metaVariables refined) $ do
        declaredKind <- readMetaTvKind unique >>= zonkKind
        kinded <- kindedPartialTyCon refined
        (ty, rawKind) <- case kinded of
          Just found -> pure found
          Nothing -> (refined,) <$> tcTypeKind refined
        solvedKind <- zonkKind rawKind
        kindResult <- unifyTypes declaredKind solvedKind
        case kindResult of
          Right () -> writeMetaTv unique ty
          Left _ -> pure ()

metaVariables :: TcType -> [Unique]
metaVariables ty =
  case ty of
    TcTyVar {} -> []
    TcMetaTv unique -> [unique]
    TcArrowTy -> []
    TcTyLit {} -> []
    TcKindedTyCon _ kindArguments -> concatMap metaVariables kindArguments
    TcTyConApp _ kindArguments arguments -> concatMap metaVariables kindArguments <> concatMap metaVariables arguments
    TcFunTy argument result -> metaVariables argument <> metaVariables result
    TcForAllTy _ body -> metaVariables body
    TcQualTy predicates body -> concatMap predicateMetaVariables predicates <> metaVariables body
    TcAppTy function argument -> metaVariables function <> metaVariables argument

predicateMetaVariables :: Pred -> [Unique]
predicateMetaVariables predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> concatMap metaVariables (classKindArguments <> arguments)
    EqPred left right -> metaVariables left <> metaVariables right
    IParamPred _ payload -> metaVariables payload
    IrredPred constraint -> metaVariables constraint
    QuantifiedPred variables antecedents consequent ->
      concatMap (metaVariables . tvKind) variables
        <> concatMap predicateMetaVariables antecedents
        <> predicateMetaVariables consequent
