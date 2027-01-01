{-# LANGUAGE OverloadedStrings #-}

-- | The solution of the constraints of a binding under its signature.
module Aihc.Tc.Generate.Bind.Solve
  ( solveBoundImplicitParam,
    strictBinderSignature,
    withSignatureScope,
    rejectEscapingSignatureVariables,
    solveUnderSignature,
  )
where

import Aihc.Tc.Constraint
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence (Coercion (..), EvTerm (..))
import Aihc.Tc.Generalize (escapedSkolems)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Dict (residualDictionary)
import Aihc.Tc.Solve.Equality (residualEquality)
import Aihc.Tc.Solve.FunDep (improveFunDeps, superClassEqualities)
import Aihc.Tc.Syntax (Pattern (..), UnqualifiedName (..), knownSourceSpan, unqualifiedNameText)
import Aihc.Tc.Syntax.Binders (patternBinderName)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkImplicitParamPred)
import Control.Monad (unless, void, when, (<=<))
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

-- | Solve one wanted constraint of the body against the new bindings.
--
-- The name of an implicit parameter determines its type, so the wanted type
-- must unify with the bound type. A wanted class constraint @IP "x" a@, as
-- from @ip \@"x"@, is the implicit parameter @?x :: a@.
solveBoundImplicitParam :: [(Text, TcType)] -> Ct -> TcM [Ct]
solveBoundImplicitParam bound ct = do
  predicate <- zonkImplicitParamPred (ctPred ct)
  case predicate of
    IParamPred name ty
      | Just boundTy <- lookup name bound -> do
          -- The binding has the bound type and the use has the wanted type.
          -- A given equality can be the only proof that they are equal, so
          -- the evidence has the cast of that proof. The evidence of an
          -- implicit parameter is its value.
          equality <- newWanted (ctOrigin ct) (ctLoc ct) (EqPred ty boundTy)
          bindEvidence (ctEvVar ct) (EvCast (EvGiven (IParamPred name boundTy)) (Sym (CoVar (ctEvVar equality))))
          pure [equality]
    _ -> pure [ct]

-- | The binder of a pattern @!x@ and its signature, when @x@ has one.
strictBinderSignature :: Map Entity TypeScheme -> Pattern -> TcM (Maybe (UnqualifiedName, TypeScheme))
strictBinderSignature sigs pat =
  case strictPatternBinderName pat of
    Nothing -> pure Nothing
    Just name -> do
      key <- resolvedLocalTermKey name
      pure ((name,) <$> Map.lookup key sigs)
  where
    strictPatternBinderName pattern' =
      case pattern' of
        PSourceSpan _ inner -> strictPatternBinderName inner
        PTc _ inner -> strictPatternBinderName inner
        PParen inner -> strictPatternBinderName inner
        PStrict inner -> patternBinderName inner
        _ -> Nothing

-- | Check the body of a local binding with a signature one level deeper,
-- with the variables of the signature at that level. The scope of these
-- variables is the body. Thus a meta variable of the enclosing scopes is
-- outside their scope (see 'rejectEscapingSignatureVariables').
withSignatureScope :: TypeScheme -> TcM a -> TcM a
withSignatureScope (ForAll tyVars _ _) action =
  pushTcLevel (setSkolemLevel tyVars >> action)

-- | Solve the equalities of a local binding with a signature before its
-- escape check, as for a higher-rank argument. A deferred equality @t0 ~
-- c@ would otherwise unify the outer meta variable @t0@ with the signature
-- variable @c@ only after the check. Nothing is solved when the signature
-- has no variable.
solveEscapeEqualities :: TypeScheme -> [Ct] -> TcM [Ct]
solveEscapeEqualities (ForAll tyVars predicates _) cts
  | null tyVars = pure cts
  | otherwise = do
      let (equalityCts, otherCts) = partition (isEqualityPred . ctPred) cts
      residualEqualities <- concat <$> mapM solveEqualityCt (branchEqualitiesLast equalityCts)
      pure (residualEqualities <> otherCts)
  where
    solveEqualityCt = withGivenPredicates predicates . residualEquality

-- | Put the equalities that left a scope with its givens after the other
-- equalities, as the solver does (see 'Aihc.Tc.Solve.addWork'). The other
-- equalities can fix a meta variable that such an equality mentions, and
-- the givens then prove it. If it came first, it would fix the meta
-- variable without the rewrites of the givens. In @case (trial r \\\\
-- apSingleHas, ...) of (Left us, _) -> VApS us@ in a local binding, the
-- argument equality has the given @ApSingle r x .- l ~ ApSingle (r .- l)
-- x@. The use @VApS us@ fixes the type of @us@ to @ApSingle (r .- l) x@,
-- and the given proves the argument equality.
branchEqualitiesLast :: [Ct] -> [Ct]
branchEqualitiesLast cts =
  let (branchCts, plainCts) = partition (not . null . ctBranchGivens) cts
   in plainCts <> branchCts

-- | Report a type variable of a local signature that escapes its scope.
--
-- A type variable of the signature @g :: c -> c@ is rigid in the body of
-- @g@ only. A binding of the enclosing scope that is not generalized, as
-- under MonoLocalBinds, has a meta variable in its type. A use of that
-- binding in the body of @g@ must not unify the meta variable with @c@:
-- the binding is outside the scope of @c@. GHC rejects this program. The
-- meta variable has a lower level than @c@ (see 'withSignatureScope'),
-- thus 'writeMetaTv' records the escape of @c@.
rejectEscapingSignatureVariables :: UnqualifiedName -> TypeScheme -> TcM ()
rejectEscapingSignatureVariables name (ForAll tyVars _ _)
  | null tyVars = pure ()
  | otherwise = do
      escaped <- escapedSkolems tyVars
      unless (null escaped) $
        emitError
          (knownSourceSpan (unqualifiedNameSourceSpan name))
          ( OtherError
              ( "a type variable of the signature of "
                  <> T.unpack (unqualifiedNameText name)
                  <> " escapes its scope"
              )
          )

-- | Solve the simple wanteds of a local binding under its signature (see
-- 'solveWithSigGivens'). The implications of the binding are under the
-- context of the signature too. The implication of the context has no
-- skolems: the check of the signature reports an escape of a signature
-- variable, and the escape message of an implication is about a pattern.
solveUnderSignature :: TypeScheme -> WantedConstraints -> TcM WantedConstraints
solveUnderSignature scheme@(ForAll _ predicates _) wanteds = do
  simple <- (solveWithSigGivens scheme <=< solveEscapeEqualities scheme) (wcSimple wanteds)
  implications <-
    if null predicates || null (wcImplications wanteds)
      then pure (wcImplications wanteds)
      else do
        givenCts <- mapM signatureGiven predicates
        level <- getTcLevel
        pure
          [ Implication
              { implLevel = level,
                implSkolems = [],
                implGivens = givenCts,
                implWanted = mempty {wcImplications = wcImplications wanteds},
                implStatus = Unsolved,
                implSpan = Nothing
              }
          ]
  pure WantedConstraints {wcSimple = simple, wcImplications = implications}

signatureGiven :: Pred -> TcM Ct
signatureGiven = newGiven (LetOrigin Nothing) Nothing

-- | Solve the constraints of a local binding under the context of its
-- signature. The desugarer turns the context into dictionary parameters of
-- the binding, so a constraint that the context entails is evidence for a
-- given. Equalities go first so that a dictionary constraint sees the
-- solved meta variables. Whatever stays stuck goes to the enclosing scope,
-- like the constraints of a binding without a signature.
solveWithSigGivens :: TypeScheme -> [Ct] -> TcM [Ct]
solveWithSigGivens (ForAll _ predicates _) cts
  | null predicates = pure cts
  | otherwise = do
      let (equalityCts, dictionaryCts) = partition (isEqualityPred . ctPred) cts
      residualEqualities <- concat <$> mapM solveEqualityCt (branchEqualitiesLast equalityCts)
      -- An equality superclass of a wanted must hold, so it can fix a meta
      -- variable of the wanted before the improvement compares it with a
      -- given. For @class (i ~ Ix r rs) => C r rs rs' i | r rs i -> rs'@,
      -- the wanted @C r rs t0 t1@ gives @t1 := Ix r rs@. The given @C r rs
      -- rs (Ix r rs)@ then improves @t0@. These equalities are for
      -- improvement only, so their residuals are dropped.
      entailed <- superClassEqualities dictionaryCts
      mapM_ solveEntailed entailed
      -- A functional dependency of the context can fix a meta variable of
      -- a wanted. The enclosing scope does not improve against these givens.
      improveWithSignature dictionaryCts
      residualDictionaries <- concat <$> mapM (residualDictionary predicates) dictionaryCts
      givenCts <- mapM signatureGiven predicates
      -- A deferred constraint must retain the context of its signature.
      -- An outer constraint can supply a meta variable solution later.
      let withSignatureGivens ct = ct {ctBranchGivens = givenCts <> ctBranchGivens ct}
      pure (map withSignatureGivens (residualEqualities <> residualDictionaries))
  where
    improveWithSignature dictionaryCts = do
      improved <- improveFunDeps predicates dictionaryCts
      when improved (improveWithSignature dictionaryCts)

    solveEntailed predicate =
      newWanted (LetOrigin Nothing) Nothing predicate >>= void . solveEqualityCt

    solveEqualityCt = withGivenPredicates predicates . residualEquality
