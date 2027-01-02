-- | Reduction, kinds, and equality of types.
module Aihc.Fc.TypeOf.Reduce
  ( lookupTypeHeader,
    typeOf,
    representationFromKind,
    repOf,
    reduceType,
    matchBinderKinds,
    matchAxiomTypes,
    typesEqual,
    kindsEqual,
    refineKind,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf.Env
  ( FamilyEquations (..),
    ReducibleHead (..),
    TypeEnv (..),
    candidateEquations,
    extendBinder,
    extendBinders,
    isFamilyName,
    isSaturatedFamily,
    lookupHeaderType,
    typeArguments,
    typeHead,
    unfoldType,
  )
import Aihc.Fc.TypeOf.Evidence (canBeEquality, canGiveEquality, dictionaryFields, evidenceConstructor, isEqualityDictionary, superClassFuel)
import Aihc.Fc.TypeOf.Head (builtinFamily, builtinFamilyName, dependentArgumentPositions, headerKindArrows, injectiveParts, projectApplication, splitKinds)
import Aihc.Fc.TypeOf.Substitute (applyType, hasTypeVariable, sameBinderBodies, substType, substTypes, typeUsesName, typeVariableNames)
import Aihc.Fc.Wired
import Control.Monad (foldM, guard, zipWithM)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set

-- | Whether an equation of a family can match an application of the family.
-- Without such an equation the application is stuck, and the search for
-- equations that block a later one is not necessary.
--
-- An open family can have thousands of equations, as @Apply@ of the
-- singletons package does. 'candidateEquations' selects all of them for a
-- key argument with a type variable or a family application at its head,
-- because each equation can block a later one. But only an equation with the
-- same head, or with no known head, can match such an argument.
--
-- One lookup in 'familyKeyed' is sufficient for a known head. 'indexFamily'
-- adds the equations of 'familyUnkeyed' to each list of 'familyKeyed'.
canMatchEquation :: TypeEnv -> FamilyEquations -> Type -> Bool
canMatchEquation env family source =
  case drop (familyKeyPosition family) (typeArguments source) of
    -- An equation with a known head has a key argument, so its left-hand
    -- side has more arguments than the application.
    [] -> matches (familyUnkeyed family)
    key : _
      | Just name <- typeHead key,
        isFamilyName env name ->
          matches (Map.findWithDefault (familyUnkeyed family) name (familyKeyed family))
      | variableHead key -> matches (familyUnkeyed family)
      | otherwise -> True
  where
    matches = any (\equation -> isJust (applyNominalAxiom env equation source))
    variableHead ty =
      case ty of
        TyVar {} -> True
        TyApp function _ -> variableHead function
        _ -> False

-- | The kind of a type constructor that a type names. A data constructor
-- in a type is promoted, and it has the kind 'promotedKind' gives.
lookupTypeHeader :: TypeEnv -> Name -> Maybe Type
lookupTypeHeader env name
  | nameSort name == SortDataConstructor = promotedKind env <$> lookupHeaderType env name
  | otherwise = lookupHeaderType env name

-- | The kind of a promoted data constructor, from the type of the term
-- constructor. An equality of the context that gives a universal variable
-- its value goes into the kind, as in GHC. The GADT constructor @M1 :: M
-- 'A 'KR@ has the type @forall f t. (f ~ 'A) -> (t ~ 'KR) -> M f t@, and
-- the promoted @'M1@ has the kind @M 'A 'KR@. The type checker gives the
-- promoted constructor the same kind (see @registerTypeLevelDataCon@), and
-- its kind arguments agree with this kind.
--
-- A universal variable is a variable argument of the result type. Only the
-- equalities in front of the fields can be context equalities.
promotedKind :: TypeEnv -> Type -> Type
promotedKind env header
  | Map.null values = header
  | otherwise = foldr TyForAll (rebuild (zip [0 :: Int ..] context)) kept
  where
    (binders, body) = splitForAlls header
    (context, result) = splitEqualities body
    universals = Set.fromList [name | TyVar name <- resultArguments result]
    (values, consumed) = List.foldl' universalValue (Map.empty, Set.empty) (zip [0 :: Int ..] (map snd context))
    -- The kind of a kept binder can name a variable that has a value, as
    -- the @k@ of @(a :: k)@ with the equality @k ~ Type@.
    kept = [binder {binderType = substTypes values (binderType binder)} | binder <- binders, binderName binder `Map.notMember` values]
    universalValue (found, used) (position, equality) =
      case substTypes found equality of
        TyEq left right
          | Just found' <- equalValues found left right -> (found', Set.insert position used)
        _ -> (found, used)
    -- An equality of two applications of one constructor gives the
    -- equalities of its arguments, as the @TYPE r ~ Type@ of @VZ ::
    -- TyVar (x -> xs) x@ with @data TyVar (d :: Type) (k :: TYPE r)@ gives
    -- @r ~ LiftedRep@. The synonyms of the two sides are expanded first,
    -- because @Type@ is a synonym of @TYPE LiftedRep@. The equality is consumed only when each part gives
    -- a value or holds. A type family is not injective, thus @F a ~ F b@
    -- does not give @a ~ b@.
    equalValues found left right
      | left == right = Just found
      | Just value <- universalEquality left right = Just (bindValue found value)
      | Just value <- universalEquality right left = Just (bindValue found value)
      | (TyCon leftCon, leftArguments) <- spine (reduceSynonyms env left),
        (TyCon rightCon, rightArguments) <- spine (reduceSynonyms env right),
        leftCon == rightCon,
        Map.notMember leftCon (teReducibleHeads env),
        not (isFamilyName env leftCon),
        length leftArguments == length rightArguments =
          foldM (\current (a, b) -> equalValues current (substTypes current a) (substTypes current b)) found (zip leftArguments rightArguments)
      | otherwise = Nothing
    universalEquality left value =
      case left of
        TyVar variable
          | variable `Set.member` universals,
            variable `elem` map binderName binders,
            variable `notElem` typeVariableNames value ->
              Just (variable, value)
        _ -> Nothing
    bindValue found (variable, value) = Map.insert variable value (Map.map (substType variable value) found)
    spine ty = let arguments = collectArguments [] ty in (applicationHead ty, arguments)
    applicationHead ty =
      case ty of
        TyApp function _ -> applicationHead function
        _ -> ty
    rebuild remaining =
      case remaining of
        [] -> substTypes values result
        (position, ((r1, r2), equality)) : rest
          | position `Set.member` consumed -> rebuild rest
          | otherwise -> TyFun r1 r2 (substTypes values equality) (rebuild rest)
    splitForAlls ty =
      case ty of
        TyForAll binder rest -> let (more, inner) = splitForAlls rest in (binder : more, inner)
        _ -> ([], ty)
    splitEqualities ty =
      case ty of
        TyFun r1 r2 equality@TyEq {} rest ->
          let (more, inner) = splitEqualities rest in (((r1, r2), equality) : more, inner)
        _ -> ([], ty)
    resultArguments ty =
      case ty of
        TyFun _ _ _ rest -> resultArguments rest
        _ -> collectArguments [] ty
    collectArguments arguments ty =
      case ty of
        TyApp function argument -> collectArguments (argument : arguments) function
        _ -> arguments

typeOf :: TypeEnv -> Type -> Maybe Type
typeOf env ty =
  case ty of
    TyVar name ->
      Map.lookup name (teBinders env)
    TyCon name ->
      lookupTypeHeader env name
    -- A literal's kind is the type constructor it names.
    TyLit kindName _ ->
      Just (TyCon kindName)
    TyApp function argument ->
      do
        functionType <- typeOf env function
        applyType functionType argument
    TyFun {} ->
      Just (typeSynonym (tePrimPackage env))
    TyForAll binder body ->
      typeOf (extendBinder env binder) body
    -- An existential type has the kind of its body. The package is the
    -- payload at run time, thus the two have the same representation.
    TyExists binder body ->
      typeOf (extendBinder env binder) body
    TyEq {} ->
      Just (TyApp (TyCon (typeConstructor (tePrimPackage env))) (equalityRep (tePrimPackage env)))

-- | The TYPE argument of a kind. The function expands only the synonyms
-- that hide the TYPE application, so the argument keeps the form that the
-- kind gives: the kind @Type@ gives @LiftedRep@, not @BoxedRep Lifted@.
-- When no synonym gives the TYPE application, a family reduction can give
-- it.
representationFromKind :: TypeEnv -> Type -> Maybe Type
representationFromKind env kind =
  case kind of
    TyApp (TyCon name) representation
      | isWiredGhcTypes (tePrimPackage env) "TYPE" SortTypeConstructor name -> Just representation
    -- The body of a synonym is a different type, so the test needs no
    -- comparison of the two types.
    TyCon name
      | Just body <- Map.lookup name (teSynonyms env) ->
          representationFromKind env body
    _ ->
      case reduceType env kind of
        TyApp (TyCon name) representation
          | isWiredGhcTypes (tePrimPackage env) "TYPE" SortTypeConstructor name -> Just representation
        _
          -- A local kind equality can fix a kind variable. In @case
          -- eqTypeRep con (typeRep \@[]) of Just HRefl -> ...@, the
          -- argument @e@ of @con e@ has the kind variable @k@, and the
          -- match gives @k ~ Type@.
          | refined <- refineKind env kind,
            refined /= kind ->
              representationFromKind env refined
          | otherwise -> Nothing

repOf :: TypeEnv -> Type -> Maybe Type
repOf env ty = do
  kind <- typeOf env ty
  representation <- representationFromKind env kind
  -- Nominal evidence can fix the representation of a default method parameter.
  -- Use the FC evidence before the backend removes coercion parameters.
  pure $ case representation of
    TyVar {} -> refineKind env representation
    TyApp {} -> refineKind env representation
    _ -> representation

-- | Unfold the synonyms of a type and reduce its type family applications.
reduceType :: TypeEnv -> Type -> Type
reduceType = reduceTypeWith True

-- | Unfold the synonyms of a type. A type family application stays as it
-- is, so the left-hand side of a family axiom keeps its shape.
reduceSynonyms :: TypeEnv -> Type -> Type
reduceSynonyms = reduceTypeWith False

-- | Reduce a type: unfold its synonyms, apply its type lambdas, make each
-- saturated arrow a function type, and, when the flag is set, rewrite each
-- family application with its equations. A type that has nothing to
-- reduce is the result as it is, so the walk makes no copy of it.
reduceTypeWith :: Bool -> TypeEnv -> Type -> Type
reduceTypeWith families env ty = fromMaybe ty (reduceChanged families env ty)

-- | The reduction of a type, or 'Nothing' when nothing in the type can
-- reduce: no part names a synonym, the arrow constructor or, when the flag
-- is set, a family, and no part applies a type lambda. One walk gives the
-- answer and the reduced parts, so no part is examined two times.
reduceChanged :: Bool -> TypeEnv -> Type -> Maybe Type
reduceChanged families env = go
  where
    -- The fields of a type are strict, so a reduced part is evaluated
    -- before it goes into its 'Just', and no thunk is made for it.
    go ty =
      case ty of
        TyVar {} -> Nothing
        TyLit {} -> Nothing
        TyCon name ->
          case Map.lookup name (teReducibleHeads env) of
            Just HeadSynonym -> Just $! reduce (unfoldType env ty)
            Just HeadFamily | families -> Just $! reduceFamily ty
            _
              | (families && builtinFamilyName name)
                  || isWiredGhcTypes (tePrimPackage env) "(->)" SortTypeConstructor name ->
                  Just $! reduceFamily ty
              | otherwise -> Nothing
        TyApp function argument ->
          case go function of
            Just function' -> Just $! application function' argument (reduce argument)
            Nothing
              | TyForAll {} <- function -> Just $! application function argument argument
              | otherwise -> case go argument of
                  Just argument' -> Just $! application function argument argument'
                  Nothing -> Nothing
        TyFun r1 r2 argument result ->
          case go r1 of
            Just r1' -> Just $! TyFun r1' (reduce r2) (reduce argument) (reduce result)
            Nothing -> case go r2 of
              Just r2' -> Just $! TyFun r1 r2' (reduce argument) (reduce result)
              Nothing -> case go argument of
                Just argument' -> Just $! TyFun r1 r2 argument' (reduce result)
                Nothing -> case go result of
                  Just result' -> Just $! TyFun r1 r2 argument result'
                  Nothing -> Nothing
        -- The binder is in scope in the body. It can shadow a type
        -- variable of the environment, and a family reduction reads the
        -- kind of each variable that it matches.
        TyForAll binder body -> quantified TyForAll binder body
        TyExists binder body -> quantified TyExists binder body
        TyEq left right ->
          case go left of
            Just left' -> Just $! TyEq left' (reduce right)
            Nothing -> case go right of
              Just right' -> Just $! TyEq left right'
              Nothing -> Nothing
    -- A forall type or an existential type. The first argument makes the
    -- type again.
    quantified quantifier binder body =
      case go (binderType binder) of
        Just kind ->
          let binder' = binder {binderType = kind}
           in Just $! quantifier binder' (reduceTypeWith families (extendBinder env binder') body)
        Nothing -> case reduceChanged families (extendBinder env binder) body of
          Just body' -> Just $! quantifier binder body'
          Nothing -> Nothing
    -- An application whose function is reduced. A type lambda takes the
    -- argument as it is, before its reduction, and the result reduces
    -- again. Other functions take the reduced argument.
    application function argument reducedArgument =
      case function of
        TyForAll binder body -> reduce (substType (binderName binder) argument body)
        _ -> case saturatedArrow env (TyApp function reducedArgument) of
          -- The representations come from the kinds of the argument and
          -- the result, so they still need reduction.
          TyFun r1 r2 argument' result -> TyFun (reduce r1) (reduce r2) argument' result
          other -> reduceFamily other
    reduce = reduceTypeWith families env
    -- Only an application of a family can reduce. The test of the head
    -- is cheap, and most types fail it, so the reductions come after it.
    reduceFamily reduced
      | families,
        familyHeaded reduced,
        Just family <- typeHead reduced =
          reduceKnownFamily family reduced
      | otherwise = reduced
    -- Whether the head of the spine names a family. The test walks the
    -- spine and allocates nothing, so the head is taken only for the few
    -- types that pass it.
    familyHeaded reduced =
      case reduced of
        TyCon name -> Map.lookup name (teReducibleHeads env) == Just HeadFamily || builtinFamilyName name
        TyApp function _ -> familyHeaded function
        _ -> False
    reduceKnownFamily family reduced
      | Just result <- builtinFamily env reduced =
          reduceTypeWith families env result
      | Just equations <- Map.lookup family (teFamilyAxioms env),
        canMatchEquation env equations reduced,
        Just result <- applyFamilyEquations env (candidateEquations env equations reduced) reduced =
          reduceTypeWith families env result
      | otherwise = reduced

-- | Rewrite a family application with the first equation that matches it.
-- An earlier equation that does not match but is not apart from the
-- application blocks the later ones: @Assert 'True _ = ()@ may still
-- match @Assert (F g) msg@ once @F g@ reduces, so the catch-all
-- @Assert _ msg = msg@ after it must not fire. As in GHC's apartness
-- check, a type variable or a stuck family application in the
-- application unifies with any pattern.
applyFamilyEquations :: TypeEnv -> [AxiomDecl] -> Type -> Maybe Type
applyFamilyEquations env equations source = snd <$> select equations
  where
    select [] = Nothing
    select (equation : rest)
      | Just result <- applyNominalAxiom env equation source = Just (equation, result)
      -- An equation whose types match but whose binder kinds do not is
      -- apart from the application, as in GHC. The instance @JSON (f a) =
      -- f (JSON a)@ with @f :: Type -> Type@ does not block @JSON (Opts
      -- 'Auth)@ with @Opts :: CK -> Type@ (webauthn).
      | apartByKinds equation = select rest
      | axiomRole equation == Nominal,
        (patternHead, patternArguments) <- spine [] (reduceSynonyms env (axiomLeft equation)),
        (sourceHead, sourceArguments) <- spine [] source,
        patternHead == sourceHead,
        length patternArguments == length sourceArguments,
        couldUnifyAll (axiomBinders equation) patternArguments sourceArguments = do
          selected@(later, _) <- select rest
          -- A later equation can pass an earlier equation when the two are
          -- compatible, as in GHC: their left sides do not unify, or both
          -- give the same result under the unifier. The open instances
          -- @Eval (a && 'False) = 'False@ and @Eval ('True && b) = b@ of
          -- first-class-families unify with @a := 'True@ and @b := 'False@,
          -- thus @Eval ('True && F x)@ reduces to @F x@.
          -- As in GHC, the results must be the same without family
          -- reduction. A comparison that reduces families can come back
          -- here with a larger type each time: the catch-all
          -- @i + i' = Succ i + Pred i'@ of numtype-dk does not stop.
          guard (compatible equation later)
          pure selected
      | otherwise = select rest
    spine arguments (TyApp function argument) = spine (argument : arguments) function
    spine arguments headType = (headType, arguments)
    apartByKinds equation =
      axiomRole equation == Nominal
        && case matchAxiomTypes env (Map.fromList [(binderName binder, Nothing) | binder <- axiomBinders equation]) (reduceSynonyms env (axiomLeft equation)) source of
          Just substitution
            | all isJust (Map.elems substitution) ->
                case matchBinderKinds env (axiomBinders equation) substitution of
                  Nothing -> True
                  Just _ -> False
          _ -> False
    compatible earlier later =
      case unifyPatterns Map.empty [(reduceSynonyms env (axiomLeft earlier), reduceSynonyms env laterLeft)] of
        Nothing -> True
        Just unifier ->
          synonymsEqual
            (reduceSynonyms env (substTypes unifier (axiomRight earlier)))
            (reduceSynonyms env (substTypes unifier laterRight))
      where
        -- The two equations can use the same binder names. A prefix that
        -- a source name cannot have keeps the binders of each one apart.
        apart name = name {nameText = "$later$" <> nameText name}
        renaming = Map.fromList [(binderName binder, TyVar (apart (binderName binder))) | binder <- axiomBinders later]
        laterLeft = substTypes renaming (axiomLeft later)
        laterRight = substTypes renaming (axiomRight later)
        flexible = Set.fromList (map binderName (axiomBinders earlier) <> map (apart . binderName) (axiomBinders later))
        -- A first-order unifier of the binders of the two equations. Each
        -- binding is applied to the other bindings, thus the result is
        -- idempotent.
        unifyPatterns unifier pairs =
          case pairs of
            [] -> Just unifier
            (left, right) : rest ->
              case (substTypes unifier left, substTypes unifier right) of
                (left', right')
                  | left' == right' -> unifyPatterns unifier rest
                (TyVar name, other)
                  | Set.member name flexible -> bind name other >>= \next -> unifyPatterns next rest
                (other, TyVar name)
                  | Set.member name flexible -> bind name other >>= \next -> unifyPatterns next rest
                (TyApp function argument, TyApp function' argument') ->
                  unifyPatterns unifier ((function, function') : (argument, argument') : rest)
                (TyFun r1 r2 argument result, TyFun r1' r2' argument' result') ->
                  unifyPatterns unifier ([(r1, r1'), (r2, r2'), (argument, argument'), (result, result')] <> rest)
                (TyEq a b, TyEq a' b') ->
                  unifyPatterns unifier ((a, a') : (b, b') : rest)
                _ -> Nothing
          where
            bind name ty
              | typeUsesName name ty = Nothing
              | otherwise = Just (Map.insert name ty (Map.map (substType name ty) unifier))
    -- Structural equality of two types whose synonyms are unfolded. Bound
    -- type variables can have different names.
    synonymsEqual first second =
      case (first, second) of
        (TyForAll binder1 body1, TyForAll binder2 body2) ->
          synonymsEqual (binderType binder1) (binderType binder2)
            && synonymsEqual body1 (substType (binderName binder2) (TyVar (binderName binder1)) body2)
        (TyExists binder1 body1, TyExists binder2 body2) ->
          let (_, sameBody1, sameBody2) = sameBinderBodies binder1 body1 binder2 body2
           in synonymsEqual (binderType binder1) (binderType binder2) && synonymsEqual sameBody1 sameBody2
        (TyApp function1 argument1, TyApp function2 argument2) ->
          synonymsEqual function1 function2 && synonymsEqual argument1 argument2
        (TyFun r1a r2a a1 b1, TyFun r1b r2b a2 b2) ->
          and (zipWith synonymsEqual [r1a, r2a, a1, b1] [r1b, r2b, a2, b2])
        (TyEq a1 b1, TyEq a2 b2) -> synonymsEqual a1 a2 && synonymsEqual b1 b2
        _ -> first == second
    -- A pattern variable that occurs more than once, as @d@ in @d / d@,
    -- binds types that must unify with each other.
    couldUnifyAll binders patterns targets =
      case concat <$> zipWithM (bindings (extendBinders env binders)) patterns targets of
        Nothing -> False
        Just bound ->
          all
            consistent
            (Map.elems (Map.fromListWith (<>) [(name, [target]) | (name, target) <- bound]))
    consistent bound = and [typesCouldUnify left right | (left, rest) <- picks bound, right <- rest]
    picks values = case values of
      [] -> []
      value : rest -> (value, rest) : picks rest
    -- The types that the variables of a pattern bind when it unifies with
    -- a target.
    --
    -- Types of different kinds do not unify, as in GHC. The equation @W s
    -- (t (E s)) = ...@ with @t : (Type -> Type) -> Type@ is apart from @W s
    -- [a]@, thus it does not block the equation for @W s [a]@.
    bindings patternEnv patternType target =
      case (patternType, target) of
        (TyVar _, _) | kindsApart patternEnv patternType target -> Nothing
        (_, TyVar _) | kindsApart patternEnv patternType target -> Nothing
        (TyVar name, _) -> Just [(name, target)]
        (_, TyVar _) -> Just []
        (_, _) | isFamilyApplication target -> Just []
        (TyCon name, TyCon targetName) -> if name == targetName then Just [] else Nothing
        (TyLit _ literal, TyLit _ targetLiteral) -> if literal == targetLiteral then Just [] else Nothing
        -- A pattern @t a@ takes a type argument. It is apart from the
        -- application of a constructor to a kind argument, as @Void k@ is,
        -- because the kind of that constructor quantifies the argument.
        (TyApp (TyVar _) _, TyApp targetFunction _)
          | takesKindArgument targetFunction -> Nothing
        (TyApp function argument, TyApp targetFunction targetArgument) ->
          (<>) <$> bindings patternEnv function targetFunction <*> bindings patternEnv argument targetArgument
        (TyFun _ _ argument result, TyFun _ _ targetArgument targetResult) ->
          (<>) <$> bindings patternEnv argument targetArgument <*> bindings patternEnv result targetResult
        _ -> Nothing
    kindsApart patternEnv patternType target =
      case (typeOf patternEnv patternType, typeOf env target) of
        (Just patternKind, Just targetKind) ->
          not (typesCouldUnify (headerKindArrows env (reduceSynonyms env patternKind)) (headerKindArrows env (reduceSynonyms env targetKind)))
        _ -> False
    -- Whether two types that one pattern variable binds could become equal.
    typesCouldUnify left right
      | open left || open right = True
      | otherwise =
          case (left, right) of
            (TyCon name, TyCon name') -> name == name'
            (TyLit _ literal, TyLit _ literal') -> literal == literal'
            (TyApp function argument, TyApp function' argument') ->
              typesCouldUnify function function' && typesCouldUnify argument argument'
            (TyFun _ _ argument result, TyFun _ _ argument' result') ->
              typesCouldUnify argument argument' && typesCouldUnify result result'
            _ -> left == right
    open ty = case ty of
      TyVar _ -> True
      TyForAll {} -> True
      TyExists {} -> True
      _ -> isFamilyApplication ty
    takesKindArgument function =
      case reduceType env <$> typeOf env function of
        Just (TyForAll binder body) -> typeUsesName (binderName binder) body
        _ -> False
    isFamilyApplication ty =
      case typeHead ty of
        Just name -> isFamilyName env name
        Nothing -> False

-- | The function type of a saturated application of the arrow constructor.
-- The instantiation of a type variable with @(->)@ makes such an
-- application, and it is the same type as the function type.
saturatedArrow :: TypeEnv -> Type -> Type
saturatedArrow env ty =
  case ty of
    TyApp (TyApp (TyCon name) argument) result
      | isWiredGhcTypes (tePrimPackage env) "(->)" SortTypeConstructor name,
        Just r1 <- repOf env argument,
        Just r2 <- repOf env result ->
          TyFun r1 r2 argument result
    _ -> ty

-- | Rewrite a type with a nominal family axiom whose left-hand side matches
-- it. The arguments of the type are already reduced.
applyNominalAxiom :: TypeEnv -> AxiomDecl -> Type -> Maybe Type
applyNominalAxiom env declaration source
  | axiomRole declaration /= Nominal = Nothing
  | otherwise = do
      substitution <- matchAxiomTypes env (Map.fromList [(binderName binder, Nothing) | binder <- axiomBinders declaration]) (reduceSynonyms env (axiomLeft declaration)) source
      resolved <- sequenceA =<< matchBinderKinds env (axiomBinders declaration) substitution
      pure (substTypes resolved (axiomRight declaration))

-- | Bind the axiom binders that only the kinds of other binders mention.
-- In @Indexed k1 (t a) i ~ Indexed (k0 -> k1) t ...@ with @t : k0 -> k1@
-- and @a : k0@, the left-hand side names @k0@ only in those kinds, so a
-- match of the type gives no @k0@. The kind of the type that a binder
-- matched gives it. A binder whose known kind does not match its kind in
-- the axiom rejects the match, as in GHC: @t a@ does not match @Void k@,
-- whose @k@ is a kind argument, because @Void@ has no function kind.
matchBinderKinds :: TypeEnv -> [Binder] -> Map Name (Maybe Type) -> Maybe (Map Name (Maybe Type))
matchBinderKinds env binders = go (length binders)
  where
    go fuel substitution = do
      next <- foldM matchKind substitution binders
      if fuel <= 0 || next == substitution then Just next else go (fuel - 1) next
    matchKind substitution binder =
      case Map.lookup (binderName binder) substitution of
        Just (Just actual)
          | Just actualKind <- typeOf env actual ->
              matchAxiomKinds env substitution (reduceSynonyms env (binderType binder)) (headerKindArrows env (reduceSynonyms env actualKind))
        _ -> Just substitution

-- | Match an axiom left-hand side against a type. The substitution holds
-- the axiom binders; a bound binder must match an equal type again.
--
-- Kinds are erased, thus local evidence can make two kinds equal
-- ('kindsEqual'). A binder that an equation names in two kind arguments can
-- match two such kinds. With @HeadLoT \@k \@ks ('(:&&:) \@k \@ks a as) = a@,
-- a match on @as ~ (:&&:) \@Type \@k0 a as1@ gives @HeadLoT \@Type \@tys
-- ((:&&:) \@Type \@k0 a as1)@ and the evidence @tys ~ k0@.
matchAxiomTypes :: TypeEnv -> Map Name (Maybe Type) -> Type -> Type -> Maybe (Map Name (Maybe Type))
matchAxiomTypes = matchAxiomWith False

-- | 'matchAxiomTypes' for the kind of an axiom binder.
matchAxiomKinds :: TypeEnv -> Map Name (Maybe Type) -> Type -> Type -> Maybe (Map Name (Maybe Type))
matchAxiomKinds = matchAxiomWith True

matchAxiomWith :: Bool -> TypeEnv -> Map Name (Maybe Type) -> Type -> Type -> Maybe (Map Name (Maybe Type))
matchAxiomWith inKind env = matchTypes inKind
  where
    -- The flag says whether the types are in a kind argument.
    matchTypes isKind substitution patternType actualType =
      case patternType of
        TyVar name
          | Just current <- Map.lookup name substitution ->
              case current of
                Nothing -> Just (Map.insert name (Just actualType) substitution)
                Just previous
                  | typesEqual env previous actualType -> Just substitution
                  | isKind, kindsEqual withoutFamilies previous actualType -> Just substitution
                  | otherwise -> Nothing
        TyVar name ->
          case actualType of
            TyVar actualName | name == actualName -> Just substitution
            _ -> Nothing
        TyCon name ->
          case actualType of
            TyCon actualName | name == actualName -> Just substitution
            _ -> Nothing
        -- A literal matches an equal literal of the same sort. The kind
        -- name follows from the sort, so the values decide.
        TyLit _ literal ->
          case actualType of
            TyLit _ actualLiteral | literal == actualLiteral -> Just substitution
            _ -> Nothing
        TyApp function argument ->
          case actualType of
            TyApp actualFunction actualArgument
              | not (splitsFamilyApplication patternType actualType) ->
                  matchTypes isKind substitution function actualFunction
                    >>= \next -> matchTypes (isKind || takesKind function) next argument actualArgument
            _ -> Nothing
        TyFun r1 r2 argument result ->
          case actualType of
            TyFun actualR1 actualR2 actualArgument actualResult ->
              matchTypes isKind substitution r1 actualR1
                >>= \s1 ->
                  matchTypes isKind s1 r2 actualR2
                    >>= \s2 ->
                      matchTypes isKind s2 argument actualArgument
                        >>= \s3 -> matchTypes isKind s3 result actualResult
            _ -> Nothing
        TyForAll {} -> Nothing
        TyExists {} -> Nothing
        TyEq left right ->
          case actualType of
            TyEq actualLeft actualRight ->
              matchTypes isKind substitution left actualLeft
                >>= \next -> matchTypes isKind next right actualRight
            _ -> Nothing

    -- The evidence can have a family application. A reduction of it would
    -- match an equation here again, and the match would not stop.
    withoutFamilies = env {teFamilyAxioms = Map.empty}

    -- Whether the next argument of a constructor application is a kind.
    takesKind function =
      case typeHead function of
        Just name
          | Just header <- lookupTypeHeader env name ->
              let count = length (typeArguments function)
               in or (drop count (dependentArgumentPositions header (count + 1)))
        _ -> False

    -- A family application is equal to the type that it reduces to. It is
    -- not an application of its head. Thus the pattern @f x@ of @Defined (f
    -- x) = Defined f@ does not match a stuck @F s@, and @f@ does not get the
    -- bare @F@. Only a pattern with the same family head matches a family
    -- application, as the left side of an axiom of that family. An
    -- over-applied family, as @F s b@ for @F@ with one argument, is an
    -- application of @F s@.
    splitsFamilyApplication patternType actualType =
      isSaturatedFamily env actualType && typeHead patternType /= typeHead actualType

-- | Reduce the type synonyms and the type family applications of two types,
-- then compare their structure. Local evidence can equate representations
-- and the kind arguments of a type constructor.
typesEqual :: TypeEnv -> Type -> Type -> Bool
typesEqual env left right =
  -- The comparison is reflexive, so two types of one form need no
  -- reduction.
  left == right || reducedLeft == reducedRight || eq reducedLeft reducedRight
  where
    -- The comparison of the two reduced types is only a short way. Most
    -- types that are equal have one form after the reduction, for example
    -- @Type@ and @TYPE LiftedRep@, and this test reads no binder. For
    -- different forms, 'eq' still decides. It examines each binder in
    -- scope for local evidence, so its cost increases with the number of
    -- the binders in scope.
    reducedLeft = reduceType env left
    reducedRight = reduceType env right
    -- Most scopes have no local evidence. Then the representations of
    -- the two types need no kind. The test must not reduce the evidence.
    -- The evidence @Compare a b ~ 'LT@ needs the match of the equation
    -- @Compare a a@, and that match compares @a@ with @b@ here again.
    canHaveEvidence = any (canGiveEquality env) (teBinders env)
    evidence = localEqualities env
    arrow = functionArrowConstructor (tePrimPackage env)
    eq first second
      | canHaveEvidence, runtimeRepresentationsEqual env evidence first second = True
    -- The kind arguments of a type constructor are erased like every
    -- other kind, so local nominal evidence may equate them. Its value
    -- type arguments still require a cast.
    eq first second
      | (TyCon headName, arguments1) <- spine [] first,
        (TyCon headName2, arguments2) <- spine [] second,
        headName == headName2,
        length arguments1 == length arguments2,
        Just header <- lookupTypeHeader env headName,
        let dependent = dependentArgumentPositions header (length arguments1),
        or dependent =
          and (zipWith3 argumentEqual dependent arguments1 arguments2)
      where
        argumentEqual isKind a b = eq a b || (isKind && kindsEqual env a b)
        spine args (TyApp function argument) = spine (argument : args) function
        spine args headType = (headType, args)
    eq (TyVar a) (TyVar b) = a == b
    eq (TyCon a) (TyCon b) = a == b
    eq (TyLit kind1 literal1) (TyLit kind2 literal2) = kind1 == kind2 && literal1 == literal2
    eq (TyApp function1 argument1) (TyApp function2 argument2) =
      eq function1 function2 && eq argument1 argument2
    eq (TyFun r1a r2a a1 b1) (TyFun r1b r2b a2 b2) =
      eq r1a r1b && eq r2a r2b && eq a1 a2 && eq b1 b2
    -- A saturated arrow application is the function type. Its
    -- representations follow from the argument and the result, so the
    -- comparison does not need them.
    eq (TyFun _ _ a1 b1) (TyApp (TyApp (TyCon name) a2) b2)
      | name == arrow = eq a1 a2 && eq b1 b2
    eq (TyApp (TyApp (TyCon name) a1) b1) (TyFun _ _ a2 b2)
      | name == arrow = eq a1 a2 && eq b1 b2
    eq (TyForAll binder1 body1) (TyForAll binder2 body2) =
      eq (binderType binder1) (binderType binder2)
        && typesEqual (extendBinder env binder1) body1 (substType (binderName binder2) (TyVar (binderName binder1)) body2)
    eq (TyExists binder1 body1) (TyExists binder2 body2) =
      let (binder, sameBody1, sameBody2) = sameBinderBodies binder1 body1 binder2 body2
       in eq (binderType binder1) (binderType binder2) && typesEqual (extendBinder env binder) sameBody1 sameBody2
    eq (TyEq a1 b1) (TyEq a2 b2) = eq a1 a2 && eq b1 b2
    eq _ _ = False

-- | Local nominal evidence can equate runtime representations in kinds
-- and FUN annotations. Equality between value types still requires a cast.
-- The caller gives the 'localEqualities' of the environment.
runtimeRepresentationsEqual :: TypeEnv -> [(Type, Type)] -> Type -> Type -> Bool
runtimeRepresentationsEqual env evidence left right =
  isRuntimeRepresentation left
    && isRuntimeRepresentation right
    && connected Set.empty left
  where
    isRuntimeRepresentation ty =
      fmap (reduceType env) (typeOf env ty) == Just (TyCon (runtimeRepConstructor (tePrimPackage env)))
    equalities =
      [ (reduceType env first, reduceType env second)
      | (first, second) <- evidence,
        isRuntimeRepresentation first,
        isRuntimeRepresentation second
      ]
    connected visited current
      | current == right = True
      | Set.member current visited = False
      | otherwise =
          any
            (connected (Set.insert current visited))
            [ next
            | (first, second) <- equalities,
              next <- [second | current == first] <> [first | current == second]
            ]

-- | The equalities that the local nominal evidence in scope gives.
--
-- Evidence that a type variable is equal to a type also equates their
-- kinds. The heterogeneous given @v ~~ v'@ with @v : k -> TYPE rep@ and
-- @v' : Type -> Type@ gives @k ~ Type@ and @rep ~ LiftedRep@. The given
-- @x ~~ (a -> b)@ with @x : TYPE rep@ gives @rep ~ LiftedRep@.
--
-- Evidence that two arrow kinds are equal also equates their parts. The
-- kind equality @k1 -> k2 -> k ~ Type -> Type -> Type@ of a match on
-- @HRefl@ gives @k1 ~ Type@, @k2 ~ Type@ and @k ~ Type@. The same is true
-- for two applications of one injective type constructor. The equality
-- @'[k] ~ '[Type]@ gives @k ~ Type@.
--
-- A dictionary has the evidence of its superclasses in its fields. See
-- 'evidenceEqualities'.
localEqualities :: TypeEnv -> [(Type, Type)]
localEqualities env = impliedEqualities env (fst (localEvidence env))

-- | The equalities of the binders in scope, and the types of the binders
-- and fields that are a type family application which does not reduce.
localEvidence :: TypeEnv -> ([(Type, Type)], [Type])
localEvidence env = foldMap (evidenceEqualities env) (Map.elems (teBinders env))

-- | The equalities, with those of their parts and of their kinds.
impliedEqualities :: TypeEnv -> [(Type, Type)] -> [(Type, Type)]
impliedEqualities env equalities =
  concat
    [ (left, right) : arrowEqualities left right <> variableKindEqualities left right <> applicationEqualities env left right <> injectiveParts env left right
    | (left, right) <- equalities
    ]
  where
    -- An equality of two types is also an equality of their kinds. Two
    -- constructor applications have the same kind. A type variable and a
    -- type family application that does not reduce can have another kind
    -- than the other side, as in @Interpret a x ~~ Interpret b x@ with @a ::
    -- Atom k1@ and @b :: Atom k2@.
    variableKindEqualities left right
      | hasOpenKind left || hasOpenKind right = kindEqualities env left right
      | otherwise = []
    hasOpenKind ty =
      case ty of
        TyVar {} -> True
        _ -> case typeHead ty of
          Just name -> isFamilyName env name
          Nothing -> False
    arrowEqualities left@TyFun {} right@TyFun {} = splitKinds env (reduceType env left) (reduceType env right)
    arrowEqualities _ _ = []

-- | The equalities that a value of a type is evidence for. The type can be
-- an equality or a dictionary with an equality in its fields. With @class (k
-- ~ Type) => C k@, a dictionary of @C k@ gives @k ~ Type@. A dictionary of
-- the constraint tuple @(k ~ Type, Show a)@ gives it too.
--
-- A class can be its own superclass through other classes, so a path of the
-- search has each class at most 'superClassFuel' times. A field that is a
-- parameter of the class has a part of the type, so it does not count.
--
-- The second result has the types that can become an equality or a
-- dictionary when other equalities rewrite them. An example is the
-- constraint @CF x k@ with the type family @CF@.
evidenceEqualities :: TypeEnv -> Type -> ([(Type, Type)], [Type])
evidenceEqualities env = evidence []
  where
    evidence seen ty
      | canBeEquality env ty = equalities seen (reduceType env ty)
      | otherwise = fields seen ty
    equalities seen ty =
      case ty of
        TyEq left right -> ([(left, right)], [])
        TyApp (TyApp function left) right
          | Just name <- typeHead function, isEqualityDictionary env name -> ([(left, right)], [])
        _
          | maybe False (isFamilyName env) (typeHead ty) -> ([], [ty])
          | otherwise -> fields seen ty
    fields seen ty =
      case typeHead ty of
        Just name
          | length (filter (== name) seen) < superClassFuel,
            Just header <- lookupHeaderType env =<< evidenceConstructor env name,
            let (parameters, types) = dictionaryFields header,
            let instantiation = Map.fromList (zip parameters (typeArguments ty)) ->
              foldMap (\field -> evidence (if isParameter field then seen else name : seen) (substTypes instantiation field)) types
        _ -> ([], [])
    isParameter field =
      case field of
        TyVar {} -> True
        _ -> False

-- | The equalities of the parts of the kinds of two equal types.
kindEqualities :: TypeEnv -> Type -> Type -> [(Type, Type)]
kindEqualities env left right =
  case (typeOf env left, typeOf env right) of
    (Just leftKind, Just rightKind) -> splitKinds env (reduceType env leftKind) (reduceType env rightKind)
    _ -> []

-- | The equalities of the parts of two equal applications, and of the kinds
-- of these parts. A match on @App :: Rep f -> Rep a -> Rep (f a)@ with @f ::
-- k -> Type@ gives @f a ~ (b -> c)@. The parts are @f ~ (->) b@ and @a ~
-- c@, and their kinds give @k ~ Type@. The application of a variable can
-- have parts with other kinds than those of the other side. So can a family
-- application with more arguments than the family takes. With @F \@k Int ::
-- k -> Type@, the equality @F \@k Int a ~ Maybe Bool@ gives @k ~ Type@.
applicationEqualities :: TypeEnv -> Type -> Type -> [(Type, Type)]
applicationEqualities env left right
  | hasOpenHead left || hasOpenHead right,
    Just ((leftFunction, rightFunction), (leftArgument, rightArgument)) <- projectApplication env (left, right) =
      equalities leftFunction rightFunction
        <> equalities leftArgument rightArgument
        <> applicationEqualities env leftFunction rightFunction
  | otherwise = []
  where
    equalities leftPart rightPart = (leftPart, rightPart) : kindEqualities env leftPart rightPart
    -- 'projectApplication' does not split a saturated family application.
    hasOpenHead ty =
      case ty of
        TyApp function _ -> isOpenHead function
        _ -> False
    isOpenHead ty =
      case ty of
        TyVar {} -> True
        TyCon name -> isFamilyName env name
        TyApp function _ -> isOpenHead function
        _ -> False

-- | Equality between kinds. Two shapes count as the same kind beyond
-- structural equality:
--
-- * A type constructor's header binds every parameter with a forall, so a
--   partial application such as @Sum f g@ has the kind
--   @forall (p : Type). Type@ while a binder annotated @Type -> Type@ has a
--   FUN kind; the two describe the same non-dependent kind function.
--
-- * Kinds are erased, so local nominal evidence such as the
--   @k ~ (Type -> Type)@ a GADT match binds may equate them without a cast,
--   as it already does for runtime representations. Equality between the
--   types of values still requires a cast.
kindsEqual :: TypeEnv -> Type -> Type -> Bool
kindsEqual env expected actual =
  same expected actual || same (refineKind env expected) (refineKind env actual)
  where
    same first second = typesEqual env first second || kindFunctionsEqual env first second

-- | Rewrite the type variables and the type family applications of a kind
-- with the local nominal evidence that equates them to another type. With
-- the evidence @G x ~ Type@, the kind @G x@ becomes @Type@.
--
-- Two equalities of the same left side give more equalities. The evidence
-- @as ~ (b1 : bs1)@ and @as ~ (b2 : bs2)@ of two matches gives @bs1 ~ bs2@.
-- The evidence @k2 ~ k1@ and @k2 ~ Type@ gives @k1 ~ Type@. If neither side
-- of an equality can be a left side, its parts give the equalities.
--
-- The equalities can also rewrite the type of a binder to an equality. With
-- @type instance CF Int k = (k ~ Type)@, the evidence @x ~ Int@ and @CF x k@
-- gives @k ~ Type@.
refineKind :: TypeEnv -> Type -> Type
refineKind env = refineKindWith env (settle (length stuckTypes) equalities)
  where
    (equalities, stuckTypes) = localEvidence env
    settle :: Int -> [(Type, Type)] -> [(Type, Type)]
    settle fuel known
      | fuel <= 0 || null new = implied
      | otherwise = settle (fuel - 1) (known <> new)
      where
        implied = impliedEqualities env known
        new = filter (`notElem` known) (concatMap (fst . evidenceEqualities env . refineKindWith env implied) stuckTypes)

-- | 'refineKind' with the given equalities.
refineKindWith :: TypeEnv -> [(Type, Type)] -> Type -> Type
refineKindWith env equalities ty
  -- A type without a variable and without a type family stays as it is.
  -- Such a type, as @BoxedRep Lifted@, is the usual case, and the test does
  -- not reduce the type of each binder in scope.
  | not (hasOpenPart ty) = ty
  | Map.null rules = ty
  | otherwise = go (Map.size rules + 1) ty
  where
    hasOpenPart part = hasTypeVariable part || hasFamily part
    hasFamily part =
      case part of
        TyCon name -> isFamilyName env name
        TyApp function argument -> hasFamily function || hasFamily argument
        TyFun r1 r2 argument result -> any hasFamily [r1, r2, argument, result]
        TyEq left right -> hasFamily left || hasFamily right
        _ -> False
    hasPart part whole =
      part == whole
        || case whole of
          TyApp function argument -> hasPart part function || hasPart part argument
          TyFun r1 r2 argument result -> any (hasPart part) [r1, r2, argument, result]
          TyEq left right -> hasPart part left || hasPart part right
          TyForAll _ body -> hasPart part body
          TyExists _ body -> hasPart part body
          _ -> False
    isFamily = maybe False (isFamilyName env) . typeHead
    rules = Map.fromListWith preferConstructor (definitions <> joined [] definitions)
    substitution = Map.fromList [(name, other) | (TyVar name, other) <- Map.toList rules]
    -- The rules for the variables also rewrite the left side of a family.
    families = closeKeys (Map.size rules) (Map.fromListWith preferConstructor [(rewriteVariables family, other) | (family, other) <- Map.toList rules, isFamily family])
    -- The rules for the families also rewrite the arguments of the left
    -- side of another family. The rule for the left side as it was stays.
    closeKeys :: Int -> Map Type Type -> Map Type Type
    closeKeys fuel known
      | fuel <= 0 || Map.keysSet next == Map.keysSet known = known
      | otherwise = closeKeys (fuel - 1) next
      where
        next = Map.unionWith preferConstructor known (Map.fromListWith preferConstructor [(rewritten, other) | (family, other) <- Map.toList known, let rewritten = replaceParts known family, rewritten /= family])
    rewriteVariables = repeated (Map.size substitution + 1) (substTypes substitution)
    definitions = concatMap definition equalities
    definition (left, right) =
      case orient left right of
        [] | left /= right -> concatMap definition (injectiveParts env left right <> applicationEqualities env left right)
        oriented -> [(from, other) | (from, other) <- oriented, not (occursIn from other)]
    occursIn from other =
      case from of
        TyVar name -> typeUsesName name other
        _ -> hasPart from other
    joined _ [] = []
    joined seen (new@(from, other) : rest)
      | new `elem` seen = joined seen rest
      | otherwise =
          let implied = concat [concatMap definition ((other, earlier) : injectiveParts env other earlier <> applicationEqualities env other earlier) | (earlierFrom, earlier) <- seen, earlierFrom == from]
           in implied <> joined (new : seen) (rest <> implied)
    -- Two variables rewrite the greater name to the smaller one, so both
    -- sides of a comparison reach the same representative.
    orient (TyVar left) (TyVar right)
      | left == right = []
      | left > right = [(TyVar left, TyVar right)]
      | otherwise = [(TyVar right, TyVar left)]
    orient left@TyVar {} right = [(left, right)]
    orient left right@TyVar {} = [(right, left)]
    orient left right
      | left == right = []
      | isFamily left, not (isFamily right) || left > right = [(left, right)]
      | isFamily right = [(right, left)]
      | otherwise = []
    preferConstructor first second =
      case first of
        TyVar {} -> second
        _
          | isFamily first, not (isVariable second) -> second
          | otherwise -> first
    isVariable part =
      case part of
        TyVar {} -> True
        _ -> False
    go fuel = repeated fuel (replaceFamilies . substTypes substitution)
    repeated :: Int -> (Type -> Type) -> Type -> Type
    repeated fuel step current
      | fuel <= 0 || next == current = current
      | otherwise = repeated (fuel - 1) step next
      where
        next = step current
    -- A binder can have the name of a variable in a left side, so the
    -- rewrite does not go below a binder.
    replaceFamilies = replaceWith families
    replaceWith known current
      | Map.null known = current
      | Just other <- Map.lookup current known = other
      | otherwise = replaceParts known current
    replaceParts known current =
      case current of
        TyApp function argument -> TyApp (replaceWith known function) (replaceWith known argument)
        TyFun r1 r2 argument result -> TyFun (replaceWith known r1) (replaceWith known r2) (replaceWith known argument) (replaceWith known result)
        TyEq left right -> TyEq (replaceWith known left) (replaceWith known right)
        _ -> current

kindFunctionsEqual :: TypeEnv -> Type -> Type -> Bool
kindFunctionsEqual env left right =
  compareKinds env (reduceType env left) (reduceType env right)
  where
    compareKinds scope first second
      | typesEqual scope first second = True
    compareKinds scope (TyFun _ _ argument result) (TyForAll binder body) =
      not (typeUsesName (binderName binder) body)
        && typesEqual scope argument (binderType binder)
        && compareKinds scope result body
    compareKinds scope (TyForAll binder body) (TyFun _ _ argument result) =
      not (typeUsesName (binderName binder) body)
        && typesEqual scope (binderType binder) argument
        && compareKinds scope body result
    -- The kind @forall k. k -> Type@ of a class parameter and the kind
    -- @forall (k : Type). forall (b : k). Type@ of a partial application.
    compareKinds scope (TyForAll binder1 body1) (TyForAll binder2 body2) =
      typesEqual scope (binderType binder1) (binderType binder2)
        && compareKinds (extendBinder scope binder1) body1 (substType (binderName binder2) (TyVar (binderName binder1)) body2)
    compareKinds _ _ _ = False
