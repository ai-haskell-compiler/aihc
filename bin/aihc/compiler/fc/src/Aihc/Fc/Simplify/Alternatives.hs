{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The alternatives of a case: construction, merges and shared parts.
module Aihc.Fc.Simplify.Alternatives
  ( shareAlternatives,
    mergeProgramAlternatives,
    impliedLiteralLimit,
    impliedSizeLimit,
    unboxedFieldCase,
    nestedComponentCase,
    literalArguments,
    mkCase,
    rebuildCase,
    literalEqualityCase,
    decidedComparison,
    threeWayEqualityCase,
  )
where

import Aihc.Fc.Equivalence (alphaCorrespondence, alphaEquivalent)
import Aihc.Fc.Facts (decideComparison)
import Aihc.Fc.Name
import Aihc.Fc.Normalize (normalizeCaseAlternatives)
import Aihc.Fc.Simplify.Occurrence (Occurrences (..), occurrences, unused)
import Aihc.Fc.Simplify.View (isCheapValue, isTrivial, peelCasts, rebuildSpine, splitForAlls, typeSpine)
import Aihc.Fc.Simplify.Primitive (foreignSignature, isPurePrimitiveCall, safePrimitiveCall)
import Aihc.Fc.Simplify.Env (Scoped (..), Simpl (..), SimplFixed (..), SimplM, freshLocal, knownTop)
import Aihc.Fc.Simplify.Cast (splitConstructorType)
import Aihc.Fc.Simplify.KnownCase (matchesLiteral)
import Aihc.Fc.Size (exprSizeAtMost, isLiftedBinder, isLiftedExpr, isLiftedType, isStrictBinder)
import Aihc.Fc.StrictField (evaluateStrictFieldNames)
import Aihc.Fc.Subst (substExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (mapSubexpressions)
import Aihc.Fc.TypeOf (TypeEnv (..), caseResultType, exprType, extendBinder, lookupHeaderType, reduceType, repOf, typeEnvFromProgram, typeHead)
import Aihc.Fc.Views (collectSpine, exprMentionsAny, freeTypeVariables)
import Aihc.Fc.Wired (liftedRepName, wiredGhcTypes)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Control.Applicative ((<|>))
import Control.Monad (foldM, guard)
import Data.Either (lefts, rights)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Share the right-hand side of constructor alternatives that are the
-- same up to the fields that they use. The shared code goes into one
-- default alternative, and a small case on the case binder reads each
-- field that the code uses:
--
-- > case h of { FileHandle _ s -> a[s]; DuplexHandle _ _ s -> a[s] }
--
-- is
--
-- > case h as b of { _ -> let! s = case b of { FileHandle _ s1 -> s1; DuplexHandle _ _ s2 -> s2 }; a[s] }
--
-- The read of a field must not evaluate it, because the original code
-- does not. Thus each field that the code uses must be unlifted, or a
-- strict field, which holds a value that is evaluated already. Each
-- field read costs a test of the constructor, so the code must be large
-- and use at most 'sharedFieldLimit' fields.
--
-- The case must have no default alternative, because the shared code
-- takes its place. The case must have a binder, or a variable as its
-- scrutinee, for the reads.
--
-- A strict let of a case is a case of a case, and the simplifier copies
-- the code after it into each alternative again when the copy is small
-- enough. Thus this rewrite does not run in the walk, but once after it:
-- see 'shareAlternatives'.
shareFieldAlternatives :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> SimplM (Maybe (NE.NonEmpty Alt))
shareFieldAlternatives types scrutinee binder alternatives
  | any ((== AltDefault) . altCon) alternatives || length alternatives > mergeAlternativeLimit = pure Nothing
  | otherwise =
      case (listToMaybe [group | leader <- NE.toList alternatives, Just group <- [sharedGroup leader]], binder, scrutinee) of
        (Just (leader, members, used), Just named, _) -> Just <$> build (ExVar (binderName named)) leader members used
        (Just (leader, members, used), Nothing, ExVar {}) -> Just <$> build scrutinee leader members used
        _ -> pure Nothing
  where
    build selected leader members used = do
      let group = (leader, Map.fromList [(field, field) | field <- used]) : members
          sharedCons = map (altCon . fst) group
      fieldReads <- mapM (fieldRead selected group) (filter ((`elem` used) . binderName) (altBinders leader))
      let rhs = foldr bindRead (altRhs leader) fieldReads
          others = [alternative | alternative <- NE.toList alternatives, altCon alternative `notElem` sharedCons]
      pure (NE.fromList (others <> [Alt AltDefault [] [] rhs]))
    -- A case on the selected value that reads one field in each
    -- alternative of the group.
    fieldRead selected group fieldBinder = do
      readAlternatives <- mapM (readAlternative (binderName fieldBinder)) group
      pure (fieldBinder, ExCase selected Nothing (NE.fromList readAlternatives))
    readAlternative field (alternative, correspondence) = do
      fresh <- mapM (\named -> (\name -> named {binderName = name}) <$> freshLocal (binderName named)) (altBinders alternative)
      let target = correspondence Map.! field
          renamed = Map.fromList (zip (map binderName (altBinders alternative)) (map binderName fresh))
      pure (Alt (altCon alternative) [] fresh (ExVar (renamed Map.! target)))
    bindRead (fieldBinder, readCase) rest
      | isLiftedType types (binderType fieldBinder) = ExCase readCase (Just fieldBinder) (Alt AltDefault [] [] rest NE.:| [])
      | otherwise = ExLet (Bind fieldBinder readCase) rest
    -- The alternatives that share the code of the leader, each with the
    -- field it uses for each field of the leader, and the fields of the
    -- leader that the code uses.
    sharedGroup leader
      | AltData _ <- altCon leader,
        null (altTypeBinders leader),
        uniformAlternative types leader,
        used@(_ : _) <- usedFields leader,
        length used <= sharedFieldLimit,
        all (shareable leader) used,
        not (exprSizeAtMost types sharedSizeLimit (altRhs leader)),
        members@(_ : _) <- [(other, correspondence) | other <- NE.toList alternatives, altCon other /= altCon leader, Just correspondence <- [matching leader used other]] =
          Just (leader, members, used)
      | otherwise = Nothing
    matching leader used other = do
      AltData _ <- Just (altCon other)
      guard (null (altTypeBinders other) && uniformAlternative types other)
      correspondence <- alphaCorrespondence (Set.fromList (map binderName (altBinders leader))) (Set.fromList (map binderName (altBinders other))) (altRhs leader) (altRhs other)
      guard (Map.keysSet correspondence == Set.fromList used)
      guard (and [shareable other target && fieldType leader field == fieldType other target | (field, target) <- Map.toList correspondence])
      Just correspondence
    usedFields alternative = [binderName named | named <- altBinders alternative, not (unused (binderName named) (altRhs alternative))]
    fieldType alternative field = listToMaybe [binderType named | named <- altBinders alternative, binderName named == field]
    shareable alternative field =
      case (altCon alternative, List.findIndex ((== field) . binderName) (altBinders alternative)) of
        (AltData con, Just position) ->
          maybe False (not . isLiftedType types) (fieldType alternative field)
            || position `IntSet.member` MonoidMap.get con (teConStrictFields types)
        _ -> False

-- | Share the right-hand side of alternatives that are the same up to the
-- fields that they use through a join point: a local function that each
-- alternative calls in tail position with its fields.
--
-- > case h of { FileHandle path _ -> a[path]; DuplexHandle path _ _ -> a[path]; … }
--
-- is
--
-- > let _join = λpath. a[path] in case h of { FileHandle path _ -> _join path; DuplexHandle path _ _ -> _join path; … }
--
-- GRIN compiles a saturated call of a local function as a direct call,
-- and it allocates no closure for a function that only such calls use.
-- This form applies where 'shareFieldAlternatives' does not: next to a
-- default alternative, for literal alternatives, and for lazy fields.
--
-- The join point takes the case binder when the code uses it. A join
-- point that takes nothing else takes the case binder, so that it is a
-- function and not a thunk. A case with no binder then needs a variable
-- as its scrutinee.
joinEqualAlternatives :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> SimplM (Maybe Expr)
joinEqualAlternatives types scrutinee binder alternatives
  | length alternatives > mergeAlternativeLimit = pure Nothing
  | otherwise =
      case listToMaybe [group | leader <- NE.toList alternatives, Just group <- [joinGroup leader]] of
        Nothing -> pure Nothing
        Just (leader, members, used) -> do
          let fieldBinders = filter ((`elem` used) . binderName) (altBinders leader)
              usesBinder = not (all ((`unused` altRhs leader) . binderName) binder)
              extra = case (binder, scrutinee) of
                (Just named, _)
                  | usesBinder || null fieldBinders -> Just (Just (named, ExVar (binderName named)))
                  | otherwise -> Just Nothing
                (Nothing, ExVar name)
                  | null fieldBinders -> (\ty -> Just (Binder name ty, scrutinee)) <$> exprType types scrutinee
                  | otherwise -> Just Nothing
                _
                  | null fieldBinders -> Nothing
                  | otherwise -> Just Nothing
          case (extra, caseResultType types binder alternatives) of
            (Just extraParameter, Just resultType) -> do
              joinName <- freshLocal (Name "_join" SortValue (OriginLocal (Unique 0)))
              extraBinder <- case extraParameter of
                Just (named, _) | not usesBinder -> (\name -> Just named {binderName = name}) <$> freshLocal (binderName named)
                Just (named, _) -> pure (Just named)
                Nothing -> pure Nothing
              let parameters = fieldBinders <> foldr (:) [] extraBinder
                  extraArgument = foldr ((:) . snd) [] extraParameter
                  typeEnv = List.foldl' extendBinder types parameters
              case foldM (\inner parameter -> arrow typeEnv (binderType parameter) inner) resultType (reverse parameters) of
                Nothing -> pure Nothing
                Just joinType -> do
                  let call arguments = rebuildSpine (ExVar joinName) (map Right (arguments <> extraArgument))
                      calls =
                        Map.fromList
                          ( (altCon leader, call (map (ExVar . binderName) fieldBinders))
                              : [(altCon other, call [ExVar (correspondence Map.! binderName field) | field <- fieldBinders]) | (other, correspondence) <- members]
                          )
                      alternatives' = fmap (\alternative -> maybe alternative (\rhs -> alternative {altRhs = rhs}) (Map.lookup (altCon alternative) calls)) alternatives
                      -- An alternative can give its case binder, a strict
                      -- field or the variable that the case evaluates to a
                      -- strict field. The join point is not in the case, so
                      -- it evaluates such a name itself, see
                      -- 'evaluateStrictFieldNames'.
                      evaluatedNames = map binderName parameters <> [name | ExVar name <- [fst (peelCasts scrutinee)]]
                      !code = altRhs leader
                      joinBody = evaluateStrictFieldNames typeEnv (`elem` evaluatedNames) (foldr ExLam code parameters)
                  pure (Just (ExLet (Bind (Binder joinName joinType) joinBody) (ExCase scrutinee binder alternatives')))
            _ -> pure Nothing
  where
    arrow env argument result = do
      argumentRep <- repOf env argument
      resultRep <- repOf env result
      Just (TyFun argumentRep resultRep argument result)
    joinGroup leader
      | null (altTypeBinders leader),
        uniformAlternative types leader,
        not (exprSizeAtMost types joinSizeLimit (altRhs leader)),
        used <- usedFields leader,
        members@(_ : _) <- [(other, correspondence) | other <- NE.toList alternatives, altCon other /= altCon leader, Just correspondence <- [matching leader used other]] =
          Just (leader, members, used)
      | otherwise = Nothing
    matching leader used other = do
      guard (null (altTypeBinders other) && uniformAlternative types other)
      correspondence <- alphaCorrespondence (Set.fromList (map binderName (altBinders leader))) (Set.fromList (map binderName (altBinders other))) (altRhs leader) (altRhs other)
      guard (Map.keysSet correspondence == Set.fromList used)
      guard (and [fieldType leader field == fieldType other target | (field, target) <- Map.toList correspondence])
      Just correspondence
    usedFields alternative = [binderName named | named <- altBinders alternative, not (unused (binderName named) (altRhs alternative))]
    fieldType alternative field = listToMaybe [binderType named | named <- altBinders alternative, binderName named == field]

-- | The smallest code that 'joinEqualAlternatives' shares.
joinSizeLimit :: Int
joinSizeLimit = 10

-- | Test a run of consecutive integer literals that select the same code
-- with one range test, as GHC does for a dense set of alternatives:
--
-- > case x of { 32# -> a; 9# -> a; 10# -> a; 11# -> a; 12# -> a; 13# -> a; _ -> b }
--
-- is
--
-- > let! v = x; case leWord# (int2Word# (v -# 9#)) 4## of { 1# -> a; _ -> case v of { 32# -> a; _ -> b } }
--
-- The subtraction wraps, so a value below the run gives a large word. A
-- primitive call names its primitive and its type itself, so the rewrite
-- needs no import. The run must have at least 'rangeRunLimit' values.
rangeAlternatives :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> SimplM (Maybe Expr)
rangeAlternatives types scrutinee binder alternatives
  | [Alt AltDefault [] [] _] <- defaults,
    Just scrutineeType <- maybe (exprType types scrutinee) (Just . binderType) binder,
    Just (TyCon intName) <- Just (reduceType types scrutineeType),
    nameText intName == "Int#",
    Just (rep, run, rhs) <- listToMaybe (mapMaybe longestRun groups),
    -- The program must know the word type that the test uses.
    -- 'passTypeNames' has the names that this pass makes.
    Just _ <- lookupHeaderType types (Name "Word#" SortTypeConstructor (OriginTop (tePrimPackage types) "GHC.Prim")) = do
      valueName <- case (binder, scrutinee) of
        (Just named, _) -> pure (binderName named)
        (Nothing, ExVar name) -> pure name
        _ -> freshLocal (Name "value" SortValue (OriginLocal (Unique 0)))
      let package = tePrimPackage types
          primitive text = Name text SortValue (OriginTop package "GHC.Prim")
          wordType = TyCon (Name "Word#" SortTypeConstructor (OriginTop package "GHC.Prim"))
          wordRep = TyCon (wiredGhcTypes package "WordRep" SortDataConstructor)
          lifted = TyCon (liftedRepName package)
          binary left right result = TyFun left lifted scrutineeType (TyFun right result scrutineeType scrutineeType)
          call text ty = ExForeignCall (ForeignCall (primitive text) Prim [] ty) []
          low = minimum run
          high = maximum run
          value = ExVar valueName
          difference = call "-#" (binary rep rep rep) [value, ExLit (LitInt rep low) scrutineeType]
          asWord = call "int2Word#" (TyFun rep wordRep scrutineeType wordType) [difference]
          test = call "leWord#" (TyFun wordRep lifted wordType (TyFun wordRep rep wordType scrutineeType)) [asWord, ExLit (LitInt wordRep (high - low)) wordType]
          rest = [alternative | alternative <- NE.toList alternatives, altCon alternative `notElem` [AltLit (LitInt rep literal) | literal <- run]]
          inner = ExCase value Nothing (NE.fromList rest)
          ranged = ExCase test Nothing (Alt (AltLit (LitInt rep 1)) [] [] rhs NE.:| [Alt AltDefault [] [] inner])
          valueBinder = Binder valueName scrutineeType
      pure $ Just $ case (binder, scrutinee) of
        (Nothing, ExVar {}) -> ranged
        _ -> ExCase scrutinee (Just valueBinder) (Alt AltDefault [] [] ranged NE.:| [])
  | otherwise = pure Nothing
  where
    (defaults, others) = List.partition ((== AltDefault) . altCon) (NE.toList alternatives)
    literals = [(rep, value, rhs) | Alt (AltLit (LitInt rep value)) [] [] rhs <- others]
    groups =
      List.foldr
        ( \(rep, value, rhs) acc -> case List.break (\(_, _, rhs') -> alphaEquivalent rhs rhs') acc of
            (before, (rep', values, rhs') : after) -> before <> ((rep', value : values, rhs') : after)
            _ -> (rep, [value], rhs) : acc
        )
        []
        literals
    longestRun (rep, values, rhs) =
      let sorted = List.sort values
          runs = List.foldr (\v acc -> case acc of r@(next : _) : more | next == v + 1 -> (v : r) : more; _ -> [v] : acc) [] sorted
          best = List.maximumBy (\a b -> compare (length a) (length b)) runs
       in if null sorted || length best < rangeRunLimit then Nothing else Just (rep, best, rhs)

-- | The fewest consecutive literals that 'rangeAlternatives' tests with
-- one range test.
rangeRunLimit :: Int
rangeRunLimit = 3

-- | Share equal code in the constructor alternatives of each case of a
-- simplified body, after the walk. See 'shareFieldAlternatives'. When the
-- shared code is all that remains of a case on a variable that an outer
-- case evaluated already, the case goes, and the reads take the variable.
shareAlternatives :: TypeEnv -> Expr -> SimplM Expr
shareAlternatives = go Set.empty
  where
    go evaluated env expr =
      case expr of
        ExLam binder body -> ExLam binder <$> go evaluated (extendBinder env binder) body
        ExTyLam binder body -> ExTyLam binder <$> go evaluated (extendBinder env binder) body
        ExLet bind body -> do
          rhs <- go evaluated env (bindRhs bind)
          ExLet bind {bindRhs = rhs} <$> go evaluated (extendBinder env (bindBinder bind)) body
        ExRec binds body -> do
          let inner = List.foldl' extendBinder env (map bindBinder binds)
          binds' <- mapM (\bind -> (\rhs -> bind {bindRhs = rhs}) <$> go evaluated inner (bindRhs bind)) binds
          ExRec binds' <$> go evaluated inner body
        ExCase scrutinee binder alternatives -> do
          scrutinee' <- go evaluated env scrutinee
          let caseEnv = List.foldl' extendBinder env (foldr (:) [] binder)
              inside = evaluated <> Set.fromList (map binderName (foldr (:) [] binder)) <> scrutineeName scrutinee'
              alternativeEnv' alternative = List.foldl' extendBinder caseEnv (altTypeBinders alternative <> altBinders alternative)
          alternatives' <- mapM (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> go inside (alternativeEnv' alternative) (altRhs alternative)) alternatives
          shared <- shareFieldAlternatives caseEnv scrutinee' binder alternatives'
          case shared of
            Nothing -> do
              ranged <- rangeAlternatives env scrutinee' binder alternatives'
              case ranged of
                Just expr' -> pure expr'
                Nothing -> joined env scrutinee' binder alternatives' (8 :: Int)
            Just (Alt AltDefault [] [] rhs NE.:| [])
              | ExVar name <- scrutinee',
                Set.member name evaluated ->
                  pure (substExpr (foldMap (\named -> Map.singleton (binderName named) scrutinee') binder) rhs)
            Just merged -> pure (mkCase env scrutinee' binder merged)
        ExApp function argument -> ExApp <$> go evaluated env function <*> go evaluated env argument
        ExTyApp function ty -> (`ExTyApp` ty) <$> go evaluated env function
        ExAbsurd scrutinee resultType -> (`ExAbsurd` resultType) <$> go evaluated env scrutinee
        ExCast body coercion -> (`ExCast` coercion) <$> go evaluated env body
        ExPack package witness payload -> ExPack package witness <$> go evaluated env payload
        ExUnpack typeBinder binder package body -> do
          package' <- go evaluated env package
          ExUnpack typeBinder binder package' <$> go evaluated (extendBinder (extendBinder env typeBinder) binder) body
        ExForeignCall call types arguments -> ExForeignCall call types <$> mapM (go evaluated env) arguments
        ExVar {} -> pure expr
        ExLit {} -> pure expr
        ExCoercion {} -> pure expr
    scrutineeName scrutinee =
      case scrutinee of
        ExVar name -> Set.singleton name
        _ -> Set.empty
    -- Give each group of equal alternatives a join point, one group at a
    -- time. The calls are small, so a group shares only once.
    joined env scrutinee binder alternatives fuel = do
      result <- if fuel <= 0 then pure Nothing else joinEqualAlternatives env scrutinee binder alternatives
      case result of
        Just (ExLet bind (ExCase scrutinee' binder' alternatives')) -> ExLet bind <$> joined (extendBinder env (bindBinder bind)) scrutinee' binder' alternatives' (fuel - 1)
        _ -> pure (mkCase env scrutinee binder alternatives)

-- | Whether the right-hand side of an alternative can move to another
-- alternative: a literal or default alternative, or the alternative of a
-- constructor whose result type gives each of its type parameters as a
-- distinct variable. A match on another constructor, such as a GADT
-- constructor, can refine a type that its right-hand side needs.
uniformAlternative :: TypeEnv -> Alt -> Bool
uniformAlternative env alternative =
  case altCon alternative of
    AltData con
      | Just conType <- lookupHeaderType env con ->
          let (foralls, result) = splitForAlls env conType
              (_, resultArgs) = typeSpine (reduceType env result)
              variables = [name | TyVar name <- resultArgs]
           in length variables == length resultArgs
                && length (List.nub variables) == length variables
                && all (`elem` map binderName foralls) variables
      | otherwise -> False
    _ -> True

-- | The most fields that 'shareFieldAlternatives' reads for shared code.
sharedFieldLimit :: Int
sharedFieldLimit = 2

-- | The smallest code that 'shareFieldAlternatives' shares.
sharedSizeLimit :: Int
sharedSizeLimit = 10

-- | The most alternatives that a search for equal alternatives examines.
-- A case with many alternatives is a jump table, and the search compares
-- each pair.
mergeAlternativeLimit :: Int
mergeAlternativeLimit = 32

-- | The most literal alternatives that 'impliedLiteralAlternatives'
-- checks in one case.
impliedLiteralLimit :: Int
impliedLiteralLimit = 4

-- | The largest default alternative that 'impliedLiteralAlternatives'
-- simplifies again.
impliedSizeLimit :: Int
impliedSizeLimit = 60

-- | A strict match of a constructor with one unlifted field, whose
-- scrutinee is a case, a let or a recursive group, and whose every tail
-- is that constructor, as the result of @min 11 n@:
--
-- > let! I# y = case c of { 1# -> I# 11#; _ -> n' };
-- > rest
--
-- where @n'@ is a let of @I# n@. The tails give the field in place of the
-- constructor, so the match takes the field and no tail builds the box:
--
-- > let! y = case c of { 1# -> 11#; _ -> n };
-- > rest
--
-- A case of a case would copy @rest@ into each tail. This rewrite copies
-- nothing. Each tail is the constructor of a trivial field, a local or
-- top-level known constructor of a trivial field, or a tail that does
-- not return. Then the scrutinee only selects a variable or a literal.
-- Any other tail keeps the box, and the rewrite does not apply:
--
-- * A call in a tail would have to be taken apart by a case there, and
--   the smaller scrutinee would make the growing inliner copy the callee
--   at such sites.
-- * A field that computes, such as @x +# 1#@, in a tail of a case makes
--   a strict let of a case whose tails compute. A later walk pushes the body of such a let
--   into each tail, where the case of a case keeps one join point for it.
--
-- A scrutinee with one tail, such as a recursive group around a box of a
-- call, gives any field: the strict let then evaluates the call where the
-- match did.
--
-- The type has one constructor, and the case binder has no use.
--
-- The result is the field binder, the new scrutinee and the body of the
-- alternative, which is not simplified. The body stays after the strict
-- let, so the rewrite does not copy it.
unboxedFieldCase :: Simpl -> Expr -> Maybe Binder -> [Alt] -> SimplM (Maybe (Binder, Expr, Expr))
unboxedFieldCase env scrutinee binder alternatives
  | [Alt (AltData con) [] [field] rest] <- alternatives,
    maybe True ((`unused` rest) . binderName) binder,
    not (isLiftedBinder types field),
    isBranching scrutinee,
    Just conType <- lookupHeaderType types con,
    (_, [_], result) <- splitConstructorType types conType,
    Just tyCon <- typeHead (reduceType types result),
    Map.lookup tyCon (teDataCons types) == Just [con],
    tailList <- tails Set.empty scrutinee,
    any (isJust . knownField con) tailList,
    all (\(bound, expr) -> isAbsurd expr || maybe False (\argument -> single tailList || isTrivial argument) (knownField con (bound, expr))) tailList =
      pure (Just (field, rewrite con (binderType field) Set.empty scrutinee, rest))
  | otherwise = pure Nothing
  where
    types = spEnv env
    isAbsurd expr =
      case expr of
        ExAbsurd {} -> True
        _ -> False
    single list =
      case list of
        [_] -> True
        _ -> False
    isBranching expr =
      case expr of
        ExCase {} -> True
        ExLet {} -> True
        ExRec {} -> True
        _ -> False
    -- The tails of an expression, with the names bound around each one.
    tails bound expr =
      case expr of
        ExCase _ caseBinder caseAlternatives ->
          concat
            [ tails (Set.fromList (map binderName (foldr (:) [] caseBinder <> altBinders alternative)) <> bound) (altRhs alternative)
            | alternative <- NE.toList caseAlternatives
            ]
        ExLet bind body -> tails (Set.insert (binderName (bindBinder bind)) bound) body
        ExRec binds body -> tails (Set.fromList (map (binderName . bindBinder) binds) <> bound) body
        _ -> [(bound, expr)]
    -- The field of a tail that is the constructor, when it is known.
    knownField con (bound, expr) =
      case collectSpine expr of
        (ExVar name, args)
          | name == con,
            [argument] <- rights args ->
              Just argument
          | null args,
            Set.notMember name bound,
            Just body <- Map.lookup name (scopedEntries (spLocals env)) <|> knownTop env name,
            (ExVar bodyCon, bodyArgs) <- collectSpine body,
            bodyCon == con,
            [argument] <- rights bodyArgs,
            isCheapValue (spArity (spFixed env)) argument,
            not (exprMentionsAny bound argument) ->
              Just argument
        _ -> Nothing
    rewrite con fieldType bound expr =
      case expr of
        ExAbsurd inside _ -> ExAbsurd inside fieldType
        ExCase inside caseBinder caseAlternatives ->
          ExCase inside caseBinder (fmap (\alternative -> alternative {altRhs = rewrite con fieldType (Set.fromList (map binderName (foldr (:) [] caseBinder <> altBinders alternative)) <> bound) (altRhs alternative)}) caseAlternatives)
        ExLet bind body -> ExLet bind (rewrite con fieldType (Set.insert (binderName (bindBinder bind)) bound) body)
        ExRec binds body -> ExRec binds (rewrite con fieldType (Set.fromList (map (binderName . bindBinder) binds) <> bound) body)
        _ -> fromMaybe expr (knownField con (bound, expr))

-- | A strict match on an unboxed tuple whose alternative first takes a
-- component apart, as the bind of an @IO Int@ action does:
--
-- > let! (# s, v #) = case n of { 1# -> (# s0, I# e1 #); _ -> ... };
-- > let! I# x = v;
-- > rest
--
-- The tails of the scrutinee give the fields of the component in place of
-- the component, so the match takes the fields and no tail builds the box:
--
-- > let! (# s, x #) = case n of { 1# -> (# s0, e1 #); _ -> ... };
-- > rest
--
-- A case of a case would copy @rest@ into each tail, and a join point
-- would still take the box. This rewrite copies nothing: each tail
-- changes in place. A tail that builds the tuple gives the arguments of
-- the constructor, or a case on an evaluated component. Any other tail
-- is taken apart by a case on its tuple and then on its component.
--
-- The match evaluated the component at once, so the tails can evaluate it
-- too. A tail evaluates the arguments of a tuple in an order that is not
-- fixed, so a tail gives the fields in place only when the other
-- components are trivial or the fields are safe to evaluate early. The
-- rewrite applies only when at least one tail builds the constructor, the
-- component has one constructor, and the program has the larger tuple.
-- The two binders of the component, and the binder of the tuple, must
-- have no other use.
nestedComponentCase :: Simpl -> Expr -> Maybe Binder -> [Alt] -> SimplM (Maybe (Expr, Alt))
nestedComponentCase env scrutinee binder alternatives
  | [Alt (AltData tupleCon) [] components inner] <- alternatives,
    Map.lookup tupleCon (teConRepresentations types) == Just UnboxedTupleConstructor,
    maybe True ((`unused` inner) . binderName) binder,
    ExCase (ExVar componentName) innerBinder (Alt (AltData con) [] fields@(_ : _) rest NE.:| []) <- inner,
    (before, component : after) <- List.break ((== componentName) . binderName) components,
    maybe True ((`unused` rest) . binderName) innerBinder,
    unused componentName rest,
    isLiftedType types (binderType component),
    Just tyCon <- typeHead (reduceType types (binderType component)),
    Map.lookup tyCon (teDataCons types) == Just [con],
    position <- length before,
    flat <- before <> fields <> after,
    Just reps <- traverse (repOf types . binderType) flat,
    count <- T.pack (show (length flat)),
    -- 'passTypeNames' has the unboxed tuples.
    newCon <- wiredGhcTypes (tePrimPackage types) ("Tuple" <> count <> "#") SortDataConstructor,
    newTyCon <- wiredGhcTypes (tePrimPackage types) ("Tuple" <> count <> "#") SortTypeConstructor,
    isJust (lookupHeaderType types newCon),
    isJust (lookupHeaderType types newTyCon),
    newArguments <- reps <> map binderType flat,
    newType <- List.foldl' TyApp (TyCon newTyCon) newArguments,
    any (constructs tupleCon (length components) con position) (tails scrutinee) = do
      let build = List.foldl' ExApp (List.foldl' ExTyApp (ExVar newCon) newArguments)
          fieldsOf value =
            case collectSpine value of
              (ExVar head', spine) | head' == con, values <- rights spine, length values == length fields -> Just values
              _ -> Nothing
          trivialOthers values = all isTrivial (take position values <> drop (position + 1) values)
          freshBinders = mapM (\named -> (`Binder` binderType named) <$> freshLocal (binderName named))
          -- The tuple again, with the fields of the component in place.
          caseOnComponent value values = do
            binders <- freshBinders fields
            pure (ExCase value Nothing (Alt (AltData con) [] binders (build (take position values <> map (ExVar . binderName) binders <> drop (position + 1) values)) NE.:| []))
          rewrite evaluated expr =
            case expr of
              ExAbsurd inside _ -> pure (ExAbsurd inside newType)
              ExCase inside caseBinder caseAlternatives ->
                ExCase inside caseBinder
                  <$> traverse (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> rewrite (foldr (Set.insert . binderName) evaluated caseBinder) (altRhs alternative)) caseAlternatives
              ExLet bind body -> ExLet bind <$> rewrite evaluated body
              ExRec binds body -> ExRec binds <$> rewrite evaluated body
              _
                | Just values <- tupleValues tupleCon (length components) expr,
                  value <- values !! position ->
                    case (fieldsOf value, value) of
                      (Just arguments, _)
                        | trivialOthers values || and (zipWith safeField fields arguments) ->
                            pure (build (take position values <> arguments <> drop (position + 1) values))
                      (Nothing, ExVar name)
                        | trivialOthers values || Set.member name evaluated || Set.member name (spEvaluated env) ->
                            caseOnComponent value values
                      _ -> generic expr
                | otherwise -> generic expr
          generic expr = do
            binders <- freshBinders components
            body <- caseOnComponent (ExVar (binderName (binders !! position))) (map (ExVar . binderName) binders)
            pure (ExCase expr Nothing (Alt (AltData tupleCon) [] binders body NE.:| []))
      scrutinee' <- rewrite Set.empty scrutinee
      -- A lifted strict field of the component holds an evaluated value,
      -- but a component of the tuple does not show it. The match thus
      -- evaluates each such field that the rest uses, which only tests
      -- the value. A constructor in the rest can then take the field as
      -- a strict field again.
      let strict = MonoidMap.get con (teConStrictFields types)
          strictFields =
            [ binderName field
            | (index, field) <- zip [0 :: Int ..] fields,
              index `IntSet.member` strict,
              isLiftedType types (binderType field),
              not (unused (binderName field) rest)
            ]
          evaluate field inner' = ExCase (ExVar field) Nothing (Alt AltDefault [] [] inner' NE.:| [])
      pure (Just (scrutinee', Alt (AltData newCon) [] flat (foldr evaluate rest strictFields)))
  | otherwise = pure Nothing
  where
    types = spEnv env
    -- The components of a tail that builds the tuple.
    tupleValues tupleCon size expr =
      case collectSpine expr of
        (ExVar head', spine)
          | head' == tupleCon,
            values <- rights spine,
            length values == size ->
              Just values
        _ -> Nothing
    tails expr =
      case expr of
        ExCase _ _ caseAlternatives -> concatMap (tails . altRhs) caseAlternatives
        ExLet _ body -> tails body
        ExRec _ body -> tails body
        _ -> [expr]
    -- Whether a tail builds the tuple with the constructor in the component.
    constructs tupleCon size con position expr =
      case tupleValues tupleCon size expr of
        Just values | (ExVar head', _) <- collectSpine (values !! position) -> head' == con
        _ -> False
    safeField named value = isLiftedType types (binderType named) || isTrivial value || isJust (safePrimitiveCall types value)

-- | Replace the first argument of each call of a local function with a
-- literal. The result is 'Nothing' when a use of the function is not
-- such a call, or when every call already gives the literal.
literalArguments :: Name -> Expr -> Expr -> Maybe Expr
literalArguments name literal body
  | calls > 0 && calls == total && changed > 0 = Just rewritten
  | otherwise = Nothing
  where
    Occurrences total _ = occurrences name body
    (rewritten, (calls, changed)) = go body
    go expr =
      case expr of
        ExApp (ExVar var) argument
          | var == name ->
              let counts = snd (go argument)
               in (ExApp (ExVar var) literal, add (1, if argument == literal then 0 else 1) (first0 counts))
        ExVar {} -> (expr, (0, 0))
        ExLit {} -> (expr, (0, 0))
        ExCoercion {} -> (expr, (0, 0))
        ExApp function argument -> pair ExApp (go function) (go argument)
        ExTyApp function ty -> single (`ExTyApp` ty) (go function)
        ExCast inner coercion -> single (`ExCast` coercion) (go inner)
        ExPack package witness payload -> single (ExPack package witness) (go payload)
        ExAbsurd inner ty -> single (`ExAbsurd` ty) (go inner)
        ExForeignCall call types arguments ->
          let results = map go arguments
           in (ExForeignCall call types (map fst results), List.foldl' add (0, 0) (map snd results))
        ExLam binder inner
          | binderName binder == name -> (expr, (0, 0))
          | otherwise -> single (ExLam binder) (go inner)
        ExTyLam binder inner -> single (ExTyLam binder) (go inner)
        ExLet bind inner
          | binderName (bindBinder bind) == name -> single (\rhs -> ExLet bind {bindRhs = rhs} inner) (go (bindRhs bind))
          | otherwise -> pair (\rhs inner' -> ExLet bind {bindRhs = rhs} inner') (go (bindRhs bind)) (go inner)
        ExUnpack typeBinder binder package inner
          | binderName binder == name -> single (\package' -> ExUnpack typeBinder binder package' inner) (go package)
          | otherwise -> pair (ExUnpack typeBinder binder) (go package) (go inner)
        ExRec binds inner
          | any ((== name) . binderName . bindBinder) binds -> (expr, (0, 0))
          | otherwise ->
              let results = map (go . bindRhs) binds
                  (inner', counts) = go inner
               in (ExRec (zipWith (\bind (rhs, _) -> bind {bindRhs = rhs}) binds results) inner', List.foldl' add counts (map snd results))
        ExCase scrutinee caseBinder alternatives ->
          let (scrutinee', counts) = go scrutinee
              results =
                fmap
                  ( \alternative ->
                      if any ((== name) . binderName) (foldr (:) [] caseBinder <> altBinders alternative)
                        then (alternative, (0, 0))
                        else let (rhs, c) = go (altRhs alternative) in (alternative {altRhs = rhs}, c)
                  )
                  alternatives
           in (ExCase scrutinee' caseBinder (fmap fst results), List.foldl' add counts (map snd (NE.toList results)))
    -- A call inside the argument of a call is not rewritten again, but
    -- its occurrence counts as a use that is not a call.
    first0 (_, c) = (0, c)
    add (a, b) (c, d) = (a + c, b + d) :: (Int, Int)
    single f (x, c) = (f x, c)
    pair f (x, c1) (y, c2) = (f x y, add c1 c2)

-- * Cases on primitive values

-- | Build a case from simplified parts. Merge a default alternative that
-- tests the outer case binder or repeats a safe scrutinee.
-- A variable or a pure primitive call with trivial arguments gives the same value again.
-- The case binder holds the evaluated value even when the scrutinee is a call.
-- Remove inner alternatives that the outer case already covers.
mkCase :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> Expr
mkCase env scrutinee binder originalAlternatives
  | rebuildsScrutinee env scrutinee binder alternatives = scrutinee
  -- The merge of equal alternatives can leave a three-way comparison that
  -- only tells equal from not equal. See 'threeWayEqualityCase'.
  | Just remaining <- NE.nonEmpty alternatives,
    Just (ExCase equality equalityBinder equalityAlternatives) <- threeWayEqualityCase scrutinee binder remaining =
      fromMaybe
        (ExCase equality equalityBinder equalityAlternatives)
        (literalEqualityCase env equality equalityBinder equalityAlternatives)
  | otherwise = mkCaseAlternatives env scrutinee binder originalAlternatives alternatives
  where
    alternatives = mergeEqualAlternatives env (normalizeCaseAlternatives env binder (NE.toList originalAlternatives))

-- | Whether each alternative of a case gives back the value that it
-- matched: the case binder, or the constructor of the alternative applied
-- to the fields that it binds. Such a case is its scrutinee, for example
-- @case z of {False -> False; True -> True}@. Both are undefined when the
-- scrutinee is, and both are the same value otherwise.
--
-- The type arguments of a rebuilt constructor must be the type arguments
-- of the scrutinee type, because a constructor with a phantom parameter
-- can change the type. The arguments of an unboxed sum follow from the
-- payload types of all its alternatives. An alternative that binds an
-- existential type keeps the case.
--
-- The payload of an alternative of an unboxed sum can be an unboxed
-- tuple. An alternative that takes the tuple apart and builds it again
-- gives back the payload. The empty unboxed tuple is the only value of its
-- type.
rebuildsScrutinee :: TypeEnv -> Expr -> Maybe Binder -> [Alt] -> Bool
rebuildsScrutinee env scrutinee binder alternatives =
  not (null alternatives) && all rebuilds alternatives
  where
    returnsBinder rhs = case (rhs, binder) of
      (ExVar returned, Just named) -> returned == binderName named
      _ -> False
    scrutineeArguments =
      snd . typeSpine . reduceType env
        <$> case (binder, scrutinee) of
          (Just named, _) -> Just (binderType named)
          (Nothing, ExVar name) -> Map.lookup name (teBinders env)
          _ -> Nothing
    rebuilds alternative
      | returnsBinder (altRhs alternative) = null (altTypeBinders alternative)
      | otherwise =
          case altCon alternative of
            AltData con
              | null (altTypeBinders alternative),
                (ExVar rebuilt, spine) <- collectSpine (altRhs alternative),
                rebuilt == con,
                rights spine == map (ExVar . binderName) (altBinders alternative) ->
                  null (lefts spine) || (map (reduceType env) <$> scrutineeArguments) == Just (map (reduceType env) (lefts spine)) || coversSum con
              | [payload] <- altBinders alternative,
                coversSum con ->
                  rebuildsPayload con payload (altRhs alternative)
            _ -> False
    -- Whether the alternatives are all the constructors of an unboxed sum.
    coversSum con =
      case Map.lookup con (teConRepresentations env) of
        Just (UnboxedSumConstructor _ arity) -> length alternatives == arity
        _ -> False
    rebuildsPayload con payload rhs =
      case rhs of
        ExCase (ExVar taken) Nothing (Alt (AltData tupleCon) [] fields inner NE.:| [])
          | taken == binderName payload,
            Just value <- payloadOf con inner,
            (ExVar rebuilt, spine) <- collectSpine value ->
              rebuilt == tupleCon && rights spine == map (ExVar . binderName) fields
        _
          | Just (ExVar value) <- payloadOf con rhs ->
              value == binderName payload || (isEmptyTuple value && maybe False isEmptyTuple (typeHead (reduceType env (binderType payload))))
        _ -> False
    -- The constructor and the type of the empty unboxed tuple.
    isEmptyTuple name = name == wiredGhcTypes (tePrimPackage env) "Tuple0#" (nameSort name)
    payloadOf con expr =
      case collectSpine expr of
        (ExVar rebuilt, spine) | rebuilt == con, [value] <- rights spine -> Just value
        _ -> Nothing

-- | 'mkCase' for a case that is not its scrutinee.
mkCaseAlternatives :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> [Alt] -> Expr
mkCaseAlternatives env scrutinee binder originalAlternatives alternatives =
  case List.partition ((== AltDefault) . altCon) alternatives of
    -- See 'rebuildCase'.
    ([Alt AltDefault [] [] rhs], [])
      | all ((`unused` rhs) . binderName) binder,
        discardableScrutinee env scrutinee ->
          rhs
    -- A case that returns its own binder is its scrutinee: both are
    -- undefined when the scrutinee is, and both are its value otherwise. A
    -- call in the scrutinee then stays a tail call.
    ([Alt AltDefault [] [] (ExVar returned)], [])
      | Just named <- binder,
        returned == binderName named ->
          scrutinee
    -- A match on an unboxed tuple that builds the same tuple again from
    -- its binders is its scrutinee too. The type arguments of an unboxed
    -- tuple follow from the types of its components, so the two tuples
    -- have the same type.
    ([], [Alt (AltData con) [] binders@(_ : _) rhs])
      | Map.lookup con (teConRepresentations env) == Just UnboxedTupleConstructor,
        (ExVar rebuilt, spine) <- collectSpine rhs,
        rebuilt == con,
        rights spine == map (ExVar . binderName) binders ->
          scrutinee
    -- An unlifted let evaluates its right-hand side at the same point.
    -- Keep a case when the runtime representation is not known.
    ([Alt AltDefault [] [] rhs], [])
      | Just named <- binder,
        Just representation <- reduceType env <$> repOf env (binderType named),
        Just constructor <- typeHead representation,
        nameSort constructor == SortDataConstructor,
        Set.null (freeTypeVariables representation),
        isStrictBinder env named ->
          ExLet (Bind named scrutinee) rhs
    ([defaultAlt], others)
      | ExCase inner innerBinder (NE.toList -> innerAlternatives) <- altRhs defaultAlt,
        Just inner == (ExVar . binderName <$> binder)
          || (inner == scrutinee && (isTrivial scrutinee || isPurePrimitiveCall env scrutinee)) ->
          let renamed = substExpr (foldMap (\named -> Map.singleton (binderName named) (maybe scrutinee (ExVar . binderName) binder)) innerBinder)
              covered = Set.fromList (map altCon others)
              continued =
                [ alternative {altRhs = renamed (altRhs alternative)}
                | alternative <- innerAlternatives,
                  altCon alternative `Set.notMember` covered
                ]
              (innerDefaults, innerOthers) = List.partition ((== AltDefault) . altCon) continued
           in rebuildCase env scrutinee binder originalAlternatives (normalizeCaseAlternatives env binder (others <> innerOthers <> innerDefaults))
    _ -> rebuildCase env scrutinee binder originalAlternatives alternatives

-- | Recover a result type only when no alternative remains.
-- If recovery fails, preserve the original case for the lint pass.
--
-- Alternatives with the same right-hand side become one default
-- alternative (see 'mergeEqualAlternatives'). When only a default
-- alternative remains, its right-hand side does not use the case binder,
-- and the scrutinee is an unlifted value that cannot fail and has no
-- effect, the case is its right-hand side.
rebuildCase :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> [Alt] -> Expr
rebuildCase env scrutinee binder originalAlternatives unmerged =
  case NE.nonEmpty alternatives of
    Just (Alt AltDefault [] [] rhs NE.:| [])
      | all ((`unused` rhs) . binderName) binder,
        discardableScrutinee env scrutinee ->
          rhs
    Just remaining -> ExCase scrutinee binder remaining
    Nothing ->
      case caseResultType env binder originalAlternatives of
        Just resultType -> ExAbsurd scrutinee resultType
        Nothing -> ExCase scrutinee binder originalAlternatives
  where
    alternatives = mergeEqualAlternatives env unmerged

-- | Whether a scrutinee can go away when no alternative uses its value: an
-- unlifted variable or literal, or a primitive call that is safe to run
-- early, so that it cannot fail and has no effect. A lifted variable can
-- be a thunk that does not terminate, so it stays.
discardableScrutinee :: TypeEnv -> Expr -> Bool
discardableScrutinee env scrutinee =
  case scrutinee of
    ExLit {} -> True
    ExVar {} -> isLiftedExpr env scrutinee == Just False
    _ -> isJust (safePrimitiveCall env scrutinee)

-- | Merge the equal alternatives of each case of a program. See
-- 'mergeEqualAlternatives'.
mergeProgramAlternatives :: PackageId -> Program -> Program
mergeProgramAlternatives primPackage program = program {programDecls = map merged (programDecls program)}
  where
    env = typeEnvFromProgram primPackage program
    merged decl =
      case decl of
        DeclVal declaration -> DeclVal declaration {valBody = go (valBody declaration)}
        _ -> decl
    go expr =
      case mapSubexpressions go expr of
        ExCase scrutinee binder alternatives@(_ NE.:| _ : _) ->
          ExCase scrutinee binder (NE.fromList (mergeEqualAlternatives env (NE.toList alternatives)))
        expr' -> expr'

-- | Merge the alternatives of a case that have the same right-hand side,
-- up to the names of its binders, into one default alternative. An
-- alternative can merge only when its right-hand side uses none of its
-- own binders, because a default alternative binds no field. The
-- right-hand side can still use the case binder.
--
-- When the case has a default alternative, each alternative with the same
-- right-hand side as the default goes away: the default selects the same
-- code for it. When the case has no default alternative, the largest
-- group of two or more equal alternatives becomes the default:
--
-- > case x of { 0# -> a; _ -> a }               ==>  case x of { _ -> a }
-- > case i of { IP m -> a; IN m -> a; IS v -> b }  ==>  case i of { IS v -> b; _ -> a }
mergeEqualAlternatives :: TypeEnv -> [Alt] -> [Alt]
mergeEqualAlternatives env alternatives =
  case List.partition ((== AltDefault) . altCon) alternatives of
    _ | [_] <- alternatives -> alternatives
    ([defaultAlt], others)
      | any (sameAs (altRhs defaultAlt)) others ->
          filter (not . sameAs (altRhs defaultAlt)) others <> [defaultAlt]
    ([], _)
      | length alternatives <= mergeAlternativeLimit,
        group@(leader : _ : _) <- largestGroup ->
          [alternative | alternative <- alternatives, altCon alternative `notElem` map altCon group]
            <> [Alt AltDefault [] [] (altRhs leader)]
      -- A case with many alternatives, such as a derived method of an
      -- enumeration, groups the right-hand sides that are equal as
      -- expressions. A map finds the groups without a comparison of each
      -- pair.
      | length alternatives > mergeAlternativeLimit,
        group@(leader : _ : _) <- largestEqualGroup ->
          let merged = Set.fromList (map altCon group)
           in [alternative | alternative <- alternatives, altCon alternative `Set.notMember` merged]
                <> [Alt AltDefault [] [] (altRhs leader)]
    _ -> alternatives
  where
    mergeable alternative =
      null (altTypeBinders alternative)
        && uniformAlternative env alternative
        && all ((`unused` altRhs alternative) . binderName) (altBinders alternative)
    -- The test of the right-hand side is cheaper, so it comes first.
    sameAs rhs alternative = alphaEquivalent (altRhs alternative) rhs && mergeable alternative
    -- The groups of equal mergeable alternatives, in the order of their
    -- first members. An alternative that is equal to no other cannot be in
    -- a group of two, so the walks of 'mergeable' skip it.
    largestGroup =
      List.foldl'
        (\best group -> if length group > length best then group else best)
        []
        (map snd (List.sortOn fst mergeableGroups))
    mergeableGroups =
      [ (firstIndex, map snd members)
      | equal@(_ : _ : _) <- groups (zip [0 :: Int ..] alternatives),
        members@((firstIndex, _) : _) <- [filter (mergeable . snd) equal]
      ]
    largestEqualGroup =
      List.foldl'
        (\best group -> if length group > length best then group else best)
        []
        [ map snd (List.sortOn fst members)
        | members@(_ : _ : _) <-
            Map.elems
              ( Map.fromListWith
                  (<>)
                  [(altRhs alternative, [(index, alternative)]) | (index, alternative) <- zip [0 :: Int ..] alternatives, mergeable alternative]
              )
        ]
    groups candidates =
      case candidates of
        [] -> []
        leader : rest ->
          let (same, different) = List.partition (alphaEquivalent (altRhs (snd leader)) . altRhs . snd) rest
           in (leader : same) : groups different

-- | Rewrite a case on a comparison of a value with a literal into a case
-- on the value: @case x ==# 3# of { 1# -> a; _ -> b }@ is
-- @case x of { 3# -> a; _ -> b }@. The case binder of the comparison
-- stands for the literal each alternative selects. The value is then the
-- scrutinee of a case that a later case on the same value merges into.
literalEqualityCase :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> Maybe Expr
literalEqualityCase env scrutinee binder alternatives = do
  ExForeignCall call [] arguments <- Just scrutinee
  negated <- (`List.lookup` literalEqualities) =<< calledPrimitive call
  (argumentTypes, resultType') <- foreignSignature env (foreignCallType call)
  resultRep <- reduceType env <$> repOf env resultType'
  (compared, comparedType, literal) <-
    case (arguments, argumentTypes) of
      ([ExLit literal _, other], [_, ty]) -> Just (other, ty, literal)
      ([other, ExLit literal _], [ty, _]) -> Just (other, ty, literal)
      _ -> Nothing
  let select value = do
        alternative <-
          List.find (matchesLiteral (LitInt resultRep value) . altCon) alternatives
            <|> List.find ((== AltDefault) . altCon) alternatives
        Just (substExpr (foldMap (\named -> Map.singleton (binderName named) (ExLit (LitInt resultRep value) resultType')) binder) (altRhs alternative))
  hit <- select (if negated then 0 else 1)
  miss <- select (if negated then 1 else 0)
  Just
    ( mkCase
        env
        compared
        ((\named -> named {binderType = comparedType}) <$> binder)
        (Alt (AltLit literal) [] [] hit NE.:| [Alt AltDefault [] [] miss])
    )

-- | The primitive comparisons of a value with a literal, and whether each
-- gives one when the two differ.
literalEqualities :: [(Text, Bool)]
literalEqualities =
  [ ("==#", False),
    ("/=#", True),
    ("eqChar#", False),
    ("neChar#", True),
    ("eqWord#", False),
    ("neWord#", True)
  ]

-- | A comparison call whose result the comparisons around it decide, as
-- that result. See "Aihc.Fc.Facts".
decidedComparison :: Simpl -> Expr -> Maybe Expr
decidedComparison env expr =
  case expr of
    ExForeignCall call _ _ -> do
      value <- decideComparison (spFacts env) expr
      (_, resultType) <- foreignSignature (spEnv env) (foreignCallType call)
      resultRep <- reduceType (spEnv env) <$> repOf (spEnv env) resultType
      Just (ExLit (LitInt resultRep value) resultType)
    _ -> Nothing

-- | A case on a three-way comparison that only tells equal from not equal
-- is a case on the equality: @case compareInt# a b of { 0# -> x; _ -> y }@
-- is @case a ==# b of { 1# -> x; _ -> y }@. The equality with a literal
-- then becomes a case on the other operand ('literalEqualityCase'). The
-- equality of 'ByteString' compares the result of @memcmp@ with 'EQ' this
-- way, after the case of the case selects each tail.
threeWayEqualityCase :: Expr -> Maybe Binder -> NE.NonEmpty Alt -> Maybe Expr
threeWayEqualityCase scrutinee binder alternatives
  | ExForeignCall call [] arguments@[_, _] <- scrutinee,
    calledPrimitive call == Just "compareInt#",
    Nothing <- binder,
    [Alt (AltLit (LitInt rep 0)) [] [] equal, Alt AltDefault [] [] different] <- NE.toList alternatives =
      Just
        ( ExCase
            (ExForeignCall call {foreignCallName = (foreignCallName call) {nameText = "==#"}} [] arguments)
            Nothing
            (Alt (AltLit (LitInt rep 1)) [] [] equal NE.:| [Alt AltDefault [] [] different])
        )
  | otherwise = Nothing
