-- | The proof graph: its vertices, and the steps that close it under
-- congruence.
module Aihc.Tc.Solve.Congruence.Graph
  ( closingVertices,
    vertexKeys,
    attachWanted,
    closeGraph,
    subterms,
    cycleBreakers,
    ProjectionClass (..),
  )
where

import Aihc.Tc.Evidence
import Aihc.Tc.Kind (typeVariableUniques)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Congruence.Kind (KindContext (..), givenKindProof, kindArgumentProofs)
import Aihc.Tc.Solve.Congruence.Substitution (applyGivenSubst)
import Aihc.Tc.Solve.Family (isFamilyHeadedApplication, reduceTypeFamilies)
import Aihc.Tc.Solve.ProofGraph
import Aihc.Tc.Types
import Control.Applicative (Alternative (..))
import Control.Monad (filterM)
import Data.Containers.ListUtils (nubOrdOn)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set qualified as Set

-- | The vertices that 'closeGraph' compares. An index is the position of a
-- vertex in the list of the vertices.
data ClosingVertices = ClosingVertices
  { -- | The index of each vertex.
    _closingIndices :: !(Map KindedShape Int),
    -- | The number of each vertex in the graph, by its index.
    _closingNumbers :: !(IntMap.IntMap Int),
    -- | Each vertex with its index and the indices of its parts.
    _closingParts :: !(IntMap.IntMap (TcType, Maybe Int, Maybe (Maybe TyCon, [Maybe Int]), Maybe (Maybe Int, Maybe Int)))
  }

-- | Prepare the vertices, with their numbers in the graph, for all rounds
-- of the closure.
closingVertices :: [TcType] -> [Int] -> ClosingVertices
closingVertices vertices graphNumbers =
  ClosingVertices numbers (IntMap.fromList (zip [0 ..] graphNumbers)) (IntMap.fromList (zip [0 ..] numbered))
  where
    numbers = Map.fromList (zip (map KindedShape vertices) [0 ..])
    number ty = Map.lookup (KindedShape ty) numbers
    -- The parts of a vertex that a congruence proof needs connected: the
    -- arguments of a constructor, and the function and the argument of an
    -- application. These are the only ways 'congruence' can prove a pair.
    -- A part without a number is not a vertex. The test then cannot rule
    -- the pair out, and the full test decides.
    numbered =
      [ (ty, number ty, constructorPart ty, (\(function, argument) -> (number function, number argument)) <$> application ty)
      | ty <- vertices
      ]
    constructorPart ty = (\(tyCon, parts) -> (tyCon, map number parts)) <$> constructorParts ty

-- | The constructor of a vertex and the parts that a congruence proof needs
-- connected. 'Nothing' as the constructor is the function arrow.
constructorParts :: TcType -> Maybe (Maybe TyCon, [TcType])
constructorParts ty = case ty of
  TcFunTy a b -> Just (Nothing, [a, b])
  TcTyCon tyCon arguments -> Just (Just tyCon, arguments)
  -- A bare constructor that keeps its kind arguments, as @Reg \@t@,
  -- has no visible argument. Its kind arguments are its parts. With
  -- the given @t ~ 'Note@, the pair @Reg \@t@ and @Reg \@'Note@ then
  -- gets the congruence test.
  TcKindedTyCon tyCon kindArguments
    | tyConKeepsKindArguments tyCon -> Just (Just tyCon, kindArguments)
  _ -> Nothing

-- | The keys of a vertex. A key needs a number for each part.
keysOfVertex :: ProofGraph -> Components -> TcType -> [VertexKey]
keysOfVertex graph found ty =
  [ConstructorKey (tyConKey <$> tyCon) parts | Just (tyCon, arguments) <- [constructorParts ty], Just parts <- [traverse part arguments]]
    <> [ApplicationKey function argument | Just (functionType, argumentType) <- [application ty], Just function <- [part functionType], Just argument <- [part argumentType]]
  where
    part = vertexPart graph found

-- | The vertices of a closure by their keys. One vertex of each component is
-- sufficient for a key.
vertexKeys :: ProofGraph -> Components -> [TcType] -> VertexKeys
vertexKeys graph found vertices =
  Map.map (map snd . nubOrdOn fst) $
    Map.fromListWith (flip (<>)) [(key, [(vertexPart graph found ty, ty)]) | ty <- vertices, key <- keysOfVertex graph found ty]

-- | Add the subterms of a wanted to a closure of the givens. The parts of a
-- subterm come before the subterm. Thus the key of a subterm tells at one
-- time whether it is congruent to an older vertex.
--
-- The result has the graph, its components, and the new vertices. An edge of
-- the graph is a proof. But the graph can be without a congruence that joins
-- two components of the givens. Thus a failure here does not show that the
-- wanted has no proof.
attachWanted :: KindContext -> GivenClosure -> TcType -> TcType -> (ProofGraph, Components, [TcType])
attachWanted context closure left right = (graph', found', [ty | ty <- reverse new', Set.notMember (KindedShape ty) known])
  where
    (_, graph', found', _, new') =
      attach (attach (Set.empty, givenClosureGraph closure, givenClosureComponents closure, givenClosureKeys closure, []) left) right
    known = Set.fromList (map KindedShape (givenClosureVertices closure))
    attach state@(seen, _, _, _, _) ty
      | Set.member (KindedShape ty) seen = state
      | otherwise = vertex (List.foldl' attach state (vertexChildren ty)) ty
    vertex (seen, graph, found, keys, new) ty
      -- A subterm that a given connects already needs no edge.
      | Just number <- numberOfType found ty,
        isJust (rootOfNumber found number) =
          (seen', graph, found, keys, new)
      | otherwise = case listToMaybe (mapMaybe congruent candidates) of
          Nothing -> (seen', numbered, found, addKeys keys, ty : new)
          Just (other, proof) ->
            let (graphWithEdge, foundWithEdge) = attachVertex ty other proof (numbered, found)
             in (seen', graphWithEdge, foundWithEdge, addKeys keys, ty : new)
      where
        seen' = Set.insert (KindedShape ty) seen
        (numbered, _) = numberType graph ty
        ownKeys = keysOfVertex numbered found ty
        candidates = concat (mapMaybe (`Map.lookup` keys) ownKeys)
        -- The edge goes from the smaller shape to the larger one, as in
        -- 'closeGraph'. Thus both give the same proof.
        congruent other
          | KindedShape other < KindedShape ty = (other,) <$> congruence context prove other ty
          | otherwise = (other,) . mkSym <$> congruence context prove ty other
        prove = connectedProof numbered found
        addKeys table = List.foldl' (\current key -> Map.insertWith (flip (<>)) key [ty] current) table ownKeys

-- | The vertices directly below a vertex. 'subterms' collects the same types.
vertexChildren :: TcType -> [TcType]
vertexChildren ty = openKindArguments ty <> maybe [] (\(function, argument) -> [function, argument]) (application ty)

-- | Add the congruences of the pairs of vertices and the projections until
-- no edge joins two components. A round compares each pair with the
-- components at the start of the round. The edges that a round adds join
-- two components, so the number of rounds is at most the number of
-- vertices. A walk of the graph for each pair was too slow: the givens @a
-- ~ a2, ..., a ~ a9@ of the tuple instances of @Control.Lens.At@ make a
-- dense graph.
--
-- Each round tests each pair, and almost all tests fail. A large type is
-- costly to compare, as in the givens of @harpie@. Thus each vertex gets a
-- number once, and a round first tests the numbers of the parts of a pair.
-- Only a pair whose parts can be connected gets the full congruence test,
-- which makes the proof.
--
-- The result is the closed graph and its components.
closeGraph :: KindContext -> ClosingVertices -> [(TcType, TcType, Coercion -> Coercion, TcType, TcType)] -> ProofGraph -> (ProofGraph, Components)
closeGraph context (ClosingVertices numbers graphNumbers indexed) projections = loop
  where
    number ty = Map.lookup (KindedShape ty) numbers
    constructorTest left right = case (left, right) of
      (Just (Nothing, leftParts), Just (Nothing, rightParts)) -> Just (zip leftParts rightParts)
      (Just (Just leftCon, leftParts), Just (Just rightCon, rightParts))
        | leftCon == rightCon,
          length leftParts == length rightParts ->
            Just (zip leftParts rightParts)
      _ -> Nothing
    applicationTest leftConstructor rightConstructor left right = case (leftConstructor, rightConstructor, left, right) of
      (Just (Nothing, _), Just (Nothing, _), _, _) -> Nothing
      (_, _, Just (leftFunction, leftArgument), Just (rightFunction, rightArgument)) -> Just [(leftFunction, rightFunction), (leftArgument, rightArgument)]
      _ -> Nothing
    numberedProjections =
      [ (projection, number left, number right, number outerLeft, number outerRight)
      | projection@(outerLeft, outerRight, _, left, right) <- projections
      ]
    -- A pair can pass the test only when the two vertices have the same
    -- signature: the same constructor and connected parts, or connected
    -- functions and arguments. Thus a round groups the vertices by their
    -- signatures, and tests only the pairs in a group. A vertex with a
    -- part that has no number is not in all its groups. See 'wildPairs'.
    keyed = IntMap.toList indexed
    -- The vertices with a part that has no number, each with the vertices
    -- that can pass the test with it: the same constructor with the same
    -- number of parts, or two applications. Such a vertex is mostly a
    -- constructor with only kind arguments, as @'[] \@Type@. A test of this
    -- vertex with each vertex was the largest cost of the closure for the
    -- instances of @generics-sop@.
    --
    -- Many such vertices have the same constructor. Thus each vertex has
    -- the key of its set, and 'wildOthers' has each set one time.
    wildPairs =
      [ (index, (fmap constructorHead constructor, isJust application'))
      | (index, (_, _, constructor, application')) <- keyed,
        maybe False (elem Nothing . snd) constructor || maybe False (\(function, argument) -> isNothing function || isNothing argument) application'
      ]
    wildOthers =
      Map.fromList
        [ (key, IntSet.toAscList (IntSet.union (maybe IntSet.empty (\part -> Map.findWithDefault IntSet.empty part byHead) sameHead) (if isApplication then allApplications else IntSet.empty)))
        | (_, key@(sameHead, isApplication)) <- wildPairs
        ]
    constructorHead (constructor, parts) = (fmap tyConKey constructor, length parts)
    byHead = Map.fromListWith IntSet.union [(constructorHead part, IntSet.singleton index) | (index, (_, _, Just part, _)) <- keyed]
    allApplications = IntSet.fromList [index | (index, (_, _, _, Just _)) <- keyed]
    pairsOf rootId =
      let partIds = traverse (fmap rootId)
          constructorKey (_, _, constructorPart', _) = case constructorPart' of
            Just (constructor, parts) -> Just ((\ids -> (fmap tyConKey constructor, ids)) <$> partIds parts)
            Nothing -> Nothing
          applicationKey (_, _, _, application') = case application' of
            Just (function, argument) -> Just ((,) <$> fmap rootId function <*> fmap rootId argument)
            Nothing -> Nothing
          groups key = Map.elems (Map.fromListWith (<>) [(found, [index]) | (index, vertex) <- keyed, Just (Just found) <- [key vertex]])
          -- A pair of two vertices with one root is known to be connected.
          -- Thus a group is split into buckets by root, and only pairs of
          -- different buckets are tested. One edge to an earlier bucket
          -- is sufficient to connect a bucket. Thus each bucket gets a
          -- link: the first pair of the link that is congruent adds an
          -- edge. The link tries the first vertices of the two buckets
          -- first, and then each pair with an earlier bucket. In
          -- @matrixMatrix@ of @lapack@, a closure has about 2000 vertices.
          -- An edge for each congruent pair gave about 70000 edges in one
          -- round, and each edge needed a walk of the graph.
          --
          -- The closure stops when no link adds an edge. Then no pair of
          -- different buckets is congruent, as when each pair is tested.
          -- Thus the components are the same.
          byRoot indices = Map.elems (Map.fromListWith (flip (<>)) [(rootId index, [index]) | index <- indices])
          bucketLinks buckets = case buckets of
            (first : _) : _ ->
              [ (first, start) : [(a, b) | a <- bucket, b <- concat earlier]
              | (earlier, bucket@(start : _)) <- zip (List.inits buckets) buckets,
                not (null earlier)
              ]
            _ -> []
          grouped = concatMap (bucketLinks . byRoot) (groups constructorKey <> groups applicationKey)
          wildBuckets = Map.map (\others -> Map.toList (Map.fromListWith (flip (<>)) [(rootId index, [index]) | index <- others])) wildOthers
          withWild =
            [ [(a, b) | b <- bucket]
            | (a, key) <- wildPairs,
              (root, bucket) <- wildBuckets Map.! key,
              root /= rootId a
            ]
          candidate (a, b) =
            let (left, leftNumber, leftConstructor, leftApplication) = indexed IntMap.! min a b
                (right, rightNumber, rightConstructor, rightApplication) = indexed IntMap.! max a b
             in (left, right, leftNumber, rightNumber, constructorTest leftConstructor rightConstructor, applicationTest leftConstructor rightConstructor leftApplication rightApplication)
       in map (map candidate) (grouped <> withWild)
    loop graph =
      case List.foldl' project (List.foldl' extend (False, graph) (pairsOf rootId)) numberedProjections of
        (False, _) -> (graph, found)
        (True, graph') -> loop graph'
      where
        found = components graph
        roots :: IntMap.IntMap Int
        roots = IntMap.mapMaybe (rootOfNumber found) graphNumbers
        -- Two numbered types are known to be connected when they have the
        -- same root. A type that has no root is connected only to itself,
        -- and gets a negative identifier of its own.
        rootNumbers :: IntMap.IntMap Int
        rootNumbers = IntMap.fromList (zip (IntMap.elems roots) [0 ..])
        rootId index = maybe (-1 - index) (rootNumbers IntMap.!) (IntMap.lookup index roots)
        -- Whether two numbered types can be connected. 'Nothing' is a type
        -- without a number, which the full test decides.
        maybeConnected (Just a, Just b) = knownConnected a b
        maybeConnected _ = True
        knownConnected a b = a == b || Just True == ((==) <$> IntMap.lookup a roots <*> IntMap.lookup b roots)
        bothKnownConnected (Just a) (Just b) = knownConnected a b
        bothKnownConnected _ _ = False
        proof = connectedProof graph found
        project (changed, current) ((outerLeft, outerRight, select, left, right), leftNumber, rightNumber, outerLeftNumber, outerRightNumber)
          | bothKnownConnected leftNumber rightNumber || not (maybeConnected (outerLeftNumber, outerRightNumber)) = (changed, current)
          | connected found left right = (changed, current)
          | otherwise = case proof outerLeft outerRight of
              Nothing -> (changed, current)
              Just outerProof -> (True, addProof left right (select outerProof) current)
        extend (changed, current) link =
          case listToMaybe (mapMaybe congruentPair link) of
            Nothing -> (changed, current)
            Just (left, right, congruent) -> (True, addProof left right congruent current)
        congruentPair (left, right, leftNumber, rightNumber, constructorPairs, applicationPairs)
          | bothKnownConnected leftNumber rightNumber = Nothing
          | not (maybe False (all maybeConnected) constructorPairs || maybe False (all maybeConnected) applicationPairs) = Nothing
          | connected found left right = Nothing
          | otherwise = (left,right,) <$> congruence context proof left right

-- | Congruence permits equality under a family as well as under a data type.
-- This rule does not project equality out of a family application.
congruence :: KindContext -> (TcType -> TcType -> Maybe Coercion) -> TcType -> TcType -> Maybe Coercion
congruence context prove left right =
  case (left, right) of
    (TcFunTy a b, TcFunTy c d) ->
      FunCo <$> prove a c <*> prove b d
    -- Two applications that keep their kind arguments, as the promoted
    -- @'Custom \@t1 s@ and @'Custom \@t2 s@, need a proof of each pair of
    -- kind arguments. The visible arguments do not give them.
    (TcTyConApp leftCon leftKinds leftArgs, TcTyConApp rightCon rightKinds rightArgs)
      | leftCon == rightCon,
        length leftArgs == length rightArgs,
        not (null leftKinds),
        length leftKinds == length rightKinds ->
          -- An application with more arguments than the arity of a
          -- family, as @P (P h) f ~ P h f@, can need the proof of its
          -- prefix @P (P h) ~ P h@. Thus the application congruence is
          -- the second choice, as for a bare constructor.
          ( tyConAppCongruence leftCon leftArgs
              <$> traverse (uncurry prove) (zip leftArgs rightArgs)
              <*> traverse (uncurry keptKindProof) (zip leftKinds rightKinds)
          )
            <|> applicationCongruence
    (TcTyCon leftCon leftArgs, TcTyCon rightCon rightArgs)
      | leftCon == rightCon,
        length leftArgs == length rightArgs ->
          -- Without the proofs of the kind arguments, the application
          -- congruence would also give an ill-kinded coercion.
          case kindArgumentProofs context prove leftCon leftArgs rightArgs of
            Nothing -> Nothing
            Just kindProofs ->
              (tyConAppCongruence leftCon leftArgs <$> traverse (uncurry prove) (zip leftArgs rightArgs) <*> pure kindProofs)
                <|> applicationCongruence
    _ -> applicationCongruence
  where
    KindContext _ _ refineKind = context
    keptKindProof leftKind rightKind
      | sameType leftKind rightKind = Just (Refl leftKind)
      | otherwise = prove leftKind rightKind <|> givenKindProof refineKind leftKind rightKind
    -- A given can equate partial family applications even when their arguments differ.
    applicationCongruence = do
      (leftFunction, leftArgument) <- application left
      (rightFunction, rightArgument) <- application right
      AppCo <$> functionProof leftFunction rightFunction <*> prove leftArgument rightArgument
    -- A bare constructor and the same constructor with its kind arguments
    -- have one shape. The reflexive proof keeps the kind arguments, because
    -- the bare constructor of a partial application, as the @M1@ of @M1 D@,
    -- does not determine them.
    functionProof leftFunction rightFunction =
      case prove leftFunction rightFunction of
        Just (Refl _)
          | TcKindedTyCon {} <- rightFunction -> Just (Refl rightFunction)
        found -> found

application :: TcType -> Maybe (TcType, TcType)
application ty =
  case ty of
    TcAppTy function argument -> Just (function, argument)
    TcTyConApp tyCon kindArguments arguments
      | not (null arguments) -> Just (TcTyConApp tyCon kindArguments (init arguments), last arguments)
    TcFunTy domain range -> Just (TcAppTy TcArrowTy domain, range)
    _ -> Nothing

-- | The subterms of a type, one representative per shape.
--
-- The kind arguments of a constructor need a proof when they differ. A
-- kind argument that is an application of a constructor to type variables
-- needs a vertex for this proof. In the @'NotDeleted \@(y ': bs) i@ of a
-- family reduction, a projection gives @a ~ y@, and only the congruence of
-- @a ': bs@ and @y ': bs@ then relates the kind argument to the given @bs'
-- ~ (a ': bs)@.
subterms :: TcType -> Map KindedShape TcType
subterms ty = spine ty <> foldMap subterms (openKindArguments ty)
  where
    spine part =
      Map.insert (KindedShape part) part $ case application part of
        Just (function@TcTyConApp {}, argument) -> spine function <> subterms argument
        Just (function, argument) -> subterms function <> subterms argument
        Nothing -> Map.empty

-- | The kind arguments of a type that are applications to type variables.
openKindArguments :: TcType -> [TcType]
openKindArguments ty =
  case ty of
    TcTyConApp _ kindArguments _ -> filter isOpenApplication kindArguments
    _ -> []
  where
    isOpenApplication kind =
      case kind of
        TcTyConApp _ _ (_ : _) -> not (null (typeVariableUniques kind))
        _ -> False

-- | The family applications in the result of a rewrite that the same
-- rewrite must not change. The rewrite goes from a variable to a type.
--
-- A given can name its variable in a family argument of its other side, as
-- @cs ~ Alpha (Opaque cs)@ of @massiv-io@ does. The rewrite of @cs@ also
-- applies to the @cs@ in its result. When @Opaque (Alpha (Opaque cs))@ does
-- not reduce, each rewrite makes the type larger. The solver rewrites each
-- new wanted and each part of a wanted, thus the types grew without an end.
--
-- GHC puts a cycle-breaker variable in the place of @Opaque cs@. Here, the
-- caller keeps @Opaque cs@ as it is. This is only for an application that
-- the rewrite makes larger or gives back. After a rewrite with @ys ~ (Head
-- ys ': Tail ys)@, the application @F ys@ can reduce to a different type.
-- The rewrite must then apply to it.
cycleBreakers :: TcType -> TcType -> TcM [TcType]
cycleBreakers variable result = case variable of
  TcTyVar tyVar -> filterM grows [part | part <- Map.elems (subterms result), tvUnique tyVar `elem` typeVariableUniques part]
  _ -> pure []
  where
    grows part = do
      family <- isFamilyHeadedApplication part
      if not family
        then pure False
        else do
          reduced <- reduceTypeFamilies (applyGivenSubst [(variable, result)] part)
          stuck <- isFamilyHeadedApplication reduced
          pure (stuck && Map.member (KindedShape part) (subterms reduced))

-- | The kind of projection that a vertex can give with another vertex of
-- its component. See 'closeWithProjections'.
data ProjectionClass
  = -- | An application, or a family application that splits as one. It
    -- can give a projection with each constructor application.
    FreeProjection
  | -- | An application of a constructor, by the constructor and the number
    -- of arguments, with the numbers of the arguments and of the kind
    -- arguments.
    HeadedProjection (TyCon, Int) [Int] [Int]
  | -- | A function type, with the numbers of its parts.
    ArrowProjection [Int]
  | -- | A type that gives no projection.
    NoProjection
