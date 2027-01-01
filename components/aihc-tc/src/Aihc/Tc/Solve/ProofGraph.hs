-- | The graph of the equality proofs that the congruence closure uses.
--
-- A vertex is a type, up to the kinds of its variable occurrences. An
-- occurrence that a given kind refinement rewrote is the same vertex as the
-- one in the given that mentions it. The graph keeps the kind arguments of a
-- promoted constructor in its vertex. See 'KindedShape'.
--
-- The shape of a large type is costly to compare. The givens of @harpie@
-- give about 1000 vertices, and many of them have a large common part. Thus
-- the graph gives each shape a number one time, and the edges and the
-- components use only the numbers.
module Aihc.Tc.Solve.ProofGraph
  ( ProofGraph,
    emptyProofGraph,
    addProof,
    numberType,
    Components,
    components,
    numberOfType,
    rootOfNumber,
    numberProof,
    attachVertex,
    connected,
    connectedProof,
    VertexPart,
    vertexPart,
    VertexKey (..),
    VertexKeys,
  )
where

import Aihc.Tc.Evidence (Coercion (..), mkSym, mkTrans)
import Aihc.Tc.Types (GlobalName, KindedShape (..), TcType)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)

-- | Every graph edge proves equality between its two vertices.
data ProofGraph = ProofGraph
  { -- | The number of each shape. A shape keeps its number when the graph
    -- grows. A shape can have a number and no edge.
    graphNumbers :: !(Map KindedShape Int),
    -- | The edges of each vertex. The last edge is the first in the list.
    graphEdges :: !(IntMap [Edge])
  }
  deriving (Show)

-- | The number and the type of the other vertex, and the proof.
data Edge = Edge !Int !TcType Coercion
  deriving (Show)

emptyProofGraph :: ProofGraph
emptyProofGraph = ProofGraph Map.empty IntMap.empty

-- | The number of the shape of a type. The graph gets a new number when it
-- does not have the shape.
numberType :: ProofGraph -> TcType -> (ProofGraph, Int)
numberType graph ty =
  case Map.lookup shape numbers of
    Just number -> (graph, number)
    Nothing -> (graph {graphNumbers = Map.insert shape next numbers}, next)
  where
    shape = KindedShape ty
    numbers = graphNumbers graph
    next = Map.size numbers

addProof :: TcType -> TcType -> Coercion -> ProofGraph -> ProofGraph
addProof left right proof graph =
  withRight
    { graphEdges =
        addEdge leftNumber (Edge rightNumber right proof) $
          addEdge rightNumber (Edge leftNumber left (mkSym proof)) (graphEdges withRight)
    }
  where
    (withLeft, leftNumber) = numberType graph left
    (withRight, rightNumber) = numberType withLeft right
    addEdge number edge = IntMap.insertWith (<>) number [edge]

edgesOf :: ProofGraph -> Int -> [Edge]
edgesOf graph number = IntMap.findWithDefault [] number (graphEdges graph)

-- | The components of a proof graph. Each vertex that has an edge maps
-- to the root of its component and to a proof of @vertex ~ root@.
--
-- A root is the position of its shape in the order of the shapes of the
-- graph. Thus the order of the roots does not depend on the order in which
-- the shapes got their numbers.
data Components = Components
  { componentNumbers :: !(Map KindedShape Int),
    componentRoots :: !(IntMap (Int, Coercion))
  }
  deriving (Show)

-- | The search for the components starts from the vertices in the order of
-- their shapes. This order selects the root of each component, and the root
-- selects the proofs.
components :: ProofGraph -> Components
components graph =
  Components
    { componentNumbers = graphNumbers graph,
      componentRoots = List.foldl' start IntMap.empty [edge | number <- ordered, edge <- edgesOf graph number]
    }
  where
    ordered = Map.elems (graphNumbers graph)
    positions = IntMap.fromList (zip ordered [0 ..])
    start found (Edge rootNumber root _)
      | IntMap.member rootNumber found = found
      | otherwise = visit (IntMap.insert rootNumber (position, Refl root) found) [(rootNumber, Refl root)]
      where
        position = positions IntMap.! rootNumber
        -- The proof of each new vertex goes back along its edge to the
        -- vertex that found it.
        visit found' [] = found'
        visit found' ((current, toRoot) : queue) =
          let step (known, fresh) (Edge number _ edge)
                | IntMap.member number known = (known, fresh)
                | otherwise = (IntMap.insert number (position, proof) known, (number, proof) : fresh)
                where
                  proof = mkTrans (mkSym edge) toRoot
              (found'', next) = List.foldl' step (found', []) (edgesOf graph current)
           in visit found'' (next <> queue)

-- | Connect a vertex that has no edge to another vertex, with a proof of
-- @other ~ vertex@. The result has the new edge and the components of the new graph. The components need no walk of
-- the graph, because the new edge joins no two components.
--
-- Two vertices with no edge get a component of their own. Its root is a
-- negative number, which is different from each position of 'components'.
attachVertex :: TcType -> TcType -> Coercion -> (ProofGraph, Components) -> (ProofGraph, Components)
attachVertex vertex other proof (graph, found) =
  (graph', Components (graphNumbers graph') (IntMap.insert number (root, mkTrans (mkSym proof) toRoot) roots))
  where
    (withVertex, number) = numberType graph vertex
    (withOther, otherNumber) = numberType withVertex other
    graph' = addProof other vertex proof withOther
    (root, toRoot, roots) = case IntMap.lookup otherNumber (componentRoots found) of
      Just (known, knownProof) -> (known, knownProof, componentRoots found)
      Nothing ->
        let new = -1 - otherNumber
         in (new, Refl other, IntMap.insert otherNumber (new, Refl other) (componentRoots found))

-- | The root of the component of a vertex that has an edge.
rootOfNumber :: Components -> Int -> Maybe Int
rootOfNumber found number = fst <$> IntMap.lookup number (componentRoots found)

-- | The number of a type, if the graph of the components has it.
numberOfType :: Components -> TcType -> Maybe Int
numberOfType found ty = Map.lookup (KindedShape ty) (componentNumbers found)

-- | Whether two types are one vertex or are in one component.
connected :: Components -> TcType -> TcType -> Bool
connected found left right =
  case (numberOfType found left, numberOfType found right) of
    (Just leftNumber, Just rightNumber) -> leftNumber == rightNumber || isJust (numberProof found leftNumber rightNumber)
    (Nothing, Nothing) -> KindedShape left == KindedShape right
    _ -> False

-- | A proof that two different vertices are equal, through the root of their
-- component. This proof can be longer than the shortest one, but it needs
-- no walk of the graph.
numberProof :: Components -> Int -> Int -> Maybe Coercion
numberProof found left right = do
  (leftRoot, leftProof) <- IntMap.lookup left (componentRoots found)
  (rightRoot, rightProof) <- IntMap.lookup right (componentRoots found)
  if leftRoot == rightRoot then Just (mkTrans leftProof (mkSym rightProof)) else Nothing

-- | The shortest proof of @left ~ right@ in the graph. The components
-- tell first whether a proof exists, because a walk of the graph that
-- finds no proof visits the full component.
connectedProof :: ProofGraph -> Components -> TcType -> TcType -> Maybe Coercion
connectedProof graph found left right
  | connected found left right = findProof graph left right
  | otherwise = Nothing

-- | The shortest proof between two types that are connected.
findProof :: ProofGraph -> TcType -> TcType -> Maybe Coercion
findProof graph source target =
  case (numberOf source, numberOf target) of
    (Just sourceNumber, Just targetNumber) -> go targetNumber (IntSet.singleton sourceNumber) [(sourceNumber, Refl source)]
    -- Connected types without a number have one shape.
    _ -> Just (Refl source)
  where
    numberOf ty = Map.lookup (KindedShape ty) (graphNumbers graph)
    go _ _ [] = Nothing
    go targetNumber visited ((current, proof) : rest)
      | current == targetNumber = Just proof
      | otherwise =
          let edges = [(next, mkTrans proof edge) | Edge next _ edge <- edgesOf graph current, next `IntSet.notMember` visited]
              visited' = IntSet.union visited (IntSet.fromList (map fst edges))
           in go targetNumber visited' (rest <> edges)

-- | What the closure knows about a part of a vertex: the root of its
-- component, or its number when it has no edge. Two connected types have one
-- value. 'attachVertex' does not change the value of an older vertex.
data VertexPart = LonePart !Int | RootedPart !Int
  deriving (Eq, Ord, Show)

-- | The 'VertexPart' of a type that has a number in the graph.
vertexPart :: ProofGraph -> Components -> TcType -> Maybe VertexPart
vertexPart graph found ty = do
  number <- Map.lookup (KindedShape ty) (graphNumbers graph)
  pure $ case rootOfNumber found number of
    Nothing -> LonePart number
    Just root
      | root < 0 -> LonePart (-1 - root)
      | otherwise -> RootedPart root

-- | The constructor and the arguments of a vertex, or its function and its
-- argument. Two vertices can be congruent only when they have an equal key.
-- 'Nothing' is the function arrow.
data VertexKey
  = ConstructorKey !(Maybe GlobalName) ![VertexPart]
  | ApplicationKey !VertexPart !VertexPart
  deriving (Eq, Ord, Show)

type VertexKeys = Map VertexKey [TcType]
