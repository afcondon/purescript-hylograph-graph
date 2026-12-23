-- | The depth-first algorithms, the sort and `fromEdges` are held to what
-- | they were before 0.3.3 (`Test.Reference`) on generated graphs, and are
-- | then run on graphs deeper than the machine's stack.
module Test.StackSafe (testStackSafe) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (all, foldl)
import Data.Graph.Algorithms (SimpleGraph, findBackEdges, findCycle, mkSimpleGraph, stronglyConnectedComponents)
import Data.Graph.Weighted as WG
import Data.Graph.Weighted.DAG as DAG
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Test.Reference as Reference

assert :: String -> Boolean -> Effect Unit
assert name condition =
  if condition then log $ "  PASS: " <> name
  else log $ "  FAIL: " <> name

-- | A linear congruential generator: the same graphs every run.
next :: Int -> Int
next seed = (seed * 1103515 + 12345) `mod` 2147483

-- | `count` numbers below `bound`, from a seed.
draws :: Int -> Int -> Int -> Array Int
draws seed count bound =
  (foldl (\found _ -> { seed: next found.seed, numbers: Array.snoc found.numbers (next found.seed `mod` bound) }) { seed, numbers: [] } (Array.range 1 count)).numbers

-- | A directed graph on up to 12 nodes with up to 24 edges: cycles, self
-- | loops, parallel edges, and now and then an edge to a node that is not
-- | in the node list (node 99).
anyGraph :: Int -> { nodes :: Array Int, edges :: Array (Tuple Int Int) }
anyGraph seed =
  let
    size = 1 + seed `mod` 12
    count = next seed `mod` 25
    ends = draws (seed + 7) (count * 2) size
    stray = if seed `mod` 5 == 0 then [ Tuple 0 99 ] else []
  in
    { nodes: Array.range 0 (size - 1)
    , edges: stray <> Array.mapMaybe (\index -> Tuple <$> Array.index ends (index * 2) <*> Array.index ends (index * 2 + 1)) (Array.range 0 (count - 1))
    }

-- | The same, with every edge turned to run from the lower node to the
-- | higher and self loops dropped: no cycle.
anyAcyclic :: Int -> Array { source :: Int, target :: Int, weight :: Int }
anyAcyclic seed = Array.mapWithIndex (\weight (Tuple from to) -> { source: min from to, target: max from to, weight })
  (Array.filter (\(Tuple from to) -> from /= to) (anyGraph seed).edges)

simple :: { nodes :: Array Int, edges :: Array (Tuple Int Int) } -> SimpleGraph Int
simple graph = mkSimpleGraph graph.nodes graph.edges

seeds :: Array Int
seeds = Array.range 1 2000

chain :: Int -> SimpleGraph Int
chain length = mkSimpleGraph (Array.range 0 (length - 1)) (map (\index -> Tuple index (index + 1)) (Array.range 0 (length - 2)))

testStackSafe :: Effect Unit
testStackSafe = do
  log "\n=== The stack-safe algorithms against the ones they replace ==="
  let graphs = map (simple <<< anyGraph) seeds
  assert ("some of the 2,000 generated graphs have a cycle and some have none")
    (Array.any (\graph -> findCycle graph == Nothing) graphs && Array.any (\graph -> findCycle graph /= Nothing) graphs)
  assert "findCycle finds the same cycle, node for node, on 2,000 generated graphs"
    (all (\graph -> findCycle graph == Reference.findCycle graph) graphs)
  assert "findBackEdges finds the same back edges"
    (all (\graph -> findBackEdges graph == Reference.findBackEdges graph) graphs)
  assert "stronglyConnectedComponents gives the same components in the same order"
    (all (\graph -> stronglyConnectedComponents graph == Reference.stronglyConnectedComponents graph) graphs)

  let
    acyclic = map anyAcyclic seeds
    sameGraph edges =
      let
        built = WG.fromEdges edges
        added = foldl (\graph edge -> WG.addEdge edge.source edge.target edge.weight graph) WG.empty edges
      in
        WG.nodes built == WG.nodes added && WG.edges built == WG.edges added
          && all (\node -> WG.outgoing node built == WG.outgoing node added && WG.incoming node built == WG.incoming node added) (WG.nodes added)
  assert "fromEdges builds what adding the edges one at a time builds: nodes, edges, and each node's edges in order"
    (all sameGraph acyclic && all (\graph -> sameGraph (map (\(Tuple source target) -> { source, target, weight: source * 100 + target }) (anyGraph graph).edges)) seeds)
  assert "topologicalSort gives the same order on 2,000 generated acyclic graphs"
    ( all
        ( \edges -> case DAG.fromWeightedDigraph (WG.fromEdges edges) of
            Right dag -> DAG.topologicalSort dag == Reference.topologicalSort (WG.fromEdges edges)
            Left _ -> false
        )
        acyclic
    )

  log "\n=== Deeper than the machine's stack ==="
  let
    length = 100000
    long = chain length
    ring = long { edges = (mkSimpleGraph long.nodes [ Tuple (length - 1) 0 ]).edges <> long.edges }
    weighted = WG.fromEdges (map (\index -> { source: index, target: index + 1, weight: unit }) (Array.range 0 (length - 2)))
  assert "a chain of 100,000 nodes has no cycle" (findCycle long == Nothing)
  assert "and no back edge" (Set.isEmpty (findBackEdges long))
  assert "and 100,000 components, the last node's first" 
    (let found = stronglyConnectedComponents long in Array.length found == length && Array.head found == Just (Set.singleton (length - 1)))
  assert "and is sorted in its own order"
    ( case DAG.fromWeightedDigraph weighted of
        Right dag -> DAG.topologicalSort dag == Array.range 0 (length - 1)
        Left _ -> false
    )
  assert "closed into a ring, its cycle is found, all 100,000 nodes of it"
    (map Array.length (findCycle ring) == Just (length + 1))
  assert "and it has one back edge, from the last node to the first"
    (findBackEdges ring == Set.singleton (Tuple (length - 1) 0))
  assert "and is one component"
    (map Set.size (stronglyConnectedComponents ring) == [ length ])
