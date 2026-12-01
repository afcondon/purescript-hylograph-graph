module Test.Topological (testTopological) where

import Prelude

import Data.Array as Array
import Data.Foldable (all, foldl, minimumBy)
import Data.Graph.Topological (orderBy, orderStrictBy, placingBy)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

assert :: String -> Boolean -> Effect Unit
assert name condition =
  if condition then log ("  PASS: " <> name)
  else log ("  FAIL: " <> name)

assertEq :: forall a. Eq a => Show a => String -> a -> a -> Effect Unit
assertEq name expected actual =
  if expected == actual then log ("  PASS: " <> name)
  else log ("  FAIL: " <> name <> " - expected " <> show expected <> ", got " <> show actual)

-- | Every edge runs forward in the order, and every node is in it once.
isOrderOf :: Array Int -> Array (Tuple Int Int) -> Array Int -> Boolean
isOrderOf nodes edges order =
  Array.sort order == Array.sort (Array.nub nodes)
    && all (\(Tuple from to) -> from == to || placeOf from < placeOf to) edges
  where
  places = Map.fromFoldable (Array.mapWithIndex (\place node -> Tuple node place) order)
  placeOf node = fromMaybe (-1) (Map.lookup node places)

-- | The order by its definition, slowly: at each step, of the nodes whose
-- | predecessors are all placed, the least by priority goes next, where a
-- | node's `released` is one more than the place of its last-placed
-- | predecessor (0 if it has none). Acyclic graphs only.
reference :: forall p. Ord p => (Int -> Int -> p) -> Array Int -> Array (Tuple Int Int) -> Array Int
reference priority nodes edges = go []
  where
  predecessors node = Array.mapMaybe (\(Tuple from to) -> if to == node && from /= node then Just from else Nothing) edges

  go placed =
    let
      places = Map.fromFoldable (Array.mapWithIndex (\place node -> Tuple node place) placed)
      waitingOn node = Array.filter (\from -> not (Map.member from places)) (predecessors node)
      released node = foldl max 0 (map (\from -> fromMaybe 0 (Map.lookup from places) + 1) (predecessors node))
      ready = Array.filter (\node -> not (Map.member node places) && Array.null (waitingOn node)) nodes
    in
      case minimumBy (comparing \node -> Tuple (priority node (released node)) node) ready of
        Nothing -> placed
        Just chosen -> go (Array.snoc placed chosen)

-- | A small generator: a linear congruential stream of numbers (the ZX81's).
stepped :: Int -> Int
stepped seed = (seed * 75 + 74) `mod` 65537

-- | An acyclic graph of 2 to 12 nodes, its nodes listed in a shuffled order,
-- | each pair i < j joined with a chance of one in three.
generated :: Int -> { nodes :: Array Int, edges :: Array (Tuple Int Int), key :: Int -> Int }
generated seed0 =
  { nodes: shuffled.nodes, edges: drawn.edges, key: \node -> fromMaybe 0 (Map.lookup node keys.map) }
  where
  count = 2 + (stepped seed0 `mod` 11)
  pairs = do
    i <- Array.range 0 (count - 1)
    j <- Array.range 0 (count - 1)
    if i < j then [ Tuple i j ] else []
  drawn = foldl (\acc pair -> let seed = stepped acc.seed in if seed `mod` 3 == 0 then { seed, edges: Array.snoc acc.edges pair } else acc { seed = seed }) { seed: stepped seed0, edges: [] } pairs
  keyed = foldl (\acc node -> let seed = stepped acc.seed in { seed, items: Array.snoc acc.items (Tuple (seed `mod` 97) node) }) { seed: drawn.seed, items: [] } (Array.range 0 (count - 1))
  shuffled = { nodes: map (\(Tuple _ node) -> node) (Array.sort (map (\(Tuple k node) -> Tuple (k * 7919 `mod` 101) node) keyed.items)) }
  keys = { map: Map.fromFoldable (map (\(Tuple k node) -> Tuple node k) keyed.items) }

testTopological :: Effect Unit
testTopological = do
  log "Topological order with a priority:"

  let diamond = [ Tuple "a" "b", Tuple "a" "c", Tuple "b" "d", Tuple "c" "d" ]
  let given = [ "d", "c", "b", "a" ]
  let placeOf node = fromMaybe 0 (Array.elemIndex node given)
  assertEq "the given order, as far as the edges allow" [ "a", "c", "b", "d" ] (orderBy (\node _ -> placeOf node) given diamond)
  assertEq "the least node breaks a tie" [ "a", "b", "c", "d" ] (orderBy (\_ _ -> unit) given diamond)

  -- two chains: a1 -> a2 -> a3 and b1 -> b2
  let chains = [ Tuple "a1" "a2", Tuple "a2" "a3", Tuple "b1" "b2" ]
  let chainNodes = [ "a1", "a2", "a3", "b1", "b2" ]
  assertEq "last released first keeps a chain together" [ "a1", "a2", "a3", "b1", "b2" ] (orderBy (\_ released -> negate released) chainNodes chains)
  assertEq "first released first is a queue" [ "a1", "b1", "a2", "b2", "a3" ] (orderBy (\_ released -> released) chainNodes chains)

  assertEq "loops and outside edges are ignored" (Just [ "x", "y" ]) (orderStrictBy (\_ _ -> unit) [ "x", "y" ] [ Tuple "x" "x", Tuple "x" "y", Tuple "q" "x", Tuple "y" "q" ])
  assertEq "a node listed twice is placed once" [ "x", "y" ] (orderBy (\_ _ -> unit) [ "y", "x", "y" ] [ Tuple "x" "y" ])

  let long = Array.range 1 100000
  let longEdges = Array.zip long (Array.drop 1 long)
  assertEq "a chain of 100,000 does not overflow the stack" (Just long) (orderStrictBy (\_ _ -> unit) (Array.reverse long) longEdges)

  log "Cycles:"
  let cyclic = [ Tuple "s" "p", Tuple "p" "q", Tuple "q" "p", Tuple "q" "t" ]
  let cyclicNodes = [ "s", "p", "q", "t", "u" ]
  assert "strict: nothing on a cycle" (isNothing (orderStrictBy (\_ _ -> unit) cyclicNodes cyclic))
  assertEq "placing: what waits on the cycle is left" { placed: [ "s", "u" ], left: [ "p", "q", "t" ] } (placingBy (\_ _ -> unit) cyclicNodes cyclic)
  assertEq "order: the cycle is broken at its least node, once nothing else is ready" [ "s", "u", "p", "q", "t" ] (orderBy (\_ _ -> unit) cyclicNodes cyclic)

  log "Generated acyclic graphs of 2 to 12 nodes, against the definition:"
  let seeds = Array.range 1 300
  let cases = map generated seeds
  let given' c node = fromMaybe 0 (Array.elemIndex node c.nodes)
  let byPlace c = \node _ -> given' c node
  let byQueue _ = \_ released -> released
  let byKeyThenRecent c = \node released -> Tuple (c.key node) (negate released)
  assert "300 graphs: every order is a topological order" (all (\c -> isOrderOf c.nodes c.edges (orderBy (byKeyThenRecent c) c.nodes c.edges)) cases)
  assert "300 graphs: by the given order, as defined" (all (\c -> orderBy (byPlace c) c.nodes c.edges == reference (byPlace c) c.nodes c.edges) cases)
  assert "300 graphs: as a queue, as defined" (all (\c -> orderBy (byQueue c) c.nodes c.edges == reference (byQueue c) c.nodes c.edges) cases)
  assert "300 graphs: by key, then most recently released, as defined" (all (\c -> orderBy (byKeyThenRecent c) c.nodes c.edges == reference (byKeyThenRecent c) c.nodes c.edges) cases)
  assert "300 graphs: strict agrees, and nothing is left" (all (\c -> orderStrictBy (byPlace c) c.nodes c.edges == Just (orderBy (byPlace c) c.nodes c.edges) && Array.null (placingBy (byPlace c) c.nodes c.edges).left) cases)
  assert "300 graphs: sizes run from 2 to 12" (Set.fromFoldable (map (\c -> Array.length c.nodes) cases) == Set.fromFoldable (Array.range 2 12))
