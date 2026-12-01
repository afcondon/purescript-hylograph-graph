-- | Topological order by Kahn's algorithm, with a priority among the nodes
-- | that are ready.
-- |
-- | A plain topological sort leaves open which of several ready nodes goes
-- | next. A drawing cannot leave it open: a ranked layout wants the rows in
-- | the order a run happened (by start time), a layered one wants the order
-- | the nodes were given in, and both want a chain kept together where they
-- | can (the node just made ready goes next). So the choice is a parameter:
-- | `priority node released` ranks a ready node, where `released` is how many
-- | nodes had been placed when it became ready (0 for the nodes ready at the
-- | start). The least goes next; ties go to the least node.
-- |
-- | Some priorities:
-- |
-- | - `\node _ -> placeOf node`: the given order, as far as the edges allow.
-- | - `\_ released -> released`: first made ready, first placed (a queue).
-- | - `\node released -> Tuple (startOf node) (negate released)`: by start
-- |   time, and among equal starts the one made ready last, which keeps
-- |   chains together.
-- |
-- | The graph is given as nodes and `Tuple from to` edges. Loops, and edges
-- | to or from a node not among the nodes, are ignored. A node listed twice
-- | is placed once.
module Data.Graph.Topological
  ( Placing
  , placingBy
  , orderBy
  , orderStrictBy
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, minimumBy)
import Data.List (List(..))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))

-- | What Kahn's algorithm placed, in order, and what it left because it
-- | waits on a cycle (in the order the nodes were given). The `left` nodes
-- | are on a cycle or downstream of one.
type Placing node = { placed :: Array node, left :: Array node }

-- | `placed` is newest first, so placing costs only the node's own edges;
-- | `count` is its length.
type State node p =
  { placed :: List node
  , count :: Int
  , done :: Set node
  , waiting :: Map node Int
  , ready :: Set (Tuple p node)
  }

type Graph node =
  { nodes :: Array node
  , onward :: Map node (Array node)
  }

-- | Place every node that can be placed: Kahn's algorithm, stopping where
-- | the nodes left all wait on a cycle.
placingBy
  :: forall node p
   . Ord node
  => Ord p
  => (node -> Int -> p)
  -> Array node
  -> Array (Tuple node node)
  -> Placing node
placingBy priority nodes edges =
  let
    start = begin priority nodes edges
    state = run priority start.graph start.state
  in
    { placed: inOrder state, left: unplaced start.graph state }

-- | A topological order of every node. Where the nodes left all wait on a
-- | cycle, the least of them by `priority node 0` is placed anyway (the
-- | edges into it that close the cycle are turned back), and the order goes
-- | on from there.
orderBy
  :: forall node p
   . Ord node
  => Ord p
  => (node -> Int -> p)
  -> Array node
  -> Array (Tuple node node)
  -> Array node
orderBy priority nodes edges = go start.state
  where
  start = begin priority nodes edges

  go state =
    let
      settled = run priority start.graph state
    in
      case minimumBy (comparing \node -> Tuple (priority node 0) node) (unplaced start.graph settled) of
        Nothing -> inOrder settled
        Just stuck -> go (place priority start.graph stuck settled { waiting = Map.delete stuck settled.waiting })

-- | A topological order of every node, or nothing where there is a cycle.
orderStrictBy
  :: forall node p
   . Ord node
  => Ord p
  => (node -> Int -> p)
  -> Array node
  -> Array (Tuple node node)
  -> Maybe (Array node)
orderStrictBy priority nodes edges =
  let
    found = placingBy priority nodes edges
  in
    if Array.null found.left then Just found.placed else Nothing

-- ---------------------------------------------------------------------------

begin
  :: forall node p
   . Ord node
  => Ord p
  => (node -> Int -> p)
  -> Array node
  -> Array (Tuple node node)
  -> { graph :: Graph node, state :: State node p }
begin priority given edges =
  { graph: { nodes, onward }
  , state:
      { placed: Nil
      , count: 0
      , done: Set.empty
      , waiting
      , ready: Set.fromFoldable (Array.mapMaybe readyAtFirst nodes)
      }
  }
  where
  nodes = Array.nub given
  inside = Set.fromFoldable nodes
  held = Array.filter (\(Tuple from to) -> from /= to && Set.member from inside && Set.member to inside) edges
  waiting = Map.fromFoldableWith (+) (held <#> \(Tuple _ to) -> Tuple to 1)
  onward = Map.fromFoldableWith (flip (<>)) (held <#> \(Tuple from to) -> Tuple from [ to ])
  readyAtFirst node = if Map.member node waiting then Nothing else Just (Tuple (priority node 0) node)

-- | Place the least ready node, again and again, until none is ready.
run :: forall node p. Ord node => Ord p => (node -> Int -> p) -> Graph node -> State node p -> State node p
run priority graph = go
  where
  -- a local loop: a constrained top-level function is not made a loop by
  -- the compiler, and a long chain would overflow the stack
  go state = case Set.findMin state.ready of
    Nothing -> state
    Just next@(Tuple _ node) -> go (place priority graph node state { ready = Set.delete next state.ready })

-- | Place one node, and make ready each node it was the last to wait on.
place :: forall node p. Ord node => Ord p => (node -> Int -> p) -> Graph node -> node -> State node p -> State node p
place priority graph node state =
  foldl release
    (state { placed = Cons node state.placed, count = state.count + 1, done = Set.insert node state.done })
    (fromMaybe [] (Map.lookup node graph.onward))
  where
  released = state.count + 1

  release acc target
    | Set.member target acc.done = acc
    | otherwise = case Map.lookup target acc.waiting of
        Just 1 -> acc { waiting = Map.delete target acc.waiting, ready = Set.insert (Tuple (priority target released) target) acc.ready }
        Just count -> acc { waiting = Map.insert target (count - 1) acc.waiting }
        Nothing -> acc

inOrder :: forall node p. State node p -> Array node
inOrder state = Array.reverse (List.toUnfoldable state.placed)

unplaced :: forall node p. Ord node => Graph node -> State node p -> Array node
unplaced graph state = Array.filter (\node -> not (Set.member node state.done)) graph.nodes
