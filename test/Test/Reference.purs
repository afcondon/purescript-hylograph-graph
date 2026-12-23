-- | The algorithms as they were before 0.3.3, kept word for word as the
-- | reference the stack-safe versions are held to. They recurse on the
-- | machine's stack, one frame or more per node along a path, so they are
-- | run here only on small graphs.
module Test.Reference
  ( findCycle
  , findBackEdges
  , stronglyConnectedComponents
  , topologicalSort
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Graph.Algorithms (SimpleGraph)
import Data.Graph.Weighted (WeightedDigraph)
import Data.Graph.Weighted as WG
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))

findCycle :: forall node. Ord node => SimpleGraph node -> Maybe (Array node)
findCycle graph =
  let
    -- DFS state: white = unvisited, gray = in stack, black = done
    initialState = { white: Set.fromFoldable graph.nodes, gray: Set.empty, black: Set.empty, path: [], cycle: Nothing }

    result = foldl (\state node ->
      case state.cycle of
        Just _ -> state  -- Already found a cycle
        Nothing ->
          if Set.member node state.white
          then dfs state node
          else state
    ) initialState graph.nodes
  in result.cycle
  where
  dfs state node
    | isJust state.cycle = state  -- Already found a cycle, stop exploring
    | Set.member node state.gray =
        -- Found a back edge - we have a cycle!
        -- Extract the cycle from path
        let cycleStart = Array.findIndex (_ == node) state.path
        in case cycleStart of
             Just idx -> state { cycle = Just (Array.drop idx state.path <> [node]) }
             Nothing -> state { cycle = Just [node] }
    | Set.member node state.black = state  -- Already fully processed
    | otherwise =
        let
          -- Move from white to gray
          state' = state
            { white = Set.delete node state.white
            , gray = Set.insert node state.gray
            , path = Array.snoc state.path node
            }
          -- Visit all neighbors
          neighbors = case Map.lookup node graph.edges of
            Nothing -> []
            Just targets -> Set.toUnfoldable targets
          state'' = foldl dfs state' neighbors
        in
          case state''.cycle of
            Just _ -> state''  -- Cycle found, propagate up
            Nothing ->
              -- Move from gray to black, remove from path
              state''
                { gray = Set.delete node state''.gray
                , black = Set.insert node state''.black
                , path = fromMaybe [] (Array.init state''.path)
                }

findBackEdges :: forall node. Ord node => SimpleGraph node -> Set (Tuple node node)
findBackEdges graph =
  let
    initial = { white: Set.fromFoldable graph.nodes, gray: Set.empty, black: Set.empty, backEdges: Set.empty }
    result = foldl (\state node ->
      if Set.member node state.white then dfsClassify state node
      else state
    ) initial graph.nodes
  in result.backEdges
  where
  dfsClassify state node =
    let
      state' = state
        { white = Set.delete node state.white
        , gray = Set.insert node state.gray
        }
      targets = case Map.lookup node graph.edges of
        Nothing -> []
        Just ts -> Set.toUnfoldable ts
      state'' = foldl (\st target ->
        if Set.member target st.gray then
          st { backEdges = Set.insert (Tuple node target) st.backEdges }
        else if Set.member target st.white then
          dfsClassify st target
        else st
      ) state' targets
    in
      state'' { gray = Set.delete node state''.gray, black = Set.insert node state''.black }

stronglyConnectedComponents :: forall node. Ord node => SimpleGraph node -> Array (Set node)
stronglyConnectedComponents graph =
  let
    initialState =
      { index: 0
      , stack: []
      , onStack: Set.empty
      , indices: Map.empty
      , lowlinks: Map.empty
      , sccs: []
      }

    result = foldl (\state node ->
      if Map.member node state.indices
      then state
      else tarjanDFS state node
    ) initialState graph.nodes
  in result.sccs
  where
  tarjanDFS :: TarjanState node -> node -> TarjanState node
  tarjanDFS state v =
    let
      -- Set the depth index and lowlink for v
      state' = state
        { index = state.index + 1
        , stack = Array.cons v state.stack
        , onStack = Set.insert v state.onStack
        , indices = Map.insert v state.index state.indices
        , lowlinks = Map.insert v state.index state.lowlinks
        }

      -- Get successors of v
      successors = case Map.lookup v graph.edges of
        Nothing -> []
        Just targets -> Set.toUnfoldable targets :: Array node

      -- Process all successors
      state'' = foldl (processSuccessor v) state' successors

      -- Get v's lowlink
      vLowlink = fromMaybe 0 $ Map.lookup v state''.lowlinks
      vIndex = fromMaybe 0 $ Map.lookup v state''.indices
    in
      if vLowlink == vIndex
      then popSCC state'' v
      else state''

  processSuccessor :: node -> TarjanState node -> node -> TarjanState node
  processSuccessor v state w =
    case Map.lookup w state.indices of
      Nothing ->
        -- w has not been visited; recurse
        let state' = tarjanDFS state w
            wLowlink = fromMaybe 0 $ Map.lookup w state'.lowlinks
            vLowlink = fromMaybe 0 $ Map.lookup v state'.lowlinks
        in state' { lowlinks = Map.insert v (min vLowlink wLowlink) state'.lowlinks }
      Just wIndex ->
        -- w is already visited
        if Set.member w state.onStack
        then
          -- w is on stack, so it's in the current SCC
          let vLowlink = fromMaybe 0 $ Map.lookup v state.lowlinks
          in state { lowlinks = Map.insert v (min vLowlink wIndex) state.lowlinks }
        else state

  popSCC :: TarjanState node -> node -> TarjanState node
  popSCC state v =
    let
      -- Pop nodes until we get to v
      result = popUntil state.stack v Set.empty
    in state
         { stack = result.remaining
         , onStack = foldl (flip Set.delete) state.onStack (Set.toUnfoldable result.scc :: Array node)
         , sccs = Array.snoc state.sccs result.scc
         }

  popUntil :: Array node -> node -> Set node -> { scc :: Set node, remaining :: Array node }
  popUntil stack target acc =
    case Array.uncons stack of
      Nothing -> { scc: acc, remaining: [] }
      Just { head, tail } ->
        let acc' = Set.insert head acc
        in if head == target
           then { scc: acc', remaining: tail }
           else popUntil tail target acc'

type TarjanState node =
  { index :: Int
  , stack :: Array node
  , onStack :: Set node
  , indices :: Map node Int
  , lowlinks :: Map node Int
  , sccs :: Array (Set node)
  }

-- | Kahn's algorithm as `Data.Graph.Weighted.DAG.topologicalSort` had it.
topologicalSort :: forall node weight. Ord node => WeightedDigraph node weight -> Array node
topologicalSort g =
  let
    initialQueue = WG.sources g
    initialInDegrees = foldl (\acc n ->
      Map.insert n (Array.length $ WG.incoming n g) acc
    ) Map.empty (WG.nodes g)

    go :: Array node -> Array node -> Map node Int -> Array node
    go result queue inDegrees
      | Array.null queue = result
      | otherwise =
          case Array.uncons queue of
            Nothing -> result
            Just { head: current, tail: rest } ->
              let
                targets = map _.target $ WG.outgoing current g
                { newInDegrees, newReady } = foldl
                  (\acc target ->
                    let
                      oldDeg = fromMaybe 0 $ Map.lookup target acc.newInDegrees
                      newDeg = oldDeg - 1
                    in
                      { newInDegrees: Map.insert target newDeg acc.newInDegrees
                      , newReady: if newDeg == 0
                                  then Array.snoc acc.newReady target
                                  else acc.newReady
                      }
                  )
                  { newInDegrees: inDegrees, newReady: [] }
                  targets
              in
                go (Array.snoc result current) (rest <> newReady) newInDegrees
  in
    go [] initialQueue initialInDegrees
