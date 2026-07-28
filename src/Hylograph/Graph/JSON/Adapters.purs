-- | Hylograph.Graph.JSON.Adapters
-- |
-- | Thin adapters from the wire format onto the graph types in
-- | `hylograph-graph`. Each is total; the validation helpers at the bottom
-- | let you find out what a lenient conversion glossed over.
-- |
-- | These carry the JSON shape *inward*. The wire format is a boundary
-- | contract, not an internal one — algorithms keep working over the
-- | polymorphic `WeightedDigraph node weight`, and `DAG` keeps encoding
-- | acyclicity in its constructor.
module Hylograph.Graph.JSON.Adapters
  ( toGraph
  , toWeightedDigraph
  , toDAG
  , nodeIds
  , duplicateNodeIds
  , danglingLinks
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either)
import Data.Foldable (foldl)
import Data.Graph.Types (Graph, NodeId(..), mkGraph)
import Data.Graph.Weighted (WeightedDigraph)
import Data.Graph.Weighted as WG
import Data.Graph.Weighted.DAG (DAG, DAGError)
import Data.Graph.Weighted.DAG as DAG
import Data.Map as Map
import Data.Set as Set
import Hylograph.Graph.JSON (GraphJSON, LinkJSON)

-- | Convert to `Data.Graph.Types.Graph`.
-- |
-- | Isolated nodes survive, because `mkGraph` takes the node set
-- | explicitly. Links referencing unknown ids are kept as edges — use
-- | `danglingLinks` first if you want to reject them.
toGraph :: GraphJSON -> Graph
toGraph g = mkGraph (map (NodeId <<< _.id) g.nodes) (map toEdge g.links)
  where
  toEdge l =
    { from: NodeId l.source
    , to: NodeId l.target
    , weight: l.weight
    }

-- | Convert to `Data.Graph.Weighted.WeightedDigraph`, keyed by the raw
-- | string ids.
-- |
-- | KNOWN LIMITATION: isolated nodes are dropped. `WeightedDigraph` builds
-- | its node set from edges and its public API (as of hylograph-graph
-- | 0.3.0) has no `addNode`, so a node with no incident links cannot be
-- | represented. If your graph has isolated nodes and you need them, use
-- | `toGraph` instead, or compare `nodeIds` against `WG.nodes` to detect
-- | the loss.
toWeightedDigraph :: GraphJSON -> WeightedDigraph String Number
toWeightedDigraph g = WG.fromEdges (map toEdge g.links)
  where
  toEdge l =
    { source: l.source
    , target: l.target
    , weight: l.weight
    }

-- | Convert to a `DAG`, failing with the detected cycle if the graph is
-- | not acyclic. Inherits the isolated-node limitation of
-- | `toWeightedDigraph`.
toDAG :: GraphJSON -> Either (DAGError String) (DAG String Number)
toDAG = DAG.fromWeightedDigraph <<< toWeightedDigraph

-- =============================================================================
-- Validation
-- =============================================================================

-- | Every declared node id, in document order, duplicates included.
nodeIds :: GraphJSON -> Array String
nodeIds g = map _.id g.nodes

-- | Node ids declared more than once.
-- |
-- | Worth checking before anything index-based: id-to-index resolution
-- | keeps the last occurrence, so duplicates silently redirect links.
duplicateNodeIds :: GraphJSON -> Array String
duplicateNodeIds g =
  Array.fromFoldable $ Map.keys $ Map.filter (_ > 1) counts
  where
  counts = foldl (\m id -> Map.insertWith (+) id 1 m) Map.empty (nodeIds g)

-- | Links whose `source` or `target` names a node that was never
-- | declared. An empty result means every link resolves.
danglingLinks :: GraphJSON -> Array LinkJSON
danglingLinks g = Array.filter dangling g.links
  where
  declared = Set.fromFoldable (nodeIds g)
  dangling l =
    not (Set.member l.source declared) || not (Set.member l.target declared)
