-- | Hylograph.Graph.JSON.Adapters
-- |
-- | Thin adapters from the wire format onto the graph types in
-- | `hylograph-graph`, with the graph queries that let you find out what a
-- | lenient conversion would gloss over.
-- |
-- | **Direction.** Every adapter honours the document's `directed` field
-- | (`Directed`, `Undirected`, or `Unstated` when the key is absent, as in
-- | every plain D3 file): it represents a stated direction faithfully or
-- | refuses it. For `Unstated` the rule is one rule: **never act on a
-- | claim the document did not make**. An unstated document gets no
-- | reverse edges (it did not say they exist), is not refused by `toGraph`
-- | (it did not say it is directed), and is refused by `directedGraph`,
-- | the way into `toDAG` (it did not say its links run one way).
-- |
-- | - `toWeightedDigraph` and `toSimpleGraph`: one edge per link, from
-- |   `source` to `target`; the reverse edge as well only for
-- |   `Undirected`. `Unstated` gets the links as written, no more.
-- | - `toDAG` takes a `DirectedGraph`, not a `GraphJSON`: acyclicity is
-- |   a property of directed links only, so the direction is required by
-- |   type. `directedGraph` is the only way to make one, and accepts only
-- |   `Directed`: it refuses `Undirected` (`UndirectedDocument`, since an
-- |   undirected link has no acyclic reading) and `Unstated`
-- |   (`UnstatedDirection`, since a DAG is a claim about which way the
-- |   links run, and the document has not made it). `toDAG` then checks
-- |   only for cycles.
-- | - `toGraph` refuses `Directed` (`DirectedDocument`):
-- |   `Data.Graph.Types.Graph` is undirected by construction, so a directed
-- |   document would lose its direction, and the pathfinding over `Graph`
-- |   would walk links backwards. `Undirected` and `Unstated` convert:
-- |   an unstated direction is not one that `Graph` can lose.
-- |
-- | To read a document otherwise than it says, say so at the call site:
-- | `toGraph graph { directed = Undirected }`,
-- | `toSimpleGraph graph { directed = Undirected }` for an unstated D3
-- | file whose links you know are undirected, or
-- | `directedGraph graph { directed = Directed }` for one whose links you
-- | know run from `source` to `target`.
-- |
-- | These carry the JSON shape *inward*. The wire format is a boundary
-- | contract, not an internal one — algorithms keep working over the
-- | polymorphic `WeightedDigraph node weight`, and `DAG` keeps encoding
-- | acyclicity in its constructor.
module Hylograph.Graph.JSON.Adapters
  ( toGraph
  , GraphRefusal(..)
  , printGraphRefusal
  , toWeightedDigraph
  , DirectedGraph
  , directedGraph
  , fromDirectedGraph
  , DirectionRefusal(..)
  , printDirectionRefusal
  , toDAG
  , printDAGError
  , toSimpleGraph
  , nodeIds
  , duplicateNodeIds
  , danglingLinks
  , isolatedNodes
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Generic.Rep (class Generic)
import Data.Graph.Algorithms (SimpleGraph)
import Data.Graph.Types (Graph, NodeId(..), mkGraph)
import Data.Graph.Weighted (WeightedDigraph)
import Data.Graph.Weighted as WG
import Data.Graph.Weighted.DAG (DAG, DAGError(..))
import Data.Graph.Weighted.DAG as DAG
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Show.Generic (genericShow)
import Data.String as String
import Data.Tuple (Tuple(..))
import Hylograph.Graph.JSON (Direction(..), GraphJSON, LinkJSON)

-- | Why `toGraph` refused a document.
data GraphRefusal
  -- | The document says `"directed": true`. `Graph` cannot hold a
  -- | direction. (A document that does not say is converted.)
  = DirectedDocument

derive instance Eq GraphRefusal
derive instance Generic GraphRefusal _

instance Show GraphRefusal where
  show = genericShow

printGraphRefusal :: GraphRefusal -> String
printGraphRefusal = case _ of
  DirectedDocument ->
    "This graph says `\"directed\": true`, and Data.Graph.Types.Graph is undirected, "
      <> "so its links' direction would be lost. If the links have no direction, say "
      <> "`\"directed\": false` in the document (or leave `directed` out), or read it as "
      <> "undirected deliberately with `toGraph graph { directed = Undirected }`."

-- | Convert to `Data.Graph.Types.Graph`: `Undirected` and `Unstated`
-- | convert, `Directed` is refused (see the module header).
-- |
-- | Isolated nodes survive, because `mkGraph` takes the node set
-- | explicitly. Links referencing unknown ids are kept as edges — use
-- | `danglingLinks` first if you want to reject them. `edges` reports
-- | each link once, as `from: source, to: target`; the adjacency holds it
-- | both ways.
toGraph :: GraphJSON -> Either GraphRefusal Graph
toGraph g = case g.directed of
  Directed -> Left DirectedDocument
  Undirected -> Right converted
  Unstated -> Right converted
  where
  converted = mkGraph (map (NodeId <<< _.id) g.nodes) (map toEdge g.links)

  toEdge l =
    { from: NodeId l.source
    , to: NodeId l.target
    , weight: l.weight
    }

-- | Convert to `Data.Graph.Weighted.WeightedDigraph`, keyed by the raw
-- | string ids.
-- |
-- | **Follows `directed`**: each link becomes one edge from `source` to
-- | `target`, and when the document says `"directed": false`, a second
-- | edge from `target` to `source` with the same weight. `Unstated` gets
-- | one edge per link, as written: the document did not say the reverse
-- | edges exist. A self loop is one edge either way.
-- |
-- | KNOWN LIMITATION: isolated nodes are dropped. `WeightedDigraph` builds
-- | its node set from edges and its public API (as of hylograph-graph
-- | 0.3.0) has no `addNode`, so a node with no incident links cannot be
-- | represented. If your graph has isolated nodes and you need them, use
-- | `toSimpleGraph` or `toGraph`, or compare `nodeIds` against `WG.nodes`
-- | to detect the loss.
toWeightedDigraph :: GraphJSON -> WeightedDigraph String Number
toWeightedDigraph g = WG.fromEdges (Array.concatMap directions g.links)
  where
  directions l
    | reverseEdges g && l.source /= l.target =
        [ forward l, { source: l.target, target: l.source, weight: l.weight } ]
    | otherwise = [ forward l ]

  forward l = { source: l.source, target: l.target, weight: l.weight }

-- | A document that says `"directed": true`: the witness `toDAG` takes.
-- |
-- | The constructor is not exported, so the only way to make one is
-- | `directedGraph`, and holding one means the direction was stated (or
-- | stated at the call site with `graph { directed = Directed }`).
newtype DirectedGraph = DirectedGraph GraphJSON

-- | Why `directedGraph` refused a document.
data DirectionRefusal
  -- | The document says `"directed": false`. An undirected link is a
  -- | cycle of length two, so no undirected graph with a link is acyclic.
  = UndirectedDocument
  -- | The document does not say (no `directed` key, as in every plain D3
  -- | file). Its links may be undirected, as in `miserables.json`, so
  -- | reading them as running from `source` to `target` would be a claim
  -- | the document never made.
  | UnstatedDirection

derive instance Eq DirectionRefusal
derive instance Generic DirectionRefusal _

instance Show DirectionRefusal where
  show = genericShow

printDirectionRefusal :: DirectionRefusal -> String
printDirectionRefusal = case _ of
  UndirectedDocument ->
    "This graph says `\"directed\": false`, and an undirected graph has no acyclic reading. "
      <> "If its links do run from `source` to `target`, say `\"directed\": true` in the document, "
      <> "or read it as directed deliberately with `directedGraph graph { directed = Directed }`."
  UnstatedDirection ->
    "This graph does not say whether it is directed (it has no `directed` key), so its links "
      <> "cannot be read as running from `source` to `target`. If they do, say `\"directed\": true` "
      <> "in the document, or state it at the call site with `directedGraph graph { directed = Directed }`."

-- | Accept a document whose direction is `Directed`; refuse `Undirected`
-- | and `Unstated`, each with its own reason.
directedGraph :: GraphJSON -> Either DirectionRefusal DirectedGraph
directedGraph g = case g.directed of
  Directed -> Right (DirectedGraph g)
  Undirected -> Left UndirectedDocument
  Unstated -> Left UnstatedDirection

-- | The document a `DirectedGraph` holds.
fromDirectedGraph :: DirectedGraph -> GraphJSON
fromDirectedGraph (DirectedGraph g) = g

-- | Convert a directed document to a `DAG`, failing with the detected
-- | cycle if it is not acyclic. Links run from `source` to `target`, one
-- | edge each. Inherits the isolated-node limitation of
-- | `toWeightedDigraph`.
-- |
-- | From a `GraphJSON`, compose, mapping the two errors to one type of
-- | your own: for example
-- | `lmap printDirectionRefusal (directedGraph g) >>= lmap printDAGError <<< toDAG`.
toDAG :: DirectedGraph -> Either (DAGError String) (DAG String Number)
toDAG (DirectedGraph g) = DAG.fromWeightedDigraph (toWeightedDigraph g)

-- | A sentence for `toDAG`'s failure, naming the cycle.
printDAGError :: DAGError String -> String
printDAGError = case _ of
  CycleDetected cycle ->
    "This graph has a cycle: " <> String.joinWith " -> " cycle <> "."

-- | Convert to `Data.Graph.Algorithms.SimpleGraph`, the representation
-- | `hylograph-graph`'s algorithms take (reachability, components,
-- | centrality, decomposition).
-- |
-- | Nodes keep document order, isolated nodes included; a duplicated id
-- | appears once, at its first position. Weights, labels and attributes
-- | are dropped.
-- |
-- | **Follows `directed`**, as `toWeightedDigraph` does: each link adds an
-- | edge from `source` to `target`, and when the document says
-- | `"directed": false` the reverse edge as well. `Unstated` adds no
-- | reverse edges; for an unstated D3 file whose links you know are
-- | undirected (components, bridges), say so:
-- | `toSimpleGraph graph { directed = Undirected }`. Links naming
-- | undeclared nodes are kept as edges, as in `toGraph`; check
-- | `danglingLinks` first.
toSimpleGraph :: GraphJSON -> SimpleGraph String
toSimpleGraph g =
  { nodes: Array.nub (nodeIds g)
  , edges: foldl addEdge Map.empty (Array.concatMap directions g.links)
  }
  where
  -- Built by hand rather than with `mkSimpleGraph`, which arrived after
  -- hylograph-graph 0.3.0, the lower bound this package declares.
  addEdge edges (Tuple source target) =
    Map.alter (Just <<< Set.insert target <<< fromMaybe Set.empty) source edges

  directions l
    | reverseEdges g = [ Tuple l.source l.target, Tuple l.target l.source ]
    | otherwise = [ Tuple l.source l.target ]

-- | Whether each link also stands for its reverse: only when the document
-- | says so.
reverseEdges :: GraphJSON -> Boolean
reverseEdges g = case g.directed of
  Undirected -> true
  Directed -> false
  Unstated -> false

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

-- | Node ids with no incident link in either direction.
-- |
-- | Legal, and `toGraph` and `toSimpleGraph` preserve them — but
-- | `toWeightedDigraph` and `toDAG` cannot represent them, so it is worth
-- | knowing they are there.
isolatedNodes :: GraphJSON -> Array String
isolatedNodes g = Array.filter (\id -> not (Set.member id touched)) (nodeIds g)
  where
  touched = Set.fromFoldable (map _.source g.links <> map _.target g.links)
