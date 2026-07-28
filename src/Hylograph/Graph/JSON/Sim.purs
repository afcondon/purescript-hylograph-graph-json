-- | Hylograph.Graph.JSON.Sim
-- |
-- | Adapter from the wire format onto the force-simulation types in
-- | `hylograph-simulation`. This is the adapter that earns its keep.
-- |
-- | Two things every consumer of a node/link JSON has had to reinvent, and
-- | which this module does once:
-- |
-- | **Id-to-index resolution.** `RawLink` addresses nodes by `Int` index,
-- | but every sane wire format addresses them by string id. Getting the
-- | mapping wrong does not raise an error — links silently vanish or point
-- | at the wrong nodes. `resolveLinks` returns the links it could not
-- | resolve rather than dropping them on the floor.
-- |
-- | **Initial positions.** D3's simulation seeds unpositioned nodes on a
-- | phyllotaxis spiral, but only for nodes whose `x`/`y` are absent or
-- | `NaN`. `SimNode` is a closed record, so we cannot omit them — and
-- | seeding every node at the origin makes the first tick degenerate
-- | (coincident nodes, unbounded repulsion). So we lay the nodes out on
-- | the same spiral ourselves, via `phyllotaxis` from `hylograph-layout`.
-- |
-- | ### Zero-ceremony path
-- |
-- | ```purescript
-- | let sim = toSim graph
-- | Sim.setNodes sim.nodes simulation
-- | Sim.setLinks sim.links simulation
-- | ```
-- |
-- | If `sim.unresolved` is non-empty, the input referenced nodes it never
-- | declared. Check it; do not ignore it.
module Hylograph.Graph.JSON.Sim
  ( SimGraph
  , DefaultNode
  , DefaultLink
  , defaultViewport
  , toSim
  , toSimIn
  , resolveLinks
  , nodeIndex
  ) where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Graph.Types (NodeId(..))
import Data.Tuple (Tuple(..))
import DataViz.Layout.Pattern (phyllotaxis)
import DataViz.Layout.Pattern.Types (Viewport, viewport)
import Data.Nullable (null)
import Hylograph.ForceEngine.Simulation (Link, SimulationNode)
import Hylograph.Graph.JSON (GraphJSON, LinkJSON)

-- | A simulation node carrying the wire format's identity fields.
-- |
-- | This is `SimulationNode` from `Hylograph.ForceEngine.Simulation` — the
-- | type `Sim.setNodes` accepts — which expands to
-- | `{ id :: Int, x, y, vx, vy, fx, fy, key :: String, label :: String }`.
-- |
-- | Note `id` is the simulation's own **integer index**, not the wire
-- | format's id. The string id from the JSON lives in `key`, because `id`
-- | is already taken and typed `Int`. Getting these two confused is easy
-- | and the compiler will not always catch it, so: `key` is what your data
-- | called the node, `id` is where it sits in the array.
-- |
-- | `label` falls back to `key` when the input omits it, so text marks
-- | always have something to render.
-- |
-- | Historical note: `Hylograph.ForceEngine.Types` used to export a
-- | `SimNode` with `index` instead of `id` and no `fx`/`fy`. It had the
-- | better name and the more obvious location, but it was dead code and
-- | could not be fed to `setNodes` at all — this adapter was written
-- | against it by mistake and passed its whole test suite before the
-- | worked example caught it. Removed in hylograph-simulation 0.6.0.
type DefaultNode = SimulationNode (key :: String, label :: String)

-- | A pre-swizzle link, addressed by integer index, carrying the weight
-- | through. Matches what `Sim.setLinks` accepts.
type DefaultLink = Link Int (weight :: Number)

-- | Nodes and links ready for the force engine, plus whatever failed to
-- | resolve.
type SimGraph node link =
  { nodes :: Array node
  , links :: Array link
  , unresolved :: Array LinkJSON
  }

-- | The viewport `toSim` seeds positions into when you have not said
-- | otherwise. Arbitrary but reasonable; the force simulation will move
-- | everything anyway, and what matters is that the nodes do not all start
-- | on top of each other.
defaultViewport :: Viewport
defaultViewport = viewport 800.0 600.0

-- | Convert to simulation nodes and links, seeding positions into
-- | `defaultViewport`.
toSim :: GraphJSON -> SimGraph DefaultNode DefaultLink
toSim = toSimIn defaultViewport

-- | As `toSim`, but seeding initial positions into a viewport you specify.
-- | Prefer this when you know your canvas size — the simulation converges
-- | faster from a spiral scaled to the space it will settle into.
toSimIn :: Viewport -> GraphJSON -> SimGraph DefaultNode DefaultLink
toSimIn vp g =
  { nodes: Array.mapWithIndex mkNode g.nodes
  , links: resolved.links
  , unresolved: resolved.unresolved
  }
  where
  resolved = resolveLinks (map (NodeId <<< _.id) g.nodes) g.links
  seeds = phyllotaxis vp (Array.length g.nodes)
  origin = { x: 0.0, y: 0.0 }

  mkNode i n =
    let
      p = fromMaybe origin (Array.index seeds i)
    in
      { id: i
      , x: p.x
      , y: p.y
      , vx: 0.0
      , vy: 0.0
      , fx: null
      , fy: null
      , key: n.id
      , label: fromMaybe n.id n.label
      }

-- | Resolve string-addressed links to index-addressed ones against an
-- | ordered array of node ids.
-- |
-- | The returned `unresolved` array holds every link naming an id absent
-- | from `ids`. This is the whole point: an unresolved link is a data
-- | problem the caller needs to see, not something to quietly discard.
-- |
-- | Duplicate ids in `ids` resolve to the last occurrence. Detect them
-- | with `Adapters.duplicateNodeIds` before calling if that matters.
-- |
-- | Takes `NodeId` rather than `String` so the node-order array cannot be
-- | confused with any other array of strings — labels, say. `NodeId` is
-- | `hylograph-graph`'s existing newtype, erased at runtime, so this costs
-- | nothing beyond a `map NodeId` at the call site.
resolveLinks
  :: Array NodeId
  -> Array LinkJSON
  -> { links :: Array DefaultLink, unresolved :: Array LinkJSON }
resolveLinks ids links =
  { links: Array.mapMaybe toRaw links
  , unresolved: Array.filter (not <<< resolvable) links
  }
  where
  index = nodeIndex ids
  lookup id = Map.lookup (NodeId id) index
  resolvable l = isJust (lookup l.source) && isJust (lookup l.target)

  toRaw l = ado
    source <- lookup l.source
    target <- lookup l.target
    in { source, target, weight: l.weight }

-- | Position of each id in the array. Later occurrences win.
nodeIndex :: Array NodeId -> Map NodeId Int
nodeIndex ids = Map.fromFoldable (Array.mapWithIndex (\i id -> Tuple id i) ids)
