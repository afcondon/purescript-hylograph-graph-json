-- | Hylograph.Graph.JSON.Sim
-- |
-- | Adapter from the wire format onto the force-simulation types in
-- | `hylograph-simulation`. This is the adapter that earns its keep.
-- |
-- | Two things every consumer of a node/link JSON has had to reinvent, and
-- | which this module does once:
-- |
-- | **Id-to-index resolution.** `Link Int` addresses nodes by `Int` index,
-- | but every sane wire format addresses them by string id. Getting the
-- | mapping wrong does not raise an error — links silently vanish or point
-- | at the wrong nodes. `resolveLinks` returns the links it could not
-- | resolve rather than dropping them on the floor.
-- |
-- | **Initial positions.** D3's simulation seeds unpositioned nodes on a
-- | phyllotaxis spiral, but only for nodes whose `x`/`y` are absent or
-- | `NaN`. `SimNode` is a closed record, so we cannot omit them — and
-- | seeding every node at the origin makes the first tick degenerate
-- | (coincident nodes, unbounded repulsion). So we lay the nodes out on a
-- | phyllotaxis spiral ourselves, via `phyllotaxis` from
-- | `hylograph-layout`. It is not D3's spiral exactly: D3's has a fixed
-- | 10px step and is centred on the origin, this one is scaled to fill a
-- | viewport and, for `toSim`/`toSimIn`, centred on the viewport's centre.
-- | When your centre force sits at the origin, as in D3's own examples,
-- | use `toSimAround`.
-- |
-- | **Your own node and link records.** `toSim` builds `DefaultNode` and
-- | `DefaultLink`, which keep only the id, label and weight. When you need
-- | a node's `group` or a link's own attributes to survive into the simulation,
-- | use `toSimWith` and build the records yourself from the whole
-- | `NodeJSON`/`LinkJSON`.
-- |
-- | **Direction.** Irrelevant to a force layout, so not consulted: links
-- | keep the `source` and `target` they were written with, and a
-- | `"directed": false` document is not doubled as it is by
-- | `Adapters.toWeightedDigraph`. `Directed`, `Undirected` and `Unstated`
-- | all give the same simulation.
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
-- | declared; if `sim.duplicates` is, it declared some node twice. Check
-- | both; do not ignore them.
module Hylograph.Graph.JSON.Sim
  ( SimGraph
  , DefaultNode
  , DefaultLink
  , Seeding(..)
  , NodeSeed
  , ResolvedLink
  , SimBuilders
  , defaultViewport
  , toSim
  , toSimIn
  , toSimAround
  , toSimWith
  , defaultNode
  , defaultLink
  , seedPositions
  , resolveLinks
  , resolveLinksWith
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
import DataViz.Layout.Pattern.Types (Viewport, usableArea, viewport)
import Data.Nullable (null)
import Hylograph.ForceEngine.Simulation (Link, SimulationNode)
import Hylograph.Graph.JSON (GraphJSON, LinkJSON, NodeJSON)
import Hylograph.Graph.JSON.Adapters (duplicateNodeIds)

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

-- | Nodes and links ready for the force engine, plus the two things that
-- | would silently corrupt them.
-- |
-- | `unresolved` holds every link naming a node id that was never
-- | declared; the builder was not called for these. `duplicates` holds
-- | every node id declared more than once, sorted: each occurrence is
-- | still a node in `nodes`, but links resolve to the *last* one, so the
-- | earlier ones are drawn unlinked.
type SimGraph node link =
  { nodes :: Array node
  , links :: Array link
  , unresolved :: Array LinkJSON
  , duplicates :: Array String
  }

-- | The viewport `toSim` seeds positions into when you have not said
-- | otherwise. Arbitrary but reasonable; the force simulation will move
-- | everything anyway, and what matters is that the nodes do not all start
-- | on top of each other.
defaultViewport :: Viewport
defaultViewport = viewport 800.0 600.0

-- | Where the initial phyllotaxis spiral goes. A closed choice, so a
-- | type rather than a flag.
-- |
-- | Both spirals are scaled to fit the viewport (less its padding).
data Seeding
  -- | Centred on the viewport's centre, `(width / 2, height / 2)`: for a
  -- | simulation whose centre force sits there. What `toSim` and
  -- | `toSimIn` do.
  = CentredIn Viewport
  -- | Centred on the origin, `(0, 0)`, as D3 seeds: for a simulation whose
  -- | centre force sits at the origin, with an SVG `viewBox` centred on
  -- | it. What `toSimAround` does.
  | CentredOnOrigin Viewport

-- | Everything known about one node when its simulation record is built:
-- | its position in the array (which becomes the simulation's `id`), its
-- | seed position, and the whole decoded node, attributes included.
type NodeSeed = { index :: Int, x :: Number, y :: Number, node :: NodeJSON }

-- | A link whose endpoints resolved: the node indices it joins, and the
-- | whole decoded link, attributes included.
type ResolvedLink = { source :: Int, target :: Int, link :: LinkJSON }

-- | How `toSimWith` places nodes and builds each record.
type SimBuilders node link =
  { seeding :: Seeding
  , node :: NodeSeed -> node
  , link :: ResolvedLink -> link
  }

-- | Convert to simulation nodes and links, seeding positions into
-- | `defaultViewport`, centred on its centre.
toSim :: GraphJSON -> SimGraph DefaultNode DefaultLink
toSim = toSimIn defaultViewport

-- | As `toSim`, but seeding initial positions into a viewport you specify,
-- | centred on its centre. Prefer this when you know your canvas size —
-- | the simulation converges faster from a spiral scaled to the space it
-- | will settle into.
toSimIn :: Viewport -> GraphJSON -> SimGraph DefaultNode DefaultLink
toSimIn vp = toSimWith { seeding: CentredIn vp, node: defaultNode, link: defaultLink }

-- | As `toSimIn`, but with the spiral centred on the origin, as D3 seeds
-- | it. Use this when your centre force is at `(0, 0)`.
toSimAround :: Viewport -> GraphJSON -> SimGraph DefaultNode DefaultLink
toSimAround vp = toSimWith { seeding: CentredOnOrigin vp, node: defaultNode, link: defaultLink }

-- | The general form: you build each node and link record from the whole
-- | decoded item, so attributes survive into the simulation.
-- |
-- | `defaultNode` and `defaultLink` are the builders `toSim` uses; extend
-- | their output rather than writing the simulation fields out by hand:
-- |
-- | ```purescript
-- | toSimWith
-- |   { seeding: CentredIn (viewport 900.0 600.0)
-- |   , node: \seed -> Record.merge (defaultNode seed)
-- |       { group: attribute CA.int "group" seed.node }       -- Either String (Maybe Int)
-- |   , link: \resolved -> Record.merge (defaultLink resolved)
-- |       { kind: attribute CA.string "kind" resolved.link }   -- Either String (Maybe String)
-- |   }
-- |   graph
-- | ```
-- |
-- | Links whose endpoints do not resolve are returned in `unresolved`, as
-- | `LinkJSON`, and the builder is not called for them. Ids declared more
-- | than once are returned in `duplicates`.
toSimWith :: forall node link. SimBuilders node link -> GraphJSON -> SimGraph node link
toSimWith builders g =
  { nodes: Array.mapWithIndex mkNode g.nodes
  , links: resolved.links
  , unresolved: resolved.unresolved
  , duplicates: duplicateNodeIds g
  }
  where
  resolved = resolveLinksWith builders.link (map (NodeId <<< _.id) g.nodes) g.links
  seeds = seedPositions builders.seeding (Array.length g.nodes)
  origin = { x: 0.0, y: 0.0 }

  mkNode index node =
    let
      p = fromMaybe origin (Array.index seeds index)
    in
      builders.node { index, x: p.x, y: p.y, node }

-- | The node record `toSim` builds: the simulation's own fields, with the
-- | wire id in `key` and the label falling back to the id.
defaultNode :: NodeSeed -> DefaultNode
defaultNode seed =
  { id: seed.index
  , x: seed.x
  , y: seed.y
  , vx: 0.0
  , vy: 0.0
  , fx: null
  , fy: null
  , key: seed.node.id
  , label: fromMaybe seed.node.id seed.node.label
  }

-- | The link record `toSim` builds: the endpoint indices and the weight.
defaultLink :: ResolvedLink -> DefaultLink
defaultLink resolved =
  { source: resolved.source
  , target: resolved.target
  , weight: resolved.link.weight
  }

-- | The seed positions for `n` nodes, in node order.
seedPositions :: Seeding -> Int -> Array { x :: Number, y :: Number }
seedPositions seeding n = case seeding of
  CentredIn vp -> phyllotaxis vp n
  CentredOnOrigin vp ->
    let
      area = usableArea vp
      centreX = area.x + area.width / 2.0
      centreY = area.y + area.height / 2.0
    in
      map (\p -> { x: p.x - centreX, y: p.y - centreY }) (phyllotaxis vp n)

-- | Resolve string-addressed links to index-addressed ones against an
-- | ordered array of node ids.
-- |
-- | The returned `unresolved` array holds every link naming an id absent
-- | from `ids`. This is the whole point: an unresolved link is a data
-- | problem the caller needs to see, not something to quietly discard.
-- |
-- | Duplicate ids in `ids` resolve to the last occurrence. `toSim` and
-- | `toSimWith` report them in `duplicates`; called directly, detect them
-- | with `Adapters.duplicateNodeIds` if that matters.
-- |
-- | Takes `NodeId` rather than `String` so the node-order array cannot be
-- | confused with any other array of strings — labels, say. `NodeId` is
-- | `hylograph-graph`'s existing newtype, erased at runtime, so this costs
-- | nothing beyond a `map NodeId` at the call site.
resolveLinks
  :: Array NodeId
  -> Array LinkJSON
  -> { links :: Array DefaultLink, unresolved :: Array LinkJSON }
resolveLinks = resolveLinksWith defaultLink

-- | As `resolveLinks`, building each resolved link with your own function
-- | so that its attributes can survive.
resolveLinksWith
  :: forall link
   . (ResolvedLink -> link)
  -> Array NodeId
  -> Array LinkJSON
  -> { links :: Array link, unresolved :: Array LinkJSON }
resolveLinksWith build ids links =
  { links: Array.mapMaybe toResolved links
  , unresolved: Array.filter (not <<< resolvable) links
  }
  where
  index = nodeIndex ids
  lookup id = Map.lookup (NodeId id) index
  resolvable l = isJust (lookup l.source) && isJust (lookup l.target)

  toResolved link = ado
    source <- lookup link.source
    target <- lookup link.target
    in build { source, target, link }

-- | Position of each id in the array. Later occurrences win.
nodeIndex :: Array NodeId -> Map NodeId Int
nodeIndex ids = Map.fromFoldable (Array.mapWithIndex (\i id -> Tuple id i) ids)
