-- | Hylograph.Graph.JSON
-- |
-- | The canonical JSON wire format for graphs entering Hylograph.
-- |
-- | This module defines one shape — `GraphJSON` — and one bidirectional
-- | codec for it. External producers (a `purs graph` dump, a DuckDB
-- | extension, a CSV converter) target this shape; adapters in
-- | `Hylograph.Graph.JSON.Adapters` and `Hylograph.Graph.JSON.Sim` carry it
-- | inward to the graph and simulation types.
-- |
-- | The format is the D3 `{ nodes, links }` convention. `decodeGraph`
-- | additionally tolerates the common JSON Graph Format divergences (a
-- | top-level `graph` wrapper, `edges` in place of `links`, and `nodes` as
-- | an id-keyed object rather than an array) by normalising them away
-- | before decoding. Encoding always emits the canonical shape.
-- |
-- | ### Getting a graph in
-- |
-- | ```purescript
-- | case parseGraph fileContents of
-- |   Left err -> Console.error err
-- |   Right graph -> renderSomething graph
-- | ```
-- |
-- | That is the whole entry path. `graphCodec` is there when you need to
-- | compose this format into a larger codec, but nothing above requires
-- | knowing what a codec is.
module Hylograph.Graph.JSON
  ( GraphJSON
  , NodeJSON
  , LinkJSON
  , defaultWeight
  , emptyGraph
  , fromParts
  , parseGraph
  , decodeGraph
  , encodeGraph
  , decodeNodes
  , decodeLinks
  , graphCodec
  , nodeCodec
  , linkCodec
  , nodesCodec
  , linksCodec
  , normaliseJson
  , normaliseStructure
  , absorbUnknownKeys
  , nodeFieldNames
  , linkFieldNames
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as J
import Data.Argonaut.Parser as JP
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Codec.Argonaut as CA
import Data.Codec.Argonaut.Record as CAR
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Profunctor (dimap)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object

-- =============================================================================
-- The format
-- =============================================================================

-- | A node. `id` is the only required field.
-- |
-- | `attributes` is an open bag rather than an open row: PureScript cannot
-- | decode into a row variable, so producer-specific fields land here as
-- | `Json` and consumers project out what they need. An absent
-- | `attributes` key decodes to the empty object, and an empty object is
-- | omitted on encode.
type NodeJSON =
  { id :: String
  , label :: Maybe String
  , attributes :: Object Json
  }

-- | A link. `source` and `target` are node ids, not indices — index
-- | resolution happens in `Hylograph.Graph.JSON.Sim.resolveLinks`, which
-- | reports ids it could not resolve rather than dropping them.
-- |
-- | `weight` is a total field rather than a `Maybe`: it may be omitted on
-- | the wire, where it decodes to `defaultWeight`. Every consumer that
-- | does arithmetic on weights wants a `Number`, and an unweighted edge
-- | has an unambiguous identity value, so pushing a `fromMaybe` onto every
-- | call site buys nothing. If you need to distinguish "unspecified" from
-- | "exactly 1.0", record that in `attributes`.
type LinkJSON =
  { source :: String
  , target :: String
  , weight :: Number
  , relation :: Maybe String
  , attributes :: Object Json
  }

-- | The weight an omitted `weight` field decodes to.
defaultWeight :: Number
defaultWeight = 1.0

-- | A whole graph. `directed` defaults to `true` when absent, following
-- | the JSON Graph Format default.
type GraphJSON =
  { nodes :: Array NodeJSON
  , links :: Array LinkJSON
  , directed :: Boolean
  , metadata :: Object Json
  }

-- | The empty graph. Useful as a decode fallback or an accumulator seed.
emptyGraph :: GraphJSON
emptyGraph =
  { nodes: []
  , links: []
  , directed: true
  , metadata: Object.empty
  }

-- =============================================================================
-- Entry points
-- =============================================================================

-- | Parse a graph from JSON text. Errors are plain strings, so nothing
-- | downstream needs to know about `JsonDecodeError`.
parseGraph :: String -> Either String GraphJSON
parseGraph text = JP.jsonParser text >>= decodeGraph

-- | Decode a graph from parsed JSON, tolerating the divergences described
-- | in `normaliseJson`.
-- |
-- | The `String` error is a convenience for the common case, not a loss of
-- | structure: this function is exactly
-- | `CA.decode graphCodec <<< normaliseJson` with the error rendered. Both
-- | halves are exported, so when you need the structured `JsonDecodeError`
-- | — a producer's CI checking *which* field is wrong, say — compose them
-- | yourself:
-- |
-- | ```purescript
-- | CA.decode graphCodec (normaliseJson json) :: Either JsonDecodeError GraphJSON
-- | ```
decodeGraph :: Json -> Either String GraphJSON
decodeGraph json
  | isMultiGraph json = Left multiGraphMessage
  | otherwise =
      lmap CA.printJsonDecodeError (CA.decode graphCodec (normaliseJson json))

-- | JGF's `{ "graphs": [ ... ] }` form carries several graphs in one
-- | document. This format models exactly one, so rather than silently
-- | taking the first — an arbitrary choice that would surface as
-- | inexplicable data loss much later — say plainly what happened.
isMultiGraph :: Json -> Boolean
isMultiGraph json = fromMaybe false do
  obj <- J.toObject json
  _ <- Object.lookup "graphs" obj
  pure (not (Object.member "nodes" obj))

multiGraphMessage :: String
multiGraphMessage =
  "This document uses the JSON Graph Format `graphs` array, which holds more "
    <> "than one graph. This format models a single graph — select the one you "
    <> "want from `graphs` and decode that."

-- | Encode a graph to the canonical shape.
encodeGraph :: GraphJSON -> Json
encodeGraph = CA.encode graphCodec

-- =============================================================================
-- Nodes and links separately
--
-- Not every producer has a whole graph in hand at once. A paginated API, a
-- pair of endpoints, or a query engine returning two result sets all
-- deliver nodes and links independently. `nodesCodec` and `linksCodec` are
-- usable on their own and compose into `graphCodec`; `fromParts`
-- reassembles the pieces.
-- =============================================================================

-- | Decode a JSON array of nodes on its own.
decodeNodes :: Json -> Either String (Array NodeJSON)
decodeNodes = lmap CA.printJsonDecodeError <<< CA.decode nodesCodec

-- | Decode a JSON array of links on its own.
decodeLinks :: Json -> Either String (Array LinkJSON)
decodeLinks = lmap CA.printJsonDecodeError <<< CA.decode linksCodec

-- | Assemble a graph from independently obtained parts.
-- |
-- | Takes a record rather than positional arguments so that `directed`
-- | cannot be silently transposed with anything else.
fromParts
  :: { directed :: Boolean
     , nodes :: Array NodeJSON
     , links :: Array LinkJSON
     }
  -> GraphJSON
fromParts p =
  { nodes: p.nodes
  , links: p.links
  , directed: p.directed
  , metadata: Object.empty
  }

-- =============================================================================
-- Codecs
-- =============================================================================

-- | Bidirectional codec for the canonical shape. Encode and decode agree
-- | by construction, which is what lets an external producer validate its
-- | output against this package rather than against prose.
graphCodec :: CA.JsonCodec GraphJSON
graphCodec = dimap toWire fromWire graphWireCodec
  where
  toWire g =
    { nodes: g.nodes
    , links: if Array.null g.links then Nothing else Just g.links
    , directed: if g.directed then Nothing else Just false
    , metadata: omitEmpty g.metadata
    }

  fromWire w =
    { nodes: w.nodes
    , links: fromMaybe [] w.links
    , directed: fromMaybe true w.directed
    , metadata: orEmpty w.metadata
    }

nodeCodec :: CA.JsonCodec NodeJSON
nodeCodec = dimap toWire fromWire nodeWireCodec
  where
  toWire n = { id: n.id, label: n.label, attributes: omitEmpty n.attributes }
  fromWire w = { id: w.id, label: w.label, attributes: orEmpty w.attributes }

linkCodec :: CA.JsonCodec LinkJSON
linkCodec = dimap toWire fromWire linkWireCodec
  where
  -- Weight is always emitted rather than omitted when it equals the
  -- default: it is a first-class field of the format, and a predictable
  -- output shape is worth more than a few bytes.
  toWire l =
    { source: l.source
    , target: l.target
    , weight: Just l.weight
    , relation: l.relation
    , attributes: omitEmpty l.attributes
    }

  fromWire w =
    { source: w.source
    , target: w.target
    , weight: fromMaybe defaultWeight w.weight
    , relation: w.relation
    , attributes: orEmpty w.attributes
    }

-- -----------------------------------------------------------------------------
-- Wire records
--
-- The public types above use total fields with sensible defaults; these
-- mirror them with `Maybe` so that absent keys decode and default values
-- are omitted on encode. `CAR.optional` treats *absent* as `Nothing` — an
-- explicit `null` is a decode failure, which is the behaviour we want for
-- a contract.
-- -----------------------------------------------------------------------------

type NodeWire =
  { id :: String
  , label :: Maybe String
  , attributes :: Maybe (Object Json)
  }

type LinkWire =
  { source :: String
  , target :: String
  , weight :: Maybe Number
  , relation :: Maybe String
  , attributes :: Maybe (Object Json)
  }

type GraphWire =
  { nodes :: Array NodeJSON
  , links :: Maybe (Array LinkJSON)
  , directed :: Maybe Boolean
  , metadata :: Maybe (Object Json)
  }

nodeWireCodec :: CA.JsonCodec NodeWire
nodeWireCodec = CAR.object "GraphJSON.node"
  { id: CA.string
  , label: CAR.optional CA.string
  -- `CA.jobject` encodes a real JSON object. Note that
  -- `Data.Codec.Argonaut.Common.foreignObject` does NOT — despite the
  -- inviting name it encodes as an array of two-element key/value arrays,
  -- which is not the shape any producer of this format would expect.
  , attributes: CAR.optional CA.jobject
  }

linkWireCodec :: CA.JsonCodec LinkWire
linkWireCodec = CAR.object "GraphJSON.link"
  { source: CA.string
  , target: CA.string
  , weight: CAR.optional CA.number
  , relation: CAR.optional CA.string
  , attributes: CAR.optional CA.jobject
  }

-- | The node array as a standalone codec. Composed into `graphCodec`, and
-- | usable on its own when nodes arrive separately from links.
nodesCodec :: CA.JsonCodec (Array NodeJSON)
nodesCodec = CA.array nodeCodec

-- | The link array as a standalone codec. See `nodesCodec`.
linksCodec :: CA.JsonCodec (Array LinkJSON)
linksCodec = CA.array linkCodec

graphWireCodec :: CA.JsonCodec GraphWire
graphWireCodec = CAR.object "GraphJSON"
  { nodes: nodesCodec
  , links: CAR.optional linksCodec
  , directed: CAR.optional CA.boolean
  , metadata: CAR.optional CA.jobject
  }

-- | The node fields this format recognises. Anything else on a node is
-- | folded into `attributes` by `absorbUnknownKeys`.
nodeFieldNames :: Array String
nodeFieldNames = [ "id", "label", "attributes" ]

-- | The link fields this format recognises. See `nodeFieldNames`.
linkFieldNames :: Array String
linkFieldNames = [ "source", "target", "weight", "relation", "attributes" ]

omitEmpty :: Object Json -> Maybe (Object Json)
omitEmpty o = if Object.isEmpty o then Nothing else Just o

orEmpty :: Maybe (Object Json) -> Object Json
orEmpty = fromMaybe Object.empty

-- =============================================================================
-- Tolerance at the boundary
-- =============================================================================

-- | Normalise the common JSON Graph Format divergences into the canonical
-- | D3 shape. Applied by `decodeGraph`; exposed because it is useful to
-- | see what was accepted, and because a producer can run its own output
-- | through it to check whether it is already canonical.
-- |
-- | Four rewrites, each a no-op when not applicable:
-- |
-- | 1. A top-level `{ "graph": {...} }` wrapper is unwrapped.
-- | 2. `edges` becomes `links`, unless `links` is already present.
-- | 3. `nodes` as an id-keyed object becomes an array, with each key
-- |    injected as the node's `id`. An `id` already present in the value
-- |    wins over the key.
-- | 4. Unrecognised keys on a node or link are folded into that item's
-- |    `attributes` rather than dropped. See `absorbUnknownKeys`.
-- |
-- | Anything else is passed through untouched for the codec to accept or
-- | reject.
normaliseJson :: Json -> Json
normaliseJson = normaliseStructure >>> absorbUnknownKeys

-- | The first three rewrites only — everything `normaliseJson` does apart
-- | from folding unknown keys into `attributes`.
-- |
-- | Separated out because a diagnostic needs to see which keys *would* be
-- | absorbed, which means inspecting the document after the structural
-- | rewrites but before absorption. See `Hylograph.Graph.JSON.Diagnostics`.
normaliseStructure :: Json -> Json
normaliseStructure = unwrapGraph >>> renameEdges >>> arrayifyNodes >>> renameMetadata

-- | Unwrap a JGF `{ "graph": { ... } }` wrapper.
-- |
-- | Guarded on the inner object carrying `nodes`, because two formats use
-- | this key for different things. JGF means the wrapper; networkx's
-- | `node_link_data()` means the graph-level *attribute bag*, and emits it
-- | unconditionally — almost always as `{}`:
-- |
-- | ```json
-- | { "directed": true, "multigraph": false, "graph": {},
-- |   "nodes": [ ... ], "edges": [ ... ] }
-- | ```
-- |
-- | Unwrapping that replaces the whole document with `{}`, and the decode
-- | then fails on a missing `nodes` while the `nodes` array is sitting
-- | right there in the file. Since a genuine JGF wrapper always carries
-- | `nodes`, the guard only ever widens what is accepted: on any document
-- | that decoded before, both versions agree.
unwrapGraph :: Json -> Json
unwrapGraph json = fromMaybe json do
  obj <- J.toObject json
  inner <- Object.lookup "graph" obj
  innerObj <- J.toObject inner
  _ <- Object.lookup "nodes" innerObj
  pure inner

renameEdges :: Json -> Json
renameEdges json = fromMaybe json do
  obj <- J.toObject json
  edges <- Object.lookup "edges" obj
  case Object.lookup "links" obj of
    Just _ -> Nothing
    Nothing -> pure $ J.fromObject $ Object.insert "links" edges $ Object.delete "edges" obj

-- | Fold unrecognised keys on each node and link into that item's
-- | `attributes` object.
-- |
-- | Without this, a record codec silently ignores fields it does not know
-- | about — so `{ "id": "a", "group": 1 }`, far and away the most common
-- | node shape in the wild, would decode to a node with no `group` and no
-- | complaint. Dropping data quietly is the failure mode this package
-- | exists to prevent; absorbing it keeps ingestion lossless and puts
-- | producer-specific fields exactly where the format says such fields
-- | live.
-- |
-- | An explicit `attributes` object wins over an absorbed key of the same
-- | name. Note that this is deliberately not byte-round-tripping: a flat
-- | input re-encodes in nested form. The *value* is preserved, which is
-- | the property that matters.
absorbUnknownKeys :: Json -> Json
absorbUnknownKeys json = fromMaybe json do
  obj <- J.toObject json
  pure $ J.fromObject
    $ overArray "nodes" (absorbInto nodeFieldNames)
    $ overArray "links" (absorbInto linkFieldNames) obj
  where
  overArray key f o = fromMaybe o do
    items <- Object.lookup key o >>= J.toArray
    pure $ Object.insert key (J.fromArray (map f items)) o

  absorbInto known item = fromMaybe item do
    fields <- J.toObject item
    let
      declared = fromMaybe Object.empty (Object.lookup "attributes" fields >>= J.toObject)
      absorbed = Object.filterKeys (\k -> not (Array.elem k known)) fields
      merged = Object.union declared absorbed
    pure $ J.fromObject
      $ (if Object.isEmpty merged then identity else Object.insert "attributes" (J.fromObject merged))
      $ Object.filterKeys (\k -> Array.elem k known && k /= "attributes") fields

-- | JGF calls a node's or edge's custom-data bag `metadata`; this format
-- | calls it `attributes`. Accept theirs as an alias, so a JGF document's
-- | per-item data lands where it belongs rather than being absorbed one
-- | level too deep as `attributes.metadata`.
-- |
-- | If an item declares *both*, `metadata` is left alone — it then shows
-- | up as an unrecognised key in the diagnostics report, which is the
-- | right outcome for a genuinely ambiguous document.
-- |
-- | Per-item only. Graph-level `metadata` means the same thing in both
-- | formats and is already a recognised field.
renameMetadata :: Json -> Json
renameMetadata json = fromMaybe json do
  obj <- J.toObject json
  pure $ J.fromObject
    $ overItems "nodes"
    $ overItems "links" obj
  where
  overItems key o = fromMaybe o do
    items <- Object.lookup key o >>= J.toArray
    pure $ Object.insert key (J.fromArray (map rename items)) o

  rename item = fromMaybe item do
    fields <- J.toObject item
    meta <- Object.lookup "metadata" fields
    case Object.lookup "attributes" fields of
      Just _ -> Nothing
      Nothing -> pure $ J.fromObject
        $ Object.insert "attributes" meta
        $ Object.delete "metadata" fields

arrayifyNodes :: Json -> Json
arrayifyNodes json = fromMaybe json do
  obj <- J.toObject json
  nodes <- Object.lookup "nodes" obj
  keyed <- J.toObject nodes
  let entries = Object.toUnfoldable keyed :: Array (Tuple String Json)
  pure $ J.fromObject $ Object.insert "nodes" (J.fromArray (map withId entries)) obj
  where
  withId (Tuple key value) =
    maybe value (J.fromObject <<< Object.alter (Just <<< fromMaybe (J.fromString key)) "id")
      (J.toObject value)
