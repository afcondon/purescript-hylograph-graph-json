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
-- | an id-keyed object rather than an array) and D3's `value` for `weight`,
-- | by normalising them away before decoding. Encoding always emits the
-- | canonical shape.
-- |
-- | `directed` is three-valued: `true` is `Directed`, `false` is
-- | `Undirected`, and an absent key is `Unstated`, which is what a plain D3
-- | file decodes to. The adapters honour a stated direction and refuse
-- | one they cannot represent; an unstated one is refused by none of them.
-- |
-- | ### Getting a graph in
-- |
-- | ```purescript
-- | case parseGraph fileContents of
-- |   Left failure -> Console.error (printDecodeFailure failure)
-- |   Right graph -> renderSomething graph
-- | ```
-- |
-- | That is the whole entry path. A failure is a `DecodeFailure`, which
-- | says what kind of mistake the document makes and keeps the codec's
-- | path to it; `printDecodeFailure` makes a sentence of it.
module Hylograph.Graph.JSON
  ( GraphJSON
  , NodeJSON
  , LinkJSON
  , Direction(..)
  , printDirection
  , defaultWeight
  , emptyGraph
  , fromParts
  , parseGraph
  , decodeGraph
  , encodeGraph
  , decodeNodes
  , decodeLinks
  , DecodeFailure(..)
  , Explanation(..)
  , Location(..)
  , Endpoint(..)
  , printDecodeFailure
  , printExplanation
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
  , topLevelFieldNames
  , attribute
  , metadataValue
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as J
import Data.Argonaut.Parser as JP
import Data.Array as Array
import Data.Bifunctor (bimap, lmap)
import Data.Codec.Argonaut as CA
import Data.Codec.Argonaut.Record as CAR
import Data.Either (Either(..))
import Data.Generic.Rep (class Generic)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Profunctor (dimap)
import Data.Show.Generic (genericShow)
import Data.String as String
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

-- | A whole graph. `directed` is what the document says about direction,
-- | including saying nothing: see `Direction`.
type GraphJSON =
  { nodes :: Array NodeJSON
  , links :: Array LinkJSON
  , directed :: Direction
  , metadata :: Object Json
  }

-- | What a document says about the direction of its links.
-- |
-- | Three values, not a `Boolean` with a default, because a document that
-- | says nothing has not said "directed": D3's files, `miserables.json`
-- | among them, never carry the key, and their links are as often
-- | undirected as not. Defaulting them either way would have each adapter
-- | act on a claim the document never made.
-- |
-- | - `Directed` is `"directed": true`: links run from `source` to
-- |   `target`.
-- | - `Undirected` is `"directed": false`: a link joins its two ends, and
-- |   its `source`/`target` order means nothing.
-- | - `Unstated` is an absent key. Encoding omits the key again, so the
-- |   three survive a round trip.
-- |
-- | Each adapter in `Hylograph.Graph.JSON.Adapters` documents what it
-- | does with `Unstated`; the rule is that no adapter refuses it, and none
-- | adds a reverse edge for it.
data Direction = Directed | Undirected | Unstated

derive instance Eq Direction
derive instance Ord Direction
derive instance Generic Direction _

instance Show Direction where
  show = genericShow

-- | `"directed"`, `"undirected"`, or `"unstated"`.
printDirection :: Direction -> String
printDirection = case _ of
  Directed -> "directed"
  Undirected -> "undirected"
  Unstated -> "unstated"

-- | The empty graph, saying nothing about direction, as `{"nodes": []}`
-- | decodes. Useful as a decode fallback or an accumulator seed.
emptyGraph :: GraphJSON
emptyGraph =
  { nodes: []
  , links: []
  , directed: Unstated
  , metadata: Object.empty
  }

-- =============================================================================
-- Failures
-- =============================================================================

-- | Why a document is not a graph.
data DecodeFailure
  -- | The text is not JSON. Only from the text entry points
  -- | (`parseGraph`, `Diagnostics.diagnose`); carries the parser's message.
  = NotJson String
  -- | A JSON Graph Format `graphs` array: several graphs in one document,
  -- | where this format models one. Select one and decode that.
  | SeveralGraphs
  -- | `nodes` both at the top level and inside a `graph` object: only one
  -- | can be the graph.
  | NodesInsideAndOutside
  -- | A `graph` wrapper with these keys beside it, which unwrapping would
  -- | discard (`directed` and `metadata` are tolerated when they agree
  -- | with the inside).
  | BesideWrapper (Array String)
  -- | The codec refused the normalised document. `detail` is the codec's
  -- | own error, with its path to the failing value; `explanation` says
  -- | what is wrong in plain terms when the mistake is a common one.
  | Malformed { explanation :: Maybe Explanation, detail :: CA.JsonDecodeError }

derive instance Eq DecodeFailure
derive instance Generic DecodeFailure _

instance Show DecodeFailure where
  show = genericShow

-- | A common producer mistake, recognised after the codec has refused a
-- | document. Recognising one never changes whether a document decodes;
-- | it only says why it did not.
data Explanation
  -- | An optional field written as `null`. Optional fields are absent or
  -- | present, never null.
  = NullField { location :: Location, field :: String }
  -- | A node whose `id` is a JSON number (`written` is the number as it
  -- | appears in the document). Node ids are strings.
  | NumericNodeId { node :: Int, written :: String }
  -- | A node with a `name` and no `id`: the d3 v3 convention.
  | NamedNotIdentified { node :: Int }
  -- | A link endpoint written as an array index, as d3 v3 did. `names`
  -- | is the node at that index, when there is one, so the message can
  -- | say which id to write.
  | IndexAddressedLink
      { link :: Int
      , endpoint :: Endpoint
      , written :: String
      , names :: Maybe { position :: Int, id :: String }
      }
  -- | A link endpoint that is a whole node object: a link d3-force has
  -- | already resolved, serialised back out.
  | ResolvedNodeObject { link :: Int, endpoint :: Endpoint }

derive instance Eq Explanation
derive instance Generic Explanation _

instance Show Explanation where
  show = genericShow

-- | Where in the document a field sits.
data Location
  = TopLevel
  -- | A node by its position in `nodes`, and its id when it has a
  -- | string one.
  | NodeAt { index :: Int, id :: Maybe String }
  -- | A link by its position in `links`.
  | LinkAt Int

derive instance Eq Location
derive instance Generic Location _

instance Show Location where
  show = genericShow

-- | Which end of a link.
data Endpoint = Source | Target

derive instance Eq Endpoint
derive instance Generic Endpoint _

instance Show Endpoint where
  show = genericShow

-- | A failure as a message for a person: what is wrong, and for a
-- | `Malformed` document the codec's path after any explanation.
-- |
-- | `lmap printDecodeFailure (parseGraph text)` is the one-call way to
-- | the `Either String` that 0.1 returned.
printDecodeFailure :: DecodeFailure -> String
printDecodeFailure = case _ of
  NotJson message -> "This is not JSON: " <> message
  SeveralGraphs ->
    "This document uses the JSON Graph Format `graphs` array, which holds more "
      <> "than one graph. This format models a single graph — select the one you "
      <> "want from `graphs` and decode that."
  NodesInsideAndOutside ->
    "This document has `nodes` at the top level and also inside a `graph` "
      <> "object. Only one can be the graph: put everything inside `graph`, "
      <> "or everything at the top level (a `graph` object beside top-level "
      <> "`nodes` is read as graph-level metadata)."
  BesideWrapper stray ->
    "This document wraps its graph in a `graph` object, but also has "
      <> String.joinWith ", " (map (\k -> "`" <> k <> "`") stray)
      <> " beside the wrapper. Only the wrapper's contents are read, so these "
      <> "would be ignored: move them inside `graph`. (`directed` may stay "
      <> "outside when the inside does not contradict it, and `metadata` when "
      <> "it is empty or the same as the inside's.)"
  Malformed { explanation, detail } -> case explanation of
    Nothing -> CA.printJsonDecodeError detail
    Just found -> printExplanation found <> "\n\n  decoder detail: " <> CA.printJsonDecodeError detail

-- | One explanation as a sentence.
printExplanation :: Explanation -> String
printExplanation = case _ of
  NullField { location, field } ->
    describeField location field <> " is null. Optional fields are absent or present, never null: "
      <> "omit the key instead. (A null usually means a producer bug, so it is "
      <> "refused rather than read as absent.)"
  NumericNodeId { node, written } ->
    "Node " <> show node <> " has a numeric id (" <> written <> "). Node ids are strings, so write \""
      <> written <> "\": JSON numbers lose precision above 2^53, strings never do."
  NamedNotIdentified { node } ->
    "Node " <> show node <> " has no `id` but has a `name`. d3 v3 files name "
      <> "nodes by `name` and address links by array index; this format "
      <> "needs an `id` on every node and links that name those ids."
  IndexAddressedLink { link, endpoint, written, names } ->
    "Link " <> show link <> " has a numeric " <> endpointName endpoint <> " (" <> written
      <> "). Links address nodes by id, not by array index as d3 v3 did"
      <> maybe "" (\n -> ": node " <> show n.position <> " has id \"" <> n.id <> "\", so write that") names
      <> "."
  ResolvedNodeObject { link, endpoint } ->
    "Link " <> show link <> "'s " <> endpointName endpoint <> " is an object, not an id. This looks "
      <> "like a link d3-force has already resolved into node objects: write "
      <> "the node's id instead."
  where
  describeField location field = case location of
    TopLevel -> "The top-level `" <> field <> "`"
    NodeAt { index, id } ->
      "Node " <> show index <> maybe "" (\i -> " (id \"" <> i <> "\")") id <> "'s `" <> field <> "`"
    LinkAt index -> "Link " <> show index <> "'s `" <> field <> "`"

endpointName :: Endpoint -> String
endpointName = case _ of
  Source -> "source"
  Target -> "target"

-- =============================================================================
-- Entry points
-- =============================================================================

-- | Parse a graph from JSON text.
-- |
-- | Text that is not JSON at all is `NotJson`; everything else is as
-- | `decodeGraph`.
parseGraph :: String -> Either DecodeFailure GraphJSON
parseGraph text = lmap NotJson (JP.jsonParser text) >>= decodeGraph

-- | Decode a graph from parsed JSON, tolerating the divergences described
-- | in `normaliseJson`.
-- |
-- | Before decoding it refuses two kinds of document that normalisation
-- | cannot read faithfully: a JGF `graphs` array (`SeveralGraphs`), and a
-- | `graph` wrapper that unwrapping would lose something beside
-- | (`NodesInsideAndOutside`, `BesideWrapper`). A document the codec
-- | refuses is `Malformed`, carrying the codec's own `JsonDecodeError`
-- | (with its path) and, for the common producer mistakes, an
-- | `Explanation` of what is wrong and what to write instead.
-- |
-- | Never returns `NotJson`: that is `parseGraph`'s.
decodeGraph :: Json -> Either DecodeFailure GraphJSON
decodeGraph json
  | isMultiGraph json = Left SeveralGraphs
  | otherwise = case wrapperProblem json of
      Just problem -> Left problem
      Nothing ->
        let
          normalised = normaliseJson json
        in
          lmap (malformed (explainGraph normalised)) (CA.decode graphCodec normalised)

malformed :: Maybe Explanation -> CA.JsonDecodeError -> DecodeFailure
malformed explanation detail = Malformed { explanation, detail }

-- | A `graph` wrapper is unwrapped only when the top level has no `nodes`
-- | (see `unwrapGraph`). Unwrapping replaces the document with the
-- | wrapper's contents, so anything beside the wrapper would be silently
-- | discarded. Refuse instead, unless what is beside it is a `directed`
-- | the inside does not contradict (the same value, or none: `unwrapGraph`
-- | then carries it in), or a `metadata` that is empty or the same as the
-- | inside's.
-- |
-- | A document with top-level `nodes` *and* `graph.nodes` is ambiguous:
-- | 0.1.0 silently read the inner one. Refuse that too.
wrapperProblem :: Json -> Maybe DecodeFailure
wrapperProblem json = do
  obj <- J.toObject json
  inner <- Object.lookup "graph" obj >>= J.toObject
  if Object.member "nodes" obj then
    if Object.member "nodes" inner then Just NodesInsideAndOutside else Nothing
  else
    case Array.filter (not <<< tolerated obj inner) (siblings obj) of
      [] -> Nothing
      stray -> Just (BesideWrapper stray)
  where
  siblings obj = Array.sort (Array.filter (_ /= "graph") (Object.keys obj))

  tolerated obj inner key = case key of
    "directed" -> case Object.lookup "directed" inner of
      Nothing -> true
      Just declared -> Object.lookup "directed" obj == Just declared
    "metadata" -> case Object.lookup "metadata" obj of
      Just outer ->
        J.toObject outer == Just Object.empty || Just outer == Object.lookup "metadata" inner
      Nothing -> true
    _ -> false

-- | JGF's `{ "graphs": [ ... ] }` form carries several graphs in one
-- | document. This format models exactly one, so rather than silently
-- | taking the first — an arbitrary choice that would surface as
-- | inexplicable data loss much later — say plainly what happened.
isMultiGraph :: Json -> Boolean
isMultiGraph json = fromMaybe false do
  obj <- J.toObject json
  _ <- Object.lookup "graphs" obj
  pure (not (Object.member "nodes" obj))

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

-- | Decode a JSON array of nodes on its own, with the same per-node
-- | tolerance as `decodeGraph`: JGF's `metadata` read as `attributes`,
-- | and unrecognised keys folded into `attributes`.
decodeNodes :: Json -> Either DecodeFailure (Array NodeJSON)
decodeNodes json =
  let
    normalised = overArray normaliseNode json
  in
    lmap (malformed (explainNodes normalised)) (CA.decode nodesCodec normalised)

-- | Decode a JSON array of links on its own, with the same per-link
-- | tolerance as `decodeGraph`: JGF's `metadata` read as `attributes`,
-- | D3's `value` read as `weight`, and unrecognised keys folded into
-- | `attributes`.
decodeLinks :: Json -> Either DecodeFailure (Array LinkJSON)
decodeLinks json =
  let
    normalised = overArray normaliseLink json
  in
    lmap (malformed (explainLinks [] normalised)) (CA.decode linksCodec normalised)

-- | Assemble a graph from independently obtained parts.
-- |
-- | Takes a record rather than positional arguments so that `directed`
-- | cannot be silently transposed with anything else.
fromParts
  :: { directed :: Direction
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
-- |
-- | `directed` is written as `true` or `false` when it is stated and
-- | omitted when it is `Unstated`, so the three values survive a round
-- | trip.
graphCodec :: CA.JsonCodec GraphJSON
graphCodec = dimap toWire fromWire graphWireCodec
  where
  toWire g =
    { nodes: g.nodes
    , links: if Array.null g.links then Nothing else Just g.links
    , directed: case g.directed of
        Directed -> Just true
        Undirected -> Just false
        Unstated -> Nothing
    , metadata: omitEmpty g.metadata
    }

  fromWire w =
    { nodes: w.nodes
    , links: fromMaybe [] w.links
    , directed: case w.directed of
        Just true -> Directed
        Just false -> Undirected
        Nothing -> Unstated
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

-- | The top-level fields this format recognises. Anything else at the
-- | top level is folded into `metadata` by `absorbUnknownKeys`, as node
-- | and link keys are folded into `attributes`.
topLevelFieldNames :: Array String
topLevelFieldNames = [ "nodes", "links", "directed", "metadata" ]

omitEmpty :: Object Json -> Maybe (Object Json)
omitEmpty o = if Object.isEmpty o then Nothing else Just o

orEmpty :: Maybe (Object Json) -> Object Json
orEmpty = fromMaybe Object.empty

-- =============================================================================
-- Tolerance at the boundary
-- =============================================================================

-- | Normalise the common divergences into the canonical D3 shape.
-- | Applied by `decodeGraph`; exposed because it is useful to see what
-- | was accepted, and because a producer can run its own output through
-- | it to check whether it is already canonical.
-- |
-- | Six rewrites, each a no-op when not applicable:
-- |
-- | 1. A top-level `{ "graph": {...} }` wrapper is unwrapped — but only
-- |    when the top level has no `nodes` of its own. A `directed` beside
-- |    the wrapper is carried inside when the inside has none. When the
-- |    top level does have `nodes` (the
-- |    NetworkX `node_link_data` shape, whose `graph` holds graph
-- |    attributes), the `graph` object's keys are folded into `metadata`
-- |    instead, a declared `metadata` key winning over a folded one of
-- |    the same name: the same rule as absorption into `attributes`.
-- |    `decodeGraph` refuses a wrapper with siblings that unwrapping
-- |    would discard; this function, being total, cannot.
-- | 2. `edges` becomes `links`, unless `links` is already present.
-- | 3. `nodes` as an id-keyed object becomes an array, with each key
-- |    injected as the node's `id`. An `id` already present in the value
-- |    wins over the key.
-- | 4. A node's or link's JGF `metadata` becomes its `attributes`, unless
-- |    it declares both.
-- | 5. A link's numeric `value` (D3's convention) becomes its `weight`,
-- |    unless the link declares a `weight`, which then wins and leaves
-- |    `value` to rewrite 6. A `value` that is not a number is left alone.
-- | 6. Unrecognised keys are kept rather than dropped: on a node or link
-- |    they are folded into that item's `attributes`, at the top level
-- |    into `metadata`. See `absorbUnknownKeys`.
-- |
-- | Anything else is passed through untouched for the codec to accept or
-- | reject.
normaliseJson :: Json -> Json
normaliseJson = normaliseStructure >>> absorbUnknownKeys

-- | Rewrites 1 to 5 — everything `normaliseJson` does apart from folding
-- | unknown keys away.
-- |
-- | Separated out because a diagnostic needs to see which keys *would* be
-- | absorbed, which means inspecting the document after the structural
-- | rewrites but before absorption. See `Hylograph.Graph.JSON.Diagnostics`.
normaliseStructure :: Json -> Json
normaliseStructure =
  unwrapGraph >>> renameEdges >>> arrayifyNodes
    >>> overItems renameMetadata (renameMetadata >>> valueAsWeight)

-- | The per-item rewrites for one node, as `decodeNodes` applies them.
normaliseNode :: Json -> Json
normaliseNode = renameMetadata >>> absorbInto nodeFieldNames

-- | The per-item rewrites for one link, as `decodeLinks` applies them.
normaliseLink :: Json -> Json
normaliseLink = renameMetadata >>> valueAsWeight >>> absorbInto linkFieldNames

-- | Apply one rewrite to every node and another to every link.
overItems :: (Json -> Json) -> (Json -> Json) -> Json -> Json
overItems onNode onLink json = fromMaybe json do
  obj <- J.toObject json
  pure $ J.fromObject
    $ overKey "nodes" onNode
    $ overKey "links" onLink obj
  where
  overKey key f o = fromMaybe o do
    items <- Object.lookup key o
    _ <- J.toArray items
    pure $ Object.insert key (overArray f items) o

-- | Apply a rewrite to every element of a JSON array; anything else is
-- | returned unchanged for the codec to refuse.
overArray :: (Json -> Json) -> Json -> Json
overArray f json = maybe json (J.fromArray <<< map f) (J.toArray json)

-- | See rewrite 1 of `normaliseJson`. When both the top level and the
-- | wrapper have `nodes`, this still unwraps, as 0.1.0 did; `decodeGraph`
-- | refuses that document before it gets here.
-- |
-- | An outer `directed` is carried in when the wrapper has none, so that
-- | `{"directed": false, "graph": {...}}` stays undirected rather than
-- | becoming unstated. When the wrapper has its own, the wrapper's wins;
-- | `decodeGraph` has already refused the two disagreeing.
unwrapGraph :: Json -> Json
unwrapGraph json = fromMaybe json do
  obj <- J.toObject json
  inner <- Object.lookup "graph" obj >>= J.toObject
  pure $
    if Object.member "nodes" obj && not (Object.member "nodes" inner) then
      J.fromObject (foldIntoMetadata inner (Object.delete "graph" obj))
    else
      J.fromObject (carryDirection obj inner)
  where
  carryDirection outer inner = case Object.lookup "directed" outer of
    Just declared | not (Object.member "directed" inner) -> Object.insert "directed" declared inner
    _ -> inner

-- | Merge keys into an object's `metadata`, a declared `metadata` key
-- | winning over a folded one of the same name. A non-object `metadata`
-- | is left alone: the codec refuses it and says so.
foldIntoMetadata :: Object Json -> Object Json -> Object Json
foldIntoMetadata extra obj
  | Object.isEmpty extra = obj
  | otherwise = case Object.lookup "metadata" obj of
      Nothing -> Object.insert "metadata" (J.fromObject extra) obj
      Just declared -> case J.toObject declared of
        Just declaredObject ->
          Object.insert "metadata" (J.fromObject (Object.union declaredObject extra)) obj
        Nothing -> obj

renameEdges :: Json -> Json
renameEdges json = fromMaybe json do
  obj <- J.toObject json
  edges <- Object.lookup "edges" obj
  case Object.lookup "links" obj of
    Just _ -> Nothing
    Nothing -> pure $ J.fromObject $ Object.insert "links" edges $ Object.delete "edges" obj

-- | Fold unrecognised keys away rather than dropping them (rewrite 6):
-- | on each node and link into that item's `attributes`, at the top
-- | level into `metadata`.
-- |
-- | Without this, a record codec silently ignores fields it does not know
-- | about — so `{ "id": "a", "group": 1 }`, far and away the most common
-- | node shape in the wild, would decode to a node with no `group` and no
-- | complaint, and a top-level typo such as `directd` would vanish.
-- | Dropping data quietly is the failure mode this package exists to
-- | prevent; absorbing it keeps ingestion lossless and puts
-- | producer-specific fields exactly where the format says such fields
-- | live. `Hylograph.Graph.JSON.Diagnostics.report` lists what was folded.
-- |
-- | An explicitly declared `attributes` (or `metadata`) entry wins over an
-- | absorbed key of the same name. Note that this is deliberately not
-- | byte-round-tripping: a flat input re-encodes in nested form. The
-- | *value* is preserved, which is the property that matters.
absorbUnknownKeys :: Json -> Json
absorbUnknownKeys =
  overItems (absorbInto nodeFieldNames) (absorbInto linkFieldNames) >>> absorbTopLevel

absorbInto :: Array String -> Json -> Json
absorbInto known item = fromMaybe item do
  fields <- J.toObject item
  let
    declared = fromMaybe Object.empty (Object.lookup "attributes" fields >>= J.toObject)
    absorbed = Object.filterKeys (\k -> not (Array.elem k known)) fields
    merged = Object.union declared absorbed
  pure $ J.fromObject
    $ (if Object.isEmpty merged then identity else Object.insert "attributes" (J.fromObject merged))
    $ Object.filterKeys (\k -> Array.elem k known && k /= "attributes") fields

absorbTopLevel :: Json -> Json
absorbTopLevel json = fromMaybe json do
  obj <- J.toObject json
  let
    unknown = Object.filterKeys (\k -> not (Array.elem k topLevelFieldNames)) obj
    known = Object.filterKeys (\k -> Array.elem k topLevelFieldNames) obj
    -- A non-object `metadata` cannot take them; leave the document as it
    -- is for the codec to refuse.
    metadataTakesThem = maybe true (isJust <<< J.toObject) (Object.lookup "metadata" obj)
  if Object.isEmpty unknown || not metadataTakesThem then Nothing
  else pure (J.fromObject (foldIntoMetadata unknown known))

-- | JGF calls a node's or edge's custom-data bag `metadata`; this format
-- | calls it `attributes`. Accept theirs as an alias, so a JGF document's
-- | per-item data lands where it belongs rather than being absorbed one
-- | level too deep as `attributes.metadata`.
-- |
-- | If an item declares *both*, `metadata` is left alone — it is then
-- | absorbed like any unrecognised key and named in the diagnostics
-- | report, which is the right outcome for a genuinely ambiguous document.
-- |
-- | Per-item only. Graph-level `metadata` means the same thing in both
-- | formats and is already a recognised field.
renameMetadata :: Json -> Json
renameMetadata item = fromMaybe item do
  fields <- J.toObject item
  meta <- Object.lookup "metadata" fields
  case Object.lookup "attributes" fields of
    Just _ -> Nothing
    Nothing -> pure $ J.fromObject
      $ Object.insert "attributes" meta
      $ Object.delete "metadata" fields

-- | D3's examples, `miserables.json` first among them, carry a link's
-- | strength as `value`. Read a numeric `value` as `weight` when the link
-- | has no `weight` of its own (rewrite 5 of `normaliseJson`). A link that
-- | declares both keeps its `weight`, and its `value` is absorbed into
-- | `attributes` like any other key. A non-numeric `value` is not a
-- | weight and is left to be absorbed.
valueAsWeight :: Json -> Json
valueAsWeight item = fromMaybe item do
  fields <- J.toObject item
  if Object.member "weight" fields then Nothing
  else do
    value <- Object.lookup "value" fields
    _ <- J.toNumber value
    pure $ J.fromObject
      $ Object.insert "weight" value
      $ Object.delete "value" fields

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

-- =============================================================================
-- Reading attributes
-- =============================================================================

-- | Read one entry of a node's or link's `attributes` with a codec.
-- |
-- | Absent is `Right Nothing`; present but not decodable by the codec is
-- | a `Left` naming the key. An explicit `null` is present, so it is a
-- | `Left` for any codec that does not accept `null`.
-- |
-- | ```purescript
-- | group <- attribute CA.int "group" node   -- Either String (Maybe Int)
-- | ```
attribute
  :: forall a r
   . CA.JsonCodec a
  -> String
  -> { attributes :: Object Json | r }
  -> Either String (Maybe a)
attribute codec key item = entry "attribute" codec key item.attributes

-- | `attribute` for the graph-level `metadata` bag.
metadataValue
  :: forall a r
   . CA.JsonCodec a
  -> String
  -> { metadata :: Object Json | r }
  -> Either String (Maybe a)
metadataValue codec key graph = entry "metadata" codec key graph.metadata

entry :: forall a. String -> CA.JsonCodec a -> String -> Object Json -> Either String (Maybe a)
entry bag codec key object = case Object.lookup key object of
  Nothing -> Right Nothing
  Just value ->
    bimap (\err -> bag <> " `" <> key <> "`: " <> CA.printJsonDecodeError err) Just
      (CA.decode codec value)

-- =============================================================================
-- Explaining failures
--
-- The record codecs say "Expected value of type 'String'" for a numeric id
-- and the same again for `null`, which tells a producer where but not why.
-- These look at the document only after the codec has already failed, so
-- they change the failure's explanation and never whether a document
-- decodes.
-- =============================================================================

explainGraph :: Json -> Maybe Explanation
explainGraph json = do
  obj <- J.toObject json
  case Array.findMap (nullTopLevel obj) topLevelFieldNames of
    Just found -> Just found
    Nothing -> do
      let
        nodes = fromMaybe J.jsonNull (Object.lookup "nodes" obj)
        links = fromMaybe J.jsonNull (Object.lookup "links" obj)
        knownIds = fromMaybe [] do
          items <- J.toArray nodes
          pure (map (\item -> J.toObject item >>= Object.lookup "id" >>= J.toString) items)
      case explainNodes nodes of
        Just found -> Just found
        Nothing -> explainLinks knownIds links
  where
  nullTopLevel obj key = do
    value <- Object.lookup key obj
    if J.isNull value then Just (NullField { location: TopLevel, field: key }) else Nothing

explainNodes :: Json -> Maybe Explanation
explainNodes json = do
  items <- J.toArray json
  Array.findMap identity (Array.mapWithIndex explainNode items)
  where
  explainNode index item = do
    fields <- J.toObject item
    case Object.lookup "id" fields of
      -- After normalisation an absorbed `name` sits in `attributes`.
      Nothing ->
        if hasName fields then Just (NamedNotIdentified { node: index }) else Nothing
      Just id
        | J.isNull id -> Just (NullField { location: NodeAt { index, id: Nothing }, field: "id" })
        | isJust (J.toNumber id) -> Just (NumericNodeId { node: index, written: J.stringify id })
        | otherwise -> nullField (NodeAt { index, id: J.toString id }) fields [ "label" ]

  hasName fields =
    Object.member "name" fields
      || maybe false (Object.member "name") (Object.lookup "attributes" fields >>= J.toObject)

explainLinks :: Array (Maybe String) -> Json -> Maybe Explanation
explainLinks knownIds json = do
  items <- J.toArray json
  Array.findMap identity (Array.mapWithIndex explainLink items)
  where
  explainLink index item = do
    fields <- J.toObject item
    case Array.findMap (endpoint index fields) [ Source, Target ] of
      Just found -> Just found
      Nothing -> nullField (LinkAt index) fields [ "weight", "relation" ]

  endpoint index fields end = do
    value <- Object.lookup (endpointName end) fields
    if J.isNull value then Just (NullField { location: LinkAt index, field: endpointName end })
    else case J.toNumber value of
      Just number -> Just $ IndexAddressedLink
        { link: index
        , endpoint: end
        , written: J.stringify value
        , names: indexedId number
        }
      Nothing -> case J.toObject value of
        Just _ -> Just (ResolvedNodeObject { link: index, endpoint: end })
        Nothing -> Nothing

  indexedId number = do
    position <- Int.fromNumber number
    id <- join (Array.index knownIds position)
    pure { position, id }

nullField :: Location -> Object Json -> Array String -> Maybe Explanation
nullField location fields = Array.findMap \key -> do
  value <- Object.lookup key fields
  if J.isNull value then Just (NullField { location, field: key }) else Nothing
