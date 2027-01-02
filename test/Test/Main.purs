-- | Tests for the graph JSON ingestion contract.
-- |
-- | The committed example files under `examples/` are part of the contract
-- | — an external producer diffs its output against them — so they are
-- | exercised here rather than being decorative.
module Test.Main where

import Prelude

import Data.Argonaut.Core as J
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Codec.Argonaut as CA
import Data.Either (Either(..), isLeft, isRight)
import Data.Foldable (for_)
import Data.Graph.Types (NodeId(..))
import Data.Graph.Types as GT
import Data.Graph.Weighted as WG
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Set as Set
import Data.String as String
import Data.String.Pattern (Pattern(..))
import DataViz.Layout.Pattern.Types (viewport)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Foreign.Object as Object
import Data.Graph.Weighted.DAG (DAGError(..))
import Hylograph.Graph.JSON (DecodeFailure(..), Direction(..), Endpoint(..), Explanation(..), GraphJSON, Location(..), attribute, decodeGraph, decodeLinks, decodeNodes, defaultWeight, encodeGraph, fromParts, metadataValue, parseGraph, printDecodeFailure, printDirection)
import Hylograph.Graph.JSON.Adapters (DirectionRefusal(..), GraphRefusal(..), danglingLinks, directedGraph, duplicateNodeIds, fromDirectedGraph, isolatedNodes, printDAGError, printDirectionRefusal, printGraphRefusal, toDAG, toGraph, toSimpleGraph, toWeightedDigraph)
import Hylograph.Graph.JSON.Diagnostics (CheckFailure(..), Collection(..), Placement(..), decodeGraphChecked, diagnose, fieldHints, hasProblems, parseGraphChecked, printCheckFailure, printFieldHint, printProblems, report, unrecognisedKeys, validate)
import Hylograph.Graph.JSON.Read (CsvFailure(..), SankeyMaticFailure(..), fromCsv, fromJson, fromSankeyMatic, printCsvFailure, printSankeyMaticFailure)
import Hylograph.Graph.JSON.Sim (Seeding(..), defaultLink, defaultNode, resolveLinks, resolveLinksWith, toSim, toSimAround, toSimIn, toSimWith)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)
import Data.Tuple.Nested ((/\))
import Test.Assert (assertEqual, assertTrue')

main :: Effect Unit
main = do
  canonical <- loadGraph "examples/example-graph.json"
  jgf <- loadGraph "examples/example-graph-jgf.json"
  extra <- loadGraph "examples/example-graph-extra-fields.json"

  testRoundTrip canonical
  testAttributesAreObjects canonical
  testDefaults canonical
  testWeightDefault jgf
  testSeparableCodecs canonical
  testJgfTolerance canonical jgf
  testUnknownKeysAbsorbed extra
  testLinkResolution canonical
  testValidation
  testAdapters canonical
  testSim canonical
  testDiagnostics
  testGraphKey
  testErrorMessages
  testFieldHints
  testRead
  testSankeyMatic
  testTopLevelKeys
  testValidate
  testDiagnose
  testSimWith canonical
  testSimAround canonical
  testSimpleGraph canonical
  testAttributeAccessors canonical
  testValueAsWeight
  testDirection canonical
  testSimDuplicates canonical
  testReportCarriesGraph
  testStructuredFailures
  testItemDecodersAbsorb
  testUnstatedDirection canonical

  log "All tests passed."

-- =============================================================================
-- Helpers
-- =============================================================================

loadGraph :: String -> Effect GraphJSON
loadGraph path = do
  text <- readTextFile UTF8 path
  case parseGraph text of
    Left err -> throw $ path <> " failed to parse: " <> printDecodeFailure err
    Right g -> pure g

ids :: GraphJSON -> Array String
ids g = Array.sort (map _.id g.nodes)

-- =============================================================================
-- The codec
-- =============================================================================

-- | The property that makes a codec worth having over two hand-written
-- | functions: encode and decode agree.
testRoundTrip :: GraphJSON -> Effect Unit
testRoundTrip g = do
  -- `Json` has no `Show`, so this compares by `Eq` and reports by
  -- stringifying rather than going through `assertEqual`.
  case decodeGraph (encodeGraph g) of
    Left err -> throw $ "round-trip failed to decode: " <> printDecodeFailure err
    Right g' ->
      assertTrue'
        ( "round-trip changed the value:\n  before: "
            <> J.stringify (encodeGraph g)
            <> "\n  after:  "
            <> J.stringify (encodeGraph g')
        )
        (g' == g)
  log "round-trip: ok"

-- | Guards against reaching for `Data.Codec.Argonaut.Common.foreignObject`,
-- | which despite the name encodes an `Object` as an array of two-element
-- | key/value arrays. Attributes must be real JSON objects or no external
-- | producer will recognise their own output.
testAttributesAreObjects :: GraphJSON -> Effect Unit
testAttributesAreObjects g = do
  let
    encoded = encodeGraph g
    nodeAttrs = do
      obj <- J.toObject encoded
      nodes <- Object.lookup "nodes" obj >>= J.toArray
      first <- Array.find (\n -> maybe false (Object.member "attributes") (J.toObject n)) nodes
      J.toObject first >>= Object.lookup "attributes"
  case nodeAttrs of
    Nothing -> throw "expected at least one node with attributes in the example"
    Just attrs -> do
      assertTrue' "attributes must encode as a JSON object" (isJust (J.toObject attrs))
      assertTrue' "attributes must not encode as an array" (not (isJust (J.toArray attrs)))
  log "attributes encode as JSON objects: ok"

-- | Absent optional fields take their documented defaults, and defaults
-- | are omitted again on encode rather than being written back out.
testDefaults :: GraphJSON -> Effect Unit
testDefaults g = do
  -- The canonical example says `"directed": true`; an absent key is
  -- `Unstated`, tested in testUnstatedDirection.
  assertEqual { actual: g.directed, expected: Directed }
  -- `orphan` declares no attributes; it should decode to the empty object,
  -- not fail and not become `null`.
  case Array.find (\n -> n.id == "orphan") g.nodes of
    Nothing -> throw "example is missing the `orphan` node"
    Just n -> do
      assertTrue' "absent attributes decode to empty" (Object.isEmpty n.attributes)
      assertEqual { actual: n.label, expected: Just "Unreferenced.Module" }
  log "defaults: ok"

-- | An omitted `weight` decodes to `defaultWeight` rather than to a
-- | `Maybe` the caller has to unwrap. Exercised through the JGF example,
-- | whose links carry no weight — the canonical example carries weights on
-- | every link because that is what encoding emits.
testWeightDefault :: GraphJSON -> Effect Unit
testWeightDefault jgf = do
  assertTrue' "the JGF example should have links" (not (Array.null jgf.links))
  case Array.find (\l -> l.source == "arrays") jgf.links of
    Nothing -> throw "JGF example is missing the arrays -> prelude link"
    Just l -> assertEqual { actual: l.weight, expected: defaultWeight }
  -- The JGF example is "the same graph" as the canonical one, so its 2.5
  -- weight sits on the edge itself (0.1.0 put it in `metadata`, where it
  -- was kept but not read, and the weight silently defaulted).
  case Array.find (\l -> l.source == "graph" && l.target == "arrays") jgf.links of
    Nothing -> throw "JGF example is missing the graph -> arrays link"
    Just l -> assertEqual { actual: l.weight, expected: 2.5 }
  log "weight default: ok"

-- | Nodes and links decode independently and reassemble into the same
-- | graph the combined document produces. This is the path a producer
-- | takes when it delivers two result sets, or paginates, or exposes
-- | separate endpoints.
testSeparableCodecs :: GraphJSON -> Effect Unit
testSeparableCodecs g = do
  let
    encoded = encodeGraph g
    parts = do
      obj <- J.toObject encoded
      pure { nodes: Object.lookup "nodes" obj, links: Object.lookup "links" obj }
  case parts of
    Nothing -> throw "encoded graph was not an object"
    Just p -> case p.nodes, p.links of
      Just nodesJson, Just linksJson -> do
        case decodeNodes nodesJson, decodeLinks linksJson of
          Left err, _ -> throw $ "decodeNodes failed: " <> printDecodeFailure err
          _, Left err -> throw $ "decodeLinks failed: " <> printDecodeFailure err
          Right nodes, Right links -> do
            let rebuilt = fromParts { directed: g.directed, nodes, links }
            assertTrue' "parts reassemble into the original graph"
              (rebuilt == g { metadata = rebuilt.metadata })
            assertEqual
              { actual: Array.length rebuilt.nodes
              , expected: Array.length g.nodes
              }
      _, _ -> throw "encoded graph is missing nodes or links"
  log "separable codecs: ok"

-- | Unrecognised per-item keys are folded into `attributes` rather than
-- | silently dropped by the record codec.
-- |
-- | This is the most common real-world shape — `{ "id": "a", "group": 1 }`
-- | — and it is also what makes a foreign document such as a ShapedSteer
-- | `DAG.JSON` dump survive ingestion with its payload intact rather than
-- | arriving as bare ids.
testUnknownKeysAbsorbed :: GraphJSON -> Effect Unit
testUnknownKeysAbsorbed g = do
  case Array.find (\n -> n.id == "a") g.nodes of
    Nothing -> throw "extra-fields example is missing node `a`"
    Just n -> do
      assertTrue' "flat `group` is absorbed into attributes"
        (isJust (Object.lookup "group" n.attributes))
      assertTrue' "flat `size` is absorbed into attributes"
        (isJust (Object.lookup "size" n.attributes))
  -- A declared `attributes` object is preserved alongside absorbed keys.
  case Array.find (\n -> n.id == "b") g.nodes of
    Nothing -> throw "extra-fields example is missing node `b`"
    Just n -> do
      assertTrue' "declared attributes survive"
        (isJust (Object.lookup "note" n.attributes))
      assertTrue' "absorbed keys join declared ones"
        (isJust (Object.lookup "group" n.attributes))
  -- Nested payloads are carried through whole.
  case Array.find (\n -> n.id == "c") g.nodes of
    Nothing -> throw "extra-fields example is missing node `c`"
    Just n -> assertTrue' "nested `meta` object is absorbed intact"
      (isJust (Object.lookup "meta" n.attributes))
  -- Links absorb too, and a known field is still parsed as itself.
  case Array.find (\l -> l.source == "b") g.links of
    Nothing -> throw "extra-fields example is missing the b -> c link"
    Just l -> do
      assertEqual { actual: l.weight, expected: 3.0 }
      assertTrue' "link `kind` is absorbed into attributes"
        (isJust (Object.lookup "kind" l.attributes))
  log "unknown keys absorbed: ok"

-- | The JGF-shaped file carries the same graph as the canonical one:
-- | `graph` wrapper unwrapped, `edges` accepted as `links`, id-keyed
-- | `nodes` object flattened to an array with ids injected.
-- |
-- | Compared on sorted ids rather than on the whole record, because an
-- | id-keyed object has no guaranteed ordering — see the note in the
-- | README about node order determining simulation indices.
testJgfTolerance :: GraphJSON -> GraphJSON -> Effect Unit
testJgfTolerance canonical jgf = do
  assertEqual { actual: ids jgf, expected: ids canonical }
  assertEqual
    { actual: Array.length jgf.links, expected: Array.length canonical.links }
  assertEqual { actual: jgf.directed, expected: canonical.directed }
  assertTrue' "JGF node labels survive normalisation"
    (Array.all (\n -> isJust n.label) jgf.nodes)
  -- Per-item `metadata` is JGF's name for what this format calls
  -- `attributes`. Aliasing it means a spec-shaped document has *no*
  -- unrecognised keys — if this ever regresses, the payload would still
  -- survive but nested a level too deep as `attributes.metadata`.
  assertTrue' "spec-shaped JGF `metadata` lands in attributes"
    (Array.any (\n -> Object.member "layer" n.attributes) jgf.nodes)
  -- "The same graph" means the same links, weights included.
  let linkKey l = l.source <> ">" <> l.target <> "@" <> show l.weight
  assertEqual
    { actual: Array.sort (map linkKey jgf.links)
    , expected: Array.sort (map linkKey canonical.links)
    }
  log "JGF tolerance: ok"

-- =============================================================================
-- Resolution and validation
-- =============================================================================

-- | Id-to-index resolution, and the thing that distinguishes this from
-- | every hand-rolled version: unresolved links are reported, not dropped.
testLinkResolution :: GraphJSON -> Effect Unit
testLinkResolution g = do
  let resolved = resolveLinks (map (NodeId <<< _.id) g.nodes) g.links
  assertEqual
    { actual: Array.length resolved.links, expected: Array.length g.links }
  assertEqual { actual: Array.length resolved.unresolved, expected: 0 }

  -- Every index must be addressable in the node array.
  let n = Array.length g.nodes
  assertTrue' "every resolved index is in range"
    (Array.all (\l -> l.source >= 0 && l.source < n && l.target >= 0 && l.target < n)
      resolved.links)

  -- A link naming an undeclared node is surfaced, not silently discarded.
  let
    bad =
      { source: "graph"
      , target: "does-not-exist"
      , weight: defaultWeight
      , relation: Nothing
      , attributes: Object.empty
      }
    withBad = resolveLinks (map (NodeId <<< _.id) g.nodes) (Array.snoc g.links bad)
  assertEqual { actual: Array.length withBad.unresolved, expected: 1 }
  assertEqual
    { actual: Array.length withBad.links, expected: Array.length g.links }
  log "link resolution: ok"

testValidation :: Effect Unit
testValidation = do
  let
    node id = { id, label: Nothing, attributes: Object.empty }
    link source target =
      { source, target, weight: defaultWeight, relation: Nothing, attributes: Object.empty }
    g =
      { nodes: [ node "a", node "b", node "a" ]
      , links: [ link "a" "b", link "a" "ghost" ]
      , directed: Directed
      , metadata: Object.empty
      }
  assertEqual { actual: duplicateNodeIds g, expected: [ "a" ] }
  assertEqual { actual: map _.target (danglingLinks g), expected: [ "ghost" ] }
  log "validation: ok"

-- | The diagnostics report is what makes the format's tolerance visible.
-- | Absorbing unknown keys prevents silent data *loss* but introduces
-- | silent *typos* — `wieght` lands in attributes while the weight takes
-- | its default — so the report must surface absorbed keys, and
-- | `hasProblems` must stay narrow enough that a legitimate extension does
-- | not fail a build.
testDiagnostics :: Effect Unit
testDiagnostics = do
  let
    doc =
      """{ "nodes": [ {"id":"a"}, {"id":"b"}, {"id":"a"}, {"id":"lonely"} ]
         , "links": [ {"source":"a","target":"b","wieght":5.0}
                    , {"source":"a","target":"ghost"}
                    , {"source":"b","target":"b"} ] }"""
  case diagnose doc of
    Left err -> throw $ "diagnostics fixture failed to decode: " <> printDecodeFailure err
    Right r -> do
      assertEqual { actual: r.nodeCount, expected: 4 }
      assertEqual { actual: r.linkCount, expected: 3 }
      assertEqual { actual: r.duplicateIds, expected: [ "a" ] }
      assertEqual { actual: map _.target r.dangling, expected: [ "ghost" ] }
      assertEqual { actual: r.isolated, expected: [ "lonely" ] }
      assertEqual { actual: map _.source r.selfLoops, expected: [ "b" ] }
      -- The typo is visible, which is the whole point.
      assertEqual
        { actual: map _.key r.absorbedLinkKeys, expected: [ "wieght" ] }
      assertTrue' "duplicates and dangling links are problems" (hasProblems r)

  -- A legitimate extension is reported but must NOT fail the check.
  case diagnose """{"nodes":[{"id":"a","group":1}],"links":[]}""" of
    Left err -> throw $ "extension fixture failed to decode: " <> printDecodeFailure err
    Right r -> do
      assertEqual
        { actual: map _.key r.absorbedNodeKeys, expected: [ "group" ] }
      assertTrue' "an unrecognised key alone is not a problem"
        (not (hasProblems r))

  -- Unrecognised keys are counted across items, most frequent first.
  case jsonParser """{"nodes":[{"id":"a","g":1,"s":2},{"id":"b","g":3}]}""" of
    Left err -> throw $ "count fixture failed to parse: " <> err
    Right json ->
      assertEqual
        { actual: (unrecognisedKeys json).nodes
        , expected: [ { key: "g", count: 2 }, { key: "s", count: 1 } ]
        }
  log "diagnostics: ok"

-- =============================================================================
-- Adapters
-- =============================================================================

testAdapters :: GraphJSON -> Effect Unit
testAdapters g = do
  -- `toGraph` takes the node set explicitly, so the isolated node survives.
  -- The canonical example says it is directed, which `toGraph` refuses
  -- since 0.2.0 (see testDirection), so read it as undirected deliberately.
  case toGraph g { directed = Undirected } of
    Left refusal -> throw $ "toGraph refused an undirected graph: " <> printGraphRefusal refusal
    Right graph -> do
      assertEqual
        { actual: Array.length (GT.nodes graph)
        , expected: Array.length g.nodes
        }
      assertEqual
        { actual: Array.length (GT.edges graph)
        , expected: Array.length g.links
        }

  -- `toWeightedDigraph` builds its node set from edges, so the isolated
  -- node is dropped. This asserts the documented limitation rather than
  -- pretending it is not there — if hylograph-graph gains `addNode`, this
  -- test is what should change.
  let wd = toWeightedDigraph g
  assertEqual
    { actual: Array.length (WG.nodes wd)
    , expected: Array.length g.nodes - 1
    }
  assertTrue' "isolated node is absent from the weighted digraph"
    (not (WG.hasNode "orphan" wd))
  log "adapters: ok"

testSim :: GraphJSON -> Effect Unit
testSim g = do
  let sim = toSim g
  assertEqual { actual: Array.length sim.nodes, expected: Array.length g.nodes }
  assertEqual { actual: Array.length sim.unresolved, expected: 0 }

  -- Nodes must not all be seeded on top of each other, or the first tick
  -- of the force simulation is degenerate.
  let distinct = Array.nub (map (\n -> show n.x <> "," <> show n.y) sim.nodes)
  assertEqual
    { actual: Array.length distinct, expected: Array.length sim.nodes }

  -- Label falls back to the wire id so text marks always have something.
  assertTrue' "labels are non-empty" (Array.all (\n -> n.label /= "") sim.nodes)

  -- The simulation's integer `id` is the array index; the wire format's
  -- string id lives in `key`. Confusing the two is the easiest mistake to
  -- make here, so assert both.
  assertEqual
    { actual: map _.id sim.nodes
    , expected: Array.range 0 (Array.length sim.nodes - 1)
    }
  assertEqual { actual: map _.key sim.nodes, expected: map _.id g.nodes }

  -- Links must index into the node array, and `setLinks` addresses nodes
  -- by that same integer id.
  let n = Array.length sim.nodes
  assertTrue' "link endpoints index into the node array"
    (Array.all (\l -> l.source >= 0 && l.source < n && l.target >= 0 && l.target < n)
      sim.links)
  log "sim adapter: ok"

-- =============================================================================
-- 0.1.1
-- =============================================================================

-- | Decode text, or fail the test with the decoder's message.
decodeOrThrow :: String -> String -> Effect GraphJSON
decodeOrThrow what text = case parseGraph text of
  Left err -> throw $ what <> " failed to decode: " <> printDecodeFailure err
  Right g -> pure g

-- | Expect a decode failure whose message contains every fragment.
expectFailure :: String -> String -> Array String -> Effect Unit
expectFailure what text fragments = case lmap printDecodeFailure (parseGraph text) of
  Right _ -> throw $ what <> ": expected a decode failure"
  Left err ->
    for_ fragments \fragment ->
      assertTrue' (what <> ": message should mention " <> show fragment <> ", got:\n" <> err)
        (String.contains (Pattern fragment) err)

-- | A. A top-level `graph` object is a wrapper only when there are no
-- | top-level `nodes`; otherwise it is graph metadata (the NetworkX
-- | `node_link_data` shape). Unwrapping must never discard siblings.
testGraphKey :: Effect Unit
testGraphKey = do
  -- NetworkX: 0.1.0 unwrapped the empty `graph` and failed on missing nodes.
  networkx <- decodeOrThrow "NetworkX node_link_data"
    """{"directed":false,"multigraph":false,"graph":{},"nodes":[{"id":"a"},{"id":"b"}],"links":[{"source":"a","target":"b"}]}"""
  assertEqual { actual: map _.id networkx.nodes, expected: [ "a", "b" ] }
  assertEqual { actual: Array.length networkx.links, expected: 1 }
  assertEqual { actual: networkx.directed, expected: Undirected }
  -- An empty graph object adds nothing to metadata; NetworkX's own
  -- `multigraph` is kept there (since 0.2.0; 0.1.1 dropped it).
  assertTrue' ("only multigraph lands in metadata: " <> J.stringify (J.fromObject networkx.metadata))
    (networkx.metadata == Object.singleton "multigraph" (J.fromBoolean false))

  -- Graph attributes fold into metadata; a declared metadata key wins.
  folded <- decodeOrThrow "graph attributes"
    """{"graph":{"name":"lesmis","generator":"nx"},"metadata":{"generator":"mine"},"nodes":[{"id":"a"}]}"""
  assertTrue' ("declared metadata wins, graph attributes fold in: " <> J.stringify (J.fromObject folded.metadata))
    (folded.metadata == Object.fromFoldable [ "generator" /\ J.fromString "mine", "name" /\ J.fromString "lesmis" ])

  -- 0.1.0 unwrapped this and silently dropped the link.
  expectFailure "stray sibling of a wrapper"
    """{"graph":{"nodes":[{"id":"a"}]},"links":[{"source":"a","target":"a"}]}"""
    [ "`links`", "move them inside `graph`" ]

  -- Both top-level and wrapped nodes: ambiguous, refused.
  expectFailure "nodes inside and outside"
    """{"graph":{"nodes":[{"id":"a"}]},"nodes":[{"id":"b"}]}"""
    [ "`nodes` at the top level and also inside a `graph`" ]

  -- `directed` beside the wrapper is fine when the inside does not
  -- contradict it: an inside with no `directed` takes the outside's...
  agreeing <- decodeOrThrow "agreeing siblings"
    """{"directed":true,"metadata":{},"graph":{"nodes":[{"id":"a"}]}}"""
  assertEqual { actual: map _.id agreeing.nodes, expected: [ "a" ] }
  assertEqual { actual: agreeing.directed, expected: Directed }
  -- (Changed in 0.2.0's three-valued `directed`: this was refused, as
  -- disagreeing with an inside that defaulted to true. The inside says
  -- nothing, so the outside's `false` is carried in, not discarded.)
  carried <- decodeOrThrow "outside directed, inside silent"
    """{"directed":false,"graph":{"nodes":[{"id":"a"}]}}"""
  assertEqual { actual: carried.directed, expected: Undirected }
  sameInside <- decodeOrThrow "outside directed, inside the same"
    """{"directed":false,"graph":{"directed":false,"nodes":[{"id":"a"}]}}"""
  assertEqual { actual: sameInside.directed, expected: Undirected }
  -- ...and refused when the two contradict, since unwrapping would
  -- discard what the outside says.
  expectFailure "disagreeing directed"
    """{"directed":false,"graph":{"directed":true,"nodes":[{"id":"a"}]}}"""
    [ "`directed`" ]

  -- The canonical wrapper still unwraps exactly as before.
  wrapped <- decodeOrThrow "plain wrapper"
    """{"graph":{"directed":false,"metadata":{"k":1},"nodes":[{"id":"a"}]}}"""
  assertEqual { actual: wrapped.directed, expected: Undirected }
  assertTrue' "wrapper metadata survives" (Object.member "k" wrapped.metadata)
  log "graph key: ok"

-- | G. The common producer mistakes get a sentence, not just
-- | "Expected value of type 'String'".
testErrorMessages :: Effect Unit
testErrorMessages = do
  expectFailure "numeric node id"
    """{"nodes":[{"id":"a"},{"id":7}]}"""
    [ "Node 1 has a numeric id (7)", "\"7\"" ]
  expectFailure "index-addressed links (d3 v3)"
    """{"nodes":[{"id":"Myriel"},{"id":"Napoleon"}],"links":[{"source":1,"target":0}]}"""
    [ "Link 0 has a numeric source (1)", "not by array index", "\"Napoleon\"" ]
  expectFailure "d3 v3 nodes named by name"
    """{"nodes":[{"name":"Myriel","group":1}],"links":[]}"""
    [ "has no `id` but has a `name`" ]
  expectFailure "null label"
    """{"nodes":[{"id":"a","label":null}]}"""
    [ "`label` is null", "omit the key" ]
  expectFailure "null weight"
    """{"nodes":[{"id":"a"}],"links":[{"source":"a","target":"a","weight":null}]}"""
    [ "Link 0's `weight` is null" ]
  expectFailure "null links"
    """{"nodes":[{"id":"a"}],"links":null}"""
    [ "top-level `links` is null" ]
  expectFailure "resolved d3-force link"
    """{"nodes":[{"id":"a"}],"links":[{"source":{"id":"a"},"target":"a"}]}"""
    [ "already resolved into node objects" ]
  -- The codec's own message, with its path, is kept after the explanation.
  expectFailure "codec detail kept" """{"nodes":[{"id":7}]}""" [ "decoder detail:" ]
  -- The standalone decoders explain too.
  case jsonParser """[{"source":0,"target":"a"}]""" of
    Left err -> throw err
    Right json -> case decodeLinks json of
      Right _ -> throw "decodeLinks should refuse a numeric source"
      Left err -> assertTrue' ("decodeLinks explains: " <> printDecodeFailure err)
        (String.contains (Pattern "numeric source") (printDecodeFailure err))
  -- What decoded in 0.1.0 still decodes: a null `attributes` is dropped.
  _ <- decodeOrThrow "null attributes" """{"nodes":[{"id":"a","attributes":null}]}"""
  log "error messages: ok"

-- | C and J. Absorbed keys that look like a recognised field are hinted.
-- |
-- | Changed in 0.2.0: D3's `value` is read as `weight` (testValueAsWeight),
-- | so miserables.json, which 0.1.1 hinted about, now gives no hints.
testFieldHints :: Effect Unit
testFieldHints = do
  let
    miserables =
      """{"nodes":[{"id":"Myriel","group":1},{"id":"Napoleon","group":1}],
          "links":[{"source":"Napoleon","target":"Myriel","value":1},
                   {"source":"Myriel","target":"Napoleon","value":8,"weight":8}]}"""
  case jsonParser miserables of
    Left err -> throw err
    Right json -> assertEqual { actual: Array.length (fieldHints json), expected: 0 }

  -- A recognised name inside attributes (what 0.1.0's JGF example did),
  -- a renamed `name`, and a case variant.
  case jsonParser """{"nodes":[{"id":"a","name":"A"},{"id":"b","Label":"B"}],
                      "links":[{"source":"a","target":"b","metadata":{"weight":2.5}}]}""" of
    Left err -> throw err
    Right json -> do
      let hints = fieldHints json
      assertTrue' "weight inside attributes is hinted"
        (Array.elem { collection: Links, placement: InsideAttributes, key: "weight", field: "weight", count: 1 } hints)
      assertTrue' "the weight hint says the weight defaulted"
        (Array.any (String.contains (Pattern "default of 1.0") <<< printFieldHint) hints)
      assertTrue' "name is hinted as label"
        (Array.elem { collection: Nodes, placement: AbsorbedFromItem, key: "name", field: "label", count: 1 } hints)
      assertTrue' "Label is hinted as label"
        (Array.elem { collection: Nodes, placement: AbsorbedFromItem, key: "Label", field: "label", count: 1 } hints)

  -- The canonical example gives no hints at all.
  text <- readTextFile UTF8 "examples/example-graph.json"
  case jsonParser text of
    Left err -> throw err
    Right json -> assertEqual { actual: Array.length (fieldHints json), expected: 0 }
  log "field hints: ok"

-- | I. Unknown top-level keys are listed, after the structural rewrites.
-- |
-- | Changed in 0.2.0: they are absorbed into `metadata` rather than
-- | dropped, and listed as `unrecognisedKeys(..).graph` and
-- | `Report.absorbedGraphKeys` (0.1.1's `unrecognisedTopLevelKeys` is gone).
testTopLevelKeys :: Effect Unit
testTopLevelKeys = do
  case jsonParser """{"directd":false,"multigraph":false,"graph":{},"nodes":[],"edges":[]}""" of
    Left err -> throw err
    Right json -> assertEqual
      { actual: (unrecognisedKeys json).graph, expected: [ "directd", "multigraph" ] }
  case jsonParser """{"graph":{"nodes":[],"kind":"x"}}""" of
    Left err -> throw err
    Right json -> assertEqual { actual: (unrecognisedKeys json).graph, expected: [ "kind" ] }
  -- Kept, in metadata, a declared metadata key winning.
  typo <- decodeOrThrow "top-level typo"
    """{"directd":false,"kind":"x","metadata":{"kind":"declared"},"nodes":[{"id":"a"}]}"""
  -- A misspelt `directed` is not a statement of direction.
  assertEqual { actual: typo.directed, expected: Unstated }
  assertEqual { actual: metadataValue CA.boolean "directd" typo, expected: Right (Just false) }
  assertEqual { actual: metadataValue CA.string "kind" typo, expected: Right (Just "declared") }
  -- `edges` beside `links` is no longer dropped either.
  both <- decodeOrThrow "edges beside links"
    """{"nodes":[{"id":"a"}],"links":[],"edges":[{"source":"a","target":"a"}]}"""
  assertTrue' "edges beside links lands in metadata" (Object.member "edges" both.metadata)
  log "top-level keys: ok"

-- | F. The checked entry point refuses what `hasProblems` fails on.
testValidate :: Effect Unit
testValidate = do
  let bad = """{"nodes":[{"id":"a"},{"id":"a"},{"id":"b"}],"links":[{"source":"a","target":"ghost"}]}"""
  case parseGraphChecked bad of
    Right _ -> throw "parseGraphChecked should refuse duplicates and dangling links"
    Left failure -> do
      let err = printCheckFailure failure
      assertTrue' ("names the duplicate: " <> err) (String.contains (Pattern "duplicate node ids (1)  a") err)
      assertTrue' ("names the dangling link: " <> err) (String.contains (Pattern "a -> ghost") err)
      case failure of
        HasDataProblems problems -> do
          assertEqual { actual: problems.duplicateIds, expected: [ "a" ] }
          assertEqual { actual: map _.target problems.dangling, expected: [ "ghost" ] }
        DoesNotDecode _ -> throw "a decodable graph with problems is HasDataProblems"
  -- A document that does not decode is DoesNotDecode, wrapping the failure.
  assertTrue' "undecodable is DoesNotDecode"
    (parseGraphChecked "{" # case _ of
      Left (DoesNotDecode (NotJson _)) -> true
      _ -> false)
  -- The Json entry point agrees with the text one.
  case jsonParser bad of
    Left err -> throw err
    Right json -> assertTrue' "decodeGraphChecked refuses the same graph"
      (map (const unit) (decodeGraphChecked json) == map (const unit) (parseGraphChecked bad))
  -- Lenient parse, then validate, agrees.
  g <- decodeOrThrow "lenient" bad
  assertTrue' "validate refuses too" (isLeft (validate g))
  -- A clean graph passes through unchanged.
  canonicalText <- readTextFile UTF8 "examples/example-graph.json"
  case parseGraphChecked canonicalText, parseGraph canonicalText of
    Right checked, Right lenient -> assertTrue' "clean graph unchanged" (checked == lenient)
    _, _ -> throw "the canonical example should pass parseGraphChecked"
  -- printProblems is empty when there is nothing to say.
  assertEqual { actual: printProblems { duplicateIds: [], dangling: [] }, expected: "" }
  log "validate: ok"

-- | H. One parse, one decode, both products.
-- |
-- | Changed in 0.2.0: `diagnose` returns the `Report`, which carries the
-- | graph, rather than 0.1.1's `{ graph, report }`.
testDiagnose :: Effect Unit
testDiagnose = do
  text <- readTextFile UTF8 "examples/example-graph-extra-fields.json"
  case diagnose text, parseGraph text, jsonParser text >>= (lmap printDecodeFailure <<< report) of
    Right d, Right g, Right r -> do
      assertTrue' "diagnose's graph is parseGraph's" (d.graph == g)
      assertTrue' "report's graph is parseGraph's" (r.graph == g)
      assertEqual { actual: d.nodeCount, expected: r.nodeCount }
      assertEqual { actual: map _.key d.absorbedNodeKeys, expected: map _.key r.absorbedNodeKeys }
    _, _, _ -> throw "diagnose should succeed on the extra-fields example"
  assertTrue' "diagnose refuses bad JSON as NotJson"
    ( diagnose "{" # case _ of
        Left (NotJson _) -> true
        _ -> false
    )
  log "diagnose: ok"

-- | D. Your own records, built from the whole node and link.
testSimWith :: GraphJSON -> Effect Unit
testSimWith g = do
  let
    vp = viewport 900.0 600.0
    built = toSimWith
      { seeding: CentredIn vp
      , node: \seed -> { simulation: defaultNode seed, layer: attribute CA.string "layer" seed.node }
      , link: \resolved -> { simulation: defaultLink resolved, relation: resolved.link.relation }
      }
      g
    plain = toSimIn vp g
  -- The default builders reproduce toSimIn exactly.
  assertTrue' "toSimWith's defaults agree with toSimIn"
    (map _.simulation built.nodes == plain.nodes)
  assertEqual { actual: map (_.simulation >>> _.source) built.links, expected: map _.source plain.links }
  -- Attributes survive.
  assertEqual
    { actual: map _.layer built.nodes
    , expected: [ Right Nothing, Right (Just "core"), Right (Just "core"), Right (Just "structure"), Right Nothing ]
    }
  assertTrue' "link attributes survive" (Array.all (\l -> l.relation == Just "depends-on") built.links)
  -- resolveLinksWith sees the whole link and still reports what dangles.
  let
    ghost = { source: "graph", target: "ghost", weight: 4.0, relation: Nothing, attributes: Object.empty }
    resolved = resolveLinksWith (\r -> r.link.weight) (map (NodeId <<< _.id) g.nodes) (Array.snoc g.links ghost)
  assertEqual { actual: resolved.links, expected: map _.weight g.links }
  assertEqual { actual: map _.target resolved.unresolved, expected: [ "ghost" ] }
  log "toSimWith: ok"

-- | L. The spiral centred on the origin is toSimIn's, shifted.
testSimAround :: GraphJSON -> Effect Unit
testSimAround g = do
  let
    vp = viewport 800.0 600.0
    centred = toSimIn vp g
    around = toSimAround vp g
  assertEqual
    { actual: map (\n -> { x: n.x + 400.0, y: n.y + 300.0 }) around.nodes
    , expected: map (\n -> { x: n.x, y: n.y }) centred.nodes
    }
  -- The first seed sits at the origin itself, as D3's does.
  assertEqual { actual: map (\n -> { x: n.x, y: n.y }) (Array.head around.nodes), expected: Just { x: 0.0, y: 0.0 } }
  log "toSimAround: ok"

-- | E. SimpleGraph keeps order and isolated nodes, and follows `directed`.
testSimpleGraph :: GraphJSON -> Effect Unit
testSimpleGraph g = do
  let directed = toSimpleGraph g
  assertEqual { actual: directed.nodes, expected: map _.id g.nodes }
  assertTrue' "the isolated node is kept" (Array.elem "orphan" directed.nodes)
  assertEqual { actual: neighbours "graph" directed, expected: [ "arrays", "maybe" ] }
  assertEqual { actual: neighbours "prelude" directed, expected: [] }
  let undirected = toSimpleGraph g { directed = Undirected }
  assertEqual { actual: neighbours "prelude" undirected, expected: [ "arrays", "maybe" ] }
  assertEqual { actual: neighbours "graph" undirected, expected: [ "arrays", "maybe" ] }
  -- Unstated: the links as written, no reverse edges.
  let unstated = toSimpleGraph g { directed = Unstated }
  assertEqual { actual: unstated.edges, expected: directed.edges }
  -- Duplicates appear once, at their first position.
  let dup = g { nodes = g.nodes <> Array.take 1 g.nodes }
  assertEqual { actual: (toSimpleGraph dup).nodes, expected: map _.id g.nodes }
  -- isolatedNodes is reachable from Adapters now.
  assertEqual { actual: isolatedNodes g, expected: [ "orphan" ] }
  log "toSimpleGraph: ok"
  where
  neighbours node sg = maybe [] Set.toUnfoldable (Map.lookup node sg.edges)

-- | M. Typed reads from the attribute and metadata bags.
testAttributeAccessors :: GraphJSON -> Effect Unit
testAttributeAccessors g = do
  case Array.find (\n -> n.id == "arrays") g.nodes of
    Nothing -> throw "canonical example is missing `arrays`"
    Just n -> do
      assertEqual { actual: attribute CA.int "declarations" n, expected: Right (Just 142) }
      assertEqual { actual: attribute CA.int "absent" n, expected: Right Nothing }
      case attribute CA.int "layer" n of
        Left err -> assertTrue' ("wrong type names the key: " <> err) (String.contains (Pattern "`layer`") err)
        Right _ -> throw "a string attribute should not decode as an Int"
  assertEqual
    { actual: metadataValue CA.string "generator" g
    , expected: Right (Just "hylograph-graph-json/examples")
    }
  assertEqual { actual: metadataValue CA.string "absent" g, expected: Right Nothing }
  log "attribute accessors: ok"

-- =============================================================================
-- 0.2.0
-- =============================================================================

-- | 1. D3's `value` is read as `weight` when the link has none; a declared
-- | `weight` wins and the `value` stays in attributes.
testValueAsWeight :: Effect Unit
testValueAsWeight = do
  g <- decodeOrThrow "value as weight"
    """{"nodes":[{"id":"a"},{"id":"b"}],
        "links":[{"source":"a","target":"b","value":3},
                 {"source":"b","target":"a","value":8,"weight":5},
                 {"source":"a","target":"a","value":"heavy"},
                 {"source":"b","target":"b","metadata":{"note":"jgf"},"value":2}]}"""
  assertEqual { actual: map _.weight g.links, expected: [ 3.0, 5.0, defaultWeight, 2.0 ] }
  let values = map (\l -> attribute CA.json "value" l # map (map J.stringify)) g.links
  assertEqual
    { actual: values
    , expected: [ Right Nothing, Right (Just "8"), Right (Just "\"heavy\""), Right Nothing ]
    }
  -- The JGF alias and the value alias compose.
  assertEqual { actual: map (Object.member "note" <<< _.attributes) (Array.index g.links 3), expected: Just true }
  -- Aliasing is a reading, so the report names no absorbed `value` for
  -- the links it read as weight, and the encoder writes `weight`.
  case diagnose """{"nodes":[{"id":"a"}],"links":[{"source":"a","target":"a","value":3}]}""" of
    Left err -> throw (printDecodeFailure err)
    Right r -> do
      assertEqual { actual: map _.key r.absorbedLinkKeys, expected: [] }
      assertEqual { actual: map _.weight r.graph.links, expected: [ 3.0 ] }
  -- Les Mis as the takers have it: weights come through.
  -- (The first lines of the miserables.json the polyglot site ships.)
  lesMis <- decodeOrThrow "miserables excerpt"
    """{"nodes":[{"id":"Myriel","group":1},{"id":"Napoleon","group":1},
                 {"id":"Mlle.Baptistine","group":1},{"id":"Mme.Magloire","group":1}],
        "links":[{"source":"Napoleon","target":"Myriel","value":1},
                 {"source":"Mlle.Baptistine","target":"Myriel","value":8},
                 {"source":"Mme.Magloire","target":"Myriel","value":10}]}"""
  assertEqual { actual: map _.weight lesMis.links, expected: [ 1.0, 8.0, 10.0 ] }
  -- A D3 file says nothing about direction.
  assertEqual { actual: lesMis.directed, expected: Unstated }
  -- An undirected co-occurrence graph that does not say so is not a DAG:
  -- its links are acyclic as written only by accident of how they were
  -- listed, so the way into toDAG refuses it.
  assertEqual { actual: map (const unit) (directedGraph lesMis), expected: Left UnstatedDirection }
  log "value as weight: ok"

-- | `directed` is three-valued: an absent key is `Unstated`, which
-- | survives a round trip by being omitted again, which no adapter
-- | doubles, and which `directedGraph` (the way into `toDAG`) refuses.
testUnstatedDirection :: GraphJSON -> Effect Unit
testUnstatedDirection g = do
  -- Decoding: absent, true, false.
  silent <- decodeOrThrow "no directed key"
    """{"nodes":[{"id":"a"},{"id":"b"}],"links":[{"source":"a","target":"b"}]}"""
  assertEqual { actual: silent.directed, expected: Unstated }
  stated <- decodeOrThrow "directed true"
    """{"directed":true,"nodes":[{"id":"a"}]}"""
  assertEqual { actual: stated.directed, expected: Directed }
  -- Encoding: Unstated omits the key; Directed and Undirected write it,
  -- so each of the three comes back as itself.
  for_ [ Directed, Undirected, Unstated ] \direction -> do
    let
      graph = g { directed = direction }
      written = J.toObject (encodeGraph graph) >>= Object.lookup "directed"
    assertEqual
      { actual: map J.stringify written
      , expected: case direction of
          Directed -> Just "true"
          Undirected -> Just "false"
          Unstated -> Nothing
      }
    case decodeGraph (encodeGraph graph) of
      Left err -> throw (printDecodeFailure err)
      Right back -> assertEqual { actual: back.directed, expected: direction }
  assertEqual { actual: map printDirection [ Directed, Undirected, Unstated ], expected: [ "directed", "undirected", "unstated" ] }

  -- The adapters: never act on a claim the document did not make.
  let unstated = g { directed = Unstated }
  case toGraph unstated of
    Left refusal -> throw $ "toGraph should accept an unstated direction: " <> printGraphRefusal refusal
    Right graph -> assertEqual { actual: Array.length (GT.nodes graph), expected: Array.length g.nodes }
  case toGraph silent of
    Left refusal -> throw $ "toGraph should accept a D3-shaped document: " <> printGraphRefusal refusal
    Right graph -> assertEqual
      { actual: map _.neighbor (GT.neighbors (NodeId "b") graph), expected: [ NodeId "a" ] }
  -- The way into toDAG refuses an unstated document, acyclic as written
  -- or not, and says how to state the direction.
  case directedGraph unstated of
    Left refusal -> do
      assertEqual { actual: refusal, expected: UnstatedDirection }
      assertTrue' "the refusal names the way out"
        (String.contains (Pattern "directed = Directed") (printDirectionRefusal refusal))
    Right _ -> throw "directedGraph should refuse an unstated document"
  -- Stated at the call site, the same document is a DAG.
  assertTrue' "toDAG takes an unstated document once its direction is stated"
    (isRight (lmap printDirectionRefusal (directedGraph unstated { directed = Directed }) >>= lmap printDAGError <<< toDAG))
  assertEqual { actual: WG.edgeCount (toWeightedDigraph unstated), expected: Array.length g.links }
  assertTrue' "no reverse edge for an unstated document" (not (WG.hasEdge "prelude" "arrays" (toWeightedDigraph unstated)))
  -- An empty graph says nothing.
  assertEqual { actual: (fromParts { directed: Unstated, nodes: [], links: [] }).directed, expected: Unstated }
  log "unstated direction: ok"

-- | 2. The adapters honour `directed`.
testDirection :: GraphJSON -> Effect Unit
testDirection g = do
  let undirected = g { directed = Undirected }
  -- toWeightedDigraph: both directions when undirected.
  let
    one = toWeightedDigraph g
    both = toWeightedDigraph undirected
  assertEqual { actual: WG.edgeCount one, expected: Array.length g.links }
  assertEqual { actual: WG.edgeCount both, expected: 2 * Array.length g.links }
  assertTrue' "the reverse edge exists when undirected" (WG.hasEdge "prelude" "arrays" both)
  assertTrue' "and not when directed" (not (WG.hasEdge "prelude" "arrays" one))
  -- A self loop is one edge either way.
  loop <- decodeOrThrow "undirected self loop"
    """{"directed":false,"nodes":[{"id":"a"}],"links":[{"source":"a","target":"a"}]}"""
  assertEqual { actual: WG.edgeCount (toWeightedDigraph loop), expected: 1 }

  -- toDAG: directedGraph refuses an undirected document, a directed
  -- cycle is CycleDetected, the canonical example is a DAG.
  case directedGraph g of
    Left refusal -> throw (printDirectionRefusal refusal)
    Right directed -> do
      assertEqual { actual: map _.source (fromDirectedGraph directed).links, expected: map _.source g.links }
      assertTrue' "toDAG accepts the canonical example" (isRight (toDAG directed))
  case directedGraph undirected of
    Left refusal -> do
      assertEqual { actual: refusal, expected: UndirectedDocument }
      assertTrue' "the refusal says why" (String.contains (Pattern "no acyclic reading") (printDirectionRefusal refusal))
      assertTrue' "and names the way out" (String.contains (Pattern "directed = Directed") (printDirectionRefusal refusal))
    Right _ -> throw "directedGraph should refuse an undirected document"
  cyclic <- decodeOrThrow "cycle"
    """{"directed":true,"nodes":[{"id":"a"},{"id":"b"}],"links":[{"source":"a","target":"b"},{"source":"b","target":"a"}]}"""
  case directedGraph cyclic of
    Left refusal -> throw (printDirectionRefusal refusal)
    Right directed -> case toDAG directed of
      Left failure@(CycleDetected cycle) -> do
        assertTrue' "the cycle is named" (Array.elem "a" cycle && Array.elem "b" cycle)
        assertTrue' "and printed" (String.contains (Pattern "has a cycle") (printDAGError failure))
      Right _ -> throw "toDAG should report the cycle"

  -- toGraph: a directed document is refused, an undirected one converts.
  case toGraph g of
    Left refusal -> do
      assertEqual { actual: refusal, expected: DirectedDocument }
      assertTrue' "the refusal names the way out"
        (String.contains (Pattern "directed = Undirected") (printGraphRefusal refusal))
    Right _ -> throw "toGraph should refuse a directed document"
  case toGraph undirected of
    Left refusal -> throw (printGraphRefusal refusal)
    Right graph ->
      assertEqual { actual: map _.neighbor (GT.neighbors (NodeId "prelude") graph) # Array.sort, expected: [ NodeId "arrays", NodeId "maybe" ] }
  log "direction: ok"

-- | 3. SimGraph reports duplicated ids beside unresolved links.
testSimDuplicates :: GraphJSON -> Effect Unit
testSimDuplicates g = do
  assertEqual { actual: (toSim g).duplicates, expected: [] }
  let
    twice = g { nodes = g.nodes <> Array.filter (\n -> n.id == "maybe" || n.id == "arrays") g.nodes }
    sim = toSim twice
  assertEqual { actual: sim.duplicates, expected: [ "arrays", "maybe" ] }
  -- Every occurrence is still a node; links resolve to the last one.
  assertEqual { actual: Array.length sim.nodes, expected: Array.length g.nodes + 2 }
  assertEqual { actual: Array.length sim.unresolved, expected: 0 }
  log "sim duplicates: ok"

-- | 4. The report carries the graph and the absorbed top-level keys.
testReportCarriesGraph :: Effect Unit
testReportCarriesGraph = do
  let text = """{"multigraph":false,"directd":false,"nodes":[{"id":"a"}],"links":[]}"""
  case diagnose text, parseGraph text of
    Right r, Right g -> do
      assertTrue' "the report's graph is the decoded graph" (r.graph == g)
      assertEqual { actual: r.absorbedGraphKeys, expected: [ "directd", "multigraph" ] }
      assertTrue' "absorbed keys are kept in metadata"
        (Object.member "directd" r.graph.metadata && Object.member "multigraph" r.graph.metadata)
      assertTrue' "an absorbed top-level key is not a problem" (not (hasProblems r))
    _, _ -> throw "the top-level fixture should decode"
  -- Field hints are part of the report too.
  case diagnose """{"nodes":[{"id":"a","name":"A"}]}""" of
    Right r -> assertEqual { actual: map _.key r.fieldHints, expected: [ "name" ] }
    Left err -> throw (printDecodeFailure err)
  log "report carries graph: ok"

-- | 5. Decode failures are values: the kind of failure, the explanation,
-- | and the codec's own error with its path.
testStructuredFailures :: Effect Unit
testStructuredFailures = do
  let
    failure text = case parseGraph text of
      Left found -> pure found
      Right _ -> throw ("expected a failure for " <> text)
    explanationOf = case _ of
      Malformed { explanation } -> explanation
      _ -> Nothing
  notJson <- failure "{"
  assertTrue' "not JSON" case notJson of
    NotJson _ -> true
    _ -> false
  several <- failure """{"graphs":[]}"""
  assertEqual { actual: several, expected: SeveralGraphs }
  beside <- failure """{"graph":{"nodes":[]},"links":[],"kind":"x"}"""
  assertEqual { actual: beside, expected: BesideWrapper [ "kind", "links" ] }
  inside <- failure """{"graph":{"nodes":[]},"nodes":[]}"""
  assertEqual { actual: inside, expected: NodesInsideAndOutside }

  numeric <- failure """{"nodes":[{"id":"a"},{"id":7}]}"""
  assertEqual { actual: explanationOf numeric, expected: Just (NumericNodeId { node: 1, written: "7" }) }
  indexed <- failure """{"nodes":[{"id":"Myriel"},{"id":"Napoleon"}],"links":[{"source":1,"target":0}]}"""
  assertEqual
    { actual: explanationOf indexed
    , expected: Just (IndexAddressedLink { link: 0, endpoint: Source, written: "1", names: Just { position: 1, id: "Napoleon" } })
    }
  nullLabel <- failure """{"nodes":[{"id":"a","label":null}]}"""
  assertEqual
    { actual: explanationOf nullLabel
    , expected: Just (NullField { location: NodeAt { index: 0, id: Just "a" }, field: "label" })
    }
  resolved <- failure """{"nodes":[{"id":"a"}],"links":[{"source":"a","target":{"id":"a"}}]}"""
  assertEqual { actual: explanationOf resolved, expected: Just (ResolvedNodeObject { link: 0, endpoint: Target }) }
  -- An uncommon mistake has no explanation, but still the codec's path.
  plain <- failure """{"nodes":[{"id":"a","label":5}]}"""
  case plain of
    Malformed { explanation: Nothing, detail } ->
      assertTrue' "the detail keeps the path" (String.contains (Pattern "label") (CA.printJsonDecodeError detail))
    _ -> throw "a numeric label is Malformed with no explanation"
  -- The printer is the 0.1 message.
  assertTrue' "printed with the detail"
    (String.contains (Pattern "decoder detail:") (printDecodeFailure numeric))
  log "structured failures: ok"

-- | 6. The standalone decoders apply the same per-item tolerance as
-- | `decodeGraph`.
testItemDecodersAbsorb :: Effect Unit
testItemDecodersAbsorb = do
  case jsonParser """[{"id":"a","group":1},{"id":"b","metadata":{"layer":"core"}}]""" of
    Left err -> throw err
    Right json -> case decodeNodes json of
      Left err -> throw (printDecodeFailure err)
      Right nodes -> do
        assertEqual { actual: map (attribute CA.int "group") nodes, expected: [ Right (Just 1), Right Nothing ] }
        assertEqual { actual: map (attribute CA.string "layer") nodes, expected: [ Right Nothing, Right (Just "core") ] }
  case jsonParser """[{"source":"a","target":"b","value":3,"kind":"data"}]""" of
    Left err -> throw err
    Right json -> case decodeLinks json of
      Left err -> throw (printDecodeFailure err)
      Right links -> do
        assertEqual { actual: map _.weight links, expected: [ 3.0 ] }
        assertEqual { actual: map (attribute CA.string "kind") links, expected: [ Right (Just "data") ] }
  -- And they agree with decodeGraph on the same items.
  text <- readTextFile UTF8 "examples/example-graph-extra-fields.json"
  case jsonParser text of
    Left err -> throw err
    Right json -> do
      let
        part key = fromMaybe J.jsonNull (J.toObject json >>= Object.lookup key)
      case decodeGraph json, decodeNodes (part "nodes"), decodeLinks (part "links") of
        Right g, Right nodes, Right links -> do
          assertTrue' "decodeNodes agrees with decodeGraph" (nodes == g.nodes)
          assertTrue' "decodeLinks agrees with decodeGraph" (links == g.links)
        _, _, _ -> throw "the extra-fields example should decode every way"
  log "item decoders absorb: ok"

-- | Reading with what the file wrote: the graph is the one `parseGraph`
-- | gives, and beside it each link's weight as written, or that none was.
testRead :: Effect Unit
testRead = do
  log "Read: a graph with what the file wrote for each weight"
  let
    json = """{"nodes":[{"id":"a"},{"id":"b"},{"id":"c"}],"edges":[{"source":"a","target":"b","value":0.1},{"source":"b","target":"c"},{"source":"a","target":"c","weight":1}]}"""
  assertEqual
    { actual: fromJson json <#> _.weights
    , expected: Right [ Just "0.1", Nothing, Just "1" ]
    }
  assertTrue' "the graph is the one parseGraph gives" ((fromJson json <#> _.graph) == parseGraph json)
  assertEqual
    { actual: fromJson json <#> \read -> map _.weight read.graph.links
    , expected: Right [ 0.1, defaultWeight, 1.0 ]
    }
  assertTrue' "text that is not JSON fails as parseGraph does" (isLeft (fromJson "source,target"))

  let
    csv = "source,target,value,note\nAgricultural 'waste',Bio-conversion,124.729,\n\"Oil, crude\",  Liquid ,0.10,\"said \"\"so\"\"\"\r\nLiquid,Losses\nLiquid,Losses,lots,x\n\n"
    read = fromCsv csv
  assertEqual
    { actual: read <#> \made -> map _.id made.graph.nodes
    , expected: Right [ "Agricultural 'waste'", "Bio-conversion", "Oil, crude", "Liquid", "Losses" ]
    }
  assertEqual
    { actual: read <#> _.weights
    , expected: Right [ Just "124.729", Just "0.10", Nothing, Just "lots" ]
    }
  assertEqual
    { actual: read <#> \made -> map _.weight made.graph.links
    , expected: Right [ 124.729, 0.1, defaultWeight, defaultWeight ]
    }
  assertEqual
    { actual: read <#> \made -> made.graph.links <#> \link -> J.stringify (J.fromObject link.attributes)
    , expected: Right [ "{}", """{"note":"said \"so\""}""", "{}", """{"note":"x"}""" ]
    }
  assertEqual { actual: read <#> _.graph.directed, expected: Right Directed }

  -- no header: the first line is a link; semicolons where there is no comma
  assertEqual
    { actual: fromCsv "a;b;3\nb;c;4;extra" <#> \made -> { links: made.graph.links <#> \link -> link.source <> ">" <> link.target, weights: made.weights, last: made.graph.links <#> \link -> J.stringify (J.fromObject link.attributes) }
    , expected: Right { links: [ "a>b", "b>c" ], weights: [ Just "3", Just "4" ], last: [ "{}", """{"column 4":"extra"}""" ] }
    }
  assertEqual { actual: fromCsv "From;To;Value\nx;y;1" <#> \made -> map _.id made.graph.nodes, expected: Right [ "x", "y" ] }

  -- refused only for not being a list of links
  assertEqual { actual: fromCsv "source,target,value\n" <#> _.weights, expected: Left NoLinks }
  assertEqual { actual: fromCsv "" <#> _.weights, expected: Left NoLinks }
  assertEqual { actual: fromCsv "a,b,1\nalone\n" <#> _.weights, expected: Left (NotALink { line: 2 }) }
  assertEqual { actual: fromCsv "a,b,1\n\n,b,1\n" <#> _.weights, expected: Left (NotALink { line: 3 }) }
  assertEqual { actual: fromCsv "a,b,1\na,\"b,2\n" <#> _.weights, expected: Left (UnclosedQuote { line: 2 }) }
  assertTrue' "a failure is a sentence" (String.contains (Pattern "Line 2") (printCsvFailure (NotALink { line: 2 })))

  -- a cycle, a link to itself and a name used twice are read like any other
  assertEqual { actual: fromCsv "a,b,1\nb,a,1\na,a,1" <#> \made -> Array.length made.graph.links, expected: Right 3 }

testSankeyMatic :: Effect Unit
testSankeyMatic = do
  log "Read: rows of a table are not a list of links"
  assertEqual
    { actual: fromCsv "quantity,price,code,placed\n3,9.50,A12,2026-01-04\n1,2.00,B07,2026-01-05" <#> _.weights
    , expected: Left (OtherColumns { names: [ "quantity", "price", "code", "placed" ] })
    }
  assertEqual { actual: fromCsv "place,other,amount\nCoal,Power,25" <#> _.weights, expected: Left (OtherColumns { names: [ "place", "other", "amount" ] }) }
  assertEqual { actual: fromCsv "Coal,Power,25\nPower,Homes,10" <#> _.weights, expected: Right [ Just "25", Just "10" ] }
  assertEqual { actual: fromCsv "a,b\nb,c" <#> _.weights, expected: Right [ Nothing, Nothing ] }
  assertEqual { actual: fromCsv "a,b,high\nb,c,low" <#> _.weights, expected: Right [ Just "high", Just "low" ] }
  assertEqual { actual: fromCsv "a,b\nb,c,3" <#> _.weights, expected: Right [ Nothing, Just "3" ] }
  assertEqual { actual: fromCsv "from,to,amount,kind\nCoal,Power,25,fuel" <#> _.weights, expected: Right [ Just "25" ] }
  assertTrue' "the refusal names the columns" (String.contains (Pattern "quantity, price, code, placed") (printCsvFailure (OtherColumns { names: [ "quantity", "price", "code", "placed" ] })))
  assertEqual
    { actual: fromCsv "coal,power,lots\ngas,power,2" # lmap printCsvFailure # map _.weights
    , expected: Left "The first line names columns (coal, power, lots), and the first two are not the ends of a link, such as source and target. These look like the rows of a table; or, if the first line was meant as a link, its value is not a number."
    }
  let
    tableOnly names = "The first line names columns (" <> names <> "), and the first two are not the ends of a link, such as source and target. These look like the rows of a table."
    refusalOf text = fromCsv text # lmap printCsvFailure # map _.weights
  -- only a source, a target and a value may have been meant as a link
  assertEqual { actual: refusalOf "quantity,price,code,placed\n3,9.50,A12,2026-01-04", expected: Left (tableOnly "quantity, price, code, placed") }
  assertEqual { actual: refusalOf "a,b\n1,2", expected: Left (tableOnly "a, b") }
  assertEqual { actual: refusalOf "a,b,\n1,2,3", expected: Left (tableOnly "a, b, ") }
  assertEqual { actual: refusalOf "a,,c\n1,2,3", expected: Left (tableOnly "a, , c") }
  log "Read: the text of a SankeyMATIC diagram"
  let
    text = String.joinWith "\n"
      [ "// Sample budget"
      , "' an older kind of comment, with [3] brackets in it"
      , ""
      , "Wages [1500] Budget"
      , "Other [ 250.50 ] Budget #990000"
      , "Budget [450] Taxes #F90.7"
      , "  Budget [*] Savings & Fun  "
      , "Budget [?] Housing #1"
      , "Budget [] Unknown"
      , ""
      , ":Budget #708090"
      , ":Taxes #f00.5 <<"
      , ":Nowhere #00f"
      , ":Wages"
      , ".label Take-home"
      , "size w 600"
      , "  h 600"
      , "labels fontface 'sans-serif'"
      , "value prefix '$'"
      , "move Taxes 0.1, -0.25"
      ]
    read = fromSankeyMatic text
  assertEqual
    { actual: read <#> \found -> map _.id found.graph.nodes
    , expected: Right [ "Wages", "Budget", "Other", "Taxes", "Savings & Fun", "Housing #1", "Unknown" ]
    }
  assertEqual
    { actual: read <#> _.weights
    , expected: Right [ Just "1500", Just "250.50", Just "450", Just "*", Just "?", Nothing ]
    }
  assertEqual
    { actual: read <#> \found -> map _.weight found.graph.links
    , expected: Right [ 1500.0, 250.5, 450.0, defaultWeight, defaultWeight, defaultWeight ]
    }
  assertEqual
    { actual: read <#> \found -> found.graph.links <#> \link -> Object.lookup "color" link.attributes >>= J.toString
    , expected: Right [ Nothing, Just "#990000", Just "#F90.7", Nothing, Nothing, Nothing ]
    }
  assertEqual
    { actual: read <#> \found -> found.graph.nodes <#> \node -> Object.lookup "color" node.attributes >>= J.toString
    , expected: Right [ Nothing, Just "#708090", Nothing, Just "#f00.5", Nothing, Nothing, Nothing ]
    }
  assertTrue' "its links run the way they are written" ((read <#> _.graph.directed) == Right Directed)
  assertEqual { actual: fromSankeyMatic "// nothing here\nsize w 600" <#> _.weights, expected: Left NoFlows }
  assertEqual { actual: fromSankeyMatic "A [1] B\nA [1,000] C" <#> _.weights, expected: Left (NotALine { line: 2 }) }
  assertEqual { actual: fromSankeyMatic "A [1] B\n\nthis is a sentence, not a flow" <#> _.weights, expected: Left (NotALine { line: 3 }) }
  assertEqual { actual: fromSankeyMatic "[1] B" <#> _.weights, expected: Left (NotALine { line: 1 }) }
  assertTrue' "each failure is said in a sentence" (printSankeyMaticFailure NoFlows /= printSankeyMaticFailure (NotALine { line: 3 }))
