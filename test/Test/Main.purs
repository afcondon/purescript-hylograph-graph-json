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
import Data.Either (Either(..))
import Data.Graph.Types (NodeId(..))
import Data.Graph.Types as GT
import Data.Graph.Weighted as WG
import Data.Maybe (Maybe(..), isJust, maybe)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Foreign.Object as Object
import Hylograph.Graph.JSON (GraphJSON, decodeGraph, decodeLinks, decodeNodes, defaultWeight, encodeGraph, fromParts, parseGraph)
import Hylograph.Graph.JSON.Adapters (danglingLinks, duplicateNodeIds, toGraph, toWeightedDigraph)
import Hylograph.Graph.JSON.Diagnostics (hasProblems, report, unrecognisedKeys)
import Hylograph.Graph.JSON.Sim (resolveLinks, toSim)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)
import Test.Assert (assertEqual, assertTrue')

main :: Effect Unit
main = do
  canonical <- loadGraph "examples/example-graph.json"
  jgf <- loadGraph "examples/example-graph-jgf.json"
  extra <- loadGraph "examples/example-graph-extra-fields.json"
  networkx <- loadGraph "examples/example-graph-networkx.json"

  testRoundTrip canonical
  testAttributesAreObjects canonical
  testDefaults canonical
  testWeightDefault jgf
  testSeparableCodecs canonical
  testJgfTolerance canonical jgf
  testNetworkxTolerance canonical networkx
  testUnknownKeysAbsorbed extra
  testLinkResolution canonical
  testValidation
  testAdapters canonical
  testSim canonical
  testDiagnostics

  log "All tests passed."

-- =============================================================================
-- Helpers
-- =============================================================================

loadGraph :: String -> Effect GraphJSON
loadGraph path = do
  text <- readTextFile UTF8 path
  case parseGraph text of
    Left err -> throw $ path <> " failed to parse: " <> err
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
    Left err -> throw $ "round-trip failed to decode: " <> err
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
  assertEqual { actual: g.directed, expected: true }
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
  -- The JGF example carries its weight inside `metadata`, which aliases to
  -- `attributes` — so the top-level weight correctly takes the default and
  -- the supplied value is preserved rather than lost. A producer meaning
  -- the weight to be authoritative should lift it to the top level; this
  -- asserts we neither drop it nor silently promote it.
  case Array.find (\l -> l.source == "graph" && l.target == "arrays") jgf.links of
    Nothing -> throw "JGF example is missing the graph -> arrays link"
    Just l -> do
      assertEqual { actual: l.weight, expected: defaultWeight }
      assertTrue' "weight supplied via JGF metadata is preserved"
        (Object.member "weight" l.attributes)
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
          Left err, _ -> throw $ "decodeNodes failed: " <> err
          _, Left err -> throw $ "decodeLinks failed: " <> err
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
  log "JGF tolerance: ok"

-- | The networkx-shaped file carries the same graph again, and exists
-- | because `node_link_data()` is the de facto interchange shape in Python
-- | and it collides with JGF over the meaning of one key.
-- |
-- | JGF uses top-level `graph` as the *wrapper*; networkx uses it as the
-- | graph-level *attribute bag*, and emits it unconditionally — usually
-- | empty. An unguarded `unwrapGraph` therefore replaces the whole
-- | document with `{}` and the decode fails on a missing `nodes`, with the
-- | `nodes` array sitting right there in the file. So `unwrapGraph` only
-- | unwraps an inner object that actually has `nodes`.
-- |
-- | `loadGraph` throws on a decode failure, so this fixture failing to
-- | parse at all is the regression this guards. The assertions below then
-- | check it decoded to the *right* graph rather than merely to one.
testNetworkxTolerance :: GraphJSON -> GraphJSON -> Effect Unit
testNetworkxTolerance canonical networkx = do
  assertEqual { actual: ids networkx, expected: ids canonical }
  assertEqual
    { actual: Array.length networkx.links, expected: Array.length canonical.links }
  assertEqual { actual: networkx.directed, expected: canonical.directed }
  assertTrue' "networkx node labels survive normalisation"
    (Array.all (\n -> isJust n.label) networkx.nodes)
  -- networkx writes node attributes flat, so they arrive via absorption
  -- rather than from a declared `attributes` object.
  assertTrue' "flat networkx node attributes are absorbed"
    (Array.any (\n -> Object.member "layer" n.attributes) networkx.nodes)
  -- networkx puts the weight at the top level, where it is authoritative —
  -- unlike the JGF example, whose weight arrives inside `metadata`.
  case Array.find (\l -> l.source == "graph" && l.target == "arrays") networkx.links of
    Nothing -> throw "expected a graph -> arrays link"
    Just l -> assertEqual { actual: l.weight, expected: 2.5 }
  log "networkx tolerance: ok"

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
      , directed: true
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
  case jsonParser doc >>= report of
    Left err -> throw $ "diagnostics fixture failed to decode: " <> err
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
  case jsonParser """{"nodes":[{"id":"a","group":1}],"links":[]}""" >>= report of
    Left err -> throw $ "extension fixture failed to decode: " <> err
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
  let graph = toGraph g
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
