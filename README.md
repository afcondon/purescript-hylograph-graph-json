# purescript-hylograph-graph-json

One documented JSON shape for getting a graph **into** Hylograph, and thin
adapters carrying it onto the graph and simulation types.

If you produce graphs from somewhere else — a `purs graph` dump, a DuckDB
query, a CSV edge list, another language entirely — this is the shape to
target, so the contract is one documented thing rather than something
reverse-engineered from whichever consumer you happened to read.

### If you are writing an emitter

You do not need PureScript, and you do not need to depend on this package.
Three things here are for you, in this order:

1. **[The shape](#the-shape)** below, and `examples/example-graph.json` —
   the canonical reference. Diff your output against that file.
2. **[`graph-json-check`](#checking-your-output-graph-json-check)** — a
   command-line checker. Point it at a file and it tells you whether
   Hylograph will accept it, what dangles, and — importantly — which of
   your keys it did not recognise. Exit code 0/1, so it drops into CI.
3. **[The worked example](#worked-example)** — if you want to see your own
   graph rendered, drop your JSON in and reload.

Everything else in this README is for PureScript consumers.

> **Status.** Published to the PureScript registry as
> `hylograph-graph-json`. Until a package set carries it, take it through
> `extraPackages` in your workspace `spago.yaml`:
>
> ```yaml
> workspace:
>   extraPackages:
>     hylograph-graph-json: "0.2.0"
> ```
>
> The format is settled enough to emit against. If something here is
> awkward to produce, say so. 0.2.0 changed the PureScript API; on the
> wire, more documents decode, and an absent `directed` now means
> "unstated" rather than "directed": see `CHANGELOG.md`.

## The shape

```json
{
  "directed": true,
  "metadata": { "generator": "your-tool" },
  "nodes": [
    { "id": "prelude", "label": "Prelude" },
    { "id": "arrays", "label": "Data.Array", "attributes": { "layer": "core" } }
  ],
  "links": [
    { "source": "arrays", "target": "prelude", "weight": 2.5, "relation": "depends-on" }
  ]
}
```

`examples/example-graph.json` is the canonical reference, and the test suite
round-trips it on every build. Diff your output against that file.

| Field | Required | Default | Notes |
|-------|----------|---------|-------|
| `nodes` | yes | — | Array. `id` is the only required member field. |
| `nodes[].id` | yes | — | String. Links address nodes by this. |
| `nodes[].label` | no | absent | Falls back to `id` in the simulation adapter. |
| `nodes[].attributes` | no | `{}` | Free-form JSON object. |
| `links` | no | `[]` | Array. |
| `links[].source`, `.target` | yes | — | Node **ids**, not indices. |
| `links[].weight` | no | `1.0` | Total field, not a `Maybe` — see below. D3's `value` is read as `weight` when `weight` is absent. |
| `links[].relation` | no | absent | Edge-kind label. |
| `links[].attributes` | no | `{}` | Free-form JSON object. |
| `directed` | no | unstated | `true` is `Directed`, `false` is `Undirected`, absent is `Unstated` — what a plain D3 file says. Encoding omits it only when unstated. The adapters honour it: see [Direction](#direction). |
| `metadata` | no | `{}` | Free-form JSON object. Unrecognised top-level keys are kept here. |

Absent optional fields decode to their defaults; defaults are omitted again
on encode rather than written back out. (`directed` has no default: absent
decodes to `Unstated`, which is omitted again, and a stated direction is
always written.)

**Omit a key; never write `null`.** An explicit `null` in `label`,
`weight`, `relation`, `source`, `target`, `id`, or the top-level `nodes`,
`links`, `directed` or `metadata` is a decode error, not a synonym for
absent — this is a contract, and `null` almost always means a producer
bug. The error says which field and that the key should be omitted. (One
historical exception: a node's or link's `"attributes": null` has always
been read as no attributes, and still is.)

`weight` is the exception to the omit-defaults rule: it decodes as a total
`Number` (defaulting to `1.0`) and is always emitted. Consumers doing
arithmetic on weights want a `Number`, an unweighted edge has an
unambiguous identity value, and a predictable output shape is worth a few
bytes. If you need to distinguish "unspecified" from "exactly 1.0", put
that in `attributes`.

### Why ids are strings

Node ids are `String` and only `String`, even when the underlying keys are
integers. This is not merely convention: JSON numbers are IEEE doubles, so
integer keys above 2^53 — u64 row ids, hashes, content addresses — lose
precision *silently* when round-tripped as numbers. A string sidesteps the
cliff entirely, and matches `Data.Graph.Types.NodeId`. Stringify your
integer keys; it is lossless in the direction that matters.

### What is accepted but not emitted

`decodeGraph` normalises six divergences before decoding, so most JGF-ish
and D3 documents decode without changes:

1. A top-level `{ "graph": { ... } }` wrapper is unwrapped — when the top
   level has no `nodes` of its own. Anything beside the wrapper is refused,
   since unwrapping would discard it, except a `metadata` that is empty or
   the same as the inside's, and a `directed` the inside does not
   contradict: when the inside has no `directed`, the outside's is carried
   in. When the top level *does* have `nodes`
   (NetworkX's `node_link_data` shape, where `graph` holds graph
   attributes), the `graph` object's keys are folded into `metadata`
   instead, a declared `metadata` key winning on a clash. `nodes` both
   inside and outside is refused as ambiguous.
2. `edges` is accepted in place of `links`.
3. `nodes` as an id-keyed object becomes an array, with each key injected
   as the node's `id`.
4. A node's or link's JGF `metadata` is read as its `attributes`.
5. **A link's numeric `value` (D3's convention) is read as its `weight`**
   when the link has no `weight`. When it has both, `weight` wins and
   `value` is kept in `attributes`. A `value` that is not a number is not
   a weight, and is kept in `attributes`.
6. **Unrecognised keys are kept rather than dropped**: on a node or link
   they are folded into that item's `attributes`, at the top level into
   the graph's `metadata`.

`examples/example-graph-jgf.json` exercises 1 to 4;
`examples/example-graph-extra-fields.json` exercises 6. Encoding always
emits the canonical shape above.

**A plain D3 file decodes.** Three things to know before pointing this at
a file written for D3, such as `miserables.json`:

- D3's link `value` becomes `weight`, so Les Misérables arrives weighted
  (1 to 31). A node's `group` is kept in `attributes`, where
  `attribute CA.int "group" node` reads it.
- `directed` is absent from D3 files, so they decode as **`Unstated`**.
  `toGraph` accepts them, and `toSimpleGraph` and `toWeightedDigraph` read
  their links as written, one edge each (see [Direction](#direction)). If
  you know the links are undirected and want the reverse edges too (for
  components or bridges), say `"directed": false`, or
  `graph { directed = Undirected }` after decoding. `toDAG` will not
  take one until its direction is stated: a co-occurrence graph like Les
  Misérables is not a DAG just because its links happen to be listed
  without a cycle.
- d3 v3 files that address links by array index (`"source": 0`) and name
  nodes by `name` are refused, with an error that says so. Links address
  nodes by id.

Rule 6 matters more than it looks. A record codec silently ignores fields
it does not know about, so `{ "id": "a", "group": 1 }` — far and away the
most common node shape in the wild — would otherwise decode to a node with
no `group` and no complaint, and a top-level typo such as `directd` would
vanish. Quiet data loss is the failure mode this package exists to
prevent, so foreign fields are preserved where the format says such fields
live, and `Diagnostics.report` names every one (`absorbedGraphKeys`,
`absorbedNodeKeys`, `absorbedLinkKeys`). A declared `attributes` or
`metadata` entry wins over an absorbed key of the same name.

This is deliberately not byte-round-tripping: flat input re-encodes in
nested form. The *value* survives, which is the property that matters.

### When a document is refused

`parseGraph` and `decodeGraph` fail with a `DecodeFailure`, a value rather
than a string, so a program can tell the kinds of failure apart:

| Constructor | Meaning |
|---|---|
| `NotJson message` | The text is not JSON (only from `parseGraph` and `diagnose`). |
| `SeveralGraphs` | A JGF `graphs` array: select one graph and decode that. |
| `NodesInsideAndOutside` | `nodes` at the top level and inside a `graph` wrapper. |
| `BesideWrapper keys` | A `graph` wrapper with keys beside it that unwrapping would lose. |
| `Malformed { explanation, detail }` | The codec refused the document. `detail` is the codec's `JsonDecodeError`, with its path; `explanation` is a `Maybe Explanation`. |

An `Explanation` names a common producer mistake and where it is:
`NullField` (a `null` for an absent field, with its `Location`),
`NumericNodeId`, `NamedNotIdentified` (d3 v3's `name` with no `id`),
`IndexAddressedLink` (with the id the index points at, when there is one),
and `ResolvedNodeObject` (a link d3-force has already resolved into node
objects).

For a person, `printDecodeFailure` makes a sentence of any failure: the
explanation first, then the codec's path.

```purescript
case parseGraph text of
  Left failure -> Console.error (printDecodeFailure failure)
  Right graph -> ...

-- or, for an Either String:
lmap printDecodeFailure (parseGraph text)
```

> **Node order matters.** Simulation node indices derive from the order of
> the `nodes` array. An id-keyed `nodes` object has no guaranteed ordering,
> so a graph supplied that way may get different indices run to run. If you
> care about stable indices, emit `nodes` as an array.

## Getting a graph in

```purescript
import Hylograph.Graph.JSON (parseGraph, printDecodeFailure)
import Hylograph.Graph.JSON.Sim (toSim)

main = do
  text <- readTextFile UTF8 "graph.json"
  case parseGraph text of
    Left failure -> Console.error (printDecodeFailure failure)
    Right graph -> do
      let sim = toSim graph
      Sim.setNodes sim.nodes simulation
      Sim.setLinks sim.links simulation
```

That is the whole path. You do not need to know what a codec is, and
nothing above mentions one.

`toSim` gives nodes carrying `key` (the wire id), `label` and `id` (the
node's **integer index**, which is what the simulation addresses — see
below), seeded on a phyllotaxis spiral, and links already resolved to
indices.

**Check `sim.unresolved` and `sim.duplicates`.** `unresolved` holds every
link naming a node the input never declared; `duplicates` every node id
declared more than once (each copy is still a node, but links resolve to
the last). Neither is empty-or-crash: bad references are a data problem
you should see, not something for a library to guess at.

**Or refuse bad graphs outright.** `Diagnostics.parseGraphChecked` is
`parseGraph` followed by `validate`, which refuses duplicate node ids and
dangling links. It fails with a `CheckFailure` — `DoesNotDecode
DecodeFailure` or `HasDataProblems { duplicateIds, dangling }` — and
`printCheckFailure` names the first few of each. `decodeGraphChecked` is
the same for JSON already parsed.

**Reporting and drawing the same document?** `Diagnostics.diagnose text`
parses and decodes once and returns the `Report`, whose `graph` field is
the decoded graph.

### Keeping your attributes

`toSim` keeps only the id, label and weight. To carry a node's `group` or
a link's own attributes into the simulation, build the records yourself
with `toSimWith`, starting from the builders `toSim` uses:

```purescript
import Data.Codec.Argonaut as CA
import Hylograph.Graph.JSON (attribute)
import Hylograph.Graph.JSON.Sim (Seeding(..), defaultLink, defaultNode, toSimWith)

sim = toSimWith
  { seeding: CentredIn (viewport 900.0 600.0)
  , node: \seed -> Record.merge (defaultNode seed)
      { group: attribute CA.int "group" seed.node }        -- Either String (Maybe Int)
  , link: \resolved -> Record.merge (defaultLink resolved)
      { kind: attribute CA.string "kind" resolved.link }    -- Either String (Maybe String)
  }
  graph
```

The node builder gets `{ index, x, y, node }` (the whole `NodeJSON`), the
link builder `{ source, target, link }` (indices and the whole `LinkJSON`).
`resolveLinksWith` is the same for links alone.

`attribute codec key item` reads one entry of an `attributes` bag: absent
is `Right Nothing`, the wrong type is a `Left` naming the key.
`metadataValue` is the same for the graph's `metadata`.

## When nodes and links arrive separately

Not every producer has a whole graph in hand at once — a paginated API, a
pair of endpoints, or a query engine returning two result sets all deliver
nodes and links independently. `nodesCodec` and `linksCodec` are usable on
their own and are the same values `graphCodec` composes, so the two paths
cannot drift apart.

```purescript
import Hylograph.Graph.JSON (decodeNodes, decodeLinks, fromParts)

assemble nodesJson linksJson = do
  nodes <- decodeNodes nodesJson
  links <- decodeLinks linksJson
  pure $ fromParts { directed: Directed, nodes, links }
```

`decodeNodes` and `decodeLinks` apply the same per-item tolerance as
`decodeGraph` (rules 4 to 6 above), so a node's `group` or a link's `value`
arrives the same way by either path. `fromParts` takes a record rather
than positional arguments so `directed` cannot be transposed with anything
else. The result is an ordinary
`GraphJSON` — every adapter below works on it unchanged.

## Adapters

| Function | Target | Module |
|----------|--------|--------|
| `toSim` / `toSimIn` / `toSimAround` | `SimulationNode` + `Link` for the force engine | `.Sim` |
| `toSimWith` | the same, with node and link records you build | `.Sim` |
| `resolveLinks` / `resolveLinksWith` | id→index resolution, standalone | `.Sim` |
| `toGraph` | `Data.Graph.Types.Graph`; refuses `Directed`, accepts `Undirected` and `Unstated` | `.Adapters` |
| `toWeightedDigraph` | `Data.Graph.Weighted.WeightedDigraph String Number`; reverse edges only for `Undirected` | `.Adapters` |
| `directedGraph` | `DirectedGraph`, the witness `toDAG` takes; accepts only `Directed` | `.Adapters` |
| `toDAG` | `Data.Graph.Weighted.DAG` from a `DirectedGraph`; refuses a cycle | `.Adapters` |
| `toSimpleGraph` | `Data.Graph.Algorithms.SimpleGraph String`; reverse edges only for `Undirected` | `.Adapters` |
| `duplicateNodeIds`, `danglingLinks`, `isolatedNodes` | graph queries | `.Adapters` |
| `validate`, `parseGraphChecked`, `decodeGraphChecked` | refuse duplicates and dangling links | `.Diagnostics` |
| `report`, `diagnose`, `unrecognisedKeys`, `fieldHints` | what a document glossed over | `.Diagnostics` |
| `attribute`, `metadataValue` | typed reads from the attribute bags | root |

### Direction

`directed` decodes to a `Direction`: `Directed` for `true`, `Undirected`
for `false`, and `Unstated` when the key is absent, as it is in every
plain D3 file. It is three-valued rather than a `Boolean` with a default
because a document that says nothing has not said "directed", and a
default either way would have the adapters act on a claim the document
never made. `printDirection` gives `"directed"`, `"undirected"` or
`"unstated"`.

Every adapter honours a stated direction: it represents it faithfully or
refuses it. For `Unstated` there is one rule — **never act on a claim the
document did not make** — so no adapter adds reverse edges for an unstated
document (it did not say they exist), `toGraph` does not refuse one (it did
not say it is directed), and `directedGraph`, the only way into `toDAG`,
does refuse one (it did not say its links run one way).

| Adapter | `Directed` | `Undirected` | `Unstated` |
|---------|------------|--------------|------------|
| `toGraph` | refused (`DirectedDocument`) | converts | converts |
| `toWeightedDigraph` | one edge per link | each link both ways | one edge per link |
| `toSimpleGraph` | one edge per link | each link both ways | one edge per link |
| `directedGraph` (then `toDAG`) | accepted, then checked for cycles | refused (`UndirectedDocument`) | refused (`UnstatedDirection`) |
| `toSim` and friends | not consulted | not consulted | not consulted |

- `toGraph` refuses `Directed` with `DirectedDocument` (`GraphRefusal`,
  printed by `printGraphRefusal`). `Data.Graph.Types.Graph` is undirected
  by construction: `mkGraph` records every edge both ways, `updateWeight`
  updates both, and the pathfinding over it walks either way. There is no
  directed constructor to build instead, so converting a directed document
  would silently let paths run against its links. An unstated direction is
  not one `Graph` can lose, so `Unstated` converts.
- `toDAG` requires a direction **by type**: it takes a `DirectedGraph`,
  not a `GraphJSON`, and `directedGraph :: GraphJSON -> Either
  DirectionRefusal DirectedGraph` is the only way to make one (the
  constructor is not exported; `fromDirectedGraph` gives the document
  back). `directedGraph` accepts `Directed` and refuses `Undirected` with
  `UndirectedDocument`, since an undirected graph has no acyclic reading,
  and `Unstated` with `UnstatedDirection`, since an acyclic reading is a
  claim about which way the links run that the document has not made:
  `miserables.json` is undirected co-occurrence, and would otherwise pass
  as a DAG. `printDirectionRefusal` says how to state the direction.
  `toDAG :: DirectedGraph -> Either (DAGError String) (DAG String Number)`
  then checks only for cycles: `CycleDetected cycle`, printed by
  `printDAGError`. To go from a document in one expression, map both
  errors to one type, for example
  `lmap printDirectionRefusal (directedGraph graph) >>= lmap printDAGError <<< toDAG`.
- `toWeightedDigraph` and `toSimpleGraph` add the reverse of each link
  only for `Undirected` (a self loop stays one edge). Doubling an unstated
  document would invent edges it never wrote.
- `toSim` and friends: direction is irrelevant to the force layout, so it
  is not consulted; links keep the `source` and `target` they were written
  with, and an undirected document is not doubled.

To read a document otherwise than it says, say so at the call site:
`toGraph graph { directed = Undirected }` for a directed one, or
`toSimpleGraph graph { directed = Undirected }` for a D3 file whose links
you know are undirected and whose components or bridges you want, or
`directedGraph graph { directed = Directed }` for one whose links you know
run from `source` to `target`.

The wire format is a **boundary** contract, not an internal one. Hylograph's
graph types stay plural and polymorphic on purpose — `WeightedDigraph node
weight` works over any node type, `DAG` encodes acyclicity in its
constructor. These adapters carry JSON inward; they do not ask the rest of
the ecosystem to speak JSON.

### `key` is the wire id; `id` is the simulation index

`toSim` produces `SimulationNode` — the type `Sim.setNodes` accepts —
which already has an `id :: Int` of its own, the node's position in the
array. So the wire format's string id lives in `key`:

```purescript
type DefaultNode = SimulationNode ( key :: String, label :: String )
-- { id :: Int, x, y, vx, vy, fx, fy, key :: String, label :: String }
```

`key` is what your data called the node; `id` is where it sits in the
array. Use `key` for join keys and `id` for anything the simulation
addresses.

If you have met `Hylograph.ForceEngine.Types.SimNode` (with `index`
instead of `id`, and no `fx`/`fy`): it was a different type, could not be
fed to `setNodes`, and was removed in `hylograph-simulation` 0.6.0.

### Two things `resolveLinks` exists to stop you reinventing

**Id-to-index resolution.** The simulation's `Link Int` addresses nodes by `Int` index while
every sane wire format addresses them by string id. Getting the mapping
wrong raises no error — links silently vanish or point at the wrong nodes.
`resolveLinks` returns what it could not resolve.

**Initial positions.** D3 seeds unpositioned nodes on a phyllotaxis spiral,
but only for nodes whose `x`/`y` are absent or `NaN`. `SimulationNode` is a
closed record, so those fields cannot be omitted — and seeding every node
at the origin makes the first tick degenerate. `toSim` lays the nodes out
on a phyllotaxis spiral using `phyllotaxis` from `hylograph-layout`. It is
not D3's spiral exactly: D3's has a fixed 10px step and is centred on the
origin, while this one is scaled to fill the viewport and, for `toSim` and
`toSimIn`, centred on the viewport's centre `(width/2, height/2)`. If your
centre force sits at the origin, as in D3's own examples, use
`toSimAround`, which centres the same spiral on `(0, 0)`.

## Known limitations

- **`toWeightedDigraph` and `toDAG` drop isolated nodes.**
  `WeightedDigraph` builds its node set from edges, and its public API as
  of `hylograph-graph` 0.3.0 has no `addNode`, so a node with no incident
  links cannot be represented. `toGraph` does not have this problem — it
  takes the node set explicitly. The test suite asserts the current
  behaviour, so if `hylograph-graph` gains `addNode` the failing test is
  the prompt to fix this.
- **Duplicate node ids resolve to the last occurrence.** `toSim` reports
  them in `duplicates`; check with `duplicateNodeIds` before doing
  anything else index-based, or decode with `parseGraphChecked`.

## For contributors: codecs are values here

JSON handling in this ecosystem uses `purescript-codec-argonaut` codec
*values*, not `EncodeJson`/`DecodeJson` instances. The reasoning is entry
127 of *The Elements of PureScript Style*:

<https://afcondon.github.io/elements-of-purescript-style/#entry-127>

Briefly: instances invite orphans across package boundaries, make the
active encoding invisible at the call site, and allow only one encoding per
type. For a package whose entire job is publishing a wire contract, a
fourth reason dominates — a codec is bidirectional by construction, so
`encodeGraph` is a real reference implementation an external producer can
validate against. Two hand-written functions would eventually disagree.

None of that is visible from `parseGraph`, and that is deliberate.

### One trap worth knowing

`Data.Codec.Argonaut.Common.foreignObject` does **not** encode a JSON
object — despite the name it encodes an `Object` as an array of
two-element key/value arrays. The attributes bags here use `CA.jobject`,
which encodes a real object. `testAttributesAreObjects` guards this.

## Worked example

`examples/force-graph/` goes from a `.json` file to a rendered
force-directed graph in about 100 lines, most of which is SVG attributes.

```bash
spago bundle -p hylograph-graph-json-example
cd examples/force-graph && python3 -m http.server 8811
# then open http://localhost:8811/
```

Edit `examples/force-graph/graph.json` and reload. The lines that matter
are `parseGraph`, `toSimIn`, and the `sim.unresolved` and `sim.duplicates`
checks — put a link to an undeclared node in the file and the console
tells you, rather than the link quietly vanishing. Each link is drawn as
wide as the square root of its weight, so a D3 file dropped in (Les
Misérables, say) shows its `value`s.

## Checking your output: `graph-json-check`

If you are writing an emitter, this is the tightest feedback loop
available, and it needs no PureScript:

```bash
spago bundle -p hylograph-graph-json-cli
node cli/graph-json-check.js path/to/your-graph.json
```

```
graph-json-check  broken.json

  nodes       4
  links       3
  directed    yes
  weighted    yes (2 distinct, 1.0 to 3.0)

  problems
    duplicate node ids (1)  a
    dangling links (1)      a -> ghost

  notes
    unrecognised graph keys directd
    unrecognised link keys  wieght (1)
    isolated nodes          lonely
    self loops              b -> b

  FAILED
```

`directed` reads `yes`, `no`, or `unstated` for a document with no
`directed` key (any plain D3 file).

Exit code is 0 when the document decodes with no data problems, 1 when it
does not decode or has dangling links or duplicate node ids — so it drops
straight into CI.

**The `notes` section is the reason this tool exists.** Because the format
absorbs unrecognised keys rather than rejecting them, a misspelled field
name cannot produce an error: `wieght` lands in `attributes` and the link's
weight quietly takes its default. Neither absorbing nor rejecting can be
the right default — strict rejection would break the first time a producer
added a field — so the resolution is to make the tolerance *visible*.
Nothing else in the pipeline will ever mention that key.

Notes are reported, never failed: `group` on a node is a legitimate
extension, and only you can say which of the two you meant.

`weighted` says whether the weights say anything: `no (every link 1.0)`
for a file whose weights all took the default, which is worth seeing when
the producer meant otherwise. `unrecognised graph keys` lists top-level
keys the format kept in `metadata` rather than read. A `hints` section
appears when it has something to say: absorbed keys that look like a field
the item does not set — `name` for a node's `label`, a `weight` declared
inside `attributes` — with a sentence on each (`Report.fieldHints`,
`printFieldHint`).

For programmatic use — gating CI on structure rather than parsing this
output — call `Hylograph.Graph.JSON.Diagnostics.diagnose` (or `report`)
and `hasProblems` directly, or `validate`. The CLI is only a renderer over
the `Report`; its problems section is `printProblems`, the same text
`printCheckFailure` gives for a graph `validate` refuses.

## Development

```bash
spago build
spago test                                    # from the package root; tests read examples/
spago bundle -p hylograph-graph-json-cli      # builds cli/graph-json-check.js
spago bundle -p hylograph-graph-json-example  # builds examples/force-graph/app.js
```

The checker lives in the `cli/` workspace package rather than in the
library so that `hylograph-graph-json` keeps its node-free dependency set —
a browser consumer should not pull `node-fs` transitively. All the analysis
is in the library's pure `Diagnostics` module; only argument handling and
rendering are in `cli/`.
