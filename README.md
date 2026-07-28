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

> **Status.** Not yet published to the PureScript registry. The format is
> settled enough to emit against; the intent is to publish once a real
> emitter has exercised it, so that the first published version means
> something. If something here is awkward to produce, now is exactly the
> time to say so.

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
| `links[].weight` | no | `1.0` | Total field, not a `Maybe` — see below. |
| `links[].relation` | no | absent | Edge-kind label. |
| `links[].attributes` | no | `{}` | Free-form JSON object. |
| `directed` | no | `true` | Follows the JGF default. |
| `metadata` | no | `{}` | Free-form JSON object. |

Absent optional fields decode to their defaults; defaults are omitted again
on encode rather than written back out. An explicit `null` is a decode
error, not a synonym for absent — this is a contract, and `null` almost
always means a producer bug.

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

`decodeGraph` normalises four divergences before decoding, so a JGF-ish or
plain-D3 producer works without changes:

1. A top-level `{ "graph": { ... } }` wrapper is unwrapped — but only when
   the inner object carries `nodes`. See below.
2. `edges` is accepted in place of `links`.
3. `nodes` as an id-keyed object becomes an array, with each key injected
   as the node's `id`.
4. **Unrecognised keys on a node or link are folded into that item's
   `attributes`** rather than dropped.

`examples/example-graph-jgf.json` exercises the first three;
`examples/example-graph-extra-fields.json` exercises the fourth;
`examples/example-graph-networkx.json` exercises the guard on the first.
Encoding always emits the canonical shape above.

**Why rule 1 is guarded.** Two formats use `graph` for different things.
JGF means the wrapper. networkx's `node_link_data()` — the de facto
interchange shape in Python — means the graph-level *attribute bag*, and
emits it unconditionally, almost always empty:

```json
{ "directed": true, "multigraph": false, "graph": {},
  "nodes": [ ... ], "edges": [ ... ] }
```

Unwrapping that leaves `{}`, and the decode fails on a missing `nodes`
while the `nodes` array is sitting right there in the file. A genuine JGF
wrapper always carries `nodes`, so requiring it costs nothing and makes
every networkx document work as-is.

Rule 4 matters more than it looks. A record codec silently ignores fields
it does not know about, so `{ "id": "a", "group": 1 }` — far and away the
most common node shape in the wild — would otherwise decode to a node with
no `group` and no complaint. Quiet data loss is the failure mode this
package exists to prevent, so foreign fields are preserved where the format
says such fields live. A declared `attributes` object wins over an absorbed
key of the same name.

This is deliberately not byte-round-tripping: flat input re-encodes in
nested form. The *value* survives, which is the property that matters.

### Structured errors

`parseGraph` and `decodeGraph` return `Either String` because that is what
the common case wants. No structure is lost — `decodeGraph` is exactly
`CA.decode graphCodec <<< normaliseJson` with the error rendered, and both
halves are exported. When you want the `JsonDecodeError` itself, compose
them:

```purescript
CA.decode graphCodec (normaliseJson json) :: Either JsonDecodeError GraphJSON
```

> **Node order matters.** Simulation node indices derive from the order of
> the `nodes` array. An id-keyed `nodes` object has no guaranteed ordering,
> so a graph supplied that way may get different indices run to run. If you
> care about stable indices, emit `nodes` as an array.

## Getting a graph in

```purescript
import Hylograph.Graph.JSON (parseGraph)
import Hylograph.Graph.JSON.Sim (toSim)

main = do
  text <- readTextFile UTF8 "graph.json"
  case parseGraph text of
    Left err -> Console.error err
    Right graph -> do
      let sim = toSim graph
      Sim.setNodes sim.nodes simulation
      Sim.setLinks sim.links simulation
```

That is the whole path. Errors are plain `String`s; you do not need to know
what a codec is, and nothing above mentions one.

`toSim` gives nodes carrying `id` and `label`, seeded on a phyllotaxis
spiral (see below), and links already resolved to indices.

**Check `sim.unresolved`.** It holds every link naming a node the input
never declared. It is deliberately not empty-or-crash: bad references are a
data problem you should see, not something for a library to guess at.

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
  pure $ fromParts { directed: true, nodes, links }
```

`fromParts` takes a record rather than positional arguments so `directed`
cannot be transposed with anything else. The result is an ordinary
`GraphJSON` — every adapter below works on it unchanged.

## Adapters

| Function | Target | Module |
|----------|--------|--------|
| `toSim` / `toSimIn` | `SimNode` + `RawLink` for the force engine | `.Sim` |
| `resolveLinks` | id→index resolution, standalone | `.Sim` |
| `toGraph` | `Data.Graph.Types.Graph` | `.Adapters` |
| `toWeightedDigraph` | `Data.Graph.Weighted.WeightedDigraph String Number` | `.Adapters` |
| `toDAG` | `Data.Graph.Weighted.DAG`, failing on cycles | `.Adapters` |
| `duplicateNodeIds`, `danglingLinks` | validation | `.Adapters` |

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

Beware the similarly-named `Hylograph.ForceEngine.Types.SimNode`: it is a
*different* type serving the direct force-function path, with `index`
instead of `id` and no `fx`/`fy`. It is not what the managed simulation
consumes.

### Two things `resolveLinks` exists to stop you reinventing

**Id-to-index resolution.** `RawLink` addresses nodes by `Int` index while
every sane wire format addresses them by string id. Getting the mapping
wrong raises no error — links silently vanish or point at the wrong nodes.
`resolveLinks` returns what it could not resolve.

**Initial positions.** D3 seeds unpositioned nodes on a phyllotaxis spiral,
but only for nodes whose `x`/`y` are absent or `NaN`. `SimNode` is a closed
record, so those fields cannot be omitted — and seeding every node at the
origin makes the first tick degenerate. `toSim` lays the nodes out on the
same spiral using `phyllotaxis` from `hylograph-layout`.

## Known limitations

- **`toWeightedDigraph` and `toDAG` drop isolated nodes.**
  `WeightedDigraph` builds its node set from edges, and its public API as
  of `hylograph-graph` 0.3.0 has no `addNode`, so a node with no incident
  links cannot be represented. `toGraph` does not have this problem — it
  takes the node set explicitly. The test suite asserts the current
  behaviour, so if `hylograph-graph` gains `addNode` the failing test is
  the prompt to fix this.
- **Duplicate node ids resolve to the last occurrence.** Check with
  `duplicateNodeIds` before doing anything index-based.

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

Edit `examples/force-graph/graph.json` and reload. The three lines that
matter are `parseGraph`, `toSimIn`, and the `sim.unresolved` check — put a
link to an undeclared node in the file and the console tells you, rather
than the link quietly vanishing.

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

  problems
    duplicate node ids      a
    dangling links (1)      a -> ghost

  notes
    unrecognised link keys  wieght (1)
    isolated nodes          lonely
    self loops              b -> b

  FAILED
```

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

For programmatic use — gating CI on structure rather than parsing this
output — call `Hylograph.Graph.JSON.Diagnostics.report` and `hasProblems`
directly. The CLI is only a renderer over them.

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
