# Changelog

## Unreleased

### Added

- **`Hylograph.Graph.JSON.Read`**: a graph read from a file together with
  what the file wrote for each link's weight (`AsRead`), so a consumer
  can tell a link that states no weight from one that states 1, and can
  read the digits as written instead of the double they became.
  `fromJson` and `fromJsonValue` fail exactly where `parseGraph` and
  `decodeGraph` do; `statedWeights` gives the weights alone.
- **`fromCsv`**: a reader for a list of links, one to a line (source,
  target, optional value, further columns kept as attributes), with
  quoted fields, an optional header, and semicolons or tabs where there
  are no commas. It refuses only text that is not a list of links
  (`CsvFailure`); it judges nothing about the graph.
- **`fromSankeyMatic`**: a reader for the text SankeyMATIC takes and
  saves (`Source [Amount] Target`). Colours are kept as attributes;
  settings, moves and comments are passed over; the signs for an amount
  SankeyMATIC works out itself (`*`, `?`) are given as the weight's text
  and nothing is worked out. It refuses only a line that is none of
  these (`SankeyMaticFailure`).
- `fromCsv` refuses text whose first line plainly names columns that
  are not the ends of a link (`OtherColumns`): rows of a table, which
  it would otherwise have read as links, the header among them. A first
  link whose value is not a number, over others whose values are, is
  refused the same way, and the sentence covers both where the first
  line is a source, a target and a value; otherwise it speaks of a table
  only.
- Dependency: `numbers`.

Nothing existing changed.

## 0.2.1

Admits hylograph-simulation 3.0.0: the range is now `>=0.1.0 <4.0.0`. The
source is unchanged; it compiles against simulation 2.0.3 and 3.0.0 alike.

## 0.2.0

A breaking release, made before the package was announced and while
nothing outside its own workspace took 0.1.0. The wire format is unchanged
except that more documents now decode, and decode with less loss; the
PureScript API changed. It folds in the 0.1.1 work, which was prepared
but never published.

The faults behind it were found by adopting 0.1.0 in five real places
(the polyglot site's Les Misérables tour and loading-data how-to, and the
graph-decomposition, force-territories and force-downhill demos) and in a
new `graph-json` demo.

### Breaking

- **Decode failures are values.** `parseGraph`, `decodeGraph`,
  `decodeNodes`, `decodeLinks`, `Diagnostics.report` and
  `Diagnostics.diagnose` fail with a `DecodeFailure` instead of a `String`:
  `NotJson`, `SeveralGraphs`, `NodesInsideAndOutside`, `BesideWrapper`, or
  `Malformed { explanation, detail }`, where `detail` is the codec's
  `JsonDecodeError` (with its path) and `explanation` a
  `Maybe Explanation` naming a common producer mistake (`NullField`,
  `NumericNodeId`, `NamedNotIdentified`, `IndexAddressedLink`,
  `ResolvedNodeObject`) and where it is (`Location`, `Endpoint`).
  `printDecodeFailure` gives the sentence 0.1 returned:
  `lmap printDecodeFailure (parseGraph text)`.
- **D3's `value` is read as `weight`** when a link has no `weight`, so
  `miserables.json` arrives weighted. When a link has both, `weight` wins
  and `value` stays in `attributes`. A non-numeric `value` is left in
  `attributes`. `fieldHints` no longer treats `value` as a look-alike.
- **`directed` is three-valued**: `GraphJSON.directed :: Direction`, with
  `Directed` (`true`), `Undirected` (`false`) and `Unstated` (the key is
  absent, as in every plain D3 file), printed by `printDirection`. 0.1
  decoded an absent key as `true`, so a D3 file claimed a direction it
  never stated. On the wire: an absent `directed` now means unstated, a
  stated one is always written (0.1 omitted `true`), and `Unstated` omits
  the key, so all three round-trip. `fromParts`, `emptyGraph` (now
  `Unstated`) and `Report.directed` take the new type; the CLI prints
  `yes`, `no` or `unstated`. A `directed` beside a `graph` wrapper is
  carried inside when the inside has none (0.1.1 refused
  `{"directed": false, "graph": {...}}` as disagreeing with the inside's
  default); the two contradicting is still refused.
- **The adapters honour `directed`**, by one rule for `Unstated`: never
  act on a claim the document did not make.
  `toWeightedDigraph` adds the reverse edge for each link of an
  `Undirected` document (a self loop stays one edge); `Directed` and
  `Unstated` get one edge per link.
- **`toDAG` requires a directed graph by type**:
  `toDAG :: DirectedGraph -> Either (DAGError String) (DAG String Number)`.
  `DirectedGraph` is a witness whose constructor is not exported; the
  only way to make one is
  `directedGraph :: GraphJSON -> Either DirectionRefusal DirectedGraph`,
  which accepts `Directed` and refuses `Undirected`
  (`UndirectedDocument`) and `Unstated` (`UnstatedDirection`), and
  `fromDirectedGraph` gives the document back. 0.1 read every document
  as directed, so `miserables.json`, undirected co-occurrence with no
  `directed` key, passed as a DAG. A document whose links you know run
  from `source` to `target` says so at the call site:
  `directedGraph graph { directed = Directed }`. `toDAG` then checks only
  for cycles. To go from a document in one expression:
  `lmap printDirectionRefusal (directedGraph g) >>= lmap printDAGError <<< toDAG`.
- **`toGraph` refuses `Directed`**, returning `Either GraphRefusal Graph`
  (`DirectedDocument`): `Data.Graph.Types.Graph` is undirected by
  construction and has no directed constructor, so a directed document
  would lose its direction. `Undirected` and `Unstated` convert, so a D3
  file goes straight in. `toSimpleGraph` adds reverse edges only for
  `Undirected`; for a D3 file whose links you know are undirected, say
  `toSimpleGraph graph { directed = Undirected }`. Printers:
  `printGraphRefusal`, `printDirectionRefusal`, `printDAGError`.
- **Unrecognised top-level keys are kept in `metadata`**, as item keys are
  kept in `attributes`, a declared `metadata` key winning on a clash. 0.1
  dropped them, so a typo such as `directd`, NetworkX's `multigraph`, or
  an `edges` beside `links` vanished.
- **`SimGraph` gains `duplicates`**: the node ids declared more than once,
  beside `unresolved`.
- **`Report` gains `graph`** (the decoded graph), **`absorbedGraphKeys`**
  (the top-level keys folded into `metadata`) and **`fieldHints`**.
  `diagnose :: String -> Either DecodeFailure Report` replaces 0.1.1's
  `{ graph, report }` result; `report` takes `Json` as before.
  `unrecognisedKeys` returns `{ graph, nodes, links }`.
- **`decodeNodes` and `decodeLinks` absorb unknown keys** and apply the
  JGF `metadata` and D3 `value` aliases, as `decodeGraph` does. In 0.1.0 a
  node's `group` survived `decodeGraph` but was dropped by `decodeNodes`.
- **`validate` fails with `DataProblems`** (`{ duplicateIds, dangling }`),
  and `parseGraphChecked` with `CheckFailure`
  (`DoesNotDecode DecodeFailure | HasDataProblems DataProblems`), printed
  by `printCheckFailure`. `decodeGraphChecked` is new: the same check for
  JSON already parsed.

### Removed

- `Diagnostics.unrecognisedTopLevelKeys` (0.1.1, unpublished): the keys
  are now kept, and listed as `Report.absorbedGraphKeys` and
  `(unrecognisedKeys json).graph`.
- `Diagnostics.isolatedNodes`: it lives in `Adapters`. 0.1.1 re-exported
  it from `Diagnostics` only for 0.1.0's sake.
- The advice to compose `CA.decode graphCodec <<< normaliseJson` to get a
  `JsonDecodeError`: `Malformed` carries it.

### Added (prepared as 0.1.1, never published)

- A top-level `graph` object is unwrapped only when the top level has no
  `nodes`; beside top-level `nodes` (NetworkX `node_link_data`) its keys
  are folded into `metadata`. A wrapper with siblings that unwrapping
  would discard is refused, as is `nodes` both inside and outside it.
  0.1.0 unwrapped always, refusing NetworkX and silently dropping a
  sibling `links`.
- `toSimWith` with `SimBuilders` (`NodeSeed`, `ResolvedLink`,
  `defaultNode`, `defaultLink`) and `resolveLinksWith`, so node and link
  attributes survive into the simulation.
- `toSimAround` and `Seeding` (`CentredIn | CentredOnOrigin`): the seed
  spiral centred on the origin, as D3 seeds, for a centre force at
  `(0, 0)`.
- `Adapters.toSimpleGraph`, keeping document order and isolated nodes.
- `Diagnostics.validate`, `parseGraphChecked` and `printProblems` (now
  shared with the CLI); `diagnose`.
- `Diagnostics.fieldHints` and `printFieldHint`: absorbed keys that look
  like a recognised field (`name` for `label`, a `weight` inside
  `attributes`).
- Plain-language explanations for numeric ids, d3 v3 index-addressed
  links and `name`d nodes, `null` for an absent field, and links already
  resolved into node objects.
- `attribute` and `metadataValue`: typed reads from the attribute bags.
- `isolatedNodes` exported from `Adapters`.
- The CLI lists unknown top-level keys. (In 0.2.0 it also reports whether
  a document is weighted, and reads everything from one `diagnose`.)

### Fixed (prepared as 0.1.1)

- `examples/example-graph-jgf.json` kept a 2.5 weight inside `metadata`,
  where it was not read; it is on the edge now, so the file is the same
  graph as the canonical example.
- The README said plain D3 files work "without changes" (they lost
  `value`), that the seed spiral was D3's (it was centred on the
  viewport), and that the package was not yet published. It now
  documents the `null` rule, `id` versus `key`, and (in 0.2.0) the
  three values of `directed`.
- Lower bounds widened: `hylograph-layout >=0.1.0`,
  `hylograph-simulation >=0.1.0`. Checked by compiling the 0.2.0 source
  and passing its whole test suite against `hylograph-graph` 0.3.0,
  `hylograph-layout` 0.1.0 and `hylograph-simulation` 0.1.0 (with
  `hylograph-selection` 0.1.1 and `hylograph-transitions` 0.1.0) in
  package set 80.8.0. That combination is reachable only through a
  package set: the registry solver cannot pick `hylograph-layout` below
  0.3.0 or `hylograph-simulation` below 0.5.0 beside `hylograph-graph`
  0.3, whose older releases those take. The lowest solvable combination
  (`hylograph-graph` 0.3.0, `hylograph-layout` 0.3.0,
  `hylograph-simulation` 0.5.0, `hylograph-selection` 0.5.1,
  `hylograph-transitions` 0.1.0) compiles as well. New dependencies:
  `integers`, `strings`.

## 0.1.0

First release: the `GraphJSON` wire format and codec, JGF tolerance,
absorption of unknown item keys into `attributes`, adapters to `Graph`,
`WeightedDigraph`, `DAG` and the force simulation, `Diagnostics`, and the
`graph-json-check` CLI.
