-- | Hylograph.Graph.JSON.Diagnostics
-- |
-- | A structured report on a candidate graph document: does it decode, and
-- | what is questionable about it if it does.
-- |
-- | This exists because the format is deliberately tolerant. `decodeGraph`
-- | unwraps JGF wrappers, accepts `edges` for `links`, flattens id-keyed
-- | node objects, and folds unrecognised keys into `attributes` — all so
-- | that a producer is not rejected over spelling. The cost of that
-- | tolerance is that a genuine mistake can pass quietly: write `wieght`
-- | instead of `weight` and the value lands in `attributes` while the
-- | weight silently takes its default.
-- |
-- | Neither absorbing nor rejecting can be the right default — strict
-- | rejection would break forward compatibility the first time a producer
-- | added a field. So the resolution is to make the tolerance *visible*.
-- | `report` tells you exactly what was absorbed, what dangles, and what
-- | is duplicated, and the CLI in `cli/` renders it for people who do not
-- | write PureScript.
-- |
-- | The report is pure and structured: consumers wanting to gate CI on it
-- | should use `report` and `hasProblems` directly rather than parsing the
-- | CLI's output.
module Hylograph.Graph.JSON.Diagnostics
  ( KeyCount
  , Report
  , report
  , hasProblems
  , unrecognisedKeys
  , isolatedNodes
  , selfLoops
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as J
import Data.Array as Array
import Data.Either (Either)
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Hylograph.Graph.JSON (GraphJSON, LinkJSON, decodeGraph, linkFieldNames, nodeFieldNames, normaliseStructure)
import Hylograph.Graph.JSON.Adapters (danglingLinks, duplicateNodeIds, nodeIds)

-- | How many items carried a given unrecognised key.
type KeyCount = { key :: String, count :: Int }

-- | Everything worth saying about a candidate document.
-- |
-- | `duplicateIds` and `dangling` are data problems — see `hasProblems`.
-- | The rest are legal but worth seeing: absorbed keys are as likely to be
-- | a typo as a deliberate extension, and only the producer can tell which.
type Report =
  { nodeCount :: Int
  , linkCount :: Int
  , directed :: Boolean
  , duplicateIds :: Array String
  , dangling :: Array LinkJSON
  , isolated :: Array String
  , selfLoops :: Array LinkJSON
  , absorbedNodeKeys :: Array KeyCount
  , absorbedLinkKeys :: Array KeyCount
  }

-- | Decode a candidate document and describe it.
-- |
-- | Takes raw `Json` rather than a decoded `GraphJSON` because the
-- | absorbed-key analysis has to look at the document before absorption
-- | happens.
report :: Json -> Either String Report
report raw = do
  g <- decodeGraph raw
  let absorbed = unrecognisedKeys raw
  pure
    { nodeCount: Array.length g.nodes
    , linkCount: Array.length g.links
    , directed: g.directed
    , duplicateIds: duplicateNodeIds g
    , dangling: danglingLinks g
    , isolated: isolatedNodes g
    , selfLoops: selfLoops g
    , absorbedNodeKeys: absorbed.nodes
    , absorbedLinkKeys: absorbed.links
    }

-- | Whether the report contains anything that should fail a check.
-- |
-- | Duplicated ids and dangling links only: both silently corrupt an
-- | index-addressed rendering. Absorbed keys, isolated nodes and self
-- | loops are legal and reported for inspection, not judged.
hasProblems :: Report -> Boolean
hasProblems r = not (Array.null r.duplicateIds) || not (Array.null r.dangling)

-- | Keys appearing on nodes or links that this format does not recognise,
-- | with the number of items carrying each, sorted by descending count.
-- |
-- | These are not errors — they are preserved in `attributes`. They are
-- | reported because this is where a misspelled field name shows up, and
-- | nothing else in the pipeline will mention it.
unrecognisedKeys :: Json -> { nodes :: Array KeyCount, links :: Array KeyCount }
unrecognisedKeys raw =
  { nodes: tally "nodes" nodeFieldNames
  , links: tally "links" linkFieldNames
  }
  where
  structured = normaliseStructure raw

  items key = fromMaybe [] do
    obj <- J.toObject structured
    Object.lookup key obj >>= J.toArray

  tally key known =
    Array.sortBy (\a b -> compare b.count a.count)
      $ map (\(Tuple k count) -> { key: k, count })
      $ Map.toUnfoldable
      $ foldl bump Map.empty (items key)
    where
    bump acc item = foldl (\m k -> Map.insertWith (+) k 1 m) acc (unknownOf item)
    unknownOf item = fromMaybe [] do
      fields <- J.toObject item
      pure $ Array.filter (\k -> not (Array.elem k known)) (Object.keys fields)

-- | Node ids with no incident link in either direction.
-- |
-- | Legal, and `toGraph` preserves them — but `toWeightedDigraph` and
-- | `toDAG` cannot represent them, so it is worth knowing they are there.
isolatedNodes :: GraphJSON -> Array String
isolatedNodes g = Array.filter (\id -> not (Set.member id touched)) (nodeIds g)
  where
  touched = Set.fromFoldable (map _.source g.links <> map _.target g.links)

-- | Links whose source and target are the same node. Legal, frequently a
-- | producer bug, and degenerate under most layouts.
selfLoops :: GraphJSON -> Array LinkJSON
selfLoops g = Array.filter (\l -> l.source == l.target) g.links
