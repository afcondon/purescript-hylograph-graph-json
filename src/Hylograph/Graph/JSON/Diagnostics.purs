-- | Hylograph.Graph.JSON.Diagnostics
-- |
-- | A structured report on a candidate graph document: does it decode, and
-- | what is questionable about it if it does.
-- |
-- | This exists because the format is deliberately tolerant. `decodeGraph`
-- | unwraps JGF wrappers, accepts `edges` for `links` and D3's `value` for
-- | `weight`, flattens id-keyed node objects, and folds unrecognised keys
-- | into `attributes` (or, at the top level, `metadata`) — all so that a
-- | producer is not rejected over spelling. The cost of that tolerance is
-- | that a genuine mistake can pass quietly: write `wieght` instead of
-- | `weight` and the value lands in `attributes` while the weight silently
-- | takes its default.
-- |
-- | Neither absorbing nor rejecting can be the right default — strict
-- | rejection would break forward compatibility the first time a producer
-- | added a field. So the resolution is to make the tolerance *visible*.
-- | `report` tells you exactly what was absorbed, what dangles, and what
-- | is duplicated, and the CLI in `cli/` renders it for people who do not
-- | write PureScript.
-- |
-- | The report is pure and structured, and carries the decoded graph, so a
-- | page that both reports on a document and draws it decodes once.
-- | Consumers wanting to gate CI on it should use `report` and
-- | `hasProblems` directly rather than parsing the CLI's output.
module Hylograph.Graph.JSON.Diagnostics
  ( KeyCount
  , Report
  , report
  , diagnose
  , hasProblems
  , DataProblems
  , validate
  , CheckFailure(..)
  , parseGraphChecked
  , decodeGraphChecked
  , printCheckFailure
  , printProblems
  , unrecognisedKeys
  , Collection(..)
  , Placement(..)
  , FieldHint
  , fieldHints
  , printFieldHint
  , selfLoops
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as J
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Hylograph.Graph.JSON (DecodeFailure(..), Direction, GraphJSON, LinkJSON, decodeGraph, linkFieldNames, nodeFieldNames, normaliseStructure, printDecodeFailure, topLevelFieldNames)
import Hylograph.Graph.JSON.Adapters (danglingLinks, duplicateNodeIds, isolatedNodes)

-- | How many items carried a given unrecognised key.
type KeyCount = { key :: String, count :: Int }

-- | Everything worth saying about a candidate document, and the graph it
-- | decoded to.
-- |
-- | `duplicateIds` and `dangling` are data problems — see `hasProblems`.
-- | The rest are legal but worth seeing: absorbed keys are as likely to be
-- | a typo as a deliberate extension, and only the producer can tell which.
-- | `absorbedGraphKeys` are the top-level keys folded into `metadata`
-- | (`multigraph`, or a typo such as `directd`); `absorbedNodeKeys` and
-- | `absorbedLinkKeys` those folded into each item's `attributes`.
type Report =
  { graph :: GraphJSON
  , nodeCount :: Int
  , linkCount :: Int
  , directed :: Direction
  , duplicateIds :: Array String
  , dangling :: Array LinkJSON
  , isolated :: Array String
  , selfLoops :: Array LinkJSON
  , absorbedGraphKeys :: Array String
  , absorbedNodeKeys :: Array KeyCount
  , absorbedLinkKeys :: Array KeyCount
  , fieldHints :: Array FieldHint
  }

-- | Decode a candidate document and describe it.
-- |
-- | Takes raw `Json` rather than a decoded `GraphJSON` because the
-- | absorbed-key analysis has to look at the document before absorption
-- | happens. The graph is in the report as `graph`.
report :: Json -> Either DecodeFailure Report
report raw = describe raw <$> decodeGraph raw

-- | `report` from text: what `parseGraph` is to `decodeGraph`.
diagnose :: String -> Either DecodeFailure Report
diagnose text = lmap NotJson (jsonParser text) >>= report

describe :: Json -> GraphJSON -> Report
describe raw g =
  let
    absorbed = unrecognisedKeys raw
  in
    { graph: g
    , nodeCount: Array.length g.nodes
    , linkCount: Array.length g.links
    , directed: g.directed
    , duplicateIds: duplicateNodeIds g
    , dangling: danglingLinks g
    , isolated: isolatedNodes g
    , selfLoops: selfLoops g
    , absorbedGraphKeys: absorbed.graph
    , absorbedNodeKeys: absorbed.nodes
    , absorbedLinkKeys: absorbed.links
    , fieldHints: fieldHints raw
    }

-- | Whether the report contains anything that should fail a check.
-- |
-- | Duplicated ids and dangling links only: both silently corrupt an
-- | index-addressed rendering. Absorbed keys, isolated nodes and self
-- | loops are legal and reported for inspection, not judged.
hasProblems :: Report -> Boolean
hasProblems r = not (Array.null r.duplicateIds) || not (Array.null r.dangling)

-- | The two data problems `hasProblems` fails on. At least one array is
-- | non-empty whenever `validate` returns this.
type DataProblems = { duplicateIds :: Array String, dangling :: Array LinkJSON }

-- | Refuse a graph with data problems: duplicated node ids or dangling
-- | links, the two things `hasProblems` fails on. `printProblems` renders
-- | what is refused.
-- |
-- | `parseGraph` is lenient on purpose and leaves these to you; this is
-- | the one-call way to not leave them.
validate :: GraphJSON -> Either DataProblems GraphJSON
validate g =
  let
    problems = { duplicateIds: duplicateNodeIds g, dangling: danglingLinks g }
  in
    if Array.null problems.duplicateIds && Array.null problems.dangling then Right g
    else Left problems

-- | Why `parseGraphChecked` refused.
data CheckFailure
  = DoesNotDecode DecodeFailure
  | HasDataProblems DataProblems

-- No `Show`: a dangling `LinkJSON` carries `Json`, which has none. Use
-- `printCheckFailure`.
derive instance Eq CheckFailure

-- | `parseGraph` followed by `validate`.
parseGraphChecked :: String -> Either CheckFailure GraphJSON
parseGraphChecked text = lmap (DoesNotDecode <<< NotJson) (jsonParser text) >>= decodeGraphChecked

-- | `decodeGraph` followed by `validate`: `parseGraphChecked` for JSON
-- | already parsed (an Affjax `json` response, say).
decodeGraphChecked :: Json -> Either CheckFailure GraphJSON
decodeGraphChecked json = do
  graph <- lmap DoesNotDecode (decodeGraph json)
  lmap HasDataProblems (validate graph)

-- | A check failure as a message for a person.
printCheckFailure :: CheckFailure -> String
printCheckFailure = case _ of
  DoesNotDecode failure -> printDecodeFailure failure
  HasDataProblems problems ->
    "This graph has data problems that would corrupt an index-addressed rendering:\n"
      <> printProblems problems

-- | The data problems, one indented line per kind, the first few of each
-- | named: the block `graph-json-check` prints under "problems". Empty
-- | when there are none. Takes a `Report`, or any record carrying the
-- | same two fields.
printProblems
  :: forall r
   . { duplicateIds :: Array String, dangling :: Array LinkJSON | r }
  -> String
printProblems r = String.joinWith "\n" $ Array.catMaybes
  [ if Array.null r.duplicateIds then Nothing
    else Just (problemLine ("duplicate node ids (" <> show (Array.length r.duplicateIds) <> ")") (summarise r.duplicateIds))
  , if Array.null r.dangling then Nothing
    else Just (problemLine ("dangling links (" <> show (Array.length r.dangling) <> ")") (summarise (map describeLink r.dangling)))
  ]
  where
  problemLine label value = "    " <> padTo 24 label <> value

-- | Join, truncating long lists: the count is reported alongside.
summarise :: Array String -> String
summarise xs =
  String.joinWith ", " (Array.take limit xs) <> more
  where
  limit = 8
  extra = Array.length xs - limit
  more = if extra > 0 then " … and " <> show extra <> " more" else ""

describeLink :: LinkJSON -> String
describeLink l = l.source <> " -> " <> l.target

padTo :: Int -> String -> String
padTo width s =
  s <> String.joinWith "" (Array.replicate (max 1 (width - String.length s)) " ")

-- | Keys this format does not recognise, which normalisation folds away:
-- | at the top level (into `metadata`), sorted; and on nodes and links
-- | (into `attributes`), with the number of items carrying each, sorted
-- | by descending count.
-- |
-- | These are not errors — they are preserved. They are reported because
-- | this is where a misspelled field name shows up, and nothing else in
-- | the pipeline will mention it. `report` includes them; this works on
-- | a document that does not decode, too.
-- |
-- | Looked for after the structural rewrites, so a `graph` wrapper's
-- | contents, `edges` and an aliased `value` are judged as `decodeGraph`
-- | sees them.
unrecognisedKeys
  :: Json
  -> { graph :: Array String, nodes :: Array KeyCount, links :: Array KeyCount }
unrecognisedKeys raw =
  { graph: fromMaybe [] do
      obj <- J.toObject structured
      pure $ Array.sort $ Array.filter (\k -> not (Array.elem k topLevelFieldNames)) (Object.keys obj)
  , nodes: tally "nodes" nodeFieldNames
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

-- =============================================================================
-- Field hints
--
-- An absorbed key is preserved, but a recognised field it was meant to be
-- is not set. `report` lists absorbed keys without judging them; these
-- pick out the ones that look like a field this format reads, so that a
-- node's `name`, or a `weight` nested one level too deep in `attributes`,
-- does not pass as a deliberate extension. (D3's `value` is not among
-- them: since 0.2.0 it is read as `weight`.)
-- =============================================================================

-- | Nodes or links.
data Collection = Nodes | Links

derive instance Eq Collection

instance Show Collection where
  show = case _ of
    Nodes -> "Nodes"
    Links -> "Links"

-- | Where the look-alike key was found.
data Placement
  -- | On the item itself, so it was absorbed into `attributes`
  -- | (`name` on a node).
  = AbsorbedFromItem
  -- | Declared inside the item's `attributes` (or JGF `metadata`), under a
  -- | name this format reads from the item itself (`weight`).
  | InsideAttributes

derive instance Eq Placement

instance Show Placement where
  show = case _ of
    AbsorbedFromItem -> "AbsorbedFromItem"
    InsideAttributes -> "InsideAttributes"

-- | `count` items in `collection` carry `key` where `field` was probably
-- | meant, and do not set `field` themselves.
type FieldHint =
  { collection :: Collection
  , placement :: Placement
  , key :: String
  , field :: String
  , count :: Int
  }

-- | Keys that look like a recognised field which the item does not set.
-- | Most frequent first. Hints, never errors: only the producer knows
-- | whether a link's `value` means its weight.
-- |
-- | Look-alikes on the item: `type` and `label` for a link's `relation`,
-- | `name` and `title` for a node's `label`, and any recognised name in a
-- | different case (`Weight`). Inside `attributes`: any recognised name at
-- | all. A link's `value` is not a look-alike: it is read as `weight`
-- | when the link has none, and kept in `attributes` beside a declared
-- | `weight` without comment.
fieldHints :: Json -> Array FieldHint
fieldHints raw =
  Array.sortBy (\a b -> compare b.count a.count)
    (hintsFor Nodes "nodes" nodeFieldNames nodeLookalikes <> hintsFor Links "links" linkFieldNames linkLookalikes)
  where
  structured = normaliseStructure raw

  items key = fromMaybe [] do
    obj <- J.toObject structured
    Object.lookup key obj >>= J.toArray

  hintsFor collection key known lookalikes =
    map toHint $ Map.toUnfoldable $ foldl bump Map.empty (Array.mapMaybe J.toObject (items key))
    where
    toHint (Tuple (Tuple placement (Tuple k field)) count) =
      { collection, placement: placementOf placement, key: k, field, count }

    bump acc fields = foldl (\m found -> Map.insertWith (+) found 1 m) acc (foundIn fields)

    -- `true` stands for `AbsorbedFromItem`: `Placement` has no `Ord`.
    foundIn fields =
      map (\(Tuple k field) -> Tuple true (Tuple k field)) (onItem fields)
        <> map (\field -> Tuple false (Tuple field field)) (inAttributes fields)

    unset fields field = not (Object.member field fields)

    onItem fields = Array.mapMaybe
      ( \k -> case lookalikeOf k of
          Just field | unset fields field -> Just (Tuple k field)
          _ -> Nothing
      )
      (Object.keys fields)

    lookalikeOf k
      | Array.elem k known = Nothing
      | otherwise = case Array.find (\l -> l.key == k) lookalikes of
          Just l -> Just l.field
          Nothing -> Array.find (\f -> String.toLower f == String.toLower k) known

    inAttributes fields = fromMaybe [] do
      declared <- Object.lookup "attributes" fields >>= J.toObject
      pure $ Array.filter
        (\k -> k /= "attributes" && Array.elem k known && unset fields k)
        (Object.keys declared)

  placementOf absorbed = if absorbed then AbsorbedFromItem else InsideAttributes

nodeLookalikes :: Array { key :: String, field :: String }
nodeLookalikes =
  [ { key: "name", field: "label" }
  , { key: "title", field: "label" }
  ]

linkLookalikes :: Array { key :: String, field :: String }
linkLookalikes =
  [ { key: "type", field: "relation" }
  , { key: "label", field: "relation" }
  ]

-- | One hint as a sentence.
printFieldHint :: FieldHint -> String
printFieldHint h = case h.placement of
  AbsorbedFromItem ->
    "`" <> h.key <> "` on " <> counted <> " looks like `" <> h.field
      <> "`, which " <> those <> " " <> doNot <> " set. It is kept in `attributes` and `"
      <> h.field <> "` is not read from it" <> defaulted
      <> ". Rename it to `" <> h.field <> "` if that is what it means."
  InsideAttributes ->
    "`" <> h.field <> "` inside `attributes` on " <> counted
      <> " is a field this format reads from the item itself, not from `attributes`; "
      <> those <> " " <> doNot <> " set it" <> defaulted
      <> ". Lift it out of `attributes` if that is what it means."
  where
  noun = case h.collection of
    Nodes -> if h.count == 1 then "node" else "nodes"
    Links -> if h.count == 1 then "link" else "links"
  counted = show h.count <> " " <> noun
  those = if h.count == 1 then "that " <> noun else "those " <> noun
  doNot = if h.count == 1 then "does not" else "do not"
  defaulted = if h.field == "weight" then ", so the weight took its default of 1.0" else ""

-- | Links whose source and target are the same node. Legal, frequently a
-- | producer bug, and degenerate under most layouts.
selfLoops :: GraphJSON -> Array LinkJSON
selfLoops g = Array.filter (\l -> l.source == l.target) g.links
