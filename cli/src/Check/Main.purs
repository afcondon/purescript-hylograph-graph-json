-- | graph-json-check — conformance checker for the Hylograph graph JSON
-- | format.
-- |
-- | Answers "will Hylograph accept what my emitter produces, and is
-- | anything about it suspicious?" without requiring the person asking to
-- | write any PureScript.
-- |
-- | All the analysis lives in `Hylograph.Graph.JSON.Diagnostics`; this
-- | module is argument handling and rendering only (`diagnose`, then the
-- | `Report`). Anyone wanting to gate CI on the result should call
-- | `diagnose` or `report` and `hasProblems` directly rather than parsing
-- | this output.
module Check.Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, maximum, minimum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Effect (Effect)
import Effect.Console (error, log)
import Effect.Exception (message, try)
import Hylograph.Graph.JSON (DecodeFailure(..), Direction(..), LinkJSON, printDecodeFailure)
import Hylograph.Graph.JSON.Diagnostics (KeyCount, Report, diagnose, hasProblems, printFieldHint, printProblems)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)
import Node.Process (argv, setExitCode)

main :: Effect Unit
main = do
  args <- Array.drop 2 <$> argv
  case Array.head args of
    Nothing -> usage
    Just path -> check path

usage :: Effect Unit
usage = do
  error "graph-json-check — check a document against the Hylograph graph JSON format"
  error ""
  error "  usage: graph-json-check <file.json>"
  error ""
  error "  exit 0  decodes with no data problems"
  error "  exit 1  does not decode, or has dangling links / duplicate node ids"
  setExitCode 1

check :: String -> Effect Unit
check path = do
  read <- try (readTextFile UTF8 path)
  case read of
    Left err -> fail $ "cannot read " <> path <> ": " <> message err
    Right text -> case diagnose text of
      Left (NotJson err) -> fail $ path <> " is not JSON:\n\n    " <> err
      Left failure -> fail $ path <> " is not a Hylograph graph:\n\n    " <> printDecodeFailure failure
      Right r -> do
        log $ "graph-json-check  " <> path
        log ""
        render r
        when (hasProblems r) (setExitCode 1)

-- | `yes`, `no`, or `unstated` for a document with no `directed` key.
direction :: Direction -> String
direction = case _ of
  Directed -> "yes"
  Undirected -> "no"
  Unstated -> "unstated"

fail :: String -> Effect Unit
fail msg = do
  error msg
  setExitCode 1

-- =============================================================================
-- Rendering
-- =============================================================================

render :: Report -> Effect Unit
render r = do
  field "nodes" (show r.nodeCount)
  field "links" (show r.linkCount)
  field "directed" (direction r.directed)
  field "weighted" (weighting r)

  -- Problems: the two things that silently corrupt an index-addressed
  -- rendering. Everything else is a note.
  -- The renderer is `Diagnostics.printProblems`, so that `validate`'s
  -- error message and this section cannot drift apart.
  when (hasProblems r) do
    log ""
    log "  problems"
    log (printProblems r)

  -- Notes: legal, but only the producer can say whether they are intended.
  let
    notes = Array.catMaybes
      [ note "unrecognised graph keys" (summarise r.absorbedGraphKeys)
      , note "unrecognised node keys" (keyList r.absorbedNodeKeys)
      , note "unrecognised link keys" (keyList r.absorbedLinkKeys)
      , note "isolated nodes" (summarise r.isolated)
      , note "self loops" (summarise (map describeLink r.selfLoops))
      ]
  unless (Array.null notes) do
    log ""
    log "  notes"
    for_ notes \n -> item n.label n.value

  -- Absorbed keys that look like a field this format reads, which the
  -- item does not set: a node's `name`, a `weight` inside `attributes`.
  unless (Array.null r.fieldHints) do
    log ""
    log "  hints"
    for_ r.fieldHints \h -> log ("    " <> printFieldHint h)

  log ""
  log (if hasProblems r then "  FAILED" else "  OK")

  -- Unrecognised keys are where a misspelled field name surfaces, and
  -- nothing else in the pipeline will ever mention it.
  unless (Array.null r.absorbedGraphKeys && Array.null r.absorbedNodeKeys && Array.null r.absorbedLinkKeys) do
    log ""
    log "  Unrecognised keys are preserved, not dropped: on a node or link in its"
    log "  `attributes`, at the top level in `metadata`. Check them for typos:"
    log "  `wieght` would appear here while the link's weight silently took its"
    log "  default."

-- | Whether the weights say anything: a document whose links all weigh
-- | the default 1.0 is, in effect, unweighted, and that is worth seeing
-- | when the producer meant otherwise.
weighting :: Report -> String
weighting r = case Array.nub (map _.weight r.graph.links) of
  [] -> "no links"
  [ 1.0 ] -> "no (every link 1.0)"
  weights ->
    "yes (" <> show (Array.length weights) <> " distinct, "
      <> show (fromMaybe 0.0 (minimum weights)) <> " to "
      <> show (fromMaybe 0.0 (maximum weights)) <> ")"

note :: String -> String -> Maybe { label :: String, value :: String }
note label value = if value == "" then Nothing else Just { label, value }

keyList :: Array KeyCount -> String
keyList = summarise <<< map (\k -> k.key <> " (" <> show k.count <> ")")

-- | Join, truncating long lists rather than flooding the terminal — the
-- | count is already reported alongside.
summarise :: Array String -> String
summarise xs =
  String.joinWith ", " (Array.take limit xs) <> more
  where
  limit = 8
  extra = Array.length xs - limit
  more = if extra > 0 then " … and " <> show extra <> " more" else ""

describeLink :: LinkJSON -> String
describeLink l = l.source <> " -> " <> l.target

field :: String -> String -> Effect Unit
field label value = log $ "  " <> padTo 12 label <> value

item :: String -> String -> Effect Unit
item label value = log $ "    " <> padTo 24 label <> value

padTo :: Int -> String -> String
padTo width s =
  s <> String.joinWith "" (Array.replicate (max 1 (width - String.length s)) " ")
