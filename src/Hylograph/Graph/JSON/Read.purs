-- | Hylograph.Graph.JSON.Read
-- |
-- | A graph read from a file, together with what the file wrote for the
-- | weight of each link.
-- |
-- | `GraphJSON` gives every link a `weight`, and a link that states none
-- | has `defaultWeight`: right for anything that only draws, and too
-- | little for a reader that must tell "the file said one" from "the file
-- | said nothing", or that wants the digits as they were written rather
-- | than the double they became. `AsRead` keeps both beside the graph,
-- | and the graph itself is exactly what `parseGraph` would give.
-- |
-- | Three readers:
-- |
-- | - `fromJson`, for every JSON shape `decodeGraph` takes.
-- | - `fromCsv`, for a list of links, one to a line: source, target, and
-- |   optionally a value and further columns.
-- | - `fromSankeyMatic`, for the text SankeyMATIC takes and saves:
-- |   `Source [Amount] Target`, one flow to a line.
-- |
-- | None judges the graph. A reader refuses only text that is not in
-- | its format; duplicate ids, cycles, dangling links and weights that
-- | make no sense are for whoever reads the graph next
-- | (`Hylograph.Graph.JSON.Diagnostics`, or a consumer's own rules).
module Hylograph.Graph.JSON.Read
  ( AsRead
  , fromJson
  , fromJsonValue
  , fromCsv
  , CsvFailure(..)
  , printCsvFailure
  , fromSankeyMatic
  , SankeyMaticFailure(..)
  , printSankeyMaticFailure
  , statedWeights
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as J
import Data.Argonaut.Parser as JP
import Data.Array as Array
import Data.Array.NonEmpty as NonEmpty
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.Number.Format as Format
import Data.Show.Generic (genericShow)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.String.Regex (Regex)
import Data.String.Regex as Regex
import Data.String.Regex.Flags (global, ignoreCase, noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Hylograph.Graph.JSON (DecodeFailure(..), Direction(..), GraphJSON, decodeGraph, defaultWeight, normaliseJson)

-- | A graph, and for each of its links, in the order of `graph.links`,
-- | what the file wrote for its weight: `Nothing` where it wrote none.
-- |
-- | From CSV the text is the field as it stands in the file, so a weight
-- | of `0.10` is `"0.10"` and one of `lots` is `"lots"` (the graph then
-- | has `defaultWeight` for that link, there being no number to give
-- | it). From JSON the number has already been read as a double, and the
-- | text is the shortest decimal that names that double (`"0.1"`,
-- | `"1e+21"`), which is what was written in all but contrived cases.
type AsRead =
  { graph :: GraphJSON
  , weights :: Array (Maybe String)
  }

-- | Read a graph from JSON text. Fails exactly where `parseGraph` does.
fromJson :: String -> Either DecodeFailure AsRead
fromJson text = lmap NotJson (JP.jsonParser text) >>= fromJsonValue

-- | Read a graph from parsed JSON. Fails exactly where `decodeGraph` does.
fromJsonValue :: Json -> Either DecodeFailure AsRead
fromJsonValue json = decodeGraph json <#> \graph ->
  { graph, weights: statedWeights json }

-- | The weight each link of a document states, in the order of its
-- | links, after the same normalisation `decodeGraph` applies (so D3's
-- | `value` counts, and `edges` are links). `Nothing` for a link that
-- | states none. Empty for a document with no links, or that is no graph.
statedWeights :: Json -> Array (Maybe String)
statedWeights json = fromMaybe [] do
  document <- J.toObject (normaliseJson json)
  links <- Object.lookup "links" document >>= J.toArray
  pure (links <#> \link -> J.toObject link >>= Object.lookup "weight" >>= J.toNumber <#> Format.toString)

-- =============================================================================
-- CSV
-- =============================================================================

-- | Why text is not a list of links.
data CsvFailure
  -- | No line names a link.
  = NoLinks
  -- | A line (counted from one) with fewer than two fields, or with an
  -- | empty source or target: it names no link.
  | NotALink { line :: Int }
  -- | A quoted field opened on this line (counted from one) and never
  -- | closed.
  | UnclosedQuote { line :: Int }
  -- | The first line names columns, and its first two are not the ends
  -- | of a link: rows of a table, most likely, and no list of links. Or,
  -- | where it has a source, a target and a value and nothing more, it was
  -- | meant as a link, and its value is not a number.
  | OtherColumns { names :: Array String }

derive instance Eq CsvFailure
derive instance Generic CsvFailure _

instance Show CsvFailure where
  show = genericShow

-- | A failure as a sentence.
printCsvFailure :: CsvFailure -> String
printCsvFailure = case _ of
  NoLinks -> "No line of this text names a link: each wants a source and a target, then optionally a value."
  NotALink { line } -> "Line " <> show line <> " names no link: it wants a source and a target, then optionally a value."
  UnclosedQuote { line } -> "A quoted field opens on line " <> show line <> " and is never closed."
  OtherColumns { names } -> "The first line names columns (" <> String.joinWith ", " names <> "), and the first two are not the ends of a link, such as source and target. These look like the rows of a table" <> orALink names <> "."
  where
  -- a line of two fields has no value to be mistyped, and one of more
  -- than three is a table's
  orALink = case _ of
    [ source, target, value ] | source /= "" && target /= "" && value /= "" -> "; or, if the first line was meant as a link, its value is not a number"
    _ -> ""

-- | Read a list of links: one to a line, the first field its source, the
-- | second its target, the third (where there is one) its value. Fields
-- | after the third are kept as attributes of the link.
-- |
-- | - Fields are separated by commas; or by semicolons, or tabs, where
-- |   the first line has those and no comma.
-- | - A field may be quoted with `"`, and then holds separators, line
-- |   breaks, and `""` for a quote. A field that is not quoted is read
-- |   without the spaces around it.
-- | - The first line is a header, and names the columns, where its first
-- |   two fields are a known pair of names for the ends of a link
-- |   (`source`/`target`, `from`/`to`, and a few more, in any case).
-- |   Otherwise it is a link like the rest; unless it plainly names
-- |   columns of some other kind, when the text is refused
-- |   (`OtherColumns`). It plainly names columns where none of its fields
-- |   is a number and a later line has a number under one of them. Taken
-- |   as a link, such a line would make a link of two column names. A
-- |   first link whose value is mistyped (`coal,power,lots`) cannot be
-- |   told from one, and the sentence of the refusal for a first line of
-- |   three fields says both.
-- | - Lines with nothing on them are passed over.
-- |
-- | The nodes are the names the links use, each once, in the order they
-- | first appear, with the name as the id. The graph is `Directed`: a
-- | list of sources and targets says which way each link runs. Links are
-- | in the order of their lines.
fromCsv :: String -> Either CsvFailure AsRead
fromCsv text = rows text >>= \found ->
  let
    separatedBy = separator text
    split = map (\row -> row { fields = fieldsOf separatedBy row.fields })
    all = Array.filter (\row -> Array.any (_ /= "") row.fields) (split found)
    headed = case Array.head all of
      Just first | isHeader first.fields -> { names: first.fields, links: Array.drop 1 all }
      _ -> { names: [], links: all }
    named index = case Array.index headed.names index of
      Just name | name /= "" -> name
      _ -> "column " <> show (index + 1)
    link row = case Array.index row.fields 0, Array.index row.fields 1 of
      Just source, Just target | source /= "" && target /= "" ->
        let
          written = Array.index row.fields 2 >>= \field -> if field == "" then Nothing else Just field
          further = Array.drop 3 row.fields # Array.mapWithIndex (\index field -> Tuple (named (index + 3)) (J.fromString field)) # Array.filter (\(Tuple _ field) -> field /= J.fromString "")
        in
          Right
            { link:
                { source
                , target
                , weight: fromMaybe defaultWeight (written >>= Number.fromString >>= \number -> if Number.isFinite number then Just number else Nothing)
                , relation: Nothing
                , attributes: Object.fromFoldable further
                }
            , written
            }
      _, _ -> Left (NotALink { line: row.line })
  in
    case headed.links of
      [] -> Left NoLinks
      _ | Array.null headed.names && namesColumns all -> Left (OtherColumns { names: fromMaybe [] (Array.head all <#> _.fields) })
      lines -> foldl (\so row -> Array.snoc <$> so <*> link row) (Right []) lines <#> \links ->
        { graph:
            { nodes: Array.nub (links >>= \made -> [ made.link.source, made.link.target ]) <#> \id -> { id, label: Nothing, attributes: Object.empty }
            , links: map _.link links
            , directed: Directed
            , metadata: Object.empty
            }
        , weights: map _.written links
        }

-- Whether the first of these rows names columns: no field of it a
-- number, and a number under one of its fields in some later row.
namesColumns :: Array { line :: Int, fields :: Array String } -> Boolean
namesColumns found = case Array.uncons found of
  Just { head, tail } ->
    let
      isNumber field = (Number.fromString field <#> Number.isFinite) == Just true
      named = Array.mapWithIndex (\index field -> { index, field }) head.fields # Array.filter (\column -> column.field /= "")
    in
      Array.length named >= 2
        && not (Array.any (\column -> isNumber column.field) named)
        && Array.any (\row -> Array.any (\column -> (Array.index row.fields column.index <#> isNumber) == Just true) named) tail
  Nothing -> false

-- The names a header gives the two ends of a link.
isHeader :: Array String -> Boolean
isHeader fields = case map String.toLower (Array.take 2 fields) of
  [ source, target ] -> Array.elem (Tuple source target)
    [ Tuple "source" "target"
    , Tuple "from" "to"
    , Tuple "src" "dst"
    , Tuple "src" "dest"
    , Tuple "source" "destination"
    , Tuple "origin" "destination"
    ]
  _ -> false

-- What separates fields: a comma, unless the first line has none and has
-- semicolons or tabs.
separator :: String -> Char
separator text =
  let
    first = String.takeWhile (\point -> point /= String.codePointFromChar '\n') text
    has char = String.contains (String.Pattern (CodeUnits.singleton char)) first
  in
    if has ',' then ','
    else if has ';' then ';'
    else if has '\t' then '\t'
    else ','

-- A row as it is being read: the text of each field with whether it was
-- quoted, since only a field that was not is trimmed.
type Line = { line :: Int, fields :: Array { text :: String, quoted :: Boolean } }

-- The rows of a text, each with the line it starts on, not yet split at
-- separators but with quoted stretches marked: a row is an array of
-- pieces, alternately outside and inside quotes.
rows :: String -> Either CsvFailure (Array Line)
rows text = finish (foldl step start (CodeUnits.toCharArray text))
  where
  start = { done: [], pieces: [], piece: "", quoted: false, wasQuote: false, line: 1, began: 1, opened: 1 }

  -- the piece in hand is put with the row's pieces
  kept state = state { pieces = Array.snoc state.pieces { text: state.piece, quoted: state.quoted }, piece = "" }

  ended state =
    let
      whole = kept state
    in
      whole { done = Array.snoc whole.done { line: whole.began, fields: whole.pieces }, pieces = [], began = whole.line + 1 }

  step state char
    | state.quoted =
        -- a quote inside quotes ends them, unless another follows
        if state.wasQuote then
          if char == '"' then state { piece = state.piece <> "\"", wasQuote = false }
          else step ((kept state) { quoted = false, wasQuote = false }) char
        else if char == '"' then state { wasQuote = true }
        else state { piece = state.piece <> CodeUnits.singleton char, line = if char == '\n' then state.line + 1 else state.line }
    | char == '"' = (kept state) { quoted = true, opened = state.line }
    | char == '\n' = (ended state) { line = state.line + 1 }
    | char == '\r' = state
    | otherwise = state { piece = state.piece <> CodeUnits.singleton char }

  finish state
    | state.quoted && not state.wasQuote = Left (UnclosedQuote { line: state.opened })
    | otherwise =
        let
          closed = if state.quoted then (kept state) { quoted = false } else state
        in
          Right (ended closed).done

-- The fields of a row: its pieces outside quotes split at the separator,
-- a quoted piece joined to the field it stands in, and a field no part of
-- which was quoted read without the spaces around it.
fieldsOf :: Char -> Array { text :: String, quoted :: Boolean } -> Array String
fieldsOf separatedBy pieces = map trimmed (foldl place [ { text: "", quoted: false } ] pieces)
  where
  trimmed field = if field.quoted then field.text else String.trim field.text
  onto text quoted fields = case Array.unsnoc fields of
    Just { init, last } -> Array.snoc init { text: last.text <> text, quoted: last.quoted || quoted }
    Nothing -> [ { text, quoted } ]
  place fields piece
    | piece.quoted = onto piece.text true fields
    | otherwise = case Array.uncons (String.split (String.Pattern (CodeUnits.singleton separatedBy)) piece.text) of
        Nothing -> fields
        Just { head, tail } -> onto head false fields <> (tail <#> \text -> { text, quoted: false })

-- =============================================================================
-- SankeyMATIC
-- =============================================================================

-- | Why text is not a SankeyMATIC diagram.
data SankeyMaticFailure
  -- | No line names a flow.
  = NoFlows
  -- | A line (counted from one) that is no flow, node, setting, move or
  -- | comment.
  | NotALine { line :: Int }

derive instance Eq SankeyMaticFailure
derive instance Generic SankeyMaticFailure _

instance Show SankeyMaticFailure where
  show = genericShow

-- | A failure as a sentence.
printSankeyMaticFailure :: SankeyMaticFailure -> String
printSankeyMaticFailure = case _ of
  NoFlows -> "No line of this text names a flow: each is written Source [Amount] Target."
  NotALine { line } -> "Line " <> show line <> " is not a flow (Source [Amount] Target), nor a node, setting or comment."

-- | Read the text of a SankeyMATIC diagram (sankeymatic.com), as typed
-- | into it or saved from it.
-- |
-- | - `Source [Amount] Target` is a link. A colour after the target
-- |   (`#990000`, `#F90.7`) is kept as the link's `color` attribute and
-- |   is no part of the target's name.
-- | - What stands between the brackets is the weight as written, without
-- |   its spaces: a number, or one of SankeyMATIC's two signs for an
-- |   amount it works out itself, `*` (what the source has left) and `?`
-- |   (what the target lacks). This reader works nothing out: the sign is
-- |   given as the text of the weight, and the graph has `defaultWeight`
-- |   there. Empty brackets are a weight not written.
-- | - `:Name #colour` gives a node its `color` attribute, where a flow
-- |   names that node. A node no flow names is not in the graph, as it
-- |   is not in the diagram SankeyMATIC draws.
-- | - Lines that are empty, comments (`//` or `'`), settings
-- |   (`size w 600`), node attributes (`.label ...`) and moves
-- |   (`move Name 0.1, 0.2`) are passed over: they say how the diagram
-- |   is drawn, not what it is.
-- |
-- | Names are taken as written, without the spaces around them. Quotes
-- | around a name and the dashes that hide a label (`-Name-`) are left
-- | in the name.
-- |
-- | The nodes are the names the flows use, each once, in the order they
-- | first appear. The graph is `Directed`. Links are in the order of
-- | their lines.
fromSankeyMatic :: String -> Either SankeyMaticFailure AsRead
fromSankeyMatic text =
  let
    numbered = Array.mapWithIndex (\index line -> { line: index + 1, text: String.trim (String.replaceAll (String.Pattern "\x200B") (String.Replacement "") line) })
      (String.split (String.Pattern "\n") text)
    groups regex line = Regex.match regex line <#> \found -> map (fromMaybe "") (NonEmpty.toArray found)
    read line = if Regex.test comment line.text then Right [] else flowOrOther line
    flowOrOther line = case groups flowLine line.text of
      Just [ _, source, amount, targetPlus ] ->
        let
          ended = case groups targetWithColour (String.trim targetPlus) of
            Just [ _, target, colour ] | Regex.test colourAndOpacity colour -> { target: String.trim target, colour: Just colour }
            _ -> { target: String.trim targetPlus, colour: Nothing }
          written = case Regex.replace spaces "" amount of
            "" -> Nothing
            stated -> Just stated
        in
          if String.trim source == "" || ended.target == "" then Left (NotALine { line: line.line })
          else Right
            [ AFlow
                { link:
                    { source: String.trim source
                    , target: ended.target
                    , weight: fromMaybe defaultWeight (written >>= Number.fromString >>= \number -> if Number.isFinite number then Just number else Nothing)
                    , relation: Nothing
                    , attributes: Object.fromFoldable (Array.fromFoldable ended.colour <#> \colour -> Tuple "color" (J.fromString colour))
                    }
                , written
                }
            ]
      _ -> case groups nodeLine line.text of
        Just [ _, name, colour ] -> Right [ ANodeColour (String.trim name) colour ]
        _ ->
          if line.text == "" || Array.any (\regex -> Regex.test regex line.text) passedOver then Right []
          else Left (NotALine { line: line.line })
  in
    foldl (\so line -> (<>) <$> so <*> read line) (Right []) numbered >>= \found ->
      let
        flows = Array.mapMaybe (case _ of
          AFlow flow -> Just flow
          ANodeColour _ _ -> Nothing) found
        colourOf id = Array.findMap (case _ of
          ANodeColour name colour | name == id && colour /= "" -> Just colour
          _ -> Nothing) found
      in
        case flows of
          [] -> Left NoFlows
          _ -> Right
            { graph:
                { nodes: Array.nub (flows >>= \flow -> [ flow.link.source, flow.link.target ]) <#> \id ->
                    { id, label: Nothing, attributes: Object.fromFoldable (Array.fromFoldable (colourOf id) <#> \colour -> Tuple "color" (J.fromString colour)) }
                , links: map _.link flows
                , directed: Directed
                , metadata: Object.empty
                }
            , weights: map _.written flows
            }

-- What a line of a SankeyMATIC text gives the graph.
data Stated
  = AFlow { link :: { source :: String, target :: String, weight :: Number, relation :: Maybe String, attributes :: Object.Object Json }, written :: Maybe String }
  | ANodeColour String String

-- Source [Amount] Target, the amount a number, a sign, or nothing.
flowLine :: Regex
flowLine = unsafeRegex """^(.+)\[([\d\s.+-]*|\*|\?)\](.+)$""" noFlags

-- A target with a colour after it.
targetWithColour :: Regex
targetWithColour = unsafeRegex """^(.+)\s+(#\S+)$""" noFlags

colourAndOpacity :: Regex
colourAndOpacity = unsafeRegex """^#([a-f0-9]{3,6})?(\.\d{1,4})?$""" ignoreCase

-- :Name #colour, with what says how its flows are painted.
nodeLine :: Regex
nodeLine = unsafeRegex """^:(.+?)\s+(#[a-f0-9]{0,6}(?:\.\d{1,4})?)\s*(?:<<|>>)?\s*(?:<<|>>)?$""" ignoreCase

comment :: Regex
comment = unsafeRegex """^(?:'|//)""" noFlags

spaces :: Regex
spaces = unsafeRegex """\s""" global

-- Lines that say how a diagram is drawn: settings with a
-- value or a quoted text, node attributes, moves, and a node named
-- with no colour.
passedOver :: Array Regex
passedOver =
  [ unsafeRegex """^((?:\w+\s*){1,2}) (#?[\w.-]+)$""" noFlags
  , unsafeRegex """^((?:\w+\s*){1,2}) '(.*)'$""" noFlags
  , unsafeRegex """^\.([a-z]+)\s+(.+)$""" ignoreCase
  , unsafeRegex """^move (.+) (-?\d(?:.\d+)?), (-?\d(?:.\d+)?)$""" noFlags
  , unsafeRegex """^:\S.*$""" noFlags
  ]
