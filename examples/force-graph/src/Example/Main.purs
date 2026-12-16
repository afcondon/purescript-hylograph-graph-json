-- | Worked example: a JSON file to a rendered force-directed graph.
-- |
-- | This is the whole path, and it is deliberately short. If reading it
-- | takes more than a couple of minutes, the library has failed at its
-- | stated job.
-- |
-- | Nothing here mentions a codec, a `JsonDecodeError`, or an open row.
-- | The interesting lines are `parseGraph`, `toSimIn`, and the
-- | `sim.unresolved` and `sim.duplicates` checks. Each link's width
-- | follows its weight, so a D3 file's `value` shows up as well.
module Example.Main where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.Web as AX
import Data.Array as Array
import Data.Either (Either(..))
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Number (sqrt)
import Data.Tuple.Nested ((/\))
import DataViz.Layout.Pattern.Types (viewport)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Console as Console
import Effect.Ref as Ref
import Hylograph.ForceEngine.Simulation as Sim
import Hylograph.ForceEngine.Types (ForceSpec(..), defaultCenter, defaultCollide, defaultLink, defaultManyBody)
import Hylograph.Graph.JSON (GraphJSON, parseGraph, printDecodeFailure, printDirection)
import Hylograph.Graph.JSON.Sim (DefaultLink, DefaultNode, SimGraph, toSimIn)
import Hylograph.HATS (ElementType(..), Tree, elem, forEach, staticNum, staticStr, thunkedNum)
import Hylograph.HATS.InterpreterTick (rerender)

width :: Number
width = 900.0

height :: Number
height = 620.0

main :: Effect Unit
main = launchAff_ do
  response <- AX.get ResponseFormat.string "./graph.json"
  liftEffect case response of
    Left err -> report ("could not fetch graph.json: " <> AX.printError err)
    Right { body } -> case parseGraph body of
      -- A structured failure; `printDecodeFailure` makes it a sentence.
      Left failure -> report (printDecodeFailure failure)
      Right graph -> draw graph

-- | Everything from a decoded graph to a running simulation.
draw :: GraphJSON -> Effect Unit
draw graph = do
  -- One call: nodes seeded on a phyllotaxis spiral scaled to the viewport,
  -- links already resolved from string ids to the integer indices the
  -- simulation addresses nodes by.
  let sim = toSimIn (viewport width height) graph

  -- Direction does not change a force layout, so this only says what the
  -- document said: a D3 file, with no `directed` key, is "unstated".
  Console.info $ show (Array.length graph.nodes) <> " nodes, "
    <> show (Array.length graph.links) <> " links, direction "
    <> printDirection graph.directed

  -- Unresolved links are a data problem, and silence would be the wrong
  -- default. This is the one thing an example should not skip.
  unless (Array.null sim.unresolved) do
    Console.warn $ show (Array.length sim.unresolved)
      <> " link(s) reference nodes that were never declared; they are not drawn"
  -- A node declared twice is drawn twice, and only the last copy is linked.
  unless (Array.null sim.duplicates) do
    Console.warn $ "node ids declared more than once (only the last copy is linked): "
      <> show sim.duplicates

  s <- Sim.create Sim.defaultConfig
  Sim.setNodes sim.nodes s
  Sim.setLinks sim.links s

  Sim.addForce (Link "link" defaultLink { distance = 90.0, strength = 0.6 }) s
  Sim.addForce (ManyBody "charge" defaultManyBody { strength = -320.0 }) s
  Sim.addForce (Collide "collide" defaultCollide { radius = 26.0 }) s
  Sim.addForce (Center "centre" defaultCenter { x = width / 2.0, y = height / 2.0 }) s

  _ <- rerender "#chart" scaffold
  state <- Ref.new sim
  Sim.onTick (tick state) s
  Sim.start s

-- =============================================================================
-- Rendering
-- =============================================================================

-- | Static structure, drawn once. The tick handler redraws only the three
-- | groups inside it.
scaffold :: Tree
scaffold =
  elem Group [ staticStr "id" "root" ]
    [ elem Group [ staticStr "id" "links" ] []
    , elem Group [ staticStr "id" "nodes" ] []
    , elem Group [ staticStr "id" "labels" ] []
    ]

tick :: Ref.Ref (SimGraph DefaultNode DefaultLink) -> Effect Unit
tick state = do
  s <- Ref.read state
  _ <- rerender "#links" (linksTree s.nodes s.links)
  _ <- rerender "#nodes" (nodesTree s.nodes)
  _ <- rerender "#labels" (labelsTree s.nodes)
  pure unit

-- | Links address nodes by integer index, so draw them by looking the
-- | endpoints back up. `Sim.setLinks` and this share the same indices.
linksTree :: Array DefaultNode -> Array DefaultLink -> Tree
linksTree nodes links =
  forEach "links" Line links (\l -> show l.source <> "-" <> show l.target) \link ->
    case Map.lookup link.source byIndex, Map.lookup link.target byIndex of
      Just from, Just to ->
        elem Line
          [ thunkedNum "x1" from.x
          , thunkedNum "y1" from.y
          , thunkedNum "x2" to.x
          , thunkedNum "y2" to.y
          , staticStr "stroke" "#b8b8b0"
          -- Square root, so a weight-31 link is not drawn 31 times as wide.
          , staticNum "stroke-width" (0.5 + sqrt link.weight)
          ] []
      _, _ -> elem Line [] []
  where
  byIndex = Map.fromFoldable (map (\n -> n.id /\ n) nodes)

-- | `n.key` is the wire format's string id; `n.id` is the simulation's
-- | integer index. Keying the join on `key` keeps element identity stable
-- | across ticks.
nodesTree :: Array DefaultNode -> Tree
nodesTree nodes =
  forEach "nodes" Circle nodes _.key \node ->
    elem Circle
      [ thunkedNum "cx" node.x
      , thunkedNum "cy" node.y
      , staticNum "r" 9.0
      , staticStr "fill" "#33566d"
      , staticStr "stroke" "#ffffff"
      , staticNum "stroke-width" 1.5
      ] []

labelsTree :: Array DefaultNode -> Tree
labelsTree nodes =
  forEach "labels" Text nodes _.key \node ->
    elem Text
      [ thunkedNum "x" node.x
      , thunkedNum "y" (node.y - 15.0)
      , staticStr "text-anchor" "middle"
      , staticStr "font-family" "Inter, Helvetica Neue, sans-serif"
      , staticNum "font-size" 11.0
      , staticStr "fill" "#3b3b38"
      , staticStr "textContent" node.label
      ] []

report :: String -> Effect Unit
report message = do
  Console.error message
  void $ rerender "#chart"
    ( elem Text
        [ staticNum "x" 24.0
        , staticNum "y" 40.0
        , staticStr "fill" "#8c2f39"
        , staticStr "font-family" "ui-monospace, monospace"
        , staticNum "font-size" 13.0
        , staticStr "textContent" message
        ] []
    )
