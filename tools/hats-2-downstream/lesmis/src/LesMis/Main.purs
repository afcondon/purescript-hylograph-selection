-- | The classic force-directed Les Misérables, in HATS on hylograph 2.0.
-- |
-- | - Zoom and pan: `onZoom` on the drawing (wheel, or drag the background).
-- | - Drag a character: it stays pinned where it is dropped, and the rest
-- |   settle round it. Click a pinned character to let it go.
-- |
-- | The drawing is one HATS tree, rerendered on every tick of the
-- | simulation. The drag is hylograph-simulation's `attachPinningDrag`,
-- | given each circle together with the node it stands for.
module LesMis.Main (main) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Nullable (Nullable, null, toMaybe)
import Data.Number (sqrt)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Console as Console
import Effect.Ref as Ref
import Hylograph.ForceEngine.Simulation (Simulation, SimulationNode)
import Hylograph.ForceEngine.Simulation as Simulation
import Hylograph.ForceEngine.Types (ForceSpec(..), defaultCollide, defaultLink, defaultManyBody)
import Hylograph.HATS (Tree, elem, forEach, onMouseEnter, onMouseLeave, onZoom, staticNum, staticStr, thunkedNum, thunkedStr, withBehaviors)
import Hylograph.HATS.InterpreterTick (rerender)
import Hylograph.Internal.Behavior.Types (ScaleExtent(..), ZoomConfig(..))
import Hylograph.Internal.Element.Types (ElementType(..))
import LesMis.Story (Meeting, Story)
import LesMis.Story as Story

type Body = SimulationNode (name :: String, group :: Int, degree :: Int)

type Bond = (scenes :: Number)

main :: Effect Unit
main = launchAff_ do
  loaded <- Story.load "./data/miserables.json"
  liftEffect case loaded of
    Left problem -> Console.error problem
    Right story -> run story

run :: Story -> Effect Unit
run story = do
  simulation :: Simulation (name :: String, group :: Int, degree :: Int) Bond <- Simulation.create Simulation.defaultConfig
  Simulation.setNodes (bodies story) simulation
  Simulation.setLinks story.meetings simulation
  Simulation.addForce (ManyBody "charge" defaultManyBody { strength = -120.0 }) simulation
  Simulation.addForce (Link "meetings" defaultLink { distance = 46.0, strength = 0.5 }) simulation
  Simulation.addForce (Collide "room" defaultCollide { radius = 9.0 }) simulation
  Simulation.addForce (PositionX "middle-x" { x: 0.0, strength: 0.06 }) simulation
  Simulation.addForce (PositionY "middle-y" { y: 0.0, strength: 0.06 }) simulation

  hovered <- Ref.new Nothing
  let
    draw = do
      nodes <- Simulation.getNodes simulation
      over <- Ref.read hovered
      void $ rerender "#stage" (chart (\name -> Ref.write name hovered *> readout nodes name) story.meetings nodes)
      readout nodes over
  draw

  -- The circles are in the order of the nodes, and the nodes are the same
  -- records for as long as the simulation lives.
  circles <- Simulation.querySelectorElements "#stage circle.character"
  nodes <- Simulation.getNodes simulation
  Simulation.attachPinningDrag (Array.zipWith Simulation.grip circles nodes) simulation

  Simulation.onTick draw simulation
  Simulation.start simulation

bodies :: Story -> Array Body
bodies story = story.characters <#> \character ->
  let
    angle = Int.toNumber character.index * 2.399963
    reach = 12.0 * sqrt (Int.toNumber character.index + 0.5)
  in
    { id: character.index
    , x: reach * cosine angle
    , y: reach * sine angle
    , vx: 0.0
    , vy: 0.0
    , fx: nothing
    , fy: nothing
    , name: character.name
    , group: character.group
    , degree: Array.length (Array.filter (\meeting -> meeting.source == character.index || meeting.target == character.index) story.meetings)
    }
  where
  nothing :: Nullable Number
  nothing = null

foreign import cosine :: Number -> Number
foreign import sine :: Number -> Number

pinned :: Body -> Boolean
pinned body = isJust (toMaybe body.fx)

chart :: (Maybe String -> Effect Unit) -> Array Meeting -> Array Body -> Tree
chart point meetings nodes =
  withBehaviors [ onZoom (ZoomConfig { scaleExtent: ScaleExtent 0.3 8.0, targetSelector: ".zoom-group" }) ] $
    elem SVG
      [ staticStr "viewBox" "-480 -320 960 640"
      , staticStr "class" "drawing"
      ]
      [ elem Group [ staticStr "class" "zoom-group" ]
          [ elem Group [ staticStr "class" "meetings" ]
              [ forEach "meetings" (Array.mapMaybe ends meetings) (\line -> show line.source.id <> "-" <> show line.target.id) \line ->
                  elem Line
                    [ staticStr "class" "meeting"
                    , thunkedNum "x1" line.source.x
                    , thunkedNum "y1" line.source.y
                    , thunkedNum "x2" line.target.x
                    , thunkedNum "y2" line.target.y
                    , staticNum "stroke-width" (sqrt line.scenes)
                    ]
                    []
              ]
          , elem Group [ staticStr "class" "characters" ]
              [ forEach "characters" nodes (\body -> show body.id) \body ->
                  withBehaviors [ onMouseEnter (point (Just body.name)), onMouseLeave (point Nothing) ] $
                    elem Circle
                      [ thunkedStr "class" (if pinned body then "character pinned" else "character")
                      , thunkedNum "cx" body.x
                      , thunkedNum "cy" body.y
                      , staticNum "r" (4.0 + sqrt (Int.toNumber body.degree))
                      , staticStr "fill" (colour body.group)
                      ]
                      []
              ]
          ]
      ]
  where
  ends meeting = ado
    source <- Array.index nodes meeting.source
    target <- Array.index nodes meeting.target
    in { source, target, scenes: meeting.scenes }

-- | The line under the drawing: who the pointer is over, and how many are pinned.
readout :: Array Body -> Maybe String -> Effect Unit
readout nodes over = void $ rerender "#readout" $
  elem Div [ staticStr "class" "readout" ]
    [ elem Span [ staticStr "class" "over", thunkedStr "textContent" (fromMaybe "\x00a0" over) ] []
    , elem Span [ staticStr "class" "pins", thunkedStr "textContent" (show held <> " pinned") ] []
    ]
  where
  held = Array.length (Array.filter pinned nodes)

colour :: Int -> String
colour group = fromMaybe "#7f7f7f" (Array.index palette (group `mod` Array.length palette))
  where
  palette = [ "#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", "#8c564b", "#e377c2", "#7f7f7f", "#bcbd22", "#17becf", "#393b79" ]
