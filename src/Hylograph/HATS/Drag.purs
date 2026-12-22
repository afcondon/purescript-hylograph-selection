-- | Dragging, for HATS's drag behaviours (`onDrag`): native Pointer Events.
-- |
-- | A simulation drag pins the simulation's own node while it is dragged and
-- | reheats the simulation, found by the id it was registered under. The
-- | node is the datum of the fold item the element was drawn for (or that
-- | datum's `node` field, for the nested form); the interpreter keeps it,
-- | and nothing is read from the element.
module Hylograph.HATS.Drag
  ( attachSimulationDrag
  , attachSimulationDragNested
  , registerSimulation
  , unregisterSimulation
  ) where

import Prelude

import Effect (Effect)
import Web.DOM.Element (Element)

-- | Make an element drag the simulation node it was drawn for: the node is
-- | pinned (`fx`, `fy`) while it is dragged and released after, and the
-- | simulation is reheated with the function given. The element must be an
-- | item of a fold drawn by HATS, whose datum is the node. Gives what
-- | detaches the drag.
-- |
-- | This is for a library that runs a simulation and is handed elements
-- | (`hylograph-simulation`); in a tree, use `onDrag (SimulationDrag id)`.
attachSimulationDrag :: Element -> Effect Unit -> Effect (Effect Unit)
attachSimulationDrag = attachSimulationPointerDrag_

-- | The same, where the item's datum holds the node in a `node` field.
attachSimulationDragNested :: Element -> Effect Unit -> Effect (Effect Unit)
attachSimulationDragNested = attachSimulationPointerDragNested_

-- | Make a simulation known by an id, with what reheats it, so that a
-- | `SimulationDrag` naming the id can find it.
registerSimulation :: String -> Effect Unit -> Effect Unit
registerSimulation = registerSimulationForPointer_

unregisterSimulation :: String -> Effect Unit
unregisterSimulation = unregisterSimulationForPointer_

foreign import registerSimulationForPointer_ :: String -> Effect Unit -> Effect Unit
foreign import unregisterSimulationForPointer_ :: String -> Effect Unit
foreign import attachSimulationPointerDrag_ :: Element -> Effect Unit -> Effect (Effect Unit)
foreign import attachSimulationPointerDragNested_ :: Element -> Effect Unit -> Effect (Effect Unit)
