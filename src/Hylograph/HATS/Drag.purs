-- | Dragging, for HATS's drag behaviours (`onDrag`): native Pointer Events.
-- |
-- | A simulation drag pins the simulation's own node while it is dragged and
-- | reheats the simulation, found by the id it was registered under. The
-- | node is the datum of the fold item the element was drawn for (or that
-- | datum's `node` field, for the nested form); the interpreter keeps it,
-- | and nothing is read from the element.
module Hylograph.HATS.Drag
  ( registerSimulation
  , unregisterSimulation
  ) where

import Prelude

import Effect (Effect)

-- | Make a simulation known by an id, with what reheats it, so that a
-- | `SimulationDrag` naming the id can find it.
registerSimulation :: String -> Effect Unit -> Effect Unit
registerSimulation = registerSimulationForPointer_

unregisterSimulation :: String -> Effect Unit
unregisterSimulation = unregisterSimulationForPointer_

foreign import registerSimulationForPointer_ :: String -> Effect Unit -> Effect Unit
foreign import unregisterSimulationForPointer_ :: String -> Effect Unit
