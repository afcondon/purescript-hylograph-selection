-- | Internal: foreign bindings for zoom, the simulation registry and
-- | scrolling. Use `Hylograph.Behavior` for the public API.
module Hylograph.Internal.Behavior.FFI
  ( attachZoom_
  , attachZoomWithTransform_
  , attachZoomWithCallback_
  , getZoomTransform_
  , module ReExportBehaviorTypes
  , registerSimulation_
  , unregisterSimulation_
  , scrollToElementById_
  ) where


import Prelude

import Data.Nullable (Nullable)
import Effect (Effect)
import Effect.Uncurried (EffectFn2)
import Hylograph.Behavior.Types (ZoomTransform)
import Hylograph.Behavior.Types (ZoomTransform) as ReExportBehaviorTypes
import Hylograph.Foreign.Types (D3Simulation_)
import Web.DOM.Element (Element)
import Web.UIEvent.MouseEvent (MouseEvent)

-- | Attach zoom behavior to a DOM element
-- |
-- | Parameters:
-- | - element: The DOM element to attach zoom to (typically SVG)
-- | - scaleMin: Minimum zoom scale (e.g., 0.5 for 50%)
-- | - scaleMax: Maximum zoom scale (e.g., 4.0 for 400%)
-- | - targetSelector: CSS selector for the element to transform (e.g., ".zoom-group")
-- |
-- | Returns the element for chaining.
foreign import attachZoom_
  :: Element
  -> Number
  -> Number
  -> String
  -> Effect Element

-- | Get the current zoom transform from a DOM element
-- | Returns identity transform {k:1, x:0, y:0} if none exists
foreign import getZoomTransform_
  :: Element
  -> Effect ZoomTransform

-- | Attach zoom behavior and restore a previous transform
-- |
-- | Like attachZoom_ but also applies the given transform after setup.
-- | Use this to preserve zoom state across re-renders.
foreign import attachZoomWithTransform_
  :: Element
  -> Number
  -> Number
  -> String
  -> ZoomTransform
  -> Effect Element

-- | Attach zoom behavior with callback on zoom events
-- |
-- | Like attachZoomWithTransform_ but also calls a callback with the current
-- | transform on each zoom event. Use this when you need to update other UI
-- | elements (like arrows) that depend on the zoom state.
foreign import attachZoomWithCallback_
  :: Element
  -> Number
  -> Number
  -> String
  -> ZoomTransform
  -> (ZoomTransform -> Effect Unit)
  -> Effect Element

-- | Register a simulation with the global registry
-- |
-- | This enables SimulationDrag to look up simulations by ID.
-- | The reheat function is called when dragging starts.
-- |
-- | Usage:
-- | ```purescript
-- | registerSimulation_ "my-viz" (Sim.reheat sim)
-- | ```
foreign import registerSimulation_
  :: String         -- Simulation ID
  -> Effect Unit    -- Reheat function
  -> Effect Unit

-- | Unregister a simulation from the global registry
-- |
-- | Should be called when the visualization is destroyed.
foreign import unregisterSimulation_
  :: String
  -> Effect Unit

-- | Scroll to an element by ID with configurable behavior
-- |
-- | Parameters:
-- | - elementId: The ID of the element to scroll to
-- | - behavior: "smooth", "instant", or "auto"
-- | - block: Vertical alignment - "start", "center", "end", or "nearest"
-- |
-- | Example:
-- | ```purescript
-- | scrollToElementById_ "my-element" "smooth" "center"
-- | ```
foreign import scrollToElementById_
  :: String  -- Element ID
  -> String  -- Behavior: "smooth" | "instant" | "auto"
  -> String  -- Block: "start" | "center" | "end" | "nearest"
  -> Effect Unit
