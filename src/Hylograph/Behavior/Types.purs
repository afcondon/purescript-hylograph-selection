-- | The vocabulary of behaviours: how a zoom and a drag are configured,
-- | and the classes and tooltip triggers of coordinated highlighting.
-- |
-- | Behaviours themselves are made in `Hylograph.HATS` (`onClick`,
-- | `onDrag`, `onZoom`, `onCoordinatedHighlight`, ...), whose handlers
-- | capture their datum. `Hylograph.Internal.Behavior.Types` re-exports
-- | this module under its old name.
module Hylograph.Behavior.Types
  ( ZoomConfig(..)
  , DragConfig(..)
  , ScaleExtent(..)
  , ZoomTransform
  , simulationDragNested
  , defaultDrag
  , simulationDrag
  , defaultZoom
  -- Tier 2: Coordinated highlighting
  , HighlightClass(..)
  , TooltipTrigger(..)
  ) where

import Prelude

import Data.Maybe (Maybe)
import Effect (Effect)

-- | Scale extent for zoom (min and max zoom levels)
-- |
-- | Example:
-- | - `ScaleExtent 0.5 4.0` allows zooming from 50% to 400%
-- | - `ScaleExtent 1.0 1.0` disables zoom (fixed at 100%)
data ScaleExtent = ScaleExtent Number Number

-- | A zoom transform: scale `k`, and translation `x`/`y`.
-- |
-- | Produced by every zoom event and accepted by the attach functions in
-- | `Hylograph.Behavior`, which is how zoom state survives a re-render.
-- | `{ k: 1.0, x: 0.0, y: 0.0 }` is the identity, available there as
-- | `identityTransform`.
type ZoomTransform = { k :: Number, x :: Number, y :: Number }

-- =============================================================================
-- Tier 2: Coordinated Highlighting
-- =============================================================================

-- | Classification of an element's highlight state
-- |
-- | When an element is hovered, ALL elements with CoordinatedHighlight behavior
-- | are classified based on their relationship to the hovered element.
-- |
-- | - `Primary`: The hovered element itself
-- | - `Related`: Connected/related to the hovered element
-- | - `Upstream`: Dependencies (things this element depends on)
-- | - `Downstream`: Dependents (things that depend on this element)
-- | - `Dimmed`: Not related (de-emphasized)
-- | - `Neutral`: No highlight state change (default appearance)
data HighlightClass
  = Primary     -- The hovered element (receives .highlight-primary)
  | Related     -- Related elements (receives .highlight-related)
  | Upstream    -- Dependencies (receives .highlight-upstream)
  | Downstream  -- Dependents (receives .highlight-downstream)
  | Dimmed      -- Unrelated elements (receives .highlight-dimmed)
  | Neutral     -- No change (no class added)

derive instance Eq HighlightClass

instance Show HighlightClass where
  show Primary = "Primary"
  show Related = "Related"
  show Upstream = "Upstream"
  show Downstream = "Downstream"
  show Dimmed = "Dimmed"
  show Neutral = "Neutral"

-- | When to show a tooltip
-- |
-- | - `OnHover`: Traditional tooltip - only when mouse is directly over element
-- | - `WhenPrimary`: Show when this element becomes Primary (from any view's hover)
-- | - `WhenRelated`: Show when this element becomes Related (use judiciously!)
data TooltipTrigger
  = OnHover      -- Only when mouse is directly over this element
  | WhenPrimary  -- When this element becomes Primary (direct label)
  | WhenRelated  -- When this element becomes Related

derive instance Eq TooltipTrigger

instance Show TooltipTrigger where
  show OnHover = "OnHover"
  show WhenPrimary = "WhenPrimary"
  show WhenRelated = "WhenRelated"

derive instance Eq ScaleExtent
derive instance Ord ScaleExtent

instance Show ScaleExtent where
  show (ScaleExtent min max) = "ScaleExtent " <> show min <> " " <> show max

-- | Zoom behavior configuration
-- |
-- | The `target` is the selection that will be transformed when zooming.
-- | Typically this is an inner <g> element, while the zoom behavior is
-- | attached to the outer <svg> element.
-- |
-- | Example:
-- | ```purescript
-- | zoomConfig = ZoomConfig
-- |   { scaleExtent: ScaleExtent 0.5 4.0  -- 50% to 400%
-- |   , targetSelector: ".zoom-group"      -- What to transform
-- |   }
-- | ```
newtype ZoomConfig = ZoomConfig
  { scaleExtent :: ScaleExtent
  , targetSelector :: String  -- CSS selector for the element to transform
  }

derive instance Eq ZoomConfig
derive instance Ord ZoomConfig

instance Show ZoomConfig where
  show (ZoomConfig cfg) =
    "ZoomConfig { scaleExtent: " <> show cfg.scaleExtent
    <> ", targetSelector: " <> show cfg.targetSelector <> " }"

-- | Drag behavior configuration
-- |
-- | - `SimpleDrag`: Basic dragging with transform
-- | - `SimulationDrag`: Drag with force simulation reheat (datum IS the simulation node)
-- | - `SimulationDragNested`: Drag where datum has a `.node` field containing the simulation node
data DragConfig
  = SimpleDrag
  | SimulationDrag String  -- Simulation ID, datum IS the node
  | SimulationDragNested String  -- Simulation ID, datum.node IS the node

derive instance Eq DragConfig
derive instance Ord DragConfig

instance Show DragConfig where
  show SimpleDrag = "SimpleDrag"
  show (SimulationDrag id) = "SimulationDrag " <> show id
  show (SimulationDragNested id) = "SimulationDragNested " <> show id

-- | Default drag configuration
-- |
-- | Enables simple drag on the element with default D3 settings.
defaultDrag :: DragConfig
defaultDrag = SimpleDrag

-- | Simulation-aware drag configuration
-- |
-- | Enables drag with force simulation reheat.
-- | When dragging starts, simulation alpha is increased to reheat.
-- | When dragging ends, simulation cools back down.
-- |
-- | Example:
-- | ```purescript
-- | nodeCircles <- append Circle [...] nodeEnter
-- | _ <- on (Drag $ simulationDrag "lesmis") nodeCircles
-- | ```
simulationDrag :: String -> DragConfig
simulationDrag = SimulationDrag

-- | Simulation-aware drag for nested datum structures
-- |
-- | Like simulationDrag, but for when the bound datum has a `.node` field
-- | containing the actual simulation node. This is useful when you're binding
-- | a wrapper type (like RenderNode) that contains the simulation node.
-- |
-- | The drag behavior will set `datum.node.fx/fy` instead of `datum.fx/fy`.
-- |
-- | Example:
-- | ```purescript
-- | -- RenderNode has { node :: SimulationNode, ... }
-- | _ <- on (Drag $ simulationDragNested "lesmis-gup") nodeCircles
-- | ```
simulationDragNested :: String -> DragConfig
simulationDragNested = SimulationDragNested

-- | Default zoom configuration
-- |
-- | Requires you to specify:
-- | - Scale extent (min/max zoom)
-- | - Target selector (what element to transform)
-- |
-- | Example:
-- | ```purescript
-- | zoom <- on (Zoom $ defaultZoom (ScaleExtent 0.5 4.0) ".zoom-group") svg
-- | ```
defaultZoom :: ScaleExtent -> String -> ZoomConfig
defaultZoom scaleExtent targetSelector = ZoomConfig { scaleExtent, targetSelector }
