-- | The vocabulary of coordinated interaction: what can happen (a hover, a
-- | brush, a selection, a focus) and how an element answers it.
-- |
-- | Elements take part through HATS behaviours (`onCoordinatedInteraction`,
-- | `onBrush`, `onCoordinatedHighlight` in `Hylograph.HATS`), whose
-- | functions capture their datum. Nothing here looks for a datum on an
-- | element.
module Hylograph.Interaction.Coordinated
  ( -- * Interaction Triggers
    InteractionTrigger(..)
  , BoundingBox
  , emptyBox

    -- * Interaction State
  , InteractionState(..)
  , isHighlighted
  , isSelected

    -- * Configuration

    -- * Registration
  , mkHoverTrigger
  , mkBrushTrigger
  , mkClearTrigger
  , mkFocusTrigger

    -- * Utilities
  , pointInBox
  , boxesOverlap
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, toNullable)
import Data.Set (Set)
import Data.Set as Set
import Effect (Effect)
import Web.DOM.Element (Element)

-- =============================================================================
-- Interaction Triggers
-- =============================================================================

-- | Bounding box for brush selections
-- |
-- | Coordinates are in the local coordinate system of the visualization.
type BoundingBox =
  { x0 :: Number  -- Left
  , y0 :: Number  -- Top
  , x1 :: Number  -- Right
  , y1 :: Number  -- Bottom
  }

-- | Empty bounding box (for clearing brush)
emptyBox :: BoundingBox
emptyBox = { x0: 0.0, y0: 0.0, x1: 0.0, y1: 0.0 }

-- | What triggered the interaction
-- |
-- | All components in a group receive the same trigger and respond based
-- | on their relationship to the triggering element/region.
data InteractionTrigger
  = HoverTrigger String
    -- ^ Element with given ID is being hovered
  | BrushTrigger BoundingBox
    -- ^ Region has been brush-selected
  | SelectionTrigger (Set String)
    -- ^ Discrete set of IDs are selected (e.g., from clicks)
  | FocusTrigger (Maybe String)
    -- ^ Single item is focused (clicked), Nothing to clear
  | ClearTrigger
    -- ^ Clear all interaction state

derive instance Eq InteractionTrigger

instance Show InteractionTrigger where
  show (HoverTrigger id) = "HoverTrigger " <> show id
  show (BrushTrigger box) = "BrushTrigger {" <> show box.x0 <> "," <> show box.y0 <> " → " <> show box.x1 <> "," <> show box.y1 <> "}"
  show (SelectionTrigger ids) = "SelectionTrigger " <> show (Set.size ids) <> " items"
  show (FocusTrigger mid) = "FocusTrigger " <> show mid
  show ClearTrigger = "ClearTrigger"

-- =============================================================================
-- Interaction State
-- =============================================================================

-- | How an element responds to the current interaction
-- |
-- | CSS classes are applied based on state:
-- | - Primary → `.coord-primary`
-- | - Related → `.coord-related`
-- | - Selected → `.coord-selected`
-- | - Dimmed → `.coord-dimmed`
-- | - Neutral → no class change
data InteractionState
  = Primary     -- Direct target of interaction (hovered element, focused item)
  | Related     -- Connected to primary (dependencies, same category)
  | Selected    -- Inside brush region or in selection set
  | Dimmed      -- Not related to current interaction
  | Neutral     -- Default state, no interaction active

derive instance Eq InteractionState
derive instance Ord InteractionState

instance Show InteractionState where
  show Primary = "Primary"
  show Related = "Related"
  show Selected = "Selected"
  show Dimmed = "Dimmed"
  show Neutral = "Neutral"

-- | Check if state represents any kind of highlighting
isHighlighted :: InteractionState -> Boolean
isHighlighted Primary = true
isHighlighted Related = true
isHighlighted _ = false

-- | Check if state represents selection
isSelected :: InteractionState -> Boolean
isSelected Selected = true
isSelected Primary = true  -- Primary is implicitly selected
isSelected _ = false

-- =============================================================================
-- Utilities
-- =============================================================================

-- | Test if a point is inside a bounding box
pointInBox :: { x :: Number, y :: Number } -> BoundingBox -> Boolean
pointInBox { x, y } { x0, y0, x1, y1 } =
  x >= x0 && x <= x1 && y >= y0 && y <= y1

-- | Test if two bounding boxes overlap
boxesOverlap :: BoundingBox -> BoundingBox -> Boolean
boxesOverlap a b =
  a.x0 <= b.x1 && a.x1 >= b.x0 &&
  a.y0 <= b.y1 && a.y1 >= b.y0

-- =============================================================================
-- FFI
-- =============================================================================

-- | Convert InteractionState to Int for FFI
stateToInt :: InteractionState -> Int
stateToInt Primary = 0
stateToInt Related = 1
stateToInt Selected = 2
stateToInt Dimmed = 3
stateToInt Neutral = 4

-- | Create a HoverTrigger
mkHoverTrigger :: String -> InteractionTrigger
mkHoverTrigger = mkHoverTrigger_

-- | Create a BrushTrigger
mkBrushTrigger :: BoundingBox -> InteractionTrigger
mkBrushTrigger = mkBrushTrigger_

-- | Create a ClearTrigger
mkClearTrigger :: InteractionTrigger
mkClearTrigger = mkClearTrigger_

-- | Create a FocusTrigger
mkFocusTrigger :: Maybe String -> InteractionTrigger
mkFocusTrigger = mkFocusTrigger_ <<< toNullable

-- FFI imports
foreign import mkHoverTrigger_ :: String -> InteractionTrigger
foreign import mkBrushTrigger_ :: BoundingBox -> InteractionTrigger
foreign import mkClearTrigger_ :: InteractionTrigger
foreign import mkFocusTrigger_ :: Nullable String -> InteractionTrigger
