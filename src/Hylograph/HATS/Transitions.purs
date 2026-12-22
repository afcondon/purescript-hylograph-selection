-- | HATS Tick-Driven Transitions
-- |
-- | Provides tick-driven transition state management for HATS GUP animations.
-- | Instead of using Web Animations API, transitions are driven by explicit
-- | tick calls, allowing integration with force simulations and other tick sources.
-- |
-- | Architecture note: The transition primitives (Tick, Easing, Interpolate, Engine)
-- | live in Hylograph.Transition.*. These are general-purpose and could potentially be
-- | extracted to a separate hylograph-transitions library in the future, mirroring
-- | D3's d3-ease/d3-interpolate/d3-transition structure.
-- |
-- | Usage:
-- | ```purescript
-- | -- In your component, after rerender:
-- | result <- HATS.rerenderWithTransitions selector tree
-- | case result.transitions of
-- |   Nothing -> pure unit
-- |   Just ts -> startTickLoop ts
-- |
-- | -- In your tick handler:
-- | case tickTransitions deltaMs transitions of
-- |   Complete -> stopTickLoop
-- |   Running newTs -> continue with newTs
-- | ```
module Hylograph.HATS.Transitions
  ( -- * Transition state types
    HATSTransitions(..)
  , ElementTransitions
  , AttrTransition
  , TransitionResult(..)
    -- * Any render target
  , ElementTransitionsOf
  , MovingOf
  , beginMoves
  , tickMoving
    -- * Tick function
  , tickTransitions
  , isComplete
    -- * Easing conversion
  , toTickEasing
  ) where

import Prelude

import Data.Array (filter, filterA, null, zipWith)
import Data.Foldable (all)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (traverse, traverse_)
import Hylograph.HATS.Stage as Stage
import Effect (Effect)
import Hylograph.Transition.Types (Easing(..)) as HATS
import Hylograph.Transition.Tick (Progress, lerp)
import Hylograph.Transition.Tick as Tick
import Data.Tuple (Tuple(..))
import Hylograph.HATS.Scene (Move, Phase(..))
import Unsafe.Coerce (unsafeCoerce)
import Web.DOM.Element (Element)


-- =============================================================================
-- Types
-- =============================================================================

-- | State for a single attribute transition
type AttrTransition =
  { attrName :: String
  , from :: Number
  , to :: Number
  , unit :: String         -- Written after each value: "%", "px", or "" for none
  , elapsed :: Number      -- Milliseconds elapsed
  , duration :: Number     -- Total duration in ms
  , delay :: Number        -- Delay before starting in ms
  , easing :: Tick.Easing  -- Easing function
  , number :: Int          -- Which move of this attribute this is; a later
                           -- draw or move of the attribute supersedes it
  }

-- | All transitions for one element
type ElementTransitions = ElementTransitionsOf Element

-- | The same for any render target's handles (`Hylograph.HATS.Scene`'s
-- | `Backend h`): a canvas ticks its marks exactly as the DOM ticks its
-- | elements.
type ElementTransitionsOf h =
  { element :: h
  , phase :: Int           -- Which enter or exit of the element this is
  , attrs :: Array AttrTransition
  }

-- | Everything moving on one target, by phase.
type MovingOf h =
  { entering :: Array (ElementTransitionsOf h)
  , updating :: Array (ElementTransitionsOf h)
  , exiting :: Array (ElementTransitionsOf h)
  }

-- | All active HATS transitions
-- | Entering/updating elements just need attr updates
-- | Exiting elements need to be removed when complete
newtype HATSTransitions = HATSTransitions (MovingOf Element)

-- | Result of ticking transitions
data TransitionResult
  = Running HATSTransitions  -- Still animating
  | Complete                 -- All done

-- =============================================================================
-- Tick Function
-- =============================================================================

-- | Advance all transitions by deltaMs and apply current values to DOM
-- |
-- | Returns Running with updated state, or Complete when all finished.
tickTransitions :: Number -> HATSTransitions -> Effect TransitionResult
tickTransitions deltaMs (HATSTransitions ts) =
  tickMoving deltaMs ts <#> case _ of
    Nothing -> Complete
    Just still -> Running (HATSTransitions still)

-- | Advance everything moving on a target by deltaMs and write where each
-- | attribute has got to. `Nothing` when it has all arrived.
tickMoving :: forall h. Number -> MovingOf h -> Effect (Maybe (MovingOf h))
tickMoving deltaMs ts = do
  -- Tick and apply entering transitions
  entering' <- traverse (tickElement deltaMs) ts.entering
  let activeEntering = filter (not <<< elementComplete) entering'
  -- An element whose enter is over loses what only its enter phase named.
  traverse_ (\et -> Stage.endEnter (asElement et.element)) (filter elementComplete entering')

  -- Tick and apply updating transitions
  updating' <- traverse (tickElement deltaMs) ts.updating
  let activeUpdating = filter (not <<< elementComplete) updating'

  -- Tick exiting transitions and remove completed ones
  exiting' <- traverse (tickElement deltaMs) ts.exiting
  let completedExits = filter elementComplete exiting'
  let activeExiting = filter (not <<< elementComplete) exiting'

  -- Remove completed exit elements
  -- (unless the element has been kept since: its key came back)
  traverse_ (\et -> Stage.endExit (asElement et.element) et.phase) completedExits

  pure
    if null activeEntering && null activeUpdating && null activeExiting then Nothing
    else Just { entering: activeEntering, updating: activeUpdating, exiting: activeExiting }

-- | The stage's tables take any handle: one that is not a DOM element
-- | says how it is written to (see Stage's foreign module).
asElement :: forall h. h -> Element
asElement = unsafeCoerce

-- | Begin these moves on a mark, and give them as something to tick.
-- | `held` are the attributes an entering mark holds until its moves end.
beginMoves :: forall h. h -> Phase -> Array Move -> Array (Tuple String String) -> Effect (ElementTransitionsOf h)
beginMoves element phase moves held = do
  begun <- Stage.beginMoves (asElement element)
    ( case phase of
        Entering -> 0
        Updating -> 1
        Exiting -> 2
    )
    (map (\move -> { name: move.name, fromText: move.fromText }) moves)
    (map (\(Tuple name value) -> { name, value }) held)
  pure
    { element
    , phase: begun.phase
    , attrs: zipWith
        ( \move number ->
            { attrName: move.name
            , from: move.from
            , to: move.to
            , unit: move.unit
            , elapsed: 0.0
            , duration: move.duration
            , delay: move.delay
            , easing: toTickEasing move.easing
            , number
            }
        )
        moves
        begun.numbers
    }

-- | Check if all transitions are complete (without ticking)
isComplete :: HATSTransitions -> Boolean
isComplete (HATSTransitions ts) =
  all elementComplete ts.entering &&
  all elementComplete ts.updating &&
  all elementComplete ts.exiting

-- =============================================================================
-- Internal: Element and Attribute Ticking
-- =============================================================================

-- | Tick all attributes on an element and apply current values
tickElement :: forall h. Number -> ElementTransitionsOf h -> Effect (ElementTransitionsOf h)
tickElement deltaMs et = do
  -- Tick each attribute
  let ticked = map (tickAttr deltaMs) et.attrs
  -- Write where each has got to. A move that a later draw (or move) of
  -- the attribute has superseded writes nothing and is dropped.
  inCharge <- filterA (applyAttr (asElement et.element)) ticked
  -- A move that has arrived is over.
  traverse_ (\attr -> Stage.endMove (asElement et.element) attr.attrName attr.number) (filter attrComplete inCharge)
  pure et { attrs = filter (not <<< attrComplete) inCharge }

-- | Tick a single attribute transition
tickAttr :: Number -> AttrTransition -> AttrTransition
tickAttr deltaMs attr =
  attr { elapsed = attr.elapsed + deltaMs }

-- | Apply current interpolated value to DOM
applyAttr :: Element -> AttrTransition -> Effect Boolean
applyAttr el attr =
  Stage.tickAttribute el attr.attrName attr.number (show (currentAttrValue attr) <> attr.unit)

-- | Get the current interpolated value for an attribute
currentAttrValue :: AttrTransition -> Number
currentAttrValue attr =
  let
    -- Account for delay
    effectiveElapsed = max 0.0 (attr.elapsed - attr.delay)
    -- Calculate raw progress (0 to 1)
    rawProgress = if attr.duration <= 0.0
      then 1.0
      else min 1.0 (effectiveElapsed / attr.duration)
    -- Apply easing
    easedProgress = attr.easing rawProgress
  in
    lerp attr.from attr.to easedProgress

-- | Check if an element's transitions are all complete
elementComplete :: forall h. ElementTransitionsOf h -> Boolean
elementComplete et = all attrComplete et.attrs

-- | Check if a single attribute transition is complete
attrComplete :: AttrTransition -> Boolean
attrComplete attr = attr.elapsed >= (attr.duration + attr.delay)

-- =============================================================================
-- Easing Conversion
-- =============================================================================

-- | Convert HATS Easing to Tick Easing function
toTickEasing :: Maybe HATS.Easing -> Tick.Easing
toTickEasing = case _ of
  Nothing -> Tick.easeOutCubic  -- Default
  Just e -> case e of
    HATS.Linear -> Tick.linear
    HATS.Cubic -> Tick.easeOutCubic
    HATS.CubicIn -> Tick.easeInCubic
    HATS.CubicOut -> Tick.easeOutCubic
    HATS.CubicInOut -> Tick.easeInOutCubic
    HATS.Quad -> Tick.easeOutQuad
    HATS.QuadIn -> Tick.easeInQuad
    HATS.QuadOut -> Tick.easeOutQuad
    HATS.QuadInOut -> Tick.easeInOutQuad
    HATS.Sin -> Tick.easeOutSin
    HATS.SinIn -> Tick.easeInSin
    HATS.SinOut -> Tick.easeOutSin
    HATS.SinInOut -> Tick.easeInOutSin
    HATS.Exp -> Tick.easeOutExp
    HATS.ExpIn -> Tick.easeInExp
    HATS.ExpOut -> Tick.easeOutExp
    HATS.ExpInOut -> Tick.easeInOutExp
    HATS.Circle -> Tick.easeOutCircle
    HATS.CircleIn -> Tick.easeInCircle
    HATS.CircleOut -> Tick.easeOutCircle
    HATS.CircleInOut -> Tick.easeInOutCircle
    HATS.Elastic -> Tick.easeOutElastic
    HATS.ElasticIn -> Tick.easeInElastic
    HATS.ElasticOut -> Tick.easeOutElastic
    HATS.ElasticInOut -> Tick.easeInOutElastic
    HATS.Back -> Tick.easeOutBack
    HATS.BackIn -> Tick.easeInBack
    HATS.BackOut -> Tick.easeOutBack
    HATS.BackInOut -> Tick.easeInOutBack
    HATS.Bounce -> Tick.easeOutBounce
    HATS.BounceIn -> Tick.easeInBounce
    HATS.BounceOut -> Tick.easeOutBounce
    HATS.BounceInOut -> Tick.easeInOutBounce
