-- | HATS Tick-Driven Interpreter
-- |
-- | Draws a HATS tree into the DOM, and draws it again when it changes.
-- |
-- | Since Hylograph 2.0 this is a backend, not a walker. A tree is resolved
-- | to a scene, the scene is compared with the one drawn last (see
-- | `Hylograph.HATS.Scene`: that comparison is pure, and is the only place
-- | keys are compared), and this module carries the difference out on
-- | elements. What was drawn is kept here, per container; nothing is read
-- | back from the document: not an attribute, a key, a tag or a datum.
module Hylograph.HATS.InterpreterTick
  ( rerender
  , rerenderInto
  , clearContainer
  , clearAllHighlights
  , RerenderResult
  , SelectionMap
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (traverse_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Hylograph.Behavior.Types (DragConfig(..), ZoomConfig(..), ScaleExtent(..), HighlightClass, TooltipTrigger(..))
import Hylograph.Behavior.Types (HighlightClass(..)) as HC
import Hylograph.Element.Types (RenderContext(..))
import Hylograph.HATS (Tree, ThunkedBehavior(..))
import Hylograph.HATS.Scene (Backend, Datum, Drawn, Move, Phase(..))
import Hylograph.HATS.Scene as Scene
import Hylograph.HATS.Stage as Stage
import Hylograph.HATS.Transitions (HATSTransitions(..), ElementTransitions, toTickEasing)
import Hylograph.Interaction.Coordinated (InteractionState, InteractionTrigger(..), BoundingBox)
import Hylograph.Interaction.Coordinated (InteractionState(..)) as IS
import Hylograph.Internal.Element.Operations (createElementWithNS)
import Web.DOM.Document (Document)
import Web.DOM.Element (Element)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window (document)

-- | Selection map - named selections for later access
type SelectionMap = Map String (Array Element)

-- | Result of rerender - selections plus optional transitions to tick
type RerenderResult =
  { selections :: SelectionMap
  , transitions :: Maybe HATSTransitions
  }

-- | Draw a tree into the element a selector names, changing what an
-- | earlier draw into it left there.
-- |
-- | Note: Tree has no type parameter - it composes freely
rerender :: String -> Tree -> Effect RerenderResult
rerender selector tree = do
  doc <- window >>= document >>= pure <<< HTMLDocument.toDocument
  container <- selectElement selector doc
  rerenderTree doc container tree

-- | Clear all children from a container (no-op if selector doesn't match)
clearContainer :: String -> Effect Unit
clearContainer = clearContainer_

foreign import clearContainer_ :: String -> Effect Unit

-- | Re-render into a named selection from a previous render
rerenderInto :: SelectionMap -> String -> Tree -> Effect RerenderResult
rerenderInto selections name tree = do
  doc <- window >>= document >>= pure <<< HTMLDocument.toDocument
  case Map.lookup name selections of
    Nothing -> pure { selections: Map.empty, transitions: Nothing }
    Just elements -> case Array.head elements of
      Nothing -> pure { selections: Map.empty, transitions: Nothing }
      Just container -> rerenderTree doc container tree

-- | Resolve, diff, apply.
rerenderTree :: Document -> Element -> Tree -> Effect RerenderResult
rerenderTree doc container tree = do
  moving <- { entering: _, updating: _, exiting: _ } <$> newBag <*> newBag <*> newBag
  let backend = domBackend doc moving
  drawn <- Stage.readStage container
  old <- case toMaybe drawn of
    -- A container never drawn into holds only what this draw puts there.
    Nothing -> removeChildElements container $> []
    Just stage
      | stage.settled -> pure stage.scenes
      | otherwise -> Scene.refresh backend stage.scenes
  asOf <- Stage.happeningsSoFar
  context <- isSvgElement container <#> if _ then SVGContext else HTMLContext
  let resolved = Scene.resolve context tree
  traverse_ (warnOnce <<< Scene.describeProblem) resolved.problems
  now <- Scene.applyPatch backend container old (Scene.diff old resolved.scenes)
  Stage.writeStage container asOf now
  moves <- { entering: _, updating: _, exiting: _ } <$> readBag moving.entering <*> readBag moving.updating <*> readBag moving.exiting
  pure
    { selections: Scene.selections now
    , transitions:
        if Array.null moves.entering && Array.null moves.updating && Array.null moves.exiting then Nothing
        else Just (HATSTransitions moves)
    }

type Moving =
  { entering :: Bag ElementTransitions
  , updating :: Bag ElementTransitions
  , exiting :: Bag ElementTransitions
  }

-- | Somewhere to put things one at a time during a draw.
foreign import data Bag :: Type -> Type
foreign import newBag :: forall a. Effect (Bag a)
foreign import putInBag :: forall a. Bag a -> a -> Effect Unit
foreign import readBag :: forall a. Bag a -> Effect (Array a)

-- | The DOM as a render target. Moves that begin during a draw are
-- | collected in `moving`, for the caller to tick.
domBackend :: Document -> Moving -> Backend Element
domBackend doc moving =
  { create: \kind -> createElementWithNS kind doc
  , remove: discardElement
  , setAttr: Stage.drawAttribute
  , removeAttr: Stage.undrawAttribute
  , setBehaviors: applyBehaviors
  , label: \element { join, key } datum -> labelItem element join key datum
  , keep: \element datum -> do
      bindDatum element datum
      Stage.keepElement element
  , order: orderChildren
  , move: beginMoves
  , current: \element -> Stage.currentOf element <#> \now ->
      { values: map (\{ name, value } -> Tuple name value) now.values, gone: now.gone }
  }
  where
  beginMoves :: Element -> Phase -> Array Move -> Scene.Attrs -> Effect Unit
  beginMoves element phase moves held = do
    begun <- Stage.beginMoves element (phaseNumber phase)
      (map (\move -> { name: move.name, fromText: move.fromText }) moves)
      (map (\(Tuple name value) -> { name, value }) held)
    let
      transitions =
        { element
        , phase: begun.phase
        , attrs: Array.zipWith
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
    case phase of
      Entering -> putInBag moving.entering transitions
      Updating -> putInBag moving.updating transitions
      Exiting -> putInBag moving.exiting transitions

  phaseNumber = case _ of
    Entering -> 0
    Updating -> 1
    Exiting -> 2

-- ==========================================================================
-- Behavior Application (Thunked)
-- ==========================================================================

-- Give an element the behaviours of the tree being drawn, and only those.
-- An element is drawn many times (every rerender), so this replaces what
-- the last tree gave it: handlers are swapped, not stacked, and a
-- behaviour the new tree does not ask for is taken away. Called for new
-- elements and for kept ones alike; see the FFI for how.
applyBehaviors :: Element -> Array ThunkedBehavior -> Effect Unit
applyBehaviors el behaviors = do
  beginBehaviors el
  traverse_ (applyBehavior el) behaviors
  endBehaviors el

applyBehavior :: Element -> ThunkedBehavior -> Effect Unit
applyBehavior el = case _ of
  ThunkedMouseEnter handler -> attachMouseEnterThunked el handler
  ThunkedMouseLeave handler -> attachMouseLeaveThunked el handler
  ThunkedClick handler -> attachClickThunked el handler
  ThunkedClickWithModifier plainHandler modifierHandler ->
    attachClickWithModifierPurs el plainHandler modifierHandler
  -- Drag, zoom and brush configure the element; they are attached the
  -- first time an element is given them and left alone after that.
  ThunkedDrag SimpleDrag -> attachOnce el "drag" (attachSimpleDrag el)
  ThunkedDrag (SimulationDrag simId) -> attachOnce el "drag" (attachSimulationDragById el simId)
  ThunkedDrag (SimulationDragNested simId) -> attachOnce el "drag" (attachSimulationDragNestedById el simId)
  ThunkedZoom (ZoomConfig cfg) ->
    let ScaleExtent minScale maxScale = cfg.scaleExtent
    in attachOnce el "zoom" (attachZoom el minScale maxScale cfg.targetSelector)
  ThunkedCoordinatedHighlight config ->
    let
      -- Wrap classify to convert HighlightClass to Int for FFI
      classifyAsInt :: String -> Int
      classifyAsInt hoveredId = highlightClassToInt (config.classify hoveredId)

      -- Convert TooltipTrigger to Int for FFI
      triggerAsInt = tooltipTriggerToInt config.tooltipTrigger
    in attachCoordinatedHighlightThunked el config.identify classifyAsInt (toNullable config.group) (toNullable config.tooltipContent) triggerAsInt (toNullable config.tooltipBorderColor)
  ThunkedCoordinatedInteraction config ->
    let
      -- Separate respond functions for each trigger type
      -- JS calls these with raw data, PureScript constructs the ADT
      respondToHover :: String -> Int
      respondToHover hoveredId = interactionStateToInt (config.respond (HoverTrigger hoveredId))

      respondToBrush :: BoundingBox -> Int
      respondToBrush box = interactionStateToInt (config.respond (BrushTrigger box))

      respondToClear :: Unit -> Int
      respondToClear _ = interactionStateToInt (config.respond ClearTrigger)
    in attachCoordinatedInteractionThunked el config.identify respondToHover respondToBrush respondToClear config.position (toNullable config.group)
  ThunkedBrush config ->
    attachOnce el "brush" (void $ attachCoordinatedBrushThunked el config.extent (toNullable config.group))
  ThunkedPointerDown handler -> attachPointerDownThunked el handler
  ThunkedInput handler -> attachInputThunked el handler

-- ============================================================================
-- FFI
-- ============================================================================

foreign import selectElement :: String -> Document -> Effect Element
foreign import isSvgElement :: Element -> Effect Boolean

-- | Take away a container's child elements (what was there before the
-- | first draw into it).
foreign import removeChildElements :: Element -> Effect Unit

-- | Take an element out of the document, with everything in it; its
-- | coordinated behaviours leave their registries.
foreign import discardElement :: Element -> Effect Unit

-- | Put these children of an element in this order, moving only those that
-- | are out of place and putting in those that are not yet there.
foreign import orderChildren :: Element -> Array Element -> Effect Unit

-- | Mark a new element as an item of a join: the join's name and the item's
-- | key, as attributes (for a stylesheet or a reader of the document; the
-- | interpreter never reads them), and the datum, for the simulation code
-- | that still looks for it on the element.
foreign import labelItem :: Element -> String -> String -> Datum -> Effect Unit
foreign import bindDatum :: Element -> Datum -> Effect Unit

-- | Say something on the console, once however often it is said.
foreign import warnOnce :: String -> Effect Unit

-- Thunked behavior FFI - handlers are invoked without datum
foreign import attachMouseEnterThunked :: Element -> (Unit -> Effect Unit) -> Effect Unit
foreign import attachMouseLeaveThunked :: Element -> (Unit -> Effect Unit) -> Effect Unit
foreign import attachClickThunked :: Element -> (Unit -> Effect Unit) -> Effect Unit
foreign import attachPointerDownThunked :: Element -> (Unit -> Effect Unit) -> Effect Unit
foreign import attachInputThunked :: Element -> (String -> Effect Unit) -> Effect Unit
foreign import attachClickWithModifierThunked :: Element -> (Unit -> Effect Unit) -> (Unit -> Effect Unit) -> Effect Unit

-- | Forget the handlers an element was given by the tree drawn before; the
-- | `attach*` calls that follow give it this tree's. `endBehaviors` then
-- | drops what was not asked for again.
foreign import beginBehaviors :: Element -> Effect Unit
foreign import endBehaviors :: Element -> Effect Unit

-- | Run an attachment the first time an element is given a behaviour of this
-- | kind, and not again.
foreign import attachOnce :: Element -> String -> Effect Unit -> Effect Unit
foreign import attachZoom :: Element -> Number -> Number -> String -> Effect Unit
foreign import attachSimpleDrag :: Element -> Effect Unit
foreign import attachSimulationDragById :: Element -> String -> Effect Unit
foreign import attachSimulationDragNestedById :: Element -> String -> Effect Unit
foreign import attachCoordinatedHighlightThunked
  :: Element
  -> (Unit -> String)       -- identifyThunk
  -> (String -> Int)        -- classifyFn (returns HighlightClass as Int)
  -> Nullable String        -- groupName
  -> Nullable (Unit -> String)  -- tooltipContentThunk (optional)
  -> Int                    -- tooltipTrigger (OnHover=0, WhenPrimary=1, WhenRelated=2)
  -> Nullable String        -- tooltipBorderColor (optional CSS color)
  -> Effect Unit

foreign import attachCoordinatedInteractionThunked
  :: Element
  -> (Unit -> String)                                   -- identifyThunk
  -> (String -> Int)                                    -- respondToHover (hoveredId -> state)
  -> (BoundingBox -> Int)                               -- respondToBrush (box -> state)
  -> (Unit -> Int)                                      -- respondToClear (_ -> state)
  -> Maybe (Unit -> { x :: Number, y :: Number })       -- positionThunk (optional)
  -> Nullable String                                    -- groupName
  -> Effect Unit

foreign import attachCoordinatedBrushThunked
  :: Element
  -> BoundingBox                                        -- extent
  -> Nullable String                                    -- groupName
  -> Effect Unit

foreign import setCursorPointer :: Element -> Effect Unit

-- | Clear all coordinated highlights and tooltips.
-- | Call this when tearing down a visualization (e.g. scene transitions)
-- | to ensure no stale tooltips or highlight classes persist.
foreign import clearAllHatsHighlights :: Effect Unit

-- | Public alias for clearAllHatsHighlights
clearAllHighlights :: Effect Unit
clearAllHighlights = clearAllHatsHighlights

-- | Attach modifier-aware click handler using purescript-web-uievents
-- | (The name is historical: it was once written without FFI.)
attachClickWithModifierPurs
  :: Element
  -> (Unit -> Effect Unit)
  -> (Unit -> Effect Unit)
  -> Effect Unit
attachClickWithModifierPurs = attachClickWithModifierThunked

-- | Convert HighlightClass to Int for FFI
-- | Must match the constants in InterpreterTick.js
highlightClassToInt :: HighlightClass -> Int
highlightClassToInt = case _ of
  HC.Primary -> 0
  HC.Related -> 1
  HC.Dimmed -> 2
  HC.Neutral -> 3
  HC.Upstream -> 4
  HC.Downstream -> 5

-- | Convert TooltipTrigger to Int for FFI
-- | Must match TT_* constants in InterpreterTick.js
tooltipTriggerToInt :: TooltipTrigger -> Int
tooltipTriggerToInt = case _ of
  OnHover -> 0
  WhenPrimary -> 1
  WhenRelated -> 2

-- | Convert InteractionState to Int for FFI (matches Coordinated.stateToInt)
interactionStateToInt :: InteractionState -> Int
interactionStateToInt = case _ of
  IS.Primary -> 0
  IS.Related -> 1
  IS.Selected -> 2
  IS.Dimmed -> 3
  IS.Neutral -> 4
