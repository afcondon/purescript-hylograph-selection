-- | HATS Tick-Driven Interpreter
-- |
-- | Renders HATS trees to DOM with tick-driven transitions.
-- |
-- | This interpreter works with the unparameterized Tree type where:
-- | - Folds are existentially wrapped (SomeFold)
-- | - Attributes and behaviors are thunks that captured their values
module Hylograph.HATS.InterpreterTick
  ( rerender
  , rerenderInto
  , clearContainer
  , clearAllHighlights
  , RerenderResult
  , SelectionMap
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Int (toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Tuple (Tuple(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Time.Duration (Milliseconds(..))
import Data.Foldable (traverse_)
import Data.Traversable (traverse)
import Data.TraversableWithIndex (traverseWithIndex)
import Effect (Effect, foreachE)

import Hylograph.HATS (Tree(..), SomeFold, runSomeFold, Enumeration(..), Assembly(..), TraversalOrder(..), Attr(..), ThunkedBehavior(..), GUPSpec, PhaseSpec)
import Hylograph.HATS.Measure (spanBetween)
import Hylograph.HATS.Transitions (HATSTransitions(..), ElementTransitions, AttrTransition, toTickEasing)
import Hylograph.Behavior.Types (DragConfig(..), ZoomConfig(..), ScaleExtent(..), HighlightClass(..), TooltipTrigger(..))
import Hylograph.Behavior.Types (HighlightClass(..)) as HC
import Hylograph.Interaction.Coordinated (InteractionState(..), InteractionTrigger(..), BoundingBox)
import Hylograph.Interaction.Coordinated (InteractionState(..)) as IS
import Hylograph.Element.Types (ElementType(..), RenderContext(..), elementContext)
import Hylograph.Internal.Element.Operations (createElementWithNS, elementTypeToString)
import Web.DOM.Element (Element)
import Web.DOM.Element (toNode) as Element
import Web.DOM.Node (appendChild) as Node
import Web.DOM.Document (Document)
import Web.HTML (window)
import Web.HTML.Window (document)
import Web.HTML.HTMLDocument as HTMLDocument
import Data.Nullable (Nullable, toNullable)

-- | Selection map - named selections for later access
type SelectionMap = Map String (Array Element)

-- | Result of rerender - selections plus optional transitions to tick
type RerenderResult =
  { selections :: SelectionMap
  , transitions :: Maybe HATSTransitions
  }

-- | Internal result type that accumulates transitions during interpretation
type InterpResult =
  { selections :: SelectionMap
  , entering :: Array (Array ElementTransitions)
  , updating :: Array (Array ElementTransitions)
  , exiting :: Array (Array ElementTransitions)
  }

-- | Result of processing a tree node - tracks how many DOM elements were created
type ProcessResult = { result :: InterpResult, elementsCreated :: Int }

-- | Re-render a HATS tree with GUP, returning tick-driven transitions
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

-- | The GUP-aware interpreter with tick-driven transitions
rerenderTree :: Document -> Element -> Tree -> Effect RerenderResult
rerenderTree doc parent tree = do
  { result } <- goWithDomIdx parent 0 tree
  let allEntering = Array.concat result.entering
  let allUpdating = Array.concat result.updating
  let allExiting = Array.concat result.exiting
  let hasTransitions = not (Array.null allEntering && Array.null allUpdating && Array.null allExiting)
  pure
    { selections: result.selections
    , transitions: if hasTransitions
        then Just $ HATSTransitions
          { entering: allEntering
          , updating: allUpdating
          , exiting: allExiting
          }
        else Nothing
    }
  where
  emptyResult :: InterpResult
  emptyResult = { selections: Map.empty, entering: [], updating: [], exiting: [] }

  -- Process children tracking cumulative DOM position (not logical index)
  -- Returns { result, elementsCreated } to track how many DOM elements were made
  --
  -- The children are matched to the elements already there by position, so
  -- a tree with fewer children than the last leaves elements past the end:
  -- whatever follows the positions this tree occupies is no longer drawn,
  -- and goes. (A fold's exiting elements that wait for their transition are
  -- counted among those positions, so they stay until it ends.)
  processChildren :: Element -> Array Tree -> Effect InterpResult
  processChildren p children = do
    { result, domIdx } <- Array.foldM processChild { result: emptyResult, domIdx: 0 } children
    removeChildrenFrom p domIdx
    pure result
    where
    processChild :: { result :: InterpResult, domIdx :: Int } -> Tree -> Effect { result :: InterpResult, domIdx :: Int }
    processChild { result: acc, domIdx } child = do
      { result, elementsCreated } <- goWithDomIdx p domIdx child
      pure { result: combineResults acc result, domIdx: domIdx + elementsCreated }

  -- Track DOM position to find existing elements correctly
  goWithDomIdx :: Element -> Int -> Tree -> Effect ProcessResult
  goWithDomIdx p domIdx = case _ of
    Empty -> pure { result: emptyResult, elementsCreated: 0 }

    -- The element at this position is kept only if it is what the tree asks
    -- for: the same kind of element, and not one of a join's items. Anything
    -- else is replaced, children and behaviours with it, rather than
    -- reshaped. A kept element is given this tree's attributes, and loses
    -- those an earlier tree gave it that this one does not name.
    Elem spec -> do
      existingChildren <- getChildElements p
      el <- case Array.index existingChildren domIdx of
        Just existing -> do
          kept <- isStaticElementOfKind existing (elementNamespace spec.elemType) (elementTypeToString spec.elemType)
          if kept then pure existing
          else do
            replacement <- createElementWithNS spec.elemType doc
            replaceElement existing replacement
            pure replacement
        Nothing -> do
          el <- createElementWithNS spec.elemType doc
          appendTo p el
          pure el
      drawAttrs el spec.attrs
      applyBehaviors el spec.behaviors
      childResult <- processChildren el spec.children
      pure { result: childResult, elementsCreated: 1 }

    MkFold someFold -> runSomeFold someFold \spec -> do
      -- Process Fold inline to avoid skolem escape from captured variables
      let items = runEnumeration spec.enumerate
      let newKeys = Set.fromFoldable (map spec.keyFn items)

      let tagName = elementTypeToTagName spec.elementType
      existingEls <- getChildElementsForFold p tagName spec.name
      existingKeysAndEls <- traverse (\el -> do
        k <- getKey el
        pure { key: k, element: el }
      ) existingEls

      -- Where this fold's elements belong among their siblings: in front of
      -- whatever follows the fold's last element. Read before EXIT, which may
      -- remove that last element.
      anchor <- foldAnchor p existingEls domIdx

      let existingKeys = Set.fromFoldable (map _.key existingKeysAndEls)
      let enterKeys = Set.difference newKeys existingKeys
      let updateKeys = Set.intersection newKeys existingKeys
      let exitKeys = Set.difference existingKeys newKeys

      -- Process EXIT
      exitTransitions <- traverseWithIndex (\exitIdx { key, element } ->
        if Set.member key exitKeys
          then case spec.gup of
            Just gupSpec -> case gupSpec.exit of
              Just phaseSpec -> do
                -- Create transitions FIRST (reads current values as "from")
                transitions <- createExitTransitions element phaseSpec exitIdx
                -- What no transition moves (a colour, an attribute the
                -- element lacks) is set to its exit value now.
                setWhatDoesNotMove element transitions phaseSpec.attrs
                -- An exiting element can come back (its key returns before
                -- the transition ends): the next template then takes away
                -- what the exit phase gave it.
                noteAttributes element (map attrName phaseSpec.attrs)
                pure $ Just { element, attrs: transitions }
              Nothing -> do
                removeElement element
                pure Nothing
            Nothing -> do
              removeElement element
              pure Nothing
          else pure Nothing
      ) existingKeysAndEls

      -- Process UPDATE
      updateTransitions <- traverseWithIndex (\updateIdx { key, element } ->
        if Set.member key updateKeys
          then case Array.find (\d -> spec.keyFn d == key) items of
            Just datum -> do
              -- Bind updated datum for behaviors that read __data__
              bindDatum element datum
              -- Get the template tree for this datum (captures datum in closures)
              let templateTree = spec.template datum
              let templateAttrs = case templateTree of
                    Elem elemSpec -> elemSpec.attrs
                    _ -> []
              let templateChildren = case templateTree of
                    Elem elemSpec -> elemSpec.children
                    _ -> []
              -- The kept element gets this render's behaviours, which close
              -- over this render's datum.
              case templateTree of
                Elem elemSpec -> applyBehaviors element elemSpec.behaviors
                _ -> pure unit
              case spec.gup of
                Just gupSpec -> case gupSpec.update of
                  Just phaseSpec -> do
                    transitions <- createUpdateTransitions element templateAttrs phaseSpec updateIdx
                    -- What no transition moves (a colour, an attribute the
                    -- element did not have, or every attribute when the
                    -- phase has no transition) is set to its new value now.
                    setWhatDoesNotMove element transitions templateAttrs
                    keepOnlyAttributes element (map attrName templateAttrs)
                    -- Clear and rebuild children for UPDATE
                    clearChildren element
                    _ <- traverse (goWithDatum element) templateChildren
                    pure $ Just { element, attrs: transitions }
                  Nothing -> do
                    drawAttrs element templateAttrs
                    -- Clear and rebuild children for UPDATE
                    clearChildren element
                    _ <- traverse (goWithDatum element) templateChildren
                    pure Nothing
                Nothing -> do
                  drawAttrs element templateAttrs
                  -- Clear and rebuild children for UPDATE
                  clearChildren element
                  _ <- traverse (goWithDatum element) templateChildren
                  pure Nothing
            Nothing -> pure Nothing
          else pure Nothing
      ) existingKeysAndEls

      -- Process ENTER
      let enterItems = Array.filter (\d -> Set.member (spec.keyFn d) enterKeys) items
      enterResults <- traverseWithIndex (renderEnteringItem p spec.name spec.keyFn spec.template spec.gup) enterItems

      let updateKeysAndEls = Array.filter (\{ key } -> Set.member key updateKeys) existingKeysAndEls
      let updateElements = map _.element updateKeysAndEls
      let enterElements = map _.element enterResults
      let childMaps = Array.foldl Map.union Map.empty (map _.childSelections enterResults)

      -- ORDER: the kept and the entering elements, in the order of the data.
      -- Entering elements were appended to the parent; without this step the
      -- document order (which in SVG is the paint order) would depend on the
      -- history of the data rather than on the data. D3's `selection.join`
      -- ends with `.order()` for the same reason.
      let elementByKey = Map.fromFoldable
            ( map (\{ key, element } -> Tuple key element) updateKeysAndEls
                <> Array.zipWith (\d r -> Tuple (spec.keyFn d) r.element) enterItems enterResults
            )
      let inDataOrder = Array.mapMaybe (\d -> Map.lookup (spec.keyFn d) elementByKey) items
      placeInDataOrder p inDataOrder anchor

      -- Count the positions this fold occupies in its parent: updated, entered,
      -- and exiting elements that stay in the DOM until their transition ends.
      let lingering = Array.length (Array.catMaybes exitTransitions)
      let liveElements = Array.length updateElements + Array.length enterElements
      let totalElements = liveElements + lingering

      -- With duplicate keys `inDataOrder` names an element twice and misses
      -- another; fall back to kept-then-entered so no element is dropped.
      let selected =
            if Array.length inDataOrder == liveElements then inDataOrder
            else updateElements <> enterElements
      let selections = Map.insert spec.name selected childMaps

      pure
        { result:
          { selections
          , entering: [Array.catMaybes (map _.transitions enterResults)] <> Array.concatMap _.nested enterResults
          , updating: [Array.catMaybes updateTransitions]
          , exiting: [Array.catMaybes exitTransitions]
          }
        , elementsCreated: totalElements
        }

  combineResults :: InterpResult -> InterpResult -> InterpResult
  combineResults a b =
    { selections: Map.union a.selections b.selections
    , entering: a.entering <> b.entering
    , updating: a.updating <> b.updating
    , exiting: a.exiting <> b.exiting
    }

  -- Render an entering item
  renderEnteringItem
    :: forall a
     . Element
    -> String
    -> (a -> String)
    -> (a -> Tree)
    -> Maybe (GUPSpec a)
    -> Int
    -> a
    -> Effect { element :: Element, childSelections :: SelectionMap, transitions :: Maybe ElementTransitions, nested :: Array (Array ElementTransitions) }
  renderEnteringItem p foldName keyFn template gupSpec idx datum = do
    let itemTree = template datum  -- Template captures datum in closures
    let key = keyFn datum
    case itemTree of
      Elem spec -> do
        el <- createElementWithNS spec.elemType doc
        appendTo p el
        setKey el key
        setFoldName el foldName
        bindDatum el datum  -- Bind datum for behaviors that read __data__
        drawAttrs el spec.attrs

        transitions <- case gupSpec of
          Just gs -> case gs.enter of
            Just phaseSpec -> do
              ts <- createEnterTransitions el spec.attrs phaseSpec idx
              -- An attribute the enter phase names and the template does
              -- not is the enter phase's alone: it holds while the enter's
              -- transitions run and is gone when they end. With nothing to
              -- run (no transition, or none that moves) it is never set.
              let templateNames = map attrName spec.attrs
              let enterOnly = Array.filter (\attr -> not (Array.elem (attrName attr) templateNames)) phaseSpec.attrs
              let lasting = Array.filter (\attr -> Array.elem (attrName attr) templateNames) phaseSpec.attrs
              let held = if Array.null ts then [] else enterOnly
              applyAttrs el (lasting <> held)  -- Apply enter phase (starting state)
              -- A starting value that no transition moves on from (a
              -- colour, or any value when the phase has no transition) is
              -- put back to the template's value, or the element would stay
              -- at its starting state for good.
              let started = map attrName lasting
              setWhatDoesNotMove el ts (Array.filter (\attr -> Array.elem (attrName attr) started) spec.attrs)
              noteAttributes el (map attrName held)
              holdUntilEnterEnds el (map attrName held)
              pure $ Just { element: el, attrs: ts }
            Nothing -> pure Nothing
          Nothing -> pure Nothing

        applyBehaviors el spec.behaviors
        childMaps <- traverse (goWithDatum el) spec.children
        pure
          { element: el
          , childSelections: Array.foldl Map.union Map.empty (map _.selections childMaps)
          , transitions
          -- The enter transitions of joins inside this element. They were
          -- dropped here, so a join with an enter phase nested in an element
          -- that is itself entering (a keyed group per item, say) never
          -- animated: its elements sat at the enter phase's starting attrs.
          , nested: Array.concatMap _.entering childMaps
          }

      _ -> do
        el <- createElementWithNS Group doc
        pure { element: el, childSelections: Map.empty, transitions: Nothing, nested: [] }

  -- Process child tree (datum already captured in closures)
  goWithDatum :: Element -> Tree -> Effect InterpResult
  goWithDatum p = case _ of
    Empty -> pure emptyResult
    Elem spec -> do
      el <- createElementWithNS spec.elemType doc
      appendTo p el
      drawAttrs el spec.attrs
      applyBehaviors el spec.behaviors
      childResults <- traverse (goWithDatum el) spec.children
      pure $ Array.foldl combineResults emptyResult childResults
    MkFold someFold -> runSomeFold someFold \foldSpec -> do
      let items = runEnumeration foldSpec.enumerate
      results <- traverseWithIndex (renderEnteringItem p foldSpec.name foldSpec.keyFn foldSpec.template foldSpec.gup) items
      let elements = map _.element results
      let childMaps = Array.foldl Map.union Map.empty (map _.childSelections results)
      pure
        { selections: Map.insert foldSpec.name elements childMaps
        , entering: [Array.catMaybes (map _.transitions results)] <> Array.concatMap _.nested results
        , updating: []
        , exiting: []
        }

  -- ==========================================================================
  -- Attribute Application (Thunked)
  -- ==========================================================================

  -- Give an element the attributes of the tree being drawn, and only those:
  -- what an earlier tree set and this one does not name is taken away. Only
  -- attributes HATS set are ever removed; what other code put on the element
  -- (a highlight class, a zoom transform) is left alone unless the tree
  -- itself names it.
  drawAttrs :: Element -> Array Attr -> Effect Unit
  drawAttrs el attrs = do
    applyAttrs el attrs
    keepOnlyAttributes el (map attrName attrs)

  applyAttrs :: Element -> Array Attr -> Effect Unit
  applyAttrs el attrs = do
    _ <- traverse (applyAttr el) attrs
    pure unit

  applyAttr :: Element -> Attr -> Effect Unit
  applyAttr el = case _ of
    StaticAttr name value -> setAttribute el name value
    ThunkedAttr name thunk -> setAttribute el name (thunk unit)

  -- Set the attributes that none of these transitions moves to their
  -- value, at once. A transition is made only between two numbers, so an
  -- attribute whose value is not one (a colour, a keyword), whose starting
  -- value is not one (an attribute the element does not yet have), or any
  -- attribute of a phase with no transition, would otherwise never be set.
  -- Set at once rather than when the transition ends: D3 likewise sets a
  -- value it cannot interpolate as soon as the transition starts.
  setWhatDoesNotMove :: Element -> Array AttrTransition -> Array Attr -> Effect Unit
  setWhatDoesNotMove el transitions attrs =
    traverse_ (\attr -> unless (Array.elem (attrName attr) moving) (applyAttr el attr)) attrs
    where
    moving = map _.attrName transitions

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

  -- ==========================================================================
  -- Transition Creation
  -- ==========================================================================

  createEnterTransitions
    :: Element
    -> Array Attr    -- template attrs (to)
    -> PhaseSpec _   -- enter phase (from)
    -> Int
    -> Effect (Array AttrTransition)
  createEnterTransitions el templateAttrs phaseSpec idx = do
    case phaseSpec.transition of
      Nothing -> pure []
      Just cfg -> do
        let duration = unwrap cfg.duration
        let baseDelay = fromMaybe 0.0 (unwrap <$> cfg.delay)
        let staggerDelay = fromMaybe 0.0 cfg.staggerDelay
        let delay = baseDelay + (staggerDelay * toNumber idx)
        let easing = toTickEasing cfg.easing
        Array.catMaybes <$> traverse (mkEnterTransition duration delay easing templateAttrs) phaseSpec.attrs

  mkEnterTransition
    :: Number -> Number -> _ -> Array Attr -> Attr -> Effect (Maybe AttrTransition)
  mkEnterTransition duration delay easing templateAttrs attr =
    pure do
      toText <- findAttrText (attrName attr) templateAttrs
      transitionBetween (attrName attr) (attrText attr) toText duration delay easing

  createUpdateTransitions
    :: Element
    -> Array Attr    -- template attrs (to)
    -> PhaseSpec _
    -> Int
    -> Effect (Array AttrTransition)
  createUpdateTransitions el templateAttrs phaseSpec idx = do
    case phaseSpec.transition of
      Nothing -> pure []
      Just cfg -> do
        let duration = unwrap cfg.duration
        let baseDelay = fromMaybe 0.0 (unwrap <$> cfg.delay)
        let staggerDelay = fromMaybe 0.0 cfg.staggerDelay
        let delay = baseDelay + (staggerDelay * toNumber idx)
        let easing = toTickEasing cfg.easing
        Array.catMaybes <$> traverse (mkUpdateTransition el duration delay easing) templateAttrs

  -- An update moves only what changes.
  mkUpdateTransition
    :: Element -> Number -> Number -> _ -> Attr -> Effect (Maybe AttrTransition)
  mkUpdateTransition el duration delay easing attr = do
    fromText <- getAttribute el (attrName attr)
    pure do
      transition <- transitionBetween (attrName attr) fromText (attrText attr) duration delay easing
      guard (transition.from /= transition.to)
      pure transition

  createExitTransitions
    :: Element
    -> PhaseSpec _
    -> Int
    -> Effect (Array AttrTransition)
  createExitTransitions el phaseSpec idx = do
    case phaseSpec.transition of
      Nothing -> pure []
      Just cfg -> do
        let duration = unwrap cfg.duration
        let baseDelay = fromMaybe 0.0 (unwrap <$> cfg.delay)
        let staggerDelay = fromMaybe 0.0 cfg.staggerDelay
        let delay = baseDelay + (staggerDelay * toNumber idx)
        let easing = toTickEasing cfg.easing
        Array.catMaybes <$> traverse (mkExitTransition el duration delay easing) phaseSpec.attrs

  mkExitTransition
    :: Element -> Number -> Number -> _ -> Attr -> Effect (Maybe AttrTransition)
  mkExitTransition el duration delay easing attr = do
    fromText <- getAttribute el (attrName attr)
    pure (transitionBetween (attrName attr) fromText (attrText attr) duration delay easing)

  -- ==========================================================================
  -- Helpers
  -- ==========================================================================

  -- A transition of one attribute from one value to another, when the two
  -- are numbers in a common unit (see Hylograph.HATS.Measure); Nothing
  -- when they are not, and the attribute is to be set instead.
  -- `textContent` is text, never a quantity: a label that reads as a number
  -- is set at once, never counted through fractions.
  transitionBetween
    :: String -> String -> String -> Number -> Number -> _ -> Maybe AttrTransition
  transitionBetween "textContent" _ _ _ _ _ = Nothing
  transitionBetween name fromText toText duration delay easing =
    spanBetween fromText toText <#> \span ->
      { attrName: name, from: span.from, to: span.to, unit: span.unit, elapsed: 0.0, duration, delay, easing }

  findAttrText :: String -> Array Attr -> Maybe String
  findAttrText name attrs =
    attrText <$> Array.find (\attr -> attrName attr == name) attrs

  attrText :: Attr -> String
  attrText = case _ of
    StaticAttr _ value -> value
    ThunkedAttr _ thunk -> thunk unit

-- ============================================================================
-- Enumeration
-- ============================================================================

runEnumeration :: forall a. Enumeration a -> Array a
runEnumeration = case _ of
  FromArray arr -> arr
  FromTree spec ->
    case spec.order of
      DepthFirst -> enumerateDFS spec.root spec.children spec.includeInternal
      BreadthFirst -> enumerateBFS spec.root spec.children spec.includeInternal
  WithContext items -> map _.datum items

enumerateDFS :: forall a. a -> (a -> Array a) -> Boolean -> Array a
enumerateDFS root getChildren includeInternal = go root
  where
  go node =
    let children = getChildren node
        childResults = Array.concatMap go children
        isLeaf = Array.null children
    in if isLeaf || includeInternal
       then [node] <> childResults
       else childResults

enumerateBFS :: forall a. a -> (a -> Array a) -> Boolean -> Array a
enumerateBFS root getChildren includeInternal = go [root]
  where
  go queue = case Array.uncons queue of
    Nothing -> []
    Just { head: node, tail: rest } ->
      let children = getChildren node
          isLeaf = Array.null children
          include = isLeaf || includeInternal
          thisNode = if include then [node] else []
      in thisNode <> go (rest <> children)

-- ============================================================================
-- FFI
-- ============================================================================

appendTo :: Element -> Element -> Effect Unit
appendTo p child = do
  _ <- Node.appendChild (Element.toNode child) (Element.toNode p)
  pure unit

-- | Remove all children from an element (for UPDATE reconciliation)
clearChildren :: Element -> Effect Unit
clearChildren el = removeChildrenFrom el 0

-- | Remove an element's children from this position on. `foreachE`, not
-- | `traverse_`: an `Effect` traversal of an array nests a bind per
-- | element, which overflows the stack in the tens of thousands.
removeChildrenFrom :: Element -> Int -> Effect Unit
removeChildrenFrom el from = do
  children <- getChildElements el
  foreachE (Array.drop from children) removeElement

foreign import selectElement :: String -> Document -> Effect Element
foreign import setAttribute :: Element -> String -> String -> Effect Unit
foreign import getAttribute :: Element -> String -> Effect String
foreign import setKey :: Element -> String -> Effect Unit
foreign import getKey :: Element -> Effect String
foreign import setFoldName :: Element -> String -> Effect Unit
foreign import getChildElements :: Element -> Effect (Array Element)
foreign import getChildElementsForFold :: Element -> String -> String -> Effect (Array Element)
foreign import removeElement :: Element -> Effect Unit

-- | Is this element one a static `Elem` of this kind (namespace URI, local
-- | name) can be drawn onto? A join's item is not, whatever its kind.
foreign import isStaticElementOfKind :: Element -> String -> String -> Effect Boolean

-- | Put the second element where the first is. The first is dropped with its
-- | children, and its coordinated behaviours are unregistered.
foreign import replaceElement :: Element -> Element -> Effect Unit

-- | Record the attributes the tree being drawn names, removing those an
-- | earlier draw recorded that are not among them.
foreign import keepOnlyAttributes :: Element -> Array String -> Effect Unit

-- | Add to the record of attributes HATS has set, removing nothing. A name
-- | noted here is no longer an entering element's to take away at the end of
-- | its enter (an exit phase that names it keeps it).
foreign import noteAttributes :: Element -> Array String -> Effect Unit

-- | Mark attributes of an entering element as its enter phase's alone:
-- | `tickTransitions` removes them when the element's enter transitions
-- | end, unless a later draw has named them (any draw of the element
-- | through `keepOnlyAttributes` takes over the decision, and
-- | `noteAttributes` takes the names it notes).
foreign import holdUntilEnterEnds :: Element -> Array String -> Effect Unit

attrName :: Attr -> String
attrName = case _ of
  StaticAttr name _ -> name
  ThunkedAttr name _ -> name

elementNamespace :: ElementType -> String
elementNamespace elementType = case elementContext elementType of
  SVGContext -> "http://www.w3.org/2000/svg"
  HTMLContext -> "http://www.w3.org/1999/xhtml"

-- | The sibling a fold's elements are kept in front of (or the end of the parent).
foreign import data Anchor :: Type
foreign import foldAnchor :: Element -> Array Element -> Int -> Effect Anchor
foreign import placeInDataOrder :: Element -> Array Element -> Anchor -> Effect Unit
foreign import bindDatum :: forall a. Element -> a -> Effect Unit

-- | Convert ElementType to tag name (lowercase)
elementTypeToTagName :: ElementType -> String
elementTypeToTagName = case _ of
  Circle -> "circle"
  Rect -> "rect"
  Path -> "path"
  Line -> "line"
  Polygon -> "polygon"
  Text -> "text"
  TSpan -> "tspan"
  Group -> "g"
  SVG -> "svg"
  Defs -> "defs"
  LinearGradient -> "linearGradient"
  RadialGradient -> "radialGradient"
  Stop -> "stop"
  PatternFill -> "pattern"
  Title -> "title"
  Div -> "div"
  Span -> "span"
  Table -> "table"
  Tr -> "tr"
  Td -> "td"
  Th -> "th"
  Tbody -> "tbody"
  Thead -> "thead"
  Code -> "code"
  Var -> "var"
  Dfn -> "dfn"
  Dl -> "dl"
  Dt -> "dt"
  Dd -> "dd"
  Ol -> "ol"
  Ul -> "ul"
  Li -> "li"
  Small -> "small"
  Em -> "em"
  Strong -> "strong"
  Anchor -> "a"
  P -> "p"
  Pre -> "pre"
  Section -> "section"
  Mark -> "mark"
  Abbr -> "abbr"
  Button -> "button"
  Input -> "input"
  Label -> "label"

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
