-- | The canvas as a render target for HATS scenes: the second backend.
-- |
-- | The same tree the DOM interpreter draws is drawn here, by the same
-- | join. This module holds no join logic: it supplies
-- | `Hylograph.HATS.Scene`'s `Backend` with a display list in place of
-- | elements, and paints the list. A canvas has nothing to hang a datum on
-- | and nothing to read a value back from, so it is also the check that the
-- | scene needs neither.
-- |
-- | ```purescript
-- | surface <- Canvas.attach "#chart"       -- a <canvas> element
-- | moving <- Canvas.draw surface tree      -- resolve, diff, apply, paint
-- | -- each frame, while anything moves:
-- | stillMoving <- Canvas.tick surface milliseconds
-- | -- a force simulation writes positions straight from its typed array:
-- | Canvas.place surface "nodes" positions
-- | Canvas.paint surface
-- | -- an event resolves to a key:
-- | hit <- Canvas.pick surface x y           -- Maybe { join, key }
-- | ```
-- |
-- | It draws `SVG`, `Group` (with `transform`: translate and scale),
-- | `Circle`, `Rect`, `Line`, `Path` and `Text`, with `fill`, `stroke`,
-- | `stroke-width` and `opacity`; fill and stroke are inherited from a
-- | group. Behaviours are not attached (a canvas has no element to listen
-- | on): use `pick`. Only circles are picked.
module Hylograph.HATS.Canvas
  ( Surface
  , Node
  , attach
  , draw
  , tick
  , paint
  , place
  , pick
  , pickCost
  , drawn
  ) where

import Prelude

import Data.Array as Array
import Data.ArrayBuffer.Types (ArrayView)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, toMaybe, toNullable)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Hylograph.Element.Types (ElementType, RenderContext(..))
import Hylograph.HATS (Tree)
import Hylograph.HATS.Scene (Backend, Drawn)
import Hylograph.HATS.Scene as Scene
import Hylograph.HATS.Transitions (MovingOf)
import Hylograph.HATS.Transitions as Transitions
import Hylograph.Internal.Element.Operations (elementTypeToString)

-- | A canvas being drawn on, with what has been drawn on it.
foreign import data Surface :: Type

-- | One mark of a surface's display list: this backend's handle.
foreign import data Node :: Type

-- | Draw on the `<canvas>` element a selector names.
foreign import attach :: String -> Effect Surface

foreign import rootOf :: Surface -> Node
foreign import createNode :: Surface -> String -> Effect Node
foreign import removeNode :: Node -> Effect Unit
foreign import labelNode :: Node -> String -> String -> Effect Unit
foreign import orderNodes :: Node -> Array Node -> Effect Unit
foreign import drawNodeAttribute :: Node -> String -> String -> Effect Unit
foreign import undrawNodeAttribute :: Node -> String -> Effect Unit
foreign import keepNode :: Node -> Effect Unit
foreign import currentOfNode :: Node -> Effect { values :: Array { name :: String, value :: String }, gone :: Boolean }
foreign import happeningsSoFar :: Effect Int
foreign import readSurfaceStage :: Surface -> Effect (Nullable { scenes :: Array (Drawn Node), asOf :: Int })
foreign import writeSurfaceStage :: Surface -> Int -> Array (Drawn Node) -> Effect Unit
foreign import readMoving :: Surface -> Effect (Nullable (MovingOf Node))
foreign import writeMoving :: Surface -> Nullable (MovingOf Node) -> Effect Unit
foreign import setJoins :: Surface -> Array { name :: String, nodes :: Array Node } -> Effect Unit
foreign import placeImpl :: forall numbers. Surface -> String -> ArrayView numbers -> Effect Int
foreign import pickImpl :: Surface -> Number -> Number -> Effect (Nullable { join :: String, key :: String })

-- | Draw the display list, if it has changed since it was last drawn. Says
-- | whether it drew.
foreign import paint :: Surface -> Effect Boolean

-- | How many circles the last `pick` looked at, of how many there are.
foreign import pickCost :: Surface -> Effect { looked :: Int, circles :: Int }

-- | Draw a tree on a surface, changing what an earlier draw left there, and
-- | paint. Says whether anything is now moving (and wants `tick`).
draw :: Surface -> Tree -> Effect Boolean
draw surface tree = do
  begun <- newBag
  let backend = canvasBackend surface begun
  stage <- readSurfaceStage surface
  happenings <- happeningsSoFar
  old <- case toMaybe stage of
    Nothing -> pure []
    Just was
      | was.asOf == happenings -> pure was.scenes
      | otherwise -> Scene.refresh backend was.scenes
  asOf <- happeningsSoFar
  let resolved = Scene.resolve SVGContext tree
  now <- Scene.applyPatch backend (rootOf surface) old (Scene.diff old resolved.scenes)
  writeSurfaceStage surface asOf now
  setJoins surface (map (\(Tuple name nodes) -> { name, nodes }) (Map.toUnfoldable (Scene.selections now)))
  -- What began moving in this draw joins what was already moving.
  new <- readBag begun
  already <- toMaybe <$> readMoving surface
  let
    moving = Array.foldl
      ( \so { phase, transitions } -> case phase of
          Scene.Entering -> so { entering = Array.snoc so.entering transitions }
          Scene.Updating -> so { updating = Array.snoc so.updating transitions }
          Scene.Exiting -> so { exiting = Array.snoc so.exiting transitions }
      )
      (case already of
        Just so -> so
        Nothing -> { entering: [], updating: [], exiting: [] })
      new
    still = not (Array.null moving.entering && Array.null moving.updating && Array.null moving.exiting)
  writeMoving surface (toNullable (if still then Just moving else Nothing))
  _ <- paint surface
  pure still

-- | Advance everything moving on a surface by this many milliseconds, and
-- | paint. Says whether anything is still moving.
tick :: Surface -> Number -> Effect Boolean
tick surface milliseconds = do
  moving <- toMaybe <$> readMoving surface
  case moving of
    Nothing -> pure false
    Just so -> do
      still <- Transitions.tickMoving milliseconds so
      writeMoving surface (toNullable still)
      _ <- paint surface
      pure case still of
        Just _ -> true
        Nothing -> false

-- | Put the centres of a join's marks where a typed array of x, y pairs
-- | says, by index: mark `i` goes to `(positions[2i], positions[2i + 1])`.
-- | This is how a simulation moves its nodes: no tree is built and no
-- | object is made for a node. Any typed array of numbers will do (the
-- | Rust kernel's positions are a `Float32Array`). Gives the number of marks placed. `paint`
-- | afterwards.
place :: forall numbers. Surface -> String -> ArrayView numbers -> Effect Int
place = placeImpl

-- | The join item at a point of the canvas (in canvas pixels), found
-- | through a quadtree over what was last painted.
pick :: Surface -> Number -> Number -> Effect (Maybe { join :: String, key :: String })
pick surface x y = toMaybe <$> pickImpl surface x y

-- | What is drawn on a surface: the scene, as the interpreter keeps it.
drawn :: Surface -> Effect (Array (Drawn Node))
drawn surface = readSurfaceStage surface <#> \stage -> case toMaybe stage of
  Just so -> so.scenes
  Nothing -> []

type Begun = { phase :: Scene.Phase, transitions :: Transitions.ElementTransitionsOf Node }

canvasBackend :: Surface -> Bag Begun -> Backend Node
canvasBackend surface begun =
  { create: createNode surface <<< kindName
  , remove: removeNode
  , setAttr: drawNodeAttribute
  , removeAttr: undrawNodeAttribute
  , setBehaviors: \_ _ -> pure unit
  , label: \node { join, key } _ -> labelNode node join key
  , keep: \node _ -> keepNode node
  , order: orderNodes
  , move: \node phase moves held -> do
      transitions <- Transitions.beginMoves node phase moves held
      putInBag begun { phase, transitions }
  , current: \node -> currentOfNode node <#> \now ->
      { values: map (\{ name, value } -> Tuple name value) now.values, gone: now.gone }
  }
  where
  kindName :: ElementType -> String
  kindName = elementTypeToString

foreign import data Bag :: Type -> Type
foreign import newBag :: forall a. Effect (Bag a)
foreign import putInBag :: forall a. Bag a -> a -> Effect Unit
foreign import readBag :: forall a. Bag a -> Effect (Array a)
