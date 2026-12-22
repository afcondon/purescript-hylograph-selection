-- | What the DOM backend keeps between draws: the scene last drawn into a
-- | container, and what has happened to each element since (see the
-- | foreign module). Shared by the interpreter, which draws, and the
-- | transitions, which tick.
module Hylograph.HATS.Stage
  ( readStage
  , writeStage
  , happeningsSoFar
  , keepDatum
  , forgetStage
  , drawAttribute
  , undrawAttribute
  , beginMoves
  , tickAttribute
  , endMove
  , endEnter
  , endExit
  , keepElement
  , currentOf
  ) where

import Prelude

import Data.Nullable (Nullable)
import Effect (Effect)
import Hylograph.HATS.Scene (Drawn)
import Web.DOM.Element (Element)

-- | The scene drawn into a container, and whether it is still exactly what
-- | is there (nothing has moved, entered or left since without a draw).
foreign import readStage :: Element -> Effect (Nullable { scenes :: Array (Drawn Element), settled :: Boolean })

-- | A count of everything that has changed an element without a draw.
foreign import happeningsSoFar :: Effect Int

-- | Keep the scene drawn into a container, as it stood at this count.
foreign import writeStage :: Element -> Int -> Array (Drawn Element) -> Effect Unit
foreign import forgetStage :: Element -> Effect Unit

foreign import drawAttribute :: Element -> String -> String -> Effect Unit
foreign import undrawAttribute :: Element -> String -> Effect Unit

-- | Phase: 0 entering, 1 updating, 2 exiting.
foreign import beginMoves
  :: Element
  -> Int
  -> Array { name :: String, fromText :: String }
  -> Array { name :: String, value :: String }
  -> Effect { numbers :: Array Int, phase :: Int }

foreign import tickAttribute :: Element -> String -> Int -> String -> Effect Boolean
foreign import endMove :: Element -> String -> Int -> Effect Unit
foreign import endEnter :: Element -> Effect Unit
foreign import endExit :: Element -> Int -> Effect Unit
foreign import keepElement :: Element -> Effect Unit
foreign import currentOf :: Element -> Effect { values :: Array { name :: String, value :: String }, gone :: Boolean }

-- | Keep the datum of the fold item an element was drawn for (see the
-- | foreign module: the drag behaviour reads it).
foreign import keepDatum :: forall datum. Element -> datum -> Effect Unit
