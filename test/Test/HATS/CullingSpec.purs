-- | The first pair of the plan's exhibit (section G), without its page:
-- | one treemap drawn two ways, and the work each way did, counted.
-- |
-- | A square is divided into four, each of those into four, to a depth.
-- | Only the leaves that meet a viewport are drawn.
-- |
-- |   * `hylo` unfolds every room, and the algebra leaves out the leaves
-- |     that miss the viewport.
-- |   * `elgot` has an unfold that can answer directly: a room that misses
-- |     the viewport answers `Empty` and is never divided.
-- |
-- | Both use one algebra, one coalgebra and one viewport. The counter is a
-- | second algebra run as a product with the drawing one, so the counted
-- | render and the plain render are the same code. The two scenes are
-- | compared for equality; the two counts are not equal, and that is the
-- | point.
module Test.HATS.CullingSpec (runTests) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, sum)
import Data.Int (toNumber)
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Hylograph.Element.Types (ElementType(..), RenderContext(..))
import Hylograph.HATS (Tree, elem, staticNum)
import Hylograph.HATS.Scene (resolve, sameScenes, showScenes)
import Hylograph.HATS.Schemes (elgot)
import Matryoshka.Algebra (Algebra)
import Matryoshka.Coalgebra (Coalgebra, ElgotCoalgebra)
import Matryoshka.Refold (hylo)

type Box = { x :: Number, y :: Number, side :: Number }

-- | One layer of the treemap: a room, and what is in each of its quarters.
data RoomF r = RoomF Box (Array r)

derive instance Functor RoomF

type Seed = { box :: Box, depth :: Int }

-- | The coalgebra: a room with depth left is divided into four.
divide :: Coalgebra RoomF Seed
divide { box, depth }
  | depth == 0 = RoomF box []
  | otherwise =
      let
        half = box.side / 2.0
        quarter dx dy = { box: { x: box.x + dx * half, y: box.y + dy * half, side: half }, depth: depth - 1 }
      in
        RoomF box [ quarter 0.0 0.0, quarter 1.0 0.0, quarter 0.0 1.0, quarter 1.0 1.0 ]

meets :: Box -> Box -> Boolean
meets viewport box =
  box.x < viewport.x + viewport.side && viewport.x < box.x + box.side
    && box.y < viewport.y + viewport.side
    && viewport.y < box.y + box.side

-- | The drawing algebra: a leaf that meets the viewport is a rectangle; a
-- | room is its quarters that drew anything.
draw :: Box -> Algebra RoomF (Array Tree)
draw viewport (RoomF box quarters)
  | Array.null quarters =
      if meets viewport box then [ elem Rect [ staticNum "x" box.x, staticNum "y" box.y, staticNum "width" box.side, staticNum "height" box.side ] [] ]
      else []
  | otherwise = Array.concat quarters

-- | The counting algebra: the rooms unfolded at and below this one.
count :: Algebra RoomF Int
count (RoomF _ quarters) = 1 + sum quarters

-- | Two algebras as one, in one pass.
both :: forall f a b. Functor f => Algebra f a -> Algebra f b -> Algebra f (Tuple a b)
both first second layer = Tuple (first (map fst layer)) (second (map snd layer))

-- | The unfold that can answer directly: a room that misses the viewport
-- | draws nothing, and no room was unfolded to find that out.
divideWithin :: Box -> ElgotCoalgebra (Either (Tuple (Array Tree) Int)) RoomF Seed
divideWithin viewport seed
  | meets viewport seed.box = Right (divide seed)
  | otherwise = Left (Tuple [] 0)

picture :: Array Tree -> Tree
picture = elem SVG []

runTests :: Effect Unit
runTests = do
  let whole = { x: 0.0, y: 0.0, side: 1024.0 }
  for_ [ { depth: 4, viewport: { x: 100.0, y: 100.0, side: 200.0 } }, { depth: 6, viewport: { x: 300.0, y: 520.0, side: 128.0 } }, { depth: 7, viewport: { x: 0.0, y: 0.0, side: 1024.0 } } ] \{ depth, viewport } -> do
    let seed = { box: whole, depth }
    let Tuple everything unfoldedAll = hylo (both (draw viewport) count) divide seed
    let Tuple culled unfoldedSome = elgot (both (draw viewport) count) (divideWithin viewport) seed
    let left = (resolve SVGContext (picture everything)).scenes
    let right = (resolve SVGContext (picture culled)).scenes
    unless (sameScenes left right) (throw ("hylo and elgot drew different scenes at depth " <> show depth <> "\n" <> showScenes right))
    when (Array.null everything && viewport.side > 0.0) (throw "nothing was drawn")
    when (unfoldedSome > unfoldedAll) (throw "elgot unfolded more than hylo")
    log
      ( "  ✓ depth " <> show depth <> ", viewport " <> show viewport.side <> " of " <> show whole.side <> ": the same " <> show (Array.length everything)
          <> " rectangles; rooms unfolded: hylo " <> show unfoldedAll <> ", elgot " <> show unfoldedSome
          <> " (" <> show (toNumber unfoldedAll / toNumber unfoldedSome) <> "×)"
      )
