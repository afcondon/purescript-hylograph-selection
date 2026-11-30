-- | What a HATS transition can move an attribute between.
-- |
-- | An attribute's value is text. A tick transition moves a number, so the
-- | text must be read as one, and read strictly: `Number.fromString` is as
-- | lenient as JavaScript's `parseFloat`, so `"50%"`, `"12abc"` and `"1 0"`
-- | all read as numbers and a transition from or to them wrote a bare
-- | number, dropping whatever followed it.
-- |
-- | Here a value is a `Measure` when the whole of it, apart from space at
-- | either end, is a finite number in CSS/SVG number syntax (sign, decimals with a
-- | digit after the point, exponent) followed by at most one known unit (`%`, a CSS length, angle,
-- | time, frequency, resolution or `fr`). Anything else (a colour, a keyword,
-- | a list of numbers, a path) is not, and is set rather than moved.
-- |
-- | Two measures can be moved between when they share a unit (compared
-- | without regard to case), or when one is a bare 0, which is 0 in any
-- | unit. Values in different units (`10px` and `50%`), or a unit and a bare
-- | number other than 0, cannot: there is no number half way between them
-- | without knowing what the unit resolves to. D3's `interpolateString` would
-- | move the numbers and write the target's unit throughout, so the values
-- | in between mean nothing; HATS sets the target at once instead.
module Hylograph.HATS.Measure
  ( Measure
  , parseMeasure
  , Span
  , spanBetween
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String as String
import Data.String.Regex (Regex, match)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)

-- | A number and the unit written after it, as written (`""` for none).
type Measure = { number :: Number, unit :: String }

-- | Read a whole attribute value as a measure, or `Nothing` when it is not
-- | one (see the module header for what counts).
parseMeasure :: String -> Maybe Measure
parseMeasure text = do
  groups <- match measurePattern text
  numberText <- join (NonEmptyArray.index groups 1)
  let unit = fromMaybe "" (join (NonEmptyArray.index groups 2))
  number <- Number.fromString numberText
  guard (Number.isFinite number)
  guard (unit == "" || Array.elem (String.toLower unit) knownUnits)
  pure { number, unit }

-- | The whole value: optional space, a number, an optional unit, optional
-- | space. Space is what CSS and SVG count as space, not every Unicode one.
measurePattern :: Regex
measurePattern = unsafeRegex
  "^[ \\t\\n\\r\\f]*([+-]?(?:[0-9]+(?:\\.[0-9]+)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?)(%|[a-zA-Z]+)?[ \\t\\n\\r\\f]*$"
  noFlags

-- | Units, lower case. Lengths (absolute, font-relative, viewport and
-- | container), angles, times, frequencies, resolutions, and `fr`.
knownUnits :: Array String
knownUnits =
  [ "%"
  , "px", "cm", "mm", "q", "in", "pt", "pc"
  , "em", "rem", "ex", "rex", "cap", "rcap", "ch", "rch", "ic", "ric", "lh", "rlh"
  , "vw", "vh", "vi", "vb", "vmin", "vmax"
  , "svw", "svh", "svi", "svb", "svmin", "svmax"
  , "lvw", "lvh", "lvi", "lvb", "lvmin", "lvmax"
  , "dvw", "dvh", "dvi", "dvb", "dvmin", "dvmax"
  , "cqw", "cqh", "cqi", "cqb", "cqmin", "cqmax"
  , "deg", "grad", "rad", "turn"
  , "s", "ms"
  , "hz", "khz"
  , "dpi", "dpcm", "dppx", "x"
  , "fr"
  ]

-- | What a transition moves between: two numbers, and the unit to write
-- | after every value on the way (the target's, as written, unless the
-- | target is a bare 0).
type Span = { from :: Number, to :: Number, unit :: String }

-- | The span from one attribute value to another, or `Nothing` when a
-- | transition cannot move between them and the target is to be set.
spanBetween :: String -> String -> Maybe Span
spanBetween fromText toText = do
  from <- parseMeasure fromText
  to <- parseMeasure toText
  unit <- commonUnit from to
  pure { from: from.number, to: to.number, unit }

commonUnit :: Measure -> Measure -> Maybe String
commonUnit from to
  | String.toLower from.unit == String.toLower to.unit = Just to.unit
  | from.unit == "" && from.number == 0.0 = Just to.unit
  | to.unit == "" && to.number == 0.0 = Just from.unit
  | otherwise = Nothing
