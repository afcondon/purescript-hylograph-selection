-- | Tests for Hylograph.HATS.Measure: what a transition reads as a number,
-- | and what it can move between.
module Test.HATS.MeasureSpec where

import Prelude

import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Hylograph.HATS.Measure (parseMeasure, spanBetween)
import Test.Assert (assert')

runTests :: Effect Unit
runTests = do
  log "\n  parseMeasure:"
  traverse_ (\(Tuple text expected) -> expectParse text expected)
    [ Tuple "5" (Just { number: 5.0, unit: "" })
    , Tuple "-2.5" (Just { number: -2.5, unit: "" })
    , Tuple "+.5" (Just { number: 0.5, unit: "" })
    , Tuple "4." Nothing
    , Tuple "1e3" (Just { number: 1000.0, unit: "" })
    , Tuple "1E-2" (Just { number: 0.01, unit: "" })
    , Tuple " 10\t" (Just { number: 10.0, unit: "" })
    , Tuple "50%" (Just { number: 50.0, unit: "%" })
    , Tuple "12px" (Just { number: 12.0, unit: "px" })
    , Tuple "1em" (Just { number: 1.0, unit: "em" })
    , Tuple "3EM" (Just { number: 3.0, unit: "EM" })
    , Tuple "90deg" (Just { number: 90.0, unit: "deg" })
    , Tuple "" Nothing
    , Tuple "   " Nothing
    , Tuple "12abc" Nothing
    , Tuple "1 0" Nothing
    , Tuple "5 px" Nothing
    , Tuple "1e" Nothing
    , Tuple "." Nothing
    , Tuple "red" Nothing
    , Tuple "#ff0000" Nothing
    , Tuple "auto" Nothing
    , Tuple "NaN" Nothing
    , Tuple "Infinity" Nothing
    , Tuple "1e999" Nothing
    , Tuple "0x10" Nothing
    , Tuple "translate(10,20)" Nothing
    , Tuple "M0,0L10,10" Nothing
    , Tuple "5\x00a0" Nothing
    ]

  log "\n  spanBetween:"
  traverse_ (\(Tuple (Tuple from to) expected) -> expectSpan from to expected)
    [ Tuple (Tuple "10" "50") (Just { from: 10.0, to: 50.0, unit: "" })
    , Tuple (Tuple "10%" "50%") (Just { from: 10.0, to: 50.0, unit: "%" })
    , Tuple (Tuple "1em" "3EM") (Just { from: 1.0, to: 3.0, unit: "EM" })
    , Tuple (Tuple "0" "50%") (Just { from: 0.0, to: 50.0, unit: "%" })
    , Tuple (Tuple "10px" "0") (Just { from: 10.0, to: 0.0, unit: "px" })
    , Tuple (Tuple "10px" "50%") Nothing
    , Tuple (Tuple "0px" "50%") Nothing
    , Tuple (Tuple "10" "50%") Nothing
    , Tuple (Tuple "10%" "50") Nothing
    , Tuple (Tuple "" "50") Nothing
    , Tuple (Tuple "red" "blue") Nothing
    ]
  where
  expectParse text expected = do
    let actual = parseMeasure text
    assert' ("parseMeasure " <> show text <> ": expected " <> show expected <> ", got " <> show actual) (actual == expected)
    log $ "    " <> show text <> " → " <> show actual
  expectSpan from to expected = do
    let actual = spanBetween from to
    assert' ("spanBetween " <> show from <> " " <> show to <> ": expected " <> show expected <> ", got " <> show actual) (actual == expected)
    log $ "    " <> show from <> " to " <> show to <> " → " <> show actual
