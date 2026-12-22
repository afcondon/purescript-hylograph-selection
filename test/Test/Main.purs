module Test.Main where

import Prelude

import Effect (Effect)
import Effect.Console (log)
import Test.PublicBehavior as PublicBehavior
import Test.Expr.ExprSpec as ExprSpec
import Test.Expr.PathSpec as PathSpec
import Test.Expr.PolymorphismSpec as PolymorphismSpec
import Test.Expr.UnitsSpec as UnitsSpec
import Test.Expr.ParabolaExample as ParabolaExample
import Test.Expr.SankeyExample as SankeyExample
import Test.Expr.TreeExample as TreeExample
import Test.Expr.UpdatePatternExample as UpdatePatternExample
import Test.Scale.ScaleSpec as ScaleSpec
import Test.HATS.MeasureSpec as MeasureSpec
import Test.HATS.CullingSpec as CullingSpec
import Test.HATS.InterpreterGolden as InterpreterGolden
import Test.HATS.SceneSpec as SceneSpec
import Test.Scale.LinearGolden as LinearGolden
import Test.Scale.PowGolden as PowGolden
import Test.Scale.LogGolden as LogGolden

main :: Effect Unit
main = do
  log "\n=== Expression DSL Tests ==="
  ExprSpec.runTests

  log "\n=== Path DSL Tests ==="
  PathSpec.runTests

  log "\n=== Interpreter Polymorphism Tests ==="
  PolymorphismSpec.runTests

  log "\n=== Unit Arithmetic Tests ==="
  UnitsSpec.runTests

  log "\n=== Scale Tests ==="
  ScaleSpec.runTests

  log "\n=== HATS Measure Tests ==="
  MeasureSpec.runTests

  log "\n=== HATS scene: the join, with no browser ==="
  SceneSpec.runTests

  log "\n=== HATS interpreter goldens (English, Mermaid) ==="
  InterpreterGolden.runTests

  log "\n=== One treemap, by hylo and by elgot (the exhibit's first pair) ==="
  CullingSpec.runTests

  log "\n=== Linear Golden Tests (D3 compatibility) ==="
  LinearGolden.runTests

  log "\n=== Pow/Sqrt Golden Tests (D3 compatibility) ==="
  PowGolden.runTests

  log "\n=== Log Golden Tests (D3 compatibility) ==="
  LogGolden.runTests

  ParabolaExample.runExample

  SankeyExample.runExample

  TreeExample.runExample

  UpdatePatternExample.runExample

  log "\n=== Public API Surface Tests ==="
  PublicBehavior.runTests

  log "\n=== All tests passed! ==="
