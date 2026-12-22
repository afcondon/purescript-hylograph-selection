-- | The English and Mermaid interpreters, held to their recorded output for
-- | a set of demo trees. Recorded before Hylograph 2.0's alphabet changes
-- | (phase 2), which must not change what these interpreters say.
-- |
-- | `UPDATE_GOLDEN=1 spago test` records the outputs afresh.
module Test.HATS.InterpreterGolden (runTests, demoTrees) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, toMaybe)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Hylograph.HATS (Tree, TraversalOrder(..), elem, empty, forEach, forEachWithGUP, fromTree, staticNum, staticStr, thunkedNum, thunkedStr)
import Hylograph.HATS (ElementType(..)) as E
import Hylograph.HATS.Schemes as Schemes
import Hylograph.Interpreter.English (runEnglish)
import Hylograph.Interpreter.Mermaid (runMermaidTree)

type Entry = { name :: String, english :: String, mermaid :: String }

foreign import readGolden :: Effect (Nullable (Array Entry))
foreign import writeGolden :: Array Entry -> Effect Unit

type Point = { id :: String, x :: Number, y :: Number }

points :: Array Point
points = [ { id: "a", x: 1.0, y: 2.0 }, { id: "b", x: 3.0, y: 4.0 }, { id: "c", x: 5.0, y: 6.0 } ]

type Outline = { label :: String, parts :: Array String }

demoTrees :: Array { name :: String, tree :: Tree }
demoTrees =
  [ { name: "static"
    , tree: elem E.SVG [ staticStr "viewBox" "0 0 100 100" ]
        [ elem E.Group [ staticStr "class" "plot" ]
            [ elem E.Rect [ staticNum "width" 100.0, staticNum "height" 50.0 ] []
            , elem E.Text [ staticStr "textContent" "hello" ] []
            ]
        , empty
        ]
    }
  , { name: "scatter"
    , tree: elem E.SVG []
        [ forEach "points" points _.id \p ->
            elem E.Circle [ thunkedNum "cx" p.x, thunkedNum "cy" p.y, staticNum "r" 3.0 ] []
        ]
    }
  , { name: "scatter with phases"
    , tree: elem E.SVG []
        [ forEachWithGUP "points" points _.id
            (\p -> elem E.Circle [ thunkedNum "cx" p.x, thunkedStr "fill" p.id ] [])
            { enter: Just { attrs: [ staticNum "r" 0.0 ], transition: Just { duration: Milliseconds 300.0, delay: Nothing, staggerDelay: Nothing, easing: Nothing } }
            , update: Just { attrs: [], transition: Nothing }
            , exit: Just { attrs: [ staticNum "opacity" 0.0 ], transition: Nothing }
            }
        ]
    }
  , { name: "nested folds"
    , tree: elem E.Div []
        [ forEach "rows" [ { label: "one", parts: [ "x", "y" ] }, { label: "two", parts: [ "z" ] } ] _.label \row ->
            elem E.Div [ thunkedStr "id" row.label ]
              [ elem E.Span [ thunkedStr "textContent" row.label ] []
              , forEach "cells" row.parts identity \part ->
                  elem E.Span [ thunkedStr "textContent" part ] []
              ]
        ]
    }
  , { name: "a tree, flattened"
    , tree: elem E.SVG []
        [ fromTree "nodes" 1 (\n -> if n < 4 then [ n * 2, n * 2 + 1 ] else []) show DepthFirst true \n ->
            elem E.Circle [ thunkedNum "r" 2.0 ] []
        ]
    }
  , { name: "appended"
    , tree: elem E.Rect [] [] <> elem E.Circle [] [] <> forEach "none" ([] :: Array Point) _.id (const empty)
    }
  ]

runTests :: Effect Unit
runTests = do
  entries <- Array.foldM
    ( \acc { name, tree } -> do
        mermaid <- runMermaidTree tree
        pure (Array.snoc acc { name, english: runEnglish tree, mermaid })
    )
    []
    demoTrees
  recorded <- toMaybe <$> readGolden
  case recorded of
    Nothing -> do
      writeGolden entries
      log ("  recorded " <> show (Array.length entries) <> " golden outputs")
    Just golden -> do
      when (map _.name golden /= map _.name entries) (throw "golden file names a different set of trees")
      for_ (Array.zipWith (\expected actual -> { expected, actual }) golden entries) \{ expected, actual } -> do
        when (expected.english /= actual.english) (throw ("English output changed for: " <> actual.name <> "\n" <> actual.english))
        when (expected.mermaid /= actual.mermaid) (throw ("Mermaid output changed for: " <> actual.name <> "\n" <> actual.mermaid))
        log ("  ✓ " <> actual.name)
  -- The same interpreters written as recursion schemes say the same.
  for_ demoTrees \{ name, tree } -> do
    mermaid <- runMermaidTree tree
    when (Schemes.runEnglish tree /= runEnglish tree) (throw ("English as a cata differs for: " <> name <> "\n" <> Schemes.runEnglish tree))
    when (Schemes.runMermaid tree /= mermaid) (throw ("Mermaid as a zygo differs for: " <> name <> "\n" <> Schemes.runMermaid tree))
  log ("  ✓ English as a cata and Mermaid as a zygo agree with them on all " <> show (Array.length demoTrees))
