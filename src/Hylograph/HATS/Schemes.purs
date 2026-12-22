-- | Interpreters of HATS trees written as recursion schemes.
-- |
-- | `Tree` has a base functor (`TreeF`) and `Recursive`/`Corecursive`
-- | instances, so an interpreter can be an algebra: what to do with one
-- | layer whose children are already done. Each one here is held, by test,
-- | to the hand-written recursion it restates, and timed beside it
-- | (`test/schemes`).
-- |
-- | | Here | Scheme | The hand-written twin |
-- | |---|---|---|
-- | | `runEnglish` | `cata` to a function: the depth is handed down | `Hylograph.Interpreter.English.runEnglish` |
-- | | `resolve` | `cata` to a function: the render context is handed down | `Hylograph.HATS.Scene.resolve` |
-- | | `runMermaid` | `zygo`: a helper fold (how many nodes a subtree draws) feeds the main one, which then needs no counter | `Hylograph.Interpreter.Mermaid.runMermaidTree` |
-- |
-- | No scheme is used in `Scene.diff` or in a backend: those fold one scene
-- | against another and read better as explicit recursion.
module Hylograph.HATS.Schemes
  ( english
  , runEnglish
  , Resolved
  , resolving
  , resolve
  , mermaidSize
  , mermaid
  , runMermaid
  , elgot
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, sum)
import Data.Maybe (Maybe(..), isJust)
import Data.Traversable (mapAccumL)
import Data.Tuple (Tuple(..), snd)
import Hylograph.Element.Types (RenderContext, elementContext)
import Hylograph.HATS (Tree, TreeF(..), runSomeFoldF)
import Hylograph.HATS.Scene (Drawn(..), Problem(..), Scene)
import Hylograph.HATS.Scene as Scene
import Hylograph.Interpreter.English as English
import Hylograph.Interpreter.Mermaid as Mermaid
import Data.Either (Either, either)
import Matryoshka.Algebra (Algebra, GAlgebra)
import Matryoshka.Coalgebra (ElgotCoalgebra)
import Matryoshka.Fold (cata, zygo)

-- ============================================================================
-- English: cata to a function
-- ============================================================================

-- | The English description of one layer, given its depth. A child's
-- | description is a function still waiting for its own depth.
english :: Algebra TreeF (Int -> String)
english layer level = case layer of
  ElemF { elemType, attrs, children } ->
    English.indent level <> "Create a " <> English.showElemType elemType
      <> (if Array.null attrs then "" else " with attributes:\n" <> foldMap (\attr -> English.indent (level + 1) <> English.describeAttr attr <> "\n") attrs)
      <>
        ( if Array.null children then ""
          else English.indent level <> "Then add " <> show (Array.length children) <> " child element(s):\n"
            <> foldMap (_ $ level + 1) children
        )
  FoldF fold -> runSomeFoldF fold \spec ->
    English.indent level <> "Fold \"" <> spec.name <> "\" over " <> English.showEnumeration spec.enumerate <> " → siblings at same level\n"
      <>
        ( case spec.gup of
            Nothing -> ""
            Just gup ->
              English.indent (level + 1) <> "With General Update Pattern:\n"
                <> (if isJust gup.enter then English.indent (level + 2) <> "- Enter: elements appear with initial attributes and transition\n" else "")
                <> (if isJust gup.update then English.indent (level + 2) <> "- Update: elements transition to new state\n" else "")
                <> (if isJust gup.exit then English.indent (level + 2) <> "- Exit: elements transition out then removed\n" else "")
        )
      <> English.indent (level + 1) <> "(Template function defined for creating elements from data)\n"
  FragmentF trees -> foldMap (_ $ level) trees
  EmptyF ->
    English.indent level <> "(Empty - nothing to render)\n"

runEnglish :: Tree -> String
runEnglish tree = cata english tree 0

-- ============================================================================
-- Resolve: cata to a function
-- ============================================================================

type Resolved = { scenes :: Array Scene, problems :: Array Problem }

-- | One layer resolved, given where it is drawn. An element hands each
-- | child the context it makes; a fold hands its own context to each
-- | item's template.
resolving :: Algebra TreeF (RenderContext -> Resolved)
resolving layer context = case layer of
  EmptyF -> { scenes: [], problems: [] }
  FragmentF trees -> Scene.gather (map (_ $ context) trees)
  ElemF spec ->
    let
      children = Scene.gather (map (_ $ elementContext spec.elemType) spec.children)
    in
      { scenes: [ Mark { handle: unit, kind: spec.elemType, attrs: Scene.resolveAttrs spec.attrs, behaviors: spec.behaviors, children: children.scenes } ]
      , problems: children.problems
      }
  FoldF fold -> runSomeFoldF fold \spec ->
    let
      keyed = map (\datum -> { key: spec.keyFn datum, datum }) (Scene.runEnumeration spec.enumerate)
      distinct = Scene.firstOfEachKey keyed
      duplicates = Array.length keyed - Array.length distinct
      resolved = distinct <#> \{ key, datum } ->
        let
          template = spec.template datum context
        in
          { item: { key, exiting: false, datum: Scene.toDatum datum, same: Nothing, mark: pure (Scene.itemMark context template.scenes) }
          , problems: template.problems
          }
    in
      { scenes: [ Join { name: spec.name, items: map _.item resolved, phases: spec.gup } ]
      , problems: (if duplicates > 0 then [ DuplicateKeys spec.name duplicates ] else []) <> Array.concatMap _.problems resolved
      }

resolve :: RenderContext -> Tree -> Resolved
resolve context tree = Scene.gather [ cata resolving tree context ]

-- ============================================================================
-- Mermaid: zygo
-- ============================================================================

-- | The helper: how many diagram nodes a subtree draws. A fold draws
-- | itself, a template node, and its template for one sample datum.
mermaidSize :: Algebra TreeF Int
mermaidSize = case _ of
  ElemF { children } -> 1 + sum children
  FoldF fold -> runSomeFoldF fold \spec -> 2 + case Mermaid.getSampleDatum spec.enumerate of
    Just sample -> spec.template sample
    Nothing -> 0
  FragmentF trees -> sum trees
  EmptyF -> 1

-- | The diagram's lines for one layer, given its parent's number and its
-- | own. Each child comes with its size, so the numbers of its later
-- | siblings are known without a counter.
mermaid :: GAlgebra (Tuple Int) TreeF (Maybe Int -> Int -> String)
mermaid layer parent number = case layer of
  ElemF { elemType, attrs, children } ->
    node (Mermaid.showElement elemType <> (if Array.null attrs then "" else " + [" <> Mermaid.formatAttrList attrs <> "]")) "elementNode"
      <> Array.fold (mapAccumL (\next (Tuple size draw) -> { accum: next + size, value: draw (Just number) next }) (number + 1) children).value
  FoldF fold -> runSomeFoldF fold \spec ->
    node ("FOLD \"" <> spec.name <> "\" [" <> Mermaid.showEnumeration spec.enumerate <> " → siblings]" <> (if isJust spec.gup then " {GUP}" else "")) "foldNode"
      <> line (number + 1) "template(datum) →" "templateNode"
      <> edge number (number + 1)
      <> case Mermaid.getSampleDatum spec.enumerate of
        Just sample -> snd (spec.template sample) (Just (number + 1)) (number + 2)
        Nothing -> ""
  FragmentF trees -> Array.fold (mapAccumL (\next (Tuple size draw) -> { accum: next + size, value: draw parent next }) number trees).value
  EmptyF -> node "(empty)" "emptyNode"
  where
  node label style = line number label style <> case parent of
    Just from -> edge from number
    Nothing -> ""
  line at label style = "    n" <> show at <> "[\"" <> Mermaid.escapeLabel label <> "\"]:::" <> style <> "\n"
  edge from to = "    n" <> show from <> " --> n" <> show to <> "\n"

-- | The Mermaid diagram of a tree, with no state and no effect.
runMermaid :: Tree -> String
runMermaid tree = Mermaid.themeConfig <> "graph TD\n" <> zygo mermaidSize mermaid tree Nothing 0 <> Mermaid.generateStyleDefinitions

-- ============================================================================
-- Elgot
-- ============================================================================

-- | A hylomorphism whose unfold can answer directly: where the coalgebra
-- | gives `Left`, that is the answer and nothing below is unfolded. The
-- | job in a visualisation is culling: a room that is off screen, or
-- | smaller than a pixel, answers "nothing" and is never divided.
-- |
-- | matryoshka 1.0.0 has `hylo` and `elgotAna` but not this refold (it is
-- | `elgot` in Haskell's recursion-schemes), so it is given here.
elgot :: forall f a b. Functor f => Algebra f a -> ElgotCoalgebra (Either a) f b -> b -> a
elgot algebra coalgebra = go
  where
  go seed = either identity (algebra <<< map go) (coalgebra seed)
