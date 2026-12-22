-- | The join, tested with no browser.
-- |
-- | `diff` is a pure function of two scenes and `patch` carries its result
-- | out on a scene itself, so the properties below run under Node:
-- |
-- |   1. patching the first scene with the diff gives the second, once the
-- |      exits have ended;
-- |   2. the diff of a scene with itself does nothing;
-- |   3. the same holds along a chain of scenes patched one after another
-- |      with the exiting items still there (a redraw part-way through an
-- |      exit).
-- |
-- | The scenes are resolved from random trees: static marks, folds with and
-- | without phases, folds inside fold items, keys that come, go and move,
-- | and items whose kind changes.
module Test.HATS.SceneSpec (runTests, toTree, genElement, Shape, Gen) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Hylograph.Element.Types (ElementType(..), RenderContext(..))
import Hylograph.HATS (GUPSpec, Tree, elem, forEach, forEachWithGUP, lazy, staticStr)
import Hylograph.HATS.Scene (ChildPatch(..), ItemPatch(..), Scene, diff, patch, patchSize, resolve, sameScenes, settle, showScenes)
import Hylograph.HATS.Scene as Scene
import Hylograph.HATS.Schemes as Schemes

-- ============================================================================
-- Random trees, from a seed
-- ============================================================================

-- | A tree as plain data, so that a fold's template can be a lookup.
data Shape
  = Element ElementType (Array (Tuple String String)) (Array Shape)
  | Fold String Int (Array { key :: String, shape :: Shape })

type Gen a = Int -> { value :: a, seed :: Int }

next :: Int -> Int
next seed = (seed * 1103515 + 12345) `mod` 2147483

below :: Int -> Gen Int
below bound seed = let s = next seed in { value: (s / 7) `mod` bound, seed: s }

pick :: forall a. a -> Array a -> Gen a
pick fallback options seed =
  let r = below (Array.length options) seed
  in { value: fromMaybe fallback (Array.index options r.value), seed: r.seed }

listOf :: forall a. Int -> Gen a -> Gen (Array a)
listOf count gen seed = foldl
  (\acc _ -> let r = gen acc.seed in { value: Array.snoc acc.value r.value, seed: r.seed })
  { value: [], seed }
  (Array.range 1 count # Array.filter (_ <= count))

genAttrs :: Gen (Array (Tuple String String))
genAttrs seed =
  let
    count = below 4 seed
    one s =
      let
        name = pick "x" [ "x", "y", "r", "fill", "class", "width" ] s
        value = pick "1.0" [ "1.0", "2.0", "5.0", "10px", "50%", "red", "blue", "" ] name.seed
      in
        { value: Tuple name.value value.value, seed: value.seed }
  in
    listOf count.value one count.seed

genElement :: Int -> Gen Shape
genElement depth seed =
  let
    kind = pick Group [ Group, Circle, Rect, Text ] seed
    attrs = genAttrs kind.seed
    children = if depth <= 0 then { value: [], seed: attrs.seed } else genChildren (depth - 1) attrs.seed
  in
    { value: Element kind.value attrs.value children.value, seed: children.seed }

-- | Children with folds of distinct names.
genChildren :: Int -> Gen (Array Shape)
genChildren depth seed =
  let
    count = below 4 seed
    one acc ordinal =
      let
        which = below 3 acc.seed
        child =
          if which.value == 0 then genFold depth ("fold" <> show ordinal) which.seed
          else genElement depth which.seed
      in
        { value: Array.snoc acc.value child.value, seed: child.seed }
  in
    foldl one { value: [], seed: count.seed } (Array.filter (_ <= count.value) (Array.range 1 count.value))

genFold :: Int -> String -> Gen Shape
genFold depth name seed =
  let
    phases = below 6 seed
    -- A random subset of six keys, in a random rotation.
    mask = below 64 phases.seed
    turn = below 6 mask.seed
    keys = Array.filter (\k -> ((mask.value / pow2 k) `mod` 2) == 1) (map (\k -> (k + turn.value) `mod` 6) (Array.range 0 5))
    one acc key =
      let shape = genElement depth acc.seed
      in { value: Array.snoc acc.value { key: "k" <> show key, shape: shape.value }, seed: shape.seed }
    items = foldl one { value: [], seed: turn.seed } keys
  in
    { value: Fold name phases.value items.value, seed: items.seed }
  where
  pow2 k = foldl (\acc _ -> acc * 2) 1 (Array.filter (_ <= k) (Array.range 1 k))

toTree :: Shape -> Tree
toTree = case _ of
  Element kind attrs children -> elem kind (map (\(Tuple name value) -> staticStr name value) attrs) (map toTree children)
  Fold name phases items -> case phasesOf phases of
    Nothing -> forEach name items _.key (toTree <<< _.shape)
    Just gup -> forEachWithGUP name items _.key (toTree <<< _.shape) gup

-- | Six kinds of fold: no phases; each phase alone; all three with a
-- | transition; all three without one.
phasesOf :: Int -> Maybe GUPSpec
phasesOf = case _ of
  0 -> Nothing
  1 -> Just { enter: Just (phase [ Tuple "r" "0.0", Tuple "opacity" "0.0" ] true), update: Nothing, exit: Nothing }
  2 -> Just { enter: Nothing, update: Just (phase [] true), exit: Nothing }
  3 -> Just { enter: Nothing, update: Nothing, exit: Just (phase [ Tuple "r" "0.0", Tuple "fill" "none" ] true) }
  4 -> Just { enter: Just (phase [ Tuple "x" "0.0" ] true), update: Just (phase [] true), exit: Just (phase [ Tuple "x" "9.0" ] true) }
  _ -> Just { enter: Just (phase [ Tuple "x" "0.0" ] false), update: Just (phase [] false), exit: Just (phase [ Tuple "x" "9.0" ] false) }
  where
  phase attrs moving =
    { attrs: map (\(Tuple name value) -> staticStr name value) attrs
    , transition:
        if moving then Just { duration: Milliseconds 100.0, delay: Nothing, staggerDelay: Just (toNumber 5), easing: Nothing }
        else Nothing
    }

sceneFrom :: Int -> Array Scene
sceneFrom seed = (resolve SVGContext (toTree (genElement 3 seed).value)).scenes

-- | The same tree with every element made by `lazy`, from the shape itself:
-- | one function, and the shape's own value as its argument.
toLazyTree :: Shape -> Tree
toLazyTree shape = lazy lazily shape

lazily :: Shape -> Tree
lazily = case _ of
  Element kind attrs children -> elem kind (map (\(Tuple name value) -> staticStr name value) attrs) (map toLazyTree children)
  other -> toTree other

isKeptWhole :: Scene.Patch -> Boolean
isKeptWhole p = case p.children of
  [ KeepMemo _ ] -> true
  _ -> false

-- ============================================================================
-- The properties
-- ============================================================================

check :: String -> Boolean -> String -> Effect Unit
check what ok detail = unless ok (throw (what <> "\n" <> detail))

runTests :: Effect Unit
runTests = do
  let seeds = Array.range 1 400
  -- Resolve written as a catamorphism gives the scene and the problems
  -- that the hand-written resolve gives.
  for_ seeds \seed -> do
    let tree = toTree (genElement 3 seed).value
    let byHand = resolve SVGContext tree
    let byScheme = Schemes.resolve SVGContext tree
    check ("seed " <> show seed <> ": resolve as a cata gives the same scene")
      (sameScenes byHand.scenes byScheme.scenes && byHand.problems == byScheme.problems)
      (showScenes byHand.scenes <> "\nas a cata:\n" <> showScenes byScheme.scenes)
  log ("  ✓ " <> show (Array.length seeds) <> " random trees: resolve as a cata gives the same scene and problems")
  -- A tree with `lazy` at every element says what the tree without says;
  -- drawn again from the same values it is kept whole, and nothing is made.
  for_ seeds \seed -> do
    let shape = (genElement 3 seed).value
    let other = (genElement 3 (seed + 7919)).value
    let plain = (resolve SVGContext (toTree shape)).scenes
    let lazily = (resolve SVGContext (toLazyTree shape)).scenes
    let again = (resolve SVGContext (toLazyTree shape)).scenes
    let otherwise_ = (resolve SVGContext (toLazyTree other)).scenes
    check ("seed " <> show seed <> ": a lazy tree resolves to what the plain tree resolves to") (sameScenes plain lazily) (showScenes lazily)
    check ("seed " <> show seed <> ": drawn again from the same values, a lazy tree is kept whole")
      (isKeptWhole (diff lazily again) && patchSize (diff lazily again) == 0)
      (showScenes lazily)
    check ("seed " <> show seed <> ": patching a lazy scene with the diff gives the second")
      (sameScenes (settle (patch (diff lazily otherwise_) lazily)) (resolve SVGContext (toTree other)).scenes)
      (showScenes (settle (patch (diff lazily otherwise_) lazily)))
  log ("  ✓ " <> show (Array.length seeds) <> " random trees made lazy: the same scene; kept whole when drawn again; patched to another")

  -- `<>` on trees is a lawful monoid, and draws no element of its own.
  for_ (Array.range 1 100) \seed -> do
    let tree n = toTree (genElement 2 (seed + n)).value
    let a = tree 0
    let b = tree 1000
    let c = tree 2000
    let scenes t = showScenes (resolve HTMLContext t).scenes
    check ("seed " <> show seed <> ": (a <> b) <> c is a <> (b <> c)") (scenes ((a <> b) <> c) == scenes (a <> (b <> c))) ""
    check ("seed " <> show seed <> ": mempty is the identity of <>") (scenes (mempty <> a) == scenes a && scenes (a <> mempty) == scenes a) ""
    check ("seed " <> show seed <> ": a <> b draws a's marks then b's, and nothing else")
      (Array.length (resolve HTMLContext (a <> b)).scenes == Array.length (resolve HTMLContext a).scenes + Array.length (resolve HTMLContext b).scenes)
      (scenes (a <> b))
  log "  ✓ 100 random triples: <> is associative, mempty is its identity, and it draws no element of its own"
  for_ seeds \seed -> do
    let a = sceneFrom seed
    let b = sceneFrom (seed + 7919)
    let patched = patch (diff a b) a
    check ("seed " <> show seed <> ": patching the first scene with the diff gives the second")
      (sameScenes (settle patched) b)
      ("first:\n" <> showScenes a <> "\nsecond:\n" <> showScenes b <> "\npatched and settled:\n" <> showScenes (settle patched))
    check ("seed " <> show seed <> ": the diff of a scene with itself does nothing")
      (patchSize (diff b b) == 0)
      (showScenes b)
  log ("  ✓ " <> show (Array.length seeds) <> " random pairs: patch (diff a b) a, settled, is b; diff b b is empty")
  -- What the pairs exercised, so that passing means something.
  let
    tally = foldl
      ( \acc seed ->
          let
            a = sceneFrom seed
            b = sceneFrom (seed + 7919)
            patched = patch (diff a b) a
          in
            { marks: acc.marks + Scene.markCount a
            , ops: acc.ops + patchSize (diff a b)
            , exiting: acc.exiting + (Scene.markCount patched - Scene.markCount (settle patched))
            }
      )
      { marks: 0, ops: 0, exiting: 0 }
      seeds
  log ("    over " <> show tally.marks <> " marks: " <> show tally.ops <> " patch operations, " <> show tally.exiting <> " marks left exiting")
  check "the random scenes exercise the join" (tally.marks > 2000 && tally.ops > 1000 && tally.exiting > 50) (show tally)

  for_ (Array.range 1 100) \seed -> do
    let scenes = map (\step -> sceneFrom (seed * 31 + step * 104729)) (Array.range 0 5)
    let final = fromMaybe [] (Array.last scenes)
    -- Patched one after another, never settled: each redraw finds the last
    -- one's exiting items still there.
    let drawn = foldl (\stage scene -> patch (diff stage scene) stage) [] scenes
    check ("seed " <> show seed <> ": a chain of six scenes, redrawn part-way through every exit")
      (sameScenes (settle drawn) final)
      ("last:\n" <> showScenes final <> "\ndrawn and settled:\n" <> showScenes (settle drawn))
  log "  ✓ 100 chains of six scenes, each redrawn with the last one's exits still running"

  -- One case in full: a fold inside a fold's item, with a removed, b kept
  -- and c added.
  let
    gup = phasesOf 4
    tree inner = elem SVG []
      [ forEach "groups" [ { key: "g", inner } ] _.key \group ->
          elem Group []
            [ case gup of
                Just phases -> forEachWithGUP "dots" group.inner identity (\k -> elem Circle [ staticStr "id" k, staticStr "x" "4.0" ] []) phases
                Nothing -> forEach "dots" group.inner identity (\k -> elem Circle [ staticStr "id" k ] [])
            ]
      ]
    before = (resolve SVGContext (tree [ "a", "b" ])).scenes
    after = (resolve SVGContext (tree [ "b", "c" ])).scenes
    inner = innerJoinItems (diff before after)
  check "a fold inside a fold item is joined by key: a exits in place, b is kept, c enters"
    (inner == [ "exit 0", "update 1", "enter c" ])
    (show inner)
  log "  ✓ a fold inside a fold item: a exits in place, b is kept, c enters"

  -- A fold's items of one key twice, and two folds of one name.
  let
    problems = (resolve SVGContext
      ( elem SVG []
          [ forEach "dots" [ "a", "a", "b" ] identity (\_ -> elem Circle [] [])
          , forEach "dots" [ "c" ] identity (\_ -> elem Circle [] [])
          ]
      )).problems
  check "duplicate keys and a shared fold name are reported"
    (problems == [ Scene.DuplicateKeys "dots" 1, Scene.SharedJoinName "dots" ])
    (show (map Scene.describeProblem problems))
  log "  ✓ duplicate keys and a shared fold name are reported"

-- | What the patch does to the items of the first join inside the first
-- | item of the first join inside the first mark.
innerJoinItems :: Scene.Patch -> Array String
innerJoinItems p = case p.children of
  [ PatchMark _ svg ] -> case svg.children.children of
    [ PatchJoin _ groups ] -> case groups.items of
      [ UpdateItem group ] -> case group.patch.children.children of
        [ PatchJoin _ dots ] -> map describe dots.items
        _ -> [ "no inner join" ]
      _ -> [ "the group was not kept" ]
    _ -> [ "no outer join" ]
  _ -> [ "no svg" ]
  where
  describe = case _ of
    EnterItem enter -> "enter " <> enter.key
    UpdateItem update -> "update " <> show update.old
    ReplaceItem replace -> "replace " <> show replace.old
    ExitItem exit -> "exit " <> show exit.old
    KeepItem keep -> "keep " <> show keep.old
