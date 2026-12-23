-- | The scene: a HATS tree with every template applied.
-- |
-- | A `Tree` cannot be shown, stored or compared, because a fold's template
-- | is a function. A `Scene` is what the tree says once the templates have
-- | run: marks, and joins of keyed marks. Drawing is then three steps, of
-- | which only the last touches anything:
-- |
-- | ```purescript
-- | resolve    :: RenderContext -> Tree -> { scenes, problems }   -- pure; runs the templates
-- | diff       :: Array (Drawn h) -> Array Scene -> Patch         -- pure; the join
-- | applyPatch :: Backend h -> h -> Array (Drawn h) -> Patch -> Effect (Array (Drawn h))
-- | ```
-- |
-- | `diff` is the only place keys are compared. It reads nothing but the two
-- | scenes: what was drawn last is kept by the interpreter, not read back
-- | from what it drew on. A backend (the DOM, a canvas, nothing at all)
-- | supplies handles and carries out the patch; `patch` is `applyPatch` with
-- | the backend that does nothing, so the join can be tested with no
-- | browser.
-- |
-- | What is kept between draws is a `Drawn h`: the scene, with the backend's
-- | handle at every mark, and with a join's items that are still leaving
-- | (their exit transition has not ended) marked `exiting`.
module Hylograph.HATS.Scene
  ( Drawn(..)
  , MarkOf
  , ItemOf
  , JoinOf
  , MemoOf
  , Sameness
  , Reference
  , sameAs
  , itemHandle
  , Scene
  , Attrs
  , Datum
  , toDatum
  , Problem(..)
  , describeProblem
  , resolve
  , runEnumeration
  , gather
  , itemMark
  , firstOfEachKey
  , resolveAttrs
  -- The join
  , Patch
  , ChildPatch(..)
  , MarkPatch
  , JoinPatch
  , ItemPatch(..)
  , AttrOp(..)
  , Move
  , EnterPlan
  , ExitPlan
  , diff
  , enterPlan
  , patchSize
  -- Carrying a patch out
  , Backend
  , Phase(..)
  , applyPatch
  , refresh
  , nothingBackend
  , patch
  , settle
  -- Reading a scene
  , sameScenes
  , showScenes
  , selections
  , handles
  , markCount
  ) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NonEmptyArray
import Data.Foldable (all, foldl, sum)
import Data.Int (toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.String as String
import Data.Traversable (mapAccumL)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Hylograph.Element.Types (ElementType, RenderContext(..), elementContext)
import Hylograph.Element.Types (ElementType(..)) as Kind
import Data.Lazy (Lazy, defer, force)
import Hylograph.HATS (Attr, Enumeration(..), GUPSpec, PhaseSpec, SomeLazy, ThunkedBehavior, TraversalOrder(..), Tree(..), attrName, attrValue, runLazy, runSomeFold, runSomeLazy)
import Hylograph.HATS.Measure (spanBetween)
import Hylograph.Transition.Types (Easing, TransitionConfig)
import Unsafe.Coerce (unsafeCoerce)

-- ============================================================================
-- The scene
-- ============================================================================

-- | A scene with a handle of type `h` at every mark.
data Drawn h
  = Mark (MarkOf h)
  | Join (JoinOf h)
  | Memo (MemoOf h)

-- | What `lazy` makes: a list of children that is worked out only if it is
-- | asked for, with what says whether it is the one drawn before. Its
-- | children are matched among themselves, apart from their siblings.
type MemoOf h =
  { same :: Sameness
  , drawn :: Lazy (Array (Drawn h))
  }

-- | The function and the argument a lazy tree was made from. Two are the
-- | same when both are the same values, by reference.
type Sameness = { function :: Reference, argument :: Reference }

foreign import data Reference :: Type

foreign import sameReference :: Reference -> Reference -> Boolean

sameAs :: Sameness -> Sameness -> Boolean
sameAs a b = sameReference a.function b.function && sameReference a.argument b.argument

samenessOf :: SomeLazy -> Sameness
samenessOf someLazy = runSomeLazy someLazy \spec -> { function: unsafeCoerce spec.function, argument: unsafeCoerce spec.argument }

-- | One mark: an element of some kind, its attributes in the order the tree
-- | gave them (each name once), and what is inside it.
type MarkOf h =
  { handle :: h
  , kind :: ElementType
  , attrs :: Attrs
  , behaviors :: Array ThunkedBehavior
  , children :: Array (Drawn h)
  }

-- | One item of a join: a mark with a key. `exiting` is true of an item the
-- | data no longer names, kept while its exit transition runs. The mark of
-- | an item whose template is `lazy` is worked out only if it is asked
-- | for, and `same` says whether it is the one drawn before.
type ItemOf h =
  { key :: String
  , exiting :: Boolean
  , datum :: Datum
  , same :: Maybe Sameness
  , mark :: Lazy (MarkOf h)
  }

itemHandle :: forall h. ItemOf h -> h
itemHandle item = (force item.mark).handle

-- | A join: keyed marks, in the order of the data, under one name.
type JoinOf h =
  { name :: String
  , items :: Array (ItemOf h)
  , phases :: Maybe GUPSpec
  }

-- | A scene as `resolve` gives it: no handles.
type Scene = Drawn Unit

type Attrs = Array (Tuple String String)

-- | An item's datum, carried through opaquely. Nothing in this module looks
-- | at it. It is here for the DOM backend, which still binds it to the
-- | element for the simulation code that reads it there; a backend that
-- | addresses marks by key has no use for it.
foreign import data Datum :: Type

toDatum :: forall a. a -> Datum
toDatum = unsafeCoerce

-- ============================================================================
-- Resolve: Tree -> Scene
-- ============================================================================

-- | Something wrong in a tree that `resolve` drew its way around.
data Problem
  = SharedJoinName String
  -- ^ two folds of this name under one parent: they are matched in order,
  -- so when one comes or goes the other is matched to its items
  | DuplicateKeys String Int
  -- ^ a fold of this name gave this many items a key another item already
  -- had; only the first item of a key is drawn

derive instance Eq Problem

describeProblem :: Problem -> String
describeProblem = case _ of
  SharedJoinName name ->
    "two folds named \"" <> name <> "\" under one parent. They are matched in order, so if one comes or goes the other takes its items; give each its own name."
  DuplicateKeys name count ->
    "the fold \"" <> name <> "\" has " <> show count <> " item(s) whose key another item already has. Only the first item of a key is drawn."

-- | Apply every template. `context` is where the tree will be drawn (SVG
-- | or HTML): it decides the wrapper given to a fold item whose template
-- | is not one element.
resolve :: RenderContext -> Tree -> { scenes :: Array Scene, problems :: Array Problem }
resolve context tree = resolveChildren context [ tree ]

resolveChildren :: RenderContext -> Array Tree -> { scenes :: Array Scene, problems :: Array Problem }
resolveChildren context trees = gather (map (resolveOne context) trees)

-- | The children of one parent, each resolved, as one list; two joins of
-- | one name among them are reported.
gather :: Array { scenes :: Array Scene, problems :: Array Problem } -> { scenes :: Array Scene, problems :: Array Problem }
gather resolved =
  let
    scenes = Array.concatMap _.scenes resolved
    names = Array.mapMaybe joinName scenes
    shared = Array.nub (Array.difference names (Array.nub names))
  in
    { scenes, problems: Array.concatMap _.problems resolved <> map SharedJoinName shared }
  where
  joinName = case _ of
    Join join -> Just join.name
    _ -> Nothing

resolveOne :: RenderContext -> Tree -> { scenes :: Array Scene, problems :: Array Problem }
resolveOne context = case _ of
  Empty -> { scenes: [], problems: [] }

  -- A fragment's trees are drawn where the fragment is.
  Fragment trees -> resolveChildren context trees

  -- A lazy tree is not made here. What is wrong inside one is not reported.
  MkLazy someLazy ->
    { scenes: [ Memo { same: samenessOf someLazy, drawn: defer \_ -> (resolveOne context (runLazy someLazy)).scenes } ]
    , problems: []
    }

  Elem spec ->
    let
      children = resolveChildren (elementContext spec.elemType) spec.children
    in
      { scenes:
          [ Mark
              { handle: unit
              , kind: spec.elemType
              , attrs: resolveAttrs spec.attrs
              , behaviors: spec.behaviors
              , children: children.scenes
              }
          ]
      , problems: children.problems
      }

  MkFold someFold -> runSomeFold someFold \spec ->
    let
      keyed = map (\datum -> { key: spec.keyFn datum, datum }) (runEnumeration spec.enumerate)
      -- The first item of a key is the one drawn.
      distinct = firstOfEachKey keyed
      duplicates = Array.length keyed - Array.length distinct
      resolved = distinct <#> \{ key, datum } -> case spec.template datum of
        MkLazy someLazy ->
          { item:
              { key
              , exiting: false
              , datum: toDatum datum
              , same: Just (samenessOf someLazy)
              , mark: defer \_ -> itemMark context (resolveOne context (runLazy someLazy)).scenes
              }
          , problems: []
          }
        tree ->
          let
            template = resolveOne context tree
          in
            { item: { key, exiting: false, datum: toDatum datum, same: Nothing, mark: pure (itemMark context template.scenes) }
            , problems: template.problems
            }
    in
      { scenes: [ Join { name: spec.name, items: map _.item resolved, phases: spec.gup } ]
      , problems:
          (if duplicates > 0 then [ DuplicateKeys spec.name duplicates ] else [])
            <> Array.concatMap _.problems resolved
      }

-- | An item is one mark. A template that gives one mark gives the item; one
-- | that gives a fold, or nothing, is drawn inside a wrapper: a `g` in SVG,
-- | a `div` in HTML.
itemMark :: RenderContext -> Array Scene -> MarkOf Unit
itemMark context = case _ of
  [ Mark mark ] -> mark
  other -> { handle: unit, kind: wrapper, attrs: [], behaviors: [], children: other }
  where
  wrapper = case context of
    SVGContext -> Kind.Group
    HTMLContext -> Kind.Div

-- | Each name once, at the place it was first given, with the value it was
-- | last given.
resolveAttrs :: Array Attr -> Attrs
resolveAttrs = foldl (\attrs attr -> setAttr (attrName attr) (attrValue attr) attrs) []

setAttr :: String -> String -> Attrs -> Attrs
setAttr name value attrs = case Array.findIndex (\(Tuple n _) -> n == name) attrs of
  Just at -> fromMaybe attrs (Array.updateAt at (Tuple name value) attrs)
  Nothing -> Array.snoc attrs (Tuple name value)

lookupAttr :: String -> Attrs -> Maybe String
lookupAttr name attrs = Array.findMap (\(Tuple n value) -> if n == name then Just value else Nothing) attrs

hasAttr :: String -> Attrs -> Boolean
hasAttr name = isJust <<< lookupAttr name

-- | The items a fold's enumeration names, in order.
runEnumeration :: forall a. Enumeration a -> Array a
runEnumeration = case _ of
  FromArray items -> items
  FromTree spec -> case spec.order of
    DepthFirst -> depthFirst spec.root
      where
      depthFirst node =
        let
          children = spec.children node
          below = Array.concatMap depthFirst children
        in
          if Array.null children || spec.includeInternal then [ node ] <> below else below
    BreadthFirst -> breadthFirst [ spec.root ]
      where
      breadthFirst level
        | Array.null level = []
        | otherwise =
            Array.filter (\node -> spec.includeInternal || Array.null (spec.children node)) level
              <> breadthFirst (Array.concatMap spec.children level)

-- ============================================================================
-- Diff: the join
-- ============================================================================

-- | What to do to a list of children (a mark's, or the container's) to make
-- | it the new one. `children` is in the new order; an old child that none
-- | of them refers to is in `removed`. `structural` says whether anything
-- | was created, removed or moved, so that a backend need not look at the
-- | order of children that only changed their attributes.
type Patch =
  { children :: Array ChildPatch
  , removed :: Array Int
  , structural :: Boolean
  , idle :: Boolean
  -- ^ nothing to do here or below, and no join below: what was drawn can
  -- be kept as it is, unvisited
  }

-- | Old children are referred to by their index in the old list.
data ChildPatch
  = PatchMark Int MarkPatch
  | CreateMark (MarkOf Unit)
  | PatchJoin Int JoinPatch
  | CreateJoin (JoinOf Unit)
  | KeepMemo Int -- the same lazy tree as before: nothing was made, nothing is looked at
  | PatchMemo Int Sameness Patch
  | CreateMemo (MemoOf Unit)

type MarkPatch =
  { ops :: Array AttrOp
  , attrs :: Attrs -- what the mark's attributes are once the ops are done
  , behaviors :: Array ThunkedBehavior
  , children :: Patch
  , idle :: Boolean -- no ops, no behaviours before or after, children idle
  }

data AttrOp
  = SetAttr String String
  | RemoveAttr String
  | MoveAttr Move

-- | One attribute moving between two numbers. `fromText` is what the
-- | attribute reads as the move starts and `target` what the tree says it
-- | is to be; a number with a unit is written as the number then `unit`.
type Move =
  { name :: String
  , from :: Number
  , to :: Number
  , unit :: String
  , fromText :: String
  , target :: String
  , duration :: Number
  , delay :: Number
  , easing :: Maybe Easing
  }

type JoinPatch =
  { name :: String
  , phases :: Maybe GUPSpec
  , items :: Array ItemPatch -- the join's items afterwards, in order
  , dropped :: Array Int -- old items removed at once
  , structural :: Boolean
  }

data ItemPatch
  = EnterItem { key :: String, datum :: Datum, same :: Maybe Sameness, index :: Int, mark :: MarkOf Unit }
  | UpdateItem { old :: Int, key :: String, datum :: Datum, same :: Maybe Sameness, patch :: MarkPatch }
  | ReplaceItem { old :: Int, key :: String, datum :: Datum, same :: Maybe Sameness, mark :: MarkOf Unit }
  | KeepItem { old :: Int, key :: String, datum :: Datum }
  -- ^ the same lazy template as before: its mark was not made
  | ExitItem { old :: Int, plan :: ExitPlan }

-- | How an entering item starts: the attributes it has at once, those that
-- | then move to the template's values, and those only the enter phase
-- | names, which are held while it runs and gone when it ends.
type EnterPlan =
  { initial :: Attrs
  , moves :: Array Move
  , held :: Attrs
  }

-- | How an item leaves: what is set at once, what moves, and the attributes
-- | it then has (so that, if its key returns, the next template can take
-- | away what the exit gave it).
type ExitPlan =
  { sets :: Attrs
  , moves :: Array Move
  , attrs :: Attrs
  }

-- | The join. Marks are matched in order (the first mark among the old
-- | children with the first among the new, and so on) and kept when they
-- | are of the same kind; joins are matched by name; a join's items are
-- | matched by key.
diff :: forall h. Array (Drawn h) -> Array Scene -> Patch
diff old new =
  let
    oldMarks = Array.catMaybes (Array.mapWithIndex (\index child -> case child of
      Mark mark -> Just { index, mark }
      _ -> Nothing) old)
    oldJoins = Array.catMaybes (Array.mapWithIndex (\index child -> case child of
      Join join -> Just { index, join }
      _ -> Nothing) old)
    oldMemos = Array.catMaybes (Array.mapWithIndex (\index child -> case child of
      Memo memo -> Just { index, memo }
      _ -> Nothing) old)

    step state child = case child of
      Mark mark ->
        { accum: state { ordinal = state.ordinal + 1 }
        , value: case Array.index oldMarks state.ordinal of
            Just was | was.mark.kind == mark.kind -> PatchMark was.index (diffMark Nothing was.mark mark)
            _ -> CreateMark mark
        }
      Join join ->
        case Array.find (\was -> was.join.name == join.name && not (Set.member was.index state.taken)) oldJoins of
          Just was ->
            { accum: state { taken = Set.insert was.index state.taken }
            , value: PatchJoin was.index (diffJoin was.join join)
            }
          Nothing -> { accum: state, value: CreateJoin join }
      -- Lazy trees are matched in order among themselves, as marks are.
      Memo memo ->
        { accum: state { memos = state.memos + 1 }
        , value: case Array.index oldMemos state.memos of
            Just was
              | sameAs was.memo.same memo.same -> KeepMemo was.index
              | otherwise -> PatchMemo was.index memo.same (diff (force was.memo.drawn) (force memo.drawn))
            Nothing -> CreateMemo memo
        }

    children = (mapAccumL step { ordinal: 0, memos: 0, taken: Set.empty } new).value
    kept = Array.mapMaybe oldIndex children
    keptSet = Set.fromFoldable kept
    removed = Array.filter (\index -> not (Set.member index keptSet)) (Array.mapWithIndex (\index _ -> index) old)
    structural =
      not (Array.null removed && Array.length kept == Array.length children && increasing kept)
        || Array.any childIsStructural children
  in
    { children
    , removed
    , structural
    , idle: not structural && all childIsIdle children
    }
  where
  oldIndex = case _ of
    PatchMark index _ -> Just index
    PatchJoin index _ -> Just index
    KeepMemo index -> Just index
    PatchMemo index _ _ -> Just index
    _ -> Nothing
  childIsStructural = case _ of
    PatchJoin _ join -> join.structural
    PatchMemo _ _ inner -> inner.structural
    _ -> false
  childIsIdle = case _ of
    PatchMark _ mark -> mark.idle
    KeepMemo _ -> true
    PatchMemo _ _ inner -> inner.idle
    _ -> false

increasing :: Array Int -> Boolean
increasing indices = all identity (Array.zipWith (<) indices (Array.drop 1 indices))

-- | A kept mark. With an update phase that has a transition (a join's item
-- | only), an attribute that changes between two numbers moves; everything
-- | else is set, and what the new mark does not name is removed.
diffMark :: forall h. Maybe Timing -> MarkOf h -> MarkOf Unit -> MarkPatch
diffMark timing old new =
  { ops
  , attrs: new.attrs
  , behaviors: new.behaviors
  , children
  , idle: Array.null ops && Array.null old.behaviors && Array.null new.behaviors && children.idle
  }
  where
  ops =
    Array.mapMaybe change new.attrs
      <> Array.mapMaybe (\(Tuple name _) -> if hasAttr name new.attrs then Nothing else Just (RemoveAttr name)) old.attrs
  children = diff old.children new.children
  change (Tuple name value) =
    let
      current = lookupAttr name old.attrs
      moving = do
        with <- timing
        move <- moveBetween name (fromMaybe "" current) value with
        if move.from /= move.to then Just move else Nothing
    in
      case moving of
        Just move -> Just (MoveAttr move)
        Nothing -> if current == Just value then Nothing else Just (SetAttr name value)

diffJoin :: forall h. JoinOf h -> JoinOf Unit -> JoinPatch
diffJoin old new
  | sameKeysInOrder old.items new.items = diffJoinInPlace old new
  | otherwise = diffJoinByKey old new

sameKeysInOrder :: forall h i. Array (ItemOf h) -> Array (ItemOf i) -> Boolean
sameKeysInOrder a b = Array.length a == Array.length b && all identity (Array.zipWith (\x y -> x.key == y.key) a b)

-- | The join when the keys are the ones there were, in the order they
-- | were in (the usual redraw): each item meets the one at its own place,
-- | and no table of keys is built.
diffJoinInPlace :: forall h. JoinOf h -> JoinOf Unit -> JoinPatch
diffJoinInPlace old new =
  let
    timing = do
      phase <- new.phases >>= _.update
      phase.transition
    items = Array.mapWithIndex
      (\index (Tuple was item) -> matchedItem (timing <#> \config -> timingOf config index) { index, item: was } item)
      (Array.zip old.items new.items)
  in
    { name: new.name, phases: new.phases, items, dropped: [], structural: Array.any isReplaced items }
  where
  isReplaced = case _ of
    ReplaceItem _ -> true
    _ -> false

-- | What to do with a new item whose key an old item has.
matchedItem :: forall h. Maybe Timing -> { index :: Int, item :: ItemOf h } -> ItemOf Unit -> ItemPatch
matchedItem timing was item
  -- The same lazy template as before: the item is kept as it is, and its
  -- mark is not made. (Not one that was leaving: its exit has changed it.)
  | not was.item.exiting && sameTemplate was.item item =
      KeepItem { old: was.index, key: item.key, datum: item.datum }
  | (force was.item.mark).kind == (force item.mark).kind =
      UpdateItem
        { old: was.index
        , key: item.key
        , datum: item.datum
        , same: item.same
        , patch: diffMark timing (force was.item.mark) (force item.mark)
        }
  | otherwise =
      ReplaceItem { old: was.index, key: item.key, datum: item.datum, same: item.same, mark: force item.mark }

sameTemplate :: forall h i. ItemOf h -> ItemOf i -> Boolean
sameTemplate was item = case was.same, item.same of
  Just a, Just b -> sameAs a b
  _, _ -> false

diffJoinByKey :: forall h. JoinOf h -> JoinOf Unit -> JoinPatch
diffJoinByKey old new =
  let
    phases = new.phases
    oldByKey = Map.fromFoldable (Array.mapWithIndex (\index item -> Tuple item.key { index, item }) old.items)
    newKeys = Set.fromFoldable (map _.key new.items)
    -- An update's stagger counts the kept items in their old order.
    updateConfig = do
      phase <- phases >>= _.update
      phase.transition
    updateOrdinal = case updateConfig of
      Nothing -> Map.empty
      Just _ -> Map.fromFoldable
        ( Array.mapWithIndex (\ordinal item -> Tuple item.key ordinal)
            (Array.filter (\item -> Set.member item.key newKeys) old.items)
        )
    updateTiming key = updateConfig <#> \config -> timingOf config (fromMaybe 0 (Map.lookup key updateOrdinal))

    step entered item = case Map.lookup item.key oldByKey of
      Just was -> { accum: entered, value: matchedItem (updateTiming item.key) was item }
      Nothing ->
        { accum: entered + 1
        , value: EnterItem { key: item.key, datum: item.datum, same: item.same, index: entered, mark: force item.mark }
        }
    live = (mapAccumL step 0 new.items).value

    -- Items the data no longer names. With an exit phase they stay, where
    -- they were, until it ends; without one they go at once. An exit's
    -- stagger counts every old item.
    leaving = Array.catMaybes (Array.mapWithIndex
      (\index item -> if Set.member item.key newKeys then Nothing else Just { index, item })
      old.items)
    exitPhase = phases >>= _.exit
    dropped = case exitPhase of
      Nothing -> map _.index leaving
      Just _ -> []
    -- Each exiting item goes after the kept old item it followed, or first:
    -- the exits, each with the index of that item (-1 for none), in runs.
    exitsAfter = case exitPhase of
      Nothing -> Map.empty
      Just phase ->
        let
          anchored = (mapAccumL
            ( \anchor (Tuple index item) ->
                if Set.member item.key newKeys then { accum: index, value: Nothing }
                else { accum: anchor, value: Just { anchor, op: ExitItem { old: index, plan: exitPlan phase index (force item.mark).attrs } } }
            )
            (-1)
            (Array.mapWithIndex Tuple old.items)).value
        in
          Map.fromFoldable
            ( map (\run -> Tuple (NonEmptyArray.head run).anchor (map _.op (NonEmptyArray.toArray run)))
                (Array.groupBy (\a b -> a.anchor == b.anchor) (Array.catMaybes anchored))
            )
    exitsFollowing index = fromMaybe [] (Map.lookup index exitsAfter)
    items =
      if Map.isEmpty exitsAfter then live
      else exitsFollowing (-1) <> Array.concatMap
        ( \op -> case op of
            UpdateItem update -> [ op ] <> exitsFollowing update.old
            ReplaceItem replace -> [ op ] <> exitsFollowing replace.old
            KeepItem keep -> [ op ] <> exitsFollowing keep.old
            _ -> [ op ]
        )
        live
  in
    { name: new.name
    , phases
    , items
    , dropped
    , structural:
        not (Array.null dropped)
          || Array.any isNew items
          || not (increasing (Array.mapMaybe keptIndex items))
    }
  where
  isNew = case _ of
    EnterItem _ -> true
    ReplaceItem _ -> true
    _ -> false
  keptIndex = case _ of
    UpdateItem update -> Just update.old
    KeepItem keep -> Just keep.old
    ExitItem exit -> Just exit.old
    _ -> Nothing

type Timing = { duration :: Number, delay :: Number, easing :: Maybe Easing }

timingOf :: TransitionConfig -> Int -> Timing
timingOf config index =
  { duration: unwrap config.duration
  , delay: maybe 0.0 unwrap config.delay + fromMaybe 0.0 config.staggerDelay * toNumber index
  , easing: config.easing
  }

-- | A move of one attribute from one value to another, when the two are
-- | numbers in a common unit (see Hylograph.HATS.Measure). `textContent` is
-- | text, never a quantity: a label that reads as a number is set, not
-- | counted through fractions.
moveBetween :: String -> String -> String -> Timing -> Maybe Move
moveBetween name fromText target timing
  | name == "textContent" = Nothing
  | otherwise = spanBetween fromText target <#> \span ->
      { name
      , from: span.from
      , to: span.to
      , unit: span.unit
      , fromText
      , target
      , duration: timing.duration
      , delay: timing.delay
      , easing: timing.easing
      }

-- | How an item enters, given its fold's phases, its place among the
-- | entering items and its template's attributes.
enterPlan :: Maybe GUPSpec -> Int -> Attrs -> EnterPlan
enterPlan phases index template = case phases >>= _.enter of
  Nothing -> { initial: template, moves: [], held: [] }
  Just phase ->
    let
      starting = resolveAttrs phase.attrs
      moves = case phase.transition of
        Nothing -> []
        Just config -> Array.mapMaybe
          ( \(Tuple name start) -> do
              target <- lookupAttr name template
              moveBetween name start target (timingOf config index)
          )
          starting
      -- An attribute the enter phase names and the template does not is the
      -- enter phase's alone. With nothing to run it is never set.
      held = if Array.null moves then [] else Array.filter (\(Tuple name _) -> not (hasAttr name template)) starting
      startOf name = Array.find (\move -> move.name == name) moves <#> _.fromText
    in
      { initial: map (\(Tuple name value) -> Tuple name (fromMaybe value (startOf name))) template <> held
      , moves
      , held
      }

-- | How an item leaves, given the exit phase, its place among the old items
-- | and the attributes it has now.
exitPlan :: PhaseSpec -> Int -> Attrs -> ExitPlan
exitPlan phase index current =
  let
    ending = resolveAttrs phase.attrs
    moves = case phase.transition of
      Nothing -> []
      Just config -> Array.mapMaybe
        (\(Tuple name value) -> moveBetween name (fromMaybe "" (lookupAttr name current)) value (timingOf config index))
        ending
    moving name = Array.any (\move -> move.name == name) moves
  in
    { sets: Array.filter (\(Tuple name value) -> not (moving name) && lookupAttr name current /= Just value) ending
    , moves
    , attrs: foldl (\attrs (Tuple name value) -> setAttr name value attrs) current ending
    }

-- | How much a patch does: attributes set, removed or moved, and marks
-- | created, removed or sent on their way out. Zero for two equal scenes.
patchSize :: Patch -> Int
patchSize p = Array.length p.removed + sum (map child p.children)
  where
  child = case _ of
    PatchMark _ mark -> markSize mark
    CreateMark _ -> 1
    PatchJoin _ join -> Array.length join.dropped + sum (map item join.items)
    CreateJoin _ -> 1
    KeepMemo _ -> 0
    PatchMemo _ _ inner -> patchSize inner
    CreateMemo _ -> 1
  item = case _ of
    KeepItem _ -> 0
    EnterItem _ -> 1
    UpdateItem update -> markSize update.patch
    ReplaceItem _ -> 1
    ExitItem _ -> 1
  markSize mark = Array.length mark.ops + patchSize mark.children

-- ============================================================================
-- Carrying a patch out
-- ============================================================================

-- | What a move belongs to: an item arriving, a kept item changing, an item
-- | leaving.
data Phase
  = Entering
  | Updating
  | Exiting

derive instance Eq Phase

-- | What a render target does. Every function is told only what to do,
-- | never asked what is there, with one exception: `current`, which reports
-- | what has changed on a mark since it was last drawn without a draw
-- | (attributes part-way through a move, or held by an enter; and whether
-- | an exiting mark has finished leaving).
type Backend h =
  { create :: ElementType -> Effect h
  , remove :: h -> Effect Unit
  , setAttr :: h -> String -> String -> Effect Unit
  , removeAttr :: h -> String -> Effect Unit
  , setBehaviors :: h -> Array ThunkedBehavior -> Effect Unit
  , label :: h -> { join :: String, key :: String } -> Datum -> Effect Unit
  -- ^ a new mark is an item of this join, with this key
  , keep :: h -> Datum -> Effect Unit
  -- ^ an item is kept (and, if it was leaving, is no longer)
  , order :: h -> Array h -> Effect Unit
  -- ^ put these marks, the children of the first, in this order
  , move :: h -> Phase -> Array Move -> Attrs -> Effect Unit
  -- ^ start these moves; with `Entering`, hold these attributes until
  -- they end; with `Exiting`, remove the mark when they end
  , current :: h -> Effect { values :: Attrs, gone :: Boolean }
  }

-- | Carry a patch out on the children of `parent`, which were `old`, and
-- | give what they are now.
applyPatch :: forall h. Backend h -> h -> Array (Drawn h) -> Patch -> Effect (Array (Drawn h))
applyPatch backend parent old p = do
  children <- applyChildren backend old p
  when p.structural (backend.order parent (handles children))
  pure children

-- | The same, leaving the order of the parent's children to the caller: a
-- | lazy tree's children are some of their parent's, and are put in order
-- | with the rest.
applyChildren :: forall h. Backend h -> Array (Drawn h) -> Patch -> Effect (Array (Drawn h))
applyChildren backend old p = do
  forEachE p.removed \index -> forEachE (maybe [] (handles <<< Array.singleton) (Array.index old index)) backend.remove
  Array.catMaybes <$> traverseE applyChild p.children
  where
  applyChild = case _ of
    PatchMark index markPatch -> case Array.index old index of
      Just (Mark mark) -> Just <<< Mark <$> patchMark backend mark markPatch
      _ -> pure Nothing
    CreateMark mark -> Just <<< Mark <$> createMark backend mark mark.attrs
    PatchJoin index joinPatch -> case Array.index old index of
      Just (Join join) -> Just <<< Join <$> patchJoin backend join joinPatch
      _ -> pure Nothing
    CreateJoin join -> Just <<< Join <$> createJoin backend join
    KeepMemo index -> pure (Array.index old index)
    PatchMemo index same inner -> case Array.index old index of
      Just (Memo memo) -> do
        drawn <- applyChildren backend (force memo.drawn) inner
        pure (Just (Memo { same, drawn: pure drawn }))
      _ -> pure Nothing
    CreateMemo memo -> Just <$> createChild backend (Memo memo)

patchMark :: forall h. Backend h -> MarkOf h -> MarkPatch -> Effect (MarkOf h)
patchMark backend mark markPatch
  | markPatch.idle = pure mark
  | otherwise = patchMarkOps backend mark markPatch

patchMarkOps :: forall h. Backend h -> MarkOf h -> MarkPatch -> Effect (MarkOf h)
patchMarkOps backend mark markPatch = do
  forEachE markPatch.ops case _ of
    SetAttr name value -> backend.setAttr mark.handle name value
    RemoveAttr name -> backend.removeAttr mark.handle name
    MoveAttr _ -> pure unit
  let moves = Array.mapMaybe (case _ of
        MoveAttr move -> Just move
        _ -> Nothing) markPatch.ops
  unless (Array.null moves) (backend.move mark.handle Updating moves [])
  backend.setBehaviors mark.handle markPatch.behaviors
  children <- applyPatch backend mark.handle mark.children markPatch.children
  pure mark { attrs = markPatch.attrs, behaviors = markPatch.behaviors, children = children }

-- | Create a mark with these attributes at once (an entering item's differ
-- | from its template's), and everything inside it.
createMark :: forall h. Backend h -> MarkOf Unit -> Attrs -> Effect (MarkOf h)
createMark backend mark initial = do
  handle <- backend.create mark.kind
  forEachE initial \(Tuple name value) -> backend.setAttr handle name value
  backend.setBehaviors handle mark.behaviors
  children <- traverseE (createChild backend) mark.children
  unless (Array.null children) (backend.order handle (handles children))
  pure { handle, kind: mark.kind, attrs: mark.attrs, behaviors: mark.behaviors, children }

createChild :: forall h. Backend h -> Scene -> Effect (Drawn h)
createChild backend = case _ of
  Mark mark -> Mark <$> createMark backend mark mark.attrs
  Join join -> Join <$> createJoin backend join
  Memo memo -> do
    drawn <- traverseE (createChild backend) (force memo.drawn)
    pure (Memo { same: memo.same, drawn: pure drawn })

createJoin :: forall h. Backend h -> JoinOf Unit -> Effect (JoinOf h)
createJoin backend join = do
  items <- traverseE (\(Tuple index item) -> enterItem backend join.name join.phases index item.key item.datum item.same (force item.mark))
    (Array.mapWithIndex Tuple join.items)
  pure { name: join.name, items, phases: join.phases }

enterItem :: forall h. Backend h -> String -> Maybe GUPSpec -> Int -> String -> Datum -> Maybe Sameness -> MarkOf Unit -> Effect (ItemOf h)
enterItem backend name phases index key datum same mark = do
  let plan = enterPlan phases index mark.attrs
  created <- createMark backend mark plan.initial
  backend.label created.handle { join: name, key } datum
  unless (Array.null plan.moves) (backend.move created.handle Entering plan.moves plan.held)
  pure { key, exiting: false, datum, same, mark: pure created }

patchJoin :: forall h. Backend h -> JoinOf h -> JoinPatch -> Effect (JoinOf h)
patchJoin backend join joinPatch = do
  forEachE joinPatch.dropped \index -> forEachE (maybe [] (Array.singleton <<< itemHandle) (Array.index join.items index)) backend.remove
  items <- Array.catMaybes <$> traverseE applyItem joinPatch.items
  pure { name: joinPatch.name, items, phases: joinPatch.phases }
  where
  applyItem = case _ of
    EnterItem enter ->
      Just <$> enterItem backend joinPatch.name joinPatch.phases enter.index enter.key enter.datum enter.same enter.mark
    UpdateItem update -> case Array.index join.items update.old of
      Nothing -> pure Nothing
      Just item -> do
        backend.keep (itemHandle item) update.datum
        mark <- patchMark backend (force item.mark) update.patch
        pure (Just { key: update.key, exiting: false, datum: update.datum, same: update.same, mark: pure mark })
    KeepItem keep -> case Array.index join.items keep.old of
      Nothing -> pure Nothing
      Just item -> do
        backend.keep (itemHandle item) keep.datum
        pure (Just item { datum = keep.datum })
    ReplaceItem replace -> do
      forEachE (maybe [] (Array.singleton <<< itemHandle) (Array.index join.items replace.old)) backend.remove
      mark <- createMark backend replace.mark replace.mark.attrs
      backend.label mark.handle { join: joinPatch.name, key: replace.key } replace.datum
      pure (Just { key: replace.key, exiting: false, datum: replace.datum, same: replace.same, mark: pure mark })
    ExitItem exit -> case Array.index join.items exit.old of
      Nothing -> pure Nothing
      Just item -> do
        forEachE exit.plan.sets \(Tuple name value) -> backend.setAttr (itemHandle item) name value
        backend.move (itemHandle item) Exiting exit.plan.moves []
        pure (Just item { exiting = true, mark = pure ((force item.mark) { attrs = exit.plan.attrs }) })

-- | Bring what was drawn up to date with what has happened since without a
-- | draw: an attribute part-way through a move reads as where it has got
-- | to, an attribute an enter is holding is there, and an exiting item
-- | whose exit has ended is no longer.
refresh :: forall h. Backend h -> Array (Drawn h) -> Effect (Array (Drawn h))
refresh backend = traverseE case _ of
  Mark mark -> Mark <$> refreshMark mark
  Join join -> do
    items <- Array.catMaybes <$> traverseE refreshItem join.items
    pure (Join join { items = items })
  Memo memo -> do
    drawn <- refresh backend (force memo.drawn)
    pure (Memo memo { drawn = pure drawn })
  where
  refreshMark mark = do
    now <- backend.current mark.handle
    children <- refresh backend mark.children
    pure mark
      { attrs = foldl (\attrs (Tuple name value) -> setAttr name value attrs) mark.attrs now.values
      , children = children
      }
  refreshItem item = do
    now <- backend.current (itemHandle item)
    if item.exiting && now.gone then pure Nothing
    else do
      mark <- refreshMark (force item.mark)
      pure (Just item { mark = pure mark })

-- | The backend with nothing behind it.
nothingBackend :: Backend Unit
nothingBackend =
  { create: \_ -> pure unit
  , remove: \_ -> pure unit
  , setAttr: \_ _ _ -> pure unit
  , removeAttr: \_ _ -> pure unit
  , setBehaviors: \_ _ -> pure unit
  , label: \_ _ _ -> pure unit
  , keep: \_ _ -> pure unit
  , order: \_ _ -> pure unit
  , move: \_ _ _ _ -> pure unit
  , current: \_ -> pure { values: [], gone: false }
  }

-- | A patch carried out on a scene itself: what `applyPatch` keeps, with
-- | nothing drawn. The result still holds the items that are exiting.
patch :: Patch -> Array Scene -> Array Scene
patch p old = unsafePerformEffect (applyPatch nothingBackend unit old p)

-- | A scene once every exit has ended: the exiting items are gone.
settle :: forall h. Array (Drawn h) -> Array (Drawn h)
settle = map case _ of
  Mark mark -> Mark (settleMark mark)
  Join join -> Join join
    { items = map (\item -> item { mark = map settleMark item.mark }) (Array.filter (not <<< _.exiting) join.items) }
  Memo memo -> Memo memo { drawn = map settle memo.drawn }
  where
  settleMark mark = mark { children = settle mark.children }

-- ============================================================================
-- Reading a scene
-- ============================================================================

-- | Do two scenes say the same thing? Kinds, attributes, keys and nesting
-- | are compared; behaviours and phases, which hold functions, are not.
sameScenes :: forall h i. Array (Drawn h) -> Array (Drawn i) -> Boolean
sameScenes a b = sameLists (flat a) (flat b)
  where
  -- A lazy tree says what its children say.
  flat :: forall k. Array (Drawn k) -> Array (Drawn k)
  flat = Array.concatMap case _ of
    Memo memo -> flat (force memo.drawn)
    other -> [ other ]
  sameLists :: Array (Drawn h) -> Array (Drawn i) -> Boolean
  sameLists x y = Array.length x == Array.length y && all identity (Array.zipWith same x y)
  same (Mark x) (Mark y) = sameMark x y
  same (Join x) (Join y) =
    x.name == y.name
      && Array.length x.items == Array.length y.items
      && all identity (Array.zipWith (\i j -> i.key == j.key && i.exiting == j.exiting && sameMark (force i.mark) (force j.mark)) x.items y.items)
  same _ _ = false
  sameMark :: MarkOf h -> MarkOf i -> Boolean
  sameMark x y = x.kind == y.kind && x.attrs == y.attrs && sameScenes x.children y.children

-- | A scene as indented text, one mark to a line.
showScenes :: forall h. Array (Drawn h) -> String
showScenes = String.joinWith "\n" <<< Array.concatMap (lines "")
  where
  lines indent = case _ of
    Mark mark -> markLines indent "" mark
    Join join ->
      [ indent <> "join " <> show join.name ]
        <> Array.concatMap
          (\item -> markLines (indent <> "  ") (show item.key <> (if item.exiting then " (exiting) " else " ")) (force item.mark))
          join.items
    Memo memo -> Array.concatMap (lines indent) (force memo.drawn)
  markLines :: String -> String -> MarkOf h -> Array String
  markLines indent prefix mark =
    [ indent <> prefix <> show mark.kind
        <> String.joinWith "" (map (\(Tuple name value) -> " " <> name <> "=" <> show value) mark.attrs)
    ]
      <> Array.concatMap (lines (indent <> "  ")) mark.children

-- | The handles of a list of children, in order: a mark's own, and a
-- | join's items' (those exiting too, which are still there).
handles :: forall h. Array (Drawn h) -> Array h
handles = Array.concatMap case _ of
  Mark mark -> [ mark.handle ]
  Join join -> map itemHandle join.items
  Memo memo -> handles (force memo.drawn)

-- | Every join's marks by the join's name, the exiting ones left out. Where
-- | a name is used more than once the first in the scene is given.
selections :: forall h. Array (Drawn h) -> Map String (Array h)
selections = foldl (\found child -> Map.union found (of_ child)) Map.empty
  where
  of_ = case _ of
    Mark mark -> selections mark.children
    Join join ->
      let
        live = Array.filter (not <<< _.exiting) join.items
      in
        Map.insert join.name (map itemHandle live)
          (foldl (\found item -> Map.union found (selections (force item.mark).children)) Map.empty live)
    Memo memo -> selections (force memo.drawn)

-- | How many marks a scene holds.
markCount :: forall h. Array (Drawn h) -> Int
markCount = sum <<< map case _ of
  Mark mark -> 1 + markCount mark.children
  Join join -> sum (map (\item -> 1 + markCount (force item.mark).children) join.items)
  Memo memo -> markCount (force memo.drawn)

-- ============================================================================
-- Loops
-- ============================================================================

-- | `traverse` for `Effect` over an array, as a loop. `traverse` itself
-- | nests a bind for each element and overflows the stack in the tens of
-- | thousands.
-- | The items, leaving out any whose key an earlier item has: one pass,
-- | with a JavaScript `Set` of the keys seen.
foreign import firstOfEachKey :: forall r. Array { key :: String | r } -> Array { key :: String | r }

foreign import traverseE :: forall a b. (a -> Effect b) -> Array a -> Effect (Array b)

forEachE :: forall a. Array a -> (a -> Effect Unit) -> Effect Unit
forEachE items act = void (traverseE act items)
