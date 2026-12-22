-- | HATS: Hylomorphic Abstract Tree Syntax
-- |
-- | An AST for data visualization, organised around the idea of a
-- | hylomorphism (an unfold followed by a fold). It is the *syntax* of one,
-- | not the combinator: a fold node records an enumeration and a template,
-- | and an interpreter walks the tree. No recursion-scheme library or
-- | cata/ana/hylo machinery is used.
-- |
-- | A fold node holds an **enumeration** (how to get the items out of the
-- | input: the coalgebra) and a **template** (what to draw for one item).
-- | Every fold draws its items as siblings, in the order of the data, each
-- | one element with one key. To nest, put a fold inside a template.
-- |
-- | This version uses existentially-scoped data binding:
-- | - `Tree` has no type parameter - all trees compose freely with `<>`
-- | - Each `Fold` brings its own datum type `a` into scope
-- | - Attributes and behaviors inside templates capture datum via closures
module Hylograph.HATS
  ( Tree(..)
  , Enumeration(..)
  , TraversalOrder(..)
  , GUPSpec
  , PhaseSpec
  , SomeFold
    -- * One layer of a tree (for recursion schemes)
  , TreeF(..)
  , FoldSpecF
  , SomeFoldF
  , mkSomeFoldF
  , runSomeFoldF
  , FoldSpec
  , mkSomeFold
  , runSomeFold
  , Attr(..)
  , Provenance(..)
  , attrName
  , attrValue
  , ThunkedBehavior(..)
  -- Smart constructors
  , elem
  , fold
  , empty
  , siblings
  , lazy
  , SomeLazy
  , runSomeLazy
  , runLazy
  , parts
  -- Convenience combinators
  , forEach
  , forEachP
  , forEachWithGUP
  , fromTree
  -- Finally tagless projection
  , class Project
  , project
  , MapKeys(..)
  , MapValues(..)
  , MapEntries(..)
  -- Behavior combinators
  , withBehaviors
  -- Attr constructors (for use inside templates)
  , staticStr
  , staticNum
  , thunkedStr
  , thunkedNum
  -- Behavior constructors (for use inside templates)
  , onMouseEnter
  , onMouseLeave
  , onClick
  , onClickWithModifier
  , onDrag
  , onZoom
  , onPointerDown
  , onInput
  -- Element vocabulary — re-exported so that `elem` needs no second import
  , module ReExportElement
  -- Coordinated highlighting
  , module ReExportHighlight
  , onCoordinatedHighlight
  , onCoordinatedHighlightWithTooltip
  -- Coordinated interaction (brush + highlight)
  -- Note: Import InteractionTrigger, InteractionState, BoundingBox
  -- from Hylograph.Interaction.Coordinated if you need them for custom respond functions
  , onCoordinatedInteraction
  , onBrush
  ) where

import Matryoshka.Class.Corecursive (class Corecursive)
import Matryoshka.Class.Recursive (class Recursive)
import Matryoshka.Class.Recursive (project) as Recursive
import Prelude

import Data.Array as Array
import Data.Array (nub)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..), snd)
import Effect (Effect)
import Hylograph.Element.Types (ElementType(..))
import Hylograph.Element.Types (ElementType(..), RenderContext(..)) as ReExportElement
import Hylograph.Behavior.Types (DragConfig, ZoomConfig, HighlightClass(..), TooltipTrigger(..)) as ReExportHighlight
import Hylograph.Behavior.Types (DragConfig, ZoomConfig, HighlightClass(..), TooltipTrigger(..))
import Hylograph.Interaction.Coordinated (InteractionTrigger(..), InteractionState(..), BoundingBox)
import Hylograph.Transition.Types (TransitionConfig)

-- ============================================================================
-- Core AST (Unparameterized)
-- ============================================================================

-- | The HATS tree type - a specification for visual structure.
-- |
-- | **No type parameter** - trees compose freely with `<>` regardless of
-- | what data they bind internally.
-- |
-- | Only three constructors:
-- | - `Elem` - A DOM element with attributes, children, and behaviors
-- | - `MkFold` - An existentially-wrapped iteration (an enumeration and a template)
-- | - `Empty` - Nothing to render
data Tree
  = Elem
      { elemType :: ElementType
      , attrs :: Array Attr
      , children :: Array Tree
      , behaviors :: Array ThunkedBehavior
      }

  | MkFold SomeFold

  -- | Several trees side by side, with no element of their own (see `siblings`).
  | Fragment (Array Tree)

  -- | A tree not yet made: a function and its argument (see `lazy`).
  | MkLazy SomeLazy

  | Empty

-- | Semigroup instance: trees combine side by side, as a `Fragment`
-- | (see `siblings`). Lawful: `<>` is associative and `Empty` its identity.
-- |
-- | This enables compositional chart building:
-- | ```purescript
-- | chart = title <> xAxis <> yAxis <> plotArea <> legend
-- | ```
-- |
-- | **Key feature**: linksLayer <> nodesLayer works even when they
-- | bind different data types internally!
instance Semigroup Tree where
  append t1 t2 = siblings [ t1, t2 ]

-- | Monoid instance with Empty as identity
instance Monoid Tree where
  mempty = Empty

-- ============================================================================
-- One layer of a tree
-- ============================================================================

-- | One layer of a `Tree`, with `r` wherever a `Tree` was: the base
-- | functor. An element holds an `r` for each child; a fold holds a
-- | template that gives an `r` for a datum. `Tree` is its fixed point, and
-- | the `Recursive` and `Corecursive` instances below say so, which is all
-- | matryoshka's schemes (`cata`, `para`, `zygo`, `ana`, ...) need.
-- |
-- | Mapping over a fold composes with its template and runs nothing, so a
-- | scheme pays for a template only at the data its algebra asks about.
data TreeF r
  = ElemF
      { elemType :: ElementType
      , attrs :: Array Attr
      , children :: Array r
      , behaviors :: Array ThunkedBehavior
      }
  | FoldF (SomeFoldF r)
  | FragmentF (Array r)
  | EmptyF

-- | A `FoldSpec` whose template gives an `r`.
type FoldSpecF a r =
  { name :: String
  , enumerate :: Enumeration a
  , keyFn :: a -> String
  , template :: a -> r
  , gup :: Maybe GUPSpec
  }

-- | A `FoldSpecF` with its datum type packed away, as `SomeFold` packs a
-- | `FoldSpec`.
newtype SomeFoldF r = SomeFoldF (forall x. (forall a. FoldSpecF a r -> x) -> x)

mkSomeFoldF :: forall a r. FoldSpecF a r -> SomeFoldF r
mkSomeFoldF spec = SomeFoldF (\k -> k spec)

runSomeFoldF :: forall r x. SomeFoldF r -> (forall a. FoldSpecF a r -> x) -> x
runSomeFoldF (SomeFoldF f) k = f k

instance Functor SomeFoldF where
  map f someFold = runSomeFoldF someFold \spec -> mkSomeFoldF (spec { template = f <<< spec.template })

instance Functor TreeF where
  map f = case _ of
    ElemF spec -> ElemF (spec { children = map f spec.children })
    FoldF someFold -> FoldF (map f someFold)
    FragmentF trees -> FragmentF (map f trees)
    EmptyF -> EmptyF

instance Recursive Tree TreeF where
  project = case _ of
    Elem spec -> ElemF spec
    MkFold someFold -> runSomeFold someFold \spec -> FoldF (mkSomeFoldF spec)
    Fragment trees -> FragmentF trees
    -- A scheme sees through `lazy`: the layer is that of the tree it makes.
    MkLazy someLazy -> Recursive.project (runLazy someLazy)
    Empty -> EmptyF

instance Corecursive Tree TreeF where
  embed = case _ of
    ElemF spec -> Elem spec
    FoldF someFold -> runSomeFoldF someFold \spec -> MkFold (mkSomeFold spec)
    FragmentF trees -> Fragment trees
    EmptyF -> Empty

-- ============================================================================
-- Existential Fold (CPS encoding)
-- ============================================================================

-- | Existentially-wrapped Fold specification.
-- |
-- | The datum type `a` is scoped to the Fold - it doesn't appear in
-- | the outer `Tree` type. This allows heterogeneous composition.
-- |
-- | Uses CPS encoding since PureScript doesn't have native existentials:
-- | `SomeFold` packs a `FoldSpec a` and can only be consumed by a
-- | polymorphic continuation that works for any `a`.
newtype SomeFold = SomeFold (forall r. (forall a. FoldSpec a -> r) -> r)

-- | Create a SomeFold from a FoldSpec (existentially packs the type)
mkSomeFold :: forall a. FoldSpec a -> SomeFold
mkSomeFold spec = SomeFold (\k -> k spec)

-- | Consume a SomeFold with a polymorphic handler
runSomeFold :: forall r. SomeFold -> (forall a. FoldSpec a -> r) -> r
runSomeFold (SomeFold f) k = f k

-- | Fold specification with its datum type.
-- |
-- | The `template` function receives a datum and returns a `Tree`.
-- | Inside the template, attributes and behaviors capture the datum
-- | via closures - the datum is "baked in" at template evaluation time.
type FoldSpec a =
  { name :: String                    -- The fold's name: its items are found by it, so it is unique under one parent
  , enumerate :: Enumeration a        -- How to get elements from input
  , keyFn :: a -> String              -- Identity function for diffing
  , template :: a -> Tree             -- How to visualize one element
  , gup :: Maybe GUPSpec              -- Optional enter/update/exit
  }

-- ============================================================================
-- Attributes
-- ============================================================================

-- | An attribute: a name and the value it has. The value is always known
-- | when the attribute is made (a template has its datum in hand), so
-- | nothing is deferred. `Provenance` records where the value came from,
-- | for the interpreters that describe a tree instead of drawing it.
data Attr = Attr Provenance String String  -- provenance, name, value

-- | Where an attribute's value came from.
data Provenance
  = Constant   -- written in the tree (`staticStr`, `staticNum`)
  | FromDatum  -- computed from the datum in a template (`thunkedStr`, `thunkedNum`)

derive instance Eq Provenance

attrName :: Attr -> String
attrName (Attr _ name _) = name

attrValue :: Attr -> String
attrValue (Attr _ _ value) = value

-- ============================================================================
-- Behaviors (Thunked)
-- ============================================================================

-- | Behavior type with thunked handlers.
-- |
-- | Handlers are closures that capture datum values.
-- | The interpreter invokes them without needing to know the datum type.
data ThunkedBehavior
  = ThunkedMouseEnter (Unit -> Effect Unit)
  | ThunkedMouseLeave (Unit -> Effect Unit)
  | ThunkedClick (Unit -> Effect Unit)
  | ThunkedClickWithModifier (Unit -> Effect Unit) (Unit -> Effect Unit)
    -- ^ plain handler, modifier handler (metaKey/ctrlKey/shiftKey)
  | ThunkedDrag DragConfig
  | ThunkedZoom ZoomConfig
  | ThunkedCoordinatedHighlight
      { identify :: Unit -> String           -- Thunked: captures datum, returns identity
      , classify :: String -> HighlightClass -- Curried: takes hoveredId, uses captured datum
      , group :: Maybe String                -- Optional group name for scoping
      , tooltipContent :: Maybe (Unit -> String)  -- Thunked tooltip content generator
      , tooltipTrigger :: TooltipTrigger          -- When to show tooltip
      , tooltipBorderColor :: Maybe String        -- Optional border color for tooltip
      }
  | ThunkedCoordinatedInteraction
      { identify :: Unit -> String                         -- Thunked: element identity
      , respond :: InteractionTrigger -> InteractionState  -- How to respond to any trigger
      , position :: Maybe (Unit -> { x :: Number, y :: Number })  -- For brush hit-testing
      , group :: Maybe String
      }
  | ThunkedBrush
      { extent :: BoundingBox                -- Brushable area
      , group :: Maybe String                -- Group to emit triggers to
      }
  | ThunkedPointerDown (Unit -> Effect Unit)
  | ThunkedInput (String -> Effect Unit)
  -- ^ given the element's value, each time the user changes it
    -- ^ Fires on pointerdown (not click). Use for drag initiation where
    -- you need the event before mouseup. The handler is thunked to capture datum.

-- ============================================================================
-- Enumeration (Coalgebra - how to unfold/traverse input)
-- ============================================================================

-- | How to extract elements from a data structure.
data Enumeration a
  = FromArray (Array a)
  | FromTree
      { root :: a
      , children :: a -> Array a
      , order :: TraversalOrder
      , includeInternal :: Boolean
      }

-- | Traversal order for tree enumeration
data TraversalOrder
  = DepthFirst
  | BreadthFirst

-- ============================================================================
-- GUP (General Update Pattern)
-- ============================================================================

-- | Specification for differential updates (enter/update/exit).
type GUPSpec =
  { enter :: Maybe PhaseSpec
  , update :: Maybe PhaseSpec
  , exit :: Maybe PhaseSpec
  }

-- | Specification for one phase of GUP
type PhaseSpec =
  { attrs :: Array Attr
  , transition :: Maybe TransitionConfig
  }

-- ============================================================================
-- Smart Constructors
-- ============================================================================

-- | Create an element node
elem
  :: ElementType
  -> Array Attr
  -> Array Tree
  -> Tree
elem elemType attrs children = Elem
  { elemType
  , attrs
  , children
  , behaviors: []
  }

-- | Create a fold node from a spec
fold :: forall a. FoldSpec a -> Tree
fold spec = MkFold (mkSomeFold spec)

-- | Empty tree
empty :: Tree
empty = Empty

-- | Several trees side by side, with no element of their own: where the
-- | fragment is put, its trees are put, in order. This is what `<>` makes,
-- | and it is the same in SVG and in HTML.
-- |
-- | Fragments within fragments are one fragment, a fragment of one tree is
-- | that tree, and a fragment of none is `Empty`, so `<>` is associative
-- | and `Empty` is its identity.
siblings :: Array Tree -> Tree
siblings trees = case Array.concatMap parts trees of
  [] -> Empty
  [ tree ] -> tree
  several -> Fragment several

-- | A tree that is made only when it has to be.
-- |
-- | `lazy view model` draws what `view model` draws. On a redraw, if both
-- | `view` and `model` are the very same values as last time (compared by
-- | reference, not by content), `view` is not called and nothing under it
-- | is looked at: what was drawn is kept.
-- |
-- | So it pays when two things hold:
-- |
-- |   * `view` is one function value across renders: a top-level
-- |     definition, not a lambda written at the call (which is a new
-- |     function every time);
-- |   * `model` is kept between renders when it has not changed, not
-- |     rebuilt as an equal copy.
-- |
-- | As a fold's template, `\item -> lazy itemView item`, it makes each
-- | unchanged item free. Folds inside a lazy tree are matched among
-- | themselves: a lazy tree is its own scope for fold names.
-- |
-- | `view` must depend on nothing but `model`. If it reads anything else
-- | that changes, the drawing goes stale and nothing will say so.
lazy :: forall a. (a -> Tree) -> a -> Tree
lazy function argument = MkLazy (SomeLazy (\k -> k { function, argument }))

-- | A function and its argument, the argument's type packed away.
newtype SomeLazy = SomeLazy (forall r. (forall a. { function :: a -> Tree, argument :: a } -> r) -> r)

runSomeLazy :: forall r. SomeLazy -> (forall a. { function :: a -> Tree, argument :: a } -> r) -> r
runSomeLazy (SomeLazy f) k = f k

-- | Make the tree.
runLazy :: SomeLazy -> Tree
runLazy someLazy = runSomeLazy someLazy \spec -> spec.function spec.argument

-- | The trees a tree stands for where it is put: a fragment's own, none
-- | for `Empty`, otherwise itself.
parts :: Tree -> Array Tree
parts = case _ of
  Empty -> []
  Fragment trees -> Array.concatMap parts trees
  tree -> [ tree ]

-- ============================================================================
-- Convenience Combinators
-- ============================================================================

-- | Simple iteration over an array (most common case)
-- |
-- | The datum type `a` is inferred from `items` and available in
-- | the template function. Use attr constructors that capture values:
-- |
-- | ```purescript
-- | forEach "circles" points _.id \pt ->
-- |   elem Circle
-- |     [ thunkedNum "cx" pt.x
-- |     , thunkedNum "cy" pt.y
-- |     , staticNum "r" 5.0
-- |     ] []
-- | ```
forEach
  :: forall a
   . String                    -- Name
  -> Array a                   -- Data
  -> (a -> String)             -- Key function
  -> (a -> Tree)               -- Template (datum captured in closures)
  -> Tree
forEach name items keyFn template = MkFold $ mkSomeFold
  { name
  , enumerate: FromArray items
  , keyFn
  , template
  , gup: Nothing
  }

-- | Iteration with GUP (enter/update/exit transitions)
forEachWithGUP
  :: forall a
   . String
  -> Array a
  -> (a -> String)
  -> (a -> Tree)
  -> GUPSpec
  -> Tree
forEachWithGUP name items keyFn template gupSpec = MkFold $ mkSomeFold
  { name
  , enumerate: FromArray items
  , keyFn
  , template
  , gup: Just gupSpec
  }

-- | Draw every node of a tree structure, as flat siblings in traversal
-- | order. The nesting of the data is not reproduced in the output: one
-- | flat keyed join is what lets a node keep its identity when the
-- | structure above it changes.
fromTree
  :: forall a
   . String
  -> a
  -> (a -> Array a)
  -> (a -> String)
  -> TraversalOrder
  -> Boolean
  -> (a -> Tree)
  -> Tree
fromTree name root children keyFn order includeInternal template = MkFold $ mkSomeFold
  { name
  , enumerate: FromTree { root, children, order, includeInternal }
  , keyFn
  , template
  , gup: Nothing
  }

-- ============================================================================
-- Finally Tagless Projection
-- ============================================================================

-- | Project a source structure into an array of target elements.
-- |
-- | The functional dependency `source -> target` ensures each source type
-- | has a canonical projection. Use newtypes for multiple projections from
-- | the same underlying type.
-- |
-- | This is "finally tagless" because:
-- | - The type class is open for extension - users can add new instances
-- | - Multiple projections from one source use newtypes to select
-- | - The story: "One Map, three views, one diagram"
class Project source target | source -> target where
  project :: source -> Array target

-- | Arrays project to their elements (identity projection)
instance projectArray :: Project (Array a) a where
  project = identity

-- ============================================================================
-- Map Projections (Multiple views of the same Map)
-- ============================================================================

-- | Project a Map to its keys
-- |
-- | Use when you want to iterate over just the keys:
-- | ```purescript
-- | forEachP "keys" (MapKeys myMap) show \key -> ...
-- | ```
newtype MapKeys k v = MapKeys (Map k v)

-- | Project a Map to its unique values
-- |
-- | Values are deduplicated - if multiple keys map to the same value,
-- | that value appears only once. This is the mathematical codomain.
newtype MapValues k v = MapValues (Map k v)

-- | Project a Map to its key-value entries
-- |
-- | Each entry is a `Tuple k v` representing one mapping.
newtype MapEntries k v = MapEntries (Map k v)

instance projectMapKeys :: Ord k => Project (MapKeys k v) k where
  project (MapKeys m) = Array.fromFoldable (Map.keys m)

instance projectMapValues :: (Ord k, Ord v) => Project (MapValues k v) v where
  project (MapValues m) = nub $ map snd $ Map.toUnfoldable m

instance projectMapEntries :: Ord k => Project (MapEntries k v) (Tuple k v) where
  project (MapEntries m) = Map.toUnfoldable m

-- | forEach with projection - iterates over any Projectable source
-- |
-- | The killer feature: one Map, three projections, one diagram.
-- |
-- | ```purescript
-- | mapDiagram :: Map k v -> Tree
-- | mapDiagram m =
-- |   elem SVG [...]
-- |     [ -- Domain nodes from keys
-- |       forEachP "keys" (MapKeys m) show \key -> keyNode key
-- |
-- |     -- Codomain nodes from values (auto-deduplicated)
-- |     , forEachP "values" (MapValues m) show \value -> valueNode value
-- |
-- |     -- Arrows from entries
-- |     , forEachP "arrows" (MapEntries m) (\(Tuple k _) -> show k) \(Tuple k v) ->
-- |         arrow (keyPos k) (valuePos v)
-- |     ]
-- | ```
forEachP
  :: forall source target
   . Project source target
  => String                    -- Name
  -> source                    -- Any Projectable source
  -> (target -> String)        -- Key function
  -> (target -> Tree)          -- Template
  -> Tree
forEachP name source keyFn template =
  forEach name (project source) keyFn template

-- ============================================================================
-- Behavior Combinators
-- ============================================================================

-- | Attach behaviors to an element
withBehaviors :: Array ThunkedBehavior -> Tree -> Tree
withBehaviors bs = case _ of
  Elem spec -> Elem spec { behaviors = spec.behaviors <> bs }
  MkFold someFold -> runSomeFold someFold \spec ->
    MkFold $ mkSomeFold spec
      { template = \datum -> withBehaviors bs (spec.template datum) }
  Fragment trees -> Fragment (map (withBehaviors bs) trees)
  MkLazy someLazy -> withBehaviors bs (runLazy someLazy)
  Empty -> Empty

-- ============================================================================
-- Attr Constructors
-- ============================================================================

-- | An attribute whose value is written in the tree.
staticStr :: String -> String -> Attr
staticStr name value = Attr Constant name value

-- | A numeric attribute whose value is written in the tree.
staticNum :: String -> Number -> Attr
staticNum name value = Attr Constant name (show value)

-- | An attribute whose value comes from the datum. Use inside templates:
-- | ```purescript
-- | \node -> elem Text [ thunkedStr "text-anchor" node.anchor ] []
-- | ```
-- | Nothing is deferred (the name is historical): the value is the one
-- | given. It differs from `staticStr` only in what the describing
-- | interpreters say of it (`cx(d)` where a constant is `cx`).
thunkedStr :: String -> String -> Attr
thunkedStr name value = Attr FromDatum name value

-- | A numeric attribute whose value comes from the datum:
-- | ```purescript
-- | \node -> elem Circle [ thunkedNum "cx" node.x, thunkedNum "cy" node.y ] []
-- | ```
thunkedNum :: String -> Number -> Attr
thunkedNum name value = Attr FromDatum name (show value)

-- ============================================================================
-- Behavior Constructors
-- ============================================================================

-- | Mouse enter handler (captures handler in closure)
-- |
-- | ```purescript
-- | \node -> withBehaviors [ onMouseEnter (callbacks.onHover node.path) ] $
-- |          elem Circle [...] []
-- | ```
onMouseEnter :: Effect Unit -> ThunkedBehavior
onMouseEnter handler = ThunkedMouseEnter (\_ -> handler)

-- | Mouse leave handler
onMouseLeave :: Effect Unit -> ThunkedBehavior
onMouseLeave handler = ThunkedMouseLeave (\_ -> handler)

-- | Click handler
onClick :: Effect Unit -> ThunkedBehavior
onClick handler = ThunkedClick (\_ -> handler)

-- | Click handler with modifier key detection
-- |
-- | Plain clicks (no modifier) invoke the first handler.
-- | Modifier clicks (Cmd/Ctrl/Shift) invoke the second handler.
-- |
-- | ```purescript
-- | \node -> withBehaviors
-- |   [ onClickWithModifier
-- |       (callbacks.onDrill node.id)      -- plain click
-- |       (callbacks.onFilter node.id)     -- modifier+click
-- |   ] $
-- |   elem Circle [...] []
-- | ```
onClickWithModifier :: Effect Unit -> Effect Unit -> ThunkedBehavior
onClickWithModifier plainHandler modifierHandler =
  ThunkedClickWithModifier (\_ -> plainHandler) (\_ -> modifierHandler)

-- | Drag behavior
onDrag :: DragConfig -> ThunkedBehavior
onDrag = ThunkedDrag

-- | Zoom behavior
onZoom :: ZoomConfig -> ThunkedBehavior
onZoom = ThunkedZoom

-- | Pointer down handler (fires on pointerdown, before click)
-- |
-- | Use for drag initiation where you need the event before mouseup.
-- | The handler captures datum values via closure.
-- |
-- | ```purescript
-- | \knob -> withBehaviors [ onPointerDown (callbacks.onDragStart knob.cc knob.val) ] $
-- |          elem Path [...] []
-- | ```
onPointerDown :: Effect Unit -> ThunkedBehavior
onPointerDown handler = ThunkedPointerDown (\_ -> handler)

-- | What to do when the user changes an `Input`'s value (a slider dragged, a
-- | field typed in): the handler is given the new value, as the element
-- | holds it, on every `input` event.
-- |
-- | ```purescript
-- | withBehaviors [ onInput \value -> for_ (Int.fromString value) moveTo ] $
-- |   elem Input [ attr "type" "range", attr "min" "0", attr "max" "99", attr "value" (show position) ] []
-- | ```
-- |
-- | The `value` attribute of the tree is where the control should be; a
-- | rerender puts it there, whatever the user last did to it.
onInput :: (String -> Effect Unit) -> ThunkedBehavior
onInput = ThunkedInput

-- | Coordinated highlighting behavior
-- |
-- | When this element is hovered, ALL elements with coordinated highlighting
-- | in the same group receive CSS classes based on their relationship:
-- | - `.highlight-primary` - the hovered element itself
-- | - `.highlight-related` - elements related to hovered
-- | - `.highlight-dimmed` - unrelated elements
-- |
-- | Use inside forEach templates to capture datum:
-- | ```purescript
-- | forEach "nodes" nodes _.id \node ->
-- |   withBehaviors
-- |     [ onCoordinatedHighlight
-- |         { identify: node.name
-- |         , classify: \hoveredId ->
-- |             if node.name == hoveredId then Primary
-- |             else if hoveredId `elem` node.connections then Related
-- |             else Dimmed
-- |         , group: Nothing  -- global coordination
-- |         , tooltip: Nothing  -- or Just { content: "...", showWhen: OnHover }
-- |         }
-- |     ] $
-- |   elem Circle [...] []
-- | ```
onCoordinatedHighlight
  :: { identify :: String
     , classify :: String -> HighlightClass
     , group :: Maybe String
     }
  -> ThunkedBehavior
onCoordinatedHighlight config = ThunkedCoordinatedHighlight
  { identify: \_ -> config.identify
  , classify: config.classify
  , group: config.group
  , tooltipContent: Nothing
  , tooltipTrigger: OnHover
  , tooltipBorderColor: Nothing
  }

-- | Coordinated highlight with tooltip support
-- |
-- | Same as `onCoordinatedHighlight` but with optional tooltip configuration.
-- | When tooltip is provided, it will show on hover (or based on showWhen trigger).
-- |
-- | ```purescript
-- | forEach "nodes" nodes _.id \node ->
-- |   withBehaviors
-- |     [ onCoordinatedHighlightWithTooltip
-- |         { identify: node.name
-- |         , classify: \hoveredId -> if node.name == hoveredId then Primary else Dimmed
-- |         , group: Nothing
-- |         , tooltip: Just { content: node.description, showWhen: OnHover }
-- |         }
-- |     ] $
-- |   elem Circle [...] []
-- | ```
onCoordinatedHighlightWithTooltip
  :: { identify :: String
     , classify :: String -> HighlightClass
     , group :: Maybe String
     , tooltip :: Maybe { content :: String, showWhen :: TooltipTrigger, borderColor :: Maybe String }
     }
  -> ThunkedBehavior
onCoordinatedHighlightWithTooltip config = ThunkedCoordinatedHighlight
  { identify: \_ -> config.identify
  , classify: config.classify
  , group: config.group
  , tooltipContent: (\t -> \_ -> t.content) <$> config.tooltip
  , tooltipTrigger: case config.tooltip of
      Just t -> t.showWhen
      Nothing -> OnHover
  , tooltipBorderColor: config.tooltip >>= _.borderColor
  }

-- | Full coordinated interaction behavior (supports brush, hover, focus, selection)
-- |
-- | Unlike `onCoordinatedHighlight` which only handles hover,
-- | this behavior responds to ALL interaction triggers including brush regions.
-- |
-- | ```purescript
-- | forEach "points" points _.id \pt ->
-- |   withBehaviors
-- |     [ onCoordinatedInteraction
-- |         { identify: pt.id
-- |         , respond: \trigger -> case trigger of
-- |             HoverTrigger id -> if pt.id == id then Primary else Dimmed
-- |             BrushTrigger box -> if pointInBox pt.pos box then Selected else Dimmed
-- |             ClearTrigger -> Neutral
-- |             _ -> Neutral
-- |         , position: Just pt.pos  -- For automatic brush hit-testing
-- |         , group: Nothing
-- |         }
-- |     ] $
-- |   elem Circle [...] []
-- | ```
onCoordinatedInteraction
  :: { identify :: String
     , respond :: InteractionTrigger -> InteractionState
     , position :: Maybe { x :: Number, y :: Number }
     , group :: Maybe String
     }
  -> ThunkedBehavior
onCoordinatedInteraction config = ThunkedCoordinatedInteraction
  { identify: \_ -> config.identify
  , respond: config.respond
  , position: (\pos -> \_ -> pos) <$> config.position  -- Thunk the position
  , group: config.group
  }

-- | Attach a brush overlay to an element
-- |
-- | When users brush (drag) on this element, a `BrushTrigger` is emitted
-- | to all elements registered with `onCoordinatedInteraction` in the same group.
-- |
-- | ```purescript
-- | elem Group [ staticStr "class" "brush-overlay" ] []
-- |   # withBehaviors
-- |       [ onBrush
-- |           { extent: { x0: 0.0, y0: 0.0, x1: 400.0, y1: 300.0 }
-- |           , group: Just "scatter-plot"
-- |           }
-- |       ]
-- | ```
onBrush
  :: { extent :: BoundingBox
     , group :: Maybe String
     }
  -> ThunkedBehavior
onBrush config = ThunkedBrush
  { extent: config.extent
  , group: config.group
  }
