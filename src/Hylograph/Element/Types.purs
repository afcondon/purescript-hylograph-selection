-- | Element types and rendering contexts — the vocabulary of what can be
-- | drawn.
-- |
-- | `ElementType` is needed by every `elem` call, so this is public API and
-- | not an implementation detail. `Hylograph.HATS` re-exports it, which
-- | means the common case needs no import from here at all.
-- |
-- | Formerly `Hylograph.Internal.Element.Types`, which remains as a
-- | deprecated re-export shim.
module Hylograph.Element.Types
  ( ElementType(..)
  , RenderContext(..)
  , elementContext
  ) where

import Prelude

import Data.Generic.Rep (class Generic)
import Data.Show.Generic (genericShow)

-- | Output context for rendering
-- | Determines which namespace to use when creating elements
data RenderContext
  = SVGContext -- SVG namespace (for graphics)
  | HTMLContext -- HTML namespace (for DOM elements)

derive instance Eq RenderContext
derive instance Ord RenderContext
derive instance Generic RenderContext _
instance Show RenderContext where
  show = genericShow

-- | Element types organized by rendering context
-- |
-- | This ADT makes the distinction between SVG and HTML elements explicit,
-- | allowing the type system to guide proper namespace handling.
data ElementType
  -- SVG elements (require SVG namespace)
  = Circle
  | Rect
  | Path
  | Line
  | Polygon
  | Text
  | TSpan        -- SVG <tspan>: a run of words inside a <text>, set where the run before it ends
  | Group
  | SVG
  | Defs
  | LinearGradient
  | RadialGradient
  | Stop
  | PatternFill  -- SVG pattern element for fills (used in fast/slow visual treatment)
  | Title        -- SVG <title> element (native tooltip on hover)
  -- HTML elements (use default namespace)
  | Div
  | Span
  | Table
  | Tr
  | Td
  | Th
  | Tbody
  | Thead
  -- Semantic HTML elements
  | Code      -- <code> inline code
  | Var       -- <var> variable (mathematical/programming)
  | Dfn       -- <dfn> term being defined
  | Dl        -- <dl> definition list
  | Dt        -- <dt> definition term
  | Dd        -- <dd> definition description
  | Ol        -- <ol> ordered list
  | Ul        -- <ul> unordered list
  | Li        -- <li> list item
  | Small     -- <small> side comment / fine print
  | Em        -- <em> emphasis
  | Strong    -- <strong> strong importance
  | Anchor    -- <a> hyperlink
  | P         -- <p> paragraph
  | Pre       -- <pre> preformatted text
  | Section   -- <section> thematic grouping
  | Mark      -- <mark> highlighted text
  | Abbr      -- <abbr> abbreviation (title attr for tooltip)
  -- Interactive HTML elements
  | Button    -- <button> something to press (focusable, and pressed from the keyboard)
  | Input     -- <input> a field, checkbox, radio button or slider (the `type` attribute says which)
  | Label     -- <label> the caption of an input

derive instance Eq ElementType
derive instance Ord ElementType
derive instance Generic ElementType _
instance Show ElementType where
  show = genericShow

-- | Determine which rendering context an element belongs to
elementContext :: ElementType -> RenderContext
elementContext Circle = SVGContext
elementContext Rect = SVGContext
elementContext Path = SVGContext
elementContext Line = SVGContext
elementContext Polygon = SVGContext
elementContext Text = SVGContext
elementContext TSpan = SVGContext
elementContext Group = SVGContext
elementContext SVG = SVGContext
elementContext Defs = SVGContext
elementContext LinearGradient = SVGContext
elementContext RadialGradient = SVGContext
elementContext Stop = SVGContext
elementContext PatternFill = SVGContext
elementContext Title = SVGContext
elementContext Div = HTMLContext
elementContext Span = HTMLContext
elementContext Table = HTMLContext
elementContext Tr = HTMLContext
elementContext Td = HTMLContext
elementContext Th = HTMLContext
elementContext Tbody = HTMLContext
elementContext Thead = HTMLContext
elementContext Code = HTMLContext
elementContext Var = HTMLContext
elementContext Dfn = HTMLContext
elementContext Dl = HTMLContext
elementContext Dt = HTMLContext
elementContext Dd = HTMLContext
elementContext Ol = HTMLContext
elementContext Ul = HTMLContext
elementContext Li = HTMLContext
elementContext Small = HTMLContext
elementContext Em = HTMLContext
elementContext Strong = HTMLContext
elementContext Anchor = HTMLContext
elementContext P = HTMLContext
elementContext Pre = HTMLContext
elementContext Section = HTMLContext
elementContext Mark = HTMLContext
elementContext Abbr = HTMLContext
elementContext Button = HTMLContext
elementContext Input = HTMLContext
elementContext Label = HTMLContext
