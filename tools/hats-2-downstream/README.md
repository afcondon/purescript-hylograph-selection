# What hylograph-selection 2.0 obliges downstream

Found by building `purescript-hylograph-demos` (21 demos) against this
branch on 2026-12-22, in a scratch clone with a path pin. The patches here
are what made every demo bundle and pass its own browser check. They are
records of the changes, not finished releases.

## Published libraries that need a release

| Library | Why it does not compile against 2.0 | Patch |
|---|---|---|
| hylograph-simulation 2.0.3 | imports `Hylograph.Interaction.Pointer` (removed); its drags and `ForceEngine.Render` read `__data__` off elements. See below: this one is a major version | `hylograph-simulation-2.0.3.patch`, `hylograph-simulation-2.0.3-browser-check.patch` |
| hylograph-isometric 0.1.1 | `forEach` no longer takes an element type | `hylograph-isometric-0.1.1.patch` |
| hylograph-onion 0.1.0 | the same | `hylograph-onion-0.1.0.patch` |
| hylograph-music 0.4.2 | matches `Attr` and `Enumeration` constructors that are gone; needs cases for `Fragment` and `MkLazy` | `hylograph-music-0.4.2.patch` |

All four also declare `hylograph-selection <0.9.0` and need a range that
admits 2.0.0. In the isometric patch `inPaintersOrder` keeps its
element-type argument and ignores it; the release should drop the argument.

hylograph-components, hylograph-layout-components, sigil-hats and
hylograph-simulation-halogen 0.6.1 compile against 2.0 unchanged (their
ranges still need widening).

hylograph-flow-render 0.8.0 and hylograph-flow-tables 0.1.0 also take
hylograph-selection (found by the survey on the MBP). They were not
checked, by decision (2026-12-22): they are new work, not near a first
release, and can follow later.

### hylograph-simulation becomes 3.0.0

Against 2.0, as published: `attachDrag` works on elements HATS drew and no
longer on elements made by hand; `attachPinningDrag` and `attachGroupDrag`
are the reverse (and do nothing, silently, on HATS-drawn elements);
`ForceEngine.Render.update*` throws. `sim-probe.mjs` shows each case.

The patch (decided 2026-12-22):

- The three drags take `Array (Grip node)`, each an element with the way to
  find its node (`grip element node` where nodes are the same objects
  throughout). Nothing is read off an element. The node is asked for at
  every pointer event, because the WASM engine replaces its node objects
  as it runs.
- `ForceEngine.Render` keeps only `GroupId`. `updateCirclePositions` and
  its relatives are gone; `Hylograph.Simulation.HATS.tickUpdate` does the
  same by `data-id`, or rerender.
- The library's `test/browser-check.mjs` observed the demo through
  `__data__`; the second patch ports it to `data-hats-key` and `cx`/`cy`.
  Ported, it passes 27 of 27 against 2.0, on both engines.

`Grip` and `grip` are re-exported from `ForceEngine.Simulation` beside
the drags.

With this, hylograph-selection need not keep `attachSimulationDrag` in
`Hylograph.HATS.Drag` for the simulation library's sake.

## Minard

`minard.patch` is the whole change to Minard (frontend and site-explorer,
at `timeline` 53ed42d): the migration script's rewrites and nothing by
hand, 15 files. `minard-walk.mjs` and `minard-probe.mjs` operate its UI
with real pointer and key events (hover, click through package, module and
declaration, browser back, keys, toolbar buttons, coordinated highlight in
ten views, wheel zoom and drag-pan in the namespace tree) and print a
digest per step. Run against a 0.8.0 build and a 2.0 build of the same
commit over copies of one database, the outputs are the same line for line
(160 steps and 30 probes).

## Les Misérables

The classic force-directed graph as a page on 2.0, written to test drag,
which Minard does not have. It takes the simulation library, so it lives in
that repository (`examples/lesmis`, with `lesmis-check.mjs`), not here: a
package under this repository would join its workspace and break its build.

## Call sites

`tools/migrate-hats-2.py <directory>` rewrites calls of `forEach`,
`forEachP`, `forEachWithGUP` and `fromTree` to the 2.0 signatures (`--check`
to list without writing). It does not touch a `fold { ... }` record. In the
demos it changed 26 files. By hand after it:

- `import Hylograph.Transform (clearContainer)` becomes
  `import Hylograph.HATS.InterpreterTick (clearContainer)`. 0.8 already
  exports it from there, so this edit can be made before moving.
- A `fold { ... }` record loses its `elementType` field.
- Code that takes a `Tree` apart: `StaticAttr name value` and
  `ThunkedAttr name thunk` are now `Attr Provenance name value` (read one
  with `attrName` and `attrValue`), and `Enumeration` has no `WithContext`.
- A copy of `Hylograph.Interpreter.MetaHATS` or of the demo's `TreePretty`
  needs the `Fragment` and `MkLazy` cases; take them from this repository.
- Anything that used the `Behavior datum` type, `Hylograph.Classify`,
  `Hylograph.Interaction.Brush` or the coordinated registry
  (`registerCoordinated`, `emitTrigger`) has no replacement: behaviours are
  made in `Hylograph.HATS` and capture their datum.
- Removed with no replacement, each confirmed absent from 2.0's sources:
  `transformCircles`, `setViewBox`, `removeElement`; `attachPointerDrag`,
  `pointerPosition`; `onTooltip`, `onTooltipHide`; `preserveTree` and the
  `Assembly` tree. `attachSimpleDrag` is no longer exported (the
  interpreter keeps it for `onDrag`). `scrollToElement` is still exported
  from `Hylograph.Behavior`; only its `Internal.Behavior.FFI` path is gone.
- `GUPSpec` and `PhaseSpec` no longer take a type parameter; an annotation
  `PhaseSpec a` becomes `PhaseSpec`.

`hylograph-demos.patch` is the whole change to the demos' sources.

## What changes in the document

- A fold no longer wraps its items in a `g`. An item whose template is not
  one element gets one wrapper of its own.
- `siblings` and `<>` make a fragment: their trees are put in order where
  the fragment is, with no `g` around them. Nested fragments are one
  fragment.
- No element carries `__data__`.

Styles or code that select by nesting depth, or read `__data__`, will notice.

## What changes without a compile error

The build does not tell you about any of these. Open the page and look for
`HATS:` in the console.

- **Items of one fold need distinct keys.** 0.8 drew every item whatever its
  key; 2.0 draws the first item of each key and warns. This is the one
  change that can lose marks. Keys made from a path of names are the usual
  cause (a module `X.purs` beside a directory `X/` gives two items one path).
- **Give each fold under one parent its own name.** 0.8 also went by element
  kind, and `siblings` and `<>` used to separate them with a `g`; neither
  does now. Two folds of one name are matched in order, so if one comes or
  goes the other takes its items: the picture is right, but identity, and so
  any transition, is lost. 2.0 warns.
- **An attribute written on a drawn element from outside is not put back.**
  2.0 compares a tree with the tree it drew last, not with the document, so
  an attribute the tree has not changed is not written again. Code that
  relied on the next draw to undo its own writes has to undo them itself, or
  put the attribute in the tree.
- **A staggered update counts only the items that stay.** 0.8 counted the
  leaving items too when it worked out each kept item's delay, so an update
  that staggers while other items leave moves at other times.
- **A container emptied by hand.** 2.0 remembers what it drew in a
  container. If the page empties it (`innerHTML = ''`, `replaceChildren()`)
  the next draw starts afresh, as it does after `clearContainer`. A page
  that removes only some of what was drawn confuses it: use
  `clearContainer`.

## Testing note

Safari runs a page served over plain HTTP from a host name without its JIT
(about twenty times slower script); `localhost` and HTTPS are unaffected.
Compare builds in Safari over HTTPS or a forwarded `localhost` port.
