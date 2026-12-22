# What hylograph-selection 2.0 obliges downstream

Found by building `purescript-hylograph-demos` (21 demos) against this
branch on 2026-12-22, in a scratch clone with a path pin. The patches here
are what made every demo bundle and pass its own browser check. They are
records of the changes, not finished releases.

## Published libraries that need a release

| Library | Why it does not compile against 2.0 | Patch |
|---|---|---|
| hylograph-simulation 2.0.3 | imports `Hylograph.Interaction.Pointer` (removed); `attachSimulationDrag` is now in `Hylograph.HATS.Drag` | `hylograph-simulation-2.0.3.patch` |
| hylograph-isometric 0.1.1 | `forEach` no longer takes an element type | `hylograph-isometric-0.1.1.patch` |
| hylograph-onion 0.1.0 | the same | `hylograph-onion-0.1.0.patch` |
| hylograph-music 0.4.2 | matches `Attr` and `Enumeration` constructors that are gone; needs cases for `Fragment` and `MkLazy` | `hylograph-music-0.4.2.patch` |

All four also declare `hylograph-selection <0.9.0` and need a range that
admits 2.0.0. In the isometric patch `inPaintersOrder` keeps its
element-type argument and ignores it; the release should drop the argument.

hylograph-components, hylograph-layout-components and sigil-hats compile
against 2.0 unchanged (their ranges still need widening).

## Call sites

`tools/migrate-hats-2.py <directory>` rewrites `forEach`, `fold` and their
relatives to the 2.0 signatures (`--check` to list without writing). In the
demos it changed 26 files. By hand after it:

- `import Hylograph.Transform (clearContainer)` becomes
  `import Hylograph.HATS.InterpreterTick (clearContainer)`.
- A copy of `Hylograph.Interpreter.MetaHATS` or of the demo's `TreePretty`
  needs the `Fragment` and `MkLazy` cases; take them from this repository.
- Anything that used the `Behavior datum` type, `Hylograph.Classify`,
  `Hylograph.Interaction.Brush` or the coordinated registry
  (`registerCoordinated`, `emitTrigger`) has no replacement: behaviours are
  made in `Hylograph.HATS` and capture their datum.

`hylograph-demos.patch` is the whole change to the demos' sources.

## What changes in the document

- A fold no longer wraps its items in a `g`. An item whose template is not
  one element gets one wrapper of its own.
- `siblings` no longer flattens nested siblings into one group.
- No element carries `__data__`.

Styles or code that select by nesting depth, or read `__data__`, will notice.

## Testing note

Safari runs a page served over plain HTTP from a host name without its JIT
(about twenty times slower script); `localhost` and HTTPS are unaffected.
Compare builds in Safari over HTTPS or a forwarded `localhost` port.
