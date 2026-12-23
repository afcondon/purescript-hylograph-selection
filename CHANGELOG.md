# Changelog

## 2.0.0

A major version: the HATS tree, the interpreter and the document it writes
all change. `tools/hats-2-downstream/README.md` lists what a taker has to
do, and `tools/migrate-hats-2.py <directory>` rewrites most call sites.

- `Tree` is `Elem | MkFold | Fragment | MkLazy | Empty`.
- `forEach name items key template` takes no element type. A fold no longer
  wraps its items in a `g`.
- `siblings` and `<>` make a fragment, with no `g` around its trees.
- No element carries `__data__`; the datum is reached with `datumOf`.
- `GUPSpec` and `PhaseSpec` take no type parameter.
- `Attr` is one constructor, `Attr Provenance name value`, where it was
  `StaticAttr` and `ThunkedAttr`; `attrName` and `attrValue` read one.
  `Enumeration` has no `WithContext`.
- Removed: `Hylograph.Interaction.Pointer`, `Hylograph.Interaction.Brush`,
  `Hylograph.Classify`, the `Behavior datum` type, the coordinated registry,
  `transformCircles`, `setViewBox`, `removeElement`, `onTooltip`,
  `onTooltipHide`, `preserveTree` and the `Assembly` tree.
  `clearContainer` moves to `Hylograph.HATS.InterpreterTick`.

Changes that no compile error announces (look for `HATS:` in the console):

- Items of one fold need distinct keys. 0.8 drew every item whatever its
  key; 2.0 draws the first item of each key and warns. This is the one
  change that can lose marks without failing.
- Two folds of one name under one parent are matched in order (0.8 also went
  by element kind). If one comes or goes the other takes its items. Give
  each its own name; 2.0 warns.
- An attribute written on a drawn element from outside is not put back by
  the next draw.
- A staggered update counts only the items that stay, not the leaving ones.
- A container the page has emptied itself is drawn into afresh.

Libraries that take this one and need a release of their own to admit it:
hylograph-simulation (3.0.0), hylograph-simulation-halogen,
hylograph-isometric, hylograph-onion, hylograph-music, hylograph-components,
hylograph-layout-components, sigil-hats.
