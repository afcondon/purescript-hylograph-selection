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
- Removed: `Hylograph.Interaction.Pointer`, `Hylograph.Interaction.Brush`,
  `Hylograph.Classify`, the `Behavior datum` type, the coordinated registry,
  `transformCircles`, `setViewBox`, `removeElement`, `onTooltip`,
  `onTooltipHide`, `preserveTree` and the `Assembly` tree.
  `clearContainer` moves to `Hylograph.HATS.InterpreterTick`.

Libraries that take this one and need a release of their own to admit it:
hylograph-simulation (3.0.0), hylograph-simulation-halogen,
hylograph-isometric, hylograph-onion, hylograph-music, hylograph-components,
hylograph-layout-components, sigil-hats.
