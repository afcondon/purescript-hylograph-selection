// The scheme interpreters beside their hand-written twins: time.
//
//   spago build && node test/schemes/measure.mjs
//
// One static tree of 19,531 elements (five children each, seven levels) for
// English and Mermaid, which do not run templates; and a join of 10,000
// items, each a group of a circle and a text, for resolve. Median of 15
// runs after 5 to warm up, in milliseconds.
import * as HATS from '../../output/Hylograph.HATS/index.js';
import * as Element from '../../output/Hylograph.Element.Types/index.js';
import * as English from '../../output/Hylograph.Interpreter.English/index.js';
import * as Mermaid from '../../output/Hylograph.Interpreter.Mermaid/index.js';
import * as Scene from '../../output/Hylograph.HATS.Scene/index.js';
import * as Schemes from '../../output/Hylograph.HATS.Schemes/index.js';

const Group = Element.Group.value, Circle = Element.Circle.value, Text = Element.Text.value, Svg = Element.SVG.value;
const deep = (levels) => HATS.elem(Group)([HATS.staticStr('class')('level'), HATS.staticNum('opacity')(1)])(
  levels === 0 ? [] : Array.from({ length: 5 }, () => deep(levels - 1)));
const items = Array.from({ length: 10000 }, (_, i) => ({ key: `k${i}`, x: i % 100, y: Math.floor(i / 100) }));
const join = HATS.elem(Svg)([])([
  HATS.forEach('items')(items)((item) => item.key)((item) =>
    HATS.elem(Group)([HATS.staticStr('transform')(`translate(${item.x},${item.y})`)])([
      HATS.elem(Circle)([HATS.staticNum('r')(3), HATS.staticStr('fill')('steelblue')])([]),
      HATS.elem(Text)([HATS.staticStr('textContent')(item.key)])([]),
    ])),
]);

const median = (run) => {
  for (let i = 0; i < 5; i++) run();
  const times = [];
  for (let i = 0; i < 15; i++) { const before = performance.now(); run(); times.push(performance.now() - before); }
  return times.sort((a, b) => a - b)[7];
};
const row = (what, byHand, byScheme) => {
  const a = median(byHand), b = median(byScheme);
  console.log(`${what.padEnd(46)} by hand ${a.toFixed(2).padStart(8)}   scheme ${b.toFixed(2).padStart(8)}   ×${(b / a).toFixed(2)}`);
};
const tree = deep(6);
const svg = Element.SVGContext.value;
if (English.runEnglish(tree) !== Schemes.runEnglish(tree)) throw new Error('English differs');
if (Mermaid.runMermaidTree(tree)() !== Schemes.runMermaid(tree)) throw new Error('Mermaid differs');
row('English, 19,531 elements (cata to a function)', () => English.runEnglish(tree), () => Schemes.runEnglish(tree));
row('Mermaid, 19,531 elements (zygo)', () => Mermaid.runMermaidTree(tree)(), () => Schemes.runMermaid(tree));
row('resolve, 10,000 items (cata to a function)', () => Scene.resolve(svg)(join), () => Schemes.resolve(svg)(join));
