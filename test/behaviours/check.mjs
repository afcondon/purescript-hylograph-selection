// Behaviours across rerenders, in a real browser.
//
//   spago build && node test/behaviours/check.mjs
//
// HATS redraws by handing the interpreter a new tree for the same container.
// An element that is kept must end up with exactly the behaviours the new
// tree gives it: one listener however many times it has been drawn, calling
// the handler from the latest tree. This renders trees repeatedly and counts.
import { spawnSync } from 'node:child_process';
import { createRequire } from 'node:module';
import { readFileSync, mkdtempSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
// puppeteer-core is not a dependency of this library; it is borrowed from a
// checkout that has it. PUPPETEER_MODULES names that node_modules directory.
const films = process.env.PUPPETEER_MODULES || join(here, '../../../../hylograph-films/a-join-is-a-fold/node_modules');
// Resolved as a package from there, so its internal layout does not matter.
const { default: puppeteer } = await import(pathToFileURL(createRequire(join(films, 'resolve-from-here.js')).resolve('puppeteer-core')));
const chrome = process.env.CHROME || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';

const out = join(mkdtempSync(join(tmpdir(), 'hats-behaviours-')), 'bundle.js');
const built = spawnSync('esbuild', [join(here, 'entry.js'), '--bundle', '--format=iife', `--outfile=${out}`, '--log-level=warning'], { encoding: 'utf8' });
if (built.status !== 0) { console.error(built.stderr); process.exit(1); }

const browser = await puppeteer.launch({ executablePath: chrome, headless: true });
let failed = 0;
try {
  const page = await browser.newPage();
  const errors = [];
  page.on('pageerror', (error) => errors.push(String(error)));
  await page.setContent('<!doctype html><html><body><div id="root"></div></body></html>');
  await page.addScriptTag({ content: readFileSync(out, 'utf8') });
  const run = (name, ...args) => page.evaluate((scenario, parameters) => window.scenarios[scenario](...parameters), name, args);
  const expect = (what, actual, expected) => {
    const ok = JSON.stringify(actual) === JSON.stringify(expected);
    console.log(`${ok ? 'ok  ' : 'FAIL'} ${what}: ${JSON.stringify(actual)}${ok ? '' : ` (expected ${JSON.stringify(expected)})`}`);
    if (!ok) failed++;
  };

  for (const renders of [1, 2, 10]) {
    expect(`static element drawn ${renders}x, clicked once: handler calls`, await run('staticClicksPerClick', renders), 1);
  }
  expect('static element drawn 10x: mouseenter and pointerdown calls per event', await run('staticOtherEventsPerEvent', 10), { enter: 1, down: 1 });
  expect('static element redrawn with a new handler: the click sees', await run('staticHandlerSees'), ['second']);
  expect('static element redrawn without its handler: calls', await run('staticHandlerRemoved'), 0);
  expect('keyed item kept while its datum changes: the click sees', await run('keyedHandlerSees', 2), ['second']);
  expect('keyed item drawn 10x: the click sees', await run('keyedHandlerSees', 10), ['second']);
  expect('coordinated highlight drawn once: who is asked', await run('highlightAfterRerenders', 1), ['first asked about first-item', 'first-item asked about first-item']);
  expect('coordinated highlight drawn 5x: who is asked', await run('highlightAfterRerenders', 5), ['second asked about second-item', 'second-item asked about second-item']);
  expect('a slider drawn 5x, dragged to 70, set to 25 by a redraw, dragged to 40', await run('slider', 5), { heard: ['70', '40'], afterDrag: '70', afterRender: '25' });
  expect('kept elements are the same DOM elements', await run('elementsAreKept'), true);
  expect('redrawn with fewer children: the children', await run('fewerChildren'), [['a', 'b', 'c'], ['a'], ['a', 'b'], []]);
  expect('redrawn with fewer children beside a fold: outer, then inner', await run('fewerChildrenBesideAFold'),
    [['item-x', 'item-y', 'inner', 'after'], ['item-x', 'item-y', 'inner'], ['a']]);
  expect('a circle redrawn as a line; a div redrawn as a span', await run('tagChanged'), [
    [['svg', [], [['line', ['x2=10.0'], '']]]],
    [['div', ['id=outer'], [['span', ['id=a'], '']]]],
  ]);
  expect('an element redrawn as another kind: its children, its place and its handler go', await run('tagChangedDropsTheOld'),
    { drawn: [['div', ['id=outer'], [['span', ['id=a'], '']]]], oldInDocument: false, clicks: 0 });
  expect('an attribute (and a text) the next tree does not name', await run('attributeRemoved'), [
    [['svg', [], [['line', ['x2=1.0'], '']]]],
    [['svg', [], [['text', [], '']]]],
  ]);
  expect('an attribute a join item\'s next template does not name', await run('attributeRemovedFromAJoinItem'),
    [['svg', [], [['circle', ['data-hats-fold=dots', 'data-hats-key=a', 'r=3.0'], '']]]]);
  expect('an attribute set by other code survives a redraw', await run('foreignAttributeKept'),
    [['svg', [], [['circle', ['data-elsewhere=yes', 'r=6.0'], '']]]]);
  expect('a static element where a join was, then the join again', await run('staticElementWhereAJoinWas'), [
    [['svg', [], [['circle', ['r=9.0'], '']]]],
    [['svg', [], [['circle', ['data-hats-fold=dots', 'data-hats-key=a', 'r=1.0'], ''], ['circle', ['data-hats-fold=dots', 'data-hats-key=b', 'r=1.0'], '']]]],
  ]);
  const dot = (attributes) => ['circle', ['data-hats-fold=dots', 'data-hats-key=a', ...attributes].sort(), ''];
  expect('a join update with a transition gives an item a numeric attribute it lacked: at once, then at the end', await run('updateGivesANewNumericAttribute'), [
    [['svg', [], [dot(['cx=10.0', 'r=2.0'])]]],
    [['svg', [], [dot(['cx=10.0', 'r=4.0'])]]],
  ]);
  expect('a join update from a value that is not a number', await run('updateFromAnUnparseableValue'), [['svg', [], [dot(['cx=10.0'])]]]);
  expect('a join update still animates a number: half way, at the end', await run('updateStillAnimates'), ['3.0', '4.0']);
  expect('a join update sets a numeric label at once, never counting through fractions', await run('updateANumericLabel'), ['6', '6']);
  expect('a join update phase with no transition', await run('updateWithoutATransition'), [['svg', [], [dot(['fill=blue', 'r=4.0'])]]]);
  expect('a join enter phase that starts from a colour, at the end', await run('enterFromAColour'), [['svg', [], [dot(['fill=red', 'r=5.0'])]]]);
  expect('a join enter phase with no transition', await run('enterWithoutATransition'), [['svg', [], [dot(['fill=red', 'r=5.0'])]]]);
  expect('a join exit phase to a numeric attribute the item lacked', await run('exitToANewNumericAttribute'), { cx: '10.0', left: [['svg', [], '']] });
  // Units. A number with a unit keeps its unit through a transition; two
  // values in different units (or a unit and a bare number other than 0)
  // are not interpolated: the target is set at once.
  expect('update from 10% to 50%: at once, half way, at the end', await run('updateBetween', '10%', '50%'), ['10%', '30.0%', '50.0%']);
  expect('update from 10px to 30px', await run('updateBetween', '10px', '30px'), ['10px', '20.0px', '30.0px']);
  expect('update from 1em to 3EM (units are not case-sensitive): the target\'s unit', await run('updateBetween', '1em', '3EM'), ['1em', '2.0EM', '3.0EM']);
  expect('update from 10px to 50%: set at once', await run('updateBetween', '10px', '50%'), ['50%', '50%', '50%']);
  expect('update from 10 to 50%: set at once', await run('updateBetween', '10', '50%'), ['50%', '50%', '50%']);
  expect('update from 10% to 50: set at once', await run('updateBetween', '10%', '50'), ['50', '50', '50']);
  expect('update from 0 to 50%: 0 is 0 in any unit', await run('updateBetween', '0', '50%'), ['0', '25.0%', '50.0%']);
  expect('enter from 0% to 50%', await run('enterBetween', '0%', '50%'), ['0%', '25.0%', '50.0%']);
  expect('enter from 0px to 50%: set at once', await run('enterBetween', '0px', '50%'), ['50%', '50%', '50%']);
  expect('exit from 10% to 50%: half way', await run('exitBetween', '10%', '50%'), '30.0%');
  // What counts as a number: the whole value, a number and at most a known
  // unit, with space only around it.
  expect('update from 12abc to 20abc: not a number, set at once', await run('updateBetween', '12abc', '20abc'), ['20abc', '20abc', '20abc']);
  expect('update from 1e1 to 3e1: exponents are numbers', await run('updateBetween', '1e1', '3e1'), ['1e1', '20.0', '30.0']);
  expect('update from " 10 " to "30": space around a number', await run('updateBetween', ' 10 ', '30'), [' 10 ', '20.0', '30.0']);
  expect('update from "" to 30: set at once', await run('updateBetween', '', '30'), ['30', '30', '30']);
  expect('update from 1 0 to 30: set at once', await run('updateBetween', '1 0', '30'), ['30', '30', '30']);
  expect('update from 10 to Infinity: set at once', await run('updateBetween', '10', 'Infinity'), ['Infinity', 'Infinity', 'Infinity']);
  // An attribute only the enter phase names is gone when the enter is over.
  const entering = (attributes) => [['svg', [], [dot(attributes)]]];
  expect('an enter-only attribute: at once, half way, at the end', await run('enterOnlyAttribute', 100),
    [entering(['opacity=0.0', 'r=0.0']), entering(['opacity=0.0', 'r=2.0']), entering(['r=4.0'])]);
  expect('an enter-only attribute, the phase without a transition', await run('enterOnlyAttribute', null),
    [entering(['r=4.0']), entering(['r=4.0']), entering(['r=4.0'])]);
  expect('an enter-only attribute where nothing moves', await run('enterOnlyAttributeNothingMoves'),
    [entering(['fill=red']), entering(['fill=red'])]);
  expect('an enter-only attribute the next template names: kept after the enter, removed by the draw after', await run('enterOnlyAttributeThenNamed'),
    [entering(['opacity=0.5', 'r=4.0']), entering(['r=4.0'])]);
  expect('an enter-only attribute, redrawn mid-enter without it', await run('enterOnlyAttributeThenRedrawn'),
    [entering(['r=4.0']), entering(['r=4.0'])]);
  // Hylograph 2.0, phase 1: a fold inside a fold's item is joined, not rebuilt.
  expect('a fold inside a fold item, redrawn with a removed, b kept, c added', await run('nestedJoin'), {
    atOnce: { groupKept: true, staticChildKept: true, keptIsTheSameNode: true, keptRadius: '4.0', removedStillExiting: true, addedStartsAt: '0.0', order: ['a', 'b', 'c'] },
    halfWay: { removed: '2.0', added: '2.0' },
    atTheEnd: ['b r=4.0', 'c r=4.0'],
    removedGone: true,
  });
  expect('an element inside a kept fold item, drawn 2x: the click sees', await run('nestedHandlerSees', 2), { seen: ['second'], sameNode: true });
  expect('an element inside a kept fold item, drawn 10x: the click sees', await run('nestedHandlerSees', 10), { seen: ['second'], sameNode: true });
  expect('an unchanged tree of nested folds drawn again: DOM mutations', await run('unchangedTreeWrites'), { atRender: [], afterTicks: 0, moving: false });
  expect('a fold of 10,000 items updated: key function calls per item', await run('keyCallsPerItemOnUpdate', 10000), { perItem: 1, drawn: 10000 });
  expect('a template whose root is a fold, and one whose root is two trees appended', await run('templateRootIsNotAnElement'), {
    first: ['r1-x', 'r1-y', 'r2-z', 'p-left', 'p-right'],
    second: ['r1-y', 'r1-w', 'p-left', 'p-right'],
    keptIsTheSameNode: true,
  });
  // Hylograph 2.0, phase 2.
  const mark = (tag) => [['svg', [], [[tag, ['data-hats-fold=marks', 'data-hats-key=a', 'x=1.0'], '']]]];
  expect('a kept item whose template now gives a rect where it gave a circle', await run('itemKindChanges'), [mark('rect'), mark('rect')]);
  expect('two folds of one name under one parent, drawn twice, then apart: warnings', await run('sharedFoldNameWarnings'), [true]);
  // Hylograph 2.0, phase 3: what was drawn is kept by the interpreter, not read from the document.
  expect('an update interrupted half-way: the new one starts from there, whatever the document says', await run('interruptedUpdate'),
    { halfWay: '3.0', afterInterrupt: '6.5', oldOneTicked: '6.5', atTheEnd: '10.0' });
  expect('a key that returns during its exit, the exit then ticked to its end', await run('keyReturnsDuringExit'),
    { whileLeaving: '2.0', sameElement: true, stillThere: true, r: '4.0' });
  expect('an exit that has ended is forgotten', await run('exitEndsAndIsForgotten'), { drawn: ['b'], moving: false });
  expect('the first draw into a container that held an element and a text', await run('firstDrawIntoAFullContainer'), ['text', 'outer']);
  expect('clearContainer, then the same tree', await run('clearedThenDrawn'), [['id=item-a', 'id=item-b']]);
  expect('a container emptied by hand, then the same tree', await run('emptiedByHandThenDrawn'), [['id=item-a', 'id=item-b']]);
  // Hylograph 2.0, `lazy`.
  expect('a lazy subtree: its function is called once while its model is the same value, again when it is not', await run('lazySubtree'),
    { sameModel: { calls: 1, r: '3.0', kept: true }, newModel: { calls: 2, labels: ['a', 'c'], kept: true } });
  expect('1,000 lazy fold items: drawn; drawn again; one datum replaced, one removed, one added', await run('lazyItems', 1000), {
    afterFirst: 1000, afterSame: 1000, afterOneChangedOneNew: 1002,
    tag: 'circle', parentTag: 'svg', kept: true, cx: '700.0',
    drawn: 1000, firstKeys: ['new', 'k0', 'k1'], lastKey: 'k998',
  });
  expect('a lazy item that leaves and returns', await run('lazyItemReturns'), { whileLeaving: '2.0', r: '4.0', drawn: 2 });
  // Hylograph 2.0: no datum on the element.
  expect('a simulation drag on an item whose datum was replaced by a redraw', await run('simulationDrag'),
    { pinnedAtStart: [20, 20], whileDragging: ['number', 'number', true], released: [null, null], firstUntouched: [null, null], reheated: true, onTheElement: false });
  if (errors.length) { console.log(`FAIL the page threw: ${errors.join(' | ')}`); failed++; }
} finally {
  await browser.close();
}
console.log(failed ? `${failed} failed` : 'all passed');
process.exit(failed ? 1 : 0);
