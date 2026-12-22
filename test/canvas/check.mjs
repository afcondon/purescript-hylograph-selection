// The canvas backend, held to the DOM backend in a real browser.
//
//   spago build && node test/canvas/check.mjs
//
// One tree is drawn by both. The pictures are compared pixel by pixel, the
// key under the pointer is compared point by point, and a force layout run
// by the Rust kernel is drawn from the kernel's typed array of positions.
// Then the cost of a frame is measured at 1,000 to 100,000 points.
//
// KERNEL names the Rust kernel's module, the foreign file of
// purescript-hylograph-wasm-kernel (which carries the WebAssembly inside
// it). This library does not depend on that package; only this check does.
import { spawnSync } from 'node:child_process';
import { createRequire } from 'node:module';
import { readFileSync, mkdtempSync, existsSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const here = dirname(fileURLToPath(import.meta.url));
const films = process.env.PUPPETEER_MODULES || join(here, '../../../../hylograph-films/a-join-is-a-fold/node_modules');
const { default: puppeteer } = await import(pathToFileURL(createRequire(join(films, 'resolve-from-here.js')).resolve('puppeteer-core')));
const chrome = process.env.CHROME || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
const kernel = process.env.KERNEL || join(here, '../../../purescript-hylograph-wasm-kernel/src/Hylograph/Kernel/WASM.js');
if (!existsSync(kernel)) { console.error(`no kernel at ${kernel}: set KERNEL`); process.exit(1); }

const directory = mkdtempSync(join(tmpdir(), 'hats-canvas-'));
const bundle = (entry, out, ...more) => {
  const built = spawnSync('esbuild', [entry, '--bundle', '--format=iife', `--outfile=${out}`, '--log-level=warning', ...more], { encoding: 'utf8' });
  if (built.status !== 0) { console.error(built.stderr); process.exit(1); }
  return readFileSync(out, 'utf8');
};
const page_js = bundle(join(here, 'entry.js'), join(directory, 'bundle.js'));
const kernel_js = bundle(kernel, join(directory, 'kernel.js'), '--global-name=kernel');

const browser = await puppeteer.launch({ executablePath: chrome, headless: true });
let failed = 0;
try {
  const page = await browser.newPage();
  await page.setViewport({ width: 1700, height: 1300 });
  const errors = [];
  page.on('pageerror', (error) => errors.push(String(error)));
  await page.setContent('<!doctype html><html><body style="margin:0"></body></html>');
  await page.addScriptTag({ content: kernel_js });
  await page.addScriptTag({ content: page_js });
  const run = (name, ...args) => page.evaluate((scenario, parameters) => window.scenarios[scenario](...parameters), name, args);
  const check = (what, actual, ok) => {
    console.log(`${ok ? 'ok  ' : 'FAIL'} ${what}: ${JSON.stringify(actual)}`);
    if (!ok) failed++;
  };
  // Pictures agree when under half a percent of pixels differ (the two
  // rasterisers antialias edges differently) and something was painted.
  const alike = (comparison) => comparison.differing < 0.005 && comparison.painted > 0.01;

  let result = await run('samePicture', 60, 1);
  check('one tree, both backends: the pictures', result, alike(result));
  result = await run('samePicture', 600, 2);
  check('the same with 600 circles', result, alike(result));
  result = await run('samePictureAfterRedraw', 200);
  check('after three draws with different data', result, alike(result) && result.circles === result.elements);
  result = await run('sameScene', 60);
  check('what the canvas keeps as drawn is the scene the tree resolves to', result, result.same && result.length > 0);
  result = await run('samKeyUnderThePointer', 400, 5);
  check('the key under the pointer, at every point of a 5px grid', result, result.agree === result.points && result.onAnItem > 500 && result.lookedPerPick < result.circles / 4);
  result = await run('samePictureWhileMoving');
  check('enter, update and exit, ticked on both', result,
    result.enterMoving && alike(result.enterHalfWay) && alike(result.enterAtTheEnd) && !result.enterStillMoving
    && result.changeMoving && alike(result.changeHalfWay) && alike(result.changeAtTheEnd) && !result.changeStillMoving
    && result.changeCircles[0] === 2 && result.changeCircles[1] === 2);
  result = await run('forceLayoutFromATypedArray', 300, 120);
  check('a kernel force layout, drawn from its typed array', result,
    result.placed === 300 && result.arrayAgainstTree === 0 && alike(result.arrayAgainstDom)
    && result.inside > 20 && !result.picks.includes(null) && JSON.stringify(result.picks) === JSON.stringify(result.domPicks));

  console.log('\nframe cost, milliseconds (median): kernel tick, place from the array, paint');
  for (const [count, frames, forces] of [[1000, 60, 'manyBody'], [10000, 60, 'manyBody'], [100000, 30, 'manyBody'], [100000, 30, 'positionOnly']]) {
    const cost = await run('frameCost', count, frames, forces);
    console.log(`     ${forces} ${JSON.stringify(cost)}`);
  }
  if (errors.length) { console.log(`FAIL the page threw: ${errors.join(' | ')}`); failed++; }
} finally {
  await browser.close();
}
console.log(failed ? `${failed} failed` : 'all passed');
process.exit(failed ? 1 : 0);
