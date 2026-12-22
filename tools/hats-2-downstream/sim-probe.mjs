// The simulation library's drags and render helpers on elements that HATS drew
// (not on elements made by hand with __data__ set by the caller).
//   node sim-probe.mjs <simulation-lib checkout> <label> <forEach takes an element type: yes|no>
import { createServer } from 'node:http';
import { execFileSync } from 'node:child_process';
import { mkdtempSync, readFileSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';
const [lib, label, old] = process.argv.slice(2);
const out = (m) => JSON.stringify(join(lib, 'output', m));
const scratch = mkdtempSync(join(tmpdir(), 'sim-probe-'));
const forEach = old === 'yes' ? "(name, type, items, key, template) => HATS.forEach(name)(type)(items)(key)(template)" : "(name, type, items, key, template) => HATS.forEach(name)(items)(key)(template)";
writeFileSync(join(scratch, 'entry.js'), `
  import * as Sim from ${out('Hylograph.ForceEngine.Simulation/index.js')};
  import * as Render from ${out('Hylograph.ForceEngine.Render/index.js')};
  import * as HATS from ${out('Hylograph.HATS/index.js')};
  import * as Tick from ${out('Hylograph.HATS.InterpreterTick/index.js')};
  import * as Types from ${out('Hylograph.Internal.Element.Types/index.js')};
  const forEach = ${forEach};
  const nodes = [0, 1, 2, 3].map((id) => ({ id, x: 100 + id * 120, y: 150, vx: 0, vy: 0, fx: null, fy: null }));
  const sim = Sim.create({ alphaMin: 0.001, alphaDecay: 0.02, alphaTarget: 0, velocityRetention: 0.6 })();
  Sim.setNodes(nodes)(sim)();
  const circle = (n) => HATS.elem(Types.Circle.value)([HATS.staticNum('r')(12), HATS.staticNum('cx')(n.x), HATS.staticNum('cy')(n.y), HATS.staticStr('class')('n' + n.id)])([]);
  const pack = (n) => HATS.elem(Types.Group.value)([HATS.staticStr('class')('module-pack'), HATS.staticStr('transform')('translate(' + n.x + ',' + n.y + ')')])([HATS.elem(Types.Circle.value)([HATS.staticNum('r')(14)])([])]);
  const tree = HATS.elem(Types.SVG.value)([HATS.staticNum('width')(700), HATS.staticNum('height')(400)])([
    HATS.elem(Types.Group.value)([HATS.staticStr('id')('nodes')])([forEach('circles', Types.Circle.value, nodes.slice(0, 3), (n) => String(n.id), circle)]),
    HATS.elem(Types.Group.value)([HATS.staticStr('id')('packs')])([forEach('packs', Types.Group.value, nodes.slice(3), (n) => String(n.id), pack)]),
  ]);
  Tick.rerender('#holder')(tree)();
  const el = (s) => document.querySelector(s);
  window.nodes = nodes;
  window.onElement = [el('.n0'), el('.n1'), el('.module-pack')].map((e) => e && e.__data__ !== undefined);
  Sim.attachDrag([el('.n0')])(sim)();
  Sim.attachPinningDrag([el('.n1')])(sim)();
  Sim.attachGroupDrag([el('.module-pack')])('#nodes')(sim)();
  window.render = (which) => { try { nodes.forEach((n) => { n.x += 7; }); Render[which]('#' + (which === 'updateGroupPositions' ? 'packs' : 'nodes'))(); return 'ran'; } catch (e) { return 'threw: ' + e.message; } };
`);
execFileSync('esbuild', [join(scratch, 'entry.js'), '--bundle', '--format=iife', `--outfile=${join(scratch, 'probe.js')}`, '--log-level=warning']);
writeFileSync(join(scratch, 'index.html'), '<!DOCTYPE html><body style="margin:0"><div id="holder"></div><script src="probe.js"></script></body>');
const server = createServer((q, r) => { try { r.end(readFileSync(join(scratch, q.url === '/' ? 'index.html' : q.url))); } catch { r.writeHead(404); r.end(); } });
await new Promise((ok) => server.listen(0, '127.0.0.1', ok));
const mods = '/Users/andrew/work/afc-work/purescript-hylograph-libs/purescript-glassbox/film/node_modules';
const { default: puppeteer } = await import(pathToFileURL(mods + '/puppeteer-core/lib/esm/puppeteer/puppeteer-core.js'));
const browser = await puppeteer.launch({ executablePath: '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome', headless: 'new' });
const page = await browser.newPage();
const problems = []; page.on('pageerror', (e) => problems.push(e.message)); page.on('console', (m) => { if (m.type() === 'warning' || m.type() === 'error') problems.push(m.text()); });
await page.goto(`http://127.0.0.1:${server.address().port}/`);
await page.waitForSelector('.module-pack');
console.log(`${label}: __data__ on the circle, the second circle, the group: ${JSON.stringify(await page.evaluate(() => window.onElement))}`);
// A real pointer gesture on each: press, move 60 px right and 30 down, read the node, release.
const drag = async (selector, id) => {
  const box = await (await page.$(selector)).boundingBox();
  const x = box.x + box.width / 2, y = box.y + box.height / 2;
  await page.mouse.move(x, y); await page.mouse.down();
  for (let i = 1; i <= 6; i++) await page.mouse.move(x + i * 10, y + i * 5);
  const held = await page.evaluate((id) => ({ fx: window.nodes[id].fx, fy: window.nodes[id].fy }), id);
  await page.mouse.up();
  const after = await page.evaluate((id) => ({ fx: window.nodes[id].fx, fy: window.nodes[id].fy }), id);
  return `held ${JSON.stringify(held)}, after release ${JSON.stringify(after)}`;
};
console.log(`${label}: attachDrag on a HATS circle:        ${await drag('.n0', 0)}`);
console.log(`${label}: attachPinningDrag on a HATS circle: ${await drag('.n1', 1)}`);
console.log(`${label}: attachGroupDrag on a HATS group:    ${await drag('.module-pack', 3)}`);
for (const which of ['updateCirclePositions', 'updateGroupPositions']) console.log(`${label}: Render.${which}: ${await page.evaluate((w) => window.render(w), which)}; first circle cx ${await page.evaluate(() => document.querySelector('.n0').getAttribute('cx'))}, group ${await page.evaluate(() => document.querySelector('.module-pack').getAttribute('transform'))}`);
console.log(`${label}: page said: ${JSON.stringify([...new Set(problems)])}`);
await browser.close(); server.close();
