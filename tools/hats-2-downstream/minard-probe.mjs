// Coordinated highlight and zoom in Minard, with real pointer events.
//   node minard-probe.mjs <frontend port> <api port>
import { pathToFileURL } from 'node:url';
const [front, api] = process.argv.slice(2);
const mods = '/Users/andrew/work/afc-work/purescript-hylograph-libs/purescript-glassbox/film/node_modules';
const { default: puppeteer } = await import(pathToFileURL(mods + '/puppeteer-core/lib/esm/puppeteer/puppeteer-core.js'));
const browser = await puppeteer.launch({ executablePath: '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome', headless: 'new', defaultViewport: { width: 1600, height: 1000 } });
const sleep = (ms) => new Promise((ok) => setTimeout(ok, ms));
const open = async (hash) => { const page = await browser.newPage(); await page.goto(`http://localhost:${front}/?api=${api}#/${hash}`); await sleep(9000); return page; };
// Every element's look, leaving out where it is.
const look = (page) => page.evaluate(() => Array.from(document.querySelectorAll('svg *'), (e) => Array.from(e.attributes).filter((a) => !['transform', 'cx', 'cy', 'x', 'y', 'x1', 'x2', 'y1', 'y2', 'd'].includes(a.name)).map((a) => a.name + '=' + a.value).join(' ')));
const marked = (page) => page.evaluate(() => { const c = {}; document.querySelectorAll('svg *').forEach((e) => (e.getAttribute('class') || '').split(/\s+/).filter((k) => /highlight|dim|related|primary|hover|active|selected/.test(k)).forEach((k) => { c[k] = (c[k] || 0) + 1; })); return Object.entries(c).sort().map(([k, n]) => n + ' ' + k).join(', ') || 'none'; });
const changed = (a, b) => a.length !== b.length ? `element count ${a.length} -> ${b.length}` : String(a.filter((x, i) => x !== b[i]).length);
for (const [hash, selector, picks] of [
  ['GalaxyTreemap', 'g.treemap-package', [3, 40, 90]], ['GalaxyBeeswarm', 'svg g g', [5, 40, 100]], ['SolarSwarm', 'g.package-bubble', [0, 2, 4]], ['SolarSwarm', 'circle.module-circle', [5, 60]],
  ['ProjectAnatomy', 'g.anatomy-package-group', [5, 50, 110]], ['PkgTreemap(minard-frontend)', 'g.treemap-module-enriched', [2, 30, 70]], ['PkgTreemap(halogen)', 'circle.declaration-outer', [3, 60]],
  ['PkgModuleBeeswarm(minard-frontend)', 'svg circle', [5, 40]], ['TypeClassGrid', 'svg g g', [20, 300]], ['NamespaceTree', 'svg g g', [10, 60]] ]) {
  const page = await open(hash);
  const rest = await look(page);
  for (const pick of picks) {
    const c = await page.evaluate((selector, pick) => { const el = document.querySelectorAll(selector)[pick]; if (!el) return null; el.scrollIntoView({ block: 'center' }); const b = el.getBoundingClientRect(); return { x: b.left + b.width / 2, y: b.top + b.height / 2, n: document.querySelectorAll(selector).length }; }, selector, pick);
    if (!c) { console.log(`${hash.padEnd(36)} ${selector} [${pick}]: no such element`); continue; }
    await page.mouse.move(c.x - 2, c.y - 2); await page.mouse.move(c.x, c.y); await sleep(700);
    const over = await look(page); const marks = await marked(page);
    await page.mouse.move(800, 52); await sleep(700);
    console.log(`${hash.padEnd(36)} hover ${selector} [${pick} of ${c.n}]: ${changed(rest, over)} elements change look (${marks}); after leaving, ${changed(rest, await look(page))} still differ`);
  }
  await page.close();
}
// Zoom: the namespace tree is the one view that uses HATS onZoom.
const page = await open('NamespaceTree');
const transforms = () => page.evaluate(() => Array.from(document.querySelectorAll('svg > g, svg > g > g'), (e) => e.getAttribute('transform') || '').filter(Boolean).slice(0, 2).join(' ; '));
console.log(`NamespaceTree zoom: at rest      ${await transforms()}`);
await page.mouse.move(800, 500); for (let i = 0; i < 4; i++) { await page.mouse.wheel({ deltaY: -120 }); await sleep(150); } await sleep(600);
console.log(`NamespaceTree zoom: wheel in     ${await transforms()}`);
await page.mouse.move(700, 600); await page.mouse.down(); for (let i = 1; i <= 8; i++) { await page.mouse.move(700 + i * 20, 600 - i * 10); await sleep(30); } await page.mouse.up(); await sleep(600);
console.log(`NamespaceTree zoom: drag to pan  ${await transforms()}`);
await page.mouse.move(800, 500); for (let i = 0; i < 8; i++) { await page.mouse.wheel({ deltaY: 120 }); await sleep(150); } await sleep(600);
console.log(`NamespaceTree zoom: wheel out    ${await transforms()}`);
await page.mouse.click(800, 500, { count: 2 }); await sleep(900);
console.log(`NamespaceTree zoom: double click ${await transforms()}`);
await page.close();
const done = browser.close(); await Promise.race([done, sleep(5000)]); process.exit(0);
