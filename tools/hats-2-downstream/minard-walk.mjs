// Operate Minard's UI with real pointer and key events (CDP Input.* through
// puppeteer's page.mouse / page.keyboard) and print one digest line per step.
// Run on each build and diff the two outputs.
//   node minard-walk.mjs <frontend port> <api port>
import { pathToFileURL } from 'node:url';
import { createHash } from 'node:crypto';
const [front, api] = process.argv.slice(2);
const mods = '/Users/andrew/work/afc-work/purescript-hylograph-libs/purescript-glassbox/film/node_modules';
const { default: puppeteer } = await import(pathToFileURL(mods + '/puppeteer-core/lib/esm/puppeteer/puppeteer-core.js'));
const browser = await puppeteer.launch({ executablePath: '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome', headless: 'new', defaultViewport: { width: 1600, height: 1000 } });
const sleep = (ms) => new Promise((ok) => setTimeout(ok, ms));
const short = (s) => createHash('sha1').update(s).digest('hex').slice(0, 8);
let page, said;
const open = async (hash) => {
  if (page) await page.close();
  page = await browser.newPage(); said = [];
  page.on('pageerror', (e) => said.push('error: ' + e.message.slice(0, 140)));
  page.on('console', (m) => { if ((m.type() === 'error' || m.type() === 'warning') && !m.text().includes('404')) said.push(m.text().slice(0, 140)); });
  await page.goto(`http://localhost:${front}/?api=${api}#/${hash}`);
  await sleep(8000);
  console.log(`\n## ${hash}`);
};
// What the page shows now, leaving out positions (the force layouts are not seeded).
const digest = async (step) => {
  const d = await page.evaluate(() => {
    const classes = {}; let faded = 0, hidden = 0;
    document.querySelectorAll('svg *').forEach((e) => {
      const c = e.tagName + '.' + (e.getAttribute('class') || ''); classes[c] = (classes[c] || 0) + 1;
      const o = e.getAttribute('opacity') ?? e.style.opacity; if (o !== '' && o != null && Number(o) < 1) faded++;
      if (e.getAttribute('display') === 'none' || e.style.display === 'none' || e.getAttribute('visibility') === 'hidden') hidden++;
    });
    const fills = {}; document.querySelectorAll('svg rect, svg circle').forEach((e) => { const f = (e.getAttribute('fill') || '') + '/' + (e.getAttribute('stroke') || ''); fills[f] = (fills[f] || 0) + 1; });
    const words = Array.from(document.querySelectorAll('body *')).filter((e) => !e.closest('svg') && e.children.length === 0 && e.textContent.trim() && e.getClientRects().length).map((e) => e.textContent.trim()).join('|');
    const svgWords = Array.from(document.querySelectorAll('svg text'), (e) => e.textContent.trim()).sort().join('|');
    const view = Array.from(document.querySelectorAll('svg'), (s) => s.getAttribute('viewBox') || '').join(';');
    return { hash: decodeURIComponent(location.hash), elements: document.querySelectorAll('svg *').length, classes: Object.entries(classes).sort().map(([c, n]) => n + c).join(','), fills: Object.entries(fills).sort().map(([c, n]) => n + c).join(','), faded, hidden, words, svgWords, view, html: document.querySelectorAll('body *').length };
  });
  console.log(`${step.padEnd(46)} ${d.hash.slice(0, 60).padEnd(34)} el ${String(d.elements).padStart(5)} html ${String(d.html).padStart(5)} faded ${String(d.faded).padStart(4)} hidden ${String(d.hidden).padStart(4)} classes ${short(d.classes)} fills ${short(d.fills)} words ${short(d.words)} svgtext ${short(d.svgWords)} view ${short(d.view)} | ${d.words.split('|').slice(-3).join(' / ').slice(0, 110)}`);
  if (said.length) { console.log('   page said: ' + JSON.stringify([...new Set(said)].slice(0, 4))); said.length = 0; }
};
// Centre of the nth element matching a selector (optionally one whose text contains `text`), scrolled into view.
const centre = async (selector, pick = 0) => page.evaluate((selector, pick) => {
  const all = Array.from(document.querySelectorAll(selector));
  const el = typeof pick === 'number' ? all[pick] : all.find((e) => e.textContent.trim() === pick) || all.find((e) => e.textContent.includes(pick));
  if (!el) return null;
  el.scrollIntoView({ block: 'center', inline: 'center' });
  const box = el.getBoundingClientRect();
  return { x: box.left + box.width / 2, y: box.top + box.height / 2, of: all.length };
}, selector, pick);
const hover = async (step, selector, pick = 0, offset = [0, 0]) => { const c = await centre(selector, pick); if (!c) { console.log(`${step}: NOTHING MATCHES ${selector} ${pick}`); return false; } await page.mouse.move(c.x + offset[0] - 3, c.y + offset[1] - 3); await page.mouse.move(c.x + offset[0], c.y + offset[1]); await sleep(700); await digest(step); return true; };
const click = async (step, selector, pick = 0, offset = [0, 0], wait = 3500) => { const c = await centre(selector, pick); if (!c) { console.log(`${step}: NOTHING MATCHES ${selector} ${pick}`); return false; } await page.mouse.move(c.x + offset[0], c.y + offset[1]); await page.mouse.down(); await page.mouse.up(); await sleep(wait); await digest(step); return true; };
const away = async (step) => { await page.mouse.move(800, 52); await sleep(700); await digest(step); };
const key = async (step, k) => { await page.keyboard.press(k); await sleep(1500); await digest(step); };
const where = (selector, pick = 0) => page.evaluate((selector, pick) => { const el = document.querySelectorAll(selector)[pick]; if (!el) return null; const b = el.getBoundingClientRect(); return [Math.round(b.left + b.width / 2), Math.round(b.top + b.height / 2)]; }, selector, pick);

// ---- Galaxy treemap: hover, keys, click through to a package, a module, a declaration
await open('GalaxyTreemap'); await digest('loaded');
await hover('hover package halogen', 'g.treemap-package', 'halogen');
await hover('hover package prelude', 'g.treemap-package', 'prelude');
await hover('hover package minard-frontend', 'g.treemap-package', 'minard-frontend', [200, 250]);
await away('pointer away');
await key('key R (reach)', 'r'); await key('key R again', 'r');
await key('key O (source)', 'o'); await key('key O again', 'o');
await click('button Reach', 'button', 'Reach (R)'); await click('button Reach again', 'button', 'Reach (R)');
await hover('hover a module circle', 'circle.module-circle', 400);
await click('click package halogen', 'g.treemap-package', 'halogen', [0, -60]);
await digest('settled'); 
await page.goBack(); await sleep(3000); await digest('browser back');
await click('click package minard-frontend', 'g.treemap-package', 'minard-frontend', [200, 250]);
const showing = async () => { const t = await page.evaluate(() => { const c = {}; document.querySelectorAll('svg *').forEach((e) => { const k = e.tagName + '.' + (e.getAttribute('class') || ''); c[k] = (c[k] || 0) + 1; }); return Object.entries(c).sort((a, b) => b[1] - a[1] || (a[0] < b[0] ? -1 : 1)).slice(0, 14).map(([k, n]) => n + ' ' + k).join(', ') + ' || buttons: ' + Array.from(document.querySelectorAll('button')).filter((b) => b.getClientRects().length).map((b) => b.textContent.trim()).join(' ; '); }); console.log('   now showing: ' + t.slice(0, 900)); };
// Press on an element, move the pointer, let go; say whether the element followed.
const drag = async (step, selector, pick, by) => {
  const c = await centre(selector, pick); if (!c) { console.log(`${step}: NOTHING MATCHES ${selector}`); return; }
  const index = typeof pick === 'number' ? pick : 0;
  const before = await where(selector, index);
  await page.mouse.move(c.x, c.y); await page.mouse.down();
  for (let i = 1; i <= 10; i++) { await page.mouse.move(c.x + by[0] * i / 10, c.y + by[1] * i / 10); await sleep(30); }
  const held = await where(selector, index);
  await page.mouse.up(); await sleep(2500);
  const after = await where(selector, index);
  const near = (p, q, r) => Math.hypot(p[0] - q[0], p[1] - q[1]) <= r;
  console.log(`${step.padEnd(46)} while held the element is ${near(held, [before[0] + by[0], before[1] + by[1]], 12) ? 'under the pointer' : near(held, before, 12) ? 'WHERE IT WAS' : 'elsewhere (' + (held[0] - before[0]) + ', ' + (held[1] - before[1]) + ')'}; 2.5 s after release it has ${near(after, held, 3) ? 'stayed' : 'moved on'}`);
  await digest(step + ' (after)');
};
const wheel = async (step, at, deltaY) => {
  const read = () => page.evaluate(() => Array.from(document.querySelectorAll('svg, svg > g'), (e) => (e.getAttribute('viewBox') || '') + (e.getAttribute('transform') || '')).join(';'));
  const before = await read();
  await page.mouse.move(at[0], at[1]); for (let i = 0; i < 4; i++) { await page.mouse.wheel({ deltaY: deltaY / 4 }); await sleep(120); }
  await sleep(800);
  console.log(`${step.padEnd(46)} view or top-level transform ${before === await read() ? 'unchanged' : 'changed'}`);
  await digest(step + ' (after)');
};
await showing();
await hover('hover module 5', 'g.treemap-module-enriched', 5);
await hover('hover module 20', 'g.treemap-module-enriched', 20);
await hover('hover a declaration circle', 'circle.declaration-outer', 40);
await away('pointer away');
await click('click a declaration circle', 'circle.declaration-outer', 40); await showing();
await page.goBack(); await sleep(3000); await digest('browser back');
await click('click module 20', 'rect.module-rect', 20, [0, 0]); await showing();
await hover('hover first svg circle', 'svg circle', 3);
await click('click first svg circle', 'svg circle', 3); await showing();

for (const view of ['matrix', 'chord']) {
  await open(`PkgTreemap(minard-frontend)?view=${view}`); await digest('loaded'); await showing();
  await hover('hover a cell or arc', 'svg rect, svg path', 30);
  await hover('hover another', 'svg rect, svg path', 90);
  await click('click it', 'svg rect, svg path', 90); await away('pointer away');
}

await open('SolarSwarm'); await digest('loaded');
await hover('hover package bubble 1', 'g.package-bubble', 1);
await hover('hover a module circle', 'circle.module-circle', 30);
await away('pointer away');
await drag('drag package bubble 1', 'g.package-bubble', 1, [160, -120]);
await drag('drag package bubble 3', 'g.package-bubble', 3, [-200, 150]);
await wheel('wheel in over the background', [800, 300], -600);
await wheel('wheel out', [800, 300], 600);
await key('key G (git)', 'g'); await key('key G again', 'g');
await click('click a module circle', 'circle.module-circle', 30); await showing();
await page.goBack(); await sleep(3000); await digest('browser back');
await click('click package bubble 1', 'g.package-bubble', 1, [0, 0]); await showing();

await open('GalaxyBeeswarm'); await digest('loaded'); await showing();
await hover('hover node 10', 'svg circle, svg rect', 10); await hover('hover node 60', 'svg circle, svg rect', 60);
await drag('drag node 60', 'svg circle, svg rect', 60, [120, 80]);
await wheel('wheel in', [800, 500], -600);
for (const b of ['All', 'Project', 'Deps', 'Transitive']) await click(`button ${b}`, 'button', b);
await click('click node 60', 'svg circle, svg rect', 60); await showing();

await open('ProjectAnatomy'); await digest('loaded');
await hover('hover anatomy circle 10', 'circle.anatomy-circle', 10); await hover('hover anatomy circle 70', 'circle.anatomy-circle', 70);
await drag('drag anatomy circle 70', 'circle.anatomy-circle', 70, [100, -90]);
await away('pointer away');
await click('button 885 Modules', 'button', '885 Modules'); await showing();
await hover('hover circle 100', 'svg circle', 100); await click('click circle 100', 'svg circle', 100); await showing();
await open('ProjectAnatomy'); await click('click anatomy circle 10', 'circle.anatomy-circle', 10); await showing();
await hover('hover circle 20', 'svg circle', 20); await click('click circle 20', 'svg circle', 20); await showing();

await open('NamespaceTree'); await digest('loaded');
await hover('hover node 10', 'svg circle', 10); await click('click node 10', 'svg circle', 10); await showing();
await hover('hover node 40', 'svg circle', 40); await click('click node 40', 'svg circle', 40); await showing();

await open('TypeClassGrid'); await digest('loaded');
await hover('hover class 10', 'svg > g g', 10); await hover('hover class 200', 'svg circle', 30);
await click('click class circle 30', 'svg circle', 30); await showing();

await open('PackageReport'); await digest('loaded');
await hover('hover a module square', 'svg rect', 200); await hover('hover a module dot', 'svg circle', 300);
await click('click a module dot', 'svg circle', 300); await showing();

await open('AnnotationReport'); await digest('loaded');
await hover('hover a cell', 'svg rect', 3000); await click('click a cell', 'svg rect', 3000); await showing();

await open('ModuleOverview(minard-frontend,CE2.Scene)'); await digest('loaded'); await showing();
await hover('hover circle 5', 'svg circle', 5); await click('click circle 5', 'svg circle', 5); await showing();
await browser.close();
