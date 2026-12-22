// Les Misérables on 2.0: zoom, pan, drag, pin, unpin, hover, with real pointer events.
import { pathToFileURL } from 'node:url';
const url = process.argv[2];
const mods = '/Users/andrew/work/afc-work/purescript-hylograph-libs/purescript-glassbox/film/node_modules';
const { default: puppeteer } = await import(pathToFileURL(mods + '/puppeteer-core/lib/esm/puppeteer/puppeteer-core.js'));
const browser = await puppeteer.launch({ executablePath: '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome', headless: 'new', defaultViewport: { width: 1400, height: 1000 } });
const page = await browser.newPage();
const said = []; page.on('pageerror', (e) => said.push('error: ' + e.message)); page.on('console', (m) => { if (m.type() === 'error' || m.type() === 'warning') said.push(m.text()); });
const sleep = (ms) => new Promise((ok) => setTimeout(ok, ms));
let failed = 0; const check = (ok, what) => { console.log((ok ? 'ok     ' : 'FAILED ') + what); if (!ok) failed++; };
await page.goto(url); await page.waitForSelector('circle.character'); const began = Date.now();
const centres = () => page.evaluate(() => Array.from(document.querySelectorAll('circle.character'), (c) => { const b = c.getBoundingClientRect(); return [b.left + b.width / 2, b.top + b.height / 2]; }));
const state = () => page.evaluate(() => ({ circles: document.querySelectorAll('circle.character').length, lines: document.querySelectorAll('line.meeting').length, pinned: Array.from(document.querySelectorAll('circle.character'), (c, i) => c.classList.contains('pinned') ? i : -1).filter((i) => i >= 0), zoom: document.querySelector('.zoom-group').getAttribute('transform') || '', over: document.querySelector('.over').textContent.trim(), pins: document.querySelector('.pins').textContent }));
const far = (a, b) => Math.hypot(a[0] - b[0], a[1] - b[1]);
let c0 = await centres(); for (;;) { await sleep(1000); const next = await centres(); const moved = Math.max(...c0.map((c, i) => far(c, next[i]))); c0 = next; if (moved < 0.05 || Date.now() - began > 40000) break; }
console.log(`       (at rest ${((Date.now() - began) / 1000).toFixed(0)} s after the first draw)`);
const s0 = await state();
check(s0.circles === 77 && s0.lines === 254, `drawn: ${s0.circles} characters, ${s0.lines} meetings`);
await sleep(1500); const c1 = await centres();
const drift = Math.max(...c0.map((c, i) => far(c, c1[i])));
check(drift < 1, `the layout has come to rest (largest movement in 1.5 s: ${drift.toFixed(2)} px)`);
const spread = Math.max(...c1.map((c) => c[0])) - Math.min(...c1.map((c) => c[0]));
check(spread > 300, `and is spread out (${spread.toFixed(0)} px wide)`);
// hover
const pick = 11; await page.mouse.move(c1[pick][0], c1[pick][1]); await sleep(300);
check((await state()).over.length > 1, `hover names the character: "${(await state()).over}"`);
// drag: follows the pointer, pinned after release, others move
await page.mouse.down(); for (let i = 1; i <= 10; i++) { await page.mouse.move(c1[pick][0] + 15 * i, c1[pick][1] - 9 * i); await sleep(30); }
await sleep(200); const held = (await centres())[pick];
check(far(held, [c1[pick][0] + 150, c1[pick][1] - 90]) < 3, `drag: the character is under the pointer while held (${far(held, [c1[pick][0] + 150, c1[pick][1] - 90]).toFixed(2)} px off)`);
await page.mouse.up(); await sleep(4000);
const c2 = await centres(); const s2 = await state();
check(far(c2[pick], held) < 1.5, `pin: 4 s after release it is still where it was dropped (${far(c2[pick], held).toFixed(2)} px)`);
check(s2.pinned.length === 1 && s2.pinned[0] === pick && s2.pins === '1 pinned', `pin: it alone is marked pinned, and the readout says "${s2.pins}"`);
const others = c2.filter((c, i) => i !== pick && far(c, c1[i]) > 2).length;
check(others > 5, `the rest rearranged round it (${others} others moved)`);
// zoom, then drag another while zoomed: must still track the pointer
await page.mouse.move(700, 620); for (let i = 0; i < 3; i++) { await page.mouse.wheel({ deltaY: -120 }); await sleep(150); } await sleep(500);
const s3 = await state(); check(/scale\(1\.[0-9]/.test(s3.zoom) || /scale\([2-9]/.test(s3.zoom), `wheel zooms: ${s3.zoom}`);
const c3 = await centres();
// pan by dragging the background (a point far from every circle)
const box = await (await page.$('svg.drawing')).boundingBox(); const empty = [box.x + 12, box.y + box.height - 12]; await page.mouse.move(empty[0], empty[1]); await page.mouse.down(); for (let i = 1; i <= 6; i++) { await page.mouse.move(empty[0] + 10 * i, empty[1] + 5 * i); await sleep(30); } await page.mouse.up(); await sleep(400);
const c4 = await centres(); const shift = [c4[0][0] - c3[0][0], c4[0][1] - c3[0][1]];
check(Math.abs(shift[0] - 60) < 3 && Math.abs(shift[1] - 30) < 3, `dragging the background pans everything (first character moved ${shift[0].toFixed(1)}, ${shift[1].toFixed(1)} for 60, 30)`);
check((await state()).pinned.length === 1, 'panning pinned nothing');
const visible = c4.map((c, i) => [c, i]).filter(([c, i]) => i !== pick && c[0] > 100 && c[0] < 1100 && c[1] > 320 && c[1] < 800);
const [from, second] = visible[Math.floor(visible.length / 2)];
await page.mouse.move(from[0], from[1]); await page.mouse.down(); for (let i = 1; i <= 10; i++) { await page.mouse.move(from[0] - 12 * i, from[1] + 8 * i); await sleep(30); }
await sleep(200); const held2 = (await centres())[second];
check(far(held2, [from[0] - 120, from[1] + 80]) < 3, `drag while zoomed: under the pointer (${far(held2, [from[0] - 120, from[1] + 80]).toFixed(2)} px off)`);
const zoomDuring = (await state()).zoom; await page.mouse.up(); await sleep(2500);
check(zoomDuring === (await state()).zoom && (await state()).zoom === s3.zoom.replace(/translate\([^)]*\)/, (await state()).zoom.match(/translate\([^)]*\)/)[0]), 'dragging a character did not pan or zoom the drawing');
check((await state()).pinned.length === 2, `two pinned now: ${(await state()).pins}`);
// click a pinned one without moving: unpinned, and it leaves
const before = (await centres())[second]; await page.mouse.move(before[0], before[1]); await page.mouse.down(); await page.mouse.up(); await sleep(3000);
const s5 = await state(); const after = (await centres())[second];
check(s5.pinned.length === 1 && s5.pinned[0] === pick, `clicking a pinned character lets it go (${s5.pins})`);
check(far(after, before) > 2, `and it moves off (${far(after, before).toFixed(1)} px)`);
check(said.length === 0, `the page reported nothing ${JSON.stringify(said.slice(0, 3))}`);
await page.screenshot({ path: '/Users/andrew/work/hylograph-2-trial/shots/lesmis.png' });
console.log(failed ? `\n${failed} FAILED` : '\nall checks passed');
await Promise.race([browser.close(), sleep(4000)]); process.exit(failed ? 1 : 0);
