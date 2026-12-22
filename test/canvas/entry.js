// The canvas backend beside the DOM backend, in a real browser. Bundled by
// check.mjs. Each scenario returns plain data for check.mjs to judge.
import * as HATS from '../../output/Hylograph.HATS/index.js';
import * as Tick from '../../output/Hylograph.HATS.InterpreterTick/index.js';
import * as Canvas from '../../output/Hylograph.HATS.Canvas/index.js';
import * as Scene from '../../output/Hylograph.HATS.Scene/index.js';
import * as Element from '../../output/Hylograph.Element.Types/index.js';
import * as Maybe from '../../output/Data.Maybe/index.js';
import * as Transitions from '../../output/Hylograph.HATS.Transitions/index.js';
import * as TransitionTypes from '../../output/Hylograph.Transition.Types/index.js';

const Svg = Element.SVG.value, Group = Element.Group.value, Circle = Element.Circle.value;
const Rect = Element.Rect.value, Line = Element.Line.value, Path = Element.Path.value;
const str = (name, value) => HATS.staticStr(name)(value);
const num = (name, value) => HATS.staticNum(name)(value);
const el = (kind, attrs, children = []) => HATS.elem(kind)(attrs)(children);

const WIDTH = 400, HEIGHT = 300;
const fresh = () => {
  document.body.innerHTML =
    `<div id="root" style="position:absolute;left:0;top:0;width:${WIDTH}px;height:${HEIGHT}px"></div>` +
    `<canvas id="canvas" width="${WIDTH}" height="${HEIGHT}" style="position:absolute;left:0;top:${HEIGHT + 20}px"></canvas>`;
  return Canvas.attach('#canvas')();
};
const sized = (children) => el(Svg, [num('width', WIDTH), num('height', HEIGHT)], children);

// A seeded generator, so both backends and every run see the same data.
const seeded = (seed) => () => {
  seed = (seed + 0x6D2B79F5) | 0;
  let t = Math.imul(seed ^ (seed >>> 15), 1 | seed);
  t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
  return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
};
const palette = ['#4e79a7', '#f28e2b', '#e15759', '#76b7b2', '#59a14f', '#edc948'];

// The pixels the DOM backend drew: its SVG, rasterised by the browser.
const svgPixels = async () => {
  const svg = document.querySelector('#root svg');
  const text = new XMLSerializer().serializeToString(svg);
  const image = new Image();
  await new Promise((resolve, reject) => {
    image.onload = resolve;
    image.onerror = reject;
    image.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(text);
  });
  const scratch = document.createElement('canvas');
  scratch.width = WIDTH; scratch.height = HEIGHT;
  const context = scratch.getContext('2d');
  context.drawImage(image, 0, 0);
  return context.getImageData(0, 0, WIDTH, HEIGHT).data;
};
const canvasPixels = () => document.getElementById('canvas').getContext('2d').getImageData(0, 0, WIDTH, HEIGHT).data;

// How far apart two pictures are: the share of pixels where any channel
// differs by more than 32 of 255 (edges are antialiased differently), and
// the share that is painted at all in the first.
const compare = (a, b) => {
  let differing = 0, painted = 0;
  for (let i = 0; i < a.length; i += 4) {
    if (a[i + 3] > 0) painted++;
    if (Math.abs(a[i] - b[i]) > 32 || Math.abs(a[i + 1] - b[i + 1]) > 32 || Math.abs(a[i + 2] - b[i + 2]) > 32 || Math.abs(a[i + 3] - b[i + 3]) > 32) differing++;
  }
  const pixels = a.length / 4;
  return { differing: differing / pixels, painted: painted / pixels };
};

// A picture with every kind of mark the canvas draws, groups moved and
// scaled, inherited fill, and a join of overlapping circles.
const picture = (count, seed, radius = 9) => {
  const random = seeded(seed);
  const items = Array.from({ length: count }, (_, i) => ({
    key: `n${i}`, x: 20 + random() * (WIDTH - 40), y: 20 + random() * (HEIGHT - 40), r: radius * (0.5 + random()), fill: palette[i % palette.length],
  }));
  return sized([
    el(Rect, [num('x', 10), num('y', 10), num('width', WIDTH - 20), num('height', HEIGHT - 20), str('fill', '#f4f4f4'), str('stroke', '#888'), num('stroke-width', 2)]),
    el(Group, [str('transform', 'translate(40, 30) scale(1.5)'), str('fill', '#b07aa1')], [
      el(Rect, [num('x', 0), num('y', 0), num('width', 60), num('height', 24)]),
      el(Line, [num('x1', 0), num('y1', 40), num('x2', 120), num('y2', 70), str('stroke', '#333'), num('stroke-width', 3)]),
      el(Path, [str('d', 'M 80 0 L 130 10 L 100 34 Z'), str('fill', '#9c755f')]),
    ]),
    el(Group, [str('transform', 'translate(0,0)')], [
      HATS.forEach('nodes')(items)((item) => item.key)((item) =>
        el(Circle, [num('cx', item.x), num('cy', item.y), num('r', item.r), str('fill', item.fill), str('stroke', '#222'), num('stroke-width', 1)])),
    ]),
  ]);
};

const over = (milliseconds) => new Maybe.Just({ duration: milliseconds, delay: Maybe.Nothing.value, staggerDelay: Maybe.Nothing.value, easing: new Maybe.Just(TransitionTypes.Linear.value) });
const phase = (attrs, milliseconds) => new Maybe.Just({ attrs, transition: over(milliseconds) });
const moving = (keys) => sized([
  HATS.forEachWithGUP('dots')(keys)((key) => key.key)((key) =>
    el(Circle, [num('cx', key.x), num('cy', 150), num('r', 30), str('fill', '#4e79a7')]))({
    enter: phase([num('r', 0)], 400),
    update: phase([], 400),
    exit: phase([num('r', 0)], 400),
  }),
]);

// What the DOM backend says is under a point of its SVG.
const domKeyAt = (x, y) => {
  const hit = document.elementFromPoint(x, y);
  const item = hit && hit.closest('[data-hats-key]');
  return item ? item.getAttribute('data-hats-key') : null;
};

let kernelModule = null;
const loadKernel = () => new Promise((resolve, reject) => {
  if (kernelModule) return resolve(kernelModule);
  window.kernel.loadImpl(reject, (loaded) => { kernelModule = loaded; resolve(loaded); });
});

const median = (numbers) => numbers.slice().sort((a, b) => a - b)[numbers.length >> 1];

window.scenarios = {
  // One tree drawn by both backends: how far apart the pictures are.
  async samePicture(count, seed) {
    const surface = fresh();
    const tree = picture(count, seed);
    Tick.rerender('#root')(tree)();
    Canvas.draw(surface)(tree)();
    return compare(await svgPixels(), canvasPixels());
  },

  // The same, after the tree has been redrawn with other data: the canvas
  // has changed its display list by the same patch the DOM was changed by.
  async samePictureAfterRedraw(count) {
    const surface = fresh();
    for (const seed of [1, 2, 3]) {
      const tree = picture(seed === 2 ? count / 2 : count, seed);
      Tick.rerender('#root')(tree)();
      Canvas.draw(surface)(tree)();
    }
    return { ...compare(await svgPixels(), canvasPixels()), circles: Canvas.pickCost(surface)().circles, elements: document.querySelectorAll('#root circle').length };
  },

  // What both backends keep as drawn, printed: it is one scene.
  sameScene(count) {
    const surface = fresh();
    const tree = picture(count, 7);
    Tick.rerender('#root')(tree)();
    Canvas.draw(surface)(tree)();
    const canvasScene = Scene.showScenes(Canvas.drawn(surface)());
    const resolved = Scene.showScenes(Scene.resolve(Element.SVGContext.value)(tree).scenes);
    return { same: canvasScene === resolved, length: canvasScene.length };
  },

  // Hovering: at every point of a grid, the key the DOM gives (the element
  // under the point) and the key the canvas's quadtree gives.
  samKeyUnderThePointer(count, step) {
    const surface = fresh();
    const tree = picture(count, 11);
    Tick.rerender('#root')(tree)();
    Canvas.draw(surface)(tree)();
    let points = 0, agree = 0, onAnItem = 0, looked = 0;
    const disagreements = [];
    for (let y = step / 2; y < HEIGHT; y += step) {
      for (let x = step / 2; x < WIDTH; x += step) {
        const dom = domKeyAt(x, y);
        const picked = Canvas.pick(surface)(x)(y)();
        const canvas = picked instanceof Maybe.Just ? picked.value0.key : null;
        looked += Canvas.pickCost(surface)().looked;
        points++;
        if (dom !== null) onAnItem++;
        if (dom === canvas) agree++; else if (disagreements.length < 5) disagreements.push({ x, y, dom, canvas });
      }
    }
    return { points, agree, onAnItem, disagreements, lookedPerPick: Math.round(looked / points), circles: Canvas.pickCost(surface)().circles };
  },

  // A join with enter, update and exit phases, ticked on both: the pictures
  // half-way through each and at the end.
  async samePictureWhileMoving() {
    const surface = fresh();
    const a = [{ key: 'a', x: 80 }, { key: 'b', x: 200 }];
    const b = [{ key: 'b', x: 260 }, { key: 'c', x: 340 }];
    const out = {};
    const both = async (tree, name) => {
      const result = Tick.rerender('#root')(tree)();
      out[`${name}Moving`] = Canvas.draw(surface)(tree)();
      let state = result.transitions instanceof Maybe.Just ? result.transitions.value0 : null;
      const step = (milliseconds) => {
        if (state) {
          const ticked = Transitions.tickTransitions(milliseconds)(state)();
          state = ticked instanceof Transitions.Running ? ticked.value0 : null;
        }
        return Canvas.tick(surface)(milliseconds)();
      };
      step(200);
      out[`${name}HalfWay`] = compare(await svgPixels(), canvasPixels());
      step(100); step(100);
      out[`${name}StillMoving`] = step(10);
      out[`${name}AtTheEnd`] = compare(await svgPixels(), canvasPixels());
      out[`${name}Circles`] = [document.querySelectorAll('#root circle').length, Canvas.pickCost(surface)().circles];
    };
    await both(moving(a), 'enter');
    await both(moving(b), 'change');
    return out;
  },

  // A force layout run by the Rust kernel and drawn from its typed array.
  // The same positions are also given to both backends as a tree, and the
  // canvas placed from the array is compared with the canvas drawn from the
  // tree and with the DOM.
  async forceLayoutFromATypedArray(count, ticks) {
    const { Simulation } = await loadKernel();
    const surface = fresh();
    const random = seeded(5);
    const simulation = new Simulation(count);
    const start = new Float32Array(count * 2);
    for (let i = 0; i < count; i++) { start[2 * i] = 100 + random() * 200; start[2 * i + 1] = 50 + random() * 200; }
    simulation.set_positions(start);
    const links = new Uint32Array((count - 1) * 2);
    for (let i = 1; i < count; i++) { links[2 * (i - 1)] = Math.floor(random() * i); links[2 * (i - 1) + 1] = i; }
    simulation.set_links(links);
    simulation.add_many_body(-12, 0.9, 1, 1e9);
    simulation.add_links(18, 0.7, 1);
    simulation.add_center(WIDTH / 2, HEIGHT / 2, 1);
    const nodes = Array.from({ length: count }, (_, i) => ({ key: `n${i}`, index: i }));
    const treeAt = (positions) => sized([
      HATS.forEach('nodes')(nodes)((node) => node.key)((node) =>
        el(Circle, [num('cx', positions[2 * node.index]), num('cy', positions[2 * node.index + 1]), num('r', 4), str('fill', palette[node.index % palette.length])])),
    ]);
    // Drawn once as a tree; after that only the array moves it.
    Canvas.draw(surface)(treeAt(start))();
    let placed = 0;
    for (let i = 0; i < ticks; i++) {
      simulation.tick();
      placed = Canvas.place(surface)('nodes')(simulation.get_positions())();
      Canvas.paint(surface)();
    }
    const positions = simulation.get_positions();
    const fromTheArray = canvasPixels().slice();
    // The key under a few nodes, by the quadtree, after placement.
    // (Of nodes inside the picture: the document has nothing outside it.)
    const inside = nodes.map((node) => node.index).filter((i) => positions[2 * i] > 5 && positions[2 * i] < WIDTH - 5 && positions[2 * i + 1] > 5 && positions[2 * i + 1] < HEIGHT - 5);
    const chosen = [inside[0], inside[1], inside[inside.length >> 1], inside[inside.length - 1]];
    const picks = chosen.map((i) => {
      const picked = Canvas.pick(surface)(positions[2 * i])(positions[2 * i + 1])();
      return picked instanceof Maybe.Just ? picked.value0.key : null;
    });
    const domPicks = [];
    Tick.rerender('#root')(treeAt(positions))();
    for (const i of chosen) domPicks.push(domKeyAt(positions[2 * i], positions[2 * i + 1]));
    const dom = await svgPixels();
    // A second surface, drawn from the tree.
    const other = document.createElement('canvas');
    other.id = 'other'; other.width = WIDTH; other.height = HEIGHT;
    document.body.appendChild(other);
    Canvas.draw(Canvas.attach('#other')())(treeAt(positions))();
    const fromTheTree = other.getContext('2d').getImageData(0, 0, WIDTH, HEIGHT).data;
    simulation.free();
    return { placed, inside: inside.length, arrayAgainstTree: compare(fromTheArray, fromTheTree).differing, arrayAgainstDom: compare(dom, fromTheArray), picks, domPicks };
  },

  // Frame cost at `count` points: the kernel's tick, placing from its
  // array, and painting, each as a median over `frames` frames; then a pick.
  async frameCost(count, frames, forces) {
    const { Simulation } = await loadKernel();
    document.body.innerHTML = '<canvas id="canvas" width="1600" height="1200"></canvas>';
    const surface = Canvas.attach('#canvas')();
    const random = seeded(9);
    const simulation = new Simulation(count);
    const start = new Float32Array(count * 2);
    for (let i = 0; i < count; i++) { start[2 * i] = random() * 1600; start[2 * i + 1] = random() * 1200; }
    simulation.set_positions(start);
    if (forces === 'manyBody') simulation.add_many_body(-2, 0.9, 1, 1e9);
    simulation.add_center(800, 600, 1);
    simulation.add_force_x(800, 0.02);
    simulation.add_force_y(600, 0.02);
    const nodes = Array.from({ length: count }, (_, i) => ({ key: `n${i}`, index: i }));
    const before = performance.now();
    Canvas.draw(surface)(el(Svg, [], [
      HATS.forEach('nodes')(nodes)((node) => node.key)((node) =>
        el(Circle, [num('cx', start[2 * node.index]), num('cy', start[2 * node.index + 1]), num('r', 1.5), str('fill', palette[node.index % palette.length])])),
    ]))();
    const firstDraw = performance.now() - before;
    const tick = [], place = [], paint = [];
    for (let frame = 0; frame < frames; frame++) {
      const t0 = performance.now();
      simulation.tick();
      const t1 = performance.now();
      Canvas.place(surface)('nodes')(simulation.get_positions())();
      const t2 = performance.now();
      Canvas.paint(surface)();
      // Reading a pixel back makes the browser finish the drawing.
      document.getElementById('canvas').getContext('2d').getImageData(0, 0, 1, 1);
      const t3 = performance.now();
      tick.push(t1 - t0); place.push(t2 - t1); paint.push(t3 - t2);
    }
    const positions = simulation.get_positions();
    const p0 = performance.now();
    const picked = Canvas.pick(surface)(positions[0])(positions[1])();
    const firstPick = performance.now() - p0;
    const p1 = performance.now();
    for (let i = 0; i < 1000; i++) Canvas.pick(surface)(positions[2 * i])(positions[2 * i + 1])();
    const laterPick = (performance.now() - p1) / 1000;
    simulation.free();
    const round = (n) => Math.round(n * 100) / 100;
    return {
      count, firstDraw: round(firstDraw), tick: round(median(tick)), place: round(median(place)), paint: round(median(paint)),
      frame: round(median(tick) + median(place) + median(paint)),
      pickFound: picked instanceof Maybe.Just, firstPick: round(firstPick), laterPick: Math.round(laterPick * 10000) / 10000, looked: Canvas.pickCost(surface)().looked,
    };
  },
};
