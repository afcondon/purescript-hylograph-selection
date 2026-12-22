// The canvas as a render target for HATS scenes.
//
// A canvas has no elements, so there is nothing to hang a datum on and
// nothing to read a value back from. What this backend keeps is a display
// list: one plain object for each mark, holding the attributes it was told.
// The patch is carried out on that list (see Hylograph.HATS.Scene), and
// `paint` draws the list. No keys are compared here.

export {
  drawAttribute as drawNodeAttribute,
  undrawAttribute as undrawNodeAttribute,
  keepElement as keepNode,
  currentOf as currentOfNode,
  happeningsSoFar,
} from "../Hylograph.HATS.Stage/foreign.js";

// ---- the display list -------------------------------------------------------

function makeNode(surface, kind) {
  return {
    surface,
    kind,
    attrs: new Map(),   // name -> text, as the tree gave it
    num: new Map(),     // name -> number, for the names that are numbers
    children: [],
    parent: null,
    join: null,
    key: null,
    // How the stage's tables write to a mark (see Stage's foreign module).
    hatsWrite(name, value) {
      this.attrs.set(name, value);
      const number = parseFloat(value);
      if (Number.isNaN(number)) this.num.delete(name); else this.num.set(name, number);
      surface.dirty = true;
    },
    hatsErase(name) {
      this.attrs.delete(name);
      this.num.delete(name);
      surface.dirty = true;
    },
    hatsDiscard() { discard(this); },
  };
}

function discard(node) {
  const parent = node.parent;
  if (!parent) return;
  const at = parent.children.indexOf(node);
  if (at >= 0) parent.children.splice(at, 1);
  node.parent = null;
  node.surface.dirty = true;
}

export const attach = (selector) => () => {
  const canvas = document.querySelector(selector);
  const surface = {
    canvas,
    context: canvas.getContext('2d'),
    dirty: true,
    stage: null,        // { scenes, asOf }
    moving: null,       // what is moving, for `tick`
    joins: new Map(),   // join name -> its marks, in order
    pickable: null,     // what the last paint drew that can be picked
    tree: null,         // the quadtree over it, built when first asked
  };
  surface.root = makeNode(surface, 'root');
  return surface;
};

export const rootOf = (surface) => surface.root;
export const createNode = (surface) => (kind) => () => makeNode(surface, kind);
export const removeNode = (node) => () => { discard(node); };
export const labelNode = (node) => (join) => (key) => () => { node.join = join; node.key = key; };

// The children of a mark, in this order. Every child is the backend's own,
// so the list is simply replaced.
export const orderNodes = (parent) => (nodes) => () => {
  for (const node of nodes) node.parent = parent;
  parent.children = nodes.slice();
  parent.surface.dirty = true;
};

export const readSurfaceStage = (surface) => () => surface.stage;
export const writeSurfaceStage = (surface) => (asOf) => (scenes) => () => { surface.stage = { scenes, asOf }; };
export const readMoving = (surface) => () => surface.moving;
export const writeMoving = (surface) => (moving) => () => { surface.moving = moving; };
export const setJoins = (surface) => (entries) => () => {
  surface.joins = new Map(entries.map((entry) => [entry.name, entry.nodes]));
};

// ---- positions from a typed array -------------------------------------------

// Write the centres of a join's marks from a typed array of x, y pairs, by
// index: mark i is at (positions[2i], positions[2i + 1]). No attribute text
// is made and no object is made for a mark.
export const placeImpl = (surface) => (join) => (positions) => () => {
  const nodes = surface.joins.get(join);
  if (!nodes) return 0;
  const count = Math.min(nodes.length, positions.length >> 1);
  for (let i = 0; i < count; i++) {
    const num = nodes[i].num;
    num.set('cx', positions[2 * i]);
    num.set('cy', positions[2 * i + 1]);
  }
  surface.dirty = true;
  return count;
};

// ---- painting ---------------------------------------------------------------

const number = (node, name, otherwise) => {
  const value = node.num.get(name);
  return value === undefined ? otherwise : value;
};

// translate(x, y), translate(x y), scale(k), scale(kx, ky), in any number and order.
function applyTransform(context, text, frame) {
  const pattern = /(translate|scale)\(\s*([-+0-9.eE]+)(?:[\s,]+([-+0-9.eE]+))?\s*\)/g;
  let match;
  while ((match = pattern.exec(text))) {
    const a = parseFloat(match[2]);
    const b = match[3] === undefined ? undefined : parseFloat(match[3]);
    if (match[1] === 'translate') {
      const dy = b === undefined ? 0 : b;
      context.translate(a, dy);
      frame = { sx: frame.sx, sy: frame.sy, tx: frame.tx + frame.sx * a, ty: frame.ty + frame.sy * dy };
    } else {
      const ky = b === undefined ? a : b;
      context.scale(a, ky);
      frame = { sx: frame.sx * a, sy: frame.sy * ky, tx: frame.tx, ty: frame.ty };
    }
  }
  return frame;
}

function paintNode(surface, node, style, frame) {
  const context = surface.context;
  const attrs = node.attrs;
  const fill = attrs.get('fill') ?? style.fill;
  const stroke = attrs.get('stroke') ?? style.stroke;
  const strokeWidth = number(node, 'stroke-width', style.strokeWidth);
  const opacity = number(node, 'opacity', 1);
  if (opacity <= 0) return;
  const paints = () => {
    if (fill && fill !== 'none') { context.fillStyle = fill; context.fill(); }
    if (stroke && stroke !== 'none') { context.strokeStyle = stroke; context.lineWidth = strokeWidth; context.stroke(); }
  };
  switch (node.kind) {
    case 'svg':
    case 'g': {
      context.save();
      if (opacity < 1) context.globalAlpha *= opacity;
      const transform = attrs.get('transform');
      const inner = transform ? applyTransform(context, transform, frame) : frame;
      const inherited = { fill, stroke, strokeWidth };
      for (const child of node.children) paintNode(surface, child, inherited, inner);
      context.restore();
      return;
    }
    case 'circle': {
      const cx = number(node, 'cx', 0), cy = number(node, 'cy', 0), r = number(node, 'r', 0);
      if (opacity < 1) { context.save(); context.globalAlpha *= opacity; }
      context.beginPath();
      context.arc(cx, cy, r, 0, 2 * Math.PI);
      paints();
      if (opacity < 1) context.restore();
      // A stroked circle is hit out to the outside of its stroke, as in SVG.
      const reach = stroke && stroke !== 'none' ? r + strokeWidth / 2 : r;
      surface.pickable.push(frame.tx + frame.sx * cx, frame.ty + frame.sy * cy, reach * Math.max(frame.sx, frame.sy), node);
      return;
    }
    case 'rect': {
      context.beginPath();
      context.rect(number(node, 'x', 0), number(node, 'y', 0), number(node, 'width', 0), number(node, 'height', 0));
      paints();
      return;
    }
    case 'line': {
      context.beginPath();
      context.moveTo(number(node, 'x1', 0), number(node, 'y1', 0));
      context.lineTo(number(node, 'x2', 0), number(node, 'y2', 0));
      if (stroke && stroke !== 'none') { context.strokeStyle = stroke; context.lineWidth = strokeWidth; context.stroke(); }
      return;
    }
    case 'path': {
      const d = attrs.get('d');
      if (!d) return;
      const path = new Path2D(d);
      if (fill && fill !== 'none') { context.fillStyle = fill; context.fill(path); }
      if (stroke && stroke !== 'none') { context.strokeStyle = stroke; context.lineWidth = strokeWidth; context.stroke(path); }
      return;
    }
    case 'text': {
      const text = attrs.get('textContent');
      if (!text) return;
      context.font = `${number(node, 'font-size', 16)}px ${attrs.get('font-family') ?? 'sans-serif'}`;
      const anchor = attrs.get('text-anchor');
      context.textAlign = anchor === 'middle' ? 'center' : anchor === 'end' ? 'right' : 'left';
      if (fill && fill !== 'none') { context.fillStyle = fill; context.fillText(text, number(node, 'x', 0), number(node, 'y', 0)); }
      return;
    }
    default:
      return;
  }
}

// Draw the display list, if anything has changed since it was last drawn.
export const paint = (surface) => () => {
  if (!surface.dirty) return false;
  surface.dirty = false;
  const context = surface.context;
  context.setTransform(1, 0, 0, 1, 0, 0);
  context.clearRect(0, 0, surface.canvas.width, surface.canvas.height);
  surface.pickable = [];
  surface.tree = null;
  const style = { fill: 'black', stroke: 'none', strokeWidth: 1 };
  const frame = { sx: 1, sy: 1, tx: 0, ty: 0 };
  for (const child of surface.root.children) paintNode(surface, child, style, frame);
  return true;
};

// ---- picking ----------------------------------------------------------------

// A quadtree over the circles the last paint drew, in canvas coordinates.
// `pickable` is flat: x, y, r, node, four entries to a circle, in paint order.
function buildTree(pickable) {
  const count = pickable.length / 4;
  let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity, reach = 0;
  for (let i = 0; i < count; i++) {
    const x = pickable[4 * i], y = pickable[4 * i + 1], r = pickable[4 * i + 2];
    if (x < x0) x0 = x; if (x > x1) x1 = x; if (y < y0) y0 = y; if (y > y1) y1 = y; if (r > reach) reach = r;
  }
  const build = (indices, left, top, right, bottom, depth) => {
    if (indices.length <= 16 || depth > 20) return { indices };
    const midX = (left + right) / 2, midY = (top + bottom) / 2;
    const quarters = [[], [], [], []];
    for (const i of indices) quarters[(pickable[4 * i] >= midX ? 1 : 0) + (pickable[4 * i + 1] >= midY ? 2 : 0)].push(i);
    return {
      midX, midY,
      quarters: [
        build(quarters[0], left, top, midX, midY, depth + 1),
        build(quarters[1], midX, top, right, midY, depth + 1),
        build(quarters[2], left, midY, midX, bottom, depth + 1),
        build(quarters[3], midX, midY, right, bottom, depth + 1),
      ],
    };
  };
  const all = Array.from({ length: count }, (_, i) => i);
  return { reach, cell: build(all, x0, y0, x1, y1, 0), visited: 0 };
}

// The mark drawn last (so, on top) among the circles that hold this point.
function topmostAt(surface, x, y) {
  const pickable = surface.pickable;
  if (!pickable || pickable.length === 0) return null;
  if (!surface.tree) surface.tree = buildTree(pickable);
  const tree = surface.tree;
  let best = -1;
  tree.visited = 0;
  const visit = (cell) => {
    if (cell.indices) {
      for (const i of cell.indices) {
        tree.visited += 1;
        const dx = pickable[4 * i] - x, dy = pickable[4 * i + 1] - y, r = pickable[4 * i + 2];
        if (dx * dx + dy * dy <= r * r && i > best) best = i;
      }
      return;
    }
    const west = x - tree.reach < cell.midX, east = x + tree.reach >= cell.midX;
    const north = y - tree.reach < cell.midY, south = y + tree.reach >= cell.midY;
    if (west && north) visit(cell.quarters[0]);
    if (east && north) visit(cell.quarters[1]);
    if (west && south) visit(cell.quarters[2]);
    if (east && south) visit(cell.quarters[3]);
  };
  visit(tree.cell);
  return best < 0 ? null : pickable[4 * best + 3];
}

// The join item at a point of the canvas: the mark on top there, or the
// nearest mark above it that is an item of a join. null when there is none.
export const pickImpl = (surface) => (x) => (y) => () => {
  let node = topmostAt(surface, x, y);
  while (node && node.key === null) node = node.parent;
  return node ? { join: node.join, key: node.key } : null;
};

// How many circles the last pick looked at, and how many there are.
export const pickCost = (surface) => () => ({
  looked: surface.tree ? surface.tree.visited : 0,
  circles: surface.pickable ? surface.pickable.length / 4 : 0,
});

export const newBag = () => [];
export const putInBag = (bag) => (item) => () => { bag.push(item); };
export const readBag = (bag) => () => bag;
