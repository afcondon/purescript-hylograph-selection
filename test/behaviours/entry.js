// What the behaviours check runs in the page: HATS trees built from the
// compiled PureScript, rendered more than once into the same container.
// Each scenario returns plain data for check.mjs to judge.
import * as HATS from '../../output/Hylograph.HATS/index.js';
import * as Tick from '../../output/Hylograph.HATS.InterpreterTick/index.js';
import * as Element from '../../output/Hylograph.Element.Types/index.js';
import * as Behavior from '../../output/Hylograph.Behavior.Types/index.js';
import * as Maybe from '../../output/Data.Maybe/index.js';

const Div = Element.Div.value;
const Span = Element.Span.value;
const Svg = Element.SVG.value;
const Circle = Element.Circle.value;
const Line = Element.Line.value;
const Text = Element.Text.value;
const div = (id, children = []) => HATS.elem(Div)([HATS.staticStr('id')(id)])(children);
const render = (tree) => Tick.rerender('#root')(tree)();
const fresh = () => { document.body.innerHTML = '<div id="root"></div>'; };
const click = (id) => document.getElementById(id).dispatchEvent(new MouseEvent('click', { bubbles: true }));
// An element as plain data: its tag, its attributes sorted by name, its
// text (when it has no element children) and its element children.
const describe = (el) => {
  const attributes = Array.from(el.attributes).map((a) => `${a.name}=${a.value}`).sort();
  const children = Array.from(el.children).map(describe);
  return children.length ? [el.localName, attributes, children] : [el.localName, attributes, el.textContent];
};
const drawn = () => Array.from(document.getElementById('root').children).map(describe);
const svg = (children) => HATS.elem(Svg)([])(children);
const enter = (id) => document.getElementById(id).dispatchEvent(new MouseEvent('mouseenter'));

window.scenarios = {
  // A static element with a click handler, rendered `renders` times, clicked once.
  staticClicksPerClick(renders) {
    fresh();
    let count = 0;
    const tree = () => div('outer', [HATS.withBehaviors([HATS.onClick(() => { count++; })])(div('button'))]);
    for (let i = 0; i < renders; i++) render(tree());
    click('button');
    return count;
  },

  // The same for mouseenter and pointerdown.
  staticOtherEventsPerEvent(renders) {
    fresh();
    const count = { enter: 0, down: 0 };
    const tree = () => div('outer', [HATS.withBehaviors([HATS.onMouseEnter(() => { count.enter++; }), HATS.onPointerDown(() => { count.down++; })])(div('target'))]);
    for (let i = 0; i < renders; i++) render(tree());
    enter('target');
    document.getElementById('target').dispatchEvent(new MouseEvent('pointerdown', { bubbles: true }));
    return count;
  },

  // A static element whose handler closes over a value that changes from one
  // render to the next: which value does a click see?
  staticHandlerSees() {
    fresh();
    const seen = [];
    const tree = (value) => div('outer', [HATS.withBehaviors([HATS.onClick(() => { seen.push(value); })])(div('button'))]);
    render(tree('first'));
    render(tree('second'));
    click('button');
    return seen;
  },

  // A handler that a later render no longer asks for.
  staticHandlerRemoved() {
    fresh();
    let count = 0;
    render(div('outer', [HATS.withBehaviors([HATS.onClick(() => { count++; })])(div('button'))]));
    render(div('outer', [div('button')]));
    click('button');
    return count;
  },

  // A keyed item, kept from one render to the next while its datum changes.
  keyedHandlerSees(renders) {
    fresh();
    const seen = [];
    const tree = (label) => div('outer', [
      HATS.forEach('items')(Div)([{ key: 'a', label }])((d) => d.key)((d) =>
        HATS.withBehaviors([HATS.onClick(() => { seen.push(d.label); })])(div('item'))),
    ]);
    render(tree('first'));
    for (let i = 1; i < renders; i++) render(tree('second'));
    click('item');
    return seen;
  },

  // Coordinated highlight: how many times is one element asked to classify a
  // hover, and with whose identity?
  highlightAfterRerenders(renders) {
    fresh();
    const asked = [];
    const tree = (name) => div('outer', [
      HATS.withBehaviors([HATS.onCoordinatedHighlight({
        identify: name,
        classify: (hovered) => { asked.push(`${name} asked about ${hovered}`); return Behavior.Primary.value; },
        group: new Maybe.Just('check'),
      })])(div('static')),
      HATS.forEach('items')(Div)([{ key: 'a', name }])((d) => d.key)((d) =>
        HATS.withBehaviors([HATS.onCoordinatedHighlight({
          identify: d.name + '-item',
          classify: (hovered) => { asked.push(`${d.name}-item asked about ${hovered}`); return Behavior.Neutral.value; },
          group: new Maybe.Just('check'),
        })])(div('item'))),
    ]);
    render(tree('first'));
    for (let i = 1; i < renders; i++) render(tree('second'));
    enter('item');
    return asked.sort();
  },

  // A slider: the handler is given the value the user chose, the tree's
  // `value` moves the control even after the user has moved it, and
  // redrawing does not stack handlers.
  slider(renders) {
    fresh();
    const Input = Element.Input.value;
    const heard = [];
    const tree = (value) => div('outer', [
      HATS.withBehaviors([HATS.onInput((chosen) => () => { heard.push(chosen); })])(
        HATS.elem(Input)([HATS.staticStr('id')('slider'), HATS.staticStr('type')('range'), HATS.staticStr('min')('0'), HATS.staticStr('max')('100'), HATS.staticStr('value')(String(value))])([])),
    ]);
    for (let i = 0; i < renders; i++) render(tree(10));
    const slider = document.getElementById('slider');
    const drag = (to) => { slider.value = String(to); slider.dispatchEvent(new Event('input', { bubbles: true })); };
    drag(70);
    const afterDrag = slider.value;
    render(tree(25)); // the program moves it
    const afterRender = slider.value;
    drag(40);
    return { heard, afterDrag, afterRender };
  },

  // The element is the same element throughout (a behaviour fix must not be
  // "throw the element away and make a new one").
  elementsAreKept() {
    fresh();
    const tree = (label) => div('outer', [
      HATS.withBehaviors([HATS.onClick(() => {})])(div('button')),
      HATS.forEach('items')(Div)([{ key: 'a', label }])((d) => d.key)((d) =>
        HATS.withBehaviors([HATS.onClick(() => {})])(div('item'))),
    ]);
    render(tree('first'));
    const before = [document.getElementById('button'), document.getElementById('item')];
    render(tree('second'));
    render(tree('third'));
    return before[0] === document.getElementById('button') && before[1] === document.getElementById('item');
  },

  // A redraw with fewer children than the last: what is left in the parent?
  // The ids of the outer element's children after each render.
  fewerChildren() {
    fresh();
    const ids = () => Array.from(document.getElementById('outer').children).map((child) => child.id);
    const seen = [];
    render(div('outer', [div('a'), div('b'), div('c')]));
    seen.push(ids());
    render(div('outer', [div('a')]));
    seen.push(ids());
    render(div('outer', [div('a'), div('b')]));
    seen.push(ids());
    render(div('outer', []));
    seen.push(ids());
    return seen;
  },

  // The same one level down, and beside a fold: a static child that is
  // dropped goes, and the fold's elements stay.
  fewerChildrenBesideAFold() {
    fresh();
    const items = (keys) => HATS.forEach('items')(Div)(keys)((key) => key)((key) => div(`item-${key}`));
    const ids = () => Array.from(document.getElementById('outer').children).map((child) => child.id);
    const seen = [];
    render(div('outer', [items(['x', 'y']), div('inner', [div('a'), div('b')]), div('after')]));
    seen.push(ids());
    render(div('outer', [items(['x', 'y']), div('inner', [div('a')])]));
    seen.push(ids(), Array.from(document.getElementById('inner').children).map((child) => child.id));
    return seen;
  },

  // A redraw that puts an element of another kind where one was: the
  // element there must be of the new kind, with only the new attributes.
  tagChanged() {
    fresh();
    render(svg([HATS.elem(Circle)([HATS.staticNum('r')(5)])([])]));
    render(svg([HATS.elem(Line)([HATS.staticNum('x2')(10)])([])]));
    const svgLine = drawn();
    render(div('outer', [div('a')]));
    render(div('outer', [HATS.elem(Span)([HATS.staticStr('id')('a')])([])]));
    return [svgLine, drawn()];
  },

  // The same, where the old element had children and behaviours: they go
  // with it, and the old element no longer answers its handler.
  tagChangedDropsTheOld() {
    fresh();
    let clicks = 0;
    render(div('outer', [HATS.withBehaviors([HATS.onClick(() => { clicks++; })])(div('a', [div('inner')]))]));
    const old = document.getElementById('a');
    render(div('outer', [HATS.elem(Span)([HATS.staticStr('id')('a')])([])]));
    old.dispatchEvent(new MouseEvent('click', { bubbles: true }));
    return { drawn: drawn(), oldInDocument: document.contains(old), clicks };
  },

  // An attribute that the next tree no longer names is taken away.
  attributeRemoved() {
    fresh();
    render(svg([HATS.elem(Line)([HATS.staticStr('stroke-dasharray')('4 2'), HATS.staticNum('x2')(1)])([])]));
    render(svg([HATS.elem(Line)([HATS.staticNum('x2')(1)])([])]));
    const once = drawn();
    render(svg([HATS.elem(Text)([HATS.staticStr('textContent')('words')])([])]));
    render(svg([HATS.elem(Text)([])([])]));
    return [once, drawn()];
  },

  // The same for an element kept by a join: its template no longer names it.
  attributeRemovedFromAJoinItem() {
    fresh();
    const tree = (attributes) => svg([HATS.forEach('dots')(Circle)(['a'])((key) => key)(() => HATS.elem(Circle)(attributes)([]))]);
    render(tree([HATS.staticNum('r')(2), HATS.staticStr('fill')('red')]));
    render(tree([HATS.staticNum('r')(3)]));
    return drawn();
  },

  // An attribute that HATS never set (put there by other code) is left alone.
  foreignAttributeKept() {
    fresh();
    render(svg([HATS.elem(Circle)([HATS.staticNum('r')(5)])([])]));
    document.querySelector('circle').setAttribute('data-elsewhere', 'yes');
    render(svg([HATS.elem(Circle)([HATS.staticNum('r')(6)])([])]));
    return drawn();
  },

  // A static element drawn where a join's element was is a new element, not
  // the join's: when the join comes back it does not find its old item there.
  staticElementWhereAJoinWas() {
    fresh();
    const dots = (keys) => HATS.forEach('dots')(Circle)(keys)((key) => key)(() => HATS.elem(Circle)([HATS.staticNum('r')(1)])([]));
    render(svg([dots(['a'])]));
    render(svg([HATS.elem(Circle)([HATS.staticNum('r')(9)])([])]));
    const between = drawn();
    render(svg([dots(['a', 'b'])]));
    return [between, drawn()];
  },
};
