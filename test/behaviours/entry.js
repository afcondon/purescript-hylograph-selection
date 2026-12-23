// What the behaviours check runs in the page: HATS trees built from the
// compiled PureScript, rendered more than once into the same container.
// Each scenario returns plain data for check.mjs to judge.
import * as HATS from '../../output/Hylograph.HATS/index.js';
import * as Tick from '../../output/Hylograph.HATS.InterpreterTick/index.js';
import * as Element from '../../output/Hylograph.Element.Types/index.js';
import * as Behavior from '../../output/Hylograph.Behavior.Types/index.js';
import * as BehaviorApi from '../../output/Hylograph.Behavior/index.js';
import * as BehaviorTypes from '../../output/Hylograph.Behavior.Types/index.js';
import * as Maybe from '../../output/Data.Maybe/index.js';
import * as Transitions from '../../output/Hylograph.HATS.Transitions/index.js';
import * as TransitionTypes from '../../output/Hylograph.Transition.Types/index.js';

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

// A join's phases. `over` is a transition of that many milliseconds,
// linear and without delay; null is a phase with no transition at all.
const over = (milliseconds) => milliseconds === null ? Maybe.Nothing.value
  : new Maybe.Just({ duration: milliseconds, delay: Maybe.Nothing.value, staggerDelay: Maybe.Nothing.value, easing: new Maybe.Just(TransitionTypes.Linear.value) });
const phase = (attrs, milliseconds) => new Maybe.Just({ attrs, transition: over(milliseconds) });
const noPhase = Maybe.Nothing.value;
const dots = (keys, template, gup) => svg([HATS.forEachWithGUP('dots')(keys)((key) => key)(() => HATS.elem(Circle)(template)([]))(gup)]);
// Tick a render's transitions, `step` milliseconds at a time, until they end.
const tickToTheEnd = (result, step = 25) => {
  if (result.transitions instanceof Maybe.Nothing) return;
  let state = result.transitions.value0;
  for (let i = 0; i < 1000; i++) {
    const ticked = Transitions.tickTransitions(step)(state)();
    if (!(ticked instanceof Transitions.Running)) return;
    state = ticked.value0;
  }
  throw new Error('the transitions never ended');
};
// Tick a render's transitions once, by `milliseconds`.
const tickOnce = (result, milliseconds) => {
  if (result.transitions instanceof Maybe.Nothing) return;
  Transitions.tickTransitions(milliseconds)(result.transitions.value0)();
};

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
      HATS.forEach('items')([{ key: 'a', label }])((d) => d.key)((d) =>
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
      HATS.forEach('items')([{ key: 'a', name }])((d) => d.key)((d) =>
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
      HATS.forEach('items')([{ key: 'a', label }])((d) => d.key)((d) =>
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
    const items = (keys) => HATS.forEach('items')(keys)((key) => key)((key) => div(`item-${key}`));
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
    const tree = (attributes) => svg([HATS.forEach('dots')(['a'])((key) => key)(() => HATS.elem(Circle)(attributes)([]))]);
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
    const dots = (keys) => HATS.forEach('dots')(keys)((key) => key)(() => HATS.elem(Circle)([HATS.staticNum('r')(1)])([]));
    render(svg([dots(['a'])]));
    render(svg([HATS.elem(Circle)([HATS.staticNum('r')(9)])([])]));
    const between = drawn();
    render(svg([dots(['a', 'b'])]));
    return [between, drawn()];
  },

  // A kept join item is given, with an update transition, a numeric
  // attribute it did not have. There is nothing to move it from, so it is
  // set: what is drawn just after the render, and when the transition ends.
  updateGivesANewNumericAttribute() {
    fresh();
    const gup = { enter: noPhase, update: phase([], 100), exit: noPhase };
    render(dots(['a'], [HATS.staticNum('r')(2)], gup));
    const result = render(dots(['a'], [HATS.staticNum('r')(4), HATS.staticNum('cx')(10)], gup));
    const atOnce = drawn();
    tickToTheEnd(result);
    return [atOnce, drawn()];
  },

  // The same where the attribute it had is not a number (a keyword): no
  // transition can be made from it, and the new value is set.
  updateFromAnUnparseableValue() {
    fresh();
    const gup = { enter: noPhase, update: phase([], 100), exit: noPhase };
    render(dots(['a'], [HATS.staticStr('cx')('auto')], gup));
    const result = render(dots(['a'], [HATS.staticNum('cx')(10)], gup));
    tickToTheEnd(result);
    return drawn();
  },

  // A numeric attribute that does change is still animated: half way, it
  // is half way; at the end, it is the new value.
  updateStillAnimates() {
    fresh();
    const gup = { enter: noPhase, update: phase([], 100), exit: noPhase };
    render(dots(['a'], [HATS.staticNum('r')(2)], gup));
    const result = render(dots(['a'], [HATS.staticNum('r')(4)], gup));
    tickOnce(result, 50);
    const halfway = document.querySelector('circle').getAttribute('r');
    tickToTheEnd(result);
    return [halfway, document.querySelector('circle').getAttribute('r')];
  },

  // A label that reads as a number, under an update transition: text is
  // never a quantity, so half way it is already the new label.
  updateANumericLabel() {
    fresh();
    const gup = { enter: noPhase, update: phase([], 100), exit: noPhase };
    const labels = (text) => svg([HATS.forEachWithGUP('labels')(['a'])((key) => key)(() => HATS.elem(Text)([HATS.staticStr('textContent')(text)])([]))(gup)]);
    render(labels('5'));
    const result = render(labels('6'));
    tickOnce(result, 50);
    const halfway = document.querySelector('text').textContent;
    tickToTheEnd(result);
    return [halfway, document.querySelector('text').textContent];
  },

  // An update phase with no transition: the new values are simply drawn.
  updateWithoutATransition() {
    fresh();
    const gup = { enter: noPhase, update: phase([], null), exit: noPhase };
    render(dots(['a'], [HATS.staticNum('r')(2), HATS.staticStr('fill')('red')], gup));
    const result = render(dots(['a'], [HATS.staticNum('r')(4), HATS.staticStr('fill')('blue')], gup));
    tickToTheEnd(result);
    return drawn();
  },

  // An enter phase that starts from a colour: colours are not animated, so
  // the element must not be left at the starting colour.
  enterFromAColour() {
    fresh();
    const gup = { enter: phase([HATS.staticStr('fill')('white'), HATS.staticNum('r')(0)], 100), update: noPhase, exit: noPhase };
    const result = render(dots(['a'], [HATS.staticStr('fill')('red'), HATS.staticNum('r')(5)], gup));
    tickToTheEnd(result);
    return drawn();
  },

  // An enter phase with no transition: nothing animates the element from
  // its starting state, so it is drawn as the template says.
  enterWithoutATransition() {
    fresh();
    const gup = { enter: phase([HATS.staticNum('r')(0), HATS.staticStr('fill')('white')], null), update: noPhase, exit: noPhase };
    const result = render(dots(['a'], [HATS.staticNum('r')(5), HATS.staticStr('fill')('red')], gup));
    tickToTheEnd(result);
    return drawn();
  },

  // An exit phase that moves an element to a numeric attribute it does not
  // have: it is set (and the element goes when the transition ends).
  exitToANewNumericAttribute() {
    fresh();
    const gup = { enter: noPhase, update: noPhase, exit: phase([HATS.staticNum('cx')(10), HATS.staticNum('r')(0)], 100) };
    render(dots(['a'], [HATS.staticNum('r')(5)], gup));
    const result = render(dots([], [HATS.staticNum('r')(5)], gup));
    const cx = document.querySelector('circle').getAttribute('cx');
    tickToTheEnd(result);
    return { cx, left: drawn() };
  },

  // A kept item's attribute moved by an update transition from one value
  // to another, both strings: the circle's cx half way and at the end.
  updateBetween(from, to) {
    fresh();
    const gup = { enter: noPhase, update: phase([], 100), exit: noPhase };
    render(dots(['a'], [HATS.staticStr('cx')(from)], gup));
    const result = render(dots(['a'], [HATS.staticStr('cx')(to)], gup));
    const atOnce = document.querySelector('circle').getAttribute('cx');
    tickOnce(result, 50);
    const halfway = document.querySelector('circle').getAttribute('cx');
    tickToTheEnd(result);
    return [atOnce, halfway, document.querySelector('circle').getAttribute('cx')];
  },

  // An entering item whose enter phase starts cx at `from`, its template
  // ending it at `to`: cx at once, half way and at the end.
  enterBetween(from, to) {
    fresh();
    const gup = { enter: phase([HATS.staticStr('cx')(from)], 100), update: noPhase, exit: noPhase };
    const result = render(dots(['a'], [HATS.staticStr('cx')(to)], gup));
    const atOnce = document.querySelector('circle').getAttribute('cx');
    tickOnce(result, 50);
    const halfway = document.querySelector('circle').getAttribute('cx');
    tickToTheEnd(result);
    return [atOnce, halfway, document.querySelector('circle').getAttribute('cx')];
  },

  // An exiting item whose exit phase takes cx from `from` to `to`: cx half
  // way (the element is gone at the end).
  exitBetween(from, to) {
    fresh();
    const gup = { enter: noPhase, update: noPhase, exit: phase([HATS.staticStr('cx')(to)], 100) };
    render(dots(['a'], [HATS.staticStr('cx')(from)], gup));
    const result = render(dots([], [], gup));
    tickOnce(result, 50);
    return document.querySelector('circle').getAttribute('cx');
  },

  // An enter phase that names an attribute (opacity) the template does
  // not: drawn just after the render, half way, and at the end.
  enterOnlyAttribute(milliseconds) {
    fresh();
    const gup = { enter: phase([HATS.staticNum('opacity')(0), HATS.staticNum('r')(0)], milliseconds), update: noPhase, exit: noPhase };
    const result = render(dots(['a'], [HATS.staticNum('r')(4)], gup));
    const atOnce = drawn();
    tickOnce(result, 50);
    const halfway = drawn();
    tickToTheEnd(result);
    return [atOnce, halfway, drawn()];
  },

  // The same where nothing in the phase moves (a colour only): there is
  // nothing to wait for, so the enter-only attribute never stays.
  enterOnlyAttributeNothingMoves() {
    fresh();
    const gup = { enter: phase([HATS.staticNum('opacity')(0), HATS.staticStr('fill')('white')], 100), update: noPhase, exit: noPhase };
    const result = render(dots(['a'], [HATS.staticStr('fill')('red')], gup));
    const atOnce = drawn();
    tickToTheEnd(result);
    return [atOnce, drawn()];
  },

  // Redrawn half way through the enter, by a template that now names the
  // enter-only attribute: the end of the enter must not take it away.
  enterOnlyAttributeThenNamed() {
    fresh();
    const gup = { enter: phase([HATS.staticNum('opacity')(0), HATS.staticNum('r')(0)], 100), update: noPhase, exit: noPhase };
    const entered = render(dots(['a'], [HATS.staticNum('r')(4)], gup));
    tickOnce(entered, 50);
    render(dots(['a'], [HATS.staticNum('r')(4), HATS.staticNum('opacity')(0.5)], gup));
    tickToTheEnd(entered);
    const afterEnter = drawn();
    render(dots(['a'], [HATS.staticNum('r')(4)], gup));
    return [afterEnter, drawn()];
  },

  // Redrawn half way through the enter, by a template that does not name
  // it: it goes with that redraw.
  enterOnlyAttributeThenRedrawn() {
    fresh();
    const gup = { enter: phase([HATS.staticNum('opacity')(0), HATS.staticNum('r')(0)], 100), update: noPhase, exit: noPhase };
    const entered = render(dots(['a'], [HATS.staticNum('r')(4)], gup));
    tickOnce(entered, 50);
    render(dots(['a'], [HATS.staticNum('r')(4)], gup));
    const atRedraw = drawn();
    tickToTheEnd(entered);
    return [atRedraw, drawn()];
  },

  // ---- Hylograph 2.0, phase 1: one walker, a recursive join ----------------

  // A fold inside another fold's item. The inner fold is redrawn with one
  // key removed (a), one kept (b) and one added (c).
  nestedJoin() {
    fresh();
    const gup = {
      enter: phase([HATS.staticNum('r')(0)], 100),
      update: phase([], 100),
      exit: phase([HATS.staticNum('r')(0)], 100),
    };
    const tree = (inner) => svg([
      HATS.forEach('groups')([{ key: 'g', inner }])((d) => d.key)((d) =>
        HATS.elem(Element.Group.value)([])([
          HATS.elem(Text)([HATS.staticStr('id')('label')])([]),
          HATS.forEachWithGUP('dots')(d.inner)((k) => k)((k) =>
            HATS.elem(Circle)([HATS.staticStr('id')(k), HATS.staticNum('r')(4)])([]))(gup),
        ])),
    ]);
    tickToTheEnd(render(tree(['a', 'b'])));
    const before = { group: document.querySelector('g'), label: document.getElementById('label'), a: document.getElementById('a'), b: document.getElementById('b') };
    const result = render(tree(['b', 'c']));
    const atOnce = {
      groupKept: before.group === document.querySelector('g'),
      staticChildKept: before.label === document.getElementById('label'),
      keptIsTheSameNode: before.b === document.getElementById('b'),
      keptRadius: before.b.getAttribute('r'),
      removedStillExiting: before.a.isConnected,
      addedStartsAt: document.getElementById('c').getAttribute('r'),
      order: Array.from(document.querySelectorAll('circle')).map((el) => el.id),
    };
    tickOnce(result, 50);
    const halfWay = { removed: before.a.getAttribute('r'), added: document.getElementById('c').getAttribute('r') };
    tickToTheEnd(result);
    return { atOnce, halfWay, atTheEnd: Array.from(document.querySelectorAll('circle')).map((el) => `${el.id} r=${el.getAttribute('r')}`), removedGone: !before.a.isConnected };
  },

  // The handler on an element inside a kept fold item, drawn `renders` times.
  nestedHandlerSees(renders) {
    fresh();
    const seen = [];
    const tree = (label) => div('outer', [
      HATS.forEach('items')([{ key: 'a', label }])((d) => d.key)((d) =>
        div('item', [HATS.withBehaviors([HATS.onClick(() => { seen.push(d.label); })])(div('button'))])),
    ]);
    for (let i = 1; i < renders; i++) render(tree('first'));
    const before = document.getElementById('button');
    render(tree('second'));
    click('button');
    return { seen, sameNode: before === document.getElementById('button') };
  },

  // DOM mutations made by drawing the same tree of nested folds again.
  unchangedTreeWrites() {
    fresh();
    const gup = { enter: phase([HATS.staticNum('r')(0)], 100), update: phase([], 100), exit: phase([HATS.staticNum('r')(0)], 100) };
    const tree = () => svg([
      HATS.elem(Text)([HATS.staticStr('textContent')('title'), HATS.staticStr('xlink:href')('#x')])([]),
      HATS.forEach('groups')(['g1', 'g2'])((k) => k)((g) =>
        HATS.elem(Element.Group.value)([HATS.staticStr('class')('group')])([
          HATS.withBehaviors([HATS.onClick(() => {})])(HATS.elem(Text)([HATS.staticStr('textContent')(g)])([])),
          HATS.forEachWithGUP('dots')(['a', 'b', 'c'])((k) => k)((k) =>
            HATS.elem(Circle)([HATS.staticNum('r')(4), HATS.staticStr('fill')('red')])([]))(gup),
        ])),
    ]);
    tickToTheEnd(render(tree()));
    const observer = new MutationObserver(() => {});
    observer.observe(document.getElementById('root'), { subtree: true, childList: true, attributes: true, characterData: true });
    const result = render(tree());
    const atRender = observer.takeRecords().map((r) => `${r.type} ${r.target.nodeName} ${r.attributeName || ''}`);
    tickToTheEnd(result);
    const afterTicks = observer.takeRecords().length;
    observer.disconnect();
    return { atRender, afterTicks, moving: result.transitions instanceof Maybe.Just };
  },

  // Calls of the key function per item when a fold of `count` items is updated.
  keyCallsPerItemOnUpdate(count) {
    fresh();
    let calls = 0;
    const items = Array.from({ length: count }, (_, i) => `k${i}`);
    const tree = () => svg([HATS.forEach('dots')(items)((k) => { calls++; return k; })(() => HATS.elem(Circle)([HATS.staticNum('r')(1)])([]))]);
    render(tree());
    calls = 0;
    render(tree());
    return { perItem: calls / count, drawn: document.querySelectorAll('circle').length };
  },

  // A template whose root is not one element: a fold, and two trees appended.
  templateRootIsNotAnElement() {
    fresh();
    const Group = Element.Group.value;
    const dot = (id) => HATS.elem(Circle)([HATS.staticStr('id')(id)])([]);
    const tree = (rows) => svg([
      HATS.forEach('rows')(rows)((row) => row.key)((row) =>
        HATS.forEach('cells')(row.cells)((c) => c)((c) => dot(`${row.key}-${c}`))),
      HATS.forEach('pairs')(['p'])((k) => k)((k) => HATS.semigroupTree.append(dot(`${k}-left`))(dot(`${k}-right`))),
    ]);
    const ids = () => Array.from(document.querySelectorAll('circle[id]')).map((el) => el.id);
    render(tree([{ key: 'r1', cells: ['x', 'y'] }, { key: 'r2', cells: ['z'] }]));
    const first = ids();
    const kept = document.getElementById('r1-y');
    render(tree([{ key: 'r1', cells: ['y', 'w'] }]));
    return { first, second: ids(), keptIsTheSameNode: kept === document.getElementById('r1-y') };
  },

  // ---- Hylograph 2.0, phase 2: the alphabet --------------------------------

  // A kept item whose template gives another kind of element this time.
  itemKindChanges() {
    fresh();
    const tree = (kind) => svg([HATS.forEach('marks')(['a'])((k) => k)(() => HATS.elem(kind)([HATS.staticNum('x')(1)])([]))]);
    render(tree(Circle));
    render(tree(Element.Rect.value));
    const afterChange = drawn();
    render(tree(Element.Rect.value));
    return [afterChange, drawn()];
  },

  // Two folds of one name under one parent: what the console is told.
  sharedFoldNameWarnings() {
    fresh();
    const warnings = [];
    const warn = console.warn;
    console.warn = (message) => warnings.push(String(message).includes('two folds named "dots"'));
    const fold = () => HATS.forEach('dots')(['a'])((k) => k)(() => HATS.elem(Circle)([])([]));
    try {
      render(svg([fold(), fold()]));
      render(svg([fold(), fold()]));
      render(svg([fold(), HATS.elem(Element.Group.value)([])([fold()])]));
    } finally { console.warn = warn; }
    return warnings;
  },

  // ---- Hylograph 2.0, phase 3: the scene -----------------------------------

  // An update transition interrupted half-way by another draw. The new
  // transition starts from where the old one had got to, as the
  // interpreter knows it: the attribute in the document is overwritten
  // first, to show that it is not read.
  interruptedUpdate() {
    fresh();
    const gup = { enter: noPhase, update: phase([], 100), exit: noPhase };
    const circle = () => document.querySelector('circle');
    render(dots(['a'], [HATS.staticNum('r')(2)], gup));
    const first = render(dots(['a'], [HATS.staticNum('r')(4)], gup));
    tickOnce(first, 50);
    const halfWay = circle().getAttribute('r');
    circle().setAttribute('r', '999');
    const second = render(dots(['a'], [HATS.staticNum('r')(10)], gup));
    tickOnce(second, 50);
    const afterInterrupt = circle().getAttribute('r');
    // The first transition is still being ticked by whoever held it.
    tickToTheEnd(first);
    const oldOneTicked = circle().getAttribute('r');
    tickToTheEnd(second);
    return { halfWay, afterInterrupt, oldOneTicked, atTheEnd: circle().getAttribute('r') };
  },

  // An item is leaving; its key comes back before the exit ends; the exit
  // is then ticked to its end by whoever held it. The item stays.
  keyReturnsDuringExit() {
    fresh();
    const gup = { enter: noPhase, update: noPhase, exit: phase([HATS.staticNum('r')(0)], 100) };
    render(dots(['a'], [HATS.staticNum('r')(4)], gup));
    const element = document.querySelector('circle');
    const leaving = render(dots([], [HATS.staticNum('r')(4)], gup));
    tickOnce(leaving, 50);
    const whileLeaving = element.getAttribute('r');
    render(dots(['a'], [HATS.staticNum('r')(4)], gup));
    tickToTheEnd(leaving);
    return { whileLeaving, sameElement: element === document.querySelector('circle'), stillThere: element.isConnected, r: element.getAttribute('r') };
  },

  // An exit that ends is forgotten: later draws do nothing about it.
  exitEndsAndIsForgotten() {
    fresh();
    const gup = { enter: noPhase, update: noPhase, exit: phase([HATS.staticNum('r')(0)], 100) };
    render(dots(['a', 'b'], [HATS.staticNum('r')(4)], gup));
    tickToTheEnd(render(dots(['b'], [HATS.staticNum('r')(4)], gup)));
    const again = render(dots(['b'], [HATS.staticNum('r')(4)], gup));
    return { drawn: Array.from(document.querySelectorAll('circle')).map((el) => el.getAttribute('data-hats-key')), moving: again.transitions instanceof Maybe.Just };
  },

  // A container that already holds elements when it is first drawn into.
  firstDrawIntoAFullContainer() {
    document.body.innerHTML = '<div id="root"><p id="was-here"></p>text</div>';
    render(div('outer'));
    return Array.from(document.getElementById('root').childNodes).map((node) => node.nodeType === 3 ? node.textContent : node.id);
  },

  // clearContainer, then the same tree: drawn afresh, not patched onto
  // elements that are no longer there.
  clearedThenDrawn() {
    fresh();
    const tree = () => div('outer', [HATS.forEach('items')(['a', 'b'])((k) => k)((k) => div(`item-${k}`))]);
    render(tree());
    Tick.clearContainer('#root')();
    render(tree());
    return drawn().map((d) => d[2].map((child) => child[1].find((a) => a.startsWith('id='))));
  },

  // The page empties the container itself, then the same tree: drawn
  // afresh, not taken for "no change" and left blank.
  emptiedByHandThenDrawn() {
    fresh();
    const tree = () => div('outer', [HATS.forEach('items')(['a', 'b'])((k) => k)((k) => div(`item-${k}`))]);
    render(tree());
    document.getElementById('root').innerHTML = '';
    render(tree());
    return drawn().map((d) => d[2].map((child) => child[1].find((a) => a.startsWith('id='))));
  },

  // Hylograph 2.0, `lazy`: a tree is made only when its function or its
  // argument is not the one it was made from before.
  lazySubtree() {
    fresh();
    let calls = 0;
    const legend = (model) => { calls++; return HATS.elem(Element.Group.value)([HATS.staticStr('id')('legend')])(model.labels.map((label) => HATS.elem(Text)([HATS.staticStr('id')(`l-${label}`), HATS.staticStr('textContent')(label)])([]))); };
    const tree = (model, r) => svg([HATS.elem(Circle)([HATS.staticStr('id')('dot'), HATS.staticNum('r')(r)])([]), HATS.lazy(legend)(model)]);
    const first = { labels: ['a', 'b'] };
    render(tree(first, 1));
    const node = document.getElementById('l-a');
    render(tree(first, 2));
    render(tree(first, 3));
    const sameModel = { calls, r: document.getElementById('dot').getAttribute('r'), kept: document.getElementById('l-a') === node };
    render(tree({ labels: ['a', 'c'] }, 4));
    return { sameModel, newModel: { calls, labels: Array.from(document.querySelectorAll('#legend text')).map((t) => t.textContent), kept: document.getElementById('l-a') === node } };
  },

  // As a fold's template: an item whose datum is the very same value is not
  // made again; one whose datum is new is. No wrapper is drawn round it.
  lazyItems(count) {
    fresh();
    let calls = 0;
    const view = (item) => { calls++; return HATS.elem(Circle)([HATS.staticNum('cx')(item.x), HATS.staticNum('r')(2)])([]); };
    const tree = (items) => svg([HATS.forEach('dots')(items)((item) => item.key)((item) => HATS.lazy(view)(item))]);
    const items = Array.from({ length: count }, (_, i) => ({ key: `k${i}`, x: i }));
    render(tree(items));
    const afterFirst = calls;
    const element = document.querySelector('[data-hats-key=k7]');
    render(tree(items.slice()));
    const afterSame = calls;
    const changed = items.slice();
    changed[7] = { key: 'k7', x: 700 };
    changed.pop();
    changed.unshift({ key: 'new', x: -1 });
    render(tree(changed));
    const keys = Array.from(document.querySelectorAll('svg > *')).map((el) => el.getAttribute('data-hats-key'));
    return {
      afterFirst, afterSame, afterOneChangedOneNew: calls,
      tag: element.localName, parentTag: element.parentNode.localName,
      kept: document.querySelector('[data-hats-key=k7]') === element, cx: element.getAttribute('cx'),
      drawn: keys.length, firstKeys: keys.slice(0, 3), lastKey: keys[keys.length - 1],
    };
  },

  // A lazy item that leaves with an exit phase and comes back: it is drawn
  // as its template says, not left as its exit left it.
  lazyItemReturns() {
    fresh();
    const view = (item) => HATS.elem(Circle)([HATS.staticNum('r')(4)])([]);
    const a = { key: 'a' }, b = { key: 'b' };
    const tree = (items) => svg([HATS.forEachWithGUP('dots')(items)((item) => item.key)((item) => HATS.lazy(view)(item))(
      { enter: noPhase, update: noPhase, exit: phase([HATS.staticNum('r')(0)], 100) })]);
    render(tree([a, b]));
    const result = render(tree([b]));
    tickOnce(result, 50);
    const whileLeaving = document.querySelector('[data-hats-key=a]').getAttribute('r');
    tickToTheEnd(render(tree([a, b])));
    const el = document.querySelector('[data-hats-key=a]');
    return { whileLeaving, r: el && el.getAttribute('r'), drawn: document.querySelectorAll('circle').length };
  },

  // A simulation drag moves the simulation's node, which is the item's
  // datum. The interpreter keeps the datum; nothing is put on the element.
  simulationDrag() {
    fresh();
    let reheats = 0;
    BehaviorApi.registerSimulation('sim')(() => { reheats++; })();
    const first = { key: 'a', x: 10, y: 10, fx: null, fy: null };
    const second = { key: 'a', x: 20, y: 20, fx: null, fy: null };
    const tree = (node) => svg([HATS.forEach('nodes')([node])((n) => n.key)((n) =>
      HATS.withBehaviors([HATS.onDrag(new BehaviorTypes.SimulationDrag('sim'))])(HATS.elem(Circle)([HATS.staticNum('cx')(n.x), HATS.staticNum('r')(5)])([])))]);
    render(tree(first));
    render(tree(second));
    const el = document.querySelector('circle');
    const send = (type, x, y) => el.dispatchEvent(new PointerEvent(type, { bubbles: true, pointerId: 1, clientX: x, clientY: y, button: 0 }));
    send('pointerdown', 20, 20);
    const pinnedAtStart = [second.fx, second.fy];
    send('pointermove', 60, 45);
    const whileDragging = [typeof second.fx, typeof second.fy, second.fx !== 20];
    send('pointerup', 60, 45);
    BehaviorApi.unregisterSimulation('sim')();
    return { pinnedAtStart, whileDragging, released: [second.fx, second.fy], firstUntouched: [first.fx, first.fy], reheated: reheats > 0, onTheElement: '__data__' in el };
  },
};
