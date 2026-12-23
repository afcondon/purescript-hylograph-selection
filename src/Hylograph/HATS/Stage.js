// What the DOM backend keeps between draws. None of it is on the elements:
// the scene last drawn into a container is in one table, and what has
// happened to an element since it was drawn (a move part-way, an attribute
// an enter is holding, an exit that has ended) is in another. The
// interpreter never reads an attribute, a key or a tag back from the DOM.

// container element -> the scene drawn into it (an Array (Drawn Element))
const stages = new WeakMap();

// Anything that changes what an element shows without a draw (a move
// begun, a tick, an enter or exit ending) advances this. A stage records
// where it stood when last brought up to date; while it has not moved on,
// and no form control is being watched, what was drawn is what is there.
let happenings = 0;
let controls = 0;

export const readStage = (container) => () => {
  const stage = stages.get(container);
  if (stage === undefined) return null;
  // A page that empties the container itself (innerHTML = '', replaceChildren)
  // has thrown the drawing away: forget the scene, so the next draw starts
  // afresh and is not taken for "no change".
  if (stage.scenes.length > 0 && container.childNodes && container.childNodes.length === 0) {
    stages.delete(container);
    return null;
  }
  return { scenes: stage.scenes, settled: stage.asOf === happenings && controls === 0 };
};
export const happeningsSoFar = () => happenings;
export const writeStage = (container) => (asOf) => (scenes) => () => { stages.set(container, { scenes, asOf }); };
export const forgetStage = (container) => () => { stages.delete(container); };
// For code that empties a container itself (clearContainer).
export const forgetStageOf = (container) => { stages.delete(container); };

// element -> what has happened to it since it was last drawn
//   live:  Map name -> the value it shows, where that is not what the tree
//          last said (a move under way, or an attribute an enter holds)
//   moves: Map name -> the number of the move in charge of that attribute.
//          A draw of the attribute, or a later move, takes charge; a move
//          that is no longer in charge writes nothing.
//   held:  Map name -> move number, for attributes an enter is holding
//   phase: the number of the enter or exit in charge of the element
//   gone:  an exit has ended and the element has been removed
const notes = new WeakMap();
const noteOf = (el) => {
  let note = notes.get(el);
  if (!note) {
    note = { live: new Map(), moves: new Map(), held: null, phase: 0, gone: false };
    notes.set(el, note);
  }
  return note;
};

// A handle that is not a DOM element (a canvas's mark) says how it is
// written to: hatsWrite, hatsErase, hatsDiscard.
function writeAttribute(el, name, value) {
  if (el.hatsWrite) {
    el.hatsWrite(name, value);
  } else if (name === 'textContent') {
    el.textContent = value;
  } else if (name.startsWith('xlink:')) {
    el.setAttributeNS('http://www.w3.org/1999/xlink', name, value);
  } else if (name.startsWith('xml:')) {
    el.setAttributeNS('http://www.w3.org/XML/1998/namespace', name, value);
  } else {
    el.setAttribute(name, value);
  }
}

function eraseAttribute(el, name) {
  if (el.hatsErase) {
    el.hatsErase(name);
  } else if (name === 'textContent') {
    for (const node of Array.from(el.childNodes)) if (node.nodeType === 3) el.removeChild(node);
  } else if (name.startsWith('xlink:')) {
    el.removeAttributeNS('http://www.w3.org/1999/xlink', name.slice(6));
  } else if (name.startsWith('xml:')) {
    el.removeAttributeNS('http://www.w3.org/XML/1998/namespace', name.slice(4));
  } else {
    el.removeAttribute(name);
  }
}

// A draw takes charge of an attribute: whatever was moving it stops.
function takeCharge(el, name) {
  const note = notes.get(el);
  if (!note) return;
  note.live.delete(name);
  if (note.moves.has(name)) note.moves.set(name, note.moves.get(name) + 1);
}

// A draw sets an attribute.
export const drawAttribute = (el) => (name) => (value) => () => {
  takeCharge(el, name);
  writeAttribute(el, name, value);
  // A form control's `value` attribute is only where it STARTS: once the
  // user has touched it the attribute no longer moves it. The tree says
  // where the control should be, so the live value is set as well, and
  // remembered, so that `current` can tell when the user has moved it.
  if (name === 'value' && 'value' in el) {
    if (el.value !== value) el.value = value;
    const note = noteOf(el);
    if (note.control === undefined) controls += 1;
    note.control = value;
  }
};

// A draw takes an attribute away.
export const undrawAttribute = (el) => (name) => () => {
  takeCharge(el, name);
  eraseAttribute(el, name);
  if (name === 'value') { const note = notes.get(el); if (note) delete note.control; }
};

// Moves begin on an element. Gives the number of each move (in the order
// given) and the number of the phase now in charge of the element.
//   phase: 0 entering, 1 updating, 2 exiting
//   moves: [{ name, fromText }]   held: [[name, value]]
export const beginMoves = (el) => (phase) => (moves) => (held) => () => {
  happenings += 1;
  const note = noteOf(el);
  const numbers = moves.map((move) => {
    const number = (note.moves.get(move.name) || 0) + 1;
    note.moves.set(move.name, number);
    note.live.set(move.name, move.fromText);
    return number;
  });
  if (phase !== 1) note.phase += 1;
  note.gone = false;
  if (phase === 0 && held.length) {
    note.held = new Map();
    for (const pair of held) {
      const number = (note.moves.get(pair.name) || 0) + 1;
      note.moves.set(pair.name, number);
      note.held.set(pair.name, number);
      note.live.set(pair.name, pair.value);
    }
  }
  return { numbers, phase: note.phase };
};

// A tick writes where a move has got to, if that move is still in charge.
// Says whether it was.
export const tickAttribute = (el) => (name) => (number) => (value) => () => {
  const note = notes.get(el);
  if (!note || note.moves.get(name) !== number) return false;
  writeAttribute(el, name, value);
  note.live.set(name, value);
  happenings += 1;
  return true;
};

// A move has ended: the attribute is where the tree said.
export const endMove = (el) => (name) => (number) => () => {
  const note = notes.get(el);
  if (note && note.moves.get(name) === number) { note.live.delete(name); happenings += 1; }
};

// An enter has ended: what only the enter phase named goes, unless a draw
// has taken charge of it since.
export const endEnter = (el) => () => {
  const note = notes.get(el);
  if (!note || !note.held) return;
  const held = note.held;
  note.held = null;
  happenings += 1;
  for (const [name, number] of held) {
    if (note.moves.get(name) !== number) continue;
    note.live.delete(name);
    eraseAttribute(el, name);
  }
};

// An exit has ended: the element goes, unless it has been kept since (its
// key came back) or another exit has taken over.
export const endExit = (el) => (phase) => () => {
  const note = notes.get(el);
  if (!note || note.phase !== phase) return;
  note.gone = true;
  happenings += 1;
  if (el.hatsDiscard) el.hatsDiscard();
  else if (el.parentNode) el.parentNode.removeChild(el);
};

// An item is kept: an exit that was under way no longer removes it.
export const keepElement = (el) => () => {
  const note = notes.get(el);
  if (!note) return;
  note.phase += 1;
  note.gone = false;
};

// What an element shows that the tree did not last say, and whether its
// exit has ended. The one thing read from an element is a form control's
// value, which the user changes and no draw can know.
export const currentOf = (el) => () => {
  const note = notes.get(el);
  if (!note) return { values: [], gone: false };
  const values = [];
  for (const [name, value] of note.live) values.push({ name, value });
  if (note.control !== undefined && el.value !== note.control) values.push({ name: 'value', value: el.value });
  return { values, gone: note.gone };
};

// The datum of the fold item an element was drawn for. Kept here, for the
// drag behaviour that moves a simulation's node; nothing is put on the
// element.
export const keepDatum = (el) => (datum) => () => { noteOf(el).datum = datum; };
export const datumOf = (el) => { const note = notes.get(el); return note ? note.datum : undefined; };
