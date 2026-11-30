// HATS Transitions FFI
// DOM operations for tick-driven transitions

// Set attribute on element (handles textContent specially)
export const setAttribute = el => name => value => () => {
  if (name === 'textContent') {
    el.textContent = value;
  } else if (name.startsWith('xlink:')) {
    el.setAttributeNS('http://www.w3.org/1999/xlink', name, value);
  } else {
    el.setAttribute(name, value);
  }
};

// Remove element from DOM
export const removeElement = el => () => {
  if (el.parentNode) {
    el.parentNode.removeChild(el);
  }
};

// The enter of an element is over: take away the attributes only its enter
// phase named (marked by holdUntilEnterEnds in InterpreterTick.js), and take
// them out of the record of what HATS set. A draw since the enter began
// clears or trims the mark, so what that draw named is kept.
export const endEnterPhase = el => () => {
  const held = el.__hatsEnterOnly;
  if (!held) return;
  delete el.__hatsEnterOnly;
  for (const name of held) {
    removeDrawnAttribute(el, name);
    if (el.__hatsAttributes) el.__hatsAttributes.delete(name);
  }
};

// As in InterpreterTick.js: remove an attribute by the name the tree used.
function removeDrawnAttribute(el, name) {
  if (name === 'textContent') {
    for (const node of Array.from(el.childNodes)) if (node.nodeType === 3) el.removeChild(node);
  } else if (name.startsWith('xlink:')) {
    el.removeAttributeNS('http://www.w3.org/1999/xlink', name.slice(6));
  } else if (name.startsWith('xml:')) {
    el.removeAttributeNS('http://www.w3.org/XML/1998/namespace', name.slice(4));
  } else {
    el.removeAttribute(name);
  }
}
