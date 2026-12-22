// `traverse` for Effect over an array, as a loop.
export const traverseE = (f) => (items) => () => {
  const out = new Array(items.length);
  for (let i = 0; i < items.length; i++) out[i] = f(items[i])();
  return out;
};

// Are two values the very same value?
export const sameReference = (a) => (b) => a === b;

// The items whose key no earlier item has, in order.
export const firstOfEachKey = (items) => {
  const seen = new Set();
  const out = [];
  for (let i = 0; i < items.length; i++) {
    const key = items[i].key;
    if (!seen.has(key)) { seen.add(key); out.push(items[i]); }
  }
  return out;
};
