// `traverse` for Effect over an array, as a loop.
export const traverseE = (f) => (items) => () => {
  const out = new Array(items.length);
  for (let i = 0; i < items.length; i++) out[i] = f(items[i])();
  return out;
};
