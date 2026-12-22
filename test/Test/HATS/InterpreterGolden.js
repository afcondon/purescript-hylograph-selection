import { readFileSync, writeFileSync, existsSync } from 'node:fs';

const path = 'test/golden/hats-interpreters.json';

// The recorded outputs, or null when there are none yet (or UPDATE_GOLDEN is
// set, which records them afresh).
export const readGolden = () => {
  if (process.env.UPDATE_GOLDEN || !existsSync(path)) return null;
  return JSON.parse(readFileSync(path, 'utf8'));
};

export const writeGolden = (entries) => () => {
  writeFileSync(path, JSON.stringify(entries, null, 2) + '\n');
};
