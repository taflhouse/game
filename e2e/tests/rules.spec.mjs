import { readFileSync } from 'node:fs';
import { test, expect } from '../fixtures.mjs';

const read = (name) => readFileSync(new URL(`../${name}`, import.meta.url), 'utf8');

// The unit tests check that games.txt is what the app's own rules say.
test('the database plays by the same rules as the app', async ({ db }) => {
  const lines = read('games.txt').trim().split('\n');
  const endings = new Set(lines.map((line) => line.split(' ').at(-1)));
  expect(endings.size, 'every way for a game to end, and games still going').toBe(9);

  // New games have to use the newest rules that games.txt covers.
  const newest = Math.max(...lines.map((line) => Number(line.split(' ')[2])));
  const { rows: [{ current_version: current }] } = await db.query('SELECT tafl.current_version()');
  expect(current).toBe(newest);

  const { rows } = await db.query(read('games.sql'), [lines]);
  expect(rows.slice(0, 3), `${rows.length} of ${lines.length} differ`).toEqual([]);

  // The comparison itself would notice a wrong result, board or count of moves.
  const spoil = (line, i) => {
    const f = line.split(' ');
    if (i % 3 === 0) f[f.length - 1] = 'attacker:Nothing';
    else if (i % 3 === 1) f[f.length - 2] = f.at(-2).replace('.', 'a');
    else f[f[0] === 'game' ? 4 : 6] += '0';
    return f.join(' ');
  };
  const spoiled = await db.query(read('games.sql'), [lines.slice(0, 90).map(spoil)]);
  expect(spoiled.rows).toHaveLength(90);
});
