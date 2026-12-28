import { randomUUID } from 'node:crypto';
import { test as base, expect, signIn, clickSquare } from '../fixtures.mjs';
import { createPlayer, addGame } from '../db.mjs';
import { apiFor } from '../api.mjs';

// Moves as the app saves them. An attacker and a defender step out and back.
const move = (n) => [[[0, 3], [0, 2]], [[2, 4], [2, 3]], [[0, 2], [0, 3]], [[2, 3], [2, 4]]][n % 4];
/** "d9-c9" on the 9x9 board, as it is saved. */
const played = (text) => text.split('-').map(([file, rank]) => [9 - Number(rank), file.charCodeAt(0) - 97]);
const moves = [0, 1, 2, 3].map(move);

/** Refused by the rule it is meant to meet, and not by some other error. */
const expectRefusal = async (request, reason) => {
  const { ok, data } = await request;
  expect(ok, reason).toBe(false);
  expect(data.message).toContain(reason);
};

const test = base.extend({
  /** Attacker, defender and a stranger, with a way to start and read games. */
  table: async ({ db, cleanup }, use) => {
    const players = [];
    for (let i = 0; i < 3; i++) {
      players.push(await createPlayer(db));
      cleanup.push(players[i].id);
    }
    const [attacker, defender, stranger] = await Promise.all(players.map(apiFor));
    await use({
      attacker, defender, stranger,
      game: (row = {}) => addGame(db, {
        user_id: attacker.id, attacker_id: attacker.id, defender_id: defender.id,
        status: 'active', result_desc: 'in_progress', moves: JSON.stringify(moves), total_moves: 4,
        current_turn: 'attacker', last_move_at: new Date(), rules_version: 2, ...row,
      }),
      read: async (id) => (await db.query('SELECT * FROM games WHERE id = $1', [id])).rows[0],
      rating: async ({ id }) => (await db.query('SELECT rating FROM profiles WHERE id = $1', [id])).rows[0].rating,
    });
  },
});

test('nobody can write themselves a win', async ({ table }) => {
  const { attacker, defender, stranger, game, read, rating } = table;
  const win = { status: 'finished', winner: 'attacker', result_desc: 'defender resigned' };

  for (const extra of [{}, { time_control: 'blitz', attacker_time_remaining_ms: 60000, defender_time_remaining_ms: 60000 }]) {
    const id = await game({ current_turn: 'defender', ...extra });
    await expectRefusal(attacker.update('games', id, win), 'This game is not over');
    await expectRefusal(attacker.update('games', id, { ...win, result_desc: 'defender lost on time' }), 'This game is not over');
    await expectRefusal(attacker.update('games', id, { ...win, winner: null }), 'has not offered a draw');
    await stranger.update('games', id, win);
    expect(await read(id)).toMatchObject({ status: 'active', winner: null });
  }

  const lost = await game({ status: 'finished', winner: 'defender', result_desc: 'attacker resigned' });
  await attacker.update('games', lost, { winner: 'attacker', is_rated: false });
  expect(await read(lost)).toMatchObject({ winner: 'defender', is_rated: true });

  const forged = {
    id: randomUUID(), user_id: attacker.id, attacker_id: attacker.id, defender_id: defender.id, variant: 'tablut',
    game_mode: 'multiplayer', moves, total_moves: 4, is_rated: true, rules_version: 2, ...win,
  };
  await expectRefusal(attacker.insert('games', forged), 'starts from the beginning');
  await expectRefusal(attacker.insert('games', {
    ...forged, status: 'active', winner: null, moves: [], total_moves: 0, current_turn: 'attacker',
  }), 'A game starts when someone joins it');

  await expectRefusal(attacker.update('profiles', attacker.id, { rating: 3000 }), 'permission denied');
  expect(await rating(attacker)).toBe(1500);
  expect((await attacker.update('profiles', attacker.id, { display_name: 'New name' })).ok).toBe(true);
});

test('a turn adds one move, by the player whose turn it is', async ({ table }) => {
  const { attacker, defender, game, read } = table;
  const id = await game({
    time_control: 'blitz', attacker_time_remaining_ms: 60000, defender_time_remaining_ms: 60000,
    last_move_at: new Date(Date.now() - 20000),
  });
  const next = [...moves, move(4)];
  await expectRefusal(defender.update('games', id, { moves: next }), 'not your turn');
  await expectRefusal(attacker.update('games', id, { moves: [...next, move(5)] }), 'adds one move');
  await expectRefusal(attacker.update('games', id, { moves: [...moves.slice(1), move(4), move(5)] }), 'adds one move');
  for (const junk of [{ junk: 'x' }, null, 'x', [[0, 1]], [[0, 1], [0, 19]], [[0, 1], [0, -1]], [[0, 1], [0, 1.5]], [[0, 1], [0, '2']]]) {
    await expectRefusal(attacker.update('games', id, { moves: [...moves, junk] }), 'from one square to another');
  }

  expect((await attacker.update('games', id, {
    moves: next, total_moves: 5, current_turn: 'defender', last_move_at: new Date(Date.now() - 30000),
    attacker_time_remaining_ms: 60000, defender_time_remaining_ms: 1, variant: 'brandubh',
  })).ok).toBe(true);
  const after = await read(id);
  expect(after).toMatchObject({ total_moves: 5, current_turn: 'defender', variant: 'tablut', defender_time_remaining_ms: '60000' });
  expect(Number(after.attacker_time_remaining_ms), 'the 20 seconds are spent').toBeLessThan(43000);
  expect(Date.now() - after.last_move_at.getTime(), 'the move is not backdated').toBeLessThan(5000);
});

test('a move has to be legal, and the board decides who won', async ({ table }) => {
  const { attacker, defender, game, read } = table;
  const win = { status: 'finished', winner: 'attacker', result_desc: 'King captured!' };
  const id = await game();
  for (const illegal of [
    [[0, 3], [2, 2]], [[0, 3], [0, 3]], // not along a line, or nowhere
    [[0, 3], [0, 5]], [[0, 3], [0, 4]], // over another piece, or onto one
    [[2, 4], [2, 3]], [[4, 4], [4, 0]], // the opponent's pieces
    [[1, 1], [1, 2]], [[0, 3], [0, 9]], [[10, 3], [0, 2]], // no piece, or off the board
  ]) {
    await expectRefusal(attacker.update('games', id, { moves: [...moves, illegal] }), 'The rules do not allow that move');
    await expectRefusal(attacker.update('games', id, { moves: [...moves, illegal], ...win }), 'The rules do not allow that move');
  }
  for (const winner of ['attacker', 'defender', null]) {
    await expectRefusal(attacker.update('games', id, { moves: [...moves, move(4)], ...win, winner }), 'This game is not over');
  }
  expect(await read(id)).toMatchObject({ status: 'active', winner: null, total_moves: 4 });

  // The king reaches the edge, whatever his player says about it.
  const escape = ['d9-c9', 'e4-g4', 'f9-g9', 'e5-e4', 'g9-g8', 'e4-c4', 'c9-c8', 'c4-c1'].map(played);
  const before = { moves: JSON.stringify(escape.slice(0, 7)), total_moves: 7, current_turn: 'defender' };
  for (const claim of [{}, win]) {
    const over = await game(before);
    expect((await defender.update('games', over, { moves: escape, ...claim })).ok).toBe(true);
    expect(await read(over)).toMatchObject({ status: 'finished', winner: 'defender', result_desc: 'King escaped!' });
  }
  // He needed a corner in games from before the rules changed.
  const older = await game({ ...before, rules_version: 1 });
  await expectRefusal(defender.update('games', older, { moves: escape, ...win, winner: 'defender' }), 'This game is not over');
  expect((await defender.update('games', older, { moves: escape })).ok).toBe(true);
  expect(await read(older)).toMatchObject({ status: 'active', winner: null });

  // Repeating a position was a draw then, and is now a loss for the defenders.
  const circling = Array.from({ length: 8 }, (_, n) => move(n));
  const almost = { moves: JSON.stringify(circling.slice(0, 7)), total_moves: 7, current_turn: 'defender' };
  for (const [version, winner, result] of [[1, null, 'Draw on repetition'], [2, 'attacker', 'Position repeated three times']]) {
    const repeated = await game({ ...almost, rules_version: version });
    expect((await defender.update('games', repeated, { moves: circling, status: 'finished', winner })).ok).toBe(true);
    expect(await read(repeated)).toMatchObject({ status: 'finished', winner, result_desc: result });
  }
});

test('joining takes the open seat, or both to play the computer unrated', async ({ table }) => {
  const { attacker, defender, stranger, read } = table;
  const create = async () => {
    const id = randomUUID();
    const { ok } = await attacker.insert('games', {
      id, user_id: attacker.id, attacker_id: attacker.id, variant: 'tablut', status: 'waiting', result_desc: 'in_progress',
      game_mode: 'multiplayer', moves: [], total_moves: 0, current_turn: 'attacker', is_rated: true, rules_version: 2,
    });
    expect(ok).toBe(true);
    return id;
  };
  // The opponent would not know that the game had other rules.
  for (const version of [undefined, 1, 3]) {
    await expectRefusal(attacker.insert('games', {
      id: randomUUID(), user_id: attacker.id, attacker_id: attacker.id, variant: 'tablut', status: 'waiting',
      result_desc: 'in_progress', game_mode: 'multiplayer', moves: [], total_moves: 0, current_turn: 'attacker',
      is_rated: true, rules_version: version,
    }), 'The rules have changed');
  }
  const joined = await create();
  await expectRefusal(stranger.update('games', joined, { status: 'cancelled' }), 'Only the player who made this game');
  await expectRefusal(defender.update('games', joined, { status: 'active', defender_id: stranger.id }), 'taking the open seat');
  expect((await defender.update('games', joined, { status: 'active', defender_id: defender.id, attacker_id: defender.id })).ok).toBe(true);
  expect(await read(joined)).toMatchObject({ status: 'active', attacker_id: attacker.id, defender_id: defender.id, is_rated: true });

  const solo = await create();
  expect((await attacker.update('games', solo, { status: 'active', defender_id: attacker.id, defender_name: 'AI' })).ok).toBe(true);
  expect((await attacker.update('games', solo, { moves, total_moves: 4, status: 'finished', winner: 'attacker', is_rated: true })).ok).toBe(true);
  expect(await read(solo)).toMatchObject({ status: 'finished', winner: 'attacker', is_rated: false });
});

test('games end by resigning, by agreement and on time, and are rated once', async ({ table }) => {
  const { attacker, defender, game, read, rating } = table;
  const resigned = await game();
  expect((await defender.update('games', resigned, { status: 'finished', winner: 'attacker', result_desc: 'defender resigned' })).ok).toBe(true);
  // Glicko-2, for two new players.
  expect(await rating(attacker)).toBeCloseTo(1662.31, 1);
  expect(await rating(defender)).toBeCloseTo(1337.69, 1);
  // Players cannot have a game rated, such as one that ended before the guards.
  const old = await game({ status: 'finished', winner: 'attacker' });
  for (const id of [resigned, old]) {
    expect((await attacker.rpc('update_ratings', { p_game_id: id })).ok, 'the app calls this').toBe(true);
    await expectRefusal(attacker.rpc('rate_game', { p_game_id: id }), 'permission denied');
  }
  expect(await rating(attacker)).toBeCloseTo(1662.31, 1);

  const drawn = await game();
  await attacker.update('games', drawn, { draw_offered_by: 'defender' });
  await expectRefusal(attacker.update('games', drawn, { status: 'finished' }), 'has not offered a draw');
  await defender.update('games', drawn, { draw_offered_by: 'defender' });
  expect((await attacker.update('games', drawn, { status: 'finished', draw_offered_by: null })).ok).toBe(true);
  expect(await read(drawn)).toMatchObject({ status: 'finished', winner: null, result_desc: 'Draw agreed' });

  const stale = await game();
  await attacker.update('games', stale, { draw_offered_by: 'attacker' });
  await attacker.update('games', stale, { moves: [...moves, move(4)] });
  expect((await read(stale)).draw_offered_by, 'the offer stands until the reply').toBe('attacker');
  await defender.update('games', stale, { moves: [...moves, move(4), move(5)] });
  await expectRefusal(defender.update('games', stale, { status: 'finished' }), 'has not offered a draw');

  const late = await game({
    time_control: 'blitz', attacker_time_remaining_ms: 5000, defender_time_remaining_ms: 60000,
    last_move_at: new Date(Date.now() - 6000),
  });
  expect((await defender.update('games', late, { status: 'finished', winner: 'defender', result_desc: 'attacker lost on time' })).ok).toBe(true);
  expect(await read(late)).toMatchObject({ winner: 'defender', result_desc: 'attacker lost on time', attacker_time_remaining_ms: '0' });
});

test('a rematch needs the other player\'s offer, and keeps the terms', async ({ table }) => {
  const { attacker, defender, game, read } = table;
  const first = await game({ status: 'finished', winner: 'attacker', time_control: 'blitz', time_per_player_ms: 300000 });
  const rematch = {
    id: randomUUID(), user_id: defender.id, attacker_id: defender.id, defender_id: attacker.id, variant: 'tablut',
    status: 'active', result_desc: 'in_progress', game_mode: 'multiplayer', moves: [], total_moves: 0,
    current_turn: 'attacker', is_rated: true, rules_version: 2, time_control: 'blitz', time_per_player_ms: 300000,
    attacker_time_remaining_ms: 300000, defender_time_remaining_ms: 1,
  };
  await defender.update('games', first, { rematch_offered_by: 'attacker' }); // offering on their behalf
  await expectRefusal(defender.insert('games', rematch), 'accepts a rematch');
  await attacker.update('games', first, { rematch_offered_by: 'attacker' });
  await expectRefusal(defender.insert('games', { ...rematch, time_per_player_ms: 1 }), 'accepts a rematch');
  expect((await defender.insert('games', rematch)).ok).toBe(true);
  expect(await read(rematch.id)).toMatchObject({ attacker_time_remaining_ms: '300000', defender_time_remaining_ms: '300000' });
  await defender.update('games', first, { rematch_game_id: rematch.id });
  expect(await read(first)).toMatchObject({ rematch_game_id: rematch.id, winner: 'attacker' });
  await expectRefusal(defender.insert('games', { ...rematch, id: randomUUID() }), 'accepts a rematch');

  const day = 86400;
  const daily = await game({ status: 'finished', winner: 'attacker', time_control: 'daily', time_per_move_seconds: day });
  await attacker.update('games', daily, { rematch_offered_by: 'attacker' });
  const next = { ...rematch, id: randomUUID(), time_control: 'daily', time_per_player_ms: null, time_per_move_seconds: day };
  expect((await defender.insert('games', { ...next, move_deadline: new Date(0) })).ok).toBe(true);
  expect((await read(next.id)).move_deadline.getTime(), 'a full day for the first move').toBeGreaterThan(Date.now() + (day - 60) * 1000);
});

test('two endings sent at once leave one result, rated once', async ({ table, db }) => {
  const { attacker, defender, game, read } = table;
  const count = 20;
  for (let i = 0; i < count; i++) {
    const id = await game();
    const endings = [
      attacker.update('games', id, { status: 'finished', winner: 'defender', result_desc: 'attacker resigned' }),
      defender.update('games', id, { status: 'finished', winner: 'attacker', result_desc: 'defender resigned' }),
    ];
    for (const { ok } of await Promise.all(endings)) expect(ok, 'the later one is ignored').toBe(true);
    const { winner, result_desc: result } = await read(id);
    expect(result).toBe(winner === 'attacker' ? 'defender resigned' : 'attacker resigned');
    const { rows } = await db.query('SELECT played_side, score FROM rating_history WHERE game_id = $1', [id]);
    expect(Object.fromEntries(rows.map((r) => [r.played_side, r.score])))
      .toEqual({ attacker: winner === 'attacker' ? 1 : 0, defender: winner === 'defender' ? 1 : 0 });
    expect(rows).toHaveLength(2);
  }
  // Games that end together must not overwrite each other's ratings.
  const ids = [];
  for (let i = 0; i < count; i++) ids.push(await game());
  await Promise.all(ids.map((id, i) => i % 2
    ? attacker.update('games', id, { status: 'finished', winner: 'defender', result_desc: 'attacker resigned' })
    : defender.update('games', id, { status: 'finished', winner: 'attacker', result_desc: 'defender resigned' })));
  for (const { id } of [attacker, defender]) {
    const { rows } = await db.query('SELECT rating_before, rating_after FROM rating_history WHERE user_id = $1', [id]);
    const { rows: [profile] } = await db.query('SELECT rating, games_rated FROM profiles WHERE id = $1', [id]);
    expect(profile.games_rated).toBe(2 * count);
    expect(rows).toHaveLength(2 * count);
    // Each game starts from the rating that another one left.
    expect(rows.map((r) => r.rating_before).sort()).toEqual(
      [1500, ...rows.map((r) => r.rating_after).filter((x) => x !== profile.rating)].sort());
  }
});

test('games that the server ends get the right winner and are rated', async ({ table, db }) => {
  const { attacker, defender, game, read } = table;
  const rated = async (id) =>
    (await db.query('SELECT 1 FROM rating_history WHERE game_id = $1', [id])).rowCount;
  const past = new Date(Date.now() - 3600e3);

  const blitz = await game({
    time_control: 'blitz', attacker_time_remaining_ms: 5000, defender_time_remaining_ms: 60000, last_move_at: past,
  });
  const daily = await game({
    time_control: 'daily', time_per_move_seconds: 60, move_deadline: past, last_move_at: past, current_turn: 'defender',
  });
  await db.query('SELECT check_game_timeouts()');
  expect(await read(blitz)).toMatchObject({ status: 'finished', winner: 'defender', result_desc: 'Attacker lost on time' });
  expect(await read(daily)).toMatchObject({ status: 'finished', winner: 'attacker', result_desc: 'Defender lost on time' });

  const { rows: [{ id: tournament }] } = await db.query(
    `INSERT INTO tournaments (organizer_id, organizer_name, name, format, variant, status, current_round, forfeit_timeout_minutes)
     VALUES ($1, 'e2e', 'e2e', 'swiss', 'tablut', 'active', 1, 30) RETURNING id`, [attacker.id]);
  try {
    const pair = async (row) => {
      const { rows: [{ id: pairing }] } = await db.query(
        `INSERT INTO tournament_pairings (tournament_id, round_number, player_1_id, player_2_id, player_1_side)
         VALUES ($1, 1, $2, $3, 'attacker') RETURNING id`, [tournament, attacker.id, defender.id]);
      const id = await game({ tournament_id: tournament, tournament_pairing_id: pairing, ...row });
      await db.query('UPDATE tournament_pairings SET game_id = $1 WHERE id = $2', [id, pairing]);
      return { id, result: async () => (await db.query('SELECT result, winner_id FROM tournament_pairings WHERE id = $1', [pairing])).rows[0] };
    };
    for (const { id } of [attacker, defender]) {
      await db.query("INSERT INTO tournament_players (tournament_id, player_id, player_name) VALUES ($1, $2, 'e2e')", [tournament, id]);
    }
    const idle = await pair({ last_move_at: past });
    const left = await pair();
    await db.query('SELECT check_tournament_forfeits()');
    expect(await read(idle.id)).toMatchObject({ status: 'finished', winner: 'defender' });
    expect(await idle.result()).toEqual({ result: 'forfeit_1', winner_id: defender.id });
    expect(await read(left.id)).toMatchObject({ status: 'active' });

    expect((await defender.rpc('leave_tournament', { p_tournament_id: tournament })).ok).toBe(true);
    expect(await read(left.id)).toMatchObject({ status: 'finished', winner: 'attacker', result_desc: 'Forfeit (withdrew from tournament)' });
    expect(await left.result()).toEqual({ result: 'forfeit_2', winner_id: attacker.id });
    for (const id of [blitz, daily, idle.id, left.id]) expect(await rated(id)).toBe(2);
  } finally {
    await db.query('UPDATE games SET tournament_id = NULL, tournament_pairing_id = NULL WHERE tournament_id = $1', [tournament]);
    await db.query('DELETE FROM tournaments WHERE id = $1', [tournament]);
  }
});

/** Glicko-2 for one game, finding the volatility in a simpler, slower way. */
function glicko2([rating, rd, vol, oppRating, oppRd, score]) {
  const scale = 173.7178, tau = 0.5;
  const mu = (rating - 1500) / scale, phi = rd / scale, phiJ = oppRd / scale;
  const g = 1 / Math.sqrt(1 + 3 * phiJ ** 2 / Math.PI ** 2);
  const e = 1 / (1 + Math.exp(-g * (mu - (oppRating - 1500) / scale)));
  const v = 1 / (g * g * e * (1 - e));
  const d2 = (v * g * (score - e)) ** 2;
  const a = Math.log(vol * vol);
  const f = (x) => Math.exp(x) * (d2 - phi ** 2 - v - Math.exp(x)) / (2 * (phi ** 2 + v + Math.exp(x)) ** 2) - (x - a) / tau ** 2;
  // After a big upset f has a second, absurd root. The right one is near a.
  let low = a, high = a;
  while (f(low) < 0) low -= 0.01;
  while (f(high) > 0) high += 0.01;
  for (let i = 0; i < 100; i++) {
    const mid = (low + high) / 2;
    if (f(mid) > 0) low = mid; else high = mid;
  }
  const newVol = Math.exp(low / 2);
  const newPhi = 1 / Math.sqrt(1 / (phi ** 2 + newVol ** 2) + 1 / v);
  return { rating: (mu + newPhi ** 2 * g * (score - e)) * scale + 1500, rd: newPhi * scale, vol: newVol };
}

test('ratings are right for any two players', async ({ db }) => {
  // The same cases every run, so that a failure can be repeated.
  let seed = 1;
  const random = (low, high) => {
    seed = (seed * 48271) % 2147483647;
    return low + (high - low) * (seed / 2147483647);
  };
  const cases = Array.from({ length: 5000 }, (_, i) => [
    random(100, 3500), random(25, 350), random(0.03, 0.12), random(100, 3500), random(25, 350), (i % 3) / 2]);
  await db.query("SET statement_timeout = '20s'"); // a search that never ends should fail here
  const { rows } = await db.query(
    `SELECT new.* FROM unnest($1::float8[], $2::float8[], $3::float8[], $4::float8[], $5::float8[], $6::float8[])
       WITH ORDINALITY AS t(r, rd, vol, opp, opp_rd, score, i), glicko2_update(r, t.rd, t.vol, opp, opp_rd, score) new
     ORDER BY i`, [0, 1, 2, 3, 4, 5].map((column) => cases.map((c) => c[column])));
  expect(rows).toHaveLength(cases.length);
  const wrong = cases.filter((c, i) => {
    const [got, want, score] = [rows[i], glicko2(c), c[5]];
    const moved = got.rating - c[0];
    return !(Math.abs(got.rating - want.rating) < 0.01 && Math.abs(got.rd - want.rd) < 0.01
      && Math.abs(got.vol - want.vol) < 1e-5 && got.rd > 0 && (score === 1 ? moved > 0 : score === 0 ? moved < 0 : true));
  });
  expect(wrong.slice(0, 3), `${wrong.length} wrong`).toEqual([]);
});

test('a rated win on the board changes both ratings', async ({ newVisitor, db, cleanup }) => {
  const [host, guest] = [await newVisitor(), await newVisitor()];
  const [a, d] = [await createPlayer(db), await createPlayer(db)];
  cleanup.push(a.id, d.id);
  for (const [page, player] of [[host, a], [guest, d]]) {
    await page.goto('/');
    await signIn(page, player);
    await expect(page.locator('.nav-account')).toContainText(player.username);
  }
  await host.goto('/new-game/multiplayer');
  await host.getByRole('button', { name: 'Tablut 9x9' }).click();
  await host.getByRole('button', { name: 'Attackers', exact: true }).click();
  await host.getByRole('button', { name: 'Rated', exact: true }).click();
  await host.getByRole('button', { name: 'Create', exact: true }).click();
  await expect(host.getByText('Share the invite link to start')).toBeVisible();
  let code;
  await expect.poll(async () => {
    const { rows } = await db.query('SELECT invite_code FROM games WHERE attacker_id = $1', [a.id]);
    return (code = rows[0]?.invite_code);
  }).toBeTruthy();
  await guest.goto(`/join/${code}`); // a signed-in player joins at once
  await expect(guest.locator('.play-board')).toBeVisible();
  await expect(host.locator('.play-board')).toBeVisible();

  for (const [page, from, to] of [
    [host, 'd9', 'c9'], [guest, 'e4', 'g4'], [host, 'f9', 'g9'], [guest, 'e5', 'e4'],
    [host, 'g9', 'g8'], [guest, 'e4', 'c4'], [host, 'c9', 'c8'], [guest, 'c4', 'c1'], // the king is out
  ]) {
    await clickSquare(page, from);
    await clickSquare(page, to);
    await expect((page === host ? guest : host).getByText(`${from}-${to}`)).toBeVisible();
  }
  for (const page of [host, guest]) await expect(page.getByText('Defenders Win!')).toBeVisible();
  await expect.poll(async () => {
    const { rows } = await db.query('SELECT id, rating, games_rated FROM profiles WHERE id = ANY($1)', [[a.id, d.id]]);
    return [a, d].map(({ id }) => rows.find((r) => r.id === id)).map((r) => [Math.round(r.rating), r.games_rated]);
  }).toEqual([[1338, 1], [1662, 1]]);
});
