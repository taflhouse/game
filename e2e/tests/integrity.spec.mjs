import { randomUUID } from 'node:crypto';
import { test as base, expect, signIn, clickSquare } from '../fixtures.mjs';
import { createPlayer, addGame } from '../db.mjs';
import { apiFor } from '../api.mjs';

const move = (n) => [[0, n], [1, n]]; // as the app saves them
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
    game_mode: 'multiplayer', moves, total_moves: 4, is_rated: true, ...win,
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

test('a rated game changes both ratings', async ({ newVisitor, db, cleanup }) => {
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

  for (const [page, from, to] of [[host, 'd9', 'c9'], [guest, 'e7', 'g7'], [host, 'f9', 'g9'], [guest, 'e3', 'g3']]) {
    await clickSquare(page, from);
    await clickSquare(page, to);
    await expect((page === host ? guest : host).getByText(`${from}-${to}`)).toBeVisible();
  }
  await guest.getByRole('button', { name: 'Resign', exact: true }).click();
  await expect(host.getByText('Attackers Win!')).toBeVisible();
  await expect.poll(async () => {
    const { rows } = await db.query('SELECT id, rating, games_rated FROM profiles WHERE id = ANY($1)', [[a.id, d.id]]);
    return [a, d].map(({ id }) => rows.find((r) => r.id === id)).map((r) => [Math.round(r.rating), r.games_rated]);
  }).toEqual([[1662, 1], [1338, 1]]);
});
