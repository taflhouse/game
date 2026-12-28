import { addGame, createPlayer } from '../db.mjs';
import { test, expect, signIn, currentUserId } from '../fixtures.mjs';

const openYourGames = async (page) => {
  await page.locator('.nav-account .nav-label').click();
  await page.getByRole('button', { name: 'Your Games', exact: true }).click();
};

test('signing in brings up the player\'s games without a reload', async ({ page, db, player }) => {
  await addGame(db, { attacker_id: player.id, winner: 'attacker' });
  await addGame(db, { defender_id: player.id, winner: 'attacker' });
  const waiting = await addGame(db, { attacker_id: player.id, status: 'waiting', result_desc: 'in_progress' });

  await page.goto('/');
  await signIn(page, player);
  await openYourGames(page);
  await expect(page.locator('tbody tr')).toHaveCount(3);

  // One win and one loss. The waiting game doesn't count.
  await page.locator('.nav-account .nav-label').click();
  await page.getByRole('button', { name: 'Profile', exact: true }).click();
  await expect(page.getByText('50%', { exact: true })).toBeVisible();

  // A game cancelled since then drops off the list.
  await db.query(`UPDATE games SET status = 'cancelled' WHERE id = $1`, [waiting]);
  await openYourGames(page);
  await expect(page.locator('tbody tr')).toHaveCount(2);
});

test('a guest who signs in keeps the games saved in the browser', async ({ page, player, cleanup }) => {
  await page.goto('/');
  await expect(page.locator('.nav-account')).toContainText('Sign In');
  await page.evaluate(async () => {
    const game = (variant) => ({
      variant, winner: 'defender', result_desc: 'e2e', game_mode: 'ai', ai_side: 'attacker', ai_depth: 1,
      total_moves: 1, moves: [], played_at: new Date().toISOString(),
    });
    localStorage.setItem('taflhouse_local_games', JSON.stringify([game('line'), game('lewis')]));
    await globalThis.supabase.auth.signInAnonymously();
  });
  const guest = await currentUserId(page);
  expect(guest).toBeTruthy();
  cleanup.push(guest);
  await page.reload();

  await signIn(page, player); // also checks that the account name replaces the guest's
  await openYourGames(page);
  await expect(page.locator('tbody tr')).toHaveCount(2);
  expect(await page.evaluate(() => localStorage.getItem('taflhouse_local_games'))).toBeNull();
});

test('a game keeps the rules it was played under', async ({ page, db, player, cleanup }) => {
  const opponent = await createPlayer(db);
  cleanup.push(opponent.id);
  // In the last move the king reaches the edge, where Tablut ends since version 2.
  const at = ([file, rank]) => [9 - Number(rank), 'abcdefghi'.indexOf(file)];
  const moves = ['a6 d6', 'g5 g1', 'h5 h1', 'f5 f8', 'f1 f7', 'e5 g5', 'f7 f6', 'g5 g1']
    .map((move) => move.split(' ').map(at));
  const game = {
    attacker_id: player.id, defender_id: opponent.id, attacker_name: 'One', defender_name: 'Two', status: 'active', result_desc: 'in_progress',
    moves: JSON.stringify(moves), total_moves: moves.length,
  };
  const before = await addGame(db, game); // as rows were before the column was added
  const now = await addGame(db, { ...game, rules_version: 2 });

  await page.goto('/');
  await signIn(page, player);
  await page.goto(`/play/${before}`);
  await expect(page.getByText(/^Your turn/)).toBeVisible();
  await page.goto(`/play/${now}`);
  await expect(page.getByText('Defenders Win!')).toBeVisible();

  await page.goto(`/games/${now}`);
  await expect(page.getByRole('heading', { name: 'Tablut 9x9' })).toBeVisible();
});
