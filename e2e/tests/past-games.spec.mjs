import { addGame } from '../db.mjs';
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
