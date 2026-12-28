import { test, expect } from '../fixtures.mjs';
import { addGame } from '../db.mjs';

// A subscription that throws leaves the app spinning, which freezes the page.
test('opening the home page twice in a row keeps one working list of live games', async ({ page, db, player }) => {
  await page.goto('/learn');
  await expect(page.locator('#saved-page')).toHaveCount(0);
  await page.evaluate(() => {
    globalThis.failures = [];
    const subscribe = globalThis.subscribePostgresChanges;
    globalThis.subscribePostgresChanges = (...args) => {
      try { return subscribe(...args); } catch (e) { failures.push(e.message); throw e; }
    };
  });
  await page.locator('.navbar-brand').first().evaluate((el) => { el.click(); el.click(); el.click(); });
  await expect(page).toHaveURL('/');
  await expect.poll(() => page.evaluate(() => supabase.getChannels().filter((c) => c.topic.includes('lounge')).map((c) => c.state)))
    .toEqual(['joined']);
  expect(await page.evaluate(() => failures)).toEqual([]);

  const name = `Live ${player.id.slice(0, 8)}`;
  await addGame(db, { user_id: player.id, attacker_id: player.id, attacker_name: name, status: 'active', result_desc: 'in_progress', last_move_at: new Date() });
  await expect(page.getByText(name).first()).toBeVisible();
});
