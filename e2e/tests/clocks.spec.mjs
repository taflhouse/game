import { test, expect, currentUserId } from '../fixtures.mjs';

test('a long name leaves both clocks in view', async ({ newVisitor, db }) => {
  const host = await newVisitor();
  const guest = await newVisitor();
  await guest.setViewportSize({ width: 390, height: 844 });

  await host.goto('/new-game/multiplayer');
  await host.getByRole('button', { name: 'Tablut 9x9' }).click();
  await host.getByRole('button', { name: 'Attackers', exact: true }).click();
  await host.getByRole('button', { name: 'Blitz', exact: true }).click();
  await host.getByPlaceholder('Enter your name').fill('A rather long host name');
  await host.getByRole('button', { name: 'Create', exact: true }).click();
  await expect(host.getByText('Share the invite link to start')).toBeVisible();

  const hostId = await currentUserId(host);
  let code;
  await expect.poll(async () => {
    const { rows } = await db.query('SELECT invite_code FROM games WHERE attacker_id = $1', [hostId]);
    return (code = rows[0]?.invite_code);
  }).toBeTruthy();
  await guest.goto(`/join/${code}`);
  await guest.getByPlaceholder('Your name').fill('Guest');
  await guest.locator('form').getByRole('button', { name: 'Join', exact: true }).click();

  for (const page of [host, guest]) {
    const times = page.locator('.club-game-head .tabular-nums');
    await expect(times).toHaveCount(2);
    const head = await page.locator('.club-game-head').boundingBox();
    for (const time of await times.all()) {
      const box = await time.boundingBox();
      expect(box.x + box.width).toBeLessThanOrEqual(head.x + head.width);
      const name = await time.locator('xpath=preceding-sibling::span').boundingBox();
      expect(name.x + name.width).toBeLessThan(box.x);
    }
  }
});
