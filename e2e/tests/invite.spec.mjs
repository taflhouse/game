import { test, expect, currentUserId, clickSquare } from '../fixtures.mjs';

test('two guests meet by invite code and a move reaches the other board, then one resigns', async ({ newVisitor, db }) => {
  const host = await newVisitor();
  const guest = await newVisitor();

  await host.goto('/new-game/multiplayer');
  await host.getByRole('button', { name: 'Tablut 9x9' }).click();
  await host.getByRole('button', { name: 'Attackers', exact: true }).click();
  await host.getByPlaceholder('Enter your name').fill('Host');
  await host.getByRole('button', { name: 'Create', exact: true }).click();
  await expect(host.getByText('Share the invite link to start')).toBeVisible();

  const hostId = await currentUserId(host);
  expect(hostId).toBeTruthy();
  let code;
  await expect.poll(async () => {
    const { rows } = await db.query('SELECT invite_code FROM games WHERE attacker_id = $1', [hostId]);
    return (code = rows[0]?.invite_code);
  }).toBeTruthy();

  const { rows: [game] } = await db.query('SELECT rules_version FROM games WHERE attacker_id = $1', [hostId]);
  expect(game.rules_version).toBe(2);

  await guest.goto('/');
  await guest.getByLabel('Invite code').fill(` ${code.toUpperCase()} `); // as pasted from a message
  await guest.locator('form').getByRole('button', { name: 'Join', exact: true }).click();
  await guest.getByPlaceholder('Your name').fill('Guest');
  await guest.locator('form').getByRole('button', { name: 'Join', exact: true }).click();

  await expect(guest.locator('.play-board')).toBeVisible();
  await expect(host.locator('.play-board')).toBeVisible();

  const before = await host.locator('.play-board').boundingBox();
  await clickSquare(host, 'd9');
  await clickSquare(host, 'c9');
  await expect(guest.getByText('1. A d9-c9')).toBeVisible();

  await clickSquare(guest, 'e7');
  await clickSquare(guest, 'g7');
  await expect(host.getByText('2. D e7-g7')).toBeVisible();
  await expect(host.getByText('vs Guest')).toBeVisible();
  expect(await host.locator('.play-board').boundingBox(), 'the board stays put').toEqual(before);

  // The winner gets confetti, for a few seconds.
  await host.getByRole('button', { name: 'Resign', exact: true }).click();
  await expect(guest.locator('.club-confetti')).toHaveCount(1);
  await expect(host.getByText('Defenders Win!')).toBeVisible();
  await expect(host.locator('.club-confetti')).toHaveCount(0);
  await expect(guest.locator('.club-confetti')).toHaveCount(0);

  // A rematch opens on both boards, with the sides swapped.
  const finished = guest.url();
  await host.getByRole('button', { name: 'Rematch', exact: true }).click();
  // A double click must not make two games. (dblclick() would wait in between.)
  await guest.getByRole('button', { name: 'Accept Rematch' }).evaluate((b) => { b.click(); b.click(); });
  for (const page of [guest, host]) {
    await expect(page).not.toHaveURL(finished);
    await expect(page.locator('.play-board')).toBeVisible();
  }
  expect(host.url()).toBe(guest.url());
  const { rows: [{ count }] } = await db.query(
    'SELECT count(*)::int FROM games WHERE attacker_id = $1 OR defender_id = $1', [await currentUserId(guest)]);
  expect(count, 'the first game and its rematch').toBe(2);
  await clickSquare(guest, 'd9');
  await clickSquare(guest, 'c9');
  await expect(host.getByText('1. A d9-c9')).toBeVisible();
});
