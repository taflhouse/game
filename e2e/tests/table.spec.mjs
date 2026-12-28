import { test, expect, currentUserId, clickSquare } from '../fixtures.mjs';

test('clocks, chat and a draw offer all stay in view', async ({ newVisitor, db }) => {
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

  for (const [page, from, to] of [[host, 'd9', 'c9'], [guest, 'e7', 'g7'], [host, 'f9', 'g9'], [guest, 'e3', 'g3']]) {
    await clickSquare(page, from);
    await clickSquare(page, to);
    await expect(page.getByText(`${from}-${to}`)).toBeVisible();
    await expect((page === host ? guest : host).getByText(`${from}-${to}`)).toBeVisible();
  }

  // On a phone the chat covers the game, and closes again.
  await guest.getByRole('button', { name: 'Chat', exact: true }).click();
  const chat = (page) => page.locator('.club-chat');
  expect(await chat(guest).boundingBox()).toEqual({ x: 0, y: 0, width: 390, height: 844 });
  await guest.getByPlaceholder('Type a message').fill('Good luck');
  await guest.getByRole('button', { name: 'Send' }).click();
  await expect(chat(guest).getByText('Good luck')).toBeVisible();
  await guest.getByRole('button', { name: 'Close chat' }).click();
  await expect(chat(guest)).toHaveCount(0);

  // On wider screens it sits beside the board and covers nothing.
  await host.getByRole('button', { name: 'Chat', exact: true }).click();
  await expect(chat(host).getByText('Good luck')).toBeVisible();
  await guest.getByRole('button', { name: 'Offer Draw' }).click();
  await expect(host.getByText('Guest offers a draw')).toBeVisible();
  for (const [width, height] of [[1456, 835], [1190, 694], [1024, 768], [820, 1180]]) {
    await host.setViewportSize({ width, height });
    const board = await host.locator('.play-board').boundingBox();
    const box = await chat(host).boundingBox();
    expect(box.x, `${width}x${height}`).toBeGreaterThanOrEqual(board.x + board.width);
    await expect(host.getByRole('button', { name: 'Decline' })).toBeInViewport({ ratio: 1 });
    await expect(chat(host).getByText('Good luck')).toBeInViewport({ ratio: 1 });
    await expect(host.getByPlaceholder('Type a message')).toBeInViewport({ ratio: 1 });
    await host.getByRole('button', { name: 'Decline' }).click({ trial: true }); // nothing on top of it
  }
  await host.getByRole('button', { name: 'Decline' }).click();
  await expect(host.getByText('Guest offers a draw')).toHaveCount(0);

  // A guest keeps their name on the next visit.
  await host.goto('/new-game/multiplayer');
  await expect(host.getByPlaceholder('Enter your name')).toHaveValue('A rather long host name');
});
