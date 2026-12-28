import { test, expect } from '../fixtures.mjs';

test('a tip plays its moves and goes back to the start', async ({ page }) => {
  await page.goto('/learn/tips/the-kings-fork');
  const lit = page.locator('.club-move-current');
  await expect(lit).toHaveCount(0);

  await page.getByRole('button', { name: 'Play the moves' }).click();
  await expect(lit).toContainText('d3–d1');
  await page.getByRole('button', { name: 'Pause the moves' }).click();
  await page.waitForTimeout(3000); // longer than the gap between moves
  await expect(lit).toContainText('d3–d1');
  await page.getByRole('button', { name: 'Play the moves' }).click();
  await expect(lit).toContainText('d1–g1'); // the last of three
  await page.getByRole('button', { name: 'Back to the start' }).click();
  await expect(lit).toHaveCount(0);
  await expect(page.locator('.board-last-move')).toHaveCount(0);

  await page.goto('/learn/tips/raise-a-shield-wall');
  await page.getByRole('button', { name: 'Play the move' }).click();
  await expect(page.locator('.club-piece-taken')).toHaveCount(3);
});

test('the site starts without reaching outside services', async ({ page }) => {
  const outside = [];
  await page.route((url) => !['127.0.0.1', 'localhost'].includes(url.hostname), (route) => {
    if (route.request().resourceType() === 'script') outside.push(route.request().url());
    return route.abort();
  });
  await page.goto('/');
  await expect(page.locator('.club-hero-title')).toBeVisible();
  await expect(page.locator('.nav-account')).toContainText('Sign In');
  expect(outside).toEqual([]);
});

test('the home page plays a game through to the king\'s escape', async ({ page }) => {
  test.setTimeout(60_000);
  await page.goto('/');
  const board = page.locator('.club-hero-figure');
  await expect(board.locator('.board-last-move')).toHaveCount(2);
  await expect(board.locator('.club-confetti')).toHaveCount(1, { timeout: 40_000 });
  await expect(board.locator('.club-piece-taken')).toHaveCount(2);
  await board.getByRole('button', { name: 'Pause the game' }).click();
  await board.getByRole('button', { name: 'Back to the start' }).click();
  await expect(board.locator('.club-piece-taken')).toHaveCount(0);
  await expect(board.locator('.board-last-move')).toHaveCount(0);
});

test.describe('on a device in dark mode', () => {
  test.use({ colorScheme: 'dark' });
  const html = (page) => page.locator('html');
  const tip = (page) => page.locator('.theme-tip');

  test('the site starts light and points out the theme button once', async ({ page }) => {
    await page.goto('/');
    await expect(tip(page)).toBeVisible();
    await expect(html(page)).not.toHaveClass(/dark/);
    await tip(page).getByRole('button', { name: 'Got it' }).click();
    await expect(tip(page)).toHaveCount(0);

    await page.reload();
    await expect(page.locator('.theme-switch-btn')).toBeVisible();
    await expect(page.locator('.club-hero-title')).toBeVisible();
    await expect(tip(page)).toHaveCount(0);
    await expect(html(page)).not.toHaveClass(/dark/);
  });

  test('the theme button goes from light to dark to the device\'s setting', async ({ page }) => {
    await page.goto('/');
    await expect(tip(page)).toBeVisible();
    await page.getByTitle('Light theme').click();
    await expect(html(page)).toHaveClass(/dark/);
    await expect(tip(page)).toHaveCount(0);
    await page.getByTitle('Dark theme').click();

    await page.reload(); // the choice to match the device is remembered
    await expect(page.getByTitle('Match system')).toBeVisible();
    await expect(html(page)).toHaveClass(/dark/);
    await page.emulateMedia({ colorScheme: 'light' });
    await expect(html(page)).not.toHaveClass(/dark/);
  });
});

test('the boards page shows every board, and a card opens its page', async ({ page }) => {
  await page.goto('/learn/boards');
  await expect(page.locator('#saved-page')).toHaveCount(0);
  const cards = page.locator('.club-gallery-card');
  await expect(cards).toHaveCount(9);
  const tablut = cards.filter({ has: page.getByRole('link', { name: 'Tablut' }) });
  await expect(tablut).toContainText('Any edge square');
  await expect(tablut).toContainText('Two attackers');
  await expect(cards.filter({ has: page.getByRole('link', { name: 'Copenhagen' }) })).toContainText('Four attackers');
  // The link covers the whole card, picture included.
  const picture = tablut.locator('.club-board');
  await picture.scrollIntoViewIfNeeded();
  const box = await picture.boundingBox();
  await page.mouse.click(box.x + box.width / 2, box.y + box.height / 2);
  await expect(page).toHaveURL('/learn/boards/tablut');
  await page.goBack();
  await page.getByRole('button', { name: 'Play Tablut' }).click();
  await expect(page).toHaveURL('/new-game');
});

test('the Tablut page links to the story of its rules', async ({ page }) => {
  await page.goto('/learn/boards/tablut');
  await expect(page.locator('#saved-page')).toHaveCount(0);
  await page.getByRole('link', { name: 'How the Tablut rules were recovered' }).click();
  await expect(page).toHaveURL('/learn/history');
  await expect(page.getByRole('heading', { name: 'Back to the Latin' })).toBeVisible();
});

test.describe('on a phone', () => {
  test.use({ viewport: { width: 390, height: 844 } });

  // Each page with something on it to wait for.
  const pages = {
    '/': '.club-hero-title',
    '/learn': '#lessons-title',
    '/learn/beginner/movement': '.play-board',
    '/learn/tips': '#tips-title',
    '/learn/tips/the-kings-fork': '.club-board',
    '/learn/boards': '.club-tab-active',
    '/learn/boards/alea-evangelii': '#board-title',
    '/tournaments': '#host-title',
    '/ladder': '#ladder-title',
    '/new-game/multiplayer': 'input[placeholder="Enter your name"]',
  };

  test('no page scrolls sideways', async ({ page }) => {
    for (const [path, ready] of Object.entries(pages)) {
      await page.goto(path);
      await expect(page.locator(ready).first(), path).toBeVisible();
      const extra = await page.evaluate(() => Math.max(
        ...[document.documentElement, document.querySelector('#app-scroll')].map((e) => e.scrollWidth - e.clientWidth)));
      expect.soft(extra, `${path} is wider than the screen`).toBeLessThanOrEqual(0);
    }
  });

  test('the board fits beside the evaluation bar', async ({ page }) => {
    await page.goto('/new-game/practice');
    await page.getByRole('button', { name: 'Tablut 9x9' }).click();
    await page.getByRole('button', { name: 'Start', exact: true }).click();
    const box = await page.locator('.play-board').boundingBox();
    expect(box.x).toBeGreaterThanOrEqual(0);
    expect(box.x + box.width).toBeLessThanOrEqual(390);
  });
});
