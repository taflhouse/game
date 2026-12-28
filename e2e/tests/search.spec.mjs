import { readFileSync } from 'node:fs';
import { test, expect } from '../fixtures.mjs';

const SITE = 'https://taflhouse.com';

test('every page in the sitemap has its own HTML', async ({ request }) => {
  const sitemap = await (await request.get('/sitemap.xml')).text();
  const paths = [...sitemap.matchAll(/<loc>(.*?)<\/loc>/g)].map(([, url]) => url.replace(SITE, ''));
  expect(paths).toEqual(expect.arrayContaining(['/', '/learn', '/learn/boards/tablut', '/learn/history', '/learn/beginner/movement', '/tournaments']));

  const titles = new Set();
  for (const path of paths) {
    const response = await request.get(path, { maxRedirects: 0 });
    expect(response.status(), path).toBe(200);
    const html = await response.text();
    expect(html, path).toContain(`<link rel="canonical" href="${SITE}${path}">`);
    expect(html.match(/<h1/g), path).toHaveLength(1);
    expect(html, path).not.toContain('noindex');
    titles.add(html.match(/<title>(.*?)<\/title>/)[1]);
  }
  expect(titles.size).toBe(paths.length);
  expect(await (await request.get('/robots.txt')).text()).toContain(`${SITE}/sitemap.xml`);
});

test('unknown addresses are 404s and the app\'s own are not', async ({ request }) => {
  for (const path of ['/nonsense', '/learn/nonsense', '/learn/tips/nonsense']) {
    expect((await request.get(path)).status(), path).toBe(404);
  }
  for (const path of ['/sign-in', '/sign-up', '/new-game', '/new-game/ai', '/join', '/join/abc123', '/play/x', '/games/x',
    '/player/someone', '/profile', '/profile/edit', '/your-games', '/ladder', '/tournaments/new', '/tournaments/join/abc']) {
    const response = await request.get(path);
    expect(response.status(), path).toBe(200);
    expect(await response.text(), path).toContain('noindex');
  }
});

test('Cloudflare is set up for saved pages', () => {
  for (const name of ['production', 'staging']) {
    expect(readFileSync(new URL(`../../wrangler.${name}.toml`, import.meta.url), 'utf8')).toContain('not_found_handling = "404-page"');
  }
});

test.describe('without scripts', () => {
  test.use({ javaScriptEnabled: false });

  test('the public pages can be read and followed', async ({ browser, baseURL }) => {
    const page = await (await browser.newContext({ javaScriptEnabled: false, baseURL })).newPage();
    await page.goto('/');
    await expect(page.getByRole('heading', { level: 1 })).toHaveText('Play tafl online');
    await page.getByRole('link', { name: 'Learn', exact: true }).click();
    await page.getByRole('link', { name: 'Boards and rules', exact: true }).first().click();
    await page.getByRole('link', { name: 'Tablut', exact: true }).click();
    await expect(page).toHaveTitle('Tablut rules, 9×9 | Taflhouse');
    await expect(page.getByRole('heading', { level: 1 })).toHaveText('Tablut');
    await expect(page.getByRole('heading', { name: 'Capturing the king' })).toBeVisible();
    await page.getByRole('link', { name: 'History', exact: true }).first().click();
    await expect(page.getByRole('heading', { level: 1 })).toHaveText('The history of tafl');
    await page.context().close();
  });
});

test('links change the page without a reload, and open new tabs', async ({ page, context }) => {
  await page.goto('/');
  await page.evaluate(() => { globalThis.stillHere = true; });
  await page.getByRole('link', { name: 'Learn', exact: true }).click();
  await expect(page).toHaveTitle('Learn to play tafl and Hnefatafl | Taflhouse');
  await expect(page).toHaveURL('/learn');
  await page.getByRole('link', { name: /How Pieces Move/ }).click();
  await expect(page).toHaveTitle('How Pieces Move: Tablut tutorial | Taflhouse');
  expect(await page.evaluate(() => globalThis.stillHere)).toBe(true);
  await page.goBack();
  await expect(page).toHaveTitle('Learn to play tafl and Hnefatafl | Taflhouse');

  const [tab] = await Promise.all([
    context.waitForEvent('page'),
    page.getByRole('link', { name: 'Tournaments', exact: true }).first().click({ modifiers: ['ControlOrMeta'] }),
  ]);
  await expect(tab).toHaveURL('/tournaments');
  await expect(page).toHaveURL('/learn');
});

test.describe('before the app has loaded', () => {
  // Holds the app back until the test lets it go.
  async function openSaved(browser, baseURL, path) {
    const page = await (await browser.newContext({ baseURL })).newPage();
    let release;
    const held = new Promise((resolve) => { release = resolve; });
    await page.route('**/app.wasm', async (route) => { await held; await route.continue(); });
    await page.goto(path, { waitUntil: 'commit' });
    await expect(page.locator('#saved-page h1')).toBeVisible();
    await page.waitForFunction(() => globalThis.setPageMeta);
    return { page, start: async () => { release(); await expect(page.locator('#saved-page')).toHaveCount(0); } };
  }

  test('scrolling carries over', async ({ browser, baseURL }) => {
    const { page, start } = await openSaved(browser, baseURL, '/');
    // Games being played in other tests would add a section to the page.
    await page.route('**/rest/v1/games?*', (route) => route.fulfill({ json: [] }));
    // Text moves a little when its fonts arrive, so scroll after that.
    await page.waitForFunction(() => document.fonts.status === 'loaded' && [...document.fonts].some((f) => f.status === 'loaded'));
    await page.locator('#saved-page #app-scroll').evaluate((el) => el.scrollTo(0, 500));
    const height = () => page.locator('#app-scroll').evaluate((el) => el.scrollHeight);
    const saved = await height();
    await start();
    expect(await height()).toBe(saved); // nothing jumps
    expect(await page.locator('#app-scroll').evaluate((el) => el.scrollTop)).toBe(500);
    await page.context().close();
  });

  test('an early press on New game works', async ({ browser, baseURL }) => {
    const { page, start } = await openSaved(browser, baseURL, '/');
    await page.locator('#saved-page').getByRole('button', { name: 'New game', exact: true }).first().click();
    await start();
    await expect(page).toHaveURL('/new-game');
    await page.context().close();
  });

  test('an invite code typed early is used', async ({ browser, baseURL }) => {
    const { page, start } = await openSaved(browser, baseURL, '/');
    await page.locator('#saved-page').getByLabel('Invite code').fill('abc12345');
    await page.locator('#saved-page form').getByRole('button', { name: 'Join', exact: true }).click();
    await start();
    await expect(page).toHaveURL(/\/join\/abc12345/);
    await page.context().close();
  });

  test('an opened lesson stays open', async ({ browser, baseURL }) => {
    const { page, start } = await openSaved(browser, baseURL, '/learn/beginner/movement');
    await page.locator('#saved-page summary').click();
    await start();
    await expect(page.locator('.club-lesson-text')).toHaveAttribute('open', '');
    await page.context().close();
  });
});
