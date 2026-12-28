import { test as base, expect } from '@playwright/test';
import { connect, createPlayer, removePlayers } from './db.mjs';

export { expect };

// Public pages show saved HTML until the app has drawn them. Tests are about
// the app, so wait for it.
function waitForApp(page) {
  for (const name of ['goto', 'reload']) {
    const open = page[name].bind(page);
    page[name] = async (...args) => {
      const response = await open(...args);
      await expect(page.locator('#saved-page')).toHaveCount(0);
      return response;
    };
  }
  return page;
}

export const test = base.extend({
  page: async ({ page }, use) => use(waitForApp(page)),
  db: async ({}, use) => {
    const db = await connect();
    await use(db);
    await db.end();
  },
  /** User ids to delete, with their games, when the test ends. */
  cleanup: async ({ db }, use) => {
    const ids = [];
    await use(ids);
    await removePlayers(db, ids);
  },
  /** Opens a separate browser session, and deletes the guest it signs in as. */
  newVisitor: async ({ browser, cleanup }, use) => {
    const pages = [];
    await use(async () => {
      const page = waitForApp(await (await browser.newContext()).newPage());
      pages.push(page);
      return page;
    });
    for (const page of pages) {
      const id = await currentUserId(page).catch(() => undefined);
      if (id) cleanup.push(id);
      await page.context().close();
    }
  },
  player: async ({ db, cleanup }, use) => {
    const player = await createPlayer(db);
    cleanup.push(player.id);
    await use(player);
  },
});

export async function signIn(page, player) {
  await page.locator('.nav-account').getByText('Sign In').click();
  await page.locator('input[type=email]').fill(player.email);
  // The redraw after one field changes blanks the next for a moment if it was
  // filled at once, and the form then won't submit. Leave a person's pause.
  await page.waitForTimeout(150);
  await page.locator('input[type=password]').fill(player.password);
  await page.waitForTimeout(150);
  await page.locator('input[type=password]').press('Enter');
  await expect(page.locator('.nav-account')).toContainText(player.username);
}

/** The signed-in user's id, guests included. */
export const currentUserId = (page) =>
  page.evaluate(async () => (await globalThis.supabase.auth.getSession()).data.session?.user.id);

/** Click a square, given as "d3", on the board being played. */
export async function clickSquare(page, square) {
  const targets = page.locator('.play-board svg rect[fill=transparent]');
  const n = Math.sqrt(await targets.count());
  const column = square.charCodeAt(0) - 'a'.charCodeAt(0);
  await targets.nth((n - Number(square.slice(1))) * n + column).click();
}
