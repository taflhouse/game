import { test, expect } from '../fixtures.mjs';

// Just after a deploy, ghc_wasm_jsffi.js can come from a different build than
// app.wasm. Serves such a file for as long as `mixed` says so.
async function serveMixed(page, change, mixed) {
  const count = { loads: 0 };
  await page.route('**/ghc_wasm_jsffi.js', async (route) => {
    count.loads += 1;
    if (!mixed(count.loads)) return route.continue();
    const response = await route.fetch();
    const body = await response.text();
    const changed = body.replace(/^ZC0ZC\w+:/m, change);
    expect(changed).not.toBe(body);
    await route.fulfill({ response, body: changed });
  });
  return count;
}

const changes = {
  'lacks a function': (name) => `gone_${name}`,
  'has one too many': (name) => `extra: () => {},\n${name}`,
};

for (const [what, change] of Object.entries(changes)) {
  test(`the app reloads once when a file from another build ${what}`, async ({ page }) => {
    const count = await serveMixed(page, change, (load) => load === 1);
    await page.goto('/learn/history');
    await expect.poll(() => count.loads).toBe(2);
    await expect.poll(() => page.evaluate(() => sessionStorage.getItem('taflhouse_reloaded')).catch(() => 'reloading'), 'ready for the next deploy').toBeNull();
    await expect(page.locator('#saved-page')).toHaveCount(0);
    await expect(page.getByRole('heading', { level: 1 })).toHaveText('The history of tafl');
    expect(count.loads).toBe(2);
  });
}

test('the app does not keep reloading', async ({ context }) => {
  const page = await context.newPage(); // does not wait for the app, which never draws
  const count = await serveMixed(page, changes['lacks a function'], () => true);
  const failed = page.waitForEvent('pageerror');
  await page.goto('/learn/history');
  expect((await failed).message).toContain('WebAssembly');
  await page.waitForTimeout(4000); // longer than the wait before a reload
  expect(count.loads).toBe(2);
  await expect(page.getByRole('heading', { level: 1 }), 'the saved page can still be read').toHaveText('The history of tafl');
});

test('an expired email link is still explained after the reload', async ({ page }) => {
  const count = await serveMixed(page, changes['lacks a function'], (load) => load === 1);
  await page.goto('/#error=access_denied&error_code=otp_expired&error_description=Email+link+is+invalid+or+has+expired');
  await expect.poll(() => count.loads).toBe(2);
  await expect(page.getByRole('heading', { name: 'Your link has expired' })).toBeVisible();
  await expect(page).toHaveURL(/\/sign-up$/);
  expect(count.loads).toBe(2);
});
