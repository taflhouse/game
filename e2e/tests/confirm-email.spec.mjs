import { test, expect } from '../fixtures.mjs';
import { apiFor } from '../api.mjs';

for (const hasUsername of [false, true]) {
  test(`the link in the sign-up email ${hasUsername ? 'signs in a player who has a username' : 'leads straight to choosing a username'}`, async ({ page, db, player }) => {
    const { session } = await apiFor(player);
    if (!hasUsername) await db.query('DELETE FROM profiles WHERE id = $1', [player.id]);

    // Notes the home page if it is ever on show, however briefly.
    await page.addInitScript(() => {
      globalThis.sawHome = false;
      const look = () => {
        const heading = [...document.querySelectorAll('h1')].find((h) => h.checkVisibility({ visibilityProperty: true }));
        if (heading) globalThis.sawHome = true;
        requestAnimationFrame(look);
      };
      look();
    });
    let answer;
    const held = new Promise((resolve) => { answer = resolve; });
    await page.route('**/rest/v1/profiles?*id=eq.*', async (route) => { await held; await route.continue(); });

    const hash = new URLSearchParams({
      access_token: session.access_token, refresh_token: session.refresh_token,
      expires_in: session.expires_in, expires_at: session.expires_at, token_type: 'bearer', type: 'signup',
    });
    await page.goto(`/#${hash}`);
    await expect(page.getByText('Email confirmed. Setting up your account...')).toBeVisible();
    expect(await page.evaluate(() => globalThis.sawHome), 'the home page stays out of sight').toBe(false);
    answer();

    if (hasUsername) {
      await expect(page.locator('.nav-account')).toContainText(player.username);
      await expect(page.getByRole('heading', { level: 1 })).toBeVisible();
    } else {
      await expect(page.getByText('Choose Your Username')).toBeVisible();
      expect(await page.evaluate(() => globalThis.sawHome), 'the home page stays out of sight').toBe(false);
    }
    await expect(page.getByText('Email confirmed.')).toBeHidden();
  });
}
