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

// Opens the site as a signed-in player whose profile requests get an error
// for as long as `failing` says so.
async function openSignedIn(page, player, failing) {
  const { session } = await apiFor(player);
  let asked = 0;
  await page.route('**/rest/v1/profiles?*id=eq.*', (route) => {
    asked += 1;
    return failing(asked) ? route.fulfill({ status: 500, json: { message: 'unavailable' } }) : route.continue();
  });
  const hash = new URLSearchParams({
    access_token: session.access_token, refresh_token: session.refresh_token,
    expires_in: session.expires_in, expires_at: session.expires_at, token_type: 'bearer', type: 'signup',
  });
  await page.goto(`/#${hash}`);
}

test('a registered player is never asked for a username because their account did not load', async ({ page, player }) => {
  let down = true;
  await openSignedIn(page, player, () => down);
  await expect(page.getByText("Couldn't load your account")).toBeVisible({ timeout: 10_000 });
  await expect(page.getByText('Choose Your Username')).toHaveCount(0);

  await page.getByRole('button', { name: 'Retry', exact: true }).click();
  await expect(page.getByRole('button', { name: 'Retry', exact: true })).toBeEnabled();
  await expect(page.getByText("Couldn't load your account")).toBeVisible();

  down = false;
  await page.getByRole('button', { name: 'Retry', exact: true }).click();
  await expect(page.locator('.nav-account')).toContainText(player.username);
  await expect(page.getByText("Couldn't load your account")).toHaveCount(0);
});

test('an account that fails to load once is loaded again without asking the player', async ({ page, player }) => {
  await openSignedIn(page, player, (asked) => asked === 1);
  await expect(page.locator('.nav-account')).toContainText(player.username);
  await expect(page.getByText('Choose Your Username')).toHaveCount(0);
  await expect(page.getByText("Couldn't load your account")).toHaveCount(0);
});

test('signing up replaces the form with the message to check your email', async ({ page }) => {
  // Local Supabase signs new accounts in at once. Answer as the hosted one does.
  const id = crypto.randomUUID();
  const email = `e2e-${id}@example.test`;
  await page.route('**/auth/v1/signup*', (route) => route.fulfill({ json: {
    id, aud: 'authenticated', role: 'authenticated', email, phone: '', confirmation_sent_at: new Date().toISOString(),
    app_metadata: { provider: 'email', providers: ['email'] }, user_metadata: {}, identities: [],
    created_at: new Date().toISOString(), updated_at: new Date().toISOString(), is_anonymous: false,
  } }));
  await page.goto('/sign-up');
  await expect(page.getByRole('heading', { name: 'Sign Up' })).toBeVisible();
  await page.getByPlaceholder('Email').pressSequentially(email, { delay: 20 });
  await page.getByPlaceholder('Password').pressSequentially(id, { delay: 20 });
  await page.getByPlaceholder('Password').press('Enter');

  await expect(page.getByText('Check your email to confirm your account.')).toBeVisible();
  await expect(page.getByPlaceholder('Email')).toHaveCount(0);
  await expect(page.getByPlaceholder('Password')).toHaveCount(0);
  await expect(page.getByRole('button', { name: 'Sign Up', exact: true })).toHaveCount(0);
  await expect(page.getByText('An account adds')).toHaveCount(0);
});
