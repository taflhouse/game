import { test, expect } from '../fixtures.mjs';

// Fills the form and sends it before the app can redraw, as password managers do.
const fillAndSend = (page, email, password) => page.evaluate(async ([email, password]) => {
  const fill = (type, value) => {
    const input = document.querySelector(`form input[type=${type}]`);
    input.focus();
    input.value = value;
    input.dispatchEvent(new Event('input', { bubbles: true }));
    return input.form;
  };
  fill('email', email);
  const form = fill('password', password);
  await new Promise((resolve) => setTimeout(resolve, 0));
  form.requestSubmit();
}, [email, password]);

test('a password manager can sign a player in at once', async ({ page, player }) => {
  await page.goto('/sign-in');
  await expect(page.getByRole('heading', { name: 'Sign In' })).toBeVisible();
  await fillAndSend(page, player.email, player.password);
  await expect(page.locator('.nav-account')).toContainText(player.username);
});

test('a password manager can send the sign-up form at once', async ({ page }) => {
  let sent;
  await page.route('**/auth/v1/signup*', (route) => {
    sent = route.request().postDataJSON();
    return route.fulfill({ status: 422, json: { code: 422, msg: 'This address is taken' } });
  });
  await page.goto('/sign-up');
  await expect(page.getByRole('heading', { name: 'Sign Up' })).toBeVisible();
  await fillAndSend(page, 'player@example.test', 'typed-password');
  await expect.poll(() => sent).toMatchObject({ email: 'player@example.test', password: 'typed-password' });

  // What was typed is still there to correct.
  await expect(page.getByRole('button', { name: 'Sign Up', exact: true })).toBeVisible();
  await expect(page.getByPlaceholder('Email')).toHaveValue('player@example.test');
  await expect(page.getByPlaceholder('Password')).toHaveValue('typed-password');
});
