import { test, expect, clickSquare } from '../fixtures.mjs';

const start = async (page, side) => {
  await page.goto('/new-game/ai');
  await page.getByRole('button', { name: 'Tablut 9x9' }).click();
  await page.getByRole('button', { name: side }).click();
  await page.getByRole('button', { name: '1K', exact: true }).click();
  await page.getByRole('button', { name: 'Start', exact: true }).click();
  await expect(page.locator('.play-board')).toBeVisible();
};

test('one Undo takes back the computer\'s reply and your own move', async ({ page }) => {
  await start(page, 'AI plays Defenders');
  await clickSquare(page, 'd9');
  await clickSquare(page, 'c9');
  await expect(page.getByText(/2\. D /)).toBeVisible();

  await page.getByRole('button', { name: 'Undo' }).click();
  await expect(page.getByText('Your turn')).toBeVisible();
  await expect(page.getByText('1. A d9-c9')).toHaveCount(0);

  await clickSquare(page, 'f9');
  await clickSquare(page, 'g9');
  await expect(page.getByText('1. A f9-g9')).toBeVisible();
  await expect(page.getByText(/2\. D /)).toBeVisible();
});

test('there is nothing to undo when only the computer has moved', async ({ page }) => {
  await start(page, 'AI plays Attackers');
  await expect(page.getByText(/1\. A /)).toBeVisible();
  await expect(page.getByText('Your turn')).toBeVisible();
  await expect(page.getByRole('button', { name: 'Undo' })).toHaveCount(0);
});

for (const [width, height] of [[1190, 694], [1456, 835], [1920, 1080], [390, 844]]) {
  test(`the board and turn fit a ${width}x${height} window without scrolling`, async ({ page }) => {
    await page.setViewportSize({ width, height });
    await start(page, 'AI plays Defenders');
    await clickSquare(page, 'd9');
    await clickSquare(page, 'c9');
    await expect(page.getByText(/2\. D /)).toBeVisible();
    await page.evaluate(() => scrollTo(0, 0));
    await expect(page.locator('.play-board')).toBeInViewport({ ratio: 1 });
    await expect(page.getByText('Your turn')).toBeInViewport({ ratio: 1 });
    await expect(page.getByRole('button', { name: 'Undo' })).toBeInViewport({ ratio: 1 });
  });
}
