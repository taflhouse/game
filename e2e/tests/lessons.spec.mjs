import { test, expect } from '../fixtures.mjs';

// The squares on a side, and the moves that finish each lesson.
const lessons = {
  'beginner/board-and-pieces': [9],
  'beginner/movement': [9, 'b8 b5', 'b5 h5', 'h5 h2'],
  'beginner/first-escape': [9, 'f6 i6', 'c6 c1'],
  'beginner/capturing': [9, 'g7 f7', 'i2 c2', 'e8 e7'],
  'beginner/special-squares': [9, 'e8 e7', 'g8 g5', 'c8 c5'],
  'intermediate/defending-king': [9, 'h8 h4', 'g3 g5'],
  'intermediate/escape-routes': [9, 'e5 g5', 'g5 g1', 'f4 f5'],
  'intermediate/playing-attacker': [9, 'd2 d6', 'h7 e7', 'a4 e4'],
  'brandubh/brandubh-escape': [7, 'c3 c1', 'c1 a1'],
  'brandubh/brandubh-corners': [7, 'c4 c7', 'd3 g3', 'c5 c1'],
  'brandubh/brandubh-king': [7, 'g2 g5', 'a5 g5'],
  'copenhagen/copenhagen-escape': [11, 'c4 a4', 'a4 a1'],
  'copenhagen/copenhagen-king': [11, 'i9 i4', 'c8 f8'],
  'intermediate/shield-wall': [11, 'h6 h1', 'h7 h11'],
  'advanced/exit-forts': [11, 'f7 f10', 'd6 j6'],
};

// Plays a lesson until it says it is complete.
async function finish(page, lesson) {
  const [size, ...left] = lessons[lesson];
  await page.goto(`/learn/${lesson}`);
  await expect(page.locator('#saved-page')).toHaveCount(0);
  const done = page.getByText(/^(Part|Tablut|Brandubh|Copenhagen) complete!$/);
  const next = page.getByRole('button', { name: 'Next', exact: true });
  const squares = page.locator('svg rect[fill=transparent]');
  const click = (square) => squares.nth((size - Number(square.slice(1))) * size + square.charCodeAt(0) - 97).click();
  const counter = page.getByText(/^(Step )?\d+ ?(\/|of) ?\d+$/);
  while (!await done.isVisible()) {
    const step = await counter.textContent();
    if (await next.isVisible()) {
      await next.click();
    } else {
      expect(left, 'a move for this step').not.toHaveLength(0);
      for (const square of left.shift().split(' ')) await click(square);
    }
    await expect.poll(async () => await done.isVisible() || await counter.textContent() !== step).toBe(true);
  }
  expect(left).toHaveLength(0);
}

for (const lesson of Object.keys(lessons)) {
  test(`the lesson ${lesson} can be finished`, ({ page }) => finish(page, lesson));
}

test('the last lesson of a tutorial leads to a game on its board', async ({ page }) => {
  await finish(page, 'brandubh/brandubh-king');
  await page.getByRole('link', { name: 'Play Brandubh' }).click();
  await expect(page).toHaveURL('/new-game?board=brandubh');
  await page.getByRole('button', { name: 'Single Player vs AI' }).click();
  await expect(page.getByRole('button', { name: 'Brandubh 7x7' })).toHaveClass(/btn-secondary/);
});

test('the other tutorials point newcomers to Tablut', async ({ page }) => {
  await page.goto('/learn/brandubh/brandubh-escape');
  await page.getByRole('link', { name: 'Start with the Tablut tutorial' }).click();
  await expect(page).toHaveURL('/learn/beginner/board-and-pieces');
});

for (const [width, height] of [[1190, 694], [1920, 1080], [1024, 768], [820, 1180], [390, 844], [375, 667]]) {
  test(`board and text fit a ${width}x${height} window without scrolling`, async ({ page }) => {
    await page.setViewportSize({ width, height });
    for (const lesson of ['beginner/board-and-pieces', 'brandubh/brandubh-escape', 'copenhagen/copenhagen-escape']) {
      await page.goto(`/learn/${lesson}`);
      await expect(page.locator('#saved-page')).toHaveCount(0);
      await expect(page.locator('.play-board'), lesson).toBeInViewport({ ratio: 1 });
      await expect(page.locator('.club-lesson-body .card p').first(), lesson).toBeInViewport({ ratio: 1 });
      // On the smallest phones the button is just below. A smaller board would be hard to tap.
      if (height > 667) await expect(page.getByRole('button', { name: 'Next', exact: true }), lesson).toBeInViewport({ ratio: 1 });
    }
  });
}

test('the lesson list shows a newcomer where to start, then what is next', async ({ page }) => {
  await page.goto('/learn');
  await expect(page.locator('#saved-page')).toHaveCount(0);
  const next = page.locator('.club-lesson-next');
  await expect(next).toHaveCount(1);
  await expect(next).toContainText('The Board and Pieces');
  await expect(next).toContainText('Start here');
  await expect(page.locator('.club-lesson-game .club-board')).toHaveCount(3);
  await finish(page, 'beginner/board-and-pieces');
  await page.goto('/learn');
  await expect(next).toContainText('How Pieces Move');
  await expect(next).toContainText('Up next');
});

test('the list of steps marks the step on the board', async ({ page }) => {
  await page.goto('/learn/beginner/board-and-pieces');
  await expect(page.locator('#saved-page')).toHaveCount(0);
  await page.getByText('See every step').click();
  const current = page.locator('.club-lesson-text li[aria-current=step]');
  await expect(current).toHaveCount(1);
  await expect(current).toContainText('Tafl is a family');
  await page.getByRole('button', { name: 'Next', exact: true }).click();
  await expect(current).toHaveCount(1);
  await expect(current).toContainText('Sixteen attackers');
  await expect(current).toBeVisible(); // the list stays open
});

test('the whole edge is marked where the king escapes in Tablut', async ({ page }) => {
  await page.goto('/learn/beginner/board-and-pieces');
  await expect(page.locator('#saved-page')).toHaveCount(0);
  for (const step of [2, 3, 4]) {
    await page.getByRole('button', { name: 'Next', exact: true }).click();
    await expect(page.getByText(`Step ${step} of 4`)).toBeVisible();
  }
  await expect(page.locator('.tutorial-glow')).toHaveCount(32);
});

test('Next stays in the same place from step to step', async ({ page }) => {
  await page.goto('/learn/beginner/board-and-pieces');
  const next = page.getByRole('button', { name: 'Next', exact: true });
  await expect(page.getByRole('button', { name: 'Back', exact: true })).toBeDisabled();
  const { x } = await next.boundingBox();
  await next.click();
  await expect(page.getByText('Step 2 of 4')).toBeVisible();
  expect((await next.boundingBox()).x).toBe(x);
});
