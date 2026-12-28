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
  const done = page.getByText(/^(Lesson|Tablut|Brandubh|Copenhagen) Complete!$/);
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
  await page.getByRole('link', { name: 'Start with the Tablut lessons' }).click();
  await expect(page).toHaveURL('/learn/beginner/board-and-pieces');
});
