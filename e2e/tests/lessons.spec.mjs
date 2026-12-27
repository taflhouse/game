import { test, expect } from '../fixtures.mjs';

// The moves that finish each lesson, as squares on its 9x9 board.
const lessons = {
  'beginner/board-and-pieces': [],
  'beginner/movement': ['e5 i5', 'i5 i2', 'i2 i7'],
  'beginner/first-escape': ['g4 i4', 'i4 i9'],
  'beginner/capturing': ['g6 f6', 'e1 e2'],
  'beginner/special-squares': ['e2 e3', 'f1 c1'],
  'intermediate/shield-wall': ['d6 d9'],
  'intermediate/defending-king': ['f3 f5'],
  'intermediate/escape-routes': ['e5 e1', 'e1 a1'],
  'intermediate/playing-attacker': ['d2 d5', 'h5 f5'],
  'advanced/exit-forts': ['f4 f2'],
};

for (const [lesson, moves] of Object.entries(lessons)) {
  test(`the lesson ${lesson} can be finished`, async ({ page }) => {
    await page.goto(`/learn/${lesson}`);
    await expect(page.locator('#saved-page')).toHaveCount(0);
    const done = page.getByText(/^(Lesson|Tutorial) Complete!$/);
    const next = page.getByRole('button', { name: 'Next', exact: true });
    const squares = page.locator('svg rect[fill=transparent]');
    const click = (square) => squares.nth((9 - Number(square[1])) * 9 + square.charCodeAt(0) - 97).click();
    const left = [...moves];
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
  });
}
