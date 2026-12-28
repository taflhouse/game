# Content strategy for tips

Tips are short study positions under `/learn/tips`. The newest one also appears on the home page as "A position to study".

## Publishing

- Tips live in `src/Tafl/Tips.hs` and carry a `tipDate`.
- A tip is hidden until its date in UTC. The browser checks the date on every page change, and players see it without a deploy.
- Search engines need the tip saved as a page. A deploy runs every Tuesday at 00:20 UTC to do that, so date tips on Tuesdays.
- Merge tips in batches ahead of time. Four launch together, and fifteen more are queued through 20 July 2027.
- Future tips are present in the downloaded app. Don't put anything confidential in one.
- Never change a `tipId` after its date. It is the page address.

## Cadence

- One tip every second Tuesday, about 26 a year.
- Write the next batch when fewer than four are waiting.
- Rotate the boards so that each of the nine gets two or three tips a year.
- Alternate attackers and defenders.

## Calendar

| Date | Tip | Board | Side |
| --- | --- | --- | --- |
| 2026-12-27 | The king's fork | Brandubh | Defenders |
| 2026-12-27 | Two roads to the edge | Tablut | Defenders |
| 2026-12-27 | Raise a shield wall | Copenhagen | Attackers |
| 2026-12-27 | Capture twice in one move | Tawlbwrdd | Defenders |
| 2027-01-05 | Corners capture for you | Copenhagen | Defenders |
| 2027-01-19 | Catch the king by the throne | Brandubh | Attackers |
| 2027-02-02 | The empty throne is armed | Lewis | Defenders |
| 2027-02-16 | Win without a corner | Copenhagen | Defenders |
| 2027-03-02 | Walk between enemies | Line | Defenders |
| 2027-03-16 | Aim for the second rank | Alea Evangelii | Defenders |
| 2027-03-30 | Let the king fight | Parlett | Defenders |
| 2027-04-13 | End the wall at a corner | Damian Walker | Attackers |
| 2027-04-27 | Leave a gap by the corner | Lewis | Attackers |
| 2027-05-11 | Catch the king outside | Tablut | Attackers |
| 2027-05-25 | Fork two attackers | Tawlbwrdd | Defenders |
| 2027-06-08 | Bar a corner with three | Copenhagen | Attackers |
| 2027-06-22 | Attack from behind the line | Line | Defenders |
| 2027-07-06 | Build a tower | Damian Walker | Defenders |
| 2027-07-20 | Punish a careless opening | Brandubh | Defenders |

The ideas for the May to July batch come from the strategy pages and blog of Damian Walker's
[old site](https://web.archive.org/web/20210720101353/http://tafl.cyningstan.com/page/29/forming-a-strategic-plan).
The positions and text are ours.

## Ideas for later batches

- **Openings:** first moves for each side on Tablut and Copenhagen
- **Blockades:** where attackers should stand on 11x11
- **King safety:** squares to avoid on each board
- **Endings:** king and two defenders against a thin line
- **Repetition:** how attackers use the threefold rule
- **From real games:** positions from public games on the site, with the players' permission

## When the rules change

Read every tip again, published and planned. The tests replay the moves, but advice such as
"stay close to the throne" can turn wrong on a board whose rules changed. Tablut and Brandubh
let two attackers capture the king in the open. The other boards take four.

## Adding a tip

1. Add a `Tip` to `allTips`, with squares written as `d3`.
2. Choose the `Claim` that the first move makes good on.
3. Run the tests. They replay the line and check the claim against the engine.
4. Add the tip to the calendar above.

```bash
nix develop .#default --command cabal test taflhouse:test:tests --enable-tests --project-file=cabal.project.test
```

The tests check the moves. They can't check the prose, and advice in `tipAnswer` needs a read by someone who plays.

## Writing rules

These apply to all copy on the site.

- No em dashes.
- No parallel writing, antithesis, isocolon or defensive writing.
- Vary sentence length. Avoid a short, punchy sentence set beside a long one for effect.
- Don't repeat a word within a sentence.
- End a sentence at its claim. No trailing ", so…", ", which…" or ", and it…", and no "Each X becomes a Y".
- No relay chains, where sentences open with They, That or This and point back at the last one.
- No split antithesis, such as "Rarely do X. They do Y."
- No count-led copy, such as "Three plans. Pick the one…". Facts with a number are fine.
- No "plain language brief" or "in plain words".
- Put conditions and edge cases on the page that owns them. Overviews give the outcome in one short sentence.
- Titles are five words or fewer, with no embedded questions.
- Intro sentences run to about 15 words.
- Finish with a pass that only cuts.
