# Taflhouse mockups — shared brief for every page

You are building ONE static HTML mockup page in `/Users/h/dev/taflhouse/designs/`. It must
look like it belongs to the same site as `designs/index.html` (the approved landing page).
Read `designs/index.html` first, especially lines 1–145 (head, masthead) and 586–918
(section headers, lists, footer, dialogs). Match its vocabulary exactly.

## Non-negotiables

- **Stack (CDN, same pins as index.html):** daisyUI 5.0.43 (`daisyui.css` only — do NOT load
  `themes.css`), `@tailwindcss/browser@4.1.4`, Google Fonts Cormorant Garamond + Inter
  (+ Noto Sans Runic for ᛝ if used). Icons: Lucide pinned `https://unpkg.com/lucide@0.469.0/dist/umd/lucide.min.js`
  with `<i data-lucide="…">` and one `lucide.createIcons()` call after the page builds. Verify icon names exist.
- **Theme:** `<link rel="stylesheet" href="assets/theme.css">` (the two custom themes
  `taflclub-light` / `taflclub-dark`). Copy the theme bootstrap `<script>` from the top of
  index.html `<head>` verbatim, and the `<style type="text/tailwindcss">@theme {…}</style>`
  font block verbatim. Do not edit `assets/theme.css` or `assets/board.js` — they are shared;
  if you need a change there, say so in your final report.
- **Boards:** never hand-write board SVG. Use `<script src="assets/board.js"></script>` and
  `Tafl.render(hostEl, {layout, title, desc, lastMove, selected, targets, marks, arrows, onSquare, coords})`.
  `Tafl.layouts.{brandubh,tablut,copenhagen,line,tawlbwrdd,lewis,parlett,walker,alea}`,
  `Tafl.variants` (id/name/size/origin/note), `Tafl.legalTargets(layout,r,c)`, `Tafl.move(layout,from,to)`,
  `Tafl.algebraic(r,c,n)`, `Tafl.initTheme()` (wires `#theme-toggle`). Coordinates are `[row,col]`,
  row 0 at top. Read `assets/board.js` for details. Wrap boards in the same ring/shadow frame
  div index.html uses around its hero board (line 180).
- **Masthead + footer:** copy index.html's `<header>` and `<footer>` structure, but replace the
  nav items with the app nav below, and mark the current page with `aria-current="page"` +
  `menu-active`. Keep the theme swap toggle. Logo links to `index.html`.
  App nav (desktop `menu-horizontal`, and the same in the mobile popover):
  `lounge.html` Lounge · `new-game.html` New game · `learn.html` Learn · `index.html#fixtures` Tournaments.
  navbar-end: theme toggle, then an account dropdown (avatar initials "SH", sample member
  "Signe Holmqvist", rating 2,148) with: Your games, Profile, `settings.html` Settings, Sign out.
  `invite.html` and `play.html` are reached from page flows, not the nav.
- **Signature language from index.html — reuse, don't reinvent:**
  - Section header = small mono **board-coordinate tag** in an accent-bordered box (`a11`, `k1`, `f6`…)
    beside a `font-display` serif h2. Pick coordinates that are meaningful (corners for exits,
    `f6` throne for the centre of a page, etc.).
  - Display serif (Cormorant Garamond) for headings, numbers-as-display (`font-display text-4xl tabular-nums`);
    Inter for UI, body, labels.
  - Ruled lists (`border-t border-base-content/20`, rows `border-b border-base-300`) instead of card grids.
  - Flat surfaces (`--depth:0`), small radii, `bg-base-200` bands with `border-y border-base-300`.
  - Primary (forest green) only for the one dominant action; accent (brass) for rules/ornaments.
  - `Fig. N` italic captions under boards.
  - The plaited-rope divider with ᛝ (index.html line 751) may be used at most once per page.
- **Copy voice:** a quiet members' clubroom. Short, specific, British spelling
  ("colour", "practise" as verb). Real tafl terms: attackers (ebony), defenders (bone), king,
  throne, corner/edge escape, shield wall, edge fort, custodial capture. Sample people/data must
  be plausible; label invented stats as sample where they look like real claims.
  Re-use the sample members from index.html (Signe Holmqvist 2,148, Ciarán Mac Giolla 2,091,
  Aleksander Berg 2,036, Ingrid Solás 1,987, Tomás Ruane 1,962) plus a few of your own.
- **Truth to the real app:** the page must cover every state/control listed in your page brief
  (taken from the real Haskell views). You may improve copy and layout, but don't drop features.
- **Interactive mockup:** controls should actually do something in plain inline JS (switch
  states, update boards, open dialogs, copy to clipboard with a toast). Provide a small,
  unobtrusive "Mockup state" switcher (e.g. a `join` of small buttons or a `select` near the
  top or in a corner, labelled "Preview state") when the page has several states to show.
- **Quality:** semantic HTML, labels on every control, visible focus, no colour-only status,
  works at 375px with no horizontal page scroll, dark theme readable. No custom CSS selectors
  beyond the theme file (Blueprint rule) — Tailwind utilities only.

## Blueprint workflow (mandatory, in order)
1. `daisyui_setup_expert` with your own workflowId (given in your prompt), projectRoot
   `/Users/h/dev/taflhouse`, icons true, themes true.
2. `daisyui_rules_enforcer`.
3. `daisyui_creative_director` with `trend: "Editorial Design"` (shared across all pages — do not change).
4. `daisyui_page_architect` — search by context, then select the closest PageIDs.
5. `daisyui_component_syntax_expert` — request all components you will use; repeat until all batches are returned.
6. Write the page.
7. `daisyui_quality_inspector` auditIntent `fix_changes`, files `[{path:"designs/<your file>", changeKind:"created"}]`,
   with originalityEvidence (shared concept below + your page's signature/composition). Fix and rerun until
   `_meta.finalizationAllowed` is true. If you can't render in a browser, pass
   `renderedReview: {status:"unavailable", reason:"No browser tool available to this subagent", reportedBy:"client_capability"}`.

Shared originality concept (use verbatim as `concept`):
"Taflhouse is a members' clubroom for an old northern board game: every screen is set like a page from a club's printed register, with the wood-and-brass board as the one rich object on otherwise flat paper."
Shared `domainAnchor`:
"Board coordinates (a1, f6, k11) and the corner/throne geometry of tafl organise headings, navigation and status, so the game's own grid is the interface's wayfinding."

## Final report (keep it short)
File written, states covered, any requests for changes to shared assets, Quality Inspector outcome.
