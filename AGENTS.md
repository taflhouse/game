# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Build & Dev

Requires Nix with flakes enabled. All WASM build commands run inside `nix develop .#wasm`.

```bash
# Full build (inside nix wasm shell)
nix develop .#wasm --command make        # build, copy static assets, substitute env vars
nix develop .#wasm --command make optim  # wasm-opt + wasm-tools strip

# Dev workflow (starts Supabase, builds, watches for changes)
./run.sh

# Or manually:
make db-start          # start local Supabase (needs Docker/colima)
make db-reset          # apply migrations + seed
make build             # compile WASM, assemble public/
make serve             # http-server public on :8080
```

Environment variables `SUPABASE_URL` and `SUPABASE_KEY` must be set before `make build` — they get substituted into `public/index.js` via sed. Local values are in `.envrc`.

```bash
# Run tests (uses cabal.project.test to avoid WASM-only dependencies)
cabal test --project-file=cabal.project.test
```

End-to-end tests run Playwright against the built site and local Supabase. They create
their own accounts and delete them afterwards, and refuse to run against a hosted project.

```bash
make build             # with the local values from .envrc
cd e2e && npm ci && npx playwright install --only-shell chromium
npm run prerender      # save the public pages as HTML, after each build
npm test               # serves public/ itself, on :8090
```

Each run signs in five guests, and local Supabase allows 30 an hour (`anonymous_users`).

## Architecture

Haskell compiled to WASM via GHC WASM backend, running entirely in the browser. No backend server — Supabase handles auth, database, and realtime.

### Layers

**`src/Tafl/`** — Pure game engine library. No IO, no FFI. Core function is `act :: GameState -> MoveAction -> GameState`.

- `Types.hs` — `Piece`, `Side`, `Coords`, `MoveAction`, `Board` (= `Vector (Vector Piece)`), `GameState`, `RuleSet`, `GameResult`
- `Game.hs` — `initialState`, `act`, `isGameOver` (wires together all modules)
- `Move.hs` — Ray-walk movement generation, `getPossibleActions`, `isActionPossible`
- `Capture.hs` — Sandwich captures, shield wall detection
- `Fort.hs` — Exit fort validation via DFS/BFS
- `Surround.hs` — Defender surrounding detection via flood-fill
- `Symmetry.hs` — D4 board hashing (8 transforms → canonical key) for repetition draws
- `AI.hs` — Minimax with alpha-beta pruning, iterative deepening, node budget. `bestMove :: AiConfig -> GameState -> Maybe MoveAction`
- `Board.hs` — 9 predefined board layouts
- `Rules.hs` — `BoardVariant` enum, `rulesFor version variant`. Each game stores its `rules_version`, since games are rebuilt by replaying their moves. To change any rule, add a version: raise `currentRulesVersion`, keep the old rules in `rulesFor`, and update the number in `supabase/functions/tournament-advance/index.ts`. Use `initialStateFor` for saved games
- `supabase/migrations/20261229000000_rules_of_play.sql` — a second copy of the rules, in the database's `tafl` schema, which checks every move between two people. A change to the rules goes in both, the SQL one in a new migration that also raises `tafl.current_version()`. Then run `make games`: it writes the engine's results to `e2e/games.txt`, and `e2e/tests/rules.spec.mjs` holds the database to them
- `Guide.hs` — text and diagrams of the rules pages. The tests play every diagram
- `Lessons.hs` — the interactive lessons, one tutorial for each set of rules (Tablut, Brandubh, Copenhagen). The tests play every answer a lesson accepts. Never change a `tlId`, since players' progress is saved by it

**`app/Main.hs`** — Miso SPA (single ~1500-line file). Model/View/Update architecture.

- `Model` has ~40 fields covering game state, auth, multiplayer, UI state
- Manual `Eq` instance (skips `JSVal` fields like `Channel`)
- Uses `Miso.JSON` for JSON (not `Data.Aeson`) — the library's types mirror Aeson but are distinct
- Orphan `ToJSON`/`FromJSON` instances for `Coords`, `MoveAction`, `Side`, `GameResult` using `Miso.JSON` are defined at the top of Main.hs (the library uses `Data.Aeson` instances in `Types.hs`)

**`static/index.js`** — JS interop layer. This is the source file; `public/index.js` is generated during build with env var substitution.

- Initializes `@supabase/supabase-js` client (bundled in `static/vendor/`, see `vendor/build.mjs`)
- Exposes `globalThis` functions called from Haskell via FFI: `runSupabase`, `runSupabaseSelect`, `runSupabaseUpdate`, `subscribePostgresChanges`, `removeChannel`, `getSupabaseSession`, `generateUUID`, `playMoveSound`, etc.
- Loads WASM via `@bjorn3/browser_wasi_shim` (also in `static/vendor/`) and calls `hs_start`

### Public pages and search engines

`e2e/prerender.mjs` opens the built app and saves each public page as HTML, with `sitemap.xml`. Visitors see the saved page (`#saved-page`) until the app has drawn the same one.

- `app/App/PageMeta.hs` gives each screen its title and description. A screen with an address there is public, and every title and description must be unique.
- Pages are found by following links, so a public page needs a real link to it (`goto` or `linkTo` in `App.View.Club`).
- A route only the app can draw needs a line in `static/_redirects`. Unknown addresses are 404s.
- Tips are saved on the day of the build. A tip dated later works from its day on, and the Tuesday deploy saves its page.
- Staging sends `X-Robots-Tag: noindex`.

### Supabase Integration

All Supabase calls go through the `supabase-miso` library (at `github.com/heath/supabase-miso`), which provides typed Haskell wrappers around the JS functions in `static/index.js`.

- **Auth**: `Supabase.Miso.Auth` — anonymous sign-in, email/password, session management
- **Database**: `Supabase.Miso.Database` — `insert`, `selectWithFilters`, `updateTable` with filter builders (`eq`, `neq`)
- **Realtime**: `Supabase.Miso.Realtime` — `subscribeToTable` for Postgres Changes, `removeChannel`

### Multiplayer Flow

Uses Supabase Realtime (Postgres Changes), not WebSockets. Both players read/write game state directly in the `games` table.

1. Creator inserts a `games` row with status='waiting' and subscribes to Realtime on that row
2. Joiner finds the game by invite code, updates it to status='active', and subscribes
3. Moves are applied optimistically in the local model, then written to DB via `updateTable`
4. Realtime delivers the opponent's moves; echo suppression compares move list lengths
5. Game state is reconstructed from the move list using `foldl act initialState moves`

The database guards these writes (`guard_game_insert` and `guard_game_update`). A player's update to a `games` row keeps only the changes listed there, so a new column that the app writes has to be added to the list. The guard replays the game under its own `rules_version`, refuses an illegal move, and decides when a move ends the game and who won. Games against the computer are not checked, and are never rated. Ratings are worked out by the database when a rated game ends, and players cannot write them. `e2e/tests/integrity.spec.mjs` covers all this by sending requests without the app.

### Dependencies (via `source-repository-package` in `cabal.project`)

- `miso` — Haskell frontend framework (Elm-like MVU)
- `supabase-miso` — Supabase Haskell bindings (auth, database, realtime)
- `miso-ui` — UI component library

For local development, create `cabal.project.local` (gitignored) to override with filesystem paths.

## Deployment

`.github/workflows/test.yml` runs the unit and end-to-end tests on pull requests, and before every deploy. A failure stops the deploy. The site is built once, there, and the deploy releases that same build with the environment's Supabase values filled in.

GitHub Actions on push to `main` (production) or `staging` (staging). Every Tuesday at 00:20 UTC it also redeploys `main` for that week's tip, with steps 2 and 3, the edge functions and the Vault secrets skipped:
1. The tested build is downloaded and given its Supabase values
2. Supabase CLI pushes migrations via transaction pooler (`--db-url`)
3. `supabase config push` applies `supabase/config.toml` to the hosted project — note this
   pushes the whole `[auth]` block, so environment-specific values (`SITE_URL`,
   `SITE_URL_WILDCARD`, `BREVO_SMTP_LOGIN`, `BREVO_SMTP_KEY`) are `env(...)` placeholders supplied by the workflow
4. Wrangler deploys to Cloudflare Workers

Secrets: `PROD_DATABASE_URL`, `STAGING_DATABASE_URL`, `PROD_SUPABASE_URL`, `STAGING_SUPABASE_URL`, `PROD_SUPABASE_KEY`, `STAGING_SUPABASE_KEY`, `CLOUDFLARE_API_TOKEN`, `CLOUDFLARE_ACCOUNT_ID`, `PROD_BREVO_SMTP_LOGIN`, `STAGING_BREVO_SMTP_LOGIN`, `PROD_BREVO_SMTP_KEY`, `STAGING_BREVO_SMTP_KEY`, `SUPABASE_ACCESS_TOKEN`, `PROD_PROJECT_REF`, `STAGING_PROJECT_REF`
