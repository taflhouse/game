// These tests create and delete accounts, so refuse to start unless both the
// built site and the database connection point at this machine.
import { readFileSync } from 'node:fs';
import { databaseUrl } from './db.mjs';

const isLocal = (url) => ['127.0.0.1', 'localhost'].includes(new URL(url).hostname);

export default function () {
  let js;
  try {
    js = readFileSync(new URL('../public/index.js', import.meta.url), 'utf8');
  } catch {
    throw new Error('public/ is missing. Build the site first (see CLAUDE.md).');
  }
  const site = js.match(/createClient\('([^']*)'/)?.[1];
  if (!site || !URL.canParse(site) || !isLocal(site)) {
    throw new Error(`public/ is built for "${site}". Rebuild it for local Supabase before running these tests.`);
  }
  if (!isLocal(databaseUrl)) throw new Error('E2E_DATABASE_URL must point at local Supabase.');
}
