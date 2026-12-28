import { readFileSync } from 'node:fs';

// Requests as any signed-in player could send them, without the app.
// local-only.mjs has checked that the built site points at this machine.
const site = readFileSync(new URL('../public/index.js', import.meta.url), 'utf8');
const url = site.match(/createClient\('([^']*)'/)?.[1];
const key = site.match(/SUPABASE_KEY\s*=\s*['"]([^'"]+)['"]/)?.[1];

async function request(token, method, path, body) {
  const response = await fetch(url + path, {
    method,
    headers: {
      apikey: key, 'Content-Type': 'application/json', Prefer: 'return=representation',
      ...(token && { Authorization: `Bearer ${token}` }),
    },
    body: JSON.stringify(body),
  });
  const text = await response.text();
  return { ok: response.ok, data: text ? JSON.parse(text) : null };
}

export async function apiFor(player) {
  const { ok, data } = await request(null, 'POST', '/auth/v1/token?grant_type=password',
    { email: player.email, password: player.password });
  if (!ok) throw new Error(`Could not sign in: ${JSON.stringify(data)}`);
  const token = data.access_token;
  return {
    id: player.id,
    session: data,
    insert: (table, row) => request(token, 'POST', `/rest/v1/${table}`, row),
    update: (table, id, changes) => request(token, 'PATCH', `/rest/v1/${table}?id=eq.${id}`, changes),
    rpc: (name, args) => request(token, 'POST', `/rest/v1/rpc/${name}`, args),
  };
}
