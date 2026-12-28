import { randomUUID } from 'node:crypto';
import pg from 'pg';

// The fixed address of the database that `supabase start` runs.
export const databaseUrl = process.env.E2E_DATABASE_URL ?? 'postgresql://postgres:postgres@127.0.0.1:54322/postgres';

export async function connect() {
  const client = new pg.Client({ connectionString: databaseUrl });
  await client.connect();
  return client;
}

/** A confirmed account with a profile, made directly so no email is sent. */
export async function createPlayer(db) {
  const id = randomUUID();
  const player = {
    id,
    username: `e2e_${id.slice(0, 8)}`,
    email: `e2e-${id}@example.test`,
    password: randomUUID(),
  };
  await db.query(
    `INSERT INTO auth.users
       (instance_id, id, aud, role, email, encrypted_password, email_confirmed_at,
        raw_app_meta_data, raw_user_meta_data, created_at, updated_at,
        confirmation_token, recovery_token, email_change_token_new, email_change)
     VALUES ('00000000-0000-0000-0000-000000000000', $1, 'authenticated', 'authenticated', $2,
        extensions.crypt($3, extensions.gen_salt('bf')), now(),
        '{"provider":"email","providers":["email"]}', '{}', now(), now(), '', '', '', '')`,
    [id, player.email, player.password]);
  await db.query(
    `INSERT INTO auth.identities
       (id, provider_id, user_id, identity_data, provider, last_sign_in_at, created_at, updated_at)
     VALUES (gen_random_uuid(), $1::text, $1::uuid,
        jsonb_build_object('sub', $1::text, 'email', $2::text,
                           'email_verified', true, 'phone_verified', false), 'email', now(), now(), now())`,
    [id, player.email]);
  await db.query('INSERT INTO profiles (id, username) VALUES ($1, $2)', [id, player.username]);
  return player;
}

export async function addGame(db, game) {
  const row = {
    variant: 'tablut', status: 'finished', result_desc: 'e2e', total_moves: 1,
    game_mode: 'multiplayer', moves: '[]', played_at: new Date(), ...game,
  };
  const columns = Object.keys(row);
  const { rows } = await db.query(
    `INSERT INTO games (${columns.join(', ')}) VALUES (${columns.map((_, i) => `$${i + 1}`).join(', ')}) RETURNING id`,
    Object.values(row));
  return rows[0].id;
}

/** Remove these users and the games they were in. */
export async function removePlayers(db, ids) {
  if (ids.length === 0) return;
  await db.query('DELETE FROM games WHERE user_id = ANY($1) OR attacker_id = ANY($1) OR defender_id = ANY($1)', [ids]);
  await db.query('DELETE FROM auth.users WHERE id = ANY($1)', [ids]);
}
