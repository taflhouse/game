-- ============================================================================
-- Game integrity: what players may write to games and profiles, and ratings
-- that are worked out by the database when a game ends.
-- ============================================================================

-- ---------------------------------------------------------------------------
-- Profiles: people choose their names. Ratings belong to rate_game.
-- ---------------------------------------------------------------------------

REVOKE INSERT, UPDATE ON profiles FROM anon, authenticated;
GRANT INSERT (id, username, display_name) ON profiles TO authenticated;
GRANT UPDATE (username, display_name) ON profiles TO authenticated;

-- ---------------------------------------------------------------------------
-- New games. A game between two people starts with one seat empty, unless it is
-- the rematch that the other player offered. Tournament games are made by the
-- edge function.
--
-- Both guards run as the caller, so current_user tells a player's own request
-- from the cron jobs, the edge function and the SECURITY DEFINER functions.
-- ---------------------------------------------------------------------------

CREATE OR REPLACE FUNCTION guard_game_insert()
RETURNS trigger LANGUAGE plpgsql SECURITY INVOKER SET search_path = public AS $$
DECLARE
  me UUID := auth.uid();
BEGIN
  IF current_user NOT IN ('anon', 'authenticated') THEN RETURN NEW; END IF;

  IF NEW.tournament_id IS NOT NULL OR NEW.tournament_pairing_id IS NOT NULL THEN
    RAISE EXCEPTION 'Tournament games are created by the tournament.';
  END IF;
  IF NEW.game_mode IN ('local', 'ai') THEN
    IF NEW.attacker_id IS NOT NULL OR NEW.defender_id IS NOT NULL THEN
      RAISE EXCEPTION 'Only games between two people have seats.';
    END IF;
    RETURN NEW;
  END IF;
  IF NEW.game_mode <> 'multiplayer' THEN
    RAISE EXCEPTION 'Unknown kind of game.';
  END IF;

  IF NEW.total_moves <> 0 OR COALESCE(NEW.moves, '[]') <> '[]' OR NEW.winner IS NOT NULL
     OR NEW.current_turn IS DISTINCT FROM 'attacker' OR NEW.draw_offered_by IS NOT NULL
     OR NEW.rematch_offered_by IS NOT NULL OR NEW.rematch_game_id IS NOT NULL THEN
    RAISE EXCEPTION 'A new game starts from the beginning.';
  END IF;

  IF NEW.status = 'waiting' THEN
    IF ((NEW.attacker_id = me AND NEW.defender_id IS NULL)
         OR (NEW.defender_id = me AND NEW.attacker_id IS NULL)) IS NOT TRUE THEN
      RAISE EXCEPTION 'Take one seat and leave the other open.';
    END IF;
  ELSIF NEW.status = 'active' THEN
    IF NOT EXISTS (
      SELECT 1 FROM games prev
      WHERE prev.game_mode = 'multiplayer' AND prev.status = 'finished'
        AND prev.rematch_game_id IS NULL
        AND prev.attacker_id = NEW.defender_id AND prev.defender_id = NEW.attacker_id
        AND prev.rematch_offered_by = CASE me WHEN prev.attacker_id THEN 'defender'
                                             WHEN prev.defender_id THEN 'attacker' END
        AND prev.variant = NEW.variant
        AND prev.is_rated = NEW.is_rated
        AND prev.time_control IS NOT DISTINCT FROM NEW.time_control
        AND prev.time_per_player_ms IS NOT DISTINCT FROM NEW.time_per_player_ms
        AND prev.time_per_move_seconds IS NOT DISTINCT FROM NEW.time_per_move_seconds
    ) THEN
      RAISE EXCEPTION 'A game starts when someone joins it, or accepts a rematch.';
    END IF;
    NEW.last_move_at := now();
    NEW.move_deadline := now() + NEW.time_per_move_seconds * interval '1 second';
  ELSE
    RAISE EXCEPTION 'A new game cannot be over already.';
  END IF;

  NEW.attacker_time_remaining_ms := NEW.time_per_player_ms;
  NEW.defender_time_remaining_ms := NEW.time_per_player_ms;
  RETURN NEW;
END; $$;

DROP TRIGGER IF EXISTS trg_guard_game_insert ON games;
CREATE TRIGGER trg_guard_game_insert
  BEFORE INSERT ON games FOR EACH ROW EXECUTE FUNCTION guard_game_insert();

-- ---------------------------------------------------------------------------
-- Changes to a game. "g" starts as the row was, and takes only the changes that
-- are allowed, so a column added later is protected until it is let through.
--
-- The database does not know the rules of tafl, so it does not check moves.
-- ---------------------------------------------------------------------------

-- A move is two squares, [[row, column], [row, column]]. The largest board is
-- 19 by 19. A move the app cannot read would keep the game from the opponent.
CREATE OR REPLACE FUNCTION is_move(m JSONB)
RETURNS boolean LANGUAGE sql IMMUTABLE AS $$
  SELECT COALESCE(m::text ~ '^\[\[(\d|1[0-8]), (\d|1[0-8])\], \[(\d|1[0-8]), (\d|1[0-8])\]\]$', false)
$$;

CREATE OR REPLACE FUNCTION guard_game_update()
RETURNS trigger LANGUAGE plpgsql SECURITY INVOKER SET search_path = public AS $$
DECLARE
  me      UUID := auth.uid();
  g       games := OLD;
  my_side TEXT;
  other   TEXT;
  n_moves INT := jsonb_array_length(COALESCE(OLD.moves, '[]'));
  spent   BIGINT;
  moved   BOOLEAN;
  -- For the time a move takes to arrive.
  c_grace_ms CONSTANT BIGINT := 2000;
BEGIN
  IF current_user NOT IN ('anon', 'authenticated') THEN RETURN NEW; END IF;

  -- Games on one device: no opponent and no rating.
  IF OLD.game_mode <> 'multiplayer' THEN
    g.moves := NEW.moves;               g.total_moves := NEW.total_moves;
    g.current_turn := NEW.current_turn; g.last_move_at := NEW.last_move_at;
    g.status := NEW.status;             g.winner := NEW.winner;
    g.result_desc := NEW.result_desc;
    RETURN g;
  END IF;

  -- Waiting for an opponent.
  IF OLD.status = 'waiting' THEN
    g.interest_status := NEW.interest_status;
    IF NEW.status = 'cancelled' THEN
      IF me IS DISTINCT FROM OLD.user_id THEN
        RAISE EXCEPTION 'Only the player who made this game can cancel it.';
      END IF;
      g.status := 'cancelled';
    ELSIF NEW.status = 'active' THEN
      IF OLD.attacker_id IS NULL AND NEW.attacker_id = me THEN
        g.attacker_id := me; g.attacker_name := NEW.attacker_name;
      ELSIF OLD.defender_id IS NULL AND NEW.defender_id = me THEN
        g.defender_id := me; g.defender_name := NEW.defender_name;
      ELSE
        RAISE EXCEPTION 'Join by taking the open seat.';
      END IF;
      -- Someone who takes both seats is playing the computer.
      g.is_rated := OLD.is_rated AND NEW.is_rated AND g.attacker_id <> g.defender_id;
      g.is_matchmaking := OLD.is_matchmaking AND NEW.is_matchmaking;
      g.status := 'active';
      g.last_move_at := now();
      g.move_deadline := now() + OLD.time_per_move_seconds * interval '1 second';
    ELSIF NEW.status IS DISTINCT FROM 'waiting' THEN
      RAISE EXCEPTION 'This game has not started.';
    END IF;
    RETURN g;
  END IF;

  IF me IS DISTINCT FROM OLD.attacker_id AND me IS DISTINCT FROM OLD.defender_id THEN
    RAISE EXCEPTION 'You are not playing in this game.';
  END IF;

  -- The computer stands in for the opponent, and this browser plays both sides.
  IF OLD.attacker_id = OLD.defender_id THEN
    IF OLD.status = 'active' THEN
      g.moves := NEW.moves;               g.total_moves := NEW.total_moves;
      g.current_turn := NEW.current_turn; g.last_move_at := NEW.last_move_at;
      g.status := NEW.status;             g.winner := NEW.winner;
      g.result_desc := NEW.result_desc;   g.move_deadline := NEW.move_deadline;
      g.attacker_time_remaining_ms := NEW.attacker_time_remaining_ms;
      g.defender_time_remaining_ms := NEW.defender_time_remaining_ms;
    END IF;
    RETURN g;
  END IF;

  my_side := CASE me WHEN OLD.attacker_id THEN 'attacker' ELSE 'defender' END;
  other   := CASE my_side WHEN 'attacker' THEN 'defender' ELSE 'attacker' END;

  -- Over. Both players often report the same ending, so a late report is
  -- ignored rather than refused.
  IF OLD.status <> 'active' THEN
    IF OLD.status = 'finished' THEN
      IF NEW.rematch_offered_by IS NULL OR NEW.rematch_offered_by = my_side THEN
        g.rematch_offered_by := NEW.rematch_offered_by;
      END IF;
      IF OLD.rematch_game_id IS NULL AND EXISTS (
        SELECT 1 FROM games next
        WHERE next.id = NEW.rematch_game_id AND next.user_id = me
          AND next.attacker_id = OLD.defender_id AND next.defender_id = OLD.attacker_id
      ) THEN
        g.rematch_game_id := NEW.rematch_game_id;
      END IF;
    END IF;
    RETURN g;
  END IF;

  moved := NEW.moves IS DISTINCT FROM OLD.moves;
  spent := COALESCE(EXTRACT(EPOCH FROM (now() - OLD.last_move_at)) * 1000, 0);

  IF moved THEN
    IF OLD.current_turn IS DISTINCT FROM my_side THEN
      RAISE EXCEPTION 'It is not your turn.';
    END IF;
    IF jsonb_typeof(NEW.moves) IS DISTINCT FROM 'array'
       OR jsonb_array_length(NEW.moves) <> n_moves + 1
       OR NEW.moves - n_moves <> COALESCE(OLD.moves, '[]') THEN
      RAISE EXCEPTION 'A turn adds one move to the game.';
    END IF;
    IF NOT is_move(NEW.moves -> n_moves) THEN
      RAISE EXCEPTION 'A move goes from one square to another.';
    END IF;
    g.moves := NEW.moves;
    g.total_moves := n_moves + 1;
    g.current_turn := other;
    -- Backdating a move would take time from the opponent.
    g.last_move_at := CASE
      WHEN NEW.last_move_at BETWEEN now() - interval '1 second' AND now() + interval '1 second'
      THEN NEW.last_move_at ELSE now() END;

    IF OLD.time_control = 'blitz' THEN
      IF my_side = 'attacker' THEN
        IF OLD.attacker_time_remaining_ms + c_grace_ms < spent THEN
          RAISE EXCEPTION 'Your time has run out.';
        END IF;
        g.attacker_time_remaining_ms := GREATEST(0, LEAST(NEW.attacker_time_remaining_ms,
          OLD.attacker_time_remaining_ms, OLD.attacker_time_remaining_ms - spent + c_grace_ms));
      ELSE
        IF OLD.defender_time_remaining_ms + c_grace_ms < spent THEN
          RAISE EXCEPTION 'Your time has run out.';
        END IF;
        g.defender_time_remaining_ms := GREATEST(0, LEAST(NEW.defender_time_remaining_ms,
          OLD.defender_time_remaining_ms, OLD.defender_time_remaining_ms - spent + c_grace_ms));
      END IF;
    ELSIF OLD.time_control = 'daily' THEN
      IF OLD.move_deadline + c_grace_ms * interval '1 millisecond' < now() THEN
        RAISE EXCEPTION 'Your time has run out.';
      END IF;
      g.move_deadline := now() + OLD.time_per_move_seconds * interval '1 second';
    END IF;
  END IF;

  -- Offer a draw, take the offer back, or decline one.
  IF NEW.draw_offered_by IS NULL OR NEW.draw_offered_by = my_side THEN
    g.draw_offered_by := NEW.draw_offered_by;
  END IF;
  -- Playing on turns down the opponent's offer.
  IF moved AND g.draw_offered_by = other THEN
    g.draw_offered_by := NULL;
  END IF;

  IF NEW.status = 'finished' THEN
    g.status := 'finished';
    g.winner := NEW.winner;
    IF moved THEN
      IF NEW.winner NOT IN ('attacker', 'defender') THEN
        RAISE EXCEPTION 'Unknown winner.';
      END IF;
      g.result_desc := NEW.result_desc;
    ELSIF NEW.winner IS NULL THEN
      IF OLD.draw_offered_by IS DISTINCT FROM other THEN
        RAISE EXCEPTION 'Your opponent has not offered a draw.';
      END IF;
      g.result_desc := 'Draw agreed';
    ELSIF NEW.winner = other THEN
      -- Resigning, or owning up to a flag that fell.
      g.result_desc := CASE WHEN NEW.result_desc ILIKE '%lost on time'
        THEN my_side || ' lost on time' ELSE my_side || ' resigned' END;
    ELSIF NEW.winner = my_side AND OLD.current_turn = other AND (
         (OLD.time_control = 'blitz' AND spent + 1000 >=
            CASE other WHEN 'attacker' THEN OLD.attacker_time_remaining_ms
                       ELSE OLD.defender_time_remaining_ms END)
      OR (OLD.time_control = 'daily' AND OLD.move_deadline <= now() + interval '1 second')) THEN
      g.result_desc := other || ' lost on time';
    ELSE
      RAISE EXCEPTION 'This game is not over.';
    END IF;
    IF g.result_desc LIKE '%lost on time' THEN
      IF g.winner = 'defender' THEN g.attacker_time_remaining_ms := 0 * g.attacker_time_remaining_ms;
      ELSE g.defender_time_remaining_ms := 0 * g.defender_time_remaining_ms; END IF;
    END IF;
  ELSIF NEW.status IS DISTINCT FROM 'active' THEN
    RAISE EXCEPTION 'Resign to end this game.';
  END IF;

  RETURN g;
END; $$;

DROP TRIGGER IF EXISTS trg_guard_game_update ON games;
CREATE TRIGGER trg_guard_game_update
  BEFORE UPDATE ON games FOR EACH ROW EXECUTE FUNCTION guard_game_update();

-- ---------------------------------------------------------------------------
-- Glicko-2, for one player after one game. See section "Step 5" of Glickman's
-- "Example of the Glicko-2 system" for the volatility.
--
-- The first version searched for its lower bound while f was positive instead
-- of negative, which never ended: every ordinary game failed with an underflow,
-- and no rating ever changed.
-- ---------------------------------------------------------------------------

CREATE OR REPLACE FUNCTION glicko2_update(
  p_rating DOUBLE PRECISION, p_rd DOUBLE PRECISION, p_vol DOUBLE PRECISION,
  p_opp_rating DOUBLE PRECISION, p_opp_rd DOUBLE PRECISION, p_score DOUBLE PRECISION,
  OUT rating DOUBLE PRECISION, OUT rd DOUBLE PRECISION, OUT vol DOUBLE PRECISION
) LANGUAGE plpgsql IMMUTABLE SET search_path = public AS $$
DECLARE
  c_tau   CONSTANT DOUBLE PRECISION := 0.5;
  c_scale CONSTANT DOUBLE PRECISION := 173.7178;
  mu    DOUBLE PRECISION := (p_rating - 1500) / c_scale;
  phi   DOUBLE PRECISION := p_rd / c_scale;
  phi_j DOUBLE PRECISION := p_opp_rd / c_scale;
  g     DOUBLE PRECISION := 1 / sqrt(1 + 3 * phi_j * phi_j / (pi() * pi()));
  e     DOUBLE PRECISION := 1 / (1 + exp(-g * (mu - (p_opp_rating - 1500) / c_scale)));
  v     DOUBLE PRECISION := 1 / (g * g * e * (1 - e));
  d2    DOUBLE PRECISION := (v * g * (p_score - e)) ^ 2;
  a     DOUBLE PRECISION := ln(p_vol * p_vol);
  lo    DOUBLE PRECISION := a;
  hi    DOUBLE PRECISION;
  mid   DOUBLE PRECISION;
  f_lo  DOUBLE PRECISION;
  f_hi  DOUBLE PRECISION;
  f_mid DOUBLE PRECISION;
  new_phi DOUBLE PRECISION;
BEGIN
  IF d2 > phi * phi + v THEN
    hi := ln(d2 - phi * phi - v);
  ELSE
    hi := a - c_tau;
    WHILE glicko2_f(hi, d2, phi, v, a, c_tau) < 0 LOOP
      hi := hi - c_tau;
    END LOOP;
  END IF;

  f_lo := glicko2_f(lo, d2, phi, v, a, c_tau);
  f_hi := glicko2_f(hi, d2, phi, v, a, c_tau);
  FOR i IN 1..100 LOOP
    EXIT WHEN abs(hi - lo) <= 0.000001;
    mid := lo + (lo - hi) * f_lo / (f_hi - f_lo);
    f_mid := glicko2_f(mid, d2, phi, v, a, c_tau);
    IF f_mid * f_hi <= 0 THEN
      lo := hi; f_lo := f_hi;
    ELSE
      f_lo := f_lo / 2;
    END IF;
    hi := mid; f_hi := f_mid;
  END LOOP;

  vol := exp(lo / 2);
  new_phi := 1 / sqrt(1 / (phi * phi + vol * vol) + 1 / v);
  rating := (mu + new_phi * new_phi * g * (p_score - e)) * c_scale + 1500;
  rd := new_phi * c_scale;
END; $$;

CREATE OR REPLACE FUNCTION glicko2_f(
  x DOUBLE PRECISION, d2 DOUBLE PRECISION, phi DOUBLE PRECISION,
  v DOUBLE PRECISION, a DOUBLE PRECISION, tau DOUBLE PRECISION
) RETURNS DOUBLE PRECISION LANGUAGE sql IMMUTABLE AS $$
  SELECT exp(x) * (d2 - phi * phi - v - exp(x)) / (2 * (phi * phi + v + exp(x)) ^ 2)
         - (x - a) / (tau * tau)
$$;

CREATE OR REPLACE FUNCTION rate_game(p_game_id UUID)
RETURNS void LANGUAGE plpgsql SECURITY DEFINER SET search_path = public AS $$
DECLARE
  v_game games;
  v_atk  profiles;
  v_def  profiles;
  a_score DOUBLE PRECISION;
  a_new  RECORD;
  d_new  RECORD;
BEGIN
  -- The lock makes two calls for one game take turns.
  SELECT * INTO v_game FROM games WHERE id = p_game_id FOR UPDATE;
  IF NOT FOUND OR v_game.status <> 'finished' OR v_game.is_rated IS NOT TRUE
     OR v_game.game_mode <> 'multiplayer' OR v_game.total_moves < 4
     OR v_game.attacker_id IS NULL OR v_game.defender_id IS NULL
     OR v_game.attacker_id = v_game.defender_id THEN
    RETURN;
  END IF;
  IF EXISTS (SELECT 1 FROM auth.users WHERE id IN (v_game.attacker_id, v_game.defender_id)
             AND raw_app_meta_data->>'provider' = 'anonymous') THEN RETURN; END IF;
  IF EXISTS (SELECT 1 FROM rating_history WHERE game_id = p_game_id) THEN RETURN; END IF;

  -- In a fixed order, so two games ending together cannot block each other.
  PERFORM 1 FROM profiles WHERE id IN (v_game.attacker_id, v_game.defender_id)
    ORDER BY id FOR UPDATE;
  SELECT * INTO v_atk FROM profiles WHERE id = v_game.attacker_id;
  IF NOT FOUND THEN RETURN; END IF;
  SELECT * INTO v_def FROM profiles WHERE id = v_game.defender_id;
  IF NOT FOUND THEN RETURN; END IF;

  a_score := CASE v_game.winner WHEN 'attacker' THEN 1 WHEN 'defender' THEN 0 ELSE 0.5 END;
  a_new := glicko2_update(v_atk.rating, v_atk.rating_rd, v_atk.rating_vol,
                          v_def.rating, v_def.rating_rd, a_score);
  d_new := glicko2_update(v_def.rating, v_def.rating_rd, v_def.rating_vol,
                          v_atk.rating, v_atk.rating_rd, 1 - a_score);

  INSERT INTO rating_history
    (user_id, game_id, rating_before, rd_before, vol_before,
     rating_after, rd_after, vol_after,
     opponent_rating, opponent_rd, score, time_control, variant, played_side)
  VALUES
    (v_atk.id, p_game_id, v_atk.rating, v_atk.rating_rd, v_atk.rating_vol,
     a_new.rating, a_new.rd, a_new.vol,
     v_def.rating, v_def.rating_rd, a_score, v_game.time_control, v_game.variant, 'attacker'),
    (v_def.id, p_game_id, v_def.rating, v_def.rating_rd, v_def.rating_vol,
     d_new.rating, d_new.rd, d_new.vol,
     v_atk.rating, v_atk.rating_rd, 1 - a_score, v_game.time_control, v_game.variant, 'defender');

  UPDATE profiles SET rating = a_new.rating, rating_rd = a_new.rd, rating_vol = a_new.vol,
    games_rated = games_rated + 1 WHERE id = v_atk.id;
  UPDATE profiles SET rating = d_new.rating, rating_rd = d_new.rd, rating_vol = d_new.vol,
    games_rated = games_rated + 1 WHERE id = v_def.id;
END; $$;

-- ---------------------------------------------------------------------------
-- Rate a game as it ends, however it ends. Only this trigger may do it: games
-- that ended before the guards above are not to be rated on request.
-- ---------------------------------------------------------------------------

REVOKE ALL ON FUNCTION rate_game(UUID) FROM PUBLIC, anon, authenticated;

-- The app still calls this after a game, to know when to reload the ratings.
CREATE OR REPLACE FUNCTION update_ratings(p_game_id UUID)
RETURNS void LANGUAGE sql SECURITY INVOKER SET search_path = public AS $$ $$;

CREATE OR REPLACE FUNCTION rate_finished_game()
RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER SET search_path = public AS $$
BEGIN
  PERFORM rate_game(NEW.id);
  RETURN NEW;
EXCEPTION WHEN OTHERS THEN
  -- A game must be able to end even if its rating fails.
  RAISE WARNING 'Rating game % failed: %', NEW.id, SQLERRM;
  RETURN NEW;
END; $$;

DROP TRIGGER IF EXISTS trg_rate_finished_game ON games;
CREATE TRIGGER trg_rate_finished_game
  AFTER UPDATE ON games FOR EACH ROW
  WHEN (NEW.status = 'finished' AND OLD.status IS DISTINCT FROM 'finished')
  EXECUTE FUNCTION rate_finished_game();
