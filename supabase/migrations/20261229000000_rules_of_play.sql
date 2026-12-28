-- ---------------------------------------------------------------------------
-- The rules of the game, so that a move between two people is checked before
-- it is saved, and the board decides who has won.
--
-- This is a second copy of src/Tafl/Game.hs and src/Tafl/Rules.hs. A change to
-- the rules has to be made in both, with a new rules version. The two are
-- compared by playing the games in e2e/games.txt, which the unit tests write
-- down from the Haskell copy (see "make games").
--
-- A board is a string of bytes, row by row, with a border around it:
--   #  border           1  attacker      0  empty square
--   x  empty corner     2  defender      *  empty throne
--                       3  king
-- so for a board n squares wide, a square's neighbours are at -1, +1, -(n + 2)
-- and +(n + 2).
--
-- The schema is not one that the API serves.
-- ---------------------------------------------------------------------------

CREATE SCHEMA IF NOT EXISTS tafl;
GRANT USAGE ON SCHEMA tafl TO anon, authenticated;

CREATE TYPE tafl.ruleset AS (
  two_take_king       BOOLEAN,  -- away from the throne, the king falls like a soldier
  soldiers_cross      BOOLEAN,  -- soldiers may pass over the empty throne
  repetition_loses    BOOLEAN,  -- repeating is a loss for the defenders, not a draw
  shield_walls        BOOLEAN,
  walls_from_front    BOOLEAN,  -- a shield wall may also be closed from in front
  walls_past_king     BOOLEAN,  -- a row with the king in it still loses its other pieces
  exit_forts          BOOLEAN,
  fort_needs_mobility BOOLEAN,
  edge_escape         BOOLEAN,
  corner_width        INT       -- 0 when the corners are ordinary squares
);

CREATE FUNCTION tafl.rules_for(p_version INT, p_variant TEXT)
RETURNS tafl.ruleset LANGUAGE plpgsql IMMUTABLE AS $$
DECLARE
  small BOOLEAN := p_variant IN ('brandubh', 'tablut');
  r tafl.ruleset;
BEGIN
  r.corner_width := CASE p_variant WHEN 'alea-evangelii' THEN 2 ELSE 1 END;
  r.edge_escape := false;
  IF p_version <= 1 THEN
    r.two_take_king := false;   r.soldiers_cross := false;   r.repetition_loses := false;
    r.shield_walls := true;     r.walls_from_front := true;  r.walls_past_king := false;
    r.exit_forts := true;       r.fort_needs_mobility := NOT small;
  ELSE
    r.two_take_king := small;   r.soldiers_cross := true;    r.repetition_loses := true;
    r.shield_walls := NOT small; r.walls_from_front := false; r.walls_past_king := true;
    r.exit_forts := NOT small;  r.fort_needs_mobility := true;
    IF p_variant = 'tablut' THEN
      r.edge_escape := true;
      r.corner_width := 0;
    END IF;
  END IF;
  RETURN r;
END; $$;

CREATE FUNCTION tafl.layout(p_variant TEXT)
RETURNS TEXT[] LANGUAGE sql IMMUTABLE AS $$
  SELECT CASE p_variant
    WHEN 'brandubh' THEN ARRAY[
      '...a...',
      '...a...',
      '...d...',
      'aadkdaa',
      '...d...',
      '...a...',
      '...a...']
    WHEN 'tablut' THEN ARRAY[
      '...aaa...',
      '....a....',
      '....d....',
      'a...d...a',
      'aaddkddaa',
      'a...d...a',
      '....d....',
      '....a....',
      '...aaa...']
    WHEN 'copenhagen' THEN ARRAY[
      '...aaaaa...',
      '.....a.....',
      '...........',
      'a....d....a',
      'a...ddd...a',
      'aa.ddkdd.aa',
      'a...ddd...a',
      'a....d....a',
      '...........',
      '.....a.....',
      '...aaaaa...']
    WHEN 'line' THEN ARRAY[
      '...aaaaa...',
      '.....a.....',
      '.....d.....',
      'a....d....a',
      'a....d....a',
      'aadddkdddaa',
      'a....d....a',
      'a....d....a',
      '.....d.....',
      '.....a.....',
      '...aaaaa...']
    WHEN 'tawlbwrdd' THEN ARRAY[
      '....aaa....',
      '....a.a....',
      '.....a.....',
      '.....d.....',
      'aa..ddd..aa',
      'a.addkdda.a',
      'aa..ddd..aa',
      '.....d.....',
      '.....a.....',
      '....a.a....',
      '....aaa....']
    WHEN 'lewis' THEN ARRAY[
      '....aaa....',
      '....aaa....',
      '.....d.....',
      '.....d.....',
      'aa...d...aa',
      'aadddkdddaa',
      'aa...d...aa',
      '.....d.....',
      '.....d.....',
      '....aaa....',
      '....aaa....']
    WHEN 'parlett' THEN ARRAY[
      '....aaaaa....',
      '.....a.a.....',
      '......a......',
      '......d......',
      'a...d...d...a',
      'aa...ddd...aa',
      'a.ad.dkd.da.a',
      'aa...ddd...aa',
      'a...d...d...a',
      '......d......',
      '......a......',
      '.....a.a.....',
      '....aaaaa....']
    WHEN 'damien-walker' THEN ARRAY[
      '.....aaaaa.....',
      '......aaa......',
      '.......a.......',
      '.......a.......',
      '.......d.......',
      'a.....ddd.....a',
      'aa...d.d.d...aa',
      'aaaadddkdddaaaa',
      'aa...d.d.d...aa',
      'a.....ddd.....a',
      '.......d.......',
      '.......a.......',
      '.......a.......',
      '......aaa......',
      '.....aaaaa.....']
    WHEN 'alea-evangelii' THEN ARRAY[
      '..a..a.......a..a..',
      '...................',
      'a....a.......a....a',
      '.......a.a.a.......',
      '......a.d.d.a......',
      'a.a..a.......a..a.a',
      '....a....d....a....',
      '...a....d.d....a...',
      '....d..d.d.d..d....',
      '...a..d.dkd.d..a...',
      '....d..d.d.d..d....',
      '...a....d.d....a...',
      '....a....d....a....',
      'a.a..a.......a..a.a',
      '......a.d.d.a......',
      '.......a.a.a.......',
      'a....a.......a....a',
      '...................',
      '..a..a.......a..a..']
  END
$$;

-- A board from rows of . a d k, with its border, throne and corners.
CREATE FUNCTION tafl.board_from(p_rows TEXT[], p_corner_width INT)
RETURNS BYTEA LANGUAGE plpgsql IMMUTABLE AS $$
DECLARE
  n INT := cardinality(p_rows);
  k INT := p_corner_width;
  t TEXT := repeat('#', n + 2);
  ch TEXT;
BEGIN
  FOR r IN 0 .. n - 1 LOOP
    t := t || '#';
    FOR c IN 0 .. n - 1 LOOP
      ch := translate(substr(p_rows[r + 1], c + 1, 1), '.adk', '0123');
      IF ch = '0' THEN
        IF r = n / 2 AND c = n / 2 THEN ch := '*';
        ELSIF (r < k OR r >= n - k) AND (c < k OR c >= n - k) THEN ch := 'x';
        END IF;
      END IF;
      t := t || ch;
    END LOOP;
    t := t || '#';
  END LOOP;
  RETURN convert_to(t || repeat('#', n + 2), 'UTF8');
END; $$;

-- The squares reached from one square over squares of the given kinds, and the
-- others that they touch.
CREATE FUNCTION tafl.flood(b BYTEA, w INT, p_start INT, p_open TEXT, p_diagonal BOOLEAN,
  OUT inside INT[], OUT touched INT[])
LANGUAGE plpgsql IMMUTABLE AS $$
DECLARE
  dirs INT[] := CASE WHEN p_diagonal
    THEN ARRAY[-1, 1, -w, w, -w - 1, -w + 1, w - 1, w + 1] ELSE ARRAY[-1, 1, -w, w] END;
  seen BYTEA := set_byte(b, p_start, 0);  -- 0 marks a square that has been met
  done INT := 0;
  d INT;
  i INT;
BEGIN
  inside := ARRAY[p_start];
  touched := '{}';
  WHILE done < cardinality(inside) LOOP
    done := done + 1;
    FOREACH d IN ARRAY dirs LOOP
      i := inside[done] + d;
      CONTINUE WHEN get_byte(seen, i) = 0;
      IF strpos(p_open, chr(get_byte(b, i))) > 0 THEN
        inside := inside || i;
      ELSE
        touched := touched || i;
      END IF;
      seen := set_byte(seen, i, 0);
    END LOOP;
  END LOOP;
END; $$;

-- Whether the piece may move from one square to the other. It lands on empty
-- squares, and the king on the throne and corners too.
CREATE FUNCTION tafl.can_reach(b BYTEA, w INT, r tafl.ruleset, f INT, t INT)
RETURNS BOOLEAN LANGUAGE plpgsql IMMUTABLE AS $$
DECLARE
  king BOOLEAN := get_byte(b, f) = ascii('3');
  step INT;
  i INT := f;
  ch TEXT;
BEGIN
  IF f = t THEN RETURN false;
  ELSIF f / w = t / w THEN step := sign(t - f);
  ELSIF f % w = t % w THEN step := w * sign(t - f);
  ELSE RETURN false;
  END IF;
  LOOP
    i := i + step;
    ch := chr(get_byte(b, i));
    IF ch = '0' OR (king AND ch IN ('x', '*')) THEN
      IF i = t THEN RETURN true; END IF;
    ELSIF i = t OR ch <> '*' OR NOT r.soldiers_cross THEN
      RETURN false;
    END IF;
  END LOOP;
END; $$;

CREATE FUNCTION tafl.can_move(b BYTEA, w INT, r tafl.ruleset, f INT)
RETURNS BOOLEAN LANGUAGE plpgsql IMMUTABLE AS $$
DECLARE
  d INT;
  ch TEXT;
BEGIN
  FOREACH d IN ARRAY ARRAY[-1, 1, -w, w] LOOP
    ch := chr(get_byte(b, f + d));
    IF ch = '0' OR (ch IN ('x', '*') AND get_byte(b, f) = ascii('3'))
       OR (ch = '*' AND r.soldiers_cross AND get_byte(b, f + 2 * d) = ascii('0')) THEN
      RETURN true;
    END IF;
  END LOOP;
  RETURN false;
END; $$;

-- The pieces taken by the one that has just landed. Pieces take with their own
-- side, the king included, and with empty corners and the empty throne.
CREATE FUNCTION tafl.captures(b BYTEA, w INT, r tafl.ruleset, p_landing INT)
RETURNS INT[] LANGUAGE plpgsql IMMUTABLE AS $$
DECLARE
  attacking BOOLEAN := get_byte(b, p_landing) = ascii('1');
  friends TEXT := CASE WHEN attacking THEN '1x*' ELSE '23x*' END;
  enemies TEXT := CASE WHEN attacking THEN '23' ELSE '1' END;
  throne  INT := length(b) / 2;
  king    CONSTANT INT := ascii('3');
  taken   INT[] := '{}';
  run     INT[];
  d INT;
  e INT;
  i INT;
  ends INT;
BEGIN
  FOREACH d IN ARRAY ARRAY[-1, 1, -w, w] LOOP
    i := p_landing + d;
    CONTINUE WHEN strpos(enemies, chr(get_byte(b, i))) = 0;
    IF get_byte(b, i) <> king
       OR (r.two_take_king AND i <> throne AND abs(i - throne) NOT IN (1, w)) THEN
      IF strpos(friends, chr(get_byte(b, i + d))) > 0 THEN taken := taken || i; END IF;
    ELSIF strpos(friends, chr(get_byte(b, i - 1))) > 0 AND strpos(friends, chr(get_byte(b, i + 1))) > 0
      AND strpos(friends, chr(get_byte(b, i - w))) > 0 AND strpos(friends, chr(get_byte(b, i + w))) > 0 THEN
      taken := taken || i;
    END IF;
  END LOOP;

  IF NOT r.shield_walls THEN RETURN taken; END IF;

  -- d points off the board, and e runs along that edge.
  FOREACH d IN ARRAY ARRAY[-1, 1, -w, w] LOOP
    IF get_byte(b, p_landing + d) = ascii('#') THEN
      -- The piece landed on the edge, at one end of a row.
      FOREACH e IN ARRAY CASE WHEN abs(d) = 1 THEN ARRAY[-w, w] ELSE ARRAY[-1, 1] END LOOP
        run := '{}';
        i := p_landing + e;
        WHILE strpos(enemies, chr(get_byte(b, i))) > 0 AND strpos(friends, chr(get_byte(b, i - d))) > 0
          AND (r.walls_past_king OR get_byte(b, i) <> king) LOOP
          run := run || i;
          i := i + e;
        END LOOP;
        IF cardinality(run) >= 2 AND strpos(friends, chr(get_byte(b, i))) > 0 THEN
          FOREACH i IN ARRAY run LOOP
            IF get_byte(b, i) <> king THEN taken := taken || i; END IF;
          END LOOP;
        END IF;
      END LOOP;
    ELSIF r.walls_from_front AND get_byte(b, p_landing + 2 * d) = ascii('#')
      AND strpos(enemies, chr(get_byte(b, p_landing + d))) > 0
      AND get_byte(b, p_landing + d) <> king THEN
      -- The piece landed in front of a row, whose ends may both be held.
      run := ARRAY[p_landing + d];
      ends := 0;
      FOREACH e IN ARRAY CASE WHEN abs(d) = 1 THEN ARRAY[-w, w] ELSE ARRAY[-1, 1] END LOOP
        i := p_landing + d + e;
        WHILE strpos(enemies, chr(get_byte(b, i))) > 0 AND strpos(friends, chr(get_byte(b, i - d))) > 0
          AND get_byte(b, i) <> king LOOP
          run := run || i;
          i := i + e;
        END LOOP;
        IF strpos(friends, chr(get_byte(b, i))) > 0 THEN ends := ends + 1; END IF;
      END LOOP;
      IF cardinality(run) >= 2 AND ends = 2 THEN taken := taken || run; END IF;
    END IF;
  END LOOP;
  RETURN taken;
END; $$;

-- What an emptied square turns into.
CREATE FUNCTION tafl.emptied(b BYTEA, w INT, r tafl.ruleset, i INT)
RETURNS INT LANGUAGE sql IMMUTABLE AS $$
  SELECT ascii(CASE
    WHEN i = length(b) / 2 THEN '*'
    WHEN (i / w <= r.corner_width OR i / w >= w - 1 - r.corner_width)
     AND (i % w <= r.corner_width OR i % w >= w - 1 - r.corner_width) THEN 'x'
    ELSE '0' END)
$$;

-- The board once a piece has moved and taken what it takes.
CREATE FUNCTION tafl.advance(b BYTEA, w INT, r tafl.ruleset, f INT, t INT)
RETURNS BYTEA LANGUAGE plpgsql IMMUTABLE AS $$
DECLARE
  i INT;
BEGIN
  b := set_byte(set_byte(b, t, get_byte(b, f)), f, tafl.emptied(b, w, r, f));
  FOREACH i IN ARRAY tafl.captures(b, w, r, t) LOOP
    b := set_byte(b, i, tafl.emptied(b, w, r, i));
  END LOOP;
  RETURN b;
END; $$;

-- Whether the attackers have closed in every defender. When some defenders are
-- outside the ring around the king, a wider ring may still hold them all.
CREATE FUNCTION tafl.surrounded(b BYTEA, w INT, p_king INT)
RETURNS BOOLEAN LANGUAGE plpgsql IMMUTABLE AS $$
DECLARE
  defenders INT := length(b) - length(replace(convert_from(b, 'UTF8'), '2', ''));
  held INT;
  f RECORD;
  i INT;
BEGIN
  LOOP
    f := tafl.flood(b, w, p_king, '023x*', false);
    held := 0;
    FOREACH i IN ARRAY f.touched LOOP
      IF get_byte(b, i) = ascii('#') THEN RETURN false; END IF;
      b := set_byte(b, i, ascii('0'));
    END LOOP;
    FOREACH i IN ARRAY f.inside LOOP
      IF get_byte(b, i) = ascii('2') THEN held := held + 1; END IF;
    END LOOP;
    IF held = defenders THEN RETURN true; END IF;
  END LOOP;
END; $$;

-- Whether a wall of defenders that the attackers cannot break joins the edge on
-- both sides of the king. Defenders that could be taken are left out, and the
-- rest looked at again.
CREATE FUNCTION tafl.fort_holds(b BYTEA, w INT, p_king INT)
RETURNS BOOLEAN LANGUAGE plpgsql IMMUTABLE AS $$
DECLARE
  -- Along the edge the king is on.
  on_row BOOLEAN := p_king / w IN (1, w - 2);
  near   INT[] := (tafl.flood(b, w, p_king, '013x*', false)).touched;
  before INT[] := '{}';
  after  INT[] := '{}';
  checked INT[] := '{}';
  wall   INT[];
  weak   INT[];
  walled BYTEA;
  f RECORD;
  d INT;
  i INT;
  s INT;
  j INT;
  threats INT;
BEGIN
  FOREACH i IN ARRAY near LOOP
    IF get_byte(b, i) = ascii('2')
       AND (CASE WHEN on_row THEN i / w = p_king / w ELSE i % w = p_king % w END) THEN
      IF i < p_king THEN before := before || i; ELSE after := after || i; END IF;
    END IF;
  END LOOP;

  FOREACH s IN ARRAY before LOOP
    CONTINUE WHEN s = ANY (checked);
    wall := (tafl.flood(b, w, s, '2', true)).inside;
    CONTINUE WHEN NOT wall && after;
    checked := checked || wall;

    walled := b;
    FOREACH i IN ARRAY wall LOOP walled := set_byte(walled, i, ascii('S')); END LOOP;
    f := tafl.flood(walled, w, p_king, '0123x*', false);
    FOREACH i IN ARRAY f.inside LOOP
      IF get_byte(b, i) = ascii('1') THEN RETURN false; END IF;
    END LOOP;

    weak := '{}';
    FOREACH i IN ARRAY f.touched LOOP
      CONTINUE WHEN get_byte(walled, i) <> ascii('S');
      FOREACH d IN ARRAY ARRAY[1, w] LOOP
        threats := 0;
        FOREACH j IN ARRAY ARRAY[i - d, i + d] LOOP
          IF chr(get_byte(walled, j)) IN ('0', '1', 'x', '*') AND NOT j = ANY (f.inside)
             -- A closed pocket with no attacker in it is safe.
             AND EXISTS (SELECT 1 FROM unnest((tafl.flood(walled, w, j, '0123x*', false)).inside) q
                         WHERE get_byte(b, q) = ascii('1')) THEN
            threats := threats + 1;
          END IF;
        END LOOP;
        IF threats = 2 THEN weak := weak || i; END IF;
      END LOOP;
    END LOOP;

    IF cardinality(weak) > 0 THEN
      walled := b;
      FOREACH i IN ARRAY weak LOOP walled := set_byte(walled, i, ascii('0')); END LOOP;
      IF NOT tafl.fort_holds(walled, w, p_king) THEN RETURN false; END IF;
    END IF;
  END LOOP;
  RETURN cardinality(checked) > 0;
END; $$;

CREATE FUNCTION tafl.on_edge(b BYTEA, w INT, i INT)
RETURNS BOOLEAN LANGUAGE sql IMMUTABLE AS $$
  SELECT i / w IN (1, w - 2) OR i % w IN (1, w - 2)
$$;

-- How the game stands with p_side to move, apart from repeated positions.
CREATE FUNCTION tafl.outcome(b BYTEA, w INT, r tafl.ruleset, p_side TEXT,
  OUT finished BOOLEAN, OUT winner TEXT, OUT result_desc TEXT)
LANGUAGE plpgsql IMMUTABLE AS $$
DECLARE
  king INT := strpos(convert_from(b, 'UTF8'), '3') - 1;
  n    INT := w - 2;
  k    INT := r.corner_width;
  kr   INT := king / w - 1;
  kc   INT := king % w - 1;
  line INT := 0;
  cornered BOOLEAN;
BEGIN
  finished := true;
  IF king >= 0 THEN
    winner := 'defender';
    result_desc := 'King escaped!';
    cornered := (kr < k OR kr >= n - k) AND (kc < k OR kc >= n - k);
    IF cornered OR (r.edge_escape AND tafl.on_edge(b, w, king)) THEN RETURN; END IF;

    IF r.exit_forts AND tafl.on_edge(b, w, king)
       AND (NOT r.fort_needs_mobility OR tafl.can_move(b, w, r, king)) THEN
      FOR i IN 1 .. n LOOP
        IF get_byte(b, CASE WHEN kr IN (0, n - 1) THEN (kr + 1) * w + i ELSE i * w + kc + 1 END) = ascii('2') THEN
          line := line + 1;
        END IF;
      END LOOP;
      IF line >= 2 AND tafl.fort_holds(b, w, king) THEN
        result_desc := 'King escaped through exit fort!';
        RETURN;
      END IF;
    END IF;
  END IF;

  winner := 'attacker';
  IF king < 0 THEN
    result_desc := 'King captured!';
    RETURN;
  ELSIF tafl.surrounded(b, w, king) THEN
    result_desc := 'Defenders surrounded!';
    RETURN;
  END IF;

  FOR i IN w + 1 .. length(b) - w - 2 LOOP
    IF strpos(CASE p_side WHEN 'attacker' THEN '1' ELSE '23' END, chr(get_byte(b, i))) > 0
       AND tafl.can_move(b, w, r, i) THEN
      finished := false;
      winner := NULL;
      result_desc := '';
      RETURN;
    END IF;
  END LOOP;
  winner := CASE p_side WHEN 'attacker' THEN 'defender' ELSE 'attacker' END;
  result_desc := 'No legal moves!';
END; $$;

CREATE FUNCTION tafl.turned(b BYTEA, w INT)
RETURNS BYTEA LANGUAGE plpgsql IMMUTABLE AS $$
DECLARE
  t BYTEA := b;
BEGIN
  FOR y IN 0 .. w - 1 LOOP
    FOR x IN 0 .. w - 1 LOOP
      t := set_byte(t, y * w + x, get_byte(b, (w - 1 - x) * w + y));
    END LOOP;
  END LOOP;
  RETURN t;
END; $$;

-- Plays a game from the start. The last move is checked against the rules, and
-- the result is the one it leads to. The moves before it were checked as they
-- were saved, or were made before there were any checks.
CREATE FUNCTION tafl.play(p_variant TEXT, p_version INT, p_moves JSONB,
  OUT legal BOOLEAN, OUT finished BOOLEAN, OUT winner TEXT, OUT result_desc TEXT, OUT board BYTEA)
LANGUAGE plpgsql IMMUTABLE AS $$
DECLARE
  r     tafl.ruleset := tafl.rules_for(p_version, p_variant);
  rows  TEXT[] := tafl.layout(p_variant);
  n     INT := cardinality(rows);
  w     INT := n + 2;
  total INT := jsonb_array_length(p_moves);
  past  BYTEA[];
  same  BYTEA[];
  side  TEXT := 'attacker';
  times INT;
  m JSONB;
  f INT;
  t INT;
BEGIN
  IF rows IS NULL THEN RAISE EXCEPTION 'Unknown board.'; END IF;
  board := tafl.board_from(rows, r.corner_width);
  past := ARRAY[board];
  legal := true;

  FOR k IN 0 .. total - 1 LOOP
    m := p_moves -> k;
    IF GREATEST((m #>> '{0,0}')::int, (m #>> '{0,1}')::int, (m #>> '{1,0}')::int, (m #>> '{1,1}')::int) >= n THEN
      legal := false;
      RETURN;
    END IF;
    f := ((m #>> '{0,0}')::int + 1) * w + (m #>> '{0,1}')::int + 1;
    t := ((m #>> '{1,0}')::int + 1) * w + (m #>> '{1,1}')::int + 1;
    IF k = total - 1 AND NOT (
         strpos(CASE side WHEN 'attacker' THEN '1' ELSE '23' END, chr(get_byte(board, f))) > 0
         AND tafl.can_reach(board, w, r, f, t)) THEN
      legal := false;
      RETURN;
    END IF;
    board := tafl.advance(board, w, r, f, t);
    side := CASE side WHEN 'attacker' THEN 'defender' ELSE 'attacker' END;
    past := past || board;
  END LOOP;

  -- The third time a position comes up. Where that is a loss, it is the same
  -- position only with the same side to move. Where it is a draw, turned and
  -- mirrored boards count too.
  IF r.repetition_loses THEN
    SELECT count(*) INTO times FROM unnest(past) WITH ORDINALITY AS p(b, k)
      WHERE p.b = board AND p.k % 2 = cardinality(past) % 2;
  ELSE
    same := ARRAY[board];
    FOR k IN 1 .. 3 LOOP same := same || tafl.turned(same[k], w); END LOOP;
    -- The rows in the opposite order make the mirror image.
    FOR k IN 1 .. 4 LOOP
      SELECT same || string_agg(substr(same[k], (w - y) * w + 1, w), ''::bytea ORDER BY y)
        INTO same FROM generate_series(1, w) y;
    END LOOP;
    SELECT count(*) INTO times FROM unnest(past) p WHERE p = ANY (same);
  END IF;
  IF times >= 3 THEN
    finished := true;
    winner := CASE WHEN r.repetition_loses THEN 'attacker' END;
    result_desc := CASE WHEN r.repetition_loses THEN 'Position repeated three times' ELSE 'Draw on repetition' END;
    RETURN;
  END IF;

  SELECT o.finished, o.winner, o.result_desc INTO finished, winner, result_desc
    FROM tafl.outcome(board, w, r, side) o;
END; $$;

-- The rules that new games are played by: currentRulesVersion in Rules.hs.
CREATE FUNCTION tafl.current_version()
RETURNS INT LANGUAGE sql IMMUTABLE AS $$ SELECT 2 $$;

-- ---------------------------------------------------------------------------
-- The guard on new games, as before but for the rules: they are always the
-- current ones. An opponent would not know that a game had others.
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

  IF NEW.rules_version IS DISTINCT FROM tafl.current_version() THEN
    RAISE EXCEPTION 'The rules have changed. Reload the page to start a game.';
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

-- ---------------------------------------------------------------------------
-- The guard on a player's changes, as before but for the rules: a move has to
-- be legal, and only the board can end a game by a move.
-- ---------------------------------------------------------------------------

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
  played  RECORD;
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
    played := tafl.play(OLD.variant, OLD.rules_version, NEW.moves);
    IF NOT played.legal THEN
      RAISE EXCEPTION 'The rules do not allow that move.';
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

  -- The board says whether a move ends the game, and who has won.
  IF moved THEN
    IF played.finished THEN
      g.status := 'finished';
      g.winner := played.winner;
      g.result_desc := played.result_desc;
    ELSIF NEW.status IS DISTINCT FROM 'active' THEN
      RAISE EXCEPTION 'This game is not over.';
    END IF;
  ELSIF NEW.status = 'finished' THEN
    g.status := 'finished';
    g.winner := NEW.winner;
    IF NEW.winner IS NULL THEN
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
