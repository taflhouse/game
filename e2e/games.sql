-- Puts the lines of games.txt through the database's rules, and returns the
-- lines where it disagrees.
WITH line AS (
  SELECT row_number() OVER () AS id, string_to_array(l, ' ') AS f FROM unnest($1::text[]) l
), played AS (
  SELECT id, f[2] AS variant, f[3]::int AS version, f[5]::int AS n_moves, f[6] AS after, f[7] AS result,
         CASE length(f[4]) / 4 % 2 WHEN 0 THEN 'attacker' ELSE 'defender' END AS side,
         p.board, p.legal, p.finished, p.winner, p.result_desc
  FROM line, LATERAL (
    SELECT COALESCE(jsonb_agg(jsonb_build_array(jsonb_build_array(c[1], c[2]), jsonb_build_array(c[3], c[4])) ORDER BY i), '[]') AS moves
    FROM generate_series(1, length(f[4]), 4) i,
         LATERAL (SELECT array_agg(ascii(substr(f[4], i + j, 1)) - 97 ORDER BY j) AS c FROM generate_series(0, 3) j) s
  ) m, LATERAL tafl.play(f[2], f[3]::int, m.moves) p
  WHERE f[1] = 'game'
), placed AS (
  SELECT id, f[7]::int AS n_moves, f[8] AS after, f[9] AS result, r, w, before, moved.board, side, o.*,
         -- A position is counted before its move, and a game at its end.
         tafl.can_reach(before, w, r, s.a, s.b) AS legal
  FROM line,
    LATERAL (SELECT tafl.rules_for(f[3]::int, f[2]) AS r, cardinality(tafl.layout(f[2])) + 2 AS w, f[4] AS side) x,
    LATERAL (SELECT tafl.board_from(string_to_array(f[5], '/'), (r).corner_width) AS before) b,
    LATERAL (SELECT (ascii(substr(f[6], 1, 1)) - 96) * w + ascii(substr(f[6], 2, 1)) - 96 AS a,
                    (ascii(substr(f[6], 3, 1)) - 96) * w + ascii(substr(f[6], 4, 1)) - 96 AS b) s,
    LATERAL (SELECT tafl.advance(before, w, r, s.a, s.b) AS board) moved,
    LATERAL tafl.outcome(moved.board, w, r, CASE side WHEN 'attacker' THEN 'defender' ELSE 'attacker' END) o
  WHERE f[1] = 'position'
), answer AS (
  SELECT id, board, after, legal, finished, winner, result_desc, result, n_moves, board AS counted, side,
         tafl.rules_for(version, variant) AS r, cardinality(tafl.layout(variant)) + 2 AS w FROM played
  UNION ALL
  SELECT id, board, after, legal, finished, winner, result_desc, result, n_moves, before, side, r, w FROM placed
)
SELECT array_to_string(f, ' ') AS line, a.legal, a.finished, a.winner, a.result_desc, counted.n AS n_moves,
       convert_from(a.board, 'UTF8') AS board
FROM answer a JOIN line USING (id),
  LATERAL (
    SELECT count(*) AS n FROM generate_series(w + 1, length(counted) - w - 2) i, generate_series(w + 1, length(counted) - w - 2) j
    WHERE strpos(CASE side WHEN 'attacker' THEN '1' ELSE '23' END, chr(get_byte(counted, i))) > 0
      AND CASE WHEN i / w = j / w OR i % w = j % w THEN chr(get_byte(counted, j)) IN ('0', 'x', '*') AND tafl.can_reach(counted, w, r, i, j) END
  ) counted
WHERE (a.legal
   AND a.board = tafl.board_from(string_to_array(a.after, '/'), (r).corner_width)
   AND counted.n = a.n_moves
   AND CASE WHEN a.finished THEN COALESCE(a.winner, 'nobody') || ':' || replace(a.result_desc, ' ', '_') ELSE 'playing' END = a.result
  ) IS NOT TRUE
