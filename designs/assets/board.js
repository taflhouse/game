/* Taflhouse design mockups — shared board renderer.
 *
 * Draws a tafl board in the same wood / brass / ebony / bone treatment as the
 * hero board in designs/index.html, for any variant and any position.
 *
 *   Tafl.layouts.copenhagen            -> array of strings, '.' empty, 'a' attacker, 'd' defender, 'k' king
 *   Tafl.render(el, opts)              -> draws an <svg> into el, returns a handle
 *
 * opts:
 *   layout     string[]  (required) rows top-to-bottom
 *   title      string    accessible title
 *   desc       string    accessible description
 *   coords     bool      draw a–k / 1–11 labels (default true)
 *   lastMove   [[r,c],[r,c]]   highlight origin + destination
 *   selected   [r,c]     ring a piece
 *   targets    [[r,c],…] small dots for legal destinations
 *   marks      [{at:[r,c], kind:'capture'|'threat'|'hint'}]
 *   arrows     [{from:[r,c], to:[r,c]}]
 *   onSquare   function(r, c, piece) — makes squares clickable
 *   cornerWidth  corner block size (default 1; 2 on 19×19, per cornerBaseWidth)
 *
 * Coordinates are [row, col] with row 0 at the top, matching Tafl.Board.Coords.
 * Algebraic labels: column a.. from the left, rank 1 at the bottom.
 */
(function () {
  var NS = 'http://www.w3.org/2000/svg';
  var uid = 0;

  var layouts = {
    brandubh: ['...a...', '...a...', '...d...', 'aadkdaa', '...d...', '...a...', '...a...'],
    tablut: ['...aaa...', '....a....', '....d....', 'a...d...a', 'aaddkddaa', 'a...d...a', '....d....', '....a....', '...aaa...'],
    copenhagen: ['...aaaaa...', '.....a.....', '...........', 'a....d....a', 'a...ddd...a', 'aa.ddkdd.aa', 'a...ddd...a', 'a....d....a', '...........', '.....a.....', '...aaaaa...'],
    line: ['...aaaaa...', '.....a.....', '.....d.....', 'a....d....a', 'a....d....a', 'aadddkdddaa', 'a....d....a', 'a....d....a', '.....d.....', '.....a.....', '...aaaaa...'],
    tawlbwrdd: ['....aaa....', '....a.a....', '.....a.....', '.....d.....', 'aa..ddd..aa', 'a.addkdda.a', 'aa..ddd..aa', '.....d.....', '.....a.....', '....a.a....', '....aaa....'],
    lewis: ['....aaa....', '....aaa....', '.....d.....', '.....d.....', 'aa...d...aa', 'aadddkdddaa', 'aa...d...aa', '.....d.....', '.....d.....', '....aaa....', '....aaa....'],
    parlett: ['....aaaaa....', '.....a.a.....', '......a......', '......d......', 'a...d...d...a', 'aa...ddd...aa', 'a.ad.dkd.da.a', 'aa...ddd...aa', 'a...d...d...a', '......d......', '......a......', '.....a.a.....', '....aaaaa....'],
    walker: ['.....aaaaa.....', '......aaa......', '.......a.......', '.......a.......', '.......d.......', 'a.....ddd.....a', 'aa...d.d.d...aa', 'aaaadddkdddaaaa', 'aa...d.d.d...aa', 'a.....ddd.....a', '.......d.......', '.......a.......', '.......a.......', '......aaa......', '.....aaaaa.....'],
    alea: ['..a..a.......a..a..', '...................', 'a....a.......a....a', '.......a.a.a.......', '......a.d.d.a......', 'a.a..a.......a..a.a', '....a....d....a....', '...a....d.d....a...', '....d..d.d.d..d....', '...a..d.dkd.d..a...', '....d..d.d.d..d....', '...a....d.d....a...', '....a....d....a....', 'a.a..a.......a..a.a', '......a.d.d.a......', '.......a.a.a.......', 'a....a.......a....a', '...................', '..a..a.......a..a..']
  };

  // Names, provenance and one-line notes as in app/App/View/Lounge.hs (variantNotes).
  // Every variant uses Copenhagen rules in Taflhouse: the king wins on a corner.
  var variants = [
    { id: 'brandubh', name: 'Brandubh', size: 7, origin: 'Ireland', note: 'Quick and sharp; a game over a cup of tea.' },
    { id: 'tablut', name: 'Tablut', size: 9, origin: 'S\u00e1pmi, recorded by Linnaeus, 1732', note: 'The northern game, as Linnaeus wrote it down.' },
    { id: 'copenhagen', name: 'Copenhagen', size: 11, origin: 'Modern tournament rules for Hnefatafl', note: 'Shield walls, edge forts and the full 11\u00d711 board.', house: true },
    { id: 'line', name: 'Line', size: 11, origin: 'Alternative opening array', note: 'Same board, a different way of setting out the pieces.' },
    { id: 'tawlbwrdd', name: 'Tawlbwrdd', size: 11, origin: 'Wales', note: 'The Welsh \u2018throw board\u2019, with a crowded centre.' },
    { id: 'lewis', name: 'Lewis', size: 11, origin: 'Isle of Lewis, Outer Hebrides', note: 'An island variant with its own defensive shape.' },
    { id: 'parlett', name: 'Parlett', size: 13, origin: 'Modern design, David Parlett', note: 'More room to manoeuvre; long plans reward patience.' },
    { id: 'walker', name: 'Damian Walker', size: 15, origin: 'Modern design', note: 'A broad field for those who find 11\u00d711 too tight.' },
    { id: 'alea', name: 'Alea Evangelii', size: 19, origin: 'Medieval manuscript, Corpus Christi College, Oxford', note: 'The great board, with widened corners for the king.' }
  ];

  function el(name, attrs, parent) {
    var n = document.createElementNS(NS, name);
    for (var k in attrs) if (attrs[k] !== undefined && attrs[k] !== null) n.setAttribute(k, attrs[k]);
    if (parent) parent.appendChild(n);
    return n;
  }

  function algebraic(r, c, n) { return String.fromCharCode(97 + c) + (n - r); }

  function render(host, opts) {
    var layout = opts.layout;
    var n = layout.length;
    var coords = opts.coords !== false;
    var id = 'tb' + (++uid);
    var margin = coords ? 36 : 22;
    var cell = 40;
    var field = n * cell;
    var W = field + margin * 2;
    var x0 = margin, y0 = margin;

    var svg = el('svg', { viewBox: '0 0 ' + W + ' ' + W, class: 'block h-auto w-full select-none', role: 'img', 'aria-labelledby': id + '-t' + (opts.desc ? ' ' + id + '-d' : '') });
    el('title', { id: id + '-t' }, svg).textContent = opts.title || 'Tafl board, ' + n + ' by ' + n;
    if (opts.desc) el('desc', { id: id + '-d' }, svg).textContent = opts.desc;

    var defs = el('defs', {}, svg);
    defs.innerHTML =
      '<linearGradient id="' + id + '-frame" x1="0" y1="0" x2="1" y2="1"><stop offset="0" class="[stop-color:color-mix(in_oklab,var(--color-secondary)_88%,white)]"/><stop offset=".55" class="[stop-color:var(--color-secondary)]"/><stop offset="1" class="[stop-color:color-mix(in_oklab,var(--color-secondary)_62%,black)]"/></linearGradient>' +
      '<linearGradient id="' + id + '-field" x1="0" y1="0" x2="1" y2="1"><stop offset="0" stop-color="#e3c592"/><stop offset=".5" stop-color="#d4b07a"/><stop offset="1" stop-color="#c49c66"/></linearGradient>' +
      '<pattern id="' + id + '-grain" width="120" height="14" patternUnits="userSpaceOnUse"><path d="M0 4 C30 2 60 6 120 3 M0 10 C40 12 80 8 120 11" fill="none" stroke="#8a5f34" stroke-opacity=".13" stroke-width="1"/></pattern>' +
      '<pattern id="' + id + '-fgrain" width="160" height="9" patternUnits="userSpaceOnUse"><path d="M0 3 C50 1 100 5 160 2 M0 7 C60 8 110 6 160 7" fill="none" stroke="#000" stroke-opacity=".18" stroke-width="1"/></pattern>' +
      '<linearGradient id="' + id + '-brass" x1="0" y1="0" x2="1" y2="1"><stop offset="0" stop-color="#e9cf86"/><stop offset=".5" stop-color="#c49a3e"/><stop offset="1" stop-color="#8f6a22"/></linearGradient>' +
      '<radialGradient id="' + id + '-ebony" cx=".36" cy=".32" r=".75"><stop offset="0" stop-color="#6a5442"/><stop offset=".55" stop-color="#2e221a"/><stop offset="1" stop-color="#140e0a"/></radialGradient>' +
      '<radialGradient id="' + id + '-bone" cx=".36" cy=".32" r=".75"><stop offset="0" stop-color="#fffaf0"/><stop offset=".6" stop-color="#eee3c8"/><stop offset="1" stop-color="#c9b88f"/></radialGradient>' +
      '<filter id="' + id + '-shadow" x="-40%" y="-40%" width="180%" height="180%"><feGaussianBlur stdDeviation="1.6"/></filter>' +
      '<marker id="' + id + '-head" viewBox="0 0 10 10" refX="6" refY="5" markerWidth="5" markerHeight="5" orient="auto-start-reverse"><path d="M0 0 L10 5 L0 10 z" fill="#1f5c45"/></marker>';

    // Frame
    el('rect', { width: W, height: W, rx: 10, fill: 'url(#' + id + '-frame)' }, svg);
    el('rect', { width: W, height: W, rx: 10, fill: 'url(#' + id + '-fgrain)' }, svg);
    el('rect', { x: 1.5, y: 1.5, width: W - 3, height: W - 3, rx: 9, fill: 'none', stroke: '#fff', 'stroke-opacity': '.12' }, svg);
    el('rect', { x: x0 - 3, y: y0 - 3, width: field + 6, height: field + 6, fill: '#1c110a', 'fill-opacity': '.55' }, svg);
    el('rect', { x: x0, y: y0, width: field, height: field, fill: 'url(#' + id + '-field)' }, svg);
    el('rect', { x: x0, y: y0, width: field, height: field, fill: 'url(#' + id + '-grain)' }, svg);
    el('path', { d: 'M' + x0 + ' ' + (y0 + field) + ' V' + y0 + ' H' + (x0 + field), fill: 'none', stroke: '#000', 'stroke-opacity': '.28', 'stroke-width': 3 }, svg);

    function cx(c) { return x0 + c * cell + cell / 2; }
    function cy(r) { return y0 + r * cell + cell / 2; }

    // Special squares: corners + throne
    var mid = Math.floor(n / 2);
    var cw = opts.cornerWidth || (n === 19 ? 2 : 1);
    var specials = [];
    for (var a1 = 0; a1 < cw; a1++) for (var b1 = 0; b1 < cw; b1++) {
      specials.push([a1, b1], [a1, n - 1 - b1], [n - 1 - a1, b1], [n - 1 - a1, n - 1 - b1]);
    }
    specials.push([mid, mid]);
    specials.forEach(function (p, i) {
      i = (p[0] === mid && p[1] === mid) ? 4 : 0;
      var x = x0 + p[1] * cell + 3, y = y0 + p[0] * cell + 3, s = cell - 6;
      el('rect', { x: x, y: y, width: s, height: s, fill: 'url(#' + id + '-brass)', 'fill-opacity': '.9' }, svg);
      el('rect', { x: x, y: y, width: s, height: s, fill: 'none', stroke: '#5e4413', 'stroke-opacity': '.6' }, svg);
      if (i < 4) el('path', { d: 'M' + (x + 6) + ' ' + (y + 6) + ' L' + (x + s - 6) + ' ' + (y + s - 6) + ' M' + (x + s - 6) + ' ' + (y + 6) + ' L' + (x + 6) + ' ' + (y + s - 6), stroke: '#5e4413', 'stroke-opacity': '.55', 'stroke-width': 1.2 }, svg);
      else el('circle', { cx: cx(mid), cy: cy(mid), r: cell * 0.26, fill: 'none', stroke: '#5e4413', 'stroke-opacity': '.55', 'stroke-width': 1.2 }, svg);
    });

    // Grid
    for (var i = 1; i < n; i++) {
      var p = x0 + i * cell;
      el('path', { d: 'M' + (p - 0.6) + ' ' + y0 + ' V' + (y0 + field) + ' M' + x0 + ' ' + (p - 0.6) + ' H' + (x0 + field), stroke: '#6b4423', 'stroke-opacity': '.55' }, svg);
      el('path', { d: 'M' + (p + 0.7) + ' ' + y0 + ' V' + (y0 + field) + ' M' + x0 + ' ' + (p + 0.7) + ' H' + (x0 + field), stroke: '#fbe7c2', 'stroke-opacity': '.45' }, svg);
    }

    // Labels
    if (coords) {
      for (var j = 0; j < n; j++) {
        var t1 = el('text', { x: cx(j), y: y0 + field + 23.5, 'text-anchor': 'middle', 'font-family': 'Inter, system-ui, sans-serif', 'font-size': 12, 'font-weight': 500, class: 'fill-(--color-accent)' }, svg);
        t1.textContent = String.fromCharCode(97 + j);
        var t2 = el('text', { x: 18, y: cy(j) + 4, 'text-anchor': 'middle', 'font-family': 'Inter, system-ui, sans-serif', 'font-size': 12, 'font-weight': 500, class: 'fill-(--color-accent)' }, svg);
        t2.textContent = String(n - j);
      }
    }

    // Last move
    if (opts.lastMove) {
      opts.lastMove.forEach(function (p, k) {
        el('rect', { x: x0 + p[1] * cell + 1, y: y0 + p[0] * cell + 1, width: cell - 2, height: cell - 2, fill: '#2f7a5b', 'fill-opacity': k === 0 ? '.16' : '.26' }, svg);
      });
    }

    // Marks under pieces
    (opts.marks || []).forEach(function (m) {
      var color = m.kind === 'capture' ? '#9c2f1c' : m.kind === 'threat' ? '#b4791c' : '#1f5c45';
      el('rect', { x: x0 + m.at[1] * cell + 2, y: y0 + m.at[0] * cell + 2, width: cell - 4, height: cell - 4, fill: 'none', stroke: color, 'stroke-width': 2.5, 'stroke-dasharray': m.kind === 'hint' ? '5 3' : null }, svg);
    });

    // Pieces
    var r0 = cell * 0.36;
    layout.forEach(function (row, r) {
      for (var c = 0; c < n; c++) {
        var ch = row.charAt(c);
        if (ch === '.') continue;
        var king = ch === 'k';
        var rad = king ? r0 * 1.1 : r0;
        var X = cx(c), Y = cy(r);
        var g = el('g', { 'data-piece': r + ',' + c }, svg);
        el('ellipse', { cx: X + 2.2, cy: Y + 3, rx: rad, ry: rad * 0.95, fill: '#000', 'fill-opacity': '.42', filter: 'url(#' + id + '-shadow)' }, g);
        if (ch === 'a') {
          el('circle', { cx: X, cy: Y, r: rad, fill: 'url(#' + id + '-ebony)' }, g);
          el('circle', { cx: X, cy: Y, r: rad * 0.6, fill: 'none', stroke: '#000', 'stroke-opacity': '.55', 'stroke-width': 1.2 }, g);
          el('circle', { cx: X + 0.6, cy: Y + 0.8, r: rad * 0.6, fill: 'none', stroke: '#fff', 'stroke-opacity': '.14' }, g);
        } else {
          el('circle', { cx: X, cy: Y, r: rad, fill: 'url(#' + id + '-bone)' }, g);
          el('circle', { cx: X, cy: Y, r: rad * 0.6, fill: 'none', stroke: '#7a6136', 'stroke-opacity': '.45', 'stroke-width': 1.2 }, g);
          el('circle', { cx: X + 0.6, cy: Y + 0.8, r: rad * 0.6, fill: 'none', stroke: '#fff', 'stroke-opacity': '.7' }, g);
          if (king) {
            el('circle', { cx: X, cy: Y, r: rad * 0.42, fill: 'url(#' + id + '-brass)', stroke: '#6b4c16', 'stroke-opacity': '.7' }, g);
            var a = rad * 0.22;
            el('path', { d: 'M' + (X - a) + ' ' + Y + ' H' + (X + a) + ' M' + X + ' ' + (Y - a) + ' V' + (Y + a), stroke: '#5e4413', 'stroke-width': 1.3, 'stroke-linecap': 'round' }, g);
          }
        }
      }
    });

    // Selection ring
    if (opts.selected) {
      el('circle', { cx: cx(opts.selected[1]), cy: cy(opts.selected[0]), r: r0 + 4, fill: 'none', stroke: '#1f5c45', 'stroke-width': 2.5 }, svg);
    }
    // Legal targets
    (opts.targets || []).forEach(function (t) {
      el('circle', { cx: cx(t[1]), cy: cy(t[0]), r: cell * 0.11, fill: '#1f5c45', 'fill-opacity': '.55' }, svg);
    });
    // Arrows
    (opts.arrows || []).forEach(function (a) {
      el('path', { d: 'M' + cx(a.from[1]) + ' ' + cy(a.from[0]) + ' L' + cx(a.to[1]) + ' ' + cy(a.to[0]), stroke: '#1f5c45', 'stroke-width': 4, 'stroke-opacity': '.8', 'stroke-linecap': 'round', fill: 'none', 'marker-end': 'url(#' + id + '-head)' }, svg);
    });

    // Interaction layer
    if (opts.onSquare) {
      for (var rr = 0; rr < n; rr++) for (var cc = 0; cc < n; cc++) (function (r, c) {
        var piece = layout[r].charAt(c);
        var label = algebraic(r, c, n) + (piece === 'a' ? ', attacker' : piece === 'd' ? ', defender' : piece === 'k' ? ', king' : '');
        var hit = el('rect', { x: x0 + c * cell, y: y0 + r * cell, width: cell, height: cell, fill: 'transparent', tabindex: '0', role: 'button', 'aria-label': label, class: 'cursor-pointer outline-none focus-visible:stroke-(--color-primary) focus-visible:[stroke-width:3]' }, svg);
        hit.addEventListener('click', function () { opts.onSquare(r, c, piece); });
        hit.addEventListener('keydown', function (e) { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); opts.onSquare(r, c, piece); } });
      })(rr, cc);
      svg.setAttribute('role', 'group');
    }

    host.innerHTML = '';
    host.appendChild(svg);
    return { svg: svg, size: n };
  }

  /* Rook-style legal moves (no passing through pieces; only the king may stop
     on the throne or a corner). Enough fidelity for mockups. */
  function legalTargets(layout, r, c) {
    var n = layout.length, mid = Math.floor(n / 2), out = [];
    var king = layout[r].charAt(c) === 'k';
    var cw = n === 19 ? 2 : 1;
    function edgeBand(x) { return x < cw || x > n - 1 - cw; }
    function restricted(R, C) { return (R === mid && C === mid) || (edgeBand(R) && edgeBand(C)); }
    [[1, 0], [-1, 0], [0, 1], [0, -1]].forEach(function (d) {
      var R = r + d[0], C = c + d[1];
      while (R >= 0 && R < n && C >= 0 && C < n && layout[R].charAt(C) === '.') {
        if (king || !restricted(R, C)) out.push([R, C]);
        R += d[0]; C += d[1];
      }
    });
    return out;
  }

  function move(layout, from, to) {
    var rows = layout.map(function (s) { return s.split(''); });
    rows[to[0]][to[1]] = rows[from[0]][from[1]];
    rows[from[0]][from[1]] = '.';
    return rows.map(function (a) { return a.join(''); });
  }

  /* Theme toggle shared by every mockup page (same storage key as index.html). */
  function initTheme(toggleId) {
    var KEY = 'taflclub-theme';
    var root = document.documentElement;
    var toggle = document.getElementById(toggleId || 'theme-toggle');
    if (!toggle) return;
    function apply(name, persist) {
      root.setAttribute('data-theme', name);
      toggle.checked = name === 'taflclub-dark';
      if (persist) { try { localStorage.setItem(KEY, name); } catch (e) {} }
    }
    apply(root.getAttribute('data-theme') === 'taflclub-dark' ? 'taflclub-dark' : 'taflclub-light', false);
    toggle.addEventListener('change', function () { apply(toggle.checked ? 'taflclub-dark' : 'taflclub-light', true); });
  }

  window.Tafl = { layouts: layouts, variants: variants, render: render, legalTargets: legalTargets, move: move, algebraic: algebraic, initTheme: initTheme };
})();
