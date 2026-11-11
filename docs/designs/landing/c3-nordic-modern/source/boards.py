"""Generate flat, theme-aware tafl board SVGs and splice them into the C3 template."""
import sys

FILES = "abcdefghijklmnopqrs"


def sq(coord):
    return FILES.index(coord[0]), int(coord[1:])


def board(n, s, m, ident, title, desc, attackers, defenders, king, corners, throne,
          arrow=None, paths=(), targets=()):
    size = n * s
    W = size + m + 8
    H = size + m + 8
    ox, oy = m, 8  # board origin (top-left); coordinates on left and bottom

    def cx(f):
        return ox + f * s + s / 2

    def cy(r):
        return oy + (n - r) * s + s / 2

    out = []
    out.append(f'<svg viewBox="0 0 {W} {H}" class="block h-auto w-full" role="img" aria-labelledby="{ident}-t {ident}-d" xmlns="http://www.w3.org/2000/svg">')
    out.append(f'<title id="{ident}-t">{title}</title><desc id="{ident}-d">{desc}</desc>')
    # field
    out.append(f'<rect x="{ox}" y="{oy}" width="{size}" height="{size}" rx="4" class="fill-(--color-base-200)"/>')
    # special squares
    for c in corners:
        f, r = sq(c)
        x, y = ox + f * s, oy + (n - r) * s
        out.append(f'<rect x="{x}" y="{y}" width="{s}" height="{s}" class="fill-(--color-primary)" fill-opacity=".14"/>')
        out.append(f'<rect x="{x + s*0.2:.1f}" y="{y + s*0.2:.1f}" width="{s*0.6:.1f}" height="{s*0.6:.1f}" fill="none" class="stroke-(--color-primary)" stroke-width="1.25"/>')
    if throne:
        f, r = sq(throne)
        x, y = ox + f * s, oy + (n - r) * s
        out.append(f'<rect x="{x}" y="{y}" width="{s}" height="{s}" class="fill-(--color-base-300)"/>')
        out.append(f'<rect x="{x + s*0.2:.1f}" y="{y + s*0.2:.1f}" width="{s*0.6:.1f}" height="{s*0.6:.1f}" fill="none" class="stroke-(--color-base-content)" stroke-opacity=".35" stroke-width="1"/>')
    for t in targets:
        f, r = sq(t)
        x, y = ox + f * s, oy + (n - r) * s
        out.append(f'<rect x="{x+2}" y="{y+2}" width="{s-4}" height="{s-4}" fill="none" class="stroke-(--color-primary)" stroke-width="2" stroke-dasharray="4 3"/>')
    # grid
    lines = []
    for i in range(1, n):
        lines.append(f'M{ox + i*s} {oy}V{oy + size}')
        lines.append(f'M{ox} {oy + i*s}H{ox + size}')
    out.append(f'<path d="{" ".join(lines)}" class="stroke-(--color-base-content)" stroke-opacity=".16" stroke-width="1" fill="none"/>')
    out.append(f'<rect x="{ox+.5}" y="{oy+.5}" width="{size-1}" height="{size-1}" rx="4" fill="none" class="stroke-(--color-base-content)" stroke-opacity=".55" stroke-width="1"/>')
    # coordinates
    fs = 13
    for f in range(n):
        out.append(f'<text x="{cx(f):.1f}" y="{oy + size + m*0.62:.1f}" text-anchor="middle" font-family="Inter, system-ui, sans-serif" font-size="{fs}" font-weight="500" class="fill-(--color-base-content)" fill-opacity=".6">{FILES[f]}</text>')
    for r in range(1, n + 1):
        out.append(f'<text x="{m*0.45:.1f}" y="{cy(r) + fs*0.36:.1f}" text-anchor="middle" font-family="Inter, system-ui, sans-serif" font-size="{fs}" font-weight="500" class="fill-(--color-base-content)" fill-opacity=".6">{r}</text>')
    # move paths
    for a, b in paths:
        fa, ra = sq(a); fb, rb = sq(b)
        out.append(f'<path d="M{cx(fa):.1f} {cy(ra):.1f}L{cx(fb):.1f} {cy(rb):.1f}" class="stroke-(--color-primary)" stroke-opacity=".7" stroke-width="1.5" stroke-dasharray="2 4" stroke-linecap="round" fill="none"/>')
    if arrow:
        a, b = arrow
        fa, ra = sq(a); fb, rb = sq(b)
        x1, y1, x2, y2 = cx(fa), cy(ra), cx(fb), cy(rb)
        # stop short of the target centre
        dy = y2 - y1; dx = x2 - x1
        L = (dx*dx + dy*dy) ** .5
        ux, uy = dx / L, dy / L
        ex, ey = x2 - ux * s * 0.42, y2 - uy * s * 0.42
        out.append(f'<path d="M{x1 + ux*s*0.4:.1f} {y1 + uy*s*0.4:.1f}L{ex:.1f} {ey:.1f}" class="stroke-(--color-primary)" stroke-width="2.5" stroke-linecap="round" fill="none"/>')
        hx, hy = ex, ey
        px, py = -uy, ux
        out.append(f'<path d="M{hx + ux*7:.1f} {hy + uy*7:.1f}L{hx + px*5:.1f} {hy + py*5:.1f}L{hx - px*5:.1f} {hy - py*5:.1f}Z" class="fill-(--color-primary)"/>')
    # pieces
    r_p = s * 0.31
    for c in attackers:
        f, r = sq(c)
        out.append(f'<circle cx="{cx(f):.1f}" cy="{cy(r):.1f}" r="{r_p:.1f}" class="fill-(--color-base-content)"/>')
    for c in defenders:
        f, r = sq(c)
        out.append(f'<circle cx="{cx(f):.1f}" cy="{cy(r):.1f}" r="{r_p - 1:.1f}" class="fill-(--color-base-100) stroke-(--color-base-content)" stroke-width="2"/>')
    if king:
        f, r = sq(king)
        k = s * 0.36
        x, y = cx(f), cy(r)
        out.append(f'<circle cx="{x:.1f}" cy="{y:.1f}" r="{k:.1f}" class="fill-(--color-primary)"/>')
        d = k * 0.45
        out.append(f'<path d="M{x:.1f} {y-d:.1f}L{x+d:.1f} {y:.1f}L{x:.1f} {y+d:.1f}L{x-d:.1f} {y:.1f}Z" class="fill-(--color-primary-content)"/>')
    out.append('</svg>')
    return "\n".join(out)


hero = board(
    11, 40, 28, "hb",
    "Copenhagen Hnefatafl, 11 by 11, opening position",
    "Twenty-four attackers, drawn as solid discs, stand in T-shaped groups at the middle of each edge. "
    "Twelve defenders, drawn as rings, form a diamond around the king on the central throne, f6. "
    "The four corner squares a1, k1, a11 and k11 are the king's escape squares.",
    attackers=["a4", "a5", "a6", "a7", "a8", "b6", "k4", "k5", "k6", "k7", "k8", "j6",
               "d1", "e1", "f1", "g1", "h1", "f2", "d11", "e11", "f11", "g11", "h11", "f10"],
    defenders=["f4", "e5", "f5", "g5", "d6", "e6", "g6", "h6", "e7", "f7", "g7", "f8"],
    king="f6", corners=["a1", "k1", "a11", "k11"], throne="f6",
)

daily = board(
    7, 44, 28, "pd",
    "Brandubh, 7 by 7, defenders to move",
    "King on d3 with defenders on c3 and e5. Attackers on a3, b6, c7, e6, f4 and g3. "
    "An arrow shows the king stepping from d3 to d1; dotted lines run from d1 to the two open corners, a1 and g1.",
    attackers=["a3", "b6", "c7", "e6", "f4", "g3"],
    defenders=["c3", "e5"],
    king="d3", corners=["a1", "g1", "a7", "g7"], throne="d4",
    arrow=("d3", "d1"), paths=[("d1", "b1"), ("d1", "f1")], targets=["a1", "g1"],
)

tpl = open(sys.argv[1]).read()
open(sys.argv[2], "w").write(tpl.replace("{{HERO_BOARD}}", hero).replace("{{DAILY_BOARD}}", daily))
