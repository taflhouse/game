#!/usr/bin/env python3
"""Generates design-c1/index.html from template.html by inlining board and divider SVGs."""
import pathlib, sys

HERE = pathlib.Path(__file__).parent
OUT = pathlib.Path(sys.argv[1])

FILES = "abcdefghijklmnopqrs"
CELL, M = 40, 36


def sq(n, name):
    c = FILES.index(name[0]); r = int(name[1:])
    return M + CELL * c + CELL / 2, M + CELL * (n - r) + CELL / 2


def piece(pid, x, y, kind, king=False):
    r = 15.84 if king else 14.4
    inner = r * 0.6
    if kind == "a":
        fill, ring, ringo, hl, hlo = f"url(#{pid}-ebony)", "#000", ".55", "#fff", ".14"
    else:
        fill, ring, ringo, hl, hlo = f"url(#{pid}-bone)", "#7a6136", ".45", "#fff", ".7"
    s = (f'<ellipse cx="{x+2.2:.1f}" cy="{y+3:.1f}" rx="{r:.2f}" ry="{r*0.95:.2f}" fill="#000" fill-opacity=".42" filter="url(#{pid}-shadow)"/>'
         f'<circle cx="{x:.1f}" cy="{y:.1f}" r="{r:.2f}" fill="{fill}"/>'
         f'<circle cx="{x:.1f}" cy="{y:.1f}" r="{inner:.2f}" fill="none" stroke="{ring}" stroke-opacity="{ringo}" stroke-width="1.2"/>'
         f'<circle cx="{x+.6:.1f}" cy="{y+.8:.1f}" r="{inner:.2f}" fill="none" stroke="{hl}" stroke-opacity="{hlo}" stroke-width="1"/>')
    if king:
        k = r * 0.42; a = k * 0.52
        s += (f'<circle cx="{x:.1f}" cy="{y:.1f}" r="{k:.2f}" fill="url(#{pid}-brass)" stroke="#6b4c16" stroke-opacity=".7"/>'
              f'<path d="M{x-a:.2f} {y:.1f} H{x+a:.2f} M{x:.1f} {y-a:.2f} V{y+a:.2f}" stroke="#5e4413" stroke-width="1.3" stroke-linecap="round"/>')
    return s


def knot(cx, cy, a=3.2, r=2.6):
    """Looped-square knot (the Scandinavian 'ruler of the sights' mark), drawn as a bone inlay."""
    p = []
    p.append(f'<rect x="{cx-a:.1f}" y="{cy-a:.1f}" width="{2*a:.1f}" height="{2*a:.1f}"/>')
    for dx in (-1, 1):
        for dy in (-1, 1):
            p.append(f'<circle cx="{cx+dx*(a+r*0.62):.1f}" cy="{cy+dy*(a+r*0.62):.1f}" r="{r:.1f}"/>')
    return (f'<g fill="none" stroke="#efe2c2" stroke-opacity=".5" stroke-width="1.1">' + "".join(p) + "</g>")


def board(n, pid, title, desc, attackers, defenders, king, highlights=(), arrow=None, fs=12):
    W = 2 * M + CELL * n
    F0, F1 = M, M + CELL * n
    o = []
    o.append(f'<svg viewBox="0 0 {W} {W}" class="block h-auto w-full" role="img" aria-labelledby="{pid}-t {pid}-d" xmlns="http://www.w3.org/2000/svg">')
    o.append(f'<title id="{pid}-t">{title}</title><desc id="{pid}-d">{desc}</desc>')
    o.append("<defs>")
    # Frame follows the theme's walnut token, so the frame deepens in the dark theme while the field stays wood.
    o.append(f'<linearGradient id="{pid}-frame" x1="0" y1="0" x2="1" y2="1">'
             f'<stop offset="0" class="[stop-color:color-mix(in_oklab,var(--color-secondary)_88%,white)]"/>'
             f'<stop offset=".55" class="[stop-color:var(--color-secondary)]"/>'
             f'<stop offset="1" class="[stop-color:color-mix(in_oklab,var(--color-secondary)_62%,black)]"/></linearGradient>')
    o.append(f'<linearGradient id="{pid}-field" x1="0" y1="0" x2="1" y2="1"><stop offset="0" stop-color="#e3c592"/><stop offset=".5" stop-color="#d4b07a"/><stop offset="1" stop-color="#c49c66"/></linearGradient>')
    o.append(f'<pattern id="{pid}-grain" width="120" height="14" patternUnits="userSpaceOnUse"><path d="M0 4 C30 2 60 6 120 3 M0 10 C40 12 80 8 120 11" fill="none" stroke="#8a5f34" stroke-opacity=".13" stroke-width="1"/></pattern>')
    o.append(f'<pattern id="{pid}-fgrain" width="160" height="9" patternUnits="userSpaceOnUse"><path d="M0 3 C50 1 100 5 160 2 M0 7 C60 8 110 6 160 7" fill="none" stroke="#000" stroke-opacity=".18" stroke-width="1"/></pattern>')
    o.append(f'<linearGradient id="{pid}-brass" x1="0" y1="0" x2="1" y2="1"><stop offset="0" stop-color="#e9cf86"/><stop offset=".5" stop-color="#c49a3e"/><stop offset="1" stop-color="#8f6a22"/></linearGradient>')
    o.append(f'<radialGradient id="{pid}-ebony" cx=".36" cy=".32" r=".75"><stop offset="0" stop-color="#6a5442"/><stop offset=".55" stop-color="#2e221a"/><stop offset="1" stop-color="#140e0a"/></radialGradient>')
    o.append(f'<radialGradient id="{pid}-bone" cx=".36" cy=".32" r=".75"><stop offset="0" stop-color="#fffaf0"/><stop offset=".6" stop-color="#eee3c8"/><stop offset="1" stop-color="#c9b88f"/></radialGradient>')
    o.append(f'<filter id="{pid}-shadow" x="-40%" y="-40%" width="180%" height="180%"><feGaussianBlur stdDeviation="1.6"/></filter>')
    if arrow:
        o.append(f'<marker id="{pid}-head" viewBox="0 0 10 10" refX="6" refY="5" markerWidth="5" markerHeight="5" orient="auto-start-reverse"><path d="M0 0 L10 5 L0 10 z" fill="#1f5c45"/></marker>')
    o.append("</defs>")
    o.append(f'<rect width="{W}" height="{W}" rx="10" fill="url(#{pid}-frame)"/>')
    o.append(f'<rect width="{W}" height="{W}" rx="10" fill="url(#{pid}-fgrain)"/>')
    o.append(f'<rect x="1.5" y="1.5" width="{W-3}" height="{W-3}" rx="9" fill="none" stroke="#fff" stroke-opacity=".12"/>')
    # bone stringing around the field, and looped-square knots in the frame corners
    o.append(f'<rect x="28.5" y="28.5" width="{W-57}" height="{W-57}" fill="none" stroke="#efe2c2" stroke-opacity=".38" stroke-width="1"/>')
    for cx, cy in ((14, 14), (W - 14, 14), (14, W - 14), (W - 14, W - 14)):
        o.append(knot(cx, cy))
    o.append(f'<rect x="{F0-3}" y="{F0-3}" width="{CELL*n+6}" height="{CELL*n+6}" fill="#1c110a" fill-opacity=".55"/>')
    o.append(f'<rect x="{F0}" y="{F0}" width="{CELL*n}" height="{CELL*n}" fill="url(#{pid}-field)"/>')
    o.append(f'<rect x="{F0}" y="{F0}" width="{CELL*n}" height="{CELL*n}" fill="url(#{pid}-grain)"/>')
    o.append(f'<path d="M{F0} {F1} V{F0} H{F1}" fill="none" stroke="#000" stroke-opacity=".28" stroke-width="3"/>')
    last = FILES[n - 1]
    mid = FILES[n // 2] + str(n // 2 + 1)
    for s in ("a1", f"{last}1", f"a{n}", f"{last}{n}", mid):
        x, y = sq(n, s); x0, y0 = x - 17, y - 17
        o.append(f'<rect x="{x0}" y="{y0}" width="34" height="34" fill="url(#{pid}-brass)" fill-opacity=".9"/>')
        o.append(f'<rect x="{x0}" y="{y0}" width="34" height="34" fill="none" stroke="#5e4413" stroke-opacity=".6"/>')
        if s == mid:
            o.append(f'<circle cx="{x}" cy="{y}" r="10.4" fill="none" stroke="#5e4413" stroke-opacity=".55" stroke-width="1.2"/>')
        else:
            o.append(f'<path d="M{x0+6} {y0+6} L{x0+28} {y0+28} M{x0+28} {y0+6} L{x0+6} {y0+28}" stroke="#5e4413" stroke-opacity=".55" stroke-width="1.2"/>')
    for s in highlights:
        x, y = sq(n, s)
        o.append(f'<rect x="{x-18}" y="{y-18}" width="36" height="36" fill="#1f5c45" fill-opacity=".16" stroke="#1f5c45" stroke-opacity=".55" stroke-dasharray="3 3"/>')
    for i in range(1, n):
        p = F0 + CELL * i
        o.append(f'<path d="M{p-.6} {F0} V{F1} M{F0} {p-.6} H{F1}" stroke="#6b4423" stroke-opacity=".55"/>')
        o.append(f'<path d="M{p+.7} {F0} V{F1} M{F0} {p+.7} H{F1}" stroke="#fbe7c2" stroke-opacity=".45"/>')
    for i in range(n):
        x = F0 + CELL * i + CELL / 2
        o.append(f'<text x="{x}" y="{W-12.5}" text-anchor="middle" font-family="Inter, system-ui, sans-serif" font-size="{fs}" font-weight="500" class="fill-(--color-accent)">{FILES[i]}</text>')
        y = F0 + CELL * (n - 1 - i) + CELL / 2 + 4
        o.append(f'<text x="18" y="{y}" text-anchor="middle" font-family="Inter, system-ui, sans-serif" font-size="{fs}" font-weight="500" class="fill-(--color-accent)">{i+1}</text>')
    if arrow:
        (x1, y1), (x2, y2) = sq(n, arrow[0]), sq(n, arrow[1])
        o.append(f'<line x1="{x1}" y1="{y1}" x2="{x2}" y2="{y2-12}" stroke="#1f5c45" stroke-width="3.5" stroke-linecap="round" stroke-dasharray="1 7" marker-end="url(#{pid}-head)"/>')
    for s in attackers:
        o.append(piece(pid, *sq(n, s), "a"))
    for s in defenders:
        o.append(piece(pid, *sq(n, s), "d"))
    o.append(piece(pid, *sq(n, king), "d", king=True))
    o.append("</svg>")
    return "\n".join(o)


def plait(pid):
    """Two-strand interlace, hairline. Underlays use the page surface so strands pass over and under."""
    under = ["M6 2 C10 2 14 12 18 12", "M18 2 C22 2 26 12 30 12", "M-6 2 C-2 2 2 12 6 12"]
    over = ["M6 12 C10 12 14 2 18 2", "M18 12 C22 12 26 2 30 2", "M-6 12 C-2 12 2 2 6 2"]
    s = [f'<svg class="h-3.5 min-w-0 flex-1" aria-hidden="true" focusable="false" xmlns="http://www.w3.org/2000/svg">',
         f'<defs><pattern id="{pid}" width="24" height="14" patternUnits="userSpaceOnUse">']
    for d in under:
        s.append(f'<path d="{d}" fill="none" class="stroke-(--color-accent)" stroke-opacity=".55" stroke-width="1"/>')
    for d in over:
        s.append(f'<path d="{d}" fill="none" class="stroke-(--color-base-100)" stroke-width="4"/>')
        s.append(f'<path d="{d}" fill="none" class="stroke-(--color-accent)" stroke-opacity=".55" stroke-width="1"/>')
    s.append(f'</pattern></defs><rect width="100%" height="14" fill="url(#{pid})"/></svg>')
    return "".join(s)


def divider(pid):
    return (f'<div class="mx-auto flex max-w-7xl items-center gap-4 px-4 sm:px-6 lg:px-8" aria-hidden="true">'
            f'{plait(pid + "-l")}'
            f'<span class="font-rune text-lg leading-none text-accent">&#5853;</span>'
            f'{plait(pid + "-r")}</div>')


hero = board(
    11, "hb", "Copenhagen Hnefatafl, 11 by 11, opening position",
    "Twenty-four ebony attackers stand in T-shaped groups on the middle of each edge. Twelve bone defenders form a diamond around the king on the central throne, f6. The four corner squares, a1, k1, a11 and k11, are brass-inlaid escape squares.",
    attackers=[f"{c}11" for c in "defgh"] + ["f10"] + [f"{c}1" for c in "defgh"] + ["f2"]
              + [f"a{r}" for r in range(4, 9)] + ["b6"] + [f"k{r}" for r in range(4, 9)] + ["j6"],
    defenders=["f8", "e7", "f7", "g7", "d6", "e6", "g6", "h6", "e5", "f5", "g5", "f4"],
    king="f6")

pos = board(
    7, "pd", "Brandubh 7 by 7, defenders to move",
    "King on d3 with defenders on c3 and e5. Attackers on a3, b6, c7, e6, f4 and g3. The first rank is empty, so after the king steps from d3 to d1 both corners a1 and g1 are open.",
    attackers=["a3", "b6", "c7", "e6", "f4", "g3"], defenders=["c3", "e5"], king="d3",
    highlights=["a1", "g1"], arrow=("d3", "d1"), fs=13)

html = (HERE / "template.html").read_text()
html = (html.replace("{{HERO_BOARD}}", hero).replace("{{POS_BOARD}}", pos)
        .replace("{{DIVIDER_1}}", divider("plait-1")).replace("{{DIVIDER_2}}", divider("plait-2")))
assert "{{" not in html
OUT.write_text(html)
print("wrote", OUT, len(html))
