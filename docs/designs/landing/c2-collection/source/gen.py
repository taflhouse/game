#!/usr/bin/env python3
"""Generate ../index.html from template.html plus computed SVG boards.
Board layouts are copied from src/Tafl/Game/Board.hs."""
import pathlib, re

HERE = pathlib.Path(__file__).parent
OUT = HERE.parent / "index.html"

L = {
 "brandubh": """
...a...
...a...
...d...
aadkdaa
...d...
...a...
...a...""",
 "tablut": """
...aaa...
....a....
....d....
a...d...a
aaddkddaa
a...d...a
....d....
....a....
...aaa...""",
 "copenhagen": """
...aaaaa...
.....a.....
...........
a....d....a
a...ddd...a
aa.ddkdd.aa
a...ddd...a
a....d....a
...........
.....a.....
...aaaaa...""",
 "line": """
...aaaaa...
.....a.....
.....d.....
a....d....a
a....d....a
aadddkddddaa
a....d....a
a....d....a
.....d.....
.....a.....
...aaaaa...""",
 "tawlbwrdd": """
....aaa....
....a.a....
.....a.....
.....d.....
aa..ddd..aa
a.addkdda.a
aa..ddd..aa
.....d.....
.....a.....
....a.a....
....aaa....""",
 "lewis": """
....aaa....
....aaa....
.....d.....
.....d.....
aa...d...aa
aadddkdddaa
aa...d...aa
.....d.....
.....d.....
....aaa....
....aaa....""",
 "parlett": """
....aaaaa....
.....a.a.....
......a......
......d......
a...d...d...a
aa...ddd...aa
a.ad.dkd.da.a
aa...ddd...aa
a...d...d...a
......d......
......a......
.....a.a.....
....aaaaa....""",
 "walker": """
.....aaaaa.....
......aaa......
.......a.......
.......a.......
.......d.......
a.....ddd.....a
aa...d.d.d...aa
aaaadddkdddaaaa
aa...d.d.d...aa
a.....ddd.....a
.......d.......
.......a.......
.......a.......
......aaa......
.....aaaaa.....""",
 "alea": """
..a..a.......a..a..
...................
a....a.......a....a
.......a.a.a.......
......a.d.d.a......
a.a..a.......a..a.a
....a....d....a....
...a....d.d....a...
....d..d.d.d..d....
...a..d.dkd.d..a...
....d..d.d.d..d....
...a....d.d....a...
....a....d....a....
a.a..a.......a..a.a
......a.d.d.a......
.......a.a.a.......
a....a.......a....a
...................
..a..a.......a..a..""",
}
# fix the line layout row typo guard: every row must be n wide
L["line"] = L["line"].replace("aadddkddddaa", "aadddkdddaa")

def grid(name):
    rows = [r for r in L[name].strip().split("\n")]
    n = len(rows)
    for r in rows:
        assert len(r) == n, (name, r, n)
    return rows

def counts(name):
    s = "".join(grid(name))
    return s.count("a"), s.count("d"), s.count("k")

def f(x):
    return f"{x:.1f}".rstrip("0").rstrip(".")

# ---------------------------------------------------------------- hero board
def hero_svg():
    rows = grid("copenhagen"); n = 11
    V = 520; m = 34; F = V - 2 * m; c = F / n
    o = []
    o.append(f'<svg viewBox="0 0 {V} {V}" class="block h-auto w-full" role="img" aria-labelledby="hb-t hb-d" xmlns="http://www.w3.org/2000/svg">')
    o.append('<title id="hb-t">Copenhagen Hnefatafl, 11 by 11, starting position</title>')
    o.append('<desc id="hb-d">A pale oak board with an incised grid. Twenty-four dark soapstone attackers stand in T-shaped groups at the middle of each edge. Twelve bone defenders form a diamond around the bone king on the central throne, f6. The throne and the four corner squares are marked with incised, gilded crosses.</desc>')
    o.append('''<defs>
<linearGradient id="hb-frame" x1="0" y1="0" x2="1" y2="1"><stop offset="0" stop-color="#a8865a"/><stop offset=".6" stop-color="#8a6a43"/><stop offset="1" stop-color="#6e5233"/></linearGradient>
<linearGradient id="hb-field" x1="0" y1="0" x2="1" y2="1"><stop offset="0" stop-color="#ecdfc2"/><stop offset=".55" stop-color="#ddc9a0"/><stop offset="1" stop-color="#cdb486"/></linearGradient>
<pattern id="hb-grain" width="140" height="11" patternUnits="userSpaceOnUse"><path d="M0 3 C40 1 90 5 140 2 M0 8 C50 10 100 6 140 9" fill="none" stroke="#7d5f3a" stroke-opacity=".12" stroke-width="1"/></pattern>
<pattern id="hb-fgrain" width="180" height="8" patternUnits="userSpaceOnUse"><path d="M0 2 C60 1 120 4 180 2 M0 6 C70 7 120 5 180 6" fill="none" stroke="#3b2a17" stroke-opacity=".22" stroke-width="1"/></pattern>
<linearGradient id="hb-gold" x1="0" y1="0" x2="1" y2="1"><stop offset="0" stop-color="#f0d98f"/><stop offset=".5" stop-color="#c9a24a"/><stop offset="1" stop-color="#9a7a2c"/></linearGradient>
<radialGradient id="hb-stone" cx=".35" cy=".3" r=".8"><stop offset="0" stop-color="#7c827b"/><stop offset=".55" stop-color="#454a45"/><stop offset="1" stop-color="#262a27"/></radialGradient>
<radialGradient id="hb-bone" cx=".35" cy=".3" r=".8"><stop offset="0" stop-color="#fdf9ee"/><stop offset=".6" stop-color="#ece2c8"/><stop offset="1" stop-color="#c6b58e"/></radialGradient>
<radialGradient id="hb-vignette" cx=".5" cy=".42" r=".72"><stop offset=".55" stop-color="#000" stop-opacity="0"/><stop offset="1" stop-color="#000" stop-opacity=".46"/></radialGradient>
<filter id="hb-blur" x="-50%" y="-50%" width="200%" height="200%"><feGaussianBlur stdDeviation="1.8"/></filter>
</defs>''')
    o.append(f'<rect width="{V}" height="{V}" rx="6" fill="url(#hb-frame)"/>')
    o.append(f'<rect width="{V}" height="{V}" rx="6" fill="url(#hb-fgrain)"/>')
    o.append(f'<rect x="1" y="1" width="{V-2}" height="{V-2}" rx="5" fill="none" stroke="#fff" stroke-opacity=".18"/>')
    o.append(f'<rect x="{m-3}" y="{m-3}" width="{F+6}" height="{F+6}" fill="#3b2a17" fill-opacity=".45"/>')
    o.append(f'<rect x="{m}" y="{m}" width="{F}" height="{F}" fill="url(#hb-field)"/>')
    o.append(f'<rect x="{m}" y="{m}" width="{F}" height="{F}" fill="url(#hb-grain)"/>')
    # special squares: corners + throne, incised saltire with gold leaf
    for (r, cc) in [(0, 0), (0, n - 1), (n - 1, 0), (n - 1, n - 1), (5, 5)]:
        x = m + cc * c; y = m + r * c; p = c * 0.2
        o.append(f'<rect x="{f(x+2)}" y="{f(y+2)}" width="{f(c-4)}" height="{f(c-4)}" fill="url(#hb-gold)" fill-opacity=".28"/>')
        o.append(f'<path d="M{f(x+p)} {f(y+p)} L{f(x+c-p)} {f(y+c-p)} M{f(x+c-p)} {f(y+p)} L{f(x+p)} {f(y+c-p)}" stroke="#6b4f22" stroke-opacity=".55" stroke-width="1.6" stroke-linecap="round"/>')
        o.append(f'<path d="M{f(x+p+.8)} {f(y+p+1)} L{f(x+c-p+.8)} {f(y+c-p+1)} M{f(x+c-p+.8)} {f(y+p+1)} L{f(x+p+.8)} {f(y+c-p+1)}" stroke="url(#hb-gold)" stroke-width="1.1" stroke-linecap="round"/>')
    # incised grid: dark groove plus light lower lip (light from top-left)
    for i in range(1, n):
        t = m + i * c
        o.append(f'<path d="M{f(t)} {m} V{m+F} M{m} {f(t)} H{m+F}" stroke="#6a4e2c" stroke-opacity=".55" stroke-width="1.1"/>')
        o.append(f'<path d="M{f(t+1.1)} {m} V{m+F} M{m} {f(t+1.1)} H{m+F}" stroke="#fff6df" stroke-opacity=".5" stroke-width=".8"/>')
    o.append(f'<path d="M{m} {m+F} V{m} H{m+F}" fill="none" stroke="#2c1f10" stroke-opacity=".3" stroke-width="2.5"/>')
    # engraved coordinates
    for i in range(n):
        cx = m + (i + .5) * c
        o.append(f'<text x="{f(cx)}" y="{f(V - m/2 + 4)}" text-anchor="middle" font-family="Instrument Sans, system-ui, sans-serif" font-size="11" font-weight="500" fill="#f3e6c8" fill-opacity=".8">{"abcdefghijk"[i]}</text>')
        cy = m + (n - 1 - i + .5) * c
        o.append(f'<text x="{f(m/2)}" y="{f(cy + 4)}" text-anchor="middle" font-family="Instrument Sans, system-ui, sans-serif" font-size="11" font-weight="500" fill="#f3e6c8" fill-opacity=".8">{i+1}</text>')
    # pieces
    R = c * 0.36
    for r in range(n):
        for cc in range(n):
            p = rows[r][cc]
            if p == ".":
                continue
            cx = m + (cc + .5) * c; cy = m + (r + .5) * c
            rr = R * (1.12 if p == "k" else 1)
            o.append(f'<ellipse cx="{f(cx+2.2)}" cy="{f(cy+3)}" rx="{f(rr)}" ry="{f(rr*.94)}" fill="#1d150b" fill-opacity=".45" filter="url(#hb-blur)"/>')
            if p == "a":
                o.append(f'<circle cx="{f(cx)}" cy="{f(cy)}" r="{f(rr)}" fill="url(#hb-stone)"/>')
                o.append(f'<circle cx="{f(cx)}" cy="{f(cy)}" r="{f(rr-1)}" fill="none" stroke="#fff" stroke-opacity=".12"/>')
                o.append(f'<circle cx="{f(cx)}" cy="{f(cy)}" r="{f(rr*.22)}" fill="#1a1d1a" fill-opacity=".55"/>')
            else:
                o.append(f'<circle cx="{f(cx)}" cy="{f(cy)}" r="{f(rr)}" fill="url(#hb-bone)"/>')
                o.append(f'<circle cx="{f(cx)}" cy="{f(cy)}" r="{f(rr*.62)}" fill="none" stroke="#8a7346" stroke-opacity=".35" stroke-width="1"/>')
                if p == "k":
                    o.append(f'<circle cx="{f(cx)}" cy="{f(cy)}" r="{f(rr*.42)}" fill="url(#hb-gold)" stroke="#6b4f22" stroke-opacity=".6"/>')
                    o.append(f'<circle cx="{f(cx-1.2)}" cy="{f(cy-1.4)}" r="{f(rr*.14)}" fill="#fff8dc" fill-opacity=".8"/>')
                else:
                    o.append(f'<circle cx="{f(cx)}" cy="{f(cy)}" r="{f(rr*.16)}" fill="#8a7346" fill-opacity=".45"/>')
    # night-gallery falloff: only visible in the dark theme
    o.append(f'<rect width="{V}" height="{V}" rx="6" fill="url(#hb-vignette)" class="opacity-0 [[data-theme=collection-dark]_&]:opacity-100"/>')
    o.append('</svg>')
    return "\n".join(o)

# ---------------------------------------------------------------- plate (line engraving)
def plate_svg():
    n = 7; V = 360; m = 36; F = V - 2 * m; c = F / n
    def xy(sq):
        fi = "abcdefg".index(sq[0]); rk = int(sq[1:])
        return m + (fi + .5) * c, m + (n - rk + .5) * c
    o = []
    o.append(f'<svg viewBox="0 0 {V} {V}" class="block h-auto w-full text-base-content" role="img" aria-labelledby="pl-t pl-d" xmlns="http://www.w3.org/2000/svg">')
    o.append('<title id="pl-t">Plate II. Brandubh, 7 by 7, defenders to move</title>')
    o.append('<desc id="pl-d">Line drawing. King on d3 with defenders on c3 and e5. Attackers on a3, b6, c7, e6, f4 and g3. An arrow marks the king stepping from d3 to d1; dashed lines run from d1 to the two open corners, a1 and g1, labelled A and B.</desc>')
    o.append('''<defs>
<pattern id="pl-hatch" width="5" height="5" patternUnits="userSpaceOnUse" patternTransform="rotate(45)"><path d="M0 0 V5" stroke="currentColor" stroke-opacity=".35" stroke-width="1"/></pattern>
<marker id="pl-head" viewBox="0 0 10 10" refX="7" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse"><path d="M0 0 L10 5 L0 10 z" class="fill-(--color-primary)"/></marker>
</defs>''')
    o.append(f'<rect x="{m-6}" y="{m-6}" width="{F+12}" height="{F+12}" fill="none" stroke="currentColor" stroke-opacity=".7" stroke-width=".8"/>')
    o.append(f'<rect x="{m}" y="{m}" width="{F}" height="{F}" fill="none" stroke="currentColor" stroke-width="1.6"/>')
    for (r, cc) in [(0, 0), (0, 6), (6, 0), (6, 6), (3, 3)]:
        o.append(f'<rect x="{f(m+cc*c)}" y="{f(m+r*c)}" width="{f(c)}" height="{f(c)}" fill="url(#pl-hatch)"/>')
    for i in range(1, n):
        t = m + i * c
        o.append(f'<path d="M{f(t)} {m} V{m+F} M{m} {f(t)} H{m+F}" stroke="currentColor" stroke-opacity=".45" stroke-width=".8"/>')
    for i in range(n):
        o.append(f'<text x="{f(m+(i+.5)*c)}" y="{f(V-m/2+8)}" text-anchor="middle" font-family="EB Garamond, Georgia, serif" font-style="italic" font-size="14" fill="currentColor" fill-opacity=".75">{"abcdefg"[i]}</text>')
        o.append(f'<text x="{f(m/2-6)}" y="{f(m+(n-1-i+.5)*c+5)}" text-anchor="middle" font-family="EB Garamond, Georgia, serif" font-size="14" fill="currentColor" fill-opacity=".75">{i+1}</text>')
    # annotation: open roads along the first rank
    x1, y1 = xy("d1"); ax, ay = xy("a1"); gx, gy = xy("g1")
    o.append(f'<path d="M{f(x1-c*.42)} {f(y1)} H{f(ax+c*.3)}" class="stroke-(--color-primary)" stroke-width="1.6" stroke-dasharray="4 4" fill="none" marker-end="url(#pl-head)"/>')
    o.append(f'<path d="M{f(x1+c*.42)} {f(y1)} H{f(gx-c*.3)}" class="stroke-(--color-primary)" stroke-width="1.6" stroke-dasharray="4 4" fill="none" marker-end="url(#pl-head)"/>')
    o.append(f'<text x="{f(ax)}" y="{f(ay-c*.62)}" text-anchor="middle" font-family="EB Garamond, Georgia, serif" font-style="italic" font-size="16" class="fill-(--color-primary)">A</text>')
    o.append(f'<text x="{f(gx)}" y="{f(gy-c*.62)}" text-anchor="middle" font-family="EB Garamond, Georgia, serif" font-style="italic" font-size="16" class="fill-(--color-primary)">B</text>')
    # pieces
    R = c * 0.34
    for sq in ["a3", "b6", "c7", "e6", "f4", "g3"]:
        x, y = xy(sq)
        o.append(f'<circle cx="{f(x)}" cy="{f(y)}" r="{f(R)}" fill="currentColor"/>')
    for sq in ["c3", "e5"]:
        x, y = xy(sq)
        o.append(f'<circle cx="{f(x)}" cy="{f(y)}" r="{f(R)}" class="fill-(--color-base-100)" stroke="currentColor" stroke-width="1.6"/>')
    # ghost king on d1, the move arrow, then the king on d3
    x, y = xy("d1")
    o.append(f'<circle cx="{f(x)}" cy="{f(y)}" r="{f(R*1.1)}" fill="none" class="stroke-(--color-primary)" stroke-width="1.4" stroke-dasharray="3 3"/>')
    x3, y3 = xy("d3")
    o.append(f'<path d="M{f(x3)} {f(y3+R*1.25)} V{f(y-R*1.35)}" class="stroke-(--color-primary)" stroke-width="2" fill="none" marker-end="url(#pl-head)"/>')
    o.append(f'<text x="{f(x3+c*.36)}" y="{f((y3+y)/2+5)}" font-family="EB Garamond, Georgia, serif" font-size="15" class="fill-(--color-primary)">1</text>')
    o.append(f'<circle cx="{f(x3)}" cy="{f(y3)}" r="{f(R*1.1)}" class="fill-(--color-base-100)" stroke="currentColor" stroke-width="1.8"/>')
    o.append(f'<path d="M{f(x3-R*.5)} {f(y3)} H{f(x3+R*.5)} M{f(x3)} {f(y3-R*.5)} V{f(y3+R*.5)}" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"/>')
    o.append('</svg>')
    return "\n".join(o)

# ---------------------------------------------------------------- catalogue thumbnails
def thumb_svg(name, label):
    rows = grid(name); n = len(rows)
    V = 100; m = 3; F = V - 2 * m; c = F / n
    o = [f'<svg viewBox="0 0 {V} {V}" class="block size-full text-base-content" role="img" aria-label="{label}" xmlns="http://www.w3.org/2000/svg">']
    o.append(f'<rect x="{m}" y="{m}" width="{F}" height="{F}" class="fill-(--color-base-100)" stroke="currentColor" stroke-width=".9"/>')
    wide = 2 if name == "alea" else 1
    for (r, cc) in [(0, 0), (0, n - wide), (n - wide, 0), (n - wide, n - wide), (n // 2, n // 2)]:
        w = c * (1 if (r, cc) == (n // 2, n // 2) else wide)
        o.append(f'<rect x="{f(m+cc*c)}" y="{f(m+r*c)}" width="{f(w)}" height="{f(w)}" class="fill-(--color-accent)" fill-opacity=".45"/>')
    path = []
    for i in range(1, n):
        t = m + i * c
        path.append(f'M{f(t)} {m}V{m+F}M{m} {f(t)}H{m+F}')
    o.append(f'<path d="{"".join(path)}" stroke="currentColor" stroke-opacity=".22" stroke-width=".4"/>')
    R = c * 0.34
    for r in range(n):
        for cc in range(n):
            p = rows[r][cc]
            if p == ".":
                continue
            x = m + (cc + .5) * c; y = m + (r + .5) * c
            if p == "a":
                o.append(f'<circle cx="{f(x)}" cy="{f(y)}" r="{f(R)}" fill="currentColor"/>')
            elif p == "d":
                o.append(f'<circle cx="{f(x)}" cy="{f(y)}" r="{f(R*.9)}" class="fill-(--color-base-100)" stroke="currentColor" stroke-width="{f(max(.5, c*.09))}"/>')
            else:
                o.append(f'<circle cx="{f(x)}" cy="{f(y)}" r="{f(R*1.15)}" class="fill-(--color-primary)"/>')
    o.append('</svg>')
    return "\n".join(o)

CAT = [
 ("brandubh", "Brandubh", "7&times;7", "I"),
 ("tablut", "Tablut", "9&times;9", "II"),
 ("copenhagen", "Copenhagen", "11&times;11", "III"),
 ("line", "Line", "11&times;11", "IV"),
 ("tawlbwrdd", "Tawlbwrdd", "11&times;11", "V"),
 ("lewis", "Lewis", "11&times;11", "VI"),
 ("parlett", "Parlett", "13&times;13", "VII"),
 ("walker", "Damian Walker", "15&times;15", "VIII"),
 ("alea", "Alea Evangelii", "19&times;19", "IX"),
]

def main():
    t = (HERE / "template.html").read_text()
    t = t.replace("{{HERO}}", hero_svg()).replace("{{PLATE}}", plate_svg())
    for key, title, size, num in CAT:
        a, d, k = counts(key)
        t = t.replace("{{T_%s}}" % key, thumb_svg(key, f"{title} starting position: {a} attackers, {d} defenders and the king"))
        t = t.replace("{{C_%s}}" % key, f"{a} attackers &middot; {d} defenders &middot; king")
    left = re.findall(r"\{\{[A-Z_a-z]+\}\}", t)
    assert not left, left
    OUT.write_text(t)
    for key, *_ in CAT:
        print(key, len(grid(key)), counts(key))

if __name__ == "__main__":
    main()
