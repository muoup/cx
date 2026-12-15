# Generates the low-poly foliage: bush markup, grouped so each tier, clump and leaf can rustle, and the drifting leaf symbol.
# Parts are <g data-l="level" data-p="pivot">; leaves carry data-parent, the data-id of the clump they grow from.
import math, random
from pathlib import Path

def f(x): return str(round(x))

def pts(ps): return " ".join(f"{f(x)},{f(y)}" for x, y in ps)

def polygon(cls, ps): return f'<polygon class="{cls}" points="{pts(ps)}"/>'

def part(level, pivot, body, attrs=""):
    return f'<g data-l="{level}" data-p="{f(pivot[0])},{f(pivot[1])}"{attrs}>{"".join(body)}</g>'

def poly(rng, chl, cy, r, n, rot=None, jitter=0.22, spread=(0.86, 1.08)):
    rot = rng.uniform(0, 2 * math.pi) if rot is None else rot
    step = 2 * math.pi / n
    out = []
    for i in range(n):
        a = rot + i * step + rng.uniform(-jitter, jitter) * step
        rr = r * rng.uniform(*spread)
        out.append((chl + rr * math.cos(a), cy + rr * math.sin(a)))
    return out

# Clumps keep their vertices near-even so no corner turns into a spike.
def clump(rng, chl, cy, r, n): return poly(rng, chl, cy, r, n, jitter=0.12, spread=(0.92, 1.05))

def leaf(rng, x, y, ang, L, cls):
    W = L * rng.uniform(0.32, 0.4)
    k = rng.uniform(0.4, 0.5)
    c, s = math.cos(ang), math.sin(ang)
    local = [(0, 0), (L * k, -W), (L, 0), (L * (k + 0.08), W)]
    return [polygon(cls, [(x + px * c - py * s, y + px * s + py * c) for px, py in local])]

# A facet spans two edges from near the centre, so it stays broad instead of forming a thin wedge.
def facets(rng, chl, cy, r, ps, lit):
    o = (chl + rng.uniform(-0.08, 0.08) * r, cy + rng.uniform(-0.08, 0.08) * r)
    n = len(ps)
    i = rng.randrange(n)
    kite = lambda j: [o, ps[j % n], ps[(j + 1) % n], ps[(j + 2) % n]]
    return [polygon("fh" if lit else "fl", kite(i))]

# Sizes are in screen pixels and divided by px, the pixels per unit the bush is drawn at, so every bush has the same density.
def tier(rng, R, lobe, leaf_len, leaf_share, cls, px, ids):
    lobe, leaf_len = lobe / px, leaf_len / px
    count = max(3, round(R * math.pi / 2 / (0.7 * lobe)))
    clumps = []
    for i in range(count):
        a = (i + 0.5) / count * math.pi / 2 + rng.uniform(-0.05, 0.05)
        r = lobe * rng.uniform(0.8, 1.12)
        rr = R + rng.uniform(-0.15, 0.1) * lobe
        chl, cy = rr * math.cos(a), rr * math.sin(a)
        clumps.append((chl, cy, r, rr, a, clump(rng, chl, cy, r, rng.randint(6, 7)), next(ids)))

    out = [polygon(cls, poly(rng, 0, 0, R * 0.92, 14, 0))]
    for i, (chl, cy, r, rr, a, ps, cid) in enumerate(clumps):
        body = [polygon(cls, ps)] + (facets(rng, chl, cy, r, ps, i % 4 == 1) if i % 2 else [])
        if i % 2 == 0:
            b = a + rng.uniform(-0.9, 0.9)
            d = r * rng.uniform(0.72, 0.9)
            body.append(polygon(cls, clump(rng, chl + d * math.cos(b), cy + d * math.sin(b), r * rng.uniform(0.32, 0.45), 5)))
        base = rr - r * 0.7
        out.append(part(1, (base * math.cos(a), base * math.sin(a)), body, f' data-id="{cid}"'))

    for j in range(round(count * leaf_share)):
        chl, cy, r, _, a, _, cid = clumps[(j * 3) % count]
        b = a + rng.uniform(-0.75, 0.75)
        x, y = chl + (r - 8 / px) * math.cos(b), cy + (r - 8 / px) * math.sin(b)
        L = leaf_len * rng.uniform(0.8, 1.15)
        out.append(part(2, (x, y), leaf(rng, x, y, b + rng.uniform(-0.35, 0.35), L, cls), f' data-parent="{cid}"'))
    return out

def along(stem, t):
    start, control, end = stem
    return (1 - t) ** 2 * start + 2 * (1 - t) * t * control + t ** 2 * end


def branch(rng, stem, length, count):
    start, control, end = stem

    def point(z):
        return f"{f(z.real)},{f(z.imag)}"

    normal = 1j * (control - start) / abs(control - start) * length * 0.074
    path = f"M{point(start - normal)} Q{point(control - normal * 0.5)} {point(end)} Q{point(control + normal * 0.5)} {point(start + normal)}Z"
    out = [f'<path d="{path}"/>']
    for i in range(count + 1):
        tip = i == count
        t = 0.99 if tip else (i + rng.uniform(0.3, 0.85)) / (count + 0.5)
        p = along(stem, t)
        v = along(stem, t + 0.01) - p
        direction = v / abs(v)
        if not tip:
            angle = (-1) ** i * rng.uniform(0.62, 1.17)
            direction *= complex(math.cos(angle), math.sin(angle))
        d = direction * length * rng.uniform(0.66, 1.05)
        ps = [p, p + d * (0.37 - 0.18j), p + d * (0.63 - 0.15j), p + d, p + d * (0.47 + 0.21j)]
        out.append(f'<polygon points="{" ".join(map(point, ps))}"/>')
    return "".join(out)


def branches(rng, flip):
    top = (135 + 80j, 265 + 210j, 508 + 105j)
    side = (95 + 130j, 200 + 288j, 68 + 482j)
    middle = (145 + 135j, 175 + 254j, 319 + 307j)
    stems = [
        (top, 49, 13),
        ((along(top, 0.53), 368 + 155j, 468 + 246j), 37, 7),
        ((along(top, 0.74), 434 + 100j, 445 + 38j), 34, 5),
        (side, 50, 14),
        ((along(side, 0.66), 130 + 404j, 198 + 468j), 33, 6),
        (middle, 38, 10),
        ((along(middle, 0.62), 251 + 307j, 227 + 365j), 32, 5),
    ]
    transform = "matrix(0 1 1 0 0 0)" if flip else "scale(1)"
    return f'<g class="branches" transform="{transform}">' + "".join(branch(rng, *stem) for stem in stems) + "</g>"


def bush(seed, scale, px):
    rng = random.Random(seed)
    ids = iter(range(1000))
    tiers = [
        tier(rng, 205 * scale, 80, 36, 0.85, "b1", px, ids),
        tier(rng, 130 * scale, 62, 30, 0.65, "b2", px, ids),
        tier(rng, 62 * scale, 46, 22, 0.5, "b3", px, ids),
    ]
    for a in (0.55, 1.05):
        bx, by = 88 * scale * math.cos(a), 88 * scale * math.sin(a)
        for dx, dy in ((0, 0), (12, 5), (4, 13)):
            tiers[2].append(polygon("berry", poly(rng, bx + dx / px, by + dy / px, 6.2 / px, 5)))
    return branches(rng, scale < 1) + "".join(part(0, (0, 0), body) for body in tiers)

# a is drawn up to 560px wide and b up to 430px, both across 320 units.
bushes = {sid: bush(seed, scale, px) for seed, scale, px, sid in ((7, 1.0, 1.72, "a"), (21, 0.82, 1.3, "b"))}
leaf_symbol = '<symbol id="drift-leaf" viewBox="-2 -9 26 18"><polygon class="dl" points="0,0 9,-7 24,0 11,7"/><polygon class="fh" points="0,0 9,-7 24,0"/></symbol>'

out = Path(__file__).resolve().parent.parent / "src/components/Foliage/symbols.ts"
out.write_text(
    "// Generated by scripts/generate-foliage.py\n"
    f"export const foliageSymbols = `{leaf_symbol}`;\n\n"
    "export const bushes = {\n" + "".join(f"    {sid}: `{markup}`,\n" for sid, markup in bushes.items()) + "};\n"
)
