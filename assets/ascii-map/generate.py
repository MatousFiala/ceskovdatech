#!/usr/bin/env python3
"""Render Czechia's terrain as Dwarf-Fortress-ish ASCII art.

Usage: generate.py TILE_DIR GEOJSON OUT_DIR [RIVERS_DIR]

TILE_DIR:   AWS Terrarium tiles z8, x 136-141, y 85-88, saved as {x}_{y}.png
RIVERS_DIR: Natural Earth ne_10m_rivers_lake_centerlines.geojson + ne_10m_rivers_europe.geojson
"""
import json, math, os, sys
import numpy as np
from PIL import Image, ImageDraw, ImageFont

TILES, GEOJSON, OUT = sys.argv[1:4]
RIVERS = sys.argv[4] if len(sys.argv) > 4 else None
os.makedirs(OUT, exist_ok=True)
Z, X0, X1, Y0, Y1 = 8, 136, 141, 85, 88
FONT = "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf"

# ---------- elevation mosaic (Terrarium encoding) ----------
mos = np.zeros(((Y1 - Y0 + 1) * 256, (X1 - X0 + 1) * 256), np.float32)
for x in range(X0, X1 + 1):
    for y in range(Y0, Y1 + 1):
        a = np.asarray(Image.open(f"{TILES}/{x}_{y}.png").convert("RGB"), np.float32)
        mos[(y - Y0) * 256:(y - Y0 + 1) * 256, (x - X0) * 256:(x - X0 + 1) * 256] = \
            a[..., 0] * 256 + a[..., 1] + a[..., 2] / 256 - 32768

def merc(lon, lat):  # -> mosaic pixel coords
    n = 256 * 2 ** Z
    px = (lon + 180) / 360 * n - X0 * 256
    py = (1 - math.asinh(math.tan(math.radians(lat))) / math.pi) / 2 * n - Y0 * 256
    return px, py

# ---------- country polygons ----------
gj = json.load(open(GEOJSON))
rings = []
for f in gj["features"]:
    g = f["geometry"]
    polys = g["coordinates"] if g["type"] == "MultiPolygon" else [g["coordinates"]]
    for p in polys:
        rings.append(p[0])
lons = [c[0] for r in rings for c in r]; lats = [c[1] for r in rings for c in r]
pad = 0.12
bx0, by0 = merc(min(lons) - pad, max(lats) + pad * 0.6)
bx1, by1 = merc(max(lons) + pad, min(lats) - pad * 0.6)

def grid(cols, char_aspect=2.0):
    """Return (elev, inside, shade) arrays of shape (rows, cols)."""
    rows = round(cols * (by1 - by0) / (bx1 - bx0) / char_aspect)
    crop = Image.fromarray(mos).crop((bx0, by0, bx1, by1))
    elev = np.asarray(crop.resize((cols, rows), Image.BOX), np.float32)
    # mask: rasterize at 4x, then average
    k = 4
    m = Image.new("L", (cols * k, rows * k), 0)
    d = ImageDraw.Draw(m)
    sx, sy = cols * k / (bx1 - bx0), rows * k / (by1 - by0)
    for r in rings:
        pts = [((merc(*c)[0] - bx0) * sx, (merc(*c)[1] - by0) * sy) for c in r]
        d.polygon(pts, fill=255)
    inside = np.asarray(m.resize((cols, rows), Image.BOX)) > 110
    # hillshade from NW
    gy, gx = np.gradient(elev)
    gx /= 1.0; gy /= char_aspect
    shade = (-gx - gy) / 40.0  # >0 lit, <0 shadowed
    return elev, inside, np.clip(shade, -1, 1)

# ---------- palette (classic 16-colour CGA, as in DF) ----------
C = dict(black=(0, 0, 0), blue=(0, 0, 128), green=(0, 128, 0), cyan=(0, 128, 128),
         red=(128, 0, 0), magenta=(128, 0, 128), brown=(128, 128, 0), lgray=(192, 192, 192),
         dgray=(128, 128, 128), lblue=(0, 0, 255), lgreen=(0, 255, 0), lcyan=(0, 255, 255),
         lred=(255, 0, 0), lmagenta=(255, 0, 255), yellow=(255, 255, 0), white=(255, 255, 255))
ANSI = dict(black=30, red=31, green=32, brown=33, blue=34, magenta=35, cyan=36, lgray=37,
            dgray=90, lred=91, lgreen=92, yellow=93, lblue=94, lmagenta=95, lcyan=96, white=97)

# A cell = (char, colour name or None)
def frame(cells, title):
    """Wrap a cell grid in a DF-style double-line box with a title."""
    w = len(cells[0])
    t = f" {title} "
    top = [("╔", "lgray"), ("═", "lgray")] + [(ch, "white") for ch in t]
    top += [("═", "lgray")] * (w - len(t) - 1) + [("╗", "lgray")]
    out = [top]
    for row in cells:
        out.append([("║", "lgray")] + row + [("║", "lgray")])
    out.append([("╚", "lgray")] + [("═", "lgray")] * w + [("╝", "lgray")])
    return out

def save(cells, name, bg=(0, 0, 0), mono_fg=(192, 192, 192), size=16):
    # plain text
    with open(f"{OUT}/{name}.txt", "w") as f:
        f.write("\n".join("".join(c for c, _ in r).rstrip() for r in cells) + "\n")
    coloured = any(col not in (None, "lgray") for r in cells for _, col in r)
    if coloured:  # ANSI version for `cat` in a terminal
        with open(f"{OUT}/{name}.ans", "w") as f:
            for r in cells:
                line, cur = "", None
                for ch, col in r:
                    if col != cur and ch != " ":
                        line += f"\x1b[{ANSI[col or 'lgray']}m"; cur = col
                    line += ch
                f.write(line.rstrip() + "\x1b[0m\n")
    # PNG render
    font = ImageFont.truetype(FONT, size)
    cw = round(font.getlength("M")); asc, desc = font.getmetrics(); ch_ = asc + desc
    img = Image.new("RGB", (cw * len(cells[0]) + 2 * cw, ch_ * len(cells) + 2 * ch_), bg)
    d = ImageDraw.Draw(img)
    for y, r in enumerate(cells):
        for x, (c, col) in enumerate(r):
            if c != " ":
                d.text((cw + x * cw, ch_ + y * ch_), c,
                       fill=C[col] if col else mono_fg, font=font)
    img.save(f"{OUT}/{name}.png")
    print("wrote", name, f"{len(cells[0])}x{len(cells)}")

def bands(e, edges):
    return int(np.searchsorted(edges, e))

# ---------- version 1: mono, classic density ramp ----------
elev, inside, shade = grid(150)
ramp = " .:-=+*#%@"
lo, hi = np.percentile(elev[inside], [1, 99.7])
def pct(e):  # histogram-equalised height (0..1) among cells inside the country
    return float(np.searchsorted(np.sort(elev[inside]), e)) / inside.sum()
def ramp_cells(ramp, outside=" "):
    rows = []
    for y in range(elev.shape[0]):
        row = []
        for x in range(elev.shape[1]):
            if not inside[y, x]:
                row.append((outside, None)); continue
            t = pct(elev[y, x])
            i = 1 + int(np.clip(t, 0, 0.999) * (len(ramp) - 1))
            row.append((ramp[i], None))
        rows.append(row)
    return rows
save(ramp_cells(ramp), "cz-1-ramp-mono")

# ---------- version 2: mono, CP437 shade blocks ----------
save(ramp_cells(" ·░▒▓█"), "cz-2-blocks-mono")

# ---------- version 3: DF world-map glyphs + colour, framed ----------
# lowland grass, fields, forest, hills, high hills, mountains, peaks
EDGES = [250, 350, 480, 620, 780, 950, 1150]
GLYPH = [(",", "lgreen"), ('"', "green"), ("♣", "green"), ("n", "brown"),
         ("∩", "brown"), ("∩", "yellow"), ("▲", "lgray"), ("▲", "white")]
def df_cells(neighbours):
    rows = []
    for y in range(elev.shape[0]):
        row = []
        for x in range(elev.shape[1]):
            g, col = GLYPH[bands(elev[y, x], EDGES)]
            if not inside[y, x]:
                row.append((g, "dgray") if neighbours and (x + y) % 2 == 0 else (" ", None))
                continue
            # hillshade: lit slopes get the bright variant, shadowed the dark one
            if shade[y, x] > 0.35 and col in ("green", "brown"):
                col = {"green": "lgreen", "brown": "yellow"}[col]
            elif shade[y, x] < -0.35 and col in ("lgreen", "yellow", "white"):
                col = {"lgreen": "green", "yellow": "brown", "white": "lgray"}[col]
            row.append((g, col))
        rows.append(row)
    return rows
save(frame(df_cells(False), "Česká republika · World Map"), "cz-3-df-worldmap")
save(frame(df_cells(True), "Česká republika · Region View"), "cz-4-df-neighbours")

# ---------- version 5: colour density ramp (glyph density + colour by height) ----------
RAMP5 = " .,:;i1tfLCG08@"
COL5 = ["cyan", "lgreen", "green", "green", "lgreen", "brown", "brown", "yellow",
        "red", "lgray", "white"]
cells = []
for y in range(elev.shape[0]):
    row = []
    for x in range(elev.shape[1]):
        if not inside[y, x]:
            row.append((" ", None)); continue
        t = float(np.clip((elev[y, x] - lo) / (hi - lo), 0, 0.999))
        t2 = float(np.clip(pct(elev[y, x]) + 0.12 * shade[y, x], 0, 0.999))
        row.append((RAMP5[1 + int(t2 * (len(RAMP5) - 1))], COL5[int(t * len(COL5))]))
    cells.append(row)
save(cells, "cz-5-ramp-colour")

# ---------- version 6: small mono, for terminals / READMEs (80 cols) ----------
elev, inside, shade = grid(78)
save(frame(ramp_cells(" .:-=+*#%@"), "CESKO"), "cz-6-small-mono")

# ---------- version 7: version 6 + rivers ----------
RIVER_NAMES = {"Elbe", "Vltava", "Morava", "Oder", "Eger", "Dyje", "Sázava", "Svratka"}
def river_mask(cols, rows):
    m = np.zeros((rows, cols), bool)
    # Labe and Odra are in both files as slightly offset duplicates; the Europe
    # file's Labe skips the Czech stretch, so the global file wins on overlap
    feats = {}
    for fn in ("ne_10m_rivers_europe", "ne_10m_rivers_lake_centerlines"):
        by_name = {}
        for ft in json.load(open(f"{RIVERS}/{fn}.geojson"))["features"]:
            n = ft["properties"].get("name")
            if n in RIVER_NAMES:
                by_name.setdefault(n, []).append(ft)
        feats.update(by_name)
    for ft in (f for fs in feats.values() for f in fs):
            g = ft["geometry"]
            for line in (g["coordinates"] if g["type"] == "MultiLineString" else [g["coordinates"]]):
                pts = [merc(*c[:2]) for c in line]
                for (ax, ay), (bx, by) in zip(pts, pts[1:]):
                    for t in np.linspace(0, 1, 12):
                        cx = int((ax + (bx - ax) * t - bx0) / (bx1 - bx0) * cols)
                        cy = int((ay + (by - ay) * t - by0) / (by1 - by0) * rows)
                        if 0 <= cx < cols and 0 <= cy < rows:
                            m[cy, cx] = True
    return m
if RIVERS:
    riv = river_mask(*elev.shape[::-1]) & inside
    # '-' and '=' read as water, so drop them from the ramp to keep '~' unambiguous
    cells = ramp_cells(" .:;+x*#%@")
    for y, x in zip(*np.nonzero(riv)):
        cells[y][x] = ("~", None)
    save(frame(cells, "CESKO"), "cz-7-small-mono-rivers")
