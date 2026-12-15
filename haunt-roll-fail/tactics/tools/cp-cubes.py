#!/usr/bin/env python3
# The Command Point cubes on the player panel (2026-12-06, asked for): the game has no CP icon, its CP are wooden cubes in the
# player's color, so each faction (and second seat) gets a small cube in its panel color (styles.scala), and a gray one for
# a CP spent, and the orange Blitz Cube. Writes webp2/tactics/images/icon/cube-<faction>.webp, cube-spent.webp and cube-blitz.webp.
#   python3 tactics/tools/cp-cubes.py   (from haunt-roll-fail/haunt-roll-fail)
import os
from PIL import Image, ImageDraw

COLORS = {
    'us': '#9fcf6a', 'wehrmacht': '#c8c8bc', 'british': '#f5e27a', 'soviet': '#a0203c', 'okw': '#8fb0ff', 'dak': '#ffa64d',
    'us2': '#7fe0d2', 'wehrmacht2': '#f4f4ee', 'british2': '#c9a0f0', 'soviet2': '#ff9ad0', 'okw2': '#b8e4ff', 'dak2': '#d4a070',
    'spent': '#6a6a6a',
    # the 3rd printing's orange Blitz Cube: a plain wooden cube, no printed icon, in the colour of the Tabletop Simulator mod's "Blitz Cubes"
    # bag's cube (ColorDiffuse 1.0, 0.467, 0.0; 2026-12-15)
    'blitz': '#ff7700',
}

def rgb(h): return tuple(int(h[i:i + 2], 16) for i in (1, 3, 5))
def shade(c, k): return tuple(max(0, min(255, int(v * k))) for v in c)

def cube(c, size=64, ss=4):
    S = size * ss
    im = Image.new('RGBA', (S, S), (0, 0, 0, 0))
    d = ImageDraw.Draw(im)
    w, m = S * 0.44, S * 0.06           # half width, margin
    cx, top = S / 2, m
    t = w * 0.5                          # the top face's half height
    h = S - 2 * m - 2 * t                # the sides' height
    T = [(cx, top), (cx + w, top + t), (cx, top + 2 * t), (cx - w, top + t)]
    L = [(cx - w, top + t), (cx, top + 2 * t), (cx, top + 2 * t + h), (cx - w, top + t + h)]
    R = [(cx + w, top + t), (cx, top + 2 * t), (cx, top + 2 * t + h), (cx + w, top + t + h)]
    edge = shade(c, 0.35) + (255,)
    lw = int(S * 0.035)
    for face, k in ((L, 0.82), (R, 0.62), (T, 1.12)):
        d.polygon(face, fill=shade(c, k) + (255,))
    for face in (L, R, T):
        d.line(face + [face[0]], fill=edge, width=lw, joint='curve')
    return im.resize((size, size), Image.LANCZOS)

out = 'webp2/tactics/images/icon'
for k, h in COLORS.items():
    im = cube(rgb(h))
    if k == 'spent':
        a = im.getchannel('A').point(lambda v: v * 55 // 100)
        im.putalpha(a)
    im.save(os.path.join(out, 'cube-' + k + '.webp'), lossless=True)
    print('cube-' + k)
