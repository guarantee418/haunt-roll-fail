#!/usr/bin/env python3
# The Command Point cubes on the player panel (2026-12-06, asked for): the game has no CP icon, its CP are wooden cubes in the
# player's color, so each faction (and second seat) gets a small cube in its panel color (styles.scala), and a gray one for
# a CP spent. Writes webp2/tactics/images/icon/cube-<faction>.webp and cube-spent.webp.
#   python3 tactics/tools/cp-cubes.py   (from haunt-roll-fail/haunt-roll-fail)
import os
from PIL import Image, ImageDraw

COLORS = {
    'us': '#9fcf6a', 'wehrmacht': '#ff7a70', 'british': '#e8c86e', 'soviet': '#f2708a', 'okw': '#9fbde3', 'dak': '#f0a860',
    'us2': '#cfe8b0', 'wehrmacht2': '#ffb8b0', 'british2': '#f4e0a8', 'soviet2': '#f8b0c0', 'okw2': '#cfe0f4', 'dak2': '#f8d0a8',
    'spent': '#6a6a6a',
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
