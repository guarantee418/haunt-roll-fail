#!/usr/bin/env python3
# Each Commander card's icon (2026-12-11, asked for): the unit the card brings into play, its map token's picture cut into a round
# portrait, or for the three cards with no unit of their own a drawn insignia; shown in My Online Games in a ring of the player's
# color (Meta.overview in tactics/meta.scala, overviewIcons in hrf.scala). commander-icons.tsv names each card's token (by its id).
# Run from haunt-roll-fail/: python3 tactics/tools/commander-icons.py
import math, os
from PIL import Image, ImageDraw

HERE = os.path.dirname(os.path.abspath(__file__))
TOKENS = 'webp2/tactics/images/token'
OUT = 'webp2/tactics/images/overview'
SIZE = 96
BG = (22, 19, 16, 255)

def portrait(name):
    im = Image.open(os.path.join(TOKENS, name + '.webp')).convert('RGBA')
    w, h = im.size
    round_token = im.getpixel((int(w * 0.05), int(h * 0.05)))[3] < 40
    if round_token:
        # the face inside the colored ring
        m = int(w * 0.13)
        box = (m, m, w - m, h - m)
    else:
        # inside the frame, above the colored bar
        box = (int(w * 0.12), int(h * 0.11), int(w * 0.88), int(h * 0.83))
    c = im.crop(box)
    s = min(c.size)
    c = c.crop(((c.width - s) // 2, (c.height - s) // 2, (c.width - s) // 2 + s, (c.height - s) // 2 + s))
    out = Image.new('RGBA', (s, s), BG)
    out.alpha_composite(c)
    return out.resize((SIZE, SIZE), Image.LANCZOS)

GOLD = (214, 178, 92, 255)

def insignia(kind):
    S = SIZE * 4
    im = Image.new('RGBA', (S, S), BG)
    d = ImageDraw.Draw(im)
    if kind == 'fortress':
        # a crenellated tower with a gate: Festung Support
        d.rectangle((110, 130, 274, 320), fill=GOLD)
        for x in range(110, 274, 41):
            d.rectangle((x, 90, x + 23, 132), fill=GOLD)
        d.pieslice((158, 220, 226, 290), 180, 360, fill=BG)
        d.rectangle((158, 254, 226, 320), fill=BG)
        d.rectangle((92, 318, 292, 334), fill=GOLD)
    elif kind == 'lightning':
        # the Blitz: a lightning bolt over a speed line
        d.polygon([(232, 50), (110, 210), (186, 210), (140, 340), (282, 160), (204, 160), (256, 50)], fill=GOLD)
        d.line((70, 300, 130, 300), fill=GOLD, width=14)
        d.line((52, 330, 120, 330), fill=GOLD, width=14)
    elif kind == 'desert':
        # a raid across the dunes: the sun and two crossed daggers over dunes
        d.ellipse((140, 60, 244, 164), fill=GOLD)
        d.pieslice((-80, 250, 260, 470), 180, 360, fill=(181, 138, 64, 255))
        d.pieslice((120, 270, 470, 470), 180, 360, fill=(150, 108, 46, 255))
        for sgn in (1, -1):
            cx, cy = 192, 210
            a = math.radians(45 * sgn)
            def p(t, o):
                return (cx + math.sin(a) * t + math.cos(a) * o, cy - math.cos(a) * t + math.sin(a) * o)
            d.polygon([p(120, 0), p(10, -13), p(-40, -13), p(-40, 13), p(10, 13)], fill=(225, 220, 205, 255))
            d.polygon([p(-40, -30), p(-40, 30), p(-52, 30), p(-52, -30)], fill=GOLD)
            d.polygon([p(-52, -8), p(-52, 8), p(-100, 8), p(-100, -8)], fill=(110, 70, 40, 255))
    return im.resize((SIZE, SIZE), Image.LANCZOS)

os.makedirs(OUT, exist_ok=True)
for line in open(os.path.join(HERE, 'commander-icons.tsv')):
    if not line.strip():
        continue
    cid, src = line.split()
    im = insignia(src[len('insignia:'):]) if src.startswith('insignia:') else portrait(src)
    im.convert('RGB').save(os.path.join(OUT, 'overview-' + cid + '.webp'), quality=88)
