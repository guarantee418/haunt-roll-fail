#!/usr/bin/env python3
# The setup screen's large map pictures (the map tile's ?, MapChoice.explain): map-previews.py <mapdump.tsv> <images dir>, the dump
# printed by `sbt "runMain tactics.MapDump"`. Each choice gets <images>/preview/<choice>.webp: its map picture made to fit 1200 x 800,
# the Spawn Areas tinted and outlined in each side's color (as map-thumbs.py), and each Control Point a badge with the icons of what it
# gives (res/<id>.webp), ringed in gold where it gives VP (2026-12-18, site review).
import sys, os, math
from PIL import Image, ImageDraw
dump, images = sys.argv[1], sys.argv[2]
os.makedirs(os.path.join(images, 'preview'), exist_ok=True)
BOX = (1200, 800)
SIDE = 100.2
COLORS = [(40, 110, 230), (220, 40, 40), (40, 170, 60), (230, 200, 30), (150, 60, 200)]
icons = {}
def icon(name, size):
    key = (name, size)
    if key not in icons:
        icons[key] = Image.open(os.path.join(images, 'res', name + '.webp')).convert('RGBA').resize((size, size), Image.LANCZOS)
    return icons[key]
for line in open(dump):
    if not line.startswith('MAP\t'): continue
    _, choice, image, w, h, spawns, points = line.rstrip('\n').split('\t')
    w, h = int(w), int(h)
    src = Image.open(os.path.join(images, image + '.webp')).convert('RGB')
    k = min(BOX[0] / w, BOX[1] / h)
    tw, th = round(w * k), round(h * k)
    base = src.resize((tw, th), Image.LANCZOS).convert('RGBA')
    over = Image.new('RGBA', base.size, (0, 0, 0, 0))
    d = ImageDraw.Draw(over)
    s = SIDE * k
    for i, team in enumerate(spawns.split('|')):
        c = COLORS[i % len(COLORS)]
        for p in team.split(';'):
            if not p: continue
            x, y = (float(v) * k for v in p.split(','))
            hexagon = [(x + s * math.sin(math.radians(a)), y - s * math.cos(math.radians(a))) for a in range(0, 360, 60)]
            d.polygon(hexagon, fill=c + (120,), outline=c + (255,), width=max(2, round(s / 12)))
    base = Image.alpha_composite(base, over)
    for p in points.split(';'):
        if not p: continue
        x, y, res = p.split(',')
        x, y = float(x) * k, float(y) * k
        kinds = [r for r in res.split('+') if r]
        n = max(1, len(kinds))
        size = max(16, round(s * 0.9))
        pad = max(3, size // 6)
        bw, bh = n * size + (n + 1) * pad, size + 2 * pad
        badge = Image.new('RGBA', (bw + 8, bh + 8), (0, 0, 0, 0))
        bd = ImageDraw.Draw(badge)
        gold = 'vp' in kinds
        bd.rounded_rectangle((4, 4, 4 + bw, 4 + bh), radius=bh // 2, fill=(20, 20, 20, 225), outline=(255, 205, 40, 255) if gold else (245, 245, 245, 255), width=4 if gold else 2)
        for j, r in enumerate(kinds):
            try:
                badge.alpha_composite(icon(r, size), (4 + pad + j * (size + pad), 4 + pad))
            except FileNotFoundError:
                pass
        base.alpha_composite(badge, (max(0, min(tw - badge.width, round(x - badge.width / 2))), max(0, min(th - badge.height, round(y - badge.height / 2)))))
    out = base.convert('RGB')
    out.save(os.path.join(images, 'preview', choice + '.webp'), 'WEBP', quality=78, method=6)
    print(choice, out.size)
