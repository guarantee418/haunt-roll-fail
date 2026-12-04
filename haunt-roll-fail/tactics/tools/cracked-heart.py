#!/usr/bin/env python3
# The cracked heart the player panels show beside a count of hurt units (2026-12-04, asked for in place of the word "hurt"):
# the Building Boards' red heart, cut out of the parchment (icon/heart-r-bare, by unit-rows.py), split along a jagged crack and
# its two halves tilted apart. Writes webp2/tactics/images/icon/heart-cracked.webp.
import os
from PIL import Image, ImageDraw

here = os.path.dirname(os.path.abspath(__file__))
icons = os.path.join(here, '..', '..', 'webp2', 'tactics', 'images', 'icon')

S = 4
heart = Image.open(os.path.join(icons, 'heart-r-bare.webp')).convert('RGBA')
w, h = heart.size
heart = heart.resize((w * S, h * S), Image.LANCZOS)
W, H = heart.size

# the crack, from the dip at the top to the point at the bottom
xs = [0.50, 0.44, 0.57, 0.43, 0.56, 0.47, 0.52]
ys = [0.00, 0.20, 0.38, 0.55, 0.72, 0.86, 1.00]
crack = [(x * W, y * H) for x, y in zip(xs, ys)]

def half(left):
    m = Image.new('L', (W, H), 0)
    edge = [(0, 0)] + crack + [(0, H)] if left else [(W, 0)] + crack + [(W, H)]
    ImageDraw.Draw(m).polygon(edge, fill=255)
    part = Image.new('RGBA', (W, H), (0, 0, 0, 0))
    part.paste(heart, (0, 0), m)
    # a dark rim along the broken edge
    ImageDraw.Draw(part).line(crack, fill=(70, 10, 10, 255), width=3 * S)
    a = part.split()[3]
    part.putalpha(Image.composite(a, Image.new('L', (W, H), 0), m))
    return part

pad = 16 * S
out = Image.new('RGBA', (W + 2 * pad, H + 2 * pad), (0, 0, 0, 0))
for left in (True, False):
    p = half(left).rotate(3 if left else -3, resample=Image.BICUBIC, center=(W / 2, H), expand=False)
    out.alpha_composite(p, (pad + (-2 if left else 2) * S, pad))

out = out.crop(out.getbbox())
side = max(out.size)
sq = Image.new('RGBA', (side, side), (0, 0, 0, 0))
sq.alpha_composite(out, ((side - out.size[0]) // 2, (side - out.size[1]) // 2))
sq.resize((96, 96), Image.LANCZOS).save(os.path.join(icons, 'heart-cracked.webp'), lossless=True)
