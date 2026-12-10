#!/usr/bin/env python3
# The Attack Ranges toggle on the player panels' units table (tactics/ui.scala, rangeCell): the Building Boards' range symbol
# (a crosshair: two rings and four ticks) redrawn centred on a transparent ground, as the scanned one (glyph/range) is cut off on the
# right and bottom and its badge (icon/range) has a cream tile (Garrett, 2026-12-10: "center the icon or remove the background").
# Writes webp2/tactics/images/icon/range-bare.webp (cream, off) and range-bare-on.webp (gold, on).
import os
from PIL import Image, ImageDraw

here = os.path.dirname(os.path.abspath(__file__))
icons = os.path.join(here, '..', '..', 'webp2', 'tactics', 'images', 'icon')

def draw(color):
    S, N = 8, 96
    W = N * S
    im = Image.new('RGBA', (W, W), (0, 0, 0, 0))
    d = ImageDraw.Draw(im)
    c = W / 2
    t = 0.085 * W
    def ring(r):
        d.ellipse((c - r, c - r, c + r, c + r), outline=color, width=int(t))
    ring(0.34 * W)
    ring(0.15 * W)
    for (dx, dy) in ((0, -1), (0, 1), (-1, 0), (1, 0)):
        a, b = 0.30 * W, 0.48 * W
        if dx == 0:
            d.rectangle((c - t / 2, c + dy * a, c + t / 2, c + dy * b) if dy > 0 else (c - t / 2, c + dy * b, c + t / 2, c + dy * a), fill=color)
        else:
            d.rectangle((c + dx * a, c - t / 2, c + dx * b, c + t / 2) if dx > 0 else (c + dx * b, c - t / 2, c + dx * a, c + t / 2), fill=color)
    return im.resize((N, N), Image.LANCZOS)

draw((236, 228, 206, 255)).save(os.path.join(icons, 'range-bare.webp'), lossless=True)
draw((255, 216, 74, 255)).save(os.path.join(icons, 'range-bare-on.webp'), lossless=True)
