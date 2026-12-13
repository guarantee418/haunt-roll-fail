#!/usr/bin/env python3
# The clan emblems without their gold ring, for My Online Games, where each clan is ringed in its player's colour instead
# (overviewOf in nort/meta.scala, .hrf-ring-ng-* in index.html; asked for on 2026-12-13).
# Reads webp2/nort/images/clan/<clan>.webp, finds where the gold ring ends on each side, and keeps the disc inside it.
#   python3 nort/tools/overview-clans.py   (from haunt-roll-fail/)
import glob, os
from PIL import Image, ImageDraw

SRC = "webp2/nort/images/clan"
DST = "webp2/nort/images/overview"
SIZE = 96

def gold(p):
    return p[3] > 128 and p[0] > 150 and p[0] - p[2] > 80

os.makedirs(DST, exist_ok=True)
for f in sorted(glob.glob(SRC + "/*.webp")):
    im = Image.open(f).convert("RGBA")
    w, h = im.size
    cx, cy = w // 2, h // 2
    # the last gold pixel from each edge towards the centre
    def ring_end(points):
        hits = [i for i, xy in enumerate(points) if gold(im.getpixel(xy))]
        return (hits[-1] + 1) if hits else 0
    left = ring_end([(x, cy) for x in range(w // 4)])
    right = ring_end([(w - 1 - x, cy) for x in range(w // 4)])
    top = ring_end([(cx, y) for y in range(h // 4)])
    bottom = ring_end([(cx, h - 1 - y) for y in range(h // 4)])
    l, r, t, b = left + 1, w - right - 1, top + 1, h - bottom - 1
    side = min(r - l, b - t)
    mx, my = (l + r) // 2, (t + b) // 2
    box = (mx - side // 2, my - side // 2, mx - side // 2 + side, my - side // 2 + side)
    disc = im.crop(box).resize((SIZE * 4, SIZE * 4), Image.LANCZOS)
    mask = Image.new("L", disc.size, 0)
    ImageDraw.Draw(mask).ellipse((0, 0, disc.width - 1, disc.height - 1), fill=255)
    disc.putalpha(Image.composite(disc.getchannel("A"), mask, mask))
    disc = disc.resize((SIZE, SIZE), Image.LANCZOS)
    name = os.path.splitext(os.path.basename(f))[0]
    disc.save(DST + "/overview-clan-" + name + ".webp", quality=88, method=6)
    print(name, box)
