#!/usr/bin/env python3
# Recolors the faction rings of the unit tokens (token/<unit>-<faction>.webp, drawn by tactics-art.py's token() and the scripts
# that reuse it) and the Spawn Area hexes (hex-spawn-<faction>.webp) from the old faction colours to the ones of Faction.color in
# tactics/game.scala, in place, as the TTS sources they were cut from aren't kept here (2026-12-15: Wehrmacht became field grey,
# British yellow, OKW blue, DAK orange, and the tokens kept their old rings). Each pixel within 16 px of the token's edge is taken
# as a mix of the old colour with the dark outline or the picture and gets the same share of the new colour; the health bar at
# the bottom of a vehicle or weapon token keeps its colour. Run once with the old and new colours; running it again does nothing
# for a faction whose colours are the same.
#   python3 tactics/tools/recolor-tokens.py   (from haunt-roll-fail/haunt-roll-fail)
import os, glob
import numpy as np
from PIL import Image, ImageFilter

OLD = {'wehrmacht': (201, 66, 59), 'british': (200, 162, 74), 'okw': (93, 122, 153), 'dak': (198, 122, 52)}
NEW = {'wehrmacht': (140, 140, 128), 'british': (242, 212, 12), 'okw': (63, 114, 214), 'dak': (236, 122, 16)}
IMAGES = 'webp2/tactics/images'

def recolor_token(path, old, new):
    img = Image.open(path).convert('RGBA')
    a = np.asarray(img).astype(np.float32)
    w, h = img.size
    alpha = img.getchannel('A')
    inner = Image.new('L', (w + 40, h + 40), 0)  # transparent all round, so a square token's edge counts as edge too
    inner.paste(alpha.point(lambda v: 255 if v > 0 else 0), (20, 20))
    for _ in range(4):
        inner = inner.filter(ImageFilter.MinFilter(9))  # 16 px in from the edge
    band = (np.asarray(alpha) > 0) & (np.asarray(inner)[20:20 + h, 20:20 + w] == 0)
    round_token = img.getpixel((w // 8, h // 8))[3] == 0
    if not round_token:
        band[int(h * 0.86):, int(w * 0.31):int(w * 0.69)] = False  # the health bar
    o = np.array(old, np.float32)
    n = np.array(new, np.float32)
    rgb = a[..., :3]
    t = np.clip((rgb @ o) / (o @ o), 0, 1)
    off = np.linalg.norm(rgb - t[..., None] * o, axis=-1)
    share = np.where(band & (off < 40) & (t > 0.25), t, 0)
    rgb += share[..., None] * (n - o)
    a[..., :3] = np.clip(rgb, 0, 255)
    Image.fromarray(a.round().astype(np.uint8), 'RGBA').save(path, 'WEBP', quality=90)

def recolor_hex(path, new):
    img = Image.open(path).convert('RGBA')
    a = np.asarray(img).copy()
    a[..., :3] = new
    Image.fromarray(a, 'RGBA').save(path, 'WEBP', lossless=True)

for f in OLD:
    if OLD[f] == NEW[f]:
        continue
    for p in sorted(glob.glob(os.path.join(IMAGES, 'token', '*-' + f + '.webp'))):
        recolor_token(p, OLD[f], NEW[f])
    recolor_hex(os.path.join(IMAGES, 'hex-spawn-' + f + '.webp'), NEW[f])
    print(f)
