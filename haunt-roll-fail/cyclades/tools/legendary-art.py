#!/usr/bin/env python3
# Art-only images for Cyclades from the Legendary Edition's Tabletopia room (cut_sprites/ from the bundle).
# Only pictures without rules on them: the buildings, Metropolis, prosperity marker, and the round Creature tokens
# cut from the card art. The cards and god tiles stay the base game's, whose rules the site plays.
# Usage: legendary_art.py <cut_sprites dir> <out dir>
import sys, os, glob
import numpy as np
from PIL import Image, ImageDraw, ImageFilter

src, out = sys.argv[1], sys.argv[2]

def sprite(prefix):
    return Image.open(glob.glob(os.path.join(src, prefix + '__*_00_*.png'))[0]).convert('RGBA')

def save(im, n, q=88):
    p = os.path.join(out, n + '.webp')
    os.makedirs(os.path.dirname(p), exist_ok=True)
    im.save(p, 'WEBP', quality=q, method=6)

# the atlas background (41, 42, 44) around the tokens, flooded from the edges, becomes transparent
def cutout(im, tol=14):
    a = np.asarray(im).astype(int)
    h, w = a.shape[:2]
    bg = np.abs(a[:, :, :3] - np.array([41, 42, 44])).max(axis=2) <= tol
    seen = np.zeros((h, w), bool)
    stack = [(y, x) for y in range(h) for x in (0, w - 1)] + [(y, x) for x in range(w) for y in (0, h - 1)]
    while stack:
        y, x = stack.pop()
        if 0 <= y < h and 0 <= x < w and bg[y, x] and not seen[y, x]:
            seen[y, x] = True
            stack += [(y + 1, x), (y - 1, x), (y, x + 1), (y, x - 1)]
    alpha = Image.fromarray(np.where(seen, 0, 255).astype('uint8')).filter(ImageFilter.MinFilter(3)).filter(ImageFilter.GaussianBlur(0.8))
    im = im.copy()
    im.putalpha(alpha)
    return im.crop(alpha.getbbox())

def fit(im, size):
    im = im.copy()
    im.thumbnail((size, size), Image.LANCZOS)
    c = Image.new('RGBA', (size, size), (0, 0, 0, 0))
    c.paste(im, ((size - im.width) // 2, (size - im.height) // 2), im)
    return c

# BUILDINGS
for n, p in [('port', 'Tokens__port_token'), ('fortress', 'Tokens__fortress'), ('temple', 'Tokens__temple_token'),
             ('university', 'Tokens__university_token')]:
    save(fit(cutout(sprite(p)), 160), 'building/' + n)
save(fit(cutout(sprite('Tokens__metropole_piece')), 240), 'building/metropolis')
save(fit(cutout(sprite('Tokens__prosperity_token')), 160), 'prosperity')

# CREATURE TOKENS for the figurines on the map: the card's art in a ring, as cyclades-art.py makes them.
# (x centre, y centre, size) as fractions of the card's width; Chiron and the Siren aren't in the Legendary Edition.
cards = {
    'chimera': ('Cards__chimera', 0.50, 0.55, 0.78), 'cyclops': ('Cards__cyclopes', 0.55, 0.42, 0.70),
    'dryad': ('Cards__dryadcard', 0.45, 0.45, 0.74), 'fates': ('Cards__graeaecard', 0.50, 0.50, 0.80),
    'giant': ('Cards__giantcard', 0.58, 0.30, 0.60), 'griffon': ('Cards__griffin3', 0.50, 0.45, 0.76),
    'harpy': ('Cards__harpycard1', 0.50, 0.50, 0.78), 'kraken': ('Cards__krakencard1', 0.50, 0.42, 0.72),
    'medusa': ('Cards__medusacard1', 0.42, 0.42, 0.70), 'minotaur': ('Cards__minotaurcard1', 0.50, 0.40, 0.70),
    'pegasus': ('Cards__pegasuscard', 0.56, 0.32, 0.62), 'polyphemus': ('Cards__polyphemus2', 0.50, 0.40, 0.70),
    'satyr': ('Cards__satyrcard1', 0.50, 0.48, 0.76), 'sphinx': ('Cards__sphynxcard1', 0.55, 0.72, 0.56),
    'sylph': ('Cards__sylph', 0.50, 0.55, 0.78),
}
for n, (p, cx, cy, sz) in cards.items():
    card = sprite(p).convert('RGB')
    w = card.width
    r = sz * w / 2
    t = card.crop((round(cx * w - r), round(cy * w - r), round(cx * w + r), round(cy * w + r))).resize((160, 160), Image.LANCZOS).convert('RGBA')
    mask = Image.new('L', (160, 160), 0)
    ImageDraw.Draw(mask).ellipse((3, 3, 156, 156), fill=255)
    t.putalpha(mask)
    ring = Image.new('RGBA', (160, 160), (0, 0, 0, 0))
    ImageDraw.Draw(ring).ellipse((1, 1, 158, 158), outline=(230, 200, 120, 255), width=6)
    save(Image.alpha_composite(t, ring), 'figure/' + n)
