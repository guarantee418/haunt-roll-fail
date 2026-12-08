#!/usr/bin/env python3
# The Lost Vaults' Vault as a map figure, in place of the Free city it is (2026-12-08: the map showed each Vault as a
# Free city with a Vault token beside it). Cuts the triangle out of the Vault token (token/vault.webp) to the shape and
# size of the Free city figure, and darkens it the way free-city-damaged darkens free-city for an unearthed Vault.
#   python3 arcs/tools/vault-figure.py   (from haunt-roll-fail/haunt-roll-fail)
import numpy as np
from PIL import Image

D = 'webp2/arcs/images/'
free = Image.open(D + 'figure/free-city.webp').convert('RGBA')
dmg = Image.open(D + 'figure/free-city-damaged.webp').convert('RGBA')
token = Image.open(D + 'token/vault.webp').convert('RGB')

t = np.asarray(token).astype(float)
# the triangle is the part that isn't the teal background: teal has green and blue well above red
teal = (t[:, :, 1] - t[:, :, 0] > 25) & (t[:, :, 2] - t[:, :, 0] > 25)
ys, xs = np.where(~teal)
box = (xs.min(), ys.min(), xs.max() + 1, ys.max() + 1)

fa = np.asarray(free)[:, :, 3]
fy, fx = np.where(fa > 128)
fbox = (fx.min(), fy.min(), fx.max() + 1, fy.max() + 1)

tri = token.crop(box).resize((fbox[2] - fbox[0], fbox[3] - fbox[1]), Image.LANCZOS)
out = Image.new('RGBA', free.size, (0, 0, 0, 0))
out.paste(tri, fbox[:2])
o = np.asarray(out).astype(float)
o[:, :, 3] = fa
Image.fromarray(o.astype(np.uint8)).save(D + 'figure/vault-city.webp', lossless=True)

f = np.asarray(free).astype(float)
d = np.asarray(dmg).astype(float)
# the dark corners: where the damaged figure is much darker than the plain one, it takes the damaged figure's pixels
dark = (d[:, :, :3].mean(axis=2) + 1) / (f[:, :, :3].mean(axis=2) + 1) < 0.6
od = o.copy()
od[dark, :3] = d[dark, :3]
od[:, :, 3] = d[:, :, 3]
Image.fromarray(od.astype(np.uint8)).save(D + 'figure/vault-city-damaged.webp', lossless=True)
