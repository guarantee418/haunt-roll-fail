#!/usr/bin/env python3
# The Tier column's icon on the player panels (2026-12-04: the boards have no tier icon, only the number in their header's
# corner): each Building Board shrunk to a thumbnail, webp2/tactics/images/boardicon/<faction>-<tier>.webp, 96 px tall.
import os, glob
from PIL import Image

here = os.path.dirname(os.path.abspath(__file__))
images = os.path.join(here, '..', '..', 'webp2', 'tactics', 'images')
out = os.path.join(images, 'boardicon')
os.makedirs(out, exist_ok=True)
for f in sorted(glob.glob(os.path.join(images, 'board', '*.webp'))):
    im = Image.open(f).convert('RGBA')
    im = im.crop(im.getbbox())
    h = 96
    im.resize((round(im.size[0] * h / im.size[1]), h), Image.LANCZOS).save(os.path.join(out, os.path.basename(f)), quality=90)
