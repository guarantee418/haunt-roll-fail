#!/usr/bin/env python3
"""Cuts the Training Grounds (Training Fields) Action cards from the designer's print file.

The file is "Northgard UH cards 65x100 FACE EN.pdf" (addidinu, Discord, 2026-12-13; kept out of this
repository): pages 37 to 43 are the yellow cards, 44 to 50 the green ones, each with its bleed and crop marks.
The file has those two colors only and no backs, so blue, red, purple and orange are the yellow cards recolored,
the way the site's earlier cards were (cut from Tabletopia screenshots on 2026-10-06): the background, the ring and
the dark ground inside it shifted to the color of that player's earlier card, the icon and the gray axes kept. The
backs (<color>-back) are left as they are.

    python3 training-cards.py <the pdf> <webp2/nort/images/card/training>
"""

import subprocess, sys, tempfile, os
import numpy as np
from PIL import Image

CARDS = ["build", "explore", "special", "recruit", "move1", "move2", "refresh"]
PAGES = {"yellow": 37, "green": 44}
OTHERS = ["blue", "red", "purple", "orange"]

SIZE = (412, 635)        # 65 x 100 mm, as the victory cards
CARD_MM = (65.0, 100.0)
DPI = 400

def cut(pdf, page, tmp):
    base = os.path.join(tmp, "p")
    subprocess.run(["pdftoppm", "-r", str(DPI), "-f", str(page), "-l", str(page), "-singlefile", "-png", pdf, base], check=True)
    im = Image.open(base + ".png").convert("RGB")
    w, h = im.size
    cw, ch = (round(mm / 25.4 * DPI) for mm in CARD_MM)
    x, y = (w - cw) // 2, (h - ch) // 2
    return im.crop((x, y, x + cw, y + ch)).resize(SIZE, Image.LANCZOS)

def hsv(im):
    return np.asarray(im.convert("HSV")).astype(np.float32)

def background(a, card):
    # Saturated pixels outside the icon's disk (the Refresh card has no disk)
    h, w = a.shape[:2]
    mask = a[..., 1] > 60
    if card != "refresh":
        yy, xx = np.mgrid[0:h, 0:w]
        mask &= (xx - 0.5 * w) ** 2 + (yy - 0.315 * h) ** 2 > (0.205 * w) ** 2
    return mask

def shift(old_yellow, old_color, card):
    # The hue shift and the saturation and value ratios from the earlier yellow card to the earlier color card
    a = hsv(old_yellow.resize(SIZE)); b = hsv(old_color.resize(SIZE))
    m = background(a, card) & background(b, card)
    dh = (np.angle(np.mean(np.exp(1j * (b[..., 0][m] - a[..., 0][m]) / 256 * 2 * np.pi))) / (2 * np.pi) * 256)
    sr = np.median(b[..., 1][m]) / max(1, np.median(a[..., 1][m]))
    vr = np.median(b[..., 2][m]) / max(1, np.median(a[..., 2][m]))
    return dh, sr, vr

def recolor(im, card, dh, sr, vr):
    a = hsv(im)
    h, w = a.shape[:2]
    weight = np.clip((a[..., 1] - 40) / 60, 0, 1)        # gray axes and white stay as they are
    if card != "refresh":
        yy, xx = np.mgrid[0:h, 0:w]
        r = np.sqrt((xx - 0.5 * w) ** 2 + (yy - 0.315 * h) ** 2) / w
        inside = np.clip((0.215 - r) / 0.02, 0, 1)
        # inside the ring only the dark ground and the glow round the icon, not the icon itself
        dark = np.clip((110 - a[..., 2]) / 40, 0, 1)
        gold = np.clip(1 - np.abs(((a[..., 0] - 28 + 128) % 256) - 128) / 20, 0, 1)
        weight *= 1 - inside * (1 - dark * gold)
    # every pixel fully shifted, then blended with the original by weight in RGB (a part shift of the hue
    # would pass through other colors: gold to blue through green)
    full = a.copy()
    full[..., 0] = (a[..., 0] + dh) % 256
    full[..., 1] = np.clip(a[..., 1] * sr, 0, 255)
    full[..., 2] = np.clip(a[..., 2] * vr, 0, 255)
    shifted = np.asarray(Image.fromarray(full.astype(np.uint8), "HSV").convert("RGB")).astype(np.float32)
    orig = np.asarray(im.convert("RGB")).astype(np.float32)
    k = weight[..., None]
    return Image.fromarray((orig * (1 - k) + shifted * k).round().astype(np.uint8), "RGB")

pdf, out = sys.argv[1], sys.argv[2]
old = {(c, n): Image.open(os.path.join(out, c + "-" + n + ".webp")).convert("RGB") for c in ["yellow"] + OTHERS for n in CARDS}
with tempfile.TemporaryDirectory() as tmp:
    for color, first in PAGES.items():
        for i, card in enumerate(CARDS):
            im = cut(pdf, first + i, tmp)
            im.save(os.path.join(out, color + "-" + card + ".webp"), quality=90, method=6)
            if color == "yellow":
                for other in OTHERS:
                    dh, sr, vr = shift(old["yellow", card], old[other, card], card)
                    recolor(im, card, dh, sr, vr).save(os.path.join(out, other + "-" + card + ".webp"), quality=90, method=6)
            print(color, card)
