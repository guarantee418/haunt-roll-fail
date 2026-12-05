#!/usr/bin/env python3
"""Cuts leaders' and fates' portraits out of their cards (webp2/arcs/images/leader/, fate/) as round badges for the
main menu: webp2/arcs/images/home/<name>.webp, 128 px, on the card's starry black in a cream ring. The Arcs tile
shows four leaders, and its Base game and Campaign choices the leaders and four fates."""
import os
from PIL import Image, ImageDraw

HERE = os.path.dirname(os.path.abspath(__file__))
IMAGES = os.path.join(HERE, "..", "..", "webp2", "arcs", "images")
OUT = os.path.join(IMAGES, "home")

# name: card, centre and half the side of the square cut from the 827 x 1417 card
CUTS = {
    "anarchist": ("leader/leader13", 400, 420, 330),
    "warrior": ("leader/leader06", 430, 360, 290),
    "agitator": ("leader/leader15", 420, 400, 310),
    "noble": ("leader/leader12", 380, 360, 300),
    "steward": ("fate/fate01", 370, 430, 300),
    "admiral": ("fate/fate07", 390, 380, 330),
    "believer": ("fate/fate08", 420, 420, 320),
    "partisan": ("fate/fate06", 350, 380, 300),
}

os.makedirs(OUT, exist_ok=True)
for name, (card, cx, cy, r) in CUTS.items():
    im = Image.open(os.path.join(IMAGES, card + ".webp")).convert("RGBA")
    s = 512
    big = im.crop((cx - r, cy - r, cx + r, cy + r)).resize((s, s), Image.LANCZOS)
    out = Image.new("RGBA", (s, s), (0, 0, 0, 0))
    mask = Image.new("L", (s, s), 0)
    ImageDraw.Draw(mask).ellipse((0, 0, s - 1, s - 1), fill=255)
    out.paste(big, (0, 0), mask)
    ImageDraw.Draw(out).ellipse((8, 8, s - 9, s - 9), outline=(238, 228, 205, 255), width=26)
    out.resize((128, 128), Image.LANCZOS).save(os.path.join(OUT, name + ".webp"), "WEBP", quality=90, method=6)
