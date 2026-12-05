#!/usr/bin/env python3
"""Cuts the suit emblems off the Oath card pictures (webp2/oath/images/card/, made by oath-art.py) for the
main menu's Oath tile: webp2/oath/images/suit/<suit>.webp, the round badge at each card's top left, 128 px."""
import os
from PIL import Image, ImageDraw

HERE = os.path.dirname(os.path.abspath(__file__))
CARDS = os.path.join(HERE, "..", "..", "webp2", "oath", "images", "card")
OUT = os.path.join(HERE, "..", "..", "webp2", "oath", "images", "suit")

# a card of each suit, and the badge's centre and radius on its 340 px picture
SUITS = {"arcane": "OATH-009-NF", "beast": "OATH-011", "discord": "OATH-012",
         "hearth": "OATH-013-NF", "nomad": "OATH-014", "order": "OATH-001"}
CX, CY, R = 49, 53, 31

os.makedirs(OUT, exist_ok=True)
for suit, card in SUITS.items():
    im = Image.open(os.path.join(CARDS, card + ".webp")).convert("RGBA")
    s = 4
    big = im.crop((CX - R, CY - R, CX + R, CY + R)).resize((2 * R * s, 2 * R * s), Image.LANCZOS)
    mask = Image.new("L", big.size, 0)
    ImageDraw.Draw(mask).ellipse((0, 0, big.width - 1, big.height - 1), fill=255)
    big.putalpha(mask)
    big.resize((128, 128), Image.LANCZOS).save(os.path.join(OUT, suit + ".webp"), "WEBP", quality=90, method=6)
