#!/usr/bin/env python3
# The Capitalists and Anarchists deck's crafted effects on one sheet, for the Discord bot's /card (asked for on 2026-12-11, so a
# player can show every effect at once): each different crafted card of `Deck.capitalists` (root/cards.scala) once, in the art the
# site shows, grouped by suit, with how many copies the deck has. The ambushes, dominances and items are left out.
#
#   python3 -I root/tools/capitalists-sheet.py <fonts/luminari.woff> <webp2/root/images/card> <out.webp>

import io
import struct
import sys
import zlib
from PIL import Image, ImageDraw, ImageFont

woff, cards, out = sys.argv[1:4]

# (file under card/, copies), by suit as in Deck.capitalists
ROWS = [
    [("deck/armorers", 2), ("capitalists/ca-sappers", 2), ("capitalists/ca-brutal-tactics", 2), ("capitalists/ca-royal-claim", 1),
     ("capitalists/ca-stand-and-deliver", 2), ("capitalists/ca-tax-collector", 3), ("dusk/service-of-the-foxes", 1)],
    [("capitalists/ca-command-warren", 2), ("capitalists/ca-better-burrow-bank", 2), ("capitalists/ca-cobbler", 2), ("dusk/service-of-the-rabbits", 1),
     ("capitalists/ca-scouting-party", 2), ("capitalists/ca-codebreakers", 2), ("dusk/service-of-the-mice", 1)],
]

W, H = 400, 553          # each card, from 512x708
GAP, MARGIN, HEAD, LABEL = 24, 40, 170, 56
BG = (32, 28, 26)
GOLD = (232, 196, 120)
CREAM = (245, 236, 214)


def unwoff(path):
    # a WOFF 1 file to the TrueType it packs: the same tables, each zlib-compressed when smaller
    data = open(path, "rb").read()
    flavor, _, n = struct.unpack(">4xIIH", data[:14])
    entries = [struct.unpack(">4sIIII", data[44 + 20 * i: 64 + 20 * i]) for i in range(n)]
    tables = []
    for tag, off, clen, olen, chk in entries:
        raw = data[off:off + clen]
        tables.append((tag, zlib.decompress(raw) if clen < olen else raw, chk))
    p = 1
    while p * 2 <= n:
        p *= 2
    head = struct.pack(">IHHHH", flavor, n, p * 16, p.bit_length() - 1, n * 16 - p * 16)
    offset = 12 + 16 * n
    dirs, body = b"", b""
    for tag, t, chk in tables:
        dirs += struct.pack(">4sIII", tag, chk, offset + len(body), len(t))
        body += t + b"\0" * (-len(t) % 4)
    return io.BytesIO(head + dirs + body)


def font(size):
    return ImageFont.truetype(unwoff(woff), size)


cols = max(len(r) for r in ROWS)
sheet = Image.new("RGB", (2 * MARGIN + cols * W + (cols - 1) * GAP, HEAD + MARGIN + len(ROWS) * (H + LABEL) + (len(ROWS) - 1) * GAP), BG)
d = ImageDraw.Draw(sheet)

title = "Capitalists and Anarchists"
sub = "every crafted effect in the deck, with its number of copies"
tf, sf = font(76), font(36)
d.text((sheet.width // 2, 66), title, font=tf, fill=GOLD, anchor="mm")
d.text((sheet.width // 2, 130), sub, font=sf, fill=CREAM, anchor="mm")

bf = font(38)
for y, row in enumerate(ROWS):
    for x, (name, copies) in enumerate(row):
        card = Image.open(cards + "/" + name + ".webp").convert("RGBA").resize((W, H), Image.LANCZOS)
        px, py = MARGIN + x * (W + GAP), HEAD + y * (H + LABEL + GAP)
        sheet.paste(card, (px, py), card)
        # the copies, under the card
        d.text((px + W // 2, py + H + LABEL // 2 + 2), "1 copy" if copies == 1 else str(copies) + " copies", font=bf, fill=GOLD, anchor="mm")

sheet.save(out, "WEBP", quality=88, method=6)
print(out, sheet.size)
