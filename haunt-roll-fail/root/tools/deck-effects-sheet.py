#!/usr/bin/env python3
# A Root deck's crafted effects on one sheet, for the Discord bot's /card (asked for on 2026-12-11 for Capitalists and Anarchists, so
# a player can show every effect at once, and on 2026-12-12 for Exiles and Partisans, Squires and Disciples and Dawn and Dusk): each
# different crafted card of the deck (root/cards.scala) once, in the art the site shows, a row per suit, with how many copies the deck
# has. The ambushes, dominances and items are left out. Dawn and Dusk's Fowl Play is in new games (DuskDeckFixes).
#
#   python3 -I root/tools/deck-effects-sheet.py <fonts/luminari.woff> <webp2/root/images/card> <capitalists|exiles|squires|dusk> [out.webp]

import io
import struct
import sys
import zlib
from PIL import Image, ImageDraw, ImageFont

woff, cards, deck = sys.argv[1:4]

def row(folder, spec):
    return [(folder + "/" + n, int(c)) for n, c in (x.split(":") for x in spec.split())]


# deck: (title, subtitle, rows of (file under card/, copies)), each row a suit, as in root/cards.scala
DECKS = {
    "capitalists": ("Capitalists and Anarchists", "every crafted effect in the deck, with its number of copies", [
        [("deck/armorers", 2), ("capitalists/ca-sappers", 2), ("capitalists/ca-brutal-tactics", 2), ("capitalists/ca-royal-claim", 1),
         ("capitalists/ca-stand-and-deliver", 2), ("capitalists/ca-tax-collector", 3), ("dusk/service-of-the-foxes", 1)],
        [("capitalists/ca-command-warren", 2), ("capitalists/ca-better-burrow-bank", 2), ("capitalists/ca-cobbler", 2), ("dusk/service-of-the-rabbits", 1),
         ("capitalists/ca-scouting-party", 2), ("capitalists/ca-codebreakers", 2), ("dusk/service-of-the-mice", 1)],
    ], "capitalists/ca-effects-sheet"),
    "exiles": ("Exiles and Partisans", "every crafted effect in the deck, with its number of copies", [
        row("deck", "saboteurs:3 soup-kitchens:1 boat-builders:1 corvid-planners:1 eyrie-emigre:1"),
        row("deck", "fox-partisans:1 propaganda-bureau:1 false-orders:2 informants:2"),
        row("deck", "rabbit-partisans:1 tunnels:2 charm-offensive:1 swap-meet:2 coffin-makers:1"),
        row("deck", "mouse-partisans:1 league-of-adventurous-mice:2 murine-broker:1 master-engravers:1"),
    ], "deck/ep-effects-sheet"),
    "squires": ("Squires and Disciples", "every crafted effect in the deck, with its number of copies", [
        row("deck", "sky-couriers:2 spy-network:1 silver-tongue:1 shadow-council:1 feather-rufflers:2"),
        row("deck", "fox-squires:1 bold-leadership:1 supply-train:1 tactician:1 apprentice:1 friend-of-the-foxes:1"),
        row("deck", "rabbit-squires:1 lookouts:1 hidden-warrens:1 the-faithful:1 riversteads:1 standard-bearer:1 friend-of-the-rabbits:1"),
        row("deck", "mouse-squires:1 raiding-party:1 mice-in-a-bush:1 brazen-demagogue:1 friend-of-the-mice:1"),
    ], "deck/sd-effects-sheet"),
    "dusk": ("Dawn and Dusk", "every crafted effect in the deck, with its number of copies", [
        row("dusk", "sly-dog:1 high-noon:1 tricky-claws:1 off-trail:2 fox-guard:1 service-of-the-foxes:1"),
        row("dusk", "tricky-ears:1 merchants:2 military-supplies:2 adventurers:1 rabbit-guard:1 dusk-awakening:1 service-of-the-rabbits:1"),
        row("dusk", "public-relations:2 mouse-guard:1 tricky-tails:1 old-friend:1 breaking-dawn:1 service-of-the-mice:1"),
        row("dusk", "spoil:3 night-terrors:2 forest-vigil:1 hoarders:1 fowl-play:1"),
    ], "dusk/dd-effects-sheet"),
}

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


title, sub, ROWS, name = DECKS[deck]
out = sys.argv[4] if len(sys.argv) > 4 else cards + "/" + name + ".webp"
cols = max(len(r) for r in ROWS)
sheet = Image.new("RGB", (2 * MARGIN + cols * W + (cols - 1) * GAP, HEAD + MARGIN + len(ROWS) * (H + LABEL) + (len(ROWS) - 1) * GAP), BG)
d = ImageDraw.Draw(sheet)

tf, sf = font(76), font(36)
d.text((sheet.width // 2, 66), title, font=tf, fill=GOLD, anchor="mm")
d.text((sheet.width // 2, 130), sub, font=sf, fill=CREAM, anchor="mm")

bf = font(38)
for y, row in enumerate(ROWS):
    for x, (file, copies) in enumerate(row):
        card = Image.open(cards + "/" + file + ".webp").convert("RGBA").resize((W, H), Image.LANCZOS)
        px, py = MARGIN + (cols - len(row)) * (W + GAP) // 2 + x * (W + GAP), HEAD + y * (H + LABEL + GAP)
        sheet.paste(card, (px, py), card)
        # the copies, under the card
        d.text((px + W // 2, py + H + LABEL // 2 + 2), "1 copy" if copies == 1 else str(copies) + " copies", font=bf, fill=GOLD, anchor="mm")

sheet.save(out, "WEBP", quality=88, method=6)
print(out, sheet.size)
