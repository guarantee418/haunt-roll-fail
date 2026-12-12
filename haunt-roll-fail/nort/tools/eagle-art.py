# Makes the images of the Eagle Clan and the Dark Vaettir, prototype content of the published game that wasn't published
# (shared by the designers' side on Discord, 2026-12-12, for feedback; eagle.scala), from the pictures kept in eagle-sources/:
#
#   card/clan/eagle*.webp              the clan card, the two clan upgrades and the warchief card, at the other clan cards' width
#   expansion/board/eagle.webp         the clan board, at the other boards' size
#   clan/eagle.webp                    the emblem in its gold ring, cut from the board, as the clan picker's
#   token/unit/chief-eagle-<color>     Grif's head from the warchief card in a round frame of the player's color (no cut-out figure
#                                      of her exists, and the painted background can't be removed cleanly)
#   card/creature/dark-vaettir-<n>     the two creature cards (beige and brown lair)
#   token/creature/dark-vaettir-<n>    its token: the card's head in a beige or brown ring, like the other creature tokens
#
#   python3 eagle-art.py <webp2/nort/images>

import os
import sys
from PIL import Image, ImageDraw

out = sys.argv[1]
src = os.path.join(os.path.dirname(os.path.abspath(__file__)), "eagle-sources")

def load(n):
    return Image.open(os.path.join(src, n + ".webp")).convert("RGB")

def save(im, path, **kw):
    path = os.path.join(out, path)
    os.makedirs(os.path.dirname(path), exist_ok = True)
    im.save(path, quality = 90, method = 6, **kw)
    print(path, im.size)

def width(im, w):
    return im.resize((w, round(im.height * w / im.width)), Image.LANCZOS)

# The cards, 412 pixels wide like the other clan and creature cards
for n, f in [("eagle-clan-card", "eagle"), ("eagle-nomadic-tribe", "eagle-nomadic-tribe"), ("eagle-training-field", "eagle-training-field"), ("eagle-blood-eagle", "eagle-blood-eagle")]:
    save(width(load(n), 412), "card/clan/" + f + ".webp")

for k in (1, 2):
    save(width(load("dark-vaettir-%d" % k), 412), "card/creature/dark-vaettir-%d.webp" % k)

# The board, the size of the others (616x620)
board = load("eagle-board")
save(board.resize((616, 620), Image.LANCZOS), "expansion/board/eagle.webp")

def disc(im, cx, cy, r, size):
    # The circle of radius r around (cx, cy), scaled to size, transparent outside
    crop = im.crop((cx - r, cy - r, cx + r, cy + r)).resize((size * 4, size * 4), Image.LANCZOS).convert("RGBA")
    mask = Image.new("L", crop.size, 0)
    ImageDraw.Draw(mask).ellipse((0, 0, crop.width - 1, crop.height - 1), fill = 255)
    crop.putalpha(mask)
    return crop

def ringed(inner, size, band, color, edge, edgeWidth):
    # inner (4x size) inside a ring of color with a thin edge outside it, as the creature tokens and pawns are drawn
    big = size * 4
    im = Image.new("RGBA", (big, big), (0, 0, 0, 0))
    d = ImageDraw.Draw(im)
    d.ellipse((0, 0, big - 1, big - 1), fill = edge)
    e = edgeWidth * 4
    d.ellipse((e, e, big - 1 - e, big - 1 - e), fill = color)
    b = (edgeWidth + band) * 4
    pic = inner.resize((big - 2 * b, big - 2 * b), Image.LANCZOS)
    im.alpha_composite(pic, (b, b))
    return im.resize((size, size), Image.LANCZOS)

# The emblem: the board's gold ring and what is inside it, 160 pixels
save(disc(board, 199, 450, 172, 160).resize((160, 160), Image.LANCZOS), "clan/eagle.webp")

# Grif: her head from the warchief card, in each player's color (the unit figures' middle colors, as warchief-pawns.py)
colors = {
    "blue": (79, 120, 188),
    "red": (234, 65, 13),
    "yellow": (255, 255, 0),
    "purple": (165, 108, 166),
    "green": (79, 159, 59),
    "orange": (255, 138, 20),
}
card = load("eagle-blood-eagle")
head = disc(card, 222, 338, 108, 512)
for c, rgb in colors.items():
    token = ringed(head, 400, 22, rgb + (255,), (255, 255, 255, 255), 7)
    canvas = Image.new("RGBA", (512, 512), (0, 0, 0, 0))
    canvas.alpha_composite(token, (56, 56))
    save(canvas, "token/unit/chief-eagle-%s.webp" % c)

# The Dark Vaettir's tokens: the head on the card, in the beige or brown ring of its lair (the Fallen Valkyrie's colors)
rings = { 1: (223, 190, 140, 255), 2: (140, 92, 51, 255) }
for k in (1, 2):
    face = disc(load("dark-vaettir-%d" % k), 350, 470, 150, 256)
    save(ringed(face, 256, 7, rings[k], (21, 19, 18, 255), 2), "token/creature/dark-vaettir-%d.webp" % k)
