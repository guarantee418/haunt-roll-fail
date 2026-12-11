#!/usr/bin/env python3
"""Cuts each leader's and fate's portrait out of its card (webp2/arcs/images/leader/, fate/) as a round picture for
My Online Games, where a player's leader or fate stands for them in a ring of their color (Meta.overview in
arcs/meta.scala, the ring drawn by the page, .hrf-ring-* in index.html): webp2/arcs/images/overview/overview-<id>.webp,
96 px, transparent outside the circle. Usage: overview-portraits.py [sheet.png] (a contact sheet to check the crops)."""
import glob, os, sys
from PIL import Image, ImageDraw

HERE = os.path.dirname(os.path.abspath(__file__))
IMAGES = os.path.join(HERE, "..", "..", "webp2", "arcs", "images")
OUT = os.path.join(IMAGES, "overview")

# centre and half the side of the square cut from the 827 x 1417 card; the cards not listed use DEFAULT
DEFAULT = (413, 425, 275)
CUTS = {
    "leader13": (400, 400, 280),
    "leader06": (430, 380, 270),
    "leader15": (420, 420, 280),
    "leader12": (380, 400, 280),
    "fate01": (370, 440, 280),
    "fate07": (390, 420, 290),
    "fate08": (420, 440, 290),
    "fate06": (350, 420, 280),
}

# the New Campaign kit's prototype fates with no art yet (their cards show only the starry sky): left out, so the page
# shows the player's pawn for them (Meta.overviewPortraits in arcs/meta.scala lists the cards that have one)
NO_ART = {"fate-bo", "fate-he", "fate-ma", "fate-ra", "fate-so", "fate-sp"}

cards = sorted(glob.glob(os.path.join(IMAGES, "leader", "leader*.webp"))) + sorted([p for p in glob.glob(os.path.join(IMAGES, "fate", "fate*.webp")) if os.path.basename(p) != "fate-updated.webp"])
os.makedirs(OUT, exist_ok=True)
done = []
for path in cards:
    name = os.path.basename(path)[:-5]
    if name in NO_ART:
        continue
    im = Image.open(path).convert("RGBA")
    sx, sy = im.size[0] / 827, im.size[1] / 1417
    cx, cy, r = CUTS.get(name, DEFAULT)
    s = 384
    big = im.crop((int((cx - r) * sx), int((cy - r) * sy), int((cx + r) * sx), int((cy + r) * sy))).resize((s, s), Image.LANCZOS)
    out = Image.new("RGBA", (s, s), (0, 0, 0, 0))
    mask = Image.new("L", (s, s), 0)
    ImageDraw.Draw(mask).ellipse((0, 0, s - 1, s - 1), fill=255)
    out.paste(big, (0, 0), mask)
    small = out.resize((96, 96), Image.LANCZOS)
    small.save(os.path.join(OUT, "overview-" + name + ".webp"), "WEBP", quality=88, method=6)
    done.append((name, small))

if len(sys.argv) > 1:
    W = 10
    sheet = Image.new("RGB", (W * 110, ((len(done) + W - 1) // W) * 120), (40, 40, 40))
    for i, (name, small) in enumerate(done):
        x, y = (i % W) * 110 + 7, (i // W) * 120 + 2
        sheet.paste(small, (x, y), small)
        ImageDraw.Draw(sheet).text((x, y + 100), name, fill="white")
    sheet.save(sys.argv[1])
print(len(done), "portraits")
