#!/usr/bin/env python3
"""Cuts the New Blood clan cards (and the second edition's Stag, Bear and Snake cards) from the designer's print file.

The file is "Northgard New Blood cards FACE EN.pdf" (addidinu, sent by the owner on 2026-12-13; kept out of this
repository): 31 pages, one card each, 65 x 100 mm with its bleed and crop marks. The cards keep the site's ids where
the picture replaces one with the same text (CardVersions.printedNewBlood and secondEdition in nort/editions.scala),
and get new ones where the text or the name differs (CardVersions.printFile), so older games keep their pictures.

    python3 newblood-cards.py <the pdf> <webp2/nort/images/card/clan>
"""

import subprocess, sys, tempfile, os
from PIL import Image

PAGES = {
    1: "dragon-print", 2: "dragon-enslavement", 3: "dragon-reluctant-forces", 4: "dragon-surtrs-wrath",
    5: "kraken-print", 6: "kraken-endless-tide-print", 7: "kraken-knowledge-from-beyond-print", 8: "kraken-karas-devotion-print",
    9: "lynx-print", 10: "lynx-nimble-paws-print", 11: "lynx-caring-siblings", 12: "lynx-mielikkis-wisdom",
    13: "ox-print", 14: "ox-city-builder-print", 15: "ox-ancient-battlegrounds", 16: "ox-torfins-ferocity",
    17: "squirrel-print", 18: "squirrel-cooking-mastery-print", 19: "squirrel-economics-print", 20: "squirrel-andhrimnirs-grit",
    21: "horse-print", 22: "horse-craftsmen-print", 23: "horse-quality-of-life-print", 24: "horse-eitria-and-broks-precision-print",
    25: "rat-print", 26: "rat-proliferation-print", 27: "rat-overwork-print", 28: "rat-eirs-bloodthirst",
    29: "stag-2e", 30: "bear-protector-of-the-land-2e", 31: "snake-rapacious-exploitation-2e",
}

SIZE = (412, 635)        # the images they replace, 65 x 100 mm
CARD_MM = (65.0, 100.0)
DPI = 400

pdf, out = sys.argv[1], sys.argv[2]
with tempfile.TemporaryDirectory() as tmp:
    for page, name in PAGES.items():
        base = os.path.join(tmp, "p")
        subprocess.run(["pdftoppm", "-r", str(DPI), "-f", str(page), "-l", str(page), "-singlefile", "-png", pdf, base], check=True)
        im = Image.open(base + ".png").convert("RGB")
        w, h = im.size
        cw, ch = (round(mm / 25.4 * DPI) for mm in CARD_MM)
        x, y = (w - cw) // 2, (h - ch) // 2
        card = im.crop((x, y, x + cw, y + ch)).resize(SIZE, Image.LANCZOS)
        card.save(os.path.join(out, name + ".webp"), quality=90, method=6)
        print(page, name)
