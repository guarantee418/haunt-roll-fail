#!/usr/bin/env python3
"""Cuts the Uncharted Horizons victory condition cards from the designer's print file.

The file is "Northgard UH cards 65x100 FACE EN.pdf" (addidinu, Discord, 2026-12-13; kept out of this
repository): pages 16 to 36 are the 21 Wealth and Map Control cards, each with its bleed and crop marks.
The cards keep the site's ids (the names on them changed: Spreading is Diaspora, and so on, `VictoryCard`
in nort/horizons.scala) and the size of the images they replace.

    python3 victory-cards.py <the pdf> <webp2/nort/images/card/victory>
"""

import subprocess, sys, tempfile, os
from PIL import Image

PAGES = {
    16: "production", 17: "prosperity", 18: "knowledge", 19: "hunting", 20: "conquest", 21: "architecture",
    22: "exploration", 23: "valhalla", 24: "building-ownership", 25: "population", 26: "development",
    27: "refinement", 28: "trading", 29: "large-territories", 30: "vast-territory", 31: "many-territories",
    32: "spreading", 33: "large-buildings", 34: "creature-territories", 35: "mountains", 36: "two-larger-territories",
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
