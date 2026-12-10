#!/usr/bin/env python3
# Cuts the rulebook's "Full Round - Step by Step" (the three phases' steps, printed on its back cover, page 36) into
# webp2/tactics/images/reference/round-steps.webp, shown when the map's name in the game info box is tapped (2026-12-10).
#
#   round-steps.py <coh-rulebook.pdf> <webp2/tactics/images>
#
# The rulebook is the PDF in the Tabletop Simulator mod 2314664989 (see tools/rulebook-index.py). The page number badge
# under the Damage Phase is painted over with the page's paper color.

import sys, os, subprocess, tempfile
from PIL import Image, ImageDraw

pdf, out = sys.argv[1], sys.argv[2]
with tempfile.TemporaryDirectory() as d:
    subprocess.run(['pdftoppm', '-f', '36', '-l', '36', '-r', '200', '-png', pdf, os.path.join(d, 'p')], check=True)
    page = Image.open(os.path.join(d, [f for f in os.listdir(d) if f.endswith('.png')][0])).convert('RGB')
paper = page.getpixel((1300, 2080))
img = page.crop((60, 1490, 2150, 2100))
ImageDraw.Draw(img).rectangle((930, 535, 1170, 610), fill=paper)
img = img.resize((1400, round(img.size[1] * 1400 / img.size[0])), Image.LANCZOS)
os.makedirs(os.path.join(out, 'reference'), exist_ok=True)
img.save(os.path.join(out, 'reference', 'round-steps.webp'), 'WEBP', quality=88, method=6)
