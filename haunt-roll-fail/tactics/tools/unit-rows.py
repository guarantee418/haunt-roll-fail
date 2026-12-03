#!/usr/bin/env python3
# Cuts each unit's row out of its Building Board (webp2/tactics/images/board/, made by tactics-art.py) into
# webp2/tactics/images/row/<unit>-<faction>.webp, shown when a unit is tapped, and the Willys Jeep's Transport icon into
# status/transport.webp, drawn on a vehicle that carries a passenger.
#
#   unit-rows.py <images dir>        (webp2/tactics/images)
#
# The rows are the boards' cream panels, found down the board: each run of lines that aren't dark (the gaps between rows are).

import sys, os
from PIL import Image

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from importlib import import_module
art = import_module('tactics-art')

def rows(img):
    w, h = img.size
    px = img.convert('L').load()
    light = [sum(px[x, y] for x in range(230, 830, 10)) / 60 > 90 for y in range(h)]
    out, y = [], 0
    while y < h:
        if light[y]:
            s = y
            while y < h and light[y]:
                y += 1
            if y - s > 150:
                out.append((s, y))
        y += 1
    return out

def main(d):
    os.makedirs(os.path.join(d, 'row'), exist_ok=True)
    for board, units in art.BOARDS.items():
        img = Image.open(os.path.join(d, 'board', board + '.webp')).convert('RGB')
        f = board.rsplit('-', 1)[0]
        rs = [r for r in rows(img) if r[0] > 160 and r[1] - r[0] < 330]
        assert len(rs) == len(units), (board, rs)
        for (unit, kind), (y0, y1) in zip(units, rs):
            row = img.crop((68, max(0, y0 - 4), 836, min(img.size[1], y1 + 4)))
            row.save(os.path.join(d, 'row', unit + '-' + f + '.webp'), 'WEBP', quality=88, method=6)
            print(board, unit, y0, y1)
    # the Transport icon: the brown bracket with a down arrow, in the Willys Jeep's row
    jeep = Image.open(os.path.join(d, 'board', 'us-1.webp')).convert('RGBA').crop((506, 793, 582, 869))
    # on a rounded cream tile with a dark edge, as a badge readable on the map
    from PIL import ImageDraw
    badge = Image.new('RGBA', (96, 96), (0, 0, 0, 0))
    ImageDraw.Draw(badge).rounded_rectangle((1, 1, 94, 94), radius=16, fill=(244, 238, 222, 255), outline=(30, 26, 22, 255), width=4)
    badge.alpha_composite(jeep.crop((4, 4, 72, 72)).resize((76, 76), Image.LANCZOS), (10, 10))
    badge.save(os.path.join(d, 'status', 'transport.webp'), 'WEBP', quality=90, method=6)

if __name__ == '__main__':
    main(sys.argv[1])
