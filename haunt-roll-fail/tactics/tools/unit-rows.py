#!/usr/bin/env python3
# Cuts each unit's row out of its Building Board (webp2/tactics/images/board/, made by tactics-art.py) into
# webp2/tactics/images/row/<unit>-<faction>.webp, shown when a unit is tapped, and the Willys Jeep's Transport icon into
# status/transport.webp, drawn on a vehicle that carries a passenger, and the boards' symbols into glyph/<name>.webp for the
# legend under a unit's row (rowLegend in tactics/ui.scala; 2026-12-03, asked for as a "hieroglyphic translator").
#
#   unit-rows.py <images dir>        (webp2/tactics/images; needs Pillow, numpy and opencv-python-headless)
#
# The rows are the boards' cream panels, found down the board: each run of lines that aren't dark (the gaps between rows are).

import sys, os
from PIL import Image

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from importlib import import_module
art = import_module('tactics-art')

# the units built from another unit's row, cut from it: (board, box on the 900x1100 board). The OKW Flak Gun is the
# "Construct Flak Gun" part of the Sturmpioneers' upgrade strip (2026-12-14: tapping one showed the whole OKW HQ board)
PARTS = {'flak-okw': ('okw-1', (463, 303, 836, 428))}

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

# each symbol of the Building Boards: (board, box on the 900x1100 board)
GLYPHS = {
    'heart-g': ('us-1', (255, 210, 335, 292)),
    'heart-y': ('us-1', (255, 792, 335, 872)),
    'heart-r': ('okw-2', (255, 713, 335, 795)),
    'heart-p': ('british-2', (253, 500, 330, 580)),
    'range': ('us-1', (366, 215, 432, 284)),
    'range-min': ('us-1', (330, 515, 372, 557)),
    'atk-ai': ('us-1', (545, 210, 595, 288)),
    'atk-ap': ('okw-2', (536, 220, 644, 280)),
    'atk-he-indirect': ('us-1', (500, 488, 595, 572)),
    'atk-he': ('wehrmacht-3', (473, 779, 569, 860)),
    'atk-flame': ('british-1', (510, 893, 559, 948)),
    'turreted': ('wehrmacht-3', (502, 200, 640, 288)),
    'fixed': ('wehrmacht-3', (530, 497, 585, 567)),
    'wrench': ('us-1', (628, 210, 702, 290)),
    'capture': ('british-1', (513, 794, 576, 860)),
    'speed': ('us-1', (656, 795, 726, 864)),
    'reinforce': ('us-1', (403, 910, 479, 986)),
    'veteran': ('us-1', (326, 910, 396, 986)),
    'sight': ('british-2', (643, 912, 703, 972)),
    'sight-range': ('british-1', (704, 330, 768, 400)),
    'spots-camo': ('soviet-2', (477, 898, 550, 968)),
    'camouflage': ('british-2', (651, 623, 715, 693)),
    'defense': ('okw-2', (650, 836, 718, 904)),
    'health-up': ('okw-2', (338, 836, 422, 912)),
    'splash': ('okw-2', (596, 586, 664, 656)),
    'range-up': ('wehrmacht-3', (660, 909, 725, 976)),
    'pinned': ('british-1', (513, 498, 581, 565)),
    'slow': ('wehrmacht-3', (660, 792, 726, 862)),
    'no-bldg': ('us-1', (593, 476, 662, 584)),
    'no-trans': ('us-1', (663, 476, 732, 584)),
    'cost-mp': ('us-1', (733, 200, 830, 300)),
    'cost-fuel': ('us-1', (733, 866, 830, 966)),
    'xp': ('us-1', (238, 298, 327, 410)),
    'mun': ('us-1', (563, 318, 647, 402)),
    'nofire': ('us-1', (163, 612, 220, 670)),
    'antiair': ('us-1', (76, 910, 132, 965))
}
# symbols whose printed number is taken out (the heart's health, the price circles), so the legend shows the bare symbol: the white
# pixels in the ellipse (centre and radii as fractions of the box) are inpainted from around them (OpenCV)
BLANK = {
    'heart-g': (.5, .45, .26, .3), 'heart-y': (.47, .45, .26, .3), 'heart-r': (.5, .45, .26, .3), 'heart-p': (.5, .45, .26, .3),
    'cost-mp': (.5, .5, .3, .34), 'cost-fuel': (.5, .5, .3, .34), 'mun': (.52, .5, .25, .3), 'xp': (.5, .62, .2, .2),
}
# the price symbols are also written with each number, as printed (cost-mp-2, xp-1, ...): (centre as fractions, height, up to)
NUMBERED = {**{h: (.5, .43, .5, 12) for h in ('heart-g', 'heart-y', 'heart-r', 'heart-p')}, 'cost-mp': (.5, .52, .55, 8), 'cost-fuel': (.5, .52, .55, 8), 'mun': (.5, .52, .55, 6), 'xp': (.5, .63, .36, 6)}
FONT = '/usr/share/fonts/opentype/inter/InterDisplay-Bold.otf'

def unnumber(im, cx, cy, rx, ry):
    import numpy as np, cv2
    a = np.array(im)
    h, w = a.shape[:2]
    yy, xx = np.mgrid[0:h, 0:w]
    inside = ((xx - cx * w) / (rx * w)) ** 2 + ((yy - cy * h) / (ry * h)) ** 2 <= 1
    white = (a.min(axis=2) > 170) & (a.max(axis=2) - a.min(axis=2) < 60)
    mask = (inside & white).astype(np.uint8) * 255
    mask = cv2.dilate(mask, np.ones((3, 3), np.uint8), iterations=2)
    return Image.fromarray(cv2.inpaint(a, mask, 4, cv2.INPAINT_TELEA))

TRIM = {'heart-y': (0, 0, 73, 80), 'health-up': (7, 0, 84, 76)}

def glyphs(d):
    from PIL import ImageDraw
    os.makedirs(os.path.join(d, 'glyph'), exist_ok=True)
    for n, (b, box) in GLYPHS.items():
        im = Image.open(os.path.join(d, 'board', b + '.webp')).convert('RGB').crop(box)
        if n in TRIM:
            im = im.crop(TRIM[n])
        if n in BLANK:
            im = unnumber(im, *BLANK[n])
        im.save(os.path.join(d, 'glyph', n + '.webp'), 'WEBP', quality=90, method=6)
        if n in NUMBERED:
            from PIL import ImageFont
            cx, cy, fh, top = NUMBERED[n]
            for k in range(1, top + 1):
                v = im.copy().resize((im.size[0] * 2, im.size[1] * 2), Image.LANCZOS)
                w, h = v.size
                font = ImageFont.truetype(FONT, int(fh * h * (.8 if k > 9 else 1)))
                ImageDraw.Draw(v).text((cx * w, cy * h), str(k), font=font, anchor='mm', fill='white', stroke_width=max(2, int(h * .03)), stroke_fill=(20, 16, 12))
                v.resize(im.size, Image.LANCZOS).save(os.path.join(d, 'glyph', n + '-' + str(k) + '.webp'), 'WEBP', quality=90, method=6)

# THE ICONS used across the game (the log, menus, panels, the map's markers) and by the Discord bot (tools/lfg-emoji.py), asked for on
# 2026-12-03 ("use those official icons whenever and wherever you can"): each board symbol trimmed of its cream margin and set on a
# rounded cream tile with a dark edge, like the Transport badge, so it reads on the dark pages and the map alike; the bare hearts and
# medal (numbers taken out), and one High Explosive blast (the boards print them in twos)
ICONS = ['atk-ai', 'atk-ap', 'atk-flame', 'atk-he-indirect', 'pinned', 'slow', 'nofire', 'splash', 'camouflage', 'spots-camo', 'defense', 'wrench',
    'capture', 'speed', 'reinforce', 'veteran', 'sight', 'sight-range', 'range', 'range-up', 'health-up', 'antiair', 'no-bldg', 'no-trans', 'xp',
    'heart-g', 'heart-y', 'heart-r', 'heart-p', 'turreted', 'fixed']
EXTRA = {'atk-he': ('wehrmacht-3', (473, 802, 530, 858))}

def badge(im):
    from PIL import ImageDraw
    a = im.convert('RGB')
    w, h = a.size
    px = a.load()
    bg = (244, 238, 222)
    # the symbol's box: what differs from the board's cream around it
    xs, ys = [], []
    for y in range(h):
        for x in range(w):
            c = px[x, y]
            if sum(abs(c[i] - bg[i]) for i in range(3)) > 75:
                xs.append(x); ys.append(y)
    if xs:
        a = a.crop((max(0, min(xs) - 1), max(0, min(ys) - 1), min(w, max(xs) + 2), min(h, max(ys) + 2)))
    out = Image.new('RGBA', (96, 96), (0, 0, 0, 0))
    ImageDraw.Draw(out).rounded_rectangle((1, 1, 94, 94), radius=16, fill=bg + (255,), outline=(30, 26, 22, 255), width=4)
    w, h = a.size
    k = 74 / max(w, h)
    a = a.resize((max(1, int(w * k)), max(1, int(h * k))), Image.LANCZOS)
    out.paste(a, ((96 - a.size[0]) // 2, (96 - a.size[1]) // 2))
    return out

def icons(d):
    os.makedirs(os.path.join(d, 'icon'), exist_ok=True)
    for n in ICONS:
        badge(Image.open(os.path.join(d, 'glyph', n + '.webp'))).save(os.path.join(d, 'icon', n.replace('atk-', '') + '.webp'), 'WEBP', quality=90, method=6)
    for n, (b, box) in EXTRA.items():
        badge(Image.open(os.path.join(d, 'board', b + '.webp')).crop(box)).save(os.path.join(d, 'icon', n.replace('atk-', '') + '.webp'), 'WEBP', quality=90, method=6)

# the bare hearts on transparent, for the units' labels on the map (statImage in tactics/ui.scala): the board's cream and the grey letter
# (both unsaturated) made transparent, the heart's saturated colour kept
def hearts(d):
    import colorsys
    for n in ('heart-g', 'heart-y', 'heart-r', 'heart-p'):
        im = Image.open(os.path.join(d, 'glyph', n + '.webp')).convert('RGBA')
        px = im.load()
        w, h = im.size
        for y in range(h):
            for x in range(w):
                r, g, b, a = px[x, y]
                _, l, sat = colorsys.rgb_to_hls(r / 255, g / 255, b / 255)
                k = max(0.0, min(1.0, (sat - 0.25) / 0.2)) if l < 0.85 else 0.0
                px[x, y] = (r, g, b, int(255 * k))
        b = im.getchannel('A').point(lambda v: 255 if v > 40 else 0).getbbox()
        im.crop(b).save(os.path.join(d, 'icon', n + '-bare.webp'), 'WEBP', quality=92, method=6)

def main(d):
    glyphs(d)
    icons(d)
    hearts(d)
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
    for n, (b, box) in PARTS.items():
        Image.open(os.path.join(d, 'board', b + '.webp')).convert('RGB').crop(box).save(os.path.join(d, 'row', n + '.webp'), 'WEBP', quality=88, method=6)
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
