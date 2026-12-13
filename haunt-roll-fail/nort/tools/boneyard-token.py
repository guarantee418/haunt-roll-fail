#!/usr/bin/env python3
# The Eagle Clan's Boneyard token (Clan Fame upgrades, Boneyard): a skull on crossed bones in a dark round token, token/boneyard.webp
# usage: python3 nort/tools/boneyard-token.py   (from haunt-roll-fail/)

import math
from PIL import Image, ImageDraw, ImageFilter

S = 4
W = 200 * S

def bone(d, x0, y0, x1, y1, fill, ink):
    # a shaft with two knobs at each end
    a = math.atan2(y1 - y0, x1 - x0)
    nx, ny = -math.sin(a), math.cos(a)
    for o in (7, 0):
        w = 11 * S + o * S
        c = ink if o else fill
        d.line([x0 * S, y0 * S, x1 * S, y1 * S], fill=c, width=w)
        for (x, y) in ((x0, y0), (x1, y1)):
            for k in (-1, 1):
                r = 10 * S + o * S // 2
                cx, cy = x * S + k * nx * 8 * S, y * S + k * ny * 8 * S
                d.ellipse([cx - r, cy - r, cx + r, cy + r], fill=c)

def draw():
    im = Image.new("RGBA", (W, W), (0, 0, 0, 0))
    d = ImageDraw.Draw(im)
    ink = (34, 28, 24, 255)
    bonec = (236, 228, 206, 255)
    shade = (196, 184, 156, 255)

    # the token: a dark disc with a bronze rim
    d.ellipse([8 * S, 8 * S, 192 * S, 192 * S], fill=(150, 112, 52, 255))
    d.ellipse([16 * S, 16 * S, 184 * S, 184 * S], fill=(58, 46, 40, 255))

    # crossed bones
    bone(d, 48, 58, 152, 154, bonec, ink)
    bone(d, 152, 58, 48, 154, bonec, ink)

    # the skull
    o = 6 * S
    d.ellipse([60 * S - o, 40 * S - o, 140 * S + o, 118 * S + o], fill=ink)
    d.rounded_rectangle([76 * S - o, 100 * S - o, 124 * S + o, 138 * S + o], 10 * S, fill=ink)
    d.ellipse([60 * S, 40 * S, 140 * S, 118 * S], fill=bonec)
    d.rounded_rectangle([76 * S, 100 * S, 124 * S, 138 * S], 10 * S, fill=bonec)
    d.ellipse([64 * S, 44 * S, 128 * S, 100 * S], fill=(246, 240, 224, 255))
    # eyes, nose and teeth
    d.ellipse([72 * S, 76 * S, 96 * S, 102 * S], fill=ink)
    d.ellipse([104 * S, 76 * S, 128 * S, 102 * S], fill=ink)
    d.polygon([(100 * S, 104 * S), (93 * S, 118 * S), (107 * S, 118 * S)], fill=ink)
    for x in (86, 96, 106):
        d.line([(x + 4) * S, 124 * S, (x + 4) * S, 138 * S], fill=shade, width=3 * S)

    im = im.resize((200, 200), Image.LANCZOS)

    shadow = Image.new("RGBA", im.size, (0, 0, 0, 0))
    ImageDraw.Draw(shadow).ellipse([10, 14, 194, 198], fill=(0, 0, 0, 120))
    shadow = shadow.filter(ImageFilter.GaussianBlur(5))
    return Image.alpha_composite(shadow, im)

if __name__ == "__main__":
    draw().save("webp2/nort/images/token/boneyard.webp", "WEBP", lossless=True)
