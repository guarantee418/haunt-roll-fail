#!/usr/bin/env python3
# Draws the Doctrine markers the ambitions show in Lost Vaults games (and the Believer's Ideals in the campaign),
# token/doctrine-zeal.webp and token/doctrine-wisdom.webp: a hexagon the shape and size of an ambition marker (its
# own outline, ambition/ambition-values-5-3.webp), in the suit's colour with a white line inside its edge and
# the initial of ZEAL or WISDOM cut from the Doctrine card's own lettering (fated/fl08.webp, its Wisdom side upside
# down at the bottom), whitened. The kit's token sheet isn't in the repository, so its own markers can't be cut.
#
#   doctrine-markers.py <webp2/arcs/images>
import sys, os
from PIL import Image, ImageDraw, ImageOps

images = sys.argv[1]
card = Image.open(os.path.join(images, "fated/fl08.webp")).convert("L")

S = 4  # drawn at 4x, then reduced
hexa = Image.open(os.path.join(images, "ambition/ambition-values-5-3.webp")).convert("RGBA").split()[3]
W, H = hexa.size  # 111 x 125, pointy top

def letter(box, flip):
    im = card.rotate(180) if flip else card
    g = im.crop(box)
    g = g.crop(ImageOps.invert(g).point(lambda v: 255 if v > 60 else 0).getbbox())
    # ink (red or blue, about 80 to 90 grey) fully opaque, the white card clear: the letter's mask
    return g.point(lambda v: max(0, min(255, (235 - v) * 255 // 130)))

def shape(inset):
    # the marker's outline shrunk about its centre by inset pixels (of the final size) on the sides
    w = (W - 2 * inset) * S
    h = round((H - 2 * inset * H / W) * S)
    m = Image.new("L", (W * S, H * S), 0)
    m.paste(hexa.resize((w, h), Image.LANCZOS), ((W * S - w) // 2, (H * S - h) // 2))
    return m

def token(name, colour, box, flip):
    img = Image.new("RGBA", (W * S, H * S), (0, 0, 0, 0))
    img.paste(Image.new("RGBA", img.size, colour), (0, 0), shape(0))
    img.paste(Image.new("RGBA", img.size, (255, 255, 255, 255)), (0, 0), shape(6))
    img.paste(Image.new("RGBA", img.size, colour), (0, 0), shape(9))
    m = letter(box, flip)
    h = 58 * S
    m = m.resize((round(m.width * h / m.height), h), Image.LANCZOS)
    white = Image.new("RGBA", m.size, (255, 255, 255, 255))
    img.paste(white, ((W * S - m.width) // 2, (H * S - h) // 2), m)
    img = img.resize((W, H), Image.LANCZOS)
    img.save(os.path.join(images, "token", "doctrine-" + name + ".webp"), "WEBP", lossless=True)

# the Z of ZEAL at the top, the W of WISDOM at the bottom (upside down on the card)
token("zeal", (194, 36, 43, 255), (246, 35, 307, 120), False)
token("wisdom", (61, 67, 138, 255), (146, 35, 245, 125), True)
