#!/usr/bin/env python3
# Cuts the Blighted Reach "New Campaign" kit's art (updated core cards, Fate tweaks,
# the seven new Fates), from its Tabletop Simulator sheets, into webp2/arcs/images.
#
#   campaign-kit-art.py <TTS Assets dir> <webp2/arcs/images>
#
# The sheets are 7 cards across, 744x1039 each; their names are the files in the
# kit's "TTS Assets" folder.
import sys, os
from PIL import Image

assets, out = sys.argv[1:3]

def save(img, path):
    path = os.path.join(out, path)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    img.save(path, "WEBP", quality=88)

def cut(sheet, rows, names):
    im = Image.open(os.path.join(assets, sheet)).convert("RGB")
    cw, ch = im.width / 7, im.height / rows
    for i, n in enumerate(names):
        if n:
            x, y = i % 7, i // 7
            save(im.crop((round(x * cw), round(y * ch), round((x + 1) * cw), round((y + 1) * ch))), n + ".webp")

# updated core cards: the Vox, the Council's Decided side, the edicts and the titles
cut("Core Card Changes.jpg", 4, [
    "court/ucc01", "court/ucc02", "court/ucc03", "court/ucc04", "court/ucc05", None, None,
    None, "empire/uaid01b", "empire/uaid00", "empire/uaid04", "empire/uaid03", "empire/uaid05", "empire/title-senior",
    "empire/title-regent", "empire/title-outlaw",
])
cut("Core Card Changes Backs.jpg", 4, [
    None, None, None, None, None, None, None,
    None, "empire/uaid01a", None, None, None, None, None,
    "empire/title-probate", None,
])
