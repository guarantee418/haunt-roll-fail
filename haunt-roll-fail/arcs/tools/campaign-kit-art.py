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

# Fate tweaks: the changed cards keep their ids, in fate-updated/, used only with the updated campaign cards
fronts = [
    "f01-01a", "f01-13", "f03-12a", "f03-19", "f05-04", "f07-01a", "f07-03",
    "f07-06", "f07-07", "f08-03", "f09-02", "f10-01a", "f10-12", "f12-08a",
    "f12-11", "f14-03", "f15-10", "f24-04",
]
backs = {"f01-01a": "f01-01b", "f03-12a": "f03-12b", "f07-01a": "f07-01b", "f10-01a": "f10-01b", "f12-08a": "f12-08b"}
cut("Small Fate Changes.jpg", 4, ["fate-updated/" + n for n in fronts])
cut("Small Fate Changes Backs.jpg", 4, [backs.get(n) and "fate-updated/" + backs[n] for n in fronts])

# the new Fates' Fate cards, 4 across
fc = Image.open(os.path.join(assets, "Fate Cards.jpg")).convert("RGB")
for i, n in enumerate(["fate-co", "fate-ra", "fate-so", "fate-sp", "fate-bo", "fate-he", "fate-ma"]):
    x, y = i % 4, i // 4
    save(fc.crop((round(x * fc.width / 4), round(y * fc.height / 3), round((x + 1) * fc.width / 4), round((y + 1) * fc.height / 3))), "fate/" + n + ".webp")

# the Councilor (a and b are the two sides of a card)
cut("Councilor.jpg", 4, ["co/" + n if n else None for n in [
    "co01a", "co02a", "co03", "co04", "co05", "co06", "co07a",
    "co08a", "co09", "co10", "co11", "co12", "co13", "co14",
    "co15", "co16", "co17a", "co18a", "co19a",
]])
cut("Councilor Backs.jpg", 4, ["co/" + n if n else None for n in [
    "co01b", "co02b", None, None, None, None, "co07b",
    "co08b", None, None, None, None, None, None,
    None, None, "co17b", "co18b", "co19b",
]])
