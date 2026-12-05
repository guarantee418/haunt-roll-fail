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

# the Radical (a and b are the two sides of a card; ra01b, ra11b and ra18b are the objectives)
cut("Radical.jpg", 4, ["ra/ra%02d" % i + ("a" if i in (1, 11, 18) else "") for i in range(1, 23)])
cut("Radical Backs.jpg", 4, ["ra/ra%02db" % i if i in (1, 11, 18) else None for i in range(1, 23)])

# the Cadre tokens, Material, Fuel, Weapon, Relic and Psionic on the sheet's top row, as round tokens
ct = Image.open(os.path.join(assets, "Cadre Tokens.jpg")).convert("RGB")
for i, r in enumerate(["weapon", "fuel", "material", "psionic", "relic"]):
    tile = ct.crop((round(i * ct.width / 5), 0, round((i + 1) * ct.width / 5), round(ct.height * 0.34)))
    from PIL import ImageOps, ImageChops, ImageEnhance
    bg = Image.new("RGB", tile.size, (255, 255, 255))
    box = ImageChops.difference(tile, bg).convert("L").point(lambda v: 255 if v > 24 else 0).getbbox()
    tile = tile.crop(box)
    side = int((tile.width ** 2 + tile.height ** 2) ** 0.5) + 8
    sq = Image.new("RGBA", (side, side), (0, 0, 0, 0))
    disc = Image.new("L", (side, side), 0)
    from PIL import ImageDraw
    ImageDraw.Draw(disc).ellipse((0, 0, side - 1, side - 1), fill=255)
    face = Image.new("RGBA", (side, side), (250, 244, 228, 255))
    face.paste(tile, ((side - tile.width) // 2, (side - tile.height) // 2))
    sq.paste(face, (0, 0), disc)
    ImageDraw.Draw(sq).ellipse((1, 1, side - 2, side - 2), outline=(31, 92, 128, 255), width=5)
    sq = sq.resize((96, 96), Image.LANCZOS)
    path = os.path.join(out, "figure/cadre-%s.webp" % r)
    sq.save(path, "WEBP", quality=90)
    dark = ImageEnhance.Brightness(ImageOps.grayscale(sq.convert("RGB")).convert("RGB")).enhance(0.6).convert("RGBA")
    dark.putalpha(sq.getchannel("A"))
    dark.rotate(90).save(os.path.join(out, "figure/cadre-%s-damaged.webp" % r), "WEBP", quality=90)

# the Boss (bo01b and bo09b are the objectives)
cut("Boss.jpg", 3, ["bo/bo%02d" % i + ("a" if i in (1, 9) else "") for i in range(1, 11)])
cut("Boss Backs.jpg", 3, ["bo/bo%02db" % i if i in (1, 9) else None for i in range(1, 11)])

# the Spymaster (sp01b and sp09b are the objectives; sp10 repeats sp09b)
cut("Spymaster.jpg", 3, ["sp/sp%02d" % i + ("a" if i in (1, 9) else "") for i in range(1, 12)])
cut("Spymaster Backs.jpg", 3, ["sp/sp%02db" % i if i in (1, 9) else None for i in range(1, 12)])

# the Socialite (so01b and so11b are the objectives; so04 is the extra Event card; so13 is on the sheet three times)
cut("Socialite.jpg", 4, ["so/so%02d" % i + ("a" if i in (1, 11) else "") for i in range(1, 14)])
cut("Socialite Backs.jpg", 4, ["so/so%02db" % i if i in (1, 11) else None for i in range(1, 14)])

# the Herald (he01b is the objective; he13 is on the sheet twice)
cut("Herald.jpg", 3, ["he/he%02d" % i + ("a" if i == 1 else "") for i in range(1, 14)])
cut("Herald Backs.jpg", 3, ["he/he01b"])

# the Machine (ma01b is the objective); its four Machine action cards, numbered 8, go with the action cards
cut("Machine.jpg", 4, ["ma/ma01a", "ma/ma02", "ma/ma03", "action/construction-8", "action/administration-8", "action/aggression-8", "action/mobilization-8"])
cut("Machine Backs.jpg", 4, ["ma/ma01b"])
