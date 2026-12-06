#!/usr/bin/env python3
# Cuts the Arcs "Lost Vaults and Fated Leaders" (Beyond the Reach kit three) and
# "Fifth Player" print-and-play art, from the Tabletop Simulator sheets of the
# backer kits, into webp2/arcs/images.
#
#   lvfl-art.py <sheets dir> <TTS JPGs dir> <webp2/arcs/images>
#
# <sheets dir> holds the kit three TTS deck sheets by deck id (514 politics,
# 515 features, 516 artifacts, 517 court, 518 leaders, 520 fated leader cards,
# 521 tokens, and their backs 5xxb.jpg); <TTS JPGs dir> is the fifth player
# kit's folder ("5 Player Setup Cards.jpg", "Mandate Cards.jpg", ...).
import sys, os
from PIL import Image

sheets, fifth, out = sys.argv[1:4]

def save(img, path, w=None):
    path = os.path.join(out, path)
    os.makedirs(os.path.dirname(path), exist_ok=True)
    if w and img.width != w:
        img = img.resize((w, round(img.height * w / img.width)), Image.LANCZOS)
    img.save(path, "WEBP", quality=88)

def cut(sheet, cols, rows, names, w=None):
    im = Image.open(sheet).convert("RGB")
    cw, ch = im.width / cols, im.height / rows
    for i, n in enumerate(names):
        if n is None:
            continue
        x, y = i % cols, i // cols
        save(im.crop((round(x * cw), round(y * ch), round((x + 1) * cw), round((y + 1) * ch))), n, w)

S = lambda n: os.path.join(sheets, n)
F = lambda n: os.path.join(fifth, n)

# Court deck: 25 guild cards, 6 vox cards
cut(S("517.jpg"), 7, 7, ["court/lv%02d.webp" % i for i in range(1, 32)], 744)
save(Image.open(S("517b.jpg")).convert("RGB"), "court/lv-back.webp", 744)

# Leaders 17 to 26
cut(S("518.jpg"), 4, 4, ["leader/leader%02d.webp" % i for i in range(17, 27)], 827)

# Artifacts 1 to 11, and their back
cut(S("516.jpg"), 7, 2, ["artifact/artifact%02d.webp" % i for i in range(1, 12)], 744)
save(Image.open(S("516b.jpg")).convert("RGB"), "artifact/artifact-back.webp", 744)

# Fated Leader support cards
cut(S("520.jpg"), 7, 4, ["fated/fl%02d.webp" % i for i in range(1, 17)], 744)

# Reach Politics and Reach Features
cut(S("514.jpg"), 7, 2, ["reach/politics%02d.webp" % i for i in range(1, 7)], 827)
cut(S("515.jpg"), 7, 2, ["reach/feature%02d.webp" % i for i in range(1, 5)], 827)

# Tokens: Current, Void x5, Psionic Storm, Vault x6
cut(S("521.jpg"), 5, 5, ["token/current.webp", "token/void.webp", None, None, None, None, "token/psionic-storm.webp", "token/vault.webp"], 200)

# Fifth player
# the setup cards, turned to lie like the others
cut(F("5 Player Setup Cards.jpg"), 3, 2, ["setup/tmp-5p-%02d.webp" % i for i in range(1, 6)], 744)
for i in range(1, 6):
    t = os.path.join(out, "setup/tmp-5p-%02d.webp" % i)
    save(Image.open(t).rotate(90, expand=True), "setup/setup-5p-%02d.webp" % i)
    os.remove(t)

# Mandate cards, in the kit's order: yellow, red, blue, white, pink
cut(F("Mandate Cards.jpg"), 3, 2, ["action/mandate-%s.webp" % c for c in "yrbwp"], 744)

# the three-value ambition markers (front and back of each)
for n in ["1st", "2nd", "3rd"]:
    for side in ["Front", "Back"]:
        im = Image.open(F("5p %s Ambition %s.png" % (n, side))).convert("RGBA")
        save(im.crop(im.getbbox()), "ambition/5p-%s-%s.webp" % (n, side.lower()), 111)

# Pink pieces: the red ones turned pink, so they keep the other colors' style
import numpy as np
def pink(src, dst, reds=False):
    im = Image.open(os.path.join(out, src)).convert("RGBA")
    a = np.array(im)
    hsv = np.array(im.convert("RGB").convert("HSV")).astype(int)
    s = hsv[..., 1] > 60
    if reds:
        # only the red, where the rest isn't the player's color (the conspiracy marker's teal ground)
        s &= (hsv[..., 0] < 30) | (hsv[..., 0] > 230)
    hsv[..., 0] = np.where(s, (hsv[..., 0] - 28) % 256, hsv[..., 0])
    hsv[..., 1] = np.where(s, (hsv[..., 1] * 0.85).astype(int), hsv[..., 1])
    rgb = np.array(Image.fromarray(hsv.astype("uint8"), "HSV").convert("RGB"))
    a[..., :3] = rgb
    Image.fromarray(a, "RGBA").save(os.path.join(out, dst), "WEBP", lossless=True)
for f in sorted(os.listdir(os.path.join(out, "figure"))):
    if f.startswith("r-"):
        pink("figure/" + f, "figure/p-" + f[2:])
pink("icon/r-glyph.webp", "icon/p-glyph.webp")
pink("ambition/conspiracy-r.webp", "ambition/conspiracy-p.webp", reds=True)
