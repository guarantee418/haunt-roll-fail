# The Pip Die the rulebook tracks a damaged Building's health with (5.6.1): a white die with 1 to 6 pips,
# icon/pip-<n>.webp, drawn on a damaged Building's hex and in Icons (Garrett, 2026-12-11).
from PIL import Image, ImageDraw
import os
out = os.path.join(os.path.dirname(__file__), "..", "..", "webp2", "tactics", "images", "icon")
S = 4  # supersampling
for n in range(1, 7):
    im = Image.new("RGBA", (96 * S, 96 * S), (0, 0, 0, 0))
    d = ImageDraw.Draw(im)
    d.rounded_rectangle((10 * S, 12 * S, 90 * S, 92 * S), 16 * S, fill=(0, 0, 0, 115))
    d.rounded_rectangle((6 * S, 6 * S, 86 * S, 86 * S), 16 * S, fill=(246, 242, 232, 255), outline=(20, 24, 31, 255), width=4 * S)
    a, b, c = 26, 46, 66
    pips = {1: [(b, b)], 2: [(a, a), (c, c)], 3: [(a, a), (b, b), (c, c)], 4: [(a, a), (c, a), (a, c), (c, c)],
            5: [(a, a), (c, a), (b, b), (a, c), (c, c)], 6: [(a, a), (c, a), (a, b), (c, b), (a, c), (c, c)]}[n]
    for x, y in pips:
        d.ellipse(((x - 8) * S, (y - 8) * S, (x + 8) * S, (y + 8) * S), fill=(20, 24, 31, 255))
    im.resize((96, 96), Image.LANCZOS).save(os.path.join(out, "pip-%d.webp" % n), lossless=True)
