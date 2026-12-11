#!/usr/bin/env python3
# The Overwatch toggle on the player panels' units table (tactics/ui.scala, watchCell), under the Attack Ranges crosshair: an eye
# (Garrett, 2026-12-11: "an overwatch button in the second row ... turn on everyone's overwatch at once"), drawn like
# range-toggle.py's crosshair. Writes webp2/tactics/images/icon/overwatch-bare.webp (white, off) and overwatch-<faction short>.webp
# in each faction's color (on), the colors of Faction.color in tactics/game.scala.
import os, math
from PIL import Image, ImageDraw

here = os.path.dirname(os.path.abspath(__file__))
icons = os.path.join(here, '..', '..', 'webp2', 'tactics', 'images', 'icon')

def draw(color):
    S, N = 8, 96
    W = N * S
    im = Image.new('RGBA', (W, W), (0, 0, 0, 0))
    d = ImageDraw.Draw(im)
    c = W / 2
    t = 0.085 * W
    # the eye's outline: a lens shape filled, with a smaller one cut out of it
    def lens(hw, hh):
        top = [(c - hw * math.cos(math.pi * i / 360), c - hh * math.sin(math.pi * i / 360)) for i in range(361)]
        return top + [(x, 2 * c - y) for (x, y) in reversed(top)]
    d.polygon(lens(0.47 * W, 0.29 * W), fill=color)
    d.polygon(lens(0.47 * W - 1.6 * t, 0.29 * W - t), fill=(0, 0, 0, 0))
    # the iris, and the pupil cut out of it
    r = 0.17 * W
    d.ellipse((c - r, c - r, c + r, c + r), fill=color)
    p = 0.065 * W
    d.ellipse((c - p, c - p, c + p, c + p), fill=(0, 0, 0, 0))
    return im.resize((N, N), Image.LANCZOS)

FACTIONS = {'us': '#6f9a3e', 'wm': '#c9423b', 'br': '#c8a24a', 'su': '#a0203c', 'okw': '#5d7a99', 'dak': '#c67a34',
    'us2': '#4f7a2a', 'wm2': '#9c2a24', 'br2': '#9c7a2e', 'su2': '#6e1028', 'okw2': '#3b5571', 'dak2': '#8c5220'}

def rgb(h):
    return tuple(int(h[i:i + 2], 16) for i in (1, 3, 5)) + (255,)

draw((255, 255, 255, 255)).save(os.path.join(icons, 'overwatch-bare.webp'), lossless=True)
for k, c in FACTIONS.items():
    draw(rgb(c)).save(os.path.join(icons, 'overwatch-' + k + '.webp'), lossless=True)
