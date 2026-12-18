#!/usr/bin/env python3
# The Rankings' league and rank icons (webp2/nort/images/ranking/), the Northgard video game's own: its six ranked leagues
# (Wood to Rimesteel) and eight player ranks by wins (Villager to Norse God), from the game wiki's "Player ranks & leagues"
# page (https://northgard.fandom.com/wiki/Player_ranks_%26_leagues; files Rank_Wood.png ... Rank_RimeSteel.png, Gemstone-rank.png,
# Rank_Villager.png ... Rank_NorseGod.png), kept in nort/tools/league-sources/. Asked for on 2026-12-18 in place of the letters in
# colored circles. Each is trimmed to its picture and fitted, centred, in a transparent square (the leagues 128 px, the rank
# shields 96 px), as the Rankings draw them at about 1.5em. Run from haunt-roll-fail/: python3 nort/tools/league-icons.py
import glob, os
from PIL import Image

for src in sorted(glob.glob('nort/tools/league-sources/*.png')):
    name = os.path.basename(src)[:-4]
    size = 128 if name.startswith('league-') else 96
    im = Image.open(src).convert('RGBA')
    im = im.crop(im.getchannel('A').point(lambda a: 255 if a > 8 else 0).getbbox())
    scale = (size - 4) / max(im.size)
    im = im.resize((max(1, round(im.width * scale)), max(1, round(im.height * scale))), Image.LANCZOS)
    out = Image.new('RGBA', (size, size), (0, 0, 0, 0))
    out.paste(im, ((size - im.width) // 2, (size - im.height) // 2), im)
    out.save('webp2/nort/images/ranking/' + name + '.webp', lossless=True)
    print(name, im.size)
