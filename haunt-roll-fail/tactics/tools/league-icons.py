#!/usr/bin/env python3
# The leagues' icons (webp2/tactics/images/ranking/<league>-<tier>.webp), the Company of Heroes 3 video game's own rank badges, as
# coh3stats.com serves them (https://coh3stats.com/icons/ranks/<NN>_<league>_<tier>_medium.webp: 01 brass to 05 gold with tiers 01
# to 03, and 06 master, the game's top 50, tiers 01 to 05, which is the site's Challenger 1 to 5), kept in
# tactics/tools/league-sources/. The site's leagues are Company of Heroes 3's (rankingTiers in tactics/meta.scala), and a badge's
# Roman numeral is its tier (I the highest). Asked for on 2026-12-19 for the Discord leaderboard ("the tiers and everything"), which
# shows them as the bot's own emojis (lib:tactics:league:<League>_<tier>, tools/lfg-emoji.py). Each is trimmed to its picture and
# fitted, centred, in a transparent 128 px square. Run from haunt-roll-fail/: python3 tactics/tools/league-icons.py
import glob, os
from PIL import Image

for src in sorted(glob.glob('tactics/tools/league-sources/*.webp')):
    _, league, tier, _ = os.path.basename(src)[:-5].split('_')
    name = ('challenger' if league == 'master' else league) + '-' + str(int(tier))
    im = Image.open(src).convert('RGBA')
    im = im.crop(im.getchannel('A').point(lambda a: 255 if a > 8 else 0).getbbox())
    scale = 124 / max(im.size)
    im = im.resize((max(1, round(im.width * scale)), max(1, round(im.height * scale))), Image.LANCZOS)
    out = Image.new('RGBA', (128, 128), (0, 0, 0, 0))
    out.paste(im, ((128 - im.width) // 2, (128 - im.height) // 2), im)
    out.save('webp2/tactics/images/ranking/' + name + '.webp', lossless=True)
    print(name, im.size)
