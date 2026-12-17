#!/usr/bin/env python3
# The team markers on the player panels of team games (2026-12-17, Garrett: a player in a 3v3 couldn't tell who was on their team):
# "Faction symbols (allies & axis)" by jreijonen, https://opengameart.org/content/faction-symbols-allies-axis, CC-BY 3.0
# (https://creativecommons.org/licenses/by/3.0/): the winged iron cross for the Axis, the star in a laurel wreath for the Allies.
# Credited in the game's About and in the team window the markers open.
# Usage: team-markers.py <eagle.png> <star_0_0.png> (the page's two files; downloaded when left out).
# Writes webp2/tactics/images/status/team-axis.webp and team-allies.webp.
import os, sys, io, urllib.request
from PIL import Image

here = os.path.dirname(os.path.abspath(__file__))
out = os.path.join(here, '..', '..', 'webp2', 'tactics', 'images', 'status')
site = 'https://opengameart.org/sites/default/files/'

def load(i, name):
    if len(sys.argv) > i:
        return Image.open(sys.argv[i])
    return Image.open(io.BytesIO(urllib.request.urlopen(site + name).read()))

SIZE = 128

for i, name, team in [(1, 'eagle.png', 'axis'), (2, 'star_0_0.png', 'allies')]:
    im = load(i, name).convert('RGBA')
    im = im.crop(im.split()[3].getbbox())
    w, h = im.size
    s = max(w, h)
    sq = Image.new('RGBA', (s, s), (0, 0, 0, 0))
    sq.paste(im, ((s - w) // 2, (s - h) // 2))
    sq = sq.resize((SIZE, SIZE), Image.LANCZOS)
    sq.save(os.path.join(out, 'team-' + team + '.webp'), 'WEBP', quality=90, method=6)
    print('team-' + team, sq.size)
