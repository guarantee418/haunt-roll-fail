#!/usr/bin/env python3
# The factions' emblems (2026-12-17, Garrett: "the faction icons and emojis are not that clean"), in place of the squares cut from the
# Building Boards' top left corners, which kept the board's black frame and rope and clipped the US and OKW emblems: the same emblems
# from the Company of Heroes 2 video game, cut out on a transparent background (the files coh2stats.com serves, extracted from the
# game), and for the Afrikakorps, which CoH2 doesn't have, the Company of Heroes 3 faction coin (cdn.coh3stats.com, from that game).
# Relic's and SEGA's art, which Bad Crow Games licenses for the boards; Bad Crow allowed the site to use the game's art (2026-12-15).
#
# Writes webp2/tactics/images/emblem/<faction>.webp (the game, the setup screens, My Online Games, the Discord emojis made by
# tools/lfg-emoji.py) and <faction>-home.webp (the Company of Heroes card on the site's main page), both 192x192, the emblem trimmed
# and centred.
#
#   faction-emblems.py <out>    <out> is webp2/tactics/images

import sys, os, io, urllib.request
from PIL import Image

SOURCES = {
    'us': 'https://coh2stats.com/resources/generalIcons/usf.png',
    'british': 'https://coh2stats.com/resources/generalIcons/british.png',
    'soviet': 'https://coh2stats.com/resources/generalIcons/soviet.png',
    'wehrmacht': 'https://coh2stats.com/resources/generalIcons/wermacht.png',
    'okw': 'https://coh2stats.com/resources/generalIcons/wgerman.png',
    'dak': 'https://cdn.coh3stats.com/export/icons/common/races/afrika_korps.webp',
}
SIZE = 192

def fetch(url):
    req = urllib.request.Request(url, headers={'User-Agent': 'Mozilla/5.0'})
    return Image.open(io.BytesIO(urllib.request.urlopen(req, timeout=30).read())).convert('RGBA')

def emblem(im):
    box = im.getchannel('A').point(lambda a: 255 if a > 8 else 0).getbbox()
    im = im.crop(box)
    w, h = im.size
    s = max(w, h)
    sq = Image.new('RGBA', (s, s), (0, 0, 0, 0))
    sq.paste(im, ((s - w) // 2, (s - h) // 2))
    return sq.resize((SIZE, SIZE), Image.LANCZOS)

def main(out):
    d = os.path.join(out, 'emblem')
    os.makedirs(d, exist_ok=True)
    for f, url in SOURCES.items():
        e = emblem(fetch(url))
        for name in [f, f + '-home']:
            e.save(os.path.join(d, name + '.webp'), 'WEBP', quality=92, method=6)

if __name__ == '__main__':
    main(sys.argv[1])
