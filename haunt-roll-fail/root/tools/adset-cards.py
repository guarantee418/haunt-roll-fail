#!/usr/bin/env python3
# Saves the official factions' Advanced Setup cards from the Leder Card Library for the Discord bot's /card (asked for on
# 2026-12-16: "add each faction's Adset card to the card library"), into webp2/root/images/card/adset/<faction style>.webp,
# which hrf.LookupIndex (lookup-index.scala) lists. The ten base and expansion factions are the current printing's
# (adset-setup-*, not the older adv-setup-*), the three Homeland ones the Homeland cards.
#
#   python3 adset-cards.py
#
# from https://ledercards.netlify.app/cards/root/en-US/<name>.webp (680x926). The fan factions have no Advanced Setup card there.
import os, io, urllib.request
from PIL import Image

out = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', '..', 'webp2', 'root', 'images', 'card', 'adset')
os.makedirs(out, exist_ok=True)

cards = {
    'mc': 'adset-setup-marquise',
    'ed': 'adset-setup-eyrie',
    'wa': 'adset-setup-woodland',
    'vb': 'adset-setup-vagabond',
    'rf': 'adset-setup-riverfolk',
    'lc': 'adset-setup-cult',
    'ud': 'adset-setup-duchy',
    'cc': 'adset-setup-corvids',
    'lh': 'adset-setup-rats',
    'ki': 'adset-setup-badgers',
    'tc': 'card-batadset',
    'kd': 'card-skunkadset',
    'hld': 'card-frogadset',
}

for style, name in cards.items():
    data = urllib.request.urlopen('https://ledercards.netlify.app/cards/root/en-US/' + name + '.webp').read()
    im = Image.open(io.BytesIO(data)).convert('RGB')
    if im.size != (680, 926):   # the Homeland cards are larger
        im = im.resize((680, 926), Image.LANCZOS)
    im.save(os.path.join(out, style + '.webp'), 'WEBP', quality=88, method=6)
    print(style, name, im.size)
