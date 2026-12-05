#!/usr/bin/env python3
# The Embassy module's court cards (pincer/court.scala; 2026-12-05): webp2/pincer/images/court/<image>.webp, 480x672, drawn like the
# Leaders and Lore cards (leaders-art.py: parchment, a dark frame, a ribbon, a picture and the text read from court.scala), the ribbon
# green for a Charter and dark red for an Intrigue, with the card's cost, its resource's die face, on a disc at the picture's corner.
# The pictures are public-domain paintings and prints from Wikimedia Commons (SOURCES; download them as <image>.jpg into one folder).
#
#   python3 court-cards.py <folder of the downloaded pictures>
#
# Run it again after changing a court card's text.

import importlib.util, os, re, sys
from PIL import Image, ImageDraw

HERE = os.path.dirname(os.path.abspath(__file__))
spec = importlib.util.spec_from_file_location('leaders_art', os.path.join(HERE, 'leaders-art.py'))
art = importlib.util.module_from_spec(spec)
spec.loader.exec_module(art)

# Wikimedia Commons file names: all public domain, except Forged Letters' Wellcome Collection print (CC BY 4.0)
SOURCES = {
    'letters-of-marque': 'Jol bij Campeche, 1633.jpg',
    'customs-house': 'The Custom House, London RMG PW0710.jpg',
    'hessian-subsidy': 'Regiment Hessen-Darmstadt grenadier (1752).JPG',
    'victualling-board': "The 'St Albans' Floated out at Deptford, 1747 RMG BHC1046.tiff",
    'board-of-ordnance': 'Wenceslaus Hollar - The Tower, London - 1950.196 - Cleveland Museum of Art.jpg',
    'remount-depots': 'Philips Wouwerman - The Horse Fair - WGA25874.jpg',
    'prize-court': 'Willem van de Velde (the Younger) - The Captured HMS Royal Prince brought into Dutch waters after the Four Days battle, 4 June 1666.jpg',
    'intelligencers': 'John Thurloe from NPG.jpg',
    'royal-engineers': 'Jan Wyck - William III and His Army at the Siege of Namur, 1695 (National Army Museum)',
    'proprietary-charter': 'Cecil Calvert, 2nd Baron Baltimore, by Gerard Soest (1670).jpg',
    'embargo': "Het IJ voor Amsterdam met het fregat 'De Ploeg'. Rijksmuseum SK-C-91.jpeg (Ludolf Backhuysen, 1708)",
    'requisition': 'Vrancx Soldiers Plundering.jpg',
    'muster': 'The Night Watch - HD.jpg (Rembrandt, 1642: a militia company)',
    'press-gang': 'The Liberty of the Subject (the Press Gang) (caricature) RMG PX8527.tiff',
    'prisoner-exchange': 'Velazquez-The Surrender of Breda.jpg',
    'defection': '1st Duke of Marlborough.jpg (he went over to William in 1688)',
    'forged-letters': 'Titus Oates standing in the pillory surrounded by medaillons Wellcome V0041679.jpg (Wellcome Collection, CC BY 4.0)',
    'land-grant': 'Benjamin West - The Treaty of Penn with the Indians - WGA25555.jpg',
    'secret-treaty': 'Jean Charles Nocret (copy after) - Princess Henrietta Anne Stuart, Duchess of Orléans (National Trust)',
    'remount': "Philips Wouwerman - Riding School - WGA25881.jpg",
}

RED = (92, 26, 22)


def cards():
    s = open(os.path.join(HERE, '..', 'court.scala'), encoding='utf-8').read()
    q = r'"((?:[^"\\]|\\.)*)"'
    return re.findall(r'case object \w+ extends (Charter|Intrigue)\(' + q + ', ' + q + r', (\w+), ' + q + ', ' + q + r'\)', s)


def badge(path, resource):
    im = Image.open(path).convert('RGB')
    d = ImageDraw.Draw(im)
    cx, cy, r = art.W - 60, 136, 38
    d.ellipse((cx - r - 4, cy - r - 4, cx + r + 4, cy + r + 4), fill=(40, 26, 14))
    d.ellipse((cx - r, cy - r, cx + r, cy + r), fill=(226, 205, 160), outline=art.GOLD, width=3)
    die = Image.open(os.path.join(art.OUT, 'die', resource.lower() + '.webp')).convert('RGBA')
    die.thumbnail((2 * r - 16, 2 * r - 16), Image.LANCZOS)
    im.paste(die, (cx - die.width // 2, cy - die.height // 2), die)
    im.save(path, 'WEBP', quality=86)


def main():
    pics = sys.argv[1] if len(sys.argv) > 1 else '.'
    for kind, name, image, cost, history, text in cards():
        art.GREEN = (28, 52, 38) if kind == 'Charter' else RED
        out = os.path.join(art.OUT, 'court', image + '.webp')
        sections = [text, 'Secure: 1 ' + cost + (' card. Lasts while one of your Ambassadors is on it.' if kind == 'Charter' else ' card. Once, then discarded.')]
        art.card(kind.upper(), name, history[0].upper() + history[1:], sections, os.path.join(pics, image + '.jpg'), out)
        badge(out, cost)


if __name__ == '__main__':
    main()
