#!/usr/bin/env python3
# The Leaders and Lore cards (pincer/leaders.scala; 2026-12-03): webp2/pincer/images/leader/<image>.webp and lore/<image>.webp,
# 480x672, in the style of the mod's cards (parchment, a dark frame, a green ribbon), each with a public-domain picture from
# Wikimedia Commons (the files are listed in SOURCES; download them as <image>.jpg into one folder) and the card's text, read
# from leaders.scala so the pictures say what the game does.
#
#   python3 leaders-art.py <folder of the downloaded pictures>
#
# Run it again after changing a Leader's or a Lore's text. It also makes the Embassy module's cards (<image>-embassy.webp, 2026-12-04):
# each Leader with its con and court perk (LeadersAndLore.cons and perks), and Peace of Westphalia with its court text; a picture
# not in the folder is taken from the card already made.

import os, re, sys, random
from PIL import Image, ImageDraw, ImageFont, ImageFilter, ImageOps

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, '..', '..'))
FONTS = os.path.join(ROOT, 'fonts')
OUT = os.path.join(ROOT, 'webp2', 'pincer', 'images')

# Wikimedia Commons file names (all public domain: paintings and prints from before 1800, and one photo of a museum's flintlock)
SOURCES = {
    'champlain': "Samchamprifle.jpg (Champlain's own engraving of 1613)",
    'de-ruyter': 'Bol,_Michiel_de_Ruyter.jpg (Ferdinand Bol, 1667)',
    'vauban': 'Studio_of_Hyacinthe_Rigaud_-_Portrait_of_Sébastien_le_Prestre,_Marquis_de_Vauban.jpg',
    'colbert': 'Colbert1666.jpg (Philippe de Champaigne, 1655)',
    'rupert': 'Peter_Lely_-_Prince_Rupert_of_the_Rhine_-_Google_Art_Project.jpg',
    'gustavus': 'Attributed_to_Jacob_Hoefnagel_-_Gustavus_Adolphus,_King_of_Sweden_1611-1632_-_Google_Art_Project.jpg',
    'wade': 'Attributed_to_Johan_van_Diest_-_Field-Marshal_George_Wade,_1673_-_1748._Commander-in-chief_in_Scotland_-_Google_Art_Project.jpg',
    'hay': 'Fontenoy_Charles_Hay_&_Enteroches.jpg (Lord Charles Hay at Fontenoy)',
    'flintlock': 'Musee-historique-lausanne-img_0086.jpg',
    'wisselbank': 'Saenredam_-_Het_oude_stadhuis_te_Amsterdam.jpeg (the old town hall, where the bank was)',
    'westphalia': 'Westfaelischer_Friede_in_Muenster_(Gerard_Terborch_1648).jpg',
    'seed-drill': 'Jethro_Tull_(agrónomo).jpg',
    'coehoorn': 'Theodoor_Netscher_-_Baron_Menno_van_Coehoorn_-_0106_-_Rijksmuseum_Twenthe.jpg',
    'turnpike': 'View_of_Hyde_Park_Turnpike,_Westminster,_London,_1792.jpg',
    'chronometer': 'John_Harrison_(Gemälde).jpg',
    'lloyds': "Lloyd's_coffee_house_drawing.jpg",
}

W, H = 480, 672
INK = (52, 36, 22)
GREEN = (28, 52, 38)
GOLD = (214, 182, 112)


def font(name, size):
    return ImageFont.truetype(os.path.join(FONTS, name), size)


def cards():
    s = open(os.path.join(HERE, '..', 'leaders.scala'), encoding='utf-8').read()
    q = r'"((?:[^"\\]|\\.)*)"'
    leaders = re.findall(r'case object \w+ extends Leader\(' + ', '.join([q] * 6) + r'\)', s)
    lores = re.findall(r'case object \w+ extends Lore\(' + ', '.join([q] * 4) + r'\)', s)
    un = lambda t: t.replace('\\"', '"')
    return [tuple(map(un, l)) for l in leaders], [tuple(map(un, l)) for l in lores]


def embassy():
    s = open(os.path.join(HERE, '..', 'leaders.scala'), encoding='utf-8').read()
    q = r'"((?:[^"\\]|\\.)*)"'
    block = lambda name: s[s.index('val ' + name + ' = Map'):].split('\n    )')[0]
    pairs = lambda name: {k: (a, b) for k, a, b in re.findall(r'(\w+) -> \(' + q + ', ' + q + r'\)', block(name))}
    west = re.search(r'val westphaliaCourt = ' + q, s).group(1)
    ids = dict(re.findall(r'case object (\w+) extends Leader\(' + q, s))
    return {ids[k]: v for k, v in pairs('cons').items()}, {ids[k]: v for k, v in pairs('perks').items()}, west


def parchment():
    random.seed(7)
    base = Image.new('RGB', (W, H), (226, 205, 160))
    noise = Image.effect_noise((W, H), 28).convert('L')
    tint = Image.merge('RGB', [noise.point(lambda v: 150 + v // 2)] * 2 + [noise.point(lambda v: 110 + v // 3)])
    base = Image.blend(base, tint, 0.18)
    # darker edges
    mask = Image.new('L', (W, H), 0)
    d = ImageDraw.Draw(mask)
    d.rounded_rectangle((30, 30, W - 30, H - 30), 40, fill=255)
    mask = mask.filter(ImageFilter.GaussianBlur(40))
    dark = Image.new('RGB', (W, H), (150, 112, 66))
    return Image.composite(base, dark, mask)


def wrap(d, text, f, width):
    lines, line = [], ''
    for w in text.split():
        t = (line + ' ' + w).strip()
        if d.textlength(t, font=f) <= width:
            line = t
        else:
            lines.append(line)
            line = w
    if line:
        lines.append(line)
    return lines


def fit_text(d, parts, width, height, sizes):
    # parts: [(text, fontname)]; the largest size where every part fits
    for size in sizes:
        blocks = [(wrap(d, t, font(fn, size), width), font(fn, size)) for t, fn in parts]
        h = sum(len(ls) * int(size * 1.22) for ls, _ in blocks) + (len(blocks) - 1) * int(size * 0.5)
        if h <= height:
            return blocks, size
    return blocks, size


def picture(src, box):
    x0, y0, x1, y1 = box
    im = Image.open(src).convert('RGB')
    im = ImageOps.fit(im, (x1 - x0, y1 - y0), Image.LANCZOS, centering=(0.5, 0.3))
    # warm it towards the parchment, like the mod's sepia art
    sep = ImageOps.colorize(ImageOps.grayscale(im), (40, 26, 14), (240, 222, 180))
    return Image.blend(im, sep, 0.35)


def card(kind, title, subtitle, sections, src, out):
    im = parchment()
    d = ImageDraw.Draw(im)
    # frame
    d.rounded_rectangle((6, 6, W - 7, H - 7), 26, outline=(40, 26, 14), width=8)
    d.rounded_rectangle((20, 20, W - 21, H - 21), 18, outline=(120, 86, 46), width=2)

    # title, shrunk to fit
    for size in range(40, 18, -1):
        tf = font('caslo-antique.woff', size)
        if d.textlength(title, font=tf) <= W - 70:
            break
    d.text((W // 2, 58), title, font=tf, fill=INK, anchor='mm')

    # ribbon
    rf = font('caslo-antique.woff', 20)
    rw = d.textlength(kind, font=rf) + 70
    rx0, rx1, ry0, ry1 = W // 2 - rw // 2, W // 2 + rw // 2, 86, 116
    d.polygon([(rx0 - 16, ry0), (rx1 + 16, ry0), (rx1, (ry0 + ry1) // 2), (rx1 + 16, ry1), (rx0 - 16, ry1), (rx0, (ry0 + ry1) // 2)], fill=GREEN)
    d.rectangle((rx0, ry0, rx1, ry1), fill=GREEN, outline=GOLD, width=2)
    d.text((W // 2, (ry0 + ry1) // 2 + 1), kind, font=rf, fill=GOLD, anchor='mm')

    # picture
    box = (44, 128, W - 44, 370)
    if src and os.path.exists(src):
        im.paste(picture(src, box), box[:2])
    elif src and os.path.exists(src.replace('|', '')):
        # the picture of the card already made
        im.paste(Image.open(src.replace('|', '')).convert('RGB').crop(box), box[:2])
    else:
        d.rectangle(box, fill=(200, 180, 140))
    d.rectangle(box, outline=(40, 26, 14), width=3)

    # subtitle under the picture
    sf = font('arno-pro-smbd-caption.woff', 17)
    y = 386
    for line in wrap(d, subtitle, sf, W - 90):
        d.text((W // 2, y), line, font=sf, fill=(96, 70, 40), anchor='ma')
        y += 21
    y += 6
    d.line((80, y, W - 80, y), fill=(120, 86, 46), width=2)
    y += 12

    # the rules text
    parts = [(t, 'arno-pro-smbd-caption.woff') for t in sections]
    blocks, size = fit_text(d, parts, W - 90, H - 40 - y, range(25, 10, -1))
    for ls, f in blocks:
        for line in ls:
            d.text((W // 2, y), line, font=f, fill=INK, anchor='ma')
            y += int(size * 1.22)
        y += int(size * 0.5)

    os.makedirs(os.path.dirname(out), exist_ok=True)
    im.save(out, 'WEBP', quality=86)
    print(out)


def main():
    pics = sys.argv[1] if len(sys.argv) > 1 else '.'
    leaders, lores = cards()
    for name, image, who, start, title, text in leaders:
        if not os.path.exists(os.path.join(pics, image + '.jpg')):
            continue
        card('LEADER', name, who[0].upper() + who[1:], ['Start: ' + start, title + '. ' + text],
            os.path.join(pics, image + '.jpg'), os.path.join(OUT, 'leader', image + '.webp'))
    for name, image, history, text in lores:
        if not os.path.exists(os.path.join(pics, image + '.jpg')):
            continue
        card('LORE', name, history[0].upper() + history[1:], [text],
            os.path.join(pics, image + '.jpg'), os.path.join(OUT, 'lore', image + '.webp'))
    cons, perks, west = embassy()
    for name, image, who, start, title, text in leaders:
        con = cons[name]
        parts = ['Start: ' + start, title + '. ' + text, 'But: ' + con[0] + '. ' + con[1]]
        if name in perks:
            parts.append('At court: ' + perks[name][0] + '. ' + perks[name][1])
        pic = os.path.join(pics, image + '.jpg')
        card('LEADER', name, who[0].upper() + who[1:], parts,
            pic if os.path.exists(pic) else '|' + os.path.join(OUT, 'leader', image + '.webp'), os.path.join(OUT, 'leader', image + '-embassy.webp'))
    for name, image, history, text in lores:
        if image == 'westphalia':
            pic = os.path.join(pics, image + '.jpg')
            card('LORE', name, history[0].upper() + history[1:], [west],
                pic if os.path.exists(pic) else '|' + os.path.join(OUT, 'lore', image + '.webp'), os.path.join(OUT, 'lore', image + '-embassy.webp'))


if __name__ == '__main__':
    main()
