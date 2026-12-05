#!/usr/bin/env python3
# The Embassy module's pieces (pincer/court.scala; 2026-12-04): the Ambassador figures, piece/ambassador-<color>.webp, a gentleman
# in a tricorne holding a sealed letter, shaded and outlined in white like the rendered units, in each player's color (sampled
# from that color's Musketeer), and the Cabinet Noir's Royal Seal card, seal/cabinet-noir.webp, in the style of the others.
#
#   python3 court-art.py

import os, random
import numpy as np
from PIL import Image, ImageDraw, ImageFont, ImageFilter

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, '..', '..'))
OUT = os.path.join(ROOT, 'webp2', 'pincer', 'images')
FONTS = os.path.join(ROOT, 'fonts')
K = 4


def color_of(c):
    a = np.asarray(Image.open(os.path.join(OUT, 'piece', 'musketeer-' + c + '.webp')).convert('RGBA')).reshape(-1, 4)
    a = a[a[:, 3] > 250][:, :3]
    a = a.astype(float)
    sat = a.max(1) - a.min(1)
    return np.median(a[sat >= np.percentile(sat, 85)], 0)


def figure(rgb):
    W, H = 150 * K, 200 * K
    m = Image.new('L', (W, H), 0)
    d = ImageDraw.Draw(m)
    s = lambda pts: [(x * K, y * K) for x, y in pts]
    # base
    d.polygon(s([(22, 176), (128, 176), (138, 188), (12, 188)]), fill=255)
    d.rectangle((12 * K, 188 * K, 138 * K, 196 * K), fill=255)
    # coat, flaring to the skirts
    d.polygon(s([(52, 92), (98, 92), (112, 130), (122, 176), (28, 176), (38, 130)]), fill=255)
    # shoulders
    d.ellipse((40 * K, 82 * K, 110 * K, 112 * K), fill=255)
    # head and wig
    d.ellipse((56 * K, 44 * K, 94 * K, 86 * K), fill=255)
    d.ellipse((50 * K, 58 * K, 64 * K, 88 * K), fill=255)
    d.ellipse((86 * K, 58 * K, 100 * K, 88 * K), fill=255)
    # tricorne
    d.polygon(s([(36, 52), (75, 26), (114, 52), (96, 50), (75, 58), (54, 50)]), fill=255)
    d.ellipse((58 * K, 30 * K, 92 * K, 52 * K), fill=255)
    # arm holding the letter out
    d.polygon(s([(98, 98), (124, 120), (118, 128), (94, 112)]), fill=255)
    m = m.filter(ImageFilter.GaussianBlur(K * 0.6))

    # shading: light from the top left, darker into the folds
    yy, xx = np.mgrid[0:H, 0:W].astype(float)
    shade = 1.2 - 0.35 * (xx / W) - 0.2 * (yy / H)
    inner = np.asarray(m.filter(ImageFilter.GaussianBlur(K * 6))).astype(float) / 255
    shade = shade * (0.75 + 0.3 * inner)
    body = np.clip(np.array(rgb)[None, None, :] * shade[..., None], 0, 255)
    im = Image.fromarray(body.astype('uint8'))
    im.putalpha(m)
    d = ImageDraw.Draw(im)
    dark = tuple(int(v * 0.55) for v in rgb) + (255,)
    # coat buttons and the line of the coat
    d.line(s([(75, 96), (75, 176)]), fill=dark, width=2 * K)
    for y in range(104, 170, 14):
        d.ellipse(((72) * K, y * K, 78 * K, (y + 6) * K), fill=(230, 200, 110, 255))
    # the hat's brim and the base's edge
    d.line(s([(40, 52), (75, 58), (110, 52)]), fill=dark, width=2 * K)
    d.line(s([(12, 188), (138, 188)]), fill=dark, width=2 * K)
    # the letter, white with a red seal
    d.polygon(s([(112, 112), (140, 104), (146, 126), (118, 134)]), fill=(246, 238, 218, 255), outline=(90, 80, 60, 255))
    d.ellipse((124 * K, 113 * K, 134 * K, 123 * K), fill=(170, 24, 24, 255))

    # white outline, as the rendered units have
    a = im.split()[3]
    pad = 8 * K
    big = Image.new('RGBA', (W + 2 * pad, H + 2 * pad))
    big.paste(im, (pad, pad))
    ring = big.split()[3].filter(ImageFilter.MaxFilter(2 * 7 * K // 2 * 2 + 1 if False else 27))
    out = Image.new('RGBA', big.size, (255, 255, 255, 0))
    out.putalpha(ring)
    white = Image.new('RGBA', big.size, (255, 255, 255, 255))
    white.putalpha(ring)
    white.alpha_composite(big)
    white = white.crop(white.getbbox())
    w = 168
    return white.resize((w, round(white.height * w / white.width)), Image.LANCZOS)


def seal():
    W = 240 * K
    random.seed(11)
    im = Image.new('RGB', (W, W), (222, 198, 150))
    px = np.asarray(im).astype(float)
    noise = np.random.RandomState(3).normal(0, 10, (W // 8, W // 8))
    noise = np.asarray(Image.fromarray(noise.astype('float32')).resize((W, W), Image.BICUBIC))
    yy, xx = np.mgrid[0:W, 0:W].astype(float)
    vign = 1 - 0.45 * (((xx - W / 2) / W) ** 2 + ((yy - W / 2) / W) ** 2) * 2.2
    px = np.clip((px + noise[..., None]) * vign[..., None], 0, 255)
    im = Image.fromarray(px.astype('uint8'))
    d = ImageDraw.Draw(im)
    s = lambda v: v * K
    # a black cabinet, a key in its door
    d.rounded_rectangle((s(82), s(34), s(158), s(146)), s(6), fill=(30, 24, 20), outline=(120, 90, 40), width=s(3))
    d.line((s(120), s(40), s(120), s(140)), fill=(120, 90, 40), width=s(2))
    for x in (92, 126):
        d.rounded_rectangle((s(x), s(46), s(x + 22), s(130)), s(3), outline=(80, 62, 30), width=s(2))
    d.ellipse((s(108), s(78), s(120), s(90)), fill=(200, 160, 70))
    d.rectangle((s(112), s(88), s(116), s(100)), fill=(200, 160, 70))
    # an opened letter, its red seal broken, before it
    d.polygon([(s(48), s(98)), (s(112), s(110)), (s(104), s(152)), (s(40), s(140))], fill=(244, 234, 210), outline=(90, 70, 40))
    d.line([(s(48), s(98)), (s(78), s(130)), (s(112), s(110))], fill=(150, 120, 80), width=s(2))
    d.pieslice((s(68), s(118), s(88), s(138)), 30, 200, fill=(160, 20, 20))
    d.pieslice((s(70), s(120), s(90), s(140)), 220, 380, fill=(160, 20, 20))
    # the banner
    d.polygon([(s(20), s(168)), (s(220), s(168)), (s(208), s(186)), (s(220), s(204)), (s(20), s(204)), (s(32), s(186))], fill=(232, 214, 170), outline=(70, 50, 30), width=s(2))
    f = ImageFont.truetype(os.path.join(FONTS, 'caslo-antique.woff'), s(24))
    d.text((s(120), s(187)), 'CABINET NOIR', font=f, fill=(40, 26, 14), anchor='mm')
    f2 = ImageFont.truetype(os.path.join(FONTS, 'caslo-antique.woff'), s(15))
    d.text((s(120), s(222)), 'Hostages', font=f2, fill=(60, 40, 20), anchor='mm')
    # the wax seal in the corner, as on the other cards
    d.ellipse((s(4), s(4), s(48), s(48)), fill=(130, 14, 14))
    d.ellipse((s(12), s(12), s(40), s(40)), outline=(90, 6, 6), width=s(2))
    d.rectangle((0, 0, W - 1, W - 1), outline=(60, 40, 20), width=s(3))
    return im.resize((240, 240), Image.LANCZOS)


def main():
    for c in ['red', 'blue', 'green', 'yellow']:
        out = os.path.join(OUT, 'piece', 'ambassador-' + c + '.webp')
        figure(color_of(c)).save(out, 'WEBP', lossless=True)
        print(out)
    out = os.path.join(OUT, 'seal', 'cabinet-noir.webp')
    seal().save(out, 'WEBP', quality=86)
    print(out)


if __name__ == '__main__':
    main()
