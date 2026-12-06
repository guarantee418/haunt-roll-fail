#!/usr/bin/env python3
# The Embassy module's pieces (pincer/court.scala; 2026-12-04): the Ambassador figures, piece/ambassador-<color>.webp, the Arcs
# agent recolored to each player's color (sampled from that color's Musketeer), and the Cabinet Noir's Royal Seal card, seal/cabinet-noir.webp, in the style of the others.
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
    # The Arcs agent (webp2/arcs/images/figure/r-agent.webp, 2026-12-06, asked for: the drawn gentleman looked dumb): its red body
    # recolored to the player's color, keeping its shading, and its white outline kept, at the Musketeer's height.
    src = Image.open(os.path.join(ROOT, 'webp2', 'arcs', 'images', 'figure', 'r-agent.webp')).convert('RGBA')
    src = src.resize((src.width * 4, src.height * 4), Image.LANCZOS)
    a = np.asarray(src).astype(float)
    c = a[:, :, :3]
    sat = (c.max(2) - c.min(2)) / 255.0
    body = np.clip((sat - 0.15) / 0.25, 0, 1)[:, :, None]
    lum = c[:, :, 0] / 255.0
    ref = np.median(lum[(sat > 0.5) & (a[:, :, 3] > 250)])
    shade = np.clip(lum / ref, 0.4, 1.35)[:, :, None]
    t = np.asarray(rgb, float)[None, None, :]
    lit = np.where(shade > 1, t + (255 - t) * (shade - 1) * 0.6, t * shade)
    out = c * (1 - body) + lit * body
    res = np.dstack([np.clip(out, 0, 255), a[:, :, 3:]]).astype(np.uint8)
    im = Image.fromarray(res, 'RGBA')
    # the Musketeer's height (208 px), so it stands as tall as the other pieces
    return im.resize((round(im.width * 208 / im.height), 208), Image.LANCZOS)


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
