# Area data from a Legendary map image: land and sea areas, neighbours, islands, prosperity and Priestess icons.
# Usage: mapdata.py map.png out.json viz.png
import sys, json
import numpy as np
from PIL import Image, ImageDraw, ImageFont
from scipy import ndimage
src, outj, outv = sys.argv[1:4]
img = Image.open(src).convert('RGB')
im = np.asarray(img).astype(int)
H, W = im.shape[:2]
r, g, b = im[..., 0], im[..., 1], im[..., 2]
mx = im.max(axis=2); mn = im.min(axis=2)
bg = (np.abs(r - 41) < 14) & (np.abs(g - 42) < 14) & (np.abs(b - 44) < 14)
white = (mn > 165) & (mx - mn < 60)
sep = ndimage.binary_dilation(white | bg, iterations=3)
# hand cuts where the printed border is broken
cfg = json.load(open(sys.argv[4])) if len(sys.argv) > 4 else {}
if cfg.get('cuts'):
    ci = Image.new('L', (W, H), 0); cd = ImageDraw.Draw(ci)
    for x0, y0, x1, y1 in cfg['cuts']: cd.line((x0, y0, x1, y1), fill=255, width=9)
    sep |= np.asarray(ci) > 0
seaish = (b > r + 30)
# sea and land are labelled apart: a coast without foam still splits them
seasm = ndimage.uniform_filter(seaish.astype(float), 15) > 0.5
lab1, n1 = ndimage.label(~sep & seasm)
lab2, n2 = ndimage.label(~sep & ~seasm)
lab = np.where(lab2 > 0, lab2 + n1, lab1)
n = n1 + n2
sizes = ndimage.sum(np.ones_like(lab), lab, range(1, n + 1))
keep = [i + 1 for i, s in enumerate(sizes) if s > 6000]
areas = []
for k in keep:
    m = lab == k
    ys, xs = np.nonzero(m)
    frac = seaish[m].mean()
    # fill holes (the icons) for the outline and the centre
    filled = ndimage.binary_fill_holes(m)
    areas.append(dict(label=int(k), kind='sea' if frac > 0.6 else 'land', frac=round(float(frac), 2), size=int(filled.sum()),
                      cx=float(xs.mean()), cy=float(ys.mean()), bbox=[int(xs.min()), int(ys.min()), int(xs.max()), int(ys.max())]))
# distances: each area's distance transform, min over the other's pixels
masks = {a['label']: ndimage.binary_fill_holes(lab == a['label']) for a in areas}
dist = {}
for a in areas:
    x0, y0, x1, y1 = a['bbox']
    pad = 60
    sl = (slice(max(0, y0 - pad), min(H, y1 + pad)), slice(max(0, x0 - pad), min(W, x1 + pad)))
    dt = ndimage.distance_transform_edt(~masks[a['label']][sl])
    for c in areas:
        if c is a: continue
        mc = masks[c['label']][sl]
        if mc.any():
            d = dt[mc]
            # how long the shared border is: pixels of c within 20 px of a
            dist[(a['label'], c['label'])] = (float(d.min()), int((d < 20).sum()))
pairs = []
for (p, q), (d, l) in dist.items():
    if p < q:
        d2, l2 = dist.get((q, p), (d, l))
        pairs.append(dict(a=p, b=q, d=round(min(d, d2), 1), len=min(l, l2)))
# the icons: white blobs of icon size
wl, wn = ndimage.label(white)
icons = []
for i, sl in enumerate(ndimage.find_objects(wl)):
    h = sl[0].stop - sl[0].start; w = sl[1].stop - sl[1].start
    cnt = int((wl[sl] == i + 1).sum())
    if 40 <= h <= 140 and 40 <= w <= 140 and cnt > 0.35 * h * w and cnt > 1000:
        cy = (sl[0].start + sl[0].stop) / 2; cx = (sl[1].start + sl[1].stop) / 2
        box = im[sl[0].start - 10:sl[0].stop + 10, sl[1].start - 10:sl[1].stop + 10].reshape(-1, 3)
        reddish = ((box[:, 0] > 170) & (box[:, 1] < 120) & (box[:, 2] < 90)).mean()
        purple = ((box[:, 2] > box[:, 1] + 30) & (box[:, 0] > box[:, 1] + 10)).mean()
        # the area under it: the label most common in a ring around the blob
        ring = lab[max(0, sl[0].start - 25):sl[0].stop + 25, max(0, sl[1].start - 25):sl[1].stop + 25]
        vals, cnts = np.unique(ring[ring > 0], return_counts=True)
        vals = [v for v in zip(vals, cnts) if v[0] in masks]
        under = int(max(vals, key=lambda v: v[1])[0]) if vals else None
        icons.append(dict(x=cx, y=cy, w=w, h=h, red=round(float(reddish), 3), purple=round(float(purple), 3), area=under))
red = (r > 170) & (g < 125) & (b < 95)
rl, rn = ndimage.label(ndimage.binary_closing(red, iterations=6))
for i, sl in enumerate(ndimage.find_objects(rl)):
    h = sl[0].stop - sl[0].start; w = sl[1].stop - sl[1].start
    cnt = int((rl[sl] == i + 1).sum())
    around = white[max(0, sl[0].start - 15):sl[0].stop + 15, max(0, sl[1].start - 15):sl[1].stop + 15].mean()
    if cnt > 700 and 25 <= h <= 130 and 25 <= w <= 130 and around > 0.12:
        cy = (sl[0].start + sl[0].stop) / 2; cx = (sl[1].start + sl[1].stop) / 2
        if any(abs(ic['x'] - cx) < 50 and abs(ic['y'] - cy) < 50 for ic in icons):
            for ic in icons:
                if abs(ic['x'] - cx) < 50 and abs(ic['y'] - cy) < 50: ic['red'] = 1.0
            continue
        ring = lab[max(0, sl[0].start - 40):sl[0].stop + 40, max(0, sl[1].start - 40):sl[1].stop + 40]
        vals, cnts = np.unique(ring[ring > 0], return_counts=True)
        vals = [v for v in zip(vals, cnts) if v[0] in masks]
        under = int(max(vals, key=lambda v: v[1])[0]) if vals else None
        icons.append(dict(x=cx, y=cy, w=w, h=h, red=1.0, purple=0.0, area=under))
np.save(outj.replace('.json', '.npy'), lab.astype(np.int32))
json.dump(dict(width=W, height=H, areas=areas, pairs=pairs, icons=icons), open(outj, 'w'), indent=1)
# a check picture: outlines, labels, icons
v = img.copy()
d = ImageDraw.Draw(v)
try:
    font = ImageFont.truetype('/System/Library/Fonts/Supplemental/Arial Bold.ttf', 34)
except Exception:
    font = None
edge = np.zeros((H, W), bool)
for a in areas:
    m = masks[a['label']]
    edge |= m & ~ndimage.binary_erosion(m, iterations=3)
v = np.asarray(v).copy(); v[edge] = (255, 0, 255); v = Image.fromarray(v); d = ImageDraw.Draw(v)
for a in areas:
    d.text((a['cx'] - 20, a['cy'] - 20), ('S' if a['kind'] == 'sea' else 'L') + str(a['label']), fill=(255, 255, 0) if a['kind'] == 'sea' else (255, 0, 0), font=font, stroke_width=3, stroke_fill=(0, 0, 0))
for ic in icons:
    col = (255, 60, 0) if ic['red'] > 0.02 else (160, 0, 255)
    d.rectangle((ic['x'] - ic['w'] / 2, ic['y'] - ic['h'] / 2, ic['x'] + ic['w'] / 2, ic['y'] + ic['h'] / 2), outline=col, width=6)
v.save(outv, quality=80)
print(len(areas), 'areas', sum(a['kind'] == 'land' for a in areas), 'land', len(icons), 'icons')
