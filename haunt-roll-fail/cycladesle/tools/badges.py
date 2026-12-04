import sys, json
import numpy as np
from PIL import Image, ImageDraw
from scipy import ndimage
src, js, outv = sys.argv[1:4]
img = Image.open(src).convert('RGB'); im = np.asarray(img).astype(int)
r, g, b = im[..., 0], im[..., 1], im[..., 2]
m = (np.abs(r - 232) < 16) & (np.abs(g - 189) < 16) & (np.abs(b - 125) < 22)
m = ndimage.binary_closing(m, iterations=4)
m = ndimage.binary_fill_holes(m)
m = ndimage.binary_opening(m, iterations=3)
lab, n = ndimage.label(m)
out = []
for i, sl in enumerate(ndimage.find_objects(lab)):
    h = sl[0].stop - sl[0].start; w = sl[1].stop - sl[1].start
    c = int((lab[sl] == i + 1).sum())
    inner = im[sl][lab[sl] == i + 1]
    dark = ((inner.max(axis=1) < 190) & (inner[:, 0] < 200)).mean()
    if 0.06 < dark < 0.45 and 38 <= h <= 85 and 38 <= w <= 85 and c > 0.55 * h * w and 0.6 < h / w < 1.6:
        out.append(dict(x=(sl[1].start + sl[1].stop) / 2, y=(sl[0].start + sl[0].stop) / 2, w=w, h=h, fill=round(c / h / w, 2), dark=round(float(dark), 2)))
d = json.load(open(js)); d['badges'] = out; json.dump(d, open(js, 'w'), indent=1)
v = Image.open(outv); dr = ImageDraw.Draw(v)
for o in out:
    dr.ellipse((o['x'] - 40, o['y'] - 40, o['x'] + 40, o['y'] + 40), outline=(0, 255, 0), width=7)
v.save(outv, quality=80); print(len(out), 'badges')
