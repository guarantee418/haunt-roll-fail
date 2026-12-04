# Final map data: islands, neighbours (by shared border length), icons and sites per area, outlines; a check picture.
import sys; sys.setrecursionlimit(100000)
# Usage: finalize.py map.png mN.json fix.json out.json check.jpg
import sys, json
import numpy as np
from PIL import Image, ImageDraw, ImageFont
from scipy import ndimage
src, js, fixf, outj, outv = sys.argv[1:6]
d = json.load(open(js)); fix = json.load(open(fixf))
lab = np.load(js.replace('.json', '.npy'))
H, W = lab.shape
areas = {a['label']: a for a in d['areas']}
masks = {k: ndimage.binary_fill_holes(lab == k) for k in areas}
def near(x, y, p): return abs(x - p[0]) < 45 and abs(y - p[1]) < 45
def area_at(x, y, kind=None):
    x, y = int(x), int(y)
    best = None
    for k, m in masks.items():
        if kind and areas[k]['kind'] != kind: continue
        y0, y1, x0, x1 = max(0, y - 60), min(H, y + 60), max(0, x - 60), min(W, x + 60)
        sub = m[y0:y1, x0:x1]
        if sub.any():
            ys, xs = np.nonzero(sub)
            dd = ((ys + y0 - y) ** 2 + (xs + x0 - x) ** 2).min()
            if best is None or dd < best[0]: best = (dd, k)
    return best[1]
# neighbours: the border two areas share, in pixels of length
nb = {}
for p in d['pairs']:
    if p['d'] > 18: continue
    a, b = p['a'], p['b']
    da = ndimage.binary_dilation(masks[a], iterations=12)
    db = ndimage.binary_dilation(masks[b], iterations=12)
    nb[(a, b)] = int((da & db).sum() / 24)
edges = [(a, b) for (a, b), l in nb.items() if l >= fix.get('minBorder', 20)]
weak = sorted([(l, a, b) for (a, b), l in nb.items() if l < 60])
# islands
parent = {k: k for k in areas}
def find(k):
    while parent[k] != k: k = parent[k]
    return k
for a, b in edges:
    if areas[a]['kind'] == 'land' and areas[b]['kind'] == 'land': parent[find(a)] = find(b)
# icons
icons = [i for i in d['icons'] if not any(near(i['x'], i['y'], p) for p in fix.get('dropIcons', []))]
for x, y, kind in fix.get('addIcons', []): icons.append(dict(x=x, y=y, red=1.0 if kind == 'priestess' else 0.0, area=None))
badges = [b for b in d['badges'] if not any(near(b['x'], b['y'], p) for p in fix.get('dropBadges', []))]
for x, y in fix.get('addBadges', []): badges.append(dict(x=x, y=y))
def trace(m):
    # Moore boundary tracing of the largest blob, on a mask padded by one
    m = np.pad(m, 1)
    ys, xs = np.nonzero(m)
    i = np.lexsort((xs, ys))[0]
    start = (ys[i], xs[i])
    dirs = [(-1, 0), (-1, 1), (0, 1), (1, 1), (1, 0), (1, -1), (0, -1), (-1, -1)]
    pts = [start]; cur = start; back = 6
    for _ in range(200000):
        for j in range(8):
            dd = (back + 1 + j) % 8
            ny, nx = cur[0] + dirs[dd][0], cur[1] + dirs[dd][1]
            if m[ny, nx]:
                back = (dd + 4) % 8
                cur = (ny, nx)
                break
        if cur == start: break
        pts.append(cur)
    return [(x - 1, y - 1) for y, x in pts]
def dp(pts, eps):
    if len(pts) < 3: return pts
    a, b = np.array(pts[0], float), np.array(pts[-1], float)
    P = np.array(pts, float)
    ab = b - a
    n = np.hypot(*ab)
    dist = np.abs(ab[0] * (P[:, 1] - a[1]) - ab[1] * (P[:, 0] - a[0])) / n if n > 0 else np.hypot(*(P - a).T)
    i = int(dist.argmax())
    if dist[i] > eps: return dp(pts[:i + 1], eps)[:-1] + dp(pts[i:], eps)
    return [pts[0], pts[-1]]
def outline(m):
    sm = m[::3, ::3]
    lab2, n2 = ndimage.label(sm)
    if n2 > 1:
        sz = ndimage.sum(sm, lab2, range(1, n2 + 1)); sm = lab2 == (int(np.argmax(sz)) + 1)
    pts = trace(sm)
    half = len(pts) // 2
    pp = dp(pts[:half + 1], 1.7)[:-1] + dp(pts[half:] + [pts[0]], 1.7)[:-1]
    return [[int(x * 3), int(y * 3)] for x, y in pp]
out = []
for k, a in areas.items():
    m = masks[k]
    dt = ndimage.distance_transform_edt(m)
    cy, cx = np.unravel_index(dt.argmax(), dt.shape)
    poly = outline(m)
    out.append(dict(label=k, kind=a['kind'], x=int(cx), y=int(cy), island=find(k) if a['kind'] == 'land' else None,
                    poly=poly, prosperity=0, priestess=False, sites=[], icons=[]))
by = {o['label']: o for o in out}
for i in icons:
    k = area_at(i['x'], i['y'])
    o = by[k]
    if i['red'] > 0.5: o['priestess'] = True
    else: o['prosperity'] += 1
    o['icons'].append([int(i['x']), int(i['y'])])
for b in badges:
    k = area_at(b['x'], b['y'], 'land')
    by[k]['sites'].append([int(b['x']), int(b['y'])])
for o in out:
    o['neighbors'] = sorted({b for a, b in edges if a == o['label']} | {a for a, b in edges if b == o['label']})
json.dump(dict(width=W, height=H, areas=out), open(outj, 'w'))
print('areas', len(out), 'land', sum(o['kind'] == 'land' for o in out), 'islands', len({o['island'] for o in out if o['island']}),
      'sites', sum(len(o['sites']) for o in out), 'prosperity', sum(o['prosperity'] for o in out), 'priestess', sum(o['priestess'] for o in out))
print('weak borders', weak)
for o in out:
    if o['kind'] == 'sea' and not any(by[n]['kind'] == 'land' for n in o['neighbors']): print('sea without land', o['label'])
    if o['kind'] == 'land' and not any(by[n]['kind'] == 'sea' for n in o['neighbors']): print('land without sea', o['label'])
# check picture: islands tinted, neighbour lines
img = Image.open(src).convert('RGB')
v = np.asarray(img).astype(float)
rng = np.random.default_rng(7)
isl = {}
for o in out:
    if o['island']:
        col = isl.setdefault(o['island'], rng.integers(0, 255, 3))
        v[masks[o['label']]] = v[masks[o['label']]] * 0.55 + col * 0.45
v = Image.fromarray(v.astype(np.uint8)); dr = ImageDraw.Draw(v)
font = ImageFont.truetype('/System/Library/Fonts/Supplemental/Arial Bold.ttf', 30)
for a, b in edges:
    A, B = by[a], by[b]
    col = (255, 255, 255) if A['kind'] == B['kind'] == 'sea' else (255, 0, 0) if A['kind'] == B['kind'] == 'land' else (255, 255, 0)
    dr.line((A['x'], A['y'], B['x'], B['y']), fill=col, width=4)
for o in out:
    t = '%s%d %s%s' % ('S' if o['kind'] == 'sea' else 'L', o['label'], len(o['sites']) * '#', o['prosperity'] * '$' + ('P' if o['priestess'] else ''))
    dr.text((o['x'] - 30, o['y'] - 15), t, fill=(0, 0, 0), font=font, stroke_width=3, stroke_fill=(255, 255, 255))
    for x, y in o['sites']: dr.ellipse((x - 12, y - 12, x + 12, y + 12), fill=(0, 200, 0))
v.thumbnail((2000, 2000)); v.save(outv, quality=80)
