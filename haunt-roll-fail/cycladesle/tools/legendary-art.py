# Art for Cyclades: Legendary Edition (cycladesle) from the Tabletopia room's sprites and maps.
# Usage: le_art.py <cut_sprites> <maps dir> <cyclades images> <out images>
import sys, os, glob, shutil
from PIL import Image, ImageDraw, ImageOps, ImageEnhance
src, maps, old, out = sys.argv[1:5]
def sp(prefix, k='00'):
    return Image.open(glob.glob(os.path.join(src, prefix + '__*_%s_*.png' % k))[0]).convert('RGBA')
def save(im, n, q=86):
    p = os.path.join(out, n + '.webp'); os.makedirs(os.path.dirname(p), exist_ok=True); im.save(p, 'WEBP', quality=q, method=6)
def width(im, w):
    return im.resize((w, round(im.height * w / im.width)), Image.LANCZOS)
for n in (6, 8, 10):
    save(Image.open(os.path.join(maps, 'map-%dtiles.png' % n)).convert('RGB'), 'map-%d' % n, 80)
gods = {'zeus': 'Tiles__9gjhqepydfrlqbjcexamb0', 'athena': 'Tiles__hlh5rxy1uenlhaorx3hpi4', 'poseidon': 'Tiles__poseidon_tile', 'ares': 'Tiles__ares_tile', 'hera': 'Tiles__q93q149wjr00usc0rs7ux0'}
for g, p in gods.items():
    t = sp(p).convert('RGB'); save(width(t, 720), 'god/' + g)
    save(width(sp(p, '01').convert('RGB'), 720), 'god/' + g + '-down')
    h = t.height
    head = t.crop((int(h * 0.06), int(h * 0.06), int(h * 0.94), int(h * 0.94))).resize((160, 160), Image.LANCZOS)
    m = Image.new('L', (160, 160), 0); ImageDraw.Draw(m).ellipse((2, 2, 157, 157), fill=255); head.putalpha(m)
    save(head, 'god/head-' + g)
for f in ('apollo.webp', 'head-apollo.webp'):
    shutil.copy(os.path.join(old, 'god', f), os.path.join(out, 'god', f))
creatures = {'harpy': 'harpycard1', 'griffin': 'griffin3', 'giant': 'giantcard', 'dryad': 'dryadcard', 'cyclops': 'cyclopes', 'charon': 'charoncard',
    'graeae': 'graeaecard', 'pegasus': 'pegasuscard', 'satyr': 'satyrcard1', 'sphinx': 'sphynxcard1', 'sylph': 'sylph', 'chimera': 'chimera',
    'cerberus': 'cerberus', 'hydra': 'hydracard2', 'kraken': 'krakencard1', 'polyphemus': 'polyphemus2', 'medusa': 'medusacard1', 'minotaur': 'minotaurcard1'}
for c, p in creatures.items():
    save(width(sp('Cards__' + p).convert('RGB'), 320), 'creature/' + c)
heroes = {'ajax': 'ajax', 'odysseus': 'odysseuscard', 'perseus': 'perseuscard', 'croesus': 'croesus', 'hector': 'hectorcard',
    'penthesilea': 'penthesileacard', 'jason': 'jasoncard', 'helen': 'helencard1', 'pandora': 'charon'}
def token(card, cx, cy, sz, ring):
    w = card.width; r = sz * w / 2
    t = card.crop((round(cx * w - r), round(cy * w - r), round(cx * w + r), round(cy * w + r))).resize((160, 160), Image.LANCZOS).convert('RGBA')
    m = Image.new('L', (160, 160), 0); ImageDraw.Draw(m).ellipse((3, 3, 156, 156), fill=255); t.putalpha(m)
    rg = Image.new('RGBA', (160, 160), (0, 0, 0, 0)); ImageDraw.Draw(rg).ellipse((1, 1, 158, 158), outline=ring, width=7)
    return Image.alpha_composite(t, rg)
for h, p in heroes.items():
    card = sp('Cards__' + p).convert('RGB')
    save(width(card, 320), 'hero/' + h)
    save(token(card, 0.5, 0.42, 0.66, (240, 150, 60, 255)), 'herofig/' + h)
for c, (cx, cy, sz) in {'cerberus': (0.5, 0.45, 0.74), 'hydra': (0.5, 0.45, 0.74)}.items():
    save(token(sp('Cards__' + creatures[c]).convert('RGB'), cx, cy, sz, (230, 200, 120, 255)), 'figure/' + c)
save(width(sp('Cards__cartephilosophe').convert('RGB'), 240), 'card/philosopher')
save(width(sp('Cards__cartepretresse').convert('RGB'), 240), 'card/priestess')
for f in glob.glob(os.path.join(old, 'piece', '*.webp')):
    shutil.copy(f, os.path.join(out, 'piece'))  if os.path.isdir(os.path.join(out, 'piece')) else (os.makedirs(os.path.join(out, 'piece')), shutil.copy(f, os.path.join(out, 'piece')))
t = Image.open(os.path.join(old, 'piece', 'troop-red.webp')).convert('RGBA')
g = ImageOps.grayscale(t.convert('RGB')); g = ImageEnhance.Brightness(g).enhance(1.15).convert('RGBA'); g.putalpha(t.getchannel('A'))
save(g, 'piece/mercenary')
print('done')
