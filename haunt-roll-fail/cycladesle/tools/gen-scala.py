import json, math, sys
names = ["Naxos", "Paros", "Andros", "Tinos", "Mykonos", "Syros", "Milos", "Ios", "Amorgos", "Kea", "Serifos", "Sifnos", "Thira", "Kythnos", "Folegandros", "Anafi", "Sikinos", "Kimolos", "Donousa", "Delos"]
dirs = ["East", "Southeast", "South", "Southwest", "West", "Northwest", "North", "Northeast"]
out = []
for key, n in [("three", 6), ("four", 8), ("five", 10)]:
    d = json.load(open('seg/f%d.json' % n))
    A = d['areas']
    by = {a['label']: a for a in A}
    isl = {}
    for a in A:
        if a['island']: isl.setdefault(a['island'], []).append(a)
    order = sorted(isl, key=lambda k: (round(sum(a['y'] for a in isl[k]) / len(isl[k]) / 300), sum(a['x'] for a in isl[k]) / len(isl[k])))
    nm = {}
    for i, k in enumerate(order):
        l = isl[k]
        base = names[i]
        if len(l) == 1:
            nm[l[0]['label']] = base
        else:
            cx = sum(a['x'] for a in l) / len(l); cy = sum(a['y'] for a in l) / len(l)
            ds = [dirs[round(math.atan2(a['y'] - cy, a['x'] - cx) / (math.pi / 4)) % 8] for a in l]
            if len(set(ds)) < len(ds):
                for j, a in enumerate(sorted(l, key=lambda a: (a['y'], a['x']))): nm[a['label']] = base + " " + "I II III IV V VI".split()[j]
            else:
                for a, dd in zip(l, ds): nm[a['label']] = base + " " + dd
    seas = sorted([a for a in A if a['kind'] == 'sea'], key=lambda a: (round(a['y'] / 250), a['x']))
    for i, a in enumerate(seas): nm[a['label']] = "Sea " + str(i + 1)
    rows = []
    for a in sorted(A, key=lambda a: (a['kind'], nm[a['label']])):
        isle = names[order.index(a['island'])] if a['island'] else ""
        rows.append('        d(%s, "%s", "%s", %d, %d, %d, %s, $(%s), $(%s),\n            "%s"),' % (
            'true' if a['kind'] == 'sea' else 'false', nm[a['label']], isle, a['x'], a['y'], a['prosperity'], 'true' if a['priestess'] else 'false',
            ', '.join('(%d, %d)' % tuple(s) for s in a['sites']),
            ', '.join('"%s"' % nm[x] for x in a['neighbors']),
            ' '.join('%d' % v for p in a['poly'] for v in p)))
    out.append('    val %s = Board("%s", "map-%d", %d, %d, $(\n%s\n    ))\n' % (key, key, n, d['width'], d['height'], '\n'.join(rows)))
open(sys.argv[1], 'w').write('\n'.join(out))
