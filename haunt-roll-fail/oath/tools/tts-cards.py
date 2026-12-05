#!/usr/bin/env python3
"""Writes oath/CARDS.md from Leder Games' official Oath TTS mod (Steam Workshop 1982113586).

Get the save without Steam (as for Northgard, see nort/HANDOFF.md):
  curl -s -X POST https://api.steampowered.com/ISteamRemoteStorage/GetPublishedFileDetails/v1/ \
       -d 'itemcount=1&publishedfileids[0]=1982113586'   # its file_url is the save
  curl -sL -o oath-save.bin <file_url>
then: python3 tts-cards.py oath-save.bin ../CARDS.md   (needs `pip install pymongo` for bson)
"""
import bson, collections, sys

ORDER = ["Sites", "Starting Denizen Cards"] + ["Archive: " + s for s in ("Arcane", "Beast", "Discord", "Hearth", "Nomad", "Order")] + ["Relics", "Edifices / Ruins", "Visions"]


def walk(objs, path=""):
    for o in objs:
        yield o, path
        yield from walk(o.get("ContainedObjects") or [], path + "/" + (o.get("Nickname") or o.get("Name")))


def main(src, out):
    save = bson.decode(open(src, "rb").read())
    bags = collections.OrderedDict()
    for o, path in walk(save.get("ObjectStates") or []):
        if o.get("Name") in ("Card", "CardCustom") and o.get("Nickname") and path.startswith("/Bag/"):
            names = bags.setdefault(" ".join(path[len("/Bag/"):].split()), [])
            name = o["Nickname"].strip()
            if name not in names:
                names.append(name)

    lines = ["# Oath card list", "",
             "Card names by the bag they sit in, read from Leder Games' official Tabletop Simulator mod",
             "(\"Oath Official Scripted\", Steam Workshop 1982113586, card art version 3_2_0, updated 2021-07-01) by",
             "`tools/tts-cards.py`. Names only: suits, costs and powers are printed on the card art and still have to",
             "be transcribed (see `HANDOFF.md`). The Grand Scepter (the Chancellor's starting relic) isn't in a bag,",
             "and the mod's Tutorial Pack bags (the Playbook's walkthroughs) are left out.", ""]
    for b in ORDER:
        if b in bags:
            lines += [f"## {b} ({len(bags[b])})", "", ", ".join(bags[b]) + ".", ""]
    open(out, "w").write("\n".join(lines))
    print({b: len(bags[b]) for b in ORDER if b in bags})


if __name__ == "__main__":
    main(*sys.argv[1:3])
