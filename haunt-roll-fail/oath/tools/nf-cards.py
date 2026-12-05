#!/usr/bin/env python3
"""Writes oath/cards.json and oath/CARDS.md, the New Foundations cards, from Buried Giant's official card database.

The database is the one the rulebook links ("detailed card database"): https://cards.buriedgiant.com, data at
https://cardcdn.buriedgiant.com/cards.json (every Leder/Buried Giant game; each card's id, name, text, tags,
image, and for sites `meta` with capacity and defense). Usage, from oath/tools:

  python3 nf-cards.py            # downloads cards.json
  python3 nf-cards.py cards.json # or reads a saved copy

The core New Foundations game is every Oath card tagged "New Foundations" outside the Clockwork Adversaries
(Clockwork, Queen of Shadows) and the optional Denizen Deck product (60 more denizens, kept with "addon": true).
Cards tagged "Base Game Only" are the first edition's and are left out.
"""
import collections, json, os, sys, urllib.request

SUITS = ["Arcane", "Beast", "Discord", "Hearth", "Nomad", "Order"]
KINDS = ["Site", "Relic", "Edifice", "Legacy", "Setup", "Vision", "Banner", "Oathkeeper Goal", "Chronicle"]
ACTIONS = ["Search", "Travel", "Campaign", "Muster", "Trade", "Forge", "Recover", "Challenge"]
HERE = os.path.dirname(os.path.abspath(__file__))

# Not in the card database: each site's relic slots, Homeland suit and Enduring, from the site scripts of the
# community TTS mod "Oath: New Foundations" (Workshop 3352571392; "RelicSlots=", "<Suit>Homeland=", "Enduring=").
SITE_EXTRA = {
    "Shrouded Woods": (2, None), "Great Slum": (0, "Discord"), "Painted Towers": (0, "Order"), "Rocky Coast": (0, None),
    "Narrow Pass": (1, None), "Golden Valley": (0, "Hearth"), "Green Shore": (0, None), "Tidal Marshes": (0, None),
    "Headwaters": (1, None), "Fair Isle": (1, None), "Salt Flats": (1, None), "Solitary Pillar": (2, None),
    "Hidden Place": (1, None), "Steppe": (0, "Nomad"), "Buried Giant": (2, None), "Riverbank": (0, None),
    "Broken Peaks": (2, None), "Desolate Shore": (2, None), "Standing Stones": (0, "Arcane"), "Dunes": (1, None),
    "Deep Woods": (0, "Beast"), "Sunken Isles": (3, None), "Mines": (2, None), "Ancient City": (0, None),
}
ENDURING = {"Ancient City"}


def kind(card):
    for k in KINDS:
        if k in card["tags"]:
            return k
    return "Denizen"


def load(arg):
    if arg:
        return json.load(open(arg))
    req = urllib.request.Request("https://cardcdn.buriedgiant.com/cards.json", headers={"User-Agent": "Mozilla/5.0"})
    return json.load(urllib.request.urlopen(req))


def main(arg=None):
    cards = []
    for c in load(arg):
        tags = c.get("tags", [])
        if c.get("game") != "oath" or "New Foundations" not in tags or {"Clockwork", "Queen of Shadows"} & set(tags):
            continue
        entry = {
            "id": c["id"],
            "name": c["name"].replace(" (NF)", ""),
            "kind": kind(c),
            "suit": next((t for t in tags if t in SUITS), None),
            "action": next((t for t in tags if t in ACTIONS), None),
            "battlePlan": "Battle Plan" in tags,
            "side": "intact" if "Intact" in tags else "ruined" if "Ruined" in tags else None,
            "flipSide": c.get("flipSide"),
            "meta": c.get("meta"),
            "text": c.get("text", ""),
            "image": c.get("image"),
        }
        if entry["kind"] == "Site":
            slots, homeland = SITE_EXTRA[entry["name"]]
            entry["meta"] = dict(entry.get("meta") or {}, relicSlots=slots, **({"homeland": homeland} if homeland else {}),
                                 **({"enduring": True} if entry["name"] in ENDURING else {}))
        if c.get("product") == "denizen-deck":
            entry["addon"] = True
        cards.append({k: v for k, v in entry.items() if v not in (None, False, "")})

    cards.sort(key=lambda c: (c.get("addon", False), KINDS.index(c["kind"]) if c["kind"] in KINDS else -1, c.get("suit", ""), c["id"]))
    json.dump(cards, open(os.path.join(HERE, "..", "cards.json"), "w"), indent=1, ensure_ascii=False)

    core = [c for c in cards if not c.get("addon")]
    counts = collections.Counter(c["kind"] for c in core)
    lines = ["# Oath: New Foundations card list", "",
             "Every card of the core New Foundations game, from Buried Giant's official card database",
             "(https://cards.buriedgiant.com, the one the rulebook links), made with `cards.json` by `tools/nf-cards.py`.",
             "`cards.json` has each card's text, suit, action tag, site capacity and defense, and image. Not here: the",
             "Clockwork Adversaries (solo and co-op) and the optional Denizen Deck (60 more denizens, in `cards.json`",
             "with `\"addon\": true`).", "",
             "Counts: " + ", ".join(f"{counts[k]} {k.lower()}" for k in ["Denizen"] + KINDS if counts[k]) +
             " (edifices and some setup and Chronicle cards are two entries, one per side).", ""]
    den = [c for c in core if c["kind"] == "Denizen"]
    for s in SUITS:
        names = [c["name"] for c in den if c.get("suit") == s]
        lines += [f"## {s} denizens ({len(names)})", "", ", ".join(names) + ".", ""]
    for k in KINDS:
        group = [c for c in core if c["kind"] == k]
        if k == "Edifice":
            group = [c for c in group if c.get("side") == "intact"]
            names = [f"{c['name']} ({c.get('suit', '-')}) / " + next((d["name"] for d in core if d["id"] == c.get("flipSide")), "?") for c in group]
            lines += [f"## Edifices ({len(group)}, intact / ruined)", "", ", ".join(names) + ".", ""]
            continue
        if k == "Site":
            def site(c):
                m = c["meta"]
                extra = ([m["homeland"] + " Homeland"] if "homeland" in m else []) + (["Enduring"] if m.get("enduring") else [])
                return f"{c['name']} ({m['cardcapacity']} cards, {m['defense']} defense, {m['relicSlots']} relic slots" + "".join(", " + e for e in extra) + ")"
            names = [site(c) for c in group]
        else:
            names = [c["name"] for c in group]
        title = {"Legacy": "Legacies", "Setup": "Setup cards", "Chronicle": "Chronicle cards"}.get(k, k + "s")
        lines += [f"## {title} ({len(group)})", "", ", ".join(names) + ".", ""]
    open(os.path.join(HERE, "..", "CARDS.md"), "w").write("\n".join(lines))
    print(len(cards), "cards;", dict(counts), "+", len(cards) - len(core), "add-on")


if __name__ == "__main__":
    main(*sys.argv[1:2])
