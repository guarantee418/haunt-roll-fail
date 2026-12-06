#!/usr/bin/env python3
# THE RULE INDEXES of Arcs, Cyclades and Company of Heroes for the Discord bot's /rule command (good-game/Lookup.scala), made
# like Northgard's (tools/nort-rules-index.py): a rule is cited by its book, page and section heading (Company of Heroes' with its
# rule number), and the bot shows the page. The sections are listed here by hand, from the headings printed in each book (read off
# the PDFs' heading fonts, 2026-12-06). The PDFs aren't in the repository:
#   arcs-rulebook.pdf           the Arcs rulebook (Leder Games, the one on ledergames.com/arcs)
#   arcs-campaign-rulebook.pdf  the Blighted Reach campaign rulebook (Leder Games)
#   cyclades-rules.pdf          the Cyclades rules (Matagot, the 8-page English rules)
#   coh-rulebook.pdf            the Company of Heroes 2nd Edition rulebook, coh-faction-guide.pdf its Faction Guide and
#   coh-mission-booklet.pdf     its Mission Booklet (all three the PDFs in the Tabletop Simulator mod 2314664989)
# Run it again after adding a book or section:
#   python3 haunt-roll-fail/tools/rulebook-index.py <directory of the PDFs> haunt-roll-fail/webp2 [game ...]
# It writes webp2/lfg/rules-<game>.tsv (book, page, section, image path) and the pages, webp2/lfg/rulebook/<game>/<book>-<page>.webp.
import os, subprocess, sys, tempfile
from PIL import Image

GAMES = {
    "arcs": {
        "base": ("arcs-rulebook.pdf", "Rulebook"),
        "campaign": ("arcs-campaign-rulebook.pdf", "Blighted Reach campaign rulebook"),
    },
    "cyclades": {
        "rules": ("cyclades-rules.pdf", "Rules"),
    },
    "tactics": {
        "rules": ("coh-rulebook.pdf", "Rulebook"),
        "guide": ("coh-faction-guide.pdf", "Faction Guide"),
        "missions": ("coh-mission-booklet.pdf", "Mission Booklet"),
    },
}

# game, book, PDF page, section
SECTIONS = """
arcs base 2 Introduction
arcs base 2 What's in the Box
arcs base 2 Galaxy Map (components)
arcs base 2 Player Pieces
arcs base 3 Cards (components)
arcs base 3 Other Pieces
arcs base 4 Setup
arcs base 4 Set Up Table
arcs base 4 Set Up Players
arcs base 4 Draw Starting Hands
arcs base 5 Quickstart Setup
arcs base 6 The Arc of Play
arcs base 6 Core Concepts
arcs base 6 Objectives
arcs base 6 Galaxy Map
arcs base 6 Planets and Wormholes
arcs base 6 Void
arcs base 6 Slots
arcs base 6 Public Objectives
arcs base 7 Control
arcs base 7 Influence (core concept)
arcs base 7 Player Board
arcs base 7 Damage
arcs base 7 Tech Slots
arcs base 7 Hold
arcs base 7 Flip Buildings
arcs base 7 Tip Units
arcs base 7 Market Spaces
arcs base 7 Blight
arcs base 8 Playing a Round
arcs base 8 Player with Initiative Takes Turn
arcs base 8 Production
arcs base 8 Aggression
arcs base 8 Mobilization
arcs base 8 Construction
arcs base 9 Other Players Take Turns
arcs base 9 Check Initiative and Discard Cards
arcs base 9 Check for New Round
arcs base 10 Actions
arcs base 10 Extract
arcs base 10 Build
arcs base 10 Build Cost
arcs base 11 Move
arcs base 11 Research
arcs base 11 Influence
arcs base 11 Repair
arcs base 11 Tech Slot Icons
arcs base 12 Battle
arcs base 12 Armed Border
arcs base 12 Assault
arcs base 12 Bombard
arcs base 12 Raid
arcs base 12 Half Hit
arcs base 12 Take Hit
arcs base 12 Steal Card
arcs base 14 Ending a Hand
arcs base 14 Resolve Market
arcs base 14 Score and Shift Objectives
arcs base 15 End Game or Advance Hand
arcs base 15 Refill Market
arcs base 15 Draw Cards
arcs base 16 Resources
arcs base 17 The Fine Print
arcs base 17 Player Elimination
arcs base 17 Pieces (limits)
arcs base 17 Rules Hierarchy
arcs base 17 Unclear Choices and Timings
arcs base 17 Private Information
arcs base 17 Negotiations
arcs base 18 Glossary
arcs base 20 Weird Things About Arcs
arcs campaign 2 Introduction (campaign)
arcs campaign 2 What's in the Box (campaign)
arcs campaign 2 Fate Cards & Pieces
arcs campaign 3 Other Cards & Sheets
arcs campaign 4 Act I Setup
arcs campaign 7 Act II & III Setup
arcs campaign 8 The Campaign
arcs campaign 8 Objective (campaign)
arcs campaign 8 Chapter
arcs campaign 9 Grand Ambitions
arcs campaign 9 Final Objective
arcs campaign 10 The Empire
arcs campaign 10 Control & Command
arcs campaign 10 Movement (Empire)
arcs campaign 10 Outlaw
arcs campaign 10 Regent
arcs campaign 10 Imperial
arcs campaign 11 Battle, Harm, & Taxing
arcs campaign 12 Events
arcs campaign 12 Event Cards
arcs campaign 14 Imperial Council
arcs campaign 14 Securing the Council
arcs campaign 14 Imperial Council Decided
arcs campaign 15 The Free States
arcs campaign 16 Summits
arcs campaign 16 Call to Order
arcs campaign 17 Negotiations (Summits)
arcs campaign 18 Crises
arcs campaign 18 Blight Crises
arcs campaign 18 Fate Crises
arcs campaign 18 Court Crises
arcs campaign 19 The Blight
arcs campaign 20 Edicts
arcs campaign 20 Govern the Imperial Reach
arcs campaign 21 Imperial Trust
arcs campaign 21 Guild Envoys Depart
arcs campaign 22 Flagships
arcs campaign 22 Upgrades & Armor
arcs campaign 23 Flagship Battles
arcs campaign 24 Flagships in Events
arcs campaign 25 Lore & Flagships
arcs campaign 25 Flagship Upgrade Benefits
arcs campaign 25 Resettling Flagships
arcs campaign 27 New Rules & Terms
arcs campaign 27 Protected Guild Cards
arcs campaign 27 Attaching Cards
arcs campaign 27 Harm
arcs campaign 27 Tokens
arcs campaign 28 Intermission
arcs campaign 28 Resolve Fate
arcs campaign 28 Clear Court
arcs campaign 28 Clear Pieces
arcs campaign 28 Repair & Destroy Pieces
arcs campaign 29 Shift Initiative & Power
arcs campaign 29 Choose Fate
arcs campaign 29 Next Act?
arcs campaign 30 Packing Up
cyclades rules 1 Goal of the Game
cyclades rules 1 Game Setup
cyclades rules 1 Contents
cyclades rules 2 The Game
cyclades rules 2 Explanation of a Cycle
cyclades rules 2 Mythological Creatures
cyclades rules 2 The Gods
cyclades rules 2 Revenues
cyclades rules 3 Offerings
cyclades rules 3 Performing Actions
cyclades rules 3 Call Mythological Creatures
cyclades rules 4 Recruit
cyclades rules 4 Build
cyclades rules 4 Poseidon
cyclades rules 4 Ares
cyclades rules 4 Zeus
cyclades rules 4 Athena
cyclades rules 4 Recruit Fleets
cyclades rules 4 Recruit Troops
cyclades rules 4 Recruit Priests
cyclades rules 4 Recruit Philosophers
cyclades rules 5 Special Action
cyclades rules 5 Move Fleets
cyclades rules 5 Move Troops
cyclades rules 5 Explanation of Battle
cyclades rules 6 Apollo
cyclades rules 6 End of the Round
cyclades rules 6 End of the Game and Victory
cyclades rules 6 The Metropolises
cyclades rules 6 2 Player Game
cyclades rules 7 Initial Setup for 2 and 3 Players
cyclades rules 8 Initial Setup for 4 and 5 Players
tactics rules 2 1.0 Introduction
tactics rules 3 1.1 Components
tactics rules 6 2.1 First Game Rules
tactics rules 6 2.2 Objective and Game Setup
tactics rules 8 2.3 Unit Types
tactics rules 8 2.4 Spawning Starting Infantry
tactics rules 9 3.0 Round Overview
tactics rules 9 4.0 Maneuver Phase: Step 1 Turn Order
tactics rules 10 4.0.1 Operations Deck (Full Game Rules)
tactics rules 11 4.1 Maneuver Phase: Step 2 Spending CP
tactics rules 11 4.1.1 Maneuver: Infantry
tactics rules 12 4.1.2 Maneuver: Infantry, Emplacements, Set-Up
tactics rules 13 4.1.3 Maneuver: Machine Gun Pinning, Firing Arcs
tactics rules 14 4.1.4 Maneuver: Overwatch Pinning (Full Game Rules)
tactics rules 14 4.1.5 Maneuver: Light Vehicles
tactics rules 15 4.1.6 Maneuver: Heavy Vehicles
tactics rules 15 4.1.7 Maneuver: Heavy Vehicles (Full Game Rules)
tactics rules 16 4.2 Maneuver: Step 3 Retreat (Full Game Rules)
tactics rules 16 5.0 Damage Phase: Overview
tactics rules 16 5.0.1 Overview: Assignment, Steps 1 to 2
tactics rules 16 5.0.2 Damage: Heavy Vehicles (Full Game Rules)
tactics rules 17 5.0.3 Overview: Resolution, Steps 3 to 5
tactics rules 17 5.1 Damage Assignment: Sight and Range
tactics rules 18 5.2 Damage: Damage Types
tactics rules 19 5.3 Damage: Variable HE Damage
tactics rules 19 5.3.1 Damage: HE Splash Damage (Full Game Rules)
tactics rules 20 5.4 Defenses: Defense Rolls
tactics rules 20 5.5 Resistance Defense Matrix
tactics rules 21 5.6 Static Defenses
tactics rules 21 5.6.1 Static Defenses: Building Rules
tactics rules 22 5.6.2 Static Defenses: Cover Lines
tactics rules 22 5.7 Heavy Vehicle Static Frontal Armor Defense (Full Game Rules)
tactics rules 23 6.0 Assault (Full Game Rules)
tactics rules 24 7.0 Supply Phase: Overview
tactics rules 24 7.1 Supply: Step 1 Neutralize, Capture, Adjust Incomes
tactics rules 24 7.2 Supply: Step 2 Collect Resources
tactics rules 25 7.3 Supply: Step 3 Check End Game Trigger
tactics rules 25 7.4 Supply: Step 4 Purchasing
tactics rules 26 7.5 Supply: Experience and Destroyed Unit VP
tactics rules 26 7.6 Supply: Step 5 Finish Retreats, Remove Pins, Reinforce, Repair
tactics rules 27 8.0 Commander Cards
tactics rules 27 8.1 Commander Details
tactics rules 28 8.2 Commander (Full Game Rules)
tactics rules 28 9.0 Lost Brigades Expansion (Full Game Rules)
tactics rules 28 10.0 Full Game Map Features
tactics rules 28 10.1 Full Game Map Features: Bunkers
tactics rules 29 10.2 Full Game Map Features: Multi-Hex Buildings and Cathedral
tactics rules 29 10.3 Full Game Map Features: Terrain Pack 3 Cover
tactics rules 30 10.4 Full Game Map Features: Ice Rules
tactics rules 30 11.0 Odd Number / Three Player Games
tactics rules 30 12.0 Full Game: Modes, Variants, Terrain Packs
tactics rules 33 13.0 Glossary
tactics guide 2 2.0 Commander FAQ
tactics guide 3 2.1 US Commander FAQ
tactics guide 4 2.2 Wehrmacht Commander FAQ
tactics guide 5 2.3 Soviet Commander FAQ
tactics guide 6 2.4 British Commander FAQ
tactics guide 7 2.5 OKW Commander FAQ
tactics guide 8 2.6 Universal Commander FAQ
tactics guide 13 3.3 US Lost Brigades
tactics guide 19 4.3 Wehrmacht Lost Brigades
tactics guide 25 5.3 British Lost Brigades
tactics guide 32 6.3 Soviet Lost Brigades
tactics guide 38 7.3 OKW Lost Brigades
tactics guide 39 8.0 Universal Lost Brigades
tactics missions 2 Map Setup and Overview
tactics missions 4 Core Maps Features
tactics missions 5 LMP Maps and 1st Edition Updates
"""

def main():
    src, webp = sys.argv[1], sys.argv[2]
    only = set(sys.argv[3:]) or set(GAMES)
    for game, books in GAMES.items():
        if game not in only:
            continue
        out_dir = os.path.join(webp, "lfg", "rulebook", game)
        os.makedirs(out_dir, exist_ok=True)
        rows, pages = [], set()
        for line in SECTIONS.strip().splitlines():
            g, book, page, section = line.split(" ", 3)
            if g != game:
                continue
            path = "webp2/lfg/rulebook/%s/%s-%s.webp" % (game, book, page)
            rows.append((books[book][1], page, section, path))
            pages.add((book, int(page)))
        with tempfile.TemporaryDirectory() as tmp:
            for book, page in sorted(pages):
                png = os.path.join(tmp, "p")
                subprocess.run(["pdftoppm", "-f", str(page), "-l", str(page), "-r", "150", "-png", "-singlefile",
                                os.path.join(src, books[book][0]), png], check=True)
                im = Image.open(png + ".png").convert("RGB")
                # Discord shows it small and opens it full size: wide enough to read, light enough to load
                w = 1400 if im.width < im.height else 2400
                if im.width > w:
                    im = im.resize((w, round(im.height * w / im.width)), Image.LANCZOS)
                im.save(os.path.join(out_dir, "%s-%d.webp" % (book, page)), "WEBP", quality=72, method=6)
        with open(os.path.join(webp, "lfg", "rules-%s.tsv" % game), "w", encoding="utf-8") as f:
            f.write("book\tpage\tsection\tpath\n")
            for r in rows:
                f.write("\t".join(r) + "\n")
        print("rulebook-index:", game, len(rows), "sections,", len(pages), "pages")

if __name__ == "__main__":
    main()
