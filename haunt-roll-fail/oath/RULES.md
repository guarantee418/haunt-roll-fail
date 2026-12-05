# Oath: Chronicles of Empire and Exile — rules notes

Working notes for the HRF adaptation (package `oath`). Cole Wehrle, Leder Games, 2021; 1–6
players (solo against the Clockwork Prince bot), up to eight rounds.

Sources so far (2026-12-04):

- **RulesPal's summary** of the official rules (https://rulespal.com/oath/rulebook), which names
  Leder's two PDFs as its source. Everything under Rules below is from it.
- **Leder Games' official TTS mod** ("Oath Official Scripted", Steam Workshop 1982113586): the
  component counts, the card names (`CARDS.md`), the art (card sheets, map, player boards,
  reference cards, dice faces at `tts.ledergames.com/Oath/.../3_2_0/`), and each card's FAQ in its
  TTS description.
- **Not yet read:** the official "Law of Oath" (the technical rules, about 3.7 MB) and the
  "Playbook" (about 18.6 MB). Leder's own 2020 link to the Law is dead; RulesPal hosts both
  (`rulespal.com/rulebooks/oath.pdf` and `oath--2.pdf`). Read the Law before building `game.scala`:
  the summary below leaves out numbers the code needs (see Open questions). There is also an
  errata/clarifications PDF (March 2021) to find.

Card text is always right once the cards are transcribed.

## Corrected from the first session's memory

Session 1 wrote this file from memory. Wrong or missing then: the suit is **Arcane** (not
Arcana); Campaigns **roll dice** (attack and defense dice, not a dice-free comparison); Visions
are **drawn from the World Deck** by Search, not dealt to the Chancellor; the four main
actions are six (Search, Muster, Trade, Recover, Campaign, Travel), all on a Supply track; and
there are four Visions with goals plus **Conspiracy**. The regions (Cradle, Provinces,
Hinterland) were right.

## Components (from the mod and the summary)

- **Map**: three regions, the **Cradle** (2 sites), the **Provinces** (3) and the **Hinterland**
  (3), each with a facedown discard pile; six **favor banks** (one per suit); the **World Deck**
  (denizens and Visions); the **Round Track** and the **Visions Drawn** track. 23 site cards in
  all (`CARDS.md`); 8 are on the map in a game.
- **Suits**: Arcane, Beast, Discord, Hearth, Nomad, Order.
- **Cards**: 54 starting denizens, 144 Archive denizens (24 per suit) that the Chronicle adds to
  and removes from the World Deck, 20 relics and the **Grand Scepter**, 6 edifices (one per suit,
  each with a ruined side, e.g. Ancient Forge / Broken Forge), 5 Visions (Conquest, Rebellion,
  Sanctuary, Faith, Conspiracy).
- **Bank**: 10 attack dice, 6 defense dice, the end die, 36 favor, 20 secrets, and the two banner
  placards, the **People's Favor** (a Mob side) and the **Darkest Secret**.
- **Players**: the Chancellor's board, 24 warbands (purple), pawn, Supply marker, the Imperial
  Reliquary placard (holds four relics) and the Grand Scepter; each other player an Exile/Citizen
  board (black, blue, red, white, yellow in the mod), 14 warbands, pawn, Supply marker.
- **Oathkeeper title** (Oathkeeper / Usurper sides) and the four **Oathkeeper goals**: Supremacy
  (rules the most sites), The People (holds the People's Favor), Protection (holds the most relics
  and banners), Devotion (holds the Darkest Secret).
- **Clockwork Prince**: the official solo/bot opponent, with its own board, rules cards and tokens.

Card anatomy: a **denizen** has a suit, maybe a restriction banner (tree: site only; person:
adviser only; chain: locked) and a power. A **site** has a card capacity, a reveal prompt, a
defense die and bandit, a relic Recover cost and a power. A **relic** has a Recover cost and
defense dice. A **banner** has a variable cost and adds defense dice equal to the favor or
secrets on it. An **edifice** replaces a denizen in the Chronicle; only its intact side has a
suit. Most faceup **Visions** give a victory goal; drawing one advances Visions Drawn.

## Rules (RulesPal's summary)

### Setup

1. Deal the Chronicled sites and their attached denizens, edifices and relics to the map:
   Cradle, then Provinces, then Hinterland, top to bottom. Round marker on the star space,
   Visions Drawn on 0, the Chronicled goal reference by the map.
2. 1 favor on the People's Favor, 1 secret on the Darkest Secret; 3 favor in each favor bank
   (4 with 5–6 players).
3. The Chancellor (by tradition the last game's winner) sits next to the Cradle; the others sit
   at random and each picks an Exile/Citizen board on its Chronicled side.
4. Every Supply marker starts on the leftmost Supply space. The Chancellor takes 2 favor and 1
   secret, puts 3 warbands on their board, 2 on the topmost faceup Cradle site and 1 on each other
   faceup site with a denizen or intact edifice. With the Oathkeeper of Devotion goal the
   Chancellor takes the Darkest Secret; with The People, the People's Favor.

### A round

Up to eight rounds. Starting with the Chancellor, clockwise, each player takes a turn: Wake,
Act, Rest. After the last turn, check for a Stable Regime win, then advance the round marker.

- **Wake** (in order): the People's Favor's holder resolves its Wake power (move or place one
  favor to the bank with the least favor; twice on its Mob side; it turns to Mob at 6+ favor). An
  Exile checks for the Usurper and Visionary wins. An Exile holding the Oathkeeper title flips it
  to Usurper. At the Salt Flats, Mine or Drowned City, the player may take a favor or secret from
  it.
- **Act**: any number of actions in any order, each finished before the next, the same one
  repeated if it can be paid for. Spending Supply moves the Supply marker right.
- **Rest** (in order): favor on denizens and edifices returns to its suit's bank; secrets on
  denizens, edifices and relics return to the player's board, face up. The Chancellor and Exiles
  refresh Supply to the space showing the warbands left in their personal bank (a Citizen to the
  Chancellor's Supply), then move one space further left per Supply not spent. Rest powers, once
  each.

### Major actions (cost Supply)

- **Search** (2 Supply, or what the Visions Drawn track shows for the World Deck): draw 3 from the
  World Deck or the region's discard pile. A Vision drawn from the World Deck is announced, stops
  the draw and advances Visions Drawn. Keep one: play it to the site, as an adviser (three at
  most), or (Exiles) as the Revealed Vision; or discard it.
- **Muster** (1): put a favor on a denizen or intact edifice at your site that has none (nor
  secrets); gain two warbands (a Citizen gains purple ones).
- **Trade** (1): put a secret on such a card for 1 favor plus 1 per matching faceup adviser (from
  that suit's bank), or two favor for 1 secret per matching faceup adviser.
- **Recover** (1): take a facedown relic at your site or any banner (even your own), paying its
  cost; banners have seize effects (the People's Favor's payment goes to the banks, the Darkest
  Secret's to its last holder).
- **Campaign** (2): pick a defender at your site (or its bandits), declare targets (their sites,
  relics, banners, pawn and favor), roll attack dice against defense dice, then: the loser kills
  half their force; a winning attacker rules the targeted sites, takes the targeted relics and
  banners, banishes the pawn and burns favor. Battle plans (crowned powers) add or remove dice.
- **Travel** (1–4 by region): move your pawn to any site, flipping and revealing it if facedown.

### Minor actions (no Supply)

Play or discard a facedown adviser; use an "Action:" power; peek at a relic at your site (with
the Grand Scepter, at any relic in the Imperial Reliquary); move warbands to or from your site.
The Grand Scepter's holder may **offer Citizenship** (exactly one Reliquary relic plus binding
promises; an Exile who accepts flips to their Citizen side, swaps their warbands for purple and
joins the Empire) or **exile a Citizen** (five favor, modified). A Citizen may **self-exile** by
giving favor to the Grand Scepter's holder.

The Empire: with Citizens, the Chancellor always holds the Oathkeeper of Supremacy title (all
Imperial players share its power); Imperial players rule every site with purple warbands, help
each other defend, and need the Chancellor's permission to take or swap purple warbands. A
Citizen may campaign against the Chancellor or another Citizen, not counting as Imperial then.

### Powers

Faceup cards, faceup sites, uncovered Reliquary spaces and the Oathkeeper title have powers. You
may use one if you rule the card or your pawn is at its site, paying its cost (placing or burning
favor or secrets). Standalone powers start "Wake:", "Action:", "When played" or "Rest:"; Major
Action Modifiers change an action as it starts; Battle Plans (with a crown) change a Campaign's
dice.

### Winning

- **Usurper**: an Exile holding the title on its Usurper side at their Wake.
- **Visionary**: an Exile at their Wake with a Revealed Vision whose goal they meet, once at least
  three Visions have been drawn: Conquest (most sites), Rebellion (the People's Favor), Sanctuary
  (most relics and banners), Faith (the Darkest Secret).
- **Stable Regime**: at the end of rounds 5, 6 and 7, if the Chancellor or a Citizen is
  Oathkeeper, roll the end die: the Chancellor wins on a 6 (round 5), 5–6 (round 6) or 3–6
  (round 7), or instead a Citizen who meets the Successor goal.
- **War Exhaustion**: after round 8, in order: Empire if an Imperial player is Oathkeeper
  (Chancellor, or a Successor Citizen); a Usurper Exile; a Visionary Exile (ties: Conquest,
  Rebellion, Sanctuary, Faith); else the Empire.

### Writing the Chronicle

The winner, in order: vows an Oath (the goal for the next game); (an Exile winner) offers
Citizenship; cleans up the map and builds edifices (an Imperial winner may build or repair one;
the sites are shuffled and the map rebuilt); adds six cards to the World Deck (by their most
common adviser suit and the favor banks' order); removes six to the Dispossessed; cleans up
relics; saves the map and boards in the World Box; rebuilds the World Deck (2 Visions shuffled
into 10 denizens and 3 into 15, stacked on the rest).

## Open questions (for the Law of Oath)

- **Conspiracy**: the fifth Vision isn't in the summary's goal list.
- **Campaign**: the attack and defense dice faces (the mod has both textures), how force and
  dice are counted, "kills half their force" rounding, the Oathkeeper's and Usurper's extra
  defense dice, bandits.
- **Supply**: the Supply track's spaces against warbands in the bank; Travel's cost per region
  pair; Search's cost by Visions Drawn.
- **Ruling** a site (warbands there? most warbands?), and who may move warbands where.
- Every site, denizen, relic and edifice power: the card art (sheets listed in `HANDOFF.md`)
  plus the TTS FAQ text.
- The first game's setup (no Chronicle yet): which sites, denizens and relics, and the World
  Deck's starting stack.
- The Clockwork Prince's rules (its two rules cards are in the mod).

## Status

| Part | State |
|---|---|
| Rules summary | done from RulesPal (this file); the Law of Oath not read yet |
| Card names | done (`CARDS.md`, from the official TTS mod) |
| Card suits, costs, powers | not started: on the card art only |
| Code | not started: no `.scala` files; `oath/` isn't in `common.sbt` |
| Art | located (official TTS mod), not downloaded |
