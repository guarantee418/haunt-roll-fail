# Northgard: Uncharted Lands — rules notes

Working notes for the HRF adaptation (package `nort`), summarized from the
core rulebook. The rulebook PDFs are not in the repo. Card text overrides
these rules ("the cards are always right").

On 2026-10-03 the code was checked against the English core rulebook (24
pages, including the Creatures module on pages 18–24) from the owner's
Dropbox. Fixed then: Scorched Earth may also go to a neutral territory; the
first setup tile must touch the starting tile itself; Boar's lore needs the
tile to close no territory at all (anyone's); Kaija counts when a tile would
join two players' units; the ten-card Unrest supply; and the second chance
draws a tile when no neutral territory is left.

## Status

| Part | State |
|---|---|
| Year loop (phases 1–5), seven years (or as set in the options) | done |
| Decks: draw / hand / active / discard, reshuffle only when drawing from an empty pile | done |
| Wait, Replace (1 lore), Remove (2 lore), Upgrade (3 lore), Pass | done |
| Development deck (2 Early + 4 Advanced per player), Achievements in year 7 | done |
| Card list with names, fame, text and images (`cards.scala`) | done: 21 clan (+7 warchief upgrades), 16 Early + 36 Advanced (Veiled Threats found in a TTS mod on 2026-10-04), 7 Achievement |
| Playing cards: Flash cards before/after the main card | done |
| Card effects | done: every card in `cards.scala` has an effect (see Interpretations below for the choices made); only Scout Camp's redraw happens before the tile is shown |
| Harvest trade (any 3 resources for 1) | done |
| Winter costs and Unrest cards | done |
| End-of-game fame scoring | done (fame tokens, cards, every Achievement, resources and Unrest) |
| Map tiles, territories, borders, exploring | done: tile data in `tiles.scala`, territories and placement rules in `board.scala`, setup, Recruit, Move, Explore, Build, Feast and combat in `map.scala`. Tile images in `webp2/nort/images/tile/` (`tile-31` to `tile-33` and `start-5`: TTS scans aligned to the earlier photo crops) |
| Card display (like Arcs): Development and Achievement cards in the `court` pane on top for everyone, your hand (and played cards) in the `hand` pane at the bottom; click or tap a card to see it full screen | done |
| Player colors, chosen per clan on the setup screen (default blue, red, yellow, purple, green, orange by seat) | done; green starting cards are the blue images with the ribbon recoloured to the printed green; there are no orange ones, orange uses the yellow ones |
| Six players (not in the rulebook) | done 2026-10-04: the five-player rules extended (see Six players below) |
| 2v2 Teams variant (core box) and 3v3 Teams (not in the rulebook, the 2v2 rules with six players) | done 2026-10-04 (see Teams below) |
| Game length 5–10 years (10-year variant: 3 Early + 6 Advanced per player), Fame victory only, First seat goes first | done (options) |
| Creatures module (core box), with the More Creatures variant | done 2026-10-03 (`creatures.scala`) |
| Warchiefs module (Warchiefs expansion) | done 2026-10-03 (`warchiefs.scala`) |
| "Ban card draw developments" house rule (not in the rulebook): leaves out Merchant, Market Place, Upgraded Market Place, Upgraded Trading Post, Greater Trade Routes, Trading Post and Cunning Merchant | done 2026-10-05 (`NoDrawDevelopments` in `options.scala`); Negociation, Spy, Ancestral Curse and Veiled Threats stay |
| "Ban Defensive Strategy" house rule (not in the rulebook): leaves Defensive Strategy out of the Development cards | done 2026-10-14 (`NoDefensiveStrategy` in `options.scala`), in the main setup and in Adset |
| "One extra Development card each year" house rule (not in the rulebook): one more Development card revealed each year than there are players, the one left over discarded | done 2026-10-20 (`ExtraDevelopment` in `options.scala`, now one of the "Development cards each year" choices, `DevelopmentsChoice`; `devsIn` in `game.scala`), in the main setup and in Adset, not against the Automa; the Uncharted Horizons Development cards are added when the core decks can't last every year (six players in a long game) |
| "One fewer after year 1 (hard mode)" house rule (not in the rulebook; 2026-10-22): year 1 reveals one Development card per player, every later year but the last one fewer, so the last player to pass gets none | done 2026-10-22 (`FewerDevelopments`, a `DevelopmentsChoice` with `NormalDevelopments` and `ExtraDevelopment`, in `options.scala`; `devsIn`, `earlyDevs` and `advancedDevs` in `game.scala`), in the main setup and in Adset, not against the Automa |
| "One more Achievement card" house rule (asked for on 2026-10-19, not in the rulebook): the last year reveals one Achievement card more than there are players, so the last to pass still chooses; the one left is set aside | done 2026-10-19 (`ExtraAchievement` in `options.scala`), in the main setup and in Adset |
| "Fame" setup choice (not in the rulebook): Private fame (the rule, fame tokens face down; the default) or Public fame (every clan's fame shown in the panels) | done 2026-10-14 (`PrivateFame`, `PublicFame` in `options.scala`, `fameHidden` in `ui.scala`), in the main setup and in Adset |
| The Warchiefs box's 7 extra clan upgrade cards | done 2026-10-03: with the module, or alone with "Warchief upgrade cards only" in the "Warchiefs module" section |
| Wilderness expansion: Environment tiles and five more creatures, with the Ancestral Graveyard and the Wyvern's Den | done 2026-10-04 (`wilderness.scala`, see Wilderness below) |
| New Blood: seven more clans with their warchiefs and 28 clan cards | done 2026-10-04 (`newblood.scala`, see New Blood below) |
| Uncharted Horizons: Events module and Alternative victory conditions module (Thane and Jarl modes) | done 2026-10-04 (`horizons.scala`, see below) |
| Uncharted Horizons: Solo module (the Automa) | done 2026-10-04 (`automa.scala`, the 15 real cards) |
| Wastelands expansion: Environment and Central tiles, five more creatures, Hrimgandr and Jötunn Blainn | done 2026-10-05 (`wastelands.scala`, see Wastelands below) |
| Uncharted Horizons: Sea module (Beach tiles, Ports, the Raid phase and the 24 Raid cards) | done 2026-10-05 (`sea.scala`, see Sea below) |
| Uncharted Horizons: the 13 Development cards and 2 Achievement cards | done 2026-10-06 (`horizon-devs.scala`, option "Uncharted Horizons Development cards" next to "Ban card draw developments"; see below) |
| Uncharted Horizons: the 5 map tiles, The Bridge among them | done 2026-10-06 (`Tiles.horizons`, option "Uncharted Horizons map tiles" under the Central tile choice; see below) |
| Tutorial (not in the rulebook): lessons as the Stag Clan, then a practice game against the Easy bot with a tip for every choice | done 2026-10-10 (`tutorial.scala`, "Tutorial" on the main menu) |
| Uncharted Horizons: Training Fields module (two-player duel) | done 2026-10-05 (`training.scala`, "Training Grounds" on the main menu, see Training Fields below) |
| Fan content: the Minerals module (fan-made by Maciej Drewing, BoardGameGeek file 255809) | done 2026-10-21 (`minerals.scala`, option "Minerals" under "Fan content", also in Adset; see Minerals below) |
| Fan content: Tower PC version (fan-made, Discord) | done 2026-10-22 (`towers.scala`, option "Tower PC version" under "Fan content", also in Adset; see Tower PC version below) |
| Fan content: Warchiefs PC version (fan-made) | done 2026-10-22 (option "Warchiefs PC version" under "Fan content", needs the warchiefs; see Warchiefs PC version below) |
| Fan content: the Military paths module (fan-made, Discord northgard-fanmade-content) | done 2026-10-22 (`military.scala`, option "Military paths" under "Fan content", also in Adset; see Military paths below) |
| Fan content: Aggressive creatures (the "Fan creatures", Discord northgard-fanmade-content) | 2026-10-24 (`AggressiveCreaturesExpansion` in `creatures.scala`, option "Aggressive creatures" under "Fan content", needs Creatures, also in Adset; see Aggressive creatures below) |
| Fan content: the Lion Kingdom (the video game's Kingdom of Neustria as a clan; designed here, with Robotos's Chapel and starting deck) | 2026-10-24 (`lion.scala`, picked like any clan, with its own starting deck; not in Adset or the random picks; see Lion Kingdom below) |
| Other modules and expansions | options shown, disabled; `Module` groundwork in `options.scala` |
| Buildings, combat, three-closed-territories win | done |
| Clan powers | done: all seven (Bear's Kaija and Snake's Scorched Earth added 2026-10-03) |
| Tile data checked against the art | done 2026-10-03 for all 35 core tiles (numbers, unit markers, building spaces) |
| No units at the end of a year and no neutral territory | done: a tile is drawn and placed anywhere it fits with an empty territory |
| Unrest supply (10 cards; then −5 fame and discard the top card) | done |
| Starting card list | Recruit, Move, Explore, Build, Feast ×2 (from the cards) |

## Components (core box)

- 7 clans: Bear, Boar, Goat, Raven, Snake, Stag, Wolf. 2–5 players (6 in
  this adaptation, see Six players below).
  Each player also picks a color, independent of the clan: blue, red,
  yellow, purple, green or orange (14 units, 6 starting cards with that
  color's banner; orange is not in the box and uses the yellow cards).
- Clan cards: 1 initial + 2 upgrades per clan.
- 16 Early Development, 36 Advanced Development, 7 Achievement, 10 Unrest cards.
- 35 map tiles: the starting tile (its own back), the 5-player starting tile
  (regular back, "5" marks) and 33 others.
- Buildings: 7 tokens of each of 8 types.
- Resources: food, wood, lore. Fame tokens are kept face down (hidden).
- Two Northgard dice.

## Setup

1. Development deck: shuffle Early, take 2 per player; shuffle Advanced, take
   4 per player; Early pile goes on top. Unused cards leave the game.
2. Achievements: random cards equal to the number of players, face up.
3. Starting tile in the middle (5 players: both 5-player starting tiles side
   by side, food symbol in the middle territory). Shuffle the other tiles.
4. Each player's deck: 6 starting cards + initial clan card, shuffled.
   The 2 upgrade cards are set aside.
5. First player: roll dice, most axes (reroll ties).
6. Starting resources in turn order: players 1–3 get 2 food + 2 wood;
   players 4–5 get 3 food + 2 wood.
7. Each player draws 3 map tiles. In turn order each places one touching the
   starting tile(s) orthogonally and puts 3 units in an empty territory of it.
   Then a second round: the tile may touch any placed tile, borders must
   continue, and the 3 units go in an empty territory of the new tile (never
   the same territory as the first group). Unused tiles go back and are
   shuffled. No clan powers or other gains during setup.

## A year

1. **Start of year**: each player draws 4 cards (+1 per Forge). The first
   player reveals one Development card per player (year 7: the Achievement
   cards instead).
2. **Actions**: from the first player clockwise, one action per turn until
   everyone has passed:
   - Play a card and resolve it. Flash cards (lightning symbol) may be played
     any number before and after the main card, one at a time, or alone.
   - Wait: card to the active area, no effect.
   - Replace: card to the active area, pay 1 lore, draw 1.
   - Remove: card out of the game, pay 2 lore, draw 2.
   - Upgrade: card to the active area or out of the game, pay 3 lore, take
     one clan upgrade card into hand.
   - Pass: hand and active area to the discard pile, take one revealed card
     and put it on top of the draw pile. First to pass takes the first player
     marker. With an empty hand, Pass is the only option.
   - Unrest cards can't be removed from the game.
3. **Harvest** (from the first player):
   - Fame for each controlled closed territory: 1 if it spans 1–2 tiles,
     2 if it spans 3 or more.
   - 3 fame per Altar of Kings.
   - 1 food / wood / lore per icon on controlled territories and buildings.
   - Trade: any 3 resources for 1 of choice, any number of times.
     Here every player trades at the same time (with the supply and, in team
     play, 1:1 with teammates), each until "Done trading"; the game goes on
     when all are done (`TradePhaseAction` in `game.scala`; the Automa trades
     first, by itself). A player done trading can't be traded with any more.
     A 1:1 trade with a teammate needs their consent: it is offered, and made
     only when the teammate accepts (the proposer waits for the answer; a
     declined offer can't be made again that harvest).
4. **Winter** (from the first player), by units on the map:

   | Units | 1–3 | 4–6 | 7–9 | 10–12 | 13+ |
   |---|---|---|---|---|---|
   | Cost | — | 1 food | 2 food | 3 food + 1 wood | 4 food + 2 wood |

   A player who can't pay pays what they can and puts an Unrest card on top
   of their draw pile (no effect, −5 fame at the end, can't be removed).
5. **End of year**: a player controlling three closed territories each with a
   large building wins (ties: fame, then territories controlled, then units,
   then buildings). Otherwise, after year 7 the game ends. A player with no
   units on the map places 3 in any neutral territory (drawing a tile to make
   one if there is none). Advance the year token.

## Map

- Territories are bounded by borders and tile edges. Regular borders are
  white dotted lines, Rough borders yellow dashed lines.
- Adjacent: share a border (corners don't count). Closed: fully bounded.
  Open: not yet fully bounded.
- A territory is controlled by the player with units in it; neutral if none
  (buildings stay).
- Tiles show food, wood or lore icons, small and large building spaces,
  Carved Stone spaces and creature lairs (Creatures module only).

## Card actions

- **Recruit N**: place up to N new units in controlled territories (or any
  neutral territory if the player has none on the map). Each Training Camp in
  a territory where at least one unit is recruited adds one more unit there.
  Limited by the 14 units in reserve.
- **Build**: in an owned territory on a matching free space; one building of
  each type per territory; limited by tokens; permanent. A small building
  goes on a small or Carved Stone space, a large building only on a large space, a Carved Stone
  only on a Carved Stone space. When a building
  fits more than one kind of free space, the player picks the space (to keep
  a Carved Stone space for a Carved Stone).
  - Small (1 wood): Food Silo (+1 food at harvest), Woodcutter Lodge (+1 wood),
    Defense Tower (+1 casualty to the defender's roll per tower), Training Camp
    (+1 unit when recruiting there), Carved Stone (+1 lore, only on a Carved
    Stone space).
  - Large (3 wood): Fortress (+2 combat points to the defender), Forge (+1 card
    drawn at start of year), Altar of Kings (+3 fame at harvest).
- **Move ×N**: N independent moves; each moves any units from a controlled
  territory across one border. Crossing a Rough border costs 2 moves (only if
  no regular border also connects the two territories) and can't be split
  between cards. Entering an enemy territory stops the units; all combats are
  resolved after all moves of the card.
- **Explore**: from a controlled open territory, draw a tile and place it
  orthogonally next to the map touching one of the player's open territories.
  Borders must continue; holes are allowed; it may not merge territories of
  different players. If no drawn tile fits, put it at the bottom and draw
  again. No tiles left: no exploring. Closing controlled territories gives the
  current player fame equal to the number of tiles in each (none for closing
  someone else's territory).
- **Feast**: wild — Recruit, Explore, Move or Build.
- **Draw**: draw cards; each one is kept, discarded or put back on top as the
  card says, in the order the player chooses. Can't be played if there aren't
  enough cards in draw + discard.
- **Special**: as written on the card.

## Combat

Units of two players in one territory. The attacker moved in; the defender
controlled it.

1. 1 combat point per unit.
2. Attacker adds the Move card's bonus and clan powers; defender adds
   buildings and clan powers.
3. Starting with the attacker, each may discard food, at most 1 per unit
   involved, +1 point each.
4. Each rolls one die, attacker first. Faces:
   2 points · 3 points · 1 point **or** 1 casualty (chosen; attacker chooses
   before the defender rolls) · 2 points + 1 casualty · 2 casualties ·
   1 point + 1 casualty.
5. A player who takes casualties equal to their units loses (both can lose).
   Otherwise the higher score wins; ties go to the defender.
6. Remove casualties.
7. The loser retreats all remaining units to any adjacent friendly or neutral
   territories across regular borders that aren't in a combat; if none,
   they are removed. Buildings stay with the territory.

## End of game (after year 7)

Fame = fame tokens + 1 per 3 resources left + fame printed on Development
and Achievement cards (Achievements scored now) − 5 per Unrest card.
Ties: territories controlled, then units, then buildings.

Variants: a 10-year game (3 Early + 6 Advanced per player, fame win only);
2v2 teams (below).

## Six players (not in the rulebook)

Built on the five-player rules:

- Both five-player starting tiles, as with five players.
- Starting resources: players 4, 5 and 6 get 3 food + 2 wood.
- The sixth player's color is orange: orange units and warchief
  (`token/unit/unit-orange`, `warchief-orange`, recolored from the
  `-original` images with a dark outline so they don't look like red or
  yellow), and the yellow starting cards.
- Development deck, Achievements and the Creatures module's first creatures
  scale with the number of players as usual. The deck has 16 Early and 35
  Advanced cards (in the data), so a six-player game of 8 years or more
  is short of Early cards: Advanced cards make up the difference, and in a
  10-year game the last years reveal fewer than six cards.

## Teams (2v2 in the core rulebook; 3v3 added here)

The final rulebook's 2v2 variant (the public Kickstarter rulebook doesn't
have it; summarized from a review, check against the rulebook):

- Four players in two teams; teammates sit opposite each other.
- Teammates add their scores together.
- Units may move through a teammate's territory but may not end their
  movement there.
- During the harvest, teammates may trade resources with each other 1:1.

Here any split works (2026-10-07): "Teams" above the clan picker (instead
of "Free-for-all") and each player's team (Team A to F) on its row of the
setup screen, any two or more teams with 3 to 6 players (2v2, 3v3, 2v2v2,
but also 2v1, 3v2, 4v2, 2v2v1, ...). Turn order is the seating order on the
setup screen, so put teammates opposite each other for the rulebook's
2v2. The rules above apply to every team. Games made before with the old
fixed variants (options "2v2 Teams", "3v3 Teams", "2v2v2 Teams": seats
alternating, or 1+4, 2+5, 3+6) still play as they did.

## Clan powers

- **Bear**: Kaija token, recruited like a unit (also at setup); worth 2 combat
  points; moves with other units but can't enter enemy territory; doesn't
  count for winter.
- **Boar**: exploring without closing a territory gives 1 lore.
- **Goat**: building gives 1 food (small) or 2 food (large).
- **Raven**: closing their own territories by exploring collects those
  territories' resources (tiles and buildings) right away.
- **Snake**: before resolving a clan card, may move the Scorched Earth token
  to a neutral or enemy territory adjacent to one they control. +1 combat point fighting
  there (attacking or defending); at harvest may take one resource from that
  territory instead of its owner.
- **Stag**: +1 fame per territory conquered in combat or closed by exploring.
- **Wolf**: winning a combat as the attacker gives 1 food.

## Creatures module (core box, pages 18–24)

Nine creature cards and miniatures; the card shows the combat value, the
fame for defeating it, and the move priorities from left to right.

| Creature | Copies (colors) | Value | Fame | Priorities | Effect |
|---|---|---|---|---|---|
| Wolf | 3 (beige, brown, dark brown) | 4 | 1 | resources, buildings, units | Its territory gives no fame or resources at harvest, except from buildings (Snake can't take a tile resource there) |
| Brown Bear | 2 (beige, brown) | 6 | 3 | buildings, resources, units | No building or recruiting in its territory, and no exploring or moving units out of it (retreating after losing to a player is allowed) |
| Draugr | 2 (beige, brown) | 5 | 2 | units, buildings, resources | When it appears or moves into a controlled territory, that player removes 1 unit |
| Fallen Valkyrie | 2 (beige, brown) | 7 | 4 | resources, buildings, units | Doesn't share its territory: attacks the units there when it appears or moves; units moving in must stop and fight it |

- **Setup** (after K, before L): shuffle the cards of value 6 or less, put
  N+1 (N players) on top; shuffle the rest (with the Valkyries) below.
- **Apparition**: when a tile with a lair is placed (setup or Explore), the
  current player draws the top creature card, adds it to the right end of the
  creature line, and puts the creature on the lair. In setup that happens
  before the player's units go on the tile, and the creature does nothing
  else. From an Explore the creature doesn't move but acts at once. Empty
  draw pile: shuffle the creature discard pile.
- **Creature phase** (2.5, after the Actions, before the Harvest): from left
  to right each creature moves, then acts. It must move if it can, to an
  adjacent territory (Rough borders ignored) with no creature in it; first to
  territories with units, otherwise any; then by its priorities (building
  points: small 1, large 3; units; resources on tiles and buildings); the
  first player breaks remaining ties. Each creature acts as it arrives,
  before the next one moves, as the rulebook says ("move and/or activate,
  then the next creature"). The hidden `CreaturesMoveFirst` (every creature
  moves first, then each acts) was given to new games from 2026-12-03 until
  2026-12-04, when it was taken back after the Discord discussion; no game
  had it, and it is no longer given.
- **Attacking creatures**: only with a Move action (even one that moves no
  units), in neutral or friendly territories. After all moves and before the
  fights, the player declares up to one creature per territory they share
  with creatures. Those fights are ordered with the player fights, and
  nobody may retreat into their territories.
- **Combat**: the player counts units, card or building bonuses, clan powers
  and food (max 1 per unit) as usual; the creature its value. Each rolls a
  die (another player rolls the creature's). Casualties inflicted on a
  creature don't count; a creature always takes the point on the
  point-or-casualty face. A player who takes casualties equal to their units
  loses. Otherwise higher score wins, ties to the defender. A defeated
  creature's card goes to the creature discard pile and the player gains its
  fame. An attacking player who loses stays in the territory, unless the
  creature doesn't share its territory (then retreat); a player attacked by a
  creature retreats normally when losing. An attacker gets no building
  bonuses.
- **Variant, More Creatures!**: after picking their card when passing, a
  player may make a creature appear, unless there are already at least as
  many creatures on the map as players: on a lair without a creature, or
  if there is none, in any territory without a creature. It doesn't move but
  acts.

## Warchiefs module (Warchiefs expansion rulebook, 4 pages)

From the English rulebook (`Warchief_Expansion_rules_EN_light.pdf`, found
online). The box also has modular player and clan boards, a Kaija miniature
and 7 new clan upgrade cards (one per clan, illustrated with the warchief,
usable without the module); the boards are in `expansion/board/`, and the
board and the warchief's card are shown by the clan picker's Warchief button.

The card images come from the Tabletop Simulator mod "Northgard: Uncharted
Lands + Warchief + Wilderness" (Steam Workshop 2838546142, card sheet 12),
cut and resized to the other clan cards (`card/clan/<clan>-<card>.webp`).
All seven are Move cards, none Flash, and become a third clan upgrade:

| Clan | Card | Move | Effect |
|---|---|---|---|
| Wolf | Egil's Fury | 3, +1 casualty | Before combats are resolved, may remove 1 building from a territory being attacked (back to the reserve) |
| Stag | Brand's Bravery | 2, +1 point | For each combat won, you choose where the enemy retreats (legally) |
| Bear | Borgild's Shield | 2 | Before the Move, may place Kaija into Borgild's territory or vice versa; in each combat cancel 1 casualty inflicted by the defender |
| Snake | Signy's Celerity | 3 | May move through the territory with the Scorched Earth token without stopping |
| Raven | Liv's Cunning | 4 | In combat, may discard wood or lore instead of food for bonus points |
| Goat | Halvard's Craft | 2 | If you control new territories after the Move, may place 1 small building in one of them for free |
| Boar | Svarn's Menders | 2 | Friendly casualties go on the card; after all combats, place them in any of your territories |

- Setup: each clan's warchief goes to its reserve (phase H). In phase L a
  player may place the warchief instead of one unit (two units and the
  warchief).
- A warchief follows all unit rules: recruited (instead of a unit), moved,
  fights. When it dies it goes back to the reserve and can be recruited
  again. Card actions or abilities on an enemy unit can't target it
  (Raiding Party, Plunder, ...).
- Combat: worth 2 combat points (more with some powers); one unit for the
  food limit and for casualties (one casualty removes it). A player removing
  casualties may choose whether the warchief goes, unless all must.
- Powers (only in a combat the warchief is in; attacker's first when two
  apply in the same step):

| Clan | Warchief | Power |
|---|---|---|
| Bear | Borgild | Defending, worth 3 |
| Boar | Svarn | In an open territory or one with wood (not from buildings), worth 3 |
| Goat | Halvard | Defending, ignore 1 casualty inflicted by the attacker |
| Raven | Liv | Step 4: may reroll the combat die once and must accept it; attacking, before the defender rolls |
| Snake | Signy | Step 1: may place the Scorched Earth token in Signy's territory |
| Stag | Brand | Step 1: may move 1 friendly unit from an adjacent territory into Brand's (Rough borders ignored) |
| Wolf | Egil | Attacking, worth 3 |

## Wilderness expansion (rulebook, 8 pages)

From the English rulebook (`Northgard_Wilderness_Expansion_rules_EN.pdf`,
found online on tesera.ru). One option, "Wilderness", turns on both parts;
the creature parts need the Creatures module as well. The images come from
the Tabletop Simulator mod 2847156187 (cards, tiles) and the owner's
upload (`expansion/tile/`, the same tiles): tiles are `tile/wild-*.webp`.

### New creatures (Creatures module)

The Draugr Jötnar, Eldthursar and Hvedrung go into the creature deck (all
above value 6, so never among the first N+1). Priorities as printed on the
cards (hammer = buildings, viking = units, wood/food/lore = resources):

| Creature | Copies (colors) | Value | Fame | Priorities | Effect |
|---|---|---|---|---|---|
| Draugr Jötunn | 2 (beige, brown) | 8 | 5 | resources, buildings, units | When it appears or moves into a controlled territory, its owner must pay 2 resources of any type; otherwise it attacks (a player with 1 resource pays it and is attacked) |
| Eldthurs | 2 (beige, brown) | 8 | 5 | buildings, units, resources | When it appears or moves into a controlled territory, its owner removes 1 of their small buildings there (back to the reserve) |
| Hvedrung | 1 (beige) | 7 | 4 | buildings, resources, units | When it appears or moves into a territory, draw a creature card: it goes right after Hvedrung in the creature line, its miniature in Hvedrung's territory (it acts on appearing, and in the Creature phase it is activated next) |
| Spectral Warrior | 2 (beige, brown) | 4 | 1 | buildings, resources, units | Ancestral Graveyard only. Buildings in its territory have no effect (no extra resources or fame, no combat bonuses, ...). Removed from the game when eliminated |
| Wyvern | 1 (beige) | 9 | 6 | units, buildings, resources | Wyvern's Den only. Doesn't share a territory and attacks the units where it moves; every territory is adjacent to it for its moves. Before combat the player removes 1 unit. Losing outside its Den it goes back to the Den; losing in its Den it is removed from the game |

### Environment tiles module

- Setup: after step L (the setup tiles), the Environment tiles are shuffled
  into the map tile pile. With the Creatures module the Wyvern's Den is
  kept out, the first 3 × (players) tiles are set aside, the Den is shuffled
  into the rest, and the set-aside tiles go back on top.
- Impassable borders (uninterrupted orange lines, and the art of the Great
  Lake, the Poisonous Swamp and the High Peaks): nothing crosses them, and
  the territories on each side are not adjacent for any rule (moves,
  retreats, creatures, cards). Territories may still become adjacent through
  other tiles.
- Great Lake (Harvest): the player with the most units in the four
  territories around the lake collects 2 food; tied players collect 1 each.
  The food isn't any territory's (cards and clan powers ignore it).
- Geyser, 2 tiles (End of the Year): a player controlling a territory with a
  Geyser may place one unit there (once per Geyser in the territory). Not
  combined with the Training Camp benefit.
- Ruins, 2 tiles (Harvest): the controller collects the lore and fame shown
  (1 fame on one tile, 2 on the other), the fame even if the territory isn't
  closed.
- Swamp (Move): units can move through it but can't end a movement or
  retreat there; units moving through lose one of them. Creatures may end
  there. If an effect would make units end their movement there, they can't
  enter it at all.
- Poisonous Swamp (Harvest, impassable): at the end of the Harvest, one unit
  is removed from each territory around it.
- High Peaks, 2 tiles: impassable.
- Ancestral Graveyard (Creatures module; Creature phase): at the start of the
  Creature phase, the player controlling the Graveyard territory may place a
  Spectral Warrior on any territory with a creature's lair, card at the end
  of the creature line. Spectral Warriors removed from the game can't come
  back.
- Wyvern's Den (Creatures module; Explore and Harvest): when it is explored
  the Wyvern goes on it, card at the end of the creature line. The Den is a
  territory of one tile and gives 2 fame to a player controlling it at the
  Harvest.

## New Blood (2026-10-04)

Seven more clans, with their warchiefs: Dragon, Horse, Kraken, Lynx, Ox, Rat
and Squirrel (`newblood.scala`). There is no option: picking one of these
clans brings the expansion in (`Game.modules`).

Sources: the clan boards (`expansion/board/`, matching the boards in the TTS
mod) and the 28 clan cards, from the Tabletop Simulator mod "Northgard:
Uncharted Horizons + all DLC [ENG]" (Steam Workshop 3597126237, whose
Uncharted Horizons parts come from the Tabletopia module; card sheet
`deck240`, 6x6). Five of the clans (all but Horse and Rat) are also
described in the work-in-progress Uncharted Horizons rulebook on Tabletopia
(`northgard-uncharted-horizons-rulebook-light-en`); where it and the boards
differ (Kraken's High Tide, Squirrel's power), the boards are followed. No
New Blood rulebook was found on Tabletopia or in the TTS mods.

| Clan | Warchief | Clan power | Warchief power |
|---|---|---|---|
| Dragon | Surtr | Sacrificial Pyre (2 units). After each combat, enemy units lost go on it while there is room. To harvest, sacrifice a unit from it (back to its owner's reserve) or place one of your deployed units on it; then collect 1 extra food or wood. Setup: one own unit on it | Step 4: no casualty rolled → +1 casualty; no point rolled → +1 point |
| Horse | Eitria and Brok (two figures) | When you close a territory: collect 1 wood, or build 1 small building in it paying its cost | Both in the same territory: worth 3 instead of 4 |
| Kraken | Kàra | Before playing a Kraken card, may place a High Tide token (2) in a territory you control (with both out, move one there instead: `KrakenMovesTide`, the owner's ruling of 2026-10-21); it goes back when you no longer control it. Step 4: enemies fighting Kraken in a High Tide territory suffer 1 casualty | Defending, before the combat: may move a High Tide token to her territory |
| Lynx | Mielikki | Brundr and Kaelinn: a special unit worth 1 point, recruited like a unit (also at setup). Whenever you play a Lynx card, may Move 1 with it and any units with it, to a neutral or friendly territory, before or after the card | +1 point with a Flash card in your active area this year |
| Ox | Torfin | 7 Ancestral Equipment tokens (face-down pile, 1 on top). When you Explore, the top one goes face up on an available small building space of the tile (no building there; it stays when the territory changes hands). Before playing an Ox card, may take one from a territory you control into your reserve. Step 1: may use one face-up token, then flip it face down; they turn face up at the start of the next year | May use one more token |
| Rat | Eir | When you close territories you control, may place 1 unit from reserve in each | +1 point in a territory with food on its tiles (not Food Silos) |
| Squirrel | Andhrimnir | After harvesting: with at least 1 food, gain 1 food, or with at least 1 wood, gain 1 wood | Before step 1 of a defensive combat: gain 1 food |

Ancestral Equipment tokens: 1 step 2, +1 point if you spent food; 2 step 1,
+1 point; 3 step 4, reroll your die; 4 step 1, +2 points; 5 step 2, +2
points per food (instead of +1); 6 step 6, +1 casualty to the enemy; 7 step
6, ignore one of your casualties.

Clan cards (initial, two upgrades, and the warchief upgrade card; Flash
marked ⚡):

| Clan | Initial | Upgrade | Upgrade | Warchief upgrade |
|---|---|---|---|---|
| Dragon | ⚡ Dragon Clan: sacrifice 1 unit or place 1 deployed unit on the Pyre, then draw 1 and collect 1 food | ⚡ Capture for Sacrifice: from a territory you control, remove 1 enemy unit from an adjacent territory and put it on the Pyre; you may return 1 own unit from the Pyre to a territory you control | Reluctant Workforce: draw 1; sacrifice up to 2 units, 1 card each | Tenacious Grudge: Move 3, +1 point per unit on the Pyre |
| Horse | ⚡ Horse Clan: Build; small buildings (Carved Stone too) need no space | Craftsmen: Recruit 2, then may replace a building you control with another of the same size (a small one with a Carved Stone too, on any space: "no other restriction"; 2026-11-01) | ⚡ Quality of Life: may build a free Defense Tower needing no space, then collect a resource from each of your territories with a Defense Tower | Eitria and Brok's Precision: Move 2; before, may pay any 1 resource for +1 point and Move 3 |
| Kraken | ⚡ Kraken Clan: collect 1 food or 1 wood from a territory you control with a High Tide token; may draw 1 | ⚡ Endless Tide: may remove 1 enemy unit from an open territory for 1 lore; may draw 1 | Knowledge from Beyond: per High Tide territory you control, one of Recruit 1 there, Collect 1 resource from it, Draw 1 (any option for each territory) | Howl from the Sea: Move 2; where you win, add 1 unit per casualty inflicted; for each combat lost, 1 unit where you retreat |
| Lynx | ⚡ Lynx Clan: Explore; may put the tile at the bottom and draw another | ⚡ Fire Arrows: Move 1, +1 point and +1 casualty | Poaching: draw 2; if either is Flash, reveal it and draw 1 more | The Wise One: Move 2, +1 point per casualty inflicted |
| Ox | ⚡ Ox Clan: Move 1; the token may be taken after the card instead | Warcraft: Explore; 1 lore if the tile shows lore, otherwise another Explore | City Builder: Build, then 1 lore and may draw 1 | The True Hero: Move 2; before a combat with Torfin, may give up his power to remove a building there |
| Rat | ⚡ Rat Clan: Build; may first remove up to 2 units from your territories for 1 wood each | ⚡ Overwork: may remove 1 unit to collect everything from 1 territory you control (buildings too); may draw 1 | Proliferation: Recruit 1 in up to 3 closed territories you control | Blood Ties: Move 2, 1 lore per casualty suffered |
| Squirrel | ⚡ Squirrel Clan: Recruit 1, then 1 food or fame equal to your units in your territories / 4 | Cooking Mastery: Build, then may build a free Food Silo in a territory you control, even next to another | Economics: draw 1; pay up to 2 food, 1 card each | Eldrich: Move 2; each casualty the enemy rolls also hits their own units |

### Printed New Blood cards and boards (2026-10-23)

Photos of the printed New Blood clan cards (19) and of the clan board texts (9) on 2026-10-23. The TTS
cards above were a prototype. New games get the hidden `PrintedNewBlood` option (`options.scala`, in `mandatoryFor`),
which turns on the printed cards (`CardVersions.printedNewBlood` in `editions.scala`: own name, image, effect, text)
and the printed board rules; games started before keep the TTS cards and rules, so their replays don't change. The
clan info shows the earlier text under each changed card ("Earlier version"). The board pictures keep their look,
with the printed text drawn in (`expansion/board/<clan>-print.webp`, by `tools/board-text.py`; `Warchief.board`).

Cards that changed in play (the others got the printed art and wording only: Horse Clan, Quality of Life, Eitria and
Brok's Precision, Kàra's Devotion (was Howl from the Sea), Ox Clan, Torfin's Ferocity (was The True Hero), Overwork):

| Clan | Printed card | Was | Printed rule |
|---|---|---|---|
| Dragon | ⚡ Enslavement | Capture for Sacrifice | Put 1 or 2 enemy units, from different territories adjacent to yours, on free Pyre spots; with the Pyre full, may first sacrifice 1 for 1 food (`EnslaveAction`) |
| Dragon | Reluctant Forces | Reluctant Workforce | Draw 3; keep a card per unit sacrificed from the Pyre; the rest go on top of the draw or the discard pile (`ForcesAction`) |
| Dragon | Surtr's Wrath | Tenacious Grudge | Move 3; before each fight it starts, may sacrifice units from the Pyre, +1 point each (`SurtrAskAction`, `game.surtrPoints`) |
| Kraken | ⚡ Endless Tide | Endless Tide | Recruit 1 in a neutral open territory, or replace 1 enemy unit in an enemy's open territory with one of yours from the reserve; a fight follows (`TidePrintAction`) |
| Lynx | ⚡ Lynx Clan | Lynx Clan | The redraw costs the bonus Move (`game.lynxForgone`) |
| Lynx | ⚡ Nimble Paws | Fire Arrows | Each lynx may pull 1 enemy unit from an adjacent territory (ignoring Rough borders) into its own; the fights follow, Lynx attacking (`NimbleAction`) |
| Lynx | Caring Siblings | Poaching | Recruit 2; the units just recruited with a lynx may join the bonus Move |
| Lynx | Mielikki's Wisdom | The Wise One | Move 3; 1 lore once a casualty is rolled in a fight it starts, once per card (`wisdom`) |
| Ox | Ancient Battlegrounds | Warcraft | Explore; a tile showing lore may give 1 lore; without it (declined or none), another Explore |
| Ox | City Builder | City Builder | Build; a small building (or Carved Stone) may draw 1, a large one gives 1 lore (`game.lastBuilt`) |
| Squirrel | ⚡ Squirrel Clan | Squirrel Clan | Recruit 1; 1 food if the unit went into a territory producing food (as at the harvest), no fame; in games with the hidden `PrintedSquirrelClan` every new game gets since 2026-11-06, as `PrintedNewBlood` missed it (`SquirrelFoodAction`) |
| Squirrel | Cooking Mastery | Cooking Mastery | Build, then a free Food Silo needing no space in a territory you control without one |
| Squirrel | Economics | Economics | Draw 1; 1 food for a second card, 2 more for a third |
| Rat | ⚡ Overwork | Overwork | The unit removed may be anywhere |

Board rules that changed:

- Lynx: Brundr and Kaelinn are two figures, each worth 1 point (`game.lynx` and `game.lynx2`; the second is recruited
  like the first, and is only on the map while the first is). Each starting placement may take one lynx, so Lynx can start
  with both (hidden `LynxBothAtSetup`, every new game, 2026-10-31; before it a lynx in the second placement moved the
  first one there). One placement may also take both, in place of two units: one unit and both lynxes, or both with
  the warchief (2026-11-01). Before or after a Lynx card with the lynx
  icon (the initial card and the two upgrades), a bonus Move 1 with only the lynxes (and Caring Siblings' new units),
  into any territory but not across Rough borders nor into a creature's, starting at most 1 fight (`LynxBonusAction`).
  A Move takes both lynxes in a territory, or one (`MoveOneLynxAction`). The second lynx is lost like a unit, after the units.
  A Training Camp's extra recruit may be a lynx in the reserve instead of a unit, as Lynx picks (hidden `LynxCampRecruitsLynx`,
  every new game, 2026-11-02, `CampRecruitAction`; before it the camp always added a unit).
- Mielikki: attacking, she may bring Brundr or Kaelinn from any territory (instead of +1 point with a Flash card).
- Kraken: a High Tide token is placed or moved before or after a Kraken card, and goes back when Kraken loses a fight
  in its territory. Kàra, defending, may place one as well as move one.
- Dragon: to harvest, a deployed unit goes on the Pyre only while it is empty; otherwise one is sacrificed.
- Squirrel: the extra food or wood comes after paying Winter (`AfterWinterAction`), not after the harvest.
- Horse, Ox, Rat, Eitria and Brok, Eir: new wording, same rules.

The warchief upgrade cards follow the Warchiefs box's rule: a third upgrade
with the Warchiefs module. The setup screen's "Warchiefs module" section offers
the full module, the upgrade cards only ("Warchief upgrade cards only", as the
box allows) or the warchiefs only ("Warchief pawns only", no third upgrade; the
Knowledge victory card then counts as played without Warchiefs).

### The designer's print file (2026-12-13)

The print file of the New Blood cards (addidinu; sent by the owner, not in the repository) has all 28 clan cards and the second
edition's Stag Clan, Protector of the Land and Rapacious Exploitation. Its pictures replace the photographed and TTS ones
(`nort/tools/newblood-cards.py`); the cards the photos didn't show (Kraken Clan, Knowledge from Beyond, Craftsmen, Rat Clan,
Proliferation, and the two renamed ones) are `PrintedNewBlood` versions with the same rules. Renamed: Eldrich is Andhrimnir's Grit,
Blood Ties is Eir's Bloodthirst. Wording only: Enslavement puts its full-Pyre sacrifice first, Caring Siblings says "in the same
territory as the moving Lynx", Proliferation's header shows "x?" (still up to 3). Three rules differ, in new games only
(hidden `NewBloodPrintFile`):

| Card | Photographed (older games) | Print file (new games) |
| --- | --- | --- |
| Dragon Clan | (TTS card) sacrifice 1 unit or place 1 deployed unit on the Pyre, then draw 1 and collect 1 food | Move 1. After it, may sacrifice 1 unit (from the Pyre, back to its owner's reserve) to place 1 of Dragon's units from the reserve in any territory it controls (`DragonPlaceAskAction`) |
| Kara's Devotion | 1 unit per casualty inflicted where Kraken wins; nothing against creatures | 1 unit per casualty rolled on Kraken's die where it wins, against creatures too; a lost fight against an aggressive creature adds the unit where Kraken retreats (`karaCreature`) |
| Nimble Paws | pull 1 enemy unit next to a lynx into its territory | force 1 enemy unit next to a lynx to Move 1, ignoring Rough borders, to any territory next to that unit but a creature's, the Swamp or Kaija's, the Lynx player picking (Garrett's reading, 2026-12-13); a fight there is resolved, Lynx attacking where it has figures, else the moved unit (`NimbleForceAction`) |

## Uncharted Horizons: Events module (2026-10-04)

From the Uncharted Horizons rulebook on Tabletopia (work in progress) and
the 20 Event cards in the TTS mod 3597126237 (sheet `deck235`, 5x4); code in
`horizons.scala` (`EventsExpansion`), option "Events".

- Setup: shuffle the Event cards and make a face-up deck of (years − 1)
  cards. No Event in the first year. At the start of each later year the top
  card applies for that year (the rulebook flips it at the end of the
  previous year; same thing). The next one is visible in the card strip.
- Start of the year, after drawing (each player in turn order): God's Favor
  (1 lore or 3 fame), Offerings (may discard 1 lore: draw 1 or take a card
  from the discard pile), Early Spring (may take 1 food, 1 wood or 1 card),
  Supply from Homeland (1 resource or 1 card), Volcano Eruption (remove one
  of your buildings: small draws 1, large draws 2), Happy People (remove 1
  Unrest card, or 3 fame and 1 unit in a territory you control).
- Actions: New Horizons (closing an enemy or neutral territory by exploring
  gives 2 fame, +1 lore if 4+ tiles). Combats: Blood Moon (+1 casualty to
  both sides; 1 fame per unit lost), Conquests (attacker +1 point; a
  defender who wins gains 2 fame).
- Before harvesting: Myrkálfar's Levy (a territory producing 2+ resources:
  don't collect it or lose a unit there), Bountiful Year (one territory
  gives no fame but double resources), Infestation (each territory producing
  2+ resources: 1 food less and 1 fame, or lose a unit), Sailor Ghosts (the
  open territory with the most units loses 2 units, 2 fame each), Kraken's
  Attack (lose a unit in an open territory and discard 1 wood; with no open
  territory, 2 fame).
- Harvest: Frozen Sea (1 fame per territory controlled instead of per closed
  territory), Ceremonial Bonfire (1 fame per trade, and 2 wood can be traded
  for 1 lore). After harvesting: Draugr Invasion (2 fame; territories with 3+
  units lose 2, minus 1 per Defense Tower and 2 per Fortress), Earthquake
  (1 wood per territory with buildings, 1 fame each; each unpaid territory
  loses a building).
- Winter: Blizzard (+1 food and +1 wood), Harsh Winter (+1 unit per closed
  territory you control).

## Uncharted Horizons: Alternative victory conditions module (2026-10-04)

Same sources; the TTS mod has 8 Map Control cards (sheet `deck236`) and 13
Wealth cards (`deck237`), more than the rulebook's 5 and 8. Code in
`horizons.scala` (`VictoryExpansion`), under the "Victory conditions"
options: "Alternative victory, random cards" (the rulebook's setup) or
"Alternative victory, chosen cards" (the players pick exactly the cards the
setup would draw), and Thane (default) or Jarl.

- Setup: 1 Map Control card and 2 Wealth cards (3 with teams), face up.
  Cards needing the Creatures module (Creature Territories, Hunting) are
  skipped without it.
- At each end of year (before the usual checks), a player fulfilling the
  mode's conditions wins at once: Thane, the Map Control card and one Wealth
  card; Jarl, all of them. With teams, each card may be fulfilled by any
  player of the team, and a team needs every card (1 Map Control and 3
  Wealth) in both modes, as the rulebook's 2 vs. 2 note says ("A team wins if
  each Victory Condition card is fulfilled by at least one player from the
  same team"; 2026-11-07), in games with the hidden
  `TeamVictoryAllCards` every new game gets; older team games kept Thane's
  Map Control and one Wealth card. Ties: the most cards fulfilled, then fame. Three closed
  territories with large buildings no longer win; nobody fulfilling the
  conditions by the last year means the most fame wins.
- Map Control: Many Territories (6 closed), Large Buildings (4 large
  buildings), Spreading (8 territories), Creature Territories (3 closed with
  a lair), Vast Territory (a closed territory of 6+ tiles with a large
  building), Large Territories (3 closed with a large building), Two Larger
  Territories (2 closed of 5+ tiles with a large building), Mountains (6
  closed, each with a Rough or impassable border).
- Wealth, checked on the spot: Knowledge (3 upgrades; without the Warchiefs
  module 2 upgrades and 3 lore), Prosperity (50 fame tokens), Population (at
  most 1 unit in reserve, no Unrest card), Production (5 of each resource),
  Building Ownership (9 buildings in your territories).
- Wealth with validation counts, which never go down: Exploration (close 6
  territories you control), Architecture (build 5 buildings), Conquest (win
  5 combats against players), Hunting (defeat 3 creatures), Valhalla (lose
  6 units in combats against players or creatures), Development (6 fame from
  Development cards, the best total reached), Trading (6 Harvest trades),
  Refinement (upgrade or remove 4 cards). The status panes show each card
  with ✓ when fulfilled and the counts.
- Printed cards (2026-12-13, from the designer's print file, "Northgard UH
  cards 65x100 FACE EN.pdf", sent on Discord as the site's cards looked "more
  prototype like"; pictures cut by `nort/tools/victory-cards.py`): the names
  are the printed ones in every game (Diaspora for Spreading, Creature Lairs,
  Built Territories, Two Large Territories, Natural Borders, Building
  Possession; the ids stay, so saved games load). In games with the hidden
  `PrintedVictoryCards` every new game gets, Building Possession needs 7
  buildings (the TTS card 9), and the random draw sets aside a card with the
  same top left symbol as one already drawn and takes the next: resources
  (Production, Trading), lore (Knowledge, Refinement), combat (Conquest,
  Valhalla), buildings (Architecture, Building Possession, and the Map Control
  Large Buildings) (`VictoryCard.symbols`). Reading: the cards say only that
  the symbols keep them apart; the setup with chosen cards doesn't check them.
  The helmet at the top right marks the cards with a validation count (the
  site's `targets`), so it changes nothing. Older games keep the TTS Building
  Ownership card and its 9.

## Uncharted Horizons: Solo module, the Automa (2026-10-04)

From the Uncharted Horizons rulebook on Tabletopia (pages 13–18) and the 15
Automa cards and 2 reference cards from the Tabletopia module (screenshots
the owner gathered; images in `card/automa/`); code in `automa.scala`
(`AutomaCards.specs` is the cards' transcription). Pick "Solo vs Automa" on
the main menu, or "Automa (solo)" and one clan; the Automa is always a bot
(`Meta.botOnly`).

- The cards: two conditional actions each (the first possible is done),
  a Development card preference row, Flash on cards 4, 7, 11, 13 and 14, Pass
  on cards 8, 9, 12 and 13. Recruit needs 1 or 2 Leaders and units in its
  reserve; Build names its building (Altar of Kings, Fortress; "if possible a
  Carved Stone, otherwise" a Defense Tower or Training Camp; a Food Silo if
  its wood is at least its food, otherwise a Woodcutter's Lodge) and needs a
  free space of that size with 1 or 3 wood; Explore ranks the Automa's open
  territories, puts the tile on a spot next to the chosen one (its compass
  icon for the spot) and turns the tile by its rotation row; Move 1 ranks the
  territory to take a unit from (2+ units) and the one to put it in.
- Levels (option "Automa difficulty"): 1, the player also wins with four
  closed territories each with a large building; 2, more fame than the
  Automa after the last year; 3, the same with the Creatures module; 4 and
  up, the Automa draws one more card each year per level above 3.
- Setup: Enemy Secrets and Ancestral Curse leave the Development deck; the
  player goes first. The Automa places the top tile of the pile (drawing
  once more if it shows no resource) to the right of the starting tile, then
  above (or below) it, unturned when possible, and puts a Leader and two
  units on the territory with the most resources, food, wood, building
  spaces, open, farthest from the player.
- Its year: it draws 4 cards (+1 per Forge it controls, +1 per lore it has,
  which it spends, +1 per large building the player has more than it, +1 per
  level above 3). Each turn it reveals a card and does the first possible of
  its two actions (neither: next card); Flash cards play another card at
  once. Its last card with the Pass icon makes it pass if the player hasn't.
  Passing, it takes a Development card by the card's priorities (move,
  draw, recruit, explore, special, left, right), the remaining one if the
  player has passed, and in the last year the Achievement worth the most to
  it. Its cards count only for fame at the end.
- Actions: Recruit n (Leader 1, Leader 2, then units); Build; Explore; Move 1
  (one unit to a friendly or neutral territory); Move 2 with Leader 1 or 2
  (half the units, rounded up, of an adjacent territory reinforce the
  Leader, then the Leader moves: against the player with enough units to
  outnumber the defenders by at most 2, into a neutral territory with half
  its units, into its own with all but one). It ignores Rough borders and
  never empties a territory.
- Priorities narrow the candidates one after the other; a tie left is the
  player's choice. Leaders count as units (with the Warchiefs module they are
  warchiefs worth 3).
- Combat: it spends food to lead the player's best total by at most 2, or
  all it can; it takes the casualty on the choice face if that wipes out the
  enemy; casualties take units before Leaders; it retreats to one adjacent
  friendly or neutral territory with the most building points, resources,
  tiles, closed.
- Harvest as usual, then one trade of 3 wood for 1 lore with 6+ wood, one of
  3 food for 1 lore with 6+ food. No Winter costs, no Unrest. Events don't
  involve it.

## Wastelands expansion (rulebook, 12 pages; done 2026-10-05)

From the English rulebook the owner uploaded on 2026-10-05
(`Wastelands_Rulebook_150dpi_02122025_EN.pdf`, not in the repo). Uses some
Wilderness rules (impassable borders, the Wyvern).

**Components:** 7 Environment tiles, 10 Central tiles (2 of them five-player
tiles, marked with a 5), 11 creatures with cards: 2 Rock Golems, 2 Myrkalfar,
2 Giant Boars, 2 Kobolds (beige, brown each), Valdemar, Jötunn Blainn and
Hrimgandr (beige).

**New creatures** (added to the Creatures module deck, built as usual: cards
of value 6 or less shuffled, players + 1 of them on top, the rest below):
- Rock Golem: when spawning or moving, attacks only if there are buildings in
  the territory. In combat both sides add +1 axe for each skull rolled; if it
  rolls the skull/axe face it always takes the skull.
- Myrkalfar: moves twice, the second move not back to its starting point.
  The owner of the second territory discards 1 wood or, if they can't, loses
  2 fame. (Card: "Only when moving".)
- Kobold: its territory makes no fame at the Harvest (buildings included).
  Once per Harvest, the controller of a territory with a Kobold may exchange
  1 food for 1 wood or back (one exchange per Kobold).
- Giant Boar: when spawning or moving into a territory with wood (buildings
  included), attacks with +1 skull on its die. If the defender wins, +2 fame
  on their reward.
- Valdemar: when spawning or moving, removes 1 regular unit from the
  territory he arrives in. While he is alive all other creatures get +1 axe
  in combat.
- Strength / fame from the cards (TTS mod 3597126237): Rock Golem 7/4,
  Myrkalf 6/3, Giant Boar 5/2, Kobold 3/0, Valdemar 7/4 (beige only),
  Hrimgandr 8/8. Movement priorities: Rock Golem units > buildings >
  resources; Myrkalf buildings > resources > units; Giant Boar and Valdemar
  resources > buildings > units; Kobold buildings > units > resources.

**Environment tiles** (shuffled into the map tile pile at the end of setup;
with Wilderness too, use at most 12 Environment tiles in all):
- Kobold Camp (Harvest): once per controlled territory adjacent to it, a
  player may exchange 1 food or 1 wood for 1 food, 1 wood or 1 fame.
- Thor's Wrath (Combats): its controller gets +1 axe in all combats anywhere.
- Vedrfolnir (Harvest): just before the Harvest its controller may add the top
  map tile next to any open territory (not an Explore action: no clan or
  Development explore effects). In the PC version (new games, hidden
  `PCVedrfolnirReveal`; 2026-11-12) the map is whole, so instead its
  controller reveals one territory it hasn't seen, drawn at random (enemy ones
  too), at the end of each year; it stays seen, gives no fame or Explore
  bonuses. `PCVedrfolnirRevealAction(X)` switches a running game. Its Wastelands rule (adding the top map tile just before the Harvest) is
  not offered in the PC version, as the tile fits nowhere (hidden `PCVedrfolnirNoTile`, every new game;
  Winter for Clan, 2026-11-12, where Bear was asked and drew a tile that went back under the pile);
  `PCVedrfolnirNoTileAction(X)` switches a running game.
- Naströnd (Explore): impassable. When revealed, put 2 wood on it; the first
  player to control a territory adjacent to it takes them (a tie during an
  Explore: the explorer).
- Landvidi (Combats): in a combat there, the defender gets +2 axes.
- Urdarbrunn (Combats): in a combat there, the defender ignores 1 skull of the
  enemy die.
- Jötnar Camp (Explore, Recruit): when explored, Jötunn Blainn goes on it.
  Blainn is a neutral unit worth 2 axes. During the Harvest, in turn order, a
  player controlling a territory adjacent to the camp may pay 1 food on their
  turn to recruit him: he joins the clan as one of its units (1 unit for
  Winter), placed in a territory of theirs adjacent to the camp. Left alone in
  a territory, or defeated, he goes back to the camp and can be recruited
  again at the next Harvest.

**Central tiles** (setup step F: one drawn at random, or chosen, replaces the
starting tile; the others go back to the box). With five players, the
matching five-player tile (same kind of borders: regular, or impassable for
the Great Lake, Volcano and Relic) goes next to it as before; the territory
with its arrow counts as part of the central territory, ignoring the border
between them.
- Magma Flow (Start of Year): its controller draws 1 more card.
- Yggdrasil (Harvest): the controller of its centre territory gains 5 fame.
- Relic of the Gods (Harvest): impassable. Most units in adjacent territories:
  2 lore; every other player with a unit next to it: 1 lore; tied for most:
  1 lore each.
- Great Lake (Harvest): impassable. Most units in adjacent territories: 2
  food; tied: 1 each (the Wilderness Great Lake's rule). The food belongs to
  no territory, so clan powers and cards can't use it.
- Volcano (Start of Year): at the very start, the first player picks a target
  player (themselves allowed) and rolls a die: per axe the target gains 1
  fame, per skull they remove 1 unit from the map to their reserve (skull/axe
  face: both).
- Mimirsbrunn (Start of Year): after drawing, its controller may take one of
  this year's Development or Achievement cards face down on top of their deck;
  they then take no other Development or Achievement card this year.
- Hrimgandr's Lair (Creature, Winter): Hrimgandr starts on it (card next to
  the board). Strength 8, 8 fame. It never moves and doesn't share its
  territory; it only defends. While alive, Winter costs go up one level for
  everyone: 1-3 units 1 food, 4-6 2 food, 7-9 3 food 1 wood, 10-12 4 food 2
  wood, 13+ 4 food 2 wood. Once defeated it leaves the game, and from then
  on the controller of the Lair draws 1 more card at each Start of Year.
- Wyvern's Den (Creatures module and Wyvern only; Creature, Harvest): at the
  start of year 3 the Wyvern goes on it and into the creature line (Wilderness
  rules). Once it is defeated, the controller of the Den gains 2 fame each
  Harvest. Use this tile, not the Wilderness Den.
- Gate of Helheim (Creatures module only; Combats, Creatures): its controller
  gets +2 axes in any combat against creatures. At the start of the Creature
  phase the first player rolls a die; with at least one skull they draw 2
  creature cards, put one of those creatures on the Gate and the other card at
  the bottom of the creature deck.

**Art** (`webp2/nort/images/tile/waste-*`, `start-*`): the tiles from the
TTS mod 3597126237 (the ones already in `expansion/tile/` reused where they
were), cropped like the core tiles. The impassable five-player tile
(`start-5-wall`) isn't in the mod: it is the regular one with its dashed
borders redrawn as orange impassable lines. Creature cards and round tokens
(`card/creature/`, `token/creature/`) are from the mod's card images; the mod
has only the brown-paw cards, so the beige ones (`-1`) have the paw ring
recoloured. Jötunn Blainn's token is `token/blainn`.

## Uncharted Horizons: Sea module (Raids; done 2026-10-05)

From the Uncharted Horizons rulebook, pages 3 to 5 (the English PDF is in the
TTS mod 3597126237, a `Custom_PDF` object). The module lists 5 Beach tiles and
20 Raid cards; the mod has 24 Raid cards, all used here.

- Setup: the Raid deck is shuffled (step E). After placing their first map
  tile, each player leaves an empty tile space beyond it and places a Beach
  tile there, its Port facing the map (step L).
- The Beach tile: one land territory with a printed Port and a small building
  space, the sea beyond it with the Raid card slot, and the Raid unit slots
  (year 1 on the left, year 2 on the right).
- The Port: units can move from a territory with a Port to another one with a
  Port with a Move 2 or more; its defender gets
  +1 in combat; its controller may launch Raids, as soon as they conquer it.
- The Raid phase: at the end of the Actions phase, before the Creature phase
  (or the Harvest), each player controlling a Port does, for each Port, in
  turn order:
  - If the Port has a Raid card with units on it: complete the Raid (take the
    benefit for the number of units: resources per unit, or the card's action,
    for 1 year; the 2-year benefit after 2 years; units come back to the Port
    territory, after 2 years one of them goes to the reserve instead; the
    card goes to the bottom of the deck), or, with 2 units after 1 year,
    continue for a second year.
  - If the Port has no Raid card: draw 2, keep 1 face up on the Beach (the
    other to the bottom of the deck), then place 1 or 2 units from the Port
    territory on the year 1 slots.
  - A Raid can be completed and a new one started in the same turn, with any
    units in the Port territory, including those just back.
- Raiders can't move between Ports, count for Winter costs, and are lost (to
  the reserve) if their owner loses control of the Port territory. The new
  controller may keep the card left there or replace it.
- Some actions happen at the next Harvest or the next Start of Year: the card
  is kept until then, then goes to the bottom of the deck.

The cards (1 year: per unit OR the action; 2 years, 2 units: the resources OR
the action; "any" is a resource of the player's choice): Calm the Storm,
Raider's Reward, Outpost Establishment, Uncharted Journey, Bold Maneuver,
Clear the Frontlines, Trade and Triumph, Conqueror's Tribute, Frontline
Reinforcements, Elder's Wisdom, Infiltrate and Conquer, Renewal Ritual, Heroic
Homestead, Predator's Pride, Raze and Conquer, Warlord's Tribute, Glory of the
Homeland, Brotherhood of Arms, Fame for Fortune, Sacred Stones, Woodland
Bounty, Ancient Wisdom, Valor's Reward, Bounty of the Harvest. Their texts are
in `RaidCard.list` in `sea.scala`.

## Uncharted Horizons: Development cards and map tiles (2026-10-06)

From the card sheets and map tile textures of the TTS mod 3597126237 (the
rulebook lists the components but prints no card text). The cards are
shuffled into the decks with the option "Uncharted Horizons Development
cards"; as many cards are revealed each year as usual.

- Early: **Explorer** (0, Move 2; after it, if no combat was triggered, may
  draw 1), **Simple Trading** (1, exchange 1 resource for another, then may
  draw 1), **Archery Range** (2, roll a die against an enemy territory next to
  one of yours: 1 enemy unit removed per skull, 1 more if your territory has a
  Defense Tower), **Silent Watchers** (2, for up to 3 Defense Towers, a
  different one each of: collect 1 resource from its territory, recruit 1
  there, draw 1), **Fateful Gifts** (2, Flash: 1 of each resource a closed
  territory you control doesn't produce).
- Advanced: **Tamer** (2, Flash: 1 unit to any neutral territory, or a
  creature moved once or twice, then activated), **Local Trading** (3, any 2
  resources for 1, any number of times, then may draw 1), **Brewer** (2,
  Flash: collect from a territory you control as at harvest), **Healer** (1,
  Recruit 1, then may draw 1), **Fleeting Prosperity** (3, Flash: a small
  building you control works 3 times, then goes back to the reserve),
  **Forged for War** (0, Move 2, +1 axe per own territory next to each combat),
  **House** (2, Build, then may draw 1), **Emissary** (1, Explore, then may
  draw 1).
- Achievements: **Mountaineer** (2 fame per territory you control with a
  Rough border) and **Sailor** (2 fame per open territory you control).

The five map tiles are shuffled into the map tiles with the option "Uncharted
Horizons map tiles" (the rulebook: "You can shuffle them into the main pile of
Map tiles when setting up"). The Bridge has three territories: two cliffs
behind impassable lines, which the bridge makes adjacent, and the valley under
it.

## Uncharted Horizons: Training Fields module (done 2026-10-05)

From the Uncharted Horizons rulebook, pages 14 to 16. A separate two-player
game, reached from "Training Grounds" on the main menu.

- 13 base-game tiles (01, 06, 08, 10, 12, 14, 16, 19, 20, 23, 26, 30, 32);
  one is removed at random and 12 go face down in a 4x3 grid. The two
  opposite corners are turned face up as the players' base tiles. 10 units
  each, 3 of them on the base tile. No clan powers, no seasons, no fame.
- Seven Action cards each (Combat Bonus in brackets): Recruit (3), Explore
  (3), Special (2), Move 2 (2), Move 1 (1), Build (1), Refresh (0). A turn is
  one face-up card, which is then turned face down.
- Recruit: 1 unit on the base tile, or in a territory with your Training
  Camp, +1 per Training Camp there. Explore: turn a face-down tile adjacent
  to your territory face up (no rotation choice); if that joins enemy units,
  you attack. Build: a building from the shared supply, whose cost is
  resources you control (nothing is spent): Defense Tower (2, 1 wood),
  Training Camp (3, 1 wood), Wood Monopoly (1, 3 wood), Food Monopoly (1,
  1 wood + 3 food), Lore Monopoly (1, 1 wood + 3 lore). Special: Recruit,
  Build, Explore or Move 1.
- Refresh: the opponent scores 1 VP per set of three different resources
  they control plus 1 per Monopoly, then all your cards turn face up.
  The first to 5 VP wins at once.
- Combat: each side's strength is its units plus the Combat Bonus of one
  of its face-up cards at random (a Refresh drawn gives no bonus, turns its
  owner's cards face up and scores nothing for the opponent). Each side
  loses a unit, the attacker one more per Defense Tower. A side with no
  units left loses; both wiped out leaves the territory neutral. Otherwise
  the higher strength wins, ties to the defender, and the loser retreats or
  loses its units.

## Fan content: Minerals module (done 2026-10-21)

Fan-made by Maciej "Niedźwiedź" Drewing (BoardGameGeek user Niedwiediew,
file 255809, "[Fan-made] Module: Minerals [ENG/PL/HU]", v2 of 2023). Built from
its Polish print-and-play version by Czacha Games (3 pages, the same rules,
with the Mine tokens) and the author's answer under the BGG file, then checked
against the English one-page PDF uploaded on 2026-10-21, whose names are
used (Gem, not Ruby). The art
(`token/building/mine`, `ui/stone`, `ui/iron`, `ui/gem`) is cut from that PDF.

- Setup: 7 Mine tokens join the buildings; the minerals in the supply are
  3, 2 and 1.5 per player (rounded up) of Stone, Iron and Gem, the module's
  table for 2 to 5 players (6/4/3 ... 15/10/8), extended the same way to 6
  (18/12/9) and, against the Automa, counted for 2.
- Mine: a small building (1 wood) on a small space, only in a territory with
  a creature lair (the lairs printed on the tiles, with or without the
  Creatures module).
- Harvest: after the harvest and its extras (Dragon, Squirrel, the Kobolds),
  before the trades, each player with Mines in turn order rolls the combat
  die; the symbols times the Mines are exchanged: 2 axes for a Stone, an axe
  and a skull for an Iron, 2 skulls for a Gem, as far as the supply goes.
  The "1 point or 1 casualty" face gives one symbol per Mine, each picked
  apart (the author's answer). The player picks among the hauls that can't
  be bettered (`MineralsExpansion.hauls`). An upgraded Mine counts as two.
- Each mineral is worth two resources of the player's choice for trading,
  Winter and the final fame. Resources can't be traded for minerals; spent
  minerals leave the game (they don't go back to the supply).
  - Trading: a mineral and a resource, or two minerals, pay for one resource
    (the three-for-one trade; with two minerals one is wasted).
  - Winter: a player who can't pay with food and wood may pay the rest with
    minerals (the fewest that cover it, each counting as 2 food or wood),
    or keep them and take the Unrest card.
  - Final fame: 1 per 3 resources, a mineral counting as 2.
  - Other payments of "any resources" (Resourceful People, Local Trading)
    don't take minerals: the module names only trading, discards and fame.
- Stone: during a Build action (a Build card, Feast as Build, House, ...),
  one of the player's buildings may be upgraded, 1 Stone for a small one,
  2 for a large one, whether or not anything is built. An upgraded building
  counts as two of its kind for every effect (`Game.counted`, `working`):
  resources, combat points, Training Camps, Forges, Altars, Builder, Mines.
  It still takes one space and one supply token, and is one building for the
  tie-breaks and the three-territories win. When it leaves the map (removed
  or replaced) its Stone goes back to the box (`buildings_=` in `game.scala`).
  In games with the hidden `BuildOrUpgrade` every new game gets (2026-11-16: Snake's Feast built a Food Silo in
  Winter for Clan and was then offered the upgrade), a Build either builds or upgrades: the upgrade (with Stone, or the PC
  version's Town Hall) is offered only before anything is built, and ends the Build (`game.builtThisBuild`);
  `BuildOrUpgradeAction(X)` switches a running game.
- Iron: "during Step 3 of Combat", so in every fight: after each side's food,
  that side may spend one Iron to roll two combat dice and add them up; "1
  point or 1 casualty" faces are picked as usual against a clan, and give the
  point against a creature (casualties don't hurt creatures). Liv's and Ox's
  rerolls don't apply to the two dice.
- Gem: while playing cards (the Play cards choice, before the first card,
  or after any), a player may spend Gems, one at a time: each takes a card
  with fame from their discard pile, gains its printed fame, and puts it on
  top of their draw pile.
- The Automa neither builds Mines nor uses minerals.

## Fan content: Warchiefs PC version (done 2026-10-22)

Marzaus's variant (Discord, northgard-fanmade-content, "Warchiefs PC version"), making
the warchiefs play more like the video game's. Option `ModuleOption(WarchiefsPC)`, under
"Fan content", needs the warchiefs (the Warchiefs module or "Warchief pawns only"). His post:
warchiefs (not Kaja) need a military camp to recruit and cost double; they can't be recruited
during setup; they can only be killed with 2 casualties (and ignore anything with "remove a
unit"); they aren't counted for army cap and Winter cost. Readings (`pcChief` and `toughness`
in `game.scala`, `chiefAtSetup`, `chiefPrice` and `recruitChief` in `map.scala`):

- Only the clan's warchief. Kaija, Brundr and Kaelinn, Horse's Brok and the Automa's Leaders
  keep the usual rules.
- Recruiting it costs 2 units, into a territory the clan controls with a Training Camp (also
  the Legions path's free camps): 1 of the Recruit's units and the extra unit that territory's
  camp would give, so the starting Recruit 1 can bring it (hidden `PCChiefCampPays`, every new
  game since 2026-11-07, after Marzaus said he couldn't recruit the chief and the bot never had
  one; `campPays`, `campBonus` and `game.chiefCamp`; `PCChiefCampPaysAction(X)` switches a running
  game). Older games take 2 of the Recruit's own units, so only a Recruit 2 card brings it, and
  the camp's extra unit comes as usual.
- No warchief at setup: three units in each placement.
- In a fight (against a clan or a creature) it takes 2 casualties to kill it: a side's
  casualties are capped at its figures plus one for the warchief. A player picking casualties
  may leave one over that nothing else can take, so the warchief lives; it carries no damage
  to the next fight. Without a choice, units go first, then the warchief if 2 are left.
- Removals of one figure outside a fight (the Swamp, the Poisonous Swamp, creatures, Events)
  pass it by. It is still lost with the rest of its side when they have nowhere to retreat.
- Winter costs leave it out (`FactionState.winterUnits`). The 14-unit supply never counted it,
  so "army cap" changes nothing.

## Fan content: Military paths module (2026-10-22)

Fan-made, posted in the Discord channel northgard-fanmade-content
(thread "Military paths"); screenshots of the post came on 2026-10-22.
The post is short, so the open points were put to the owner in a Claude Doc
("Military paths: rule questions and plan"); the readings below are the ones
proposed there, to change if Marzaus answers otherwise.

- MXP is a number per clan (`game.mxp`), shown on its panel. Levels at 5,
  50 and 100. At 5 MXP the clan picks a path (a choice right after the fight,
  or at the end of the year), kept for the rest of the game; levels 2 and 3
  are that path's. Leadership is offered only with the Warchiefs module.
  Choices wait for `MilitaryCheckAction`, after each fight (`FightOverAction`)
  and at the end of the year.
- Gains: defeating a creature, twice its fame (attacking or defending; a
  Wyvern driven back gives nothing). A fight against a clan: the winner gets 1 per
  enemy figure the fight began with (units, Militia, the bodyguard, the
  warchief, Kaija and the other companions, Blainn; counted before any kill,
  the towers' and Leadership's before the fight included; `game.fightSize`),
  even if it killed none (2026-10-23: "If I fought against 8 units
  and I won that battle, even if I didn't kill anybody, I should still get 8
  MXP"; Intimidate pushing out the last unit is a win against 1). And each
  side, won, lost or tied, 2 per enemy unit it killed (Militia and the bodyguard too, and
  those killed before the fight) and 10 for an enemy warchief; companions give
  nothing. (The first reading gave MXP to the winner only; Marzaus answered on
  2026-10-22 that both sides score.) Destroying a Defense Tower in a territory the
  clan doesn't control (Egil's Fury, a Raid's raze, The True Hero): 3. The
  Automa takes no part.
- End of the year (after Winter, `EndOfYearAction`): Leadership 1, 1 per unit
  and Militia in the warchief's territory; Guardian 1, 3 per Defense Tower
  controlled; Legions 1, 3 per Training Camp controlled; Legions 2, one unit
  from the supply at each Training Camp; Leadership's dead bodyguard comes back.
  With the Wilderness, its Geysers took over the End of the Year and none of
  this happened (2026-11-01); in games with the hidden
  `EndOfYearAfterGeysers` every new game gets, the Geysers go first and the End
  of the Year then goes on through the Military paths. A running game can be
  switched over with `EndOfYearAfterGeysersAction(X)`.
- A unit lost outside a fight (Draugr, Valdemar, the Swamp, the Poisonous Swamp,
  the Volcano, the Wyvern, events) may be the bodyguard or a Militia instead: the
  clan is asked right after, with "Lose a unit" and each of them, in games with
  the hidden `PickLoneLoss` every new game gets (2026-11-07: a unit was
  always lost, so the bodyguard, back each year, never was). Cards that remove
  an enemy's unit (Plunder, Raid, Endless Tide, ...) still take a unit.
- Leadership. 1: the bodyguard (`game.guards`) is a figure that is wherever the
  warchief is (it moves, retreats and goes to the reserve with it), worth 1
  combat point, lost as a casualty after the units and Militia and before the
  warchief; not one of the 14 units, no Winter cost. Horse Clan's two
  warchiefs each have one, Eitria's and Brok's (`game.brokGuard`, beside Brok),
  in games with the hidden `HorseTwoGuards` every new game gets
  (2026-11-06; `HorseTwoGuardsAction(X)` switches a running game); where both
  are in a fight, Eitria's goes first, and the casualty picker's bodyguard
  switch is one of them, the other counted with the units. A clan picking its
  casualties loses the warchief only with its bodyguard, and Horse's Brok only
  with his, in games with the hidden `GuardBeforeChief` every new game gets
  (2026-11-11, Saga and Clan: Horse won a fight, lost Eitria and a unit,
  and her bodyguard went to the reserve with her; `GuardBeforeChiefAction(X)`
  switches a running game). With the bodyguard and other units in the fight, the
  clan is asked whether the bodyguard goes first even when that is its only choice
  (2026-11-11: with the Warchiefs PC version's 2-casualty warchief and 1
  casualty he was never asked), in games with the hidden `GuardCasualtyAsked`
  every new game gets (`guardChoice` in `map.scala`). 2: one reroll in each
  fight with the warchief, against a clan, and against a creature too in games
  with the hidden `MilitaryRerollCreatures` every new game gets
  (2026-11-04; `MilitaryRerollCreaturesAction(X)` switches a running game)
  (as Liv's; with Liv, one each: the path's is offered first, and Liv's (or Ox's
  Ancestral Equipment 3) after it, kept or rerolled, in games with the hidden
  `BothRerolls` every new game gets; older games offered Liv's only after a kept
  die (Iron for Fame, 2026-12-12); `BothRerollsAction(X)` switches a running game),
  +1 combat point where the warchief fights, and after a Move card's moves
  the warchief may cross one more regular border (`ChiefMoveAction`; not into
  the Swamp, a teammate's territory or a Brown Bear's), from a territory the
  clan controls, as every Move starts, so not out of a fight it walked into nor
  on through an enemy's territory (reported on Discord on 2026-11-04), in games
  with the hidden `ChiefMoveFromHeld` every new game gets; older games let it
  move on from anywhere. `ChiefMoveFromHeldAction(X)` switches a running game.
  It is "once more", so only after the warchief moved with the card
  (`game.chiefMoved`; 2026-11-04), in games with the hidden
  `ChiefMoveAfterMove` every new game gets (`ChiefMoveAfterMoveAction(X)`). 3: the warchief's
  territory recruits one more unit, like a Training Camp; after a fight the
  warchief's side wins, each enemy unit killed there is replaced by one of the
  clan's from its supply; attacking a clan, the warchief kills 1 enemy unit
  before the fight (after step 1), and if that was the last enemy figure the
  attacker wins without dice.
- Guardian. 1: Defense Towers cost no wood and may go on a spot that takes no
  space (still one per territory); defending, each tower kills an attacking
  unit (or the bodyguard) before the fight, and only the towers that killed
  nothing add their casualty at the end (`game.towersUsed`). Not against a
  Conqueror, nor against Shieldbearers and Borgild's Shield (their cancelled
  casualty stays at the end). If the towers kill every attacker, the defender
  wins without dice. With the Tower PC version every tower already kills
  before the fight, so Guardian adds no second kill, and its towers cost no
  wood there either. 2: four Militia (`game.militia`), placed one by one in
  the clan's territories: they count as figures (control, combat points, 1
  each, casualties after the units), aren't units for the supply, Winter or
  card effects on units, move with Move cards only into the clan's own
  territories, retreat only there (or are lost). At the end of each year one dead Militia
  comes back, placed by the clan in one of its territories (`game.militiaBack`;
  Marzaus, 2026-10-22, when asked whether they come back). 3: Defense Towers recruit one more unit like Training Camps; once a
  year, the first Fortress the clan builds costs no wood (`freeFortress`,
  `game.fortressYear`); it is a usual Fortress otherwise (a large building
  space, +2 combat points to the defender). Marzaus's "Palisade" is the
  Fortress: he showed the video game's token (an axe ×2) on 2026-10-22, and
  the owner confirmed it; it was first read as a new small building on no
  space giving +1.
- Legions. 1: Training Camps cost no wood and may take no space; each recruits
  2 units instead of 1. 2: see the end of the year. 3: +1 combat point for
  every 2 of the clan's units in a fight (units only), and one reroll in each
  fight against a clan (and a creature, with `MilitaryRerollCreatures`).

## Fan content: Lion Kingdom (2026-10-24)

A clan made up for the site, not published anywhere: the Northgard video game's Kingdom of Neustria (its
Lion clan), from the design asked for on 2026-10-21 (Claude Doc "Lion Kingdom for Uncharted Lands"),
with Robotos's Chapel and alternative starting deck from Discord. Picking it in the clan picker turns it on
(module `LionKingdom`, hidden); it isn't offered in Adset or by the Random Clan picks. Its art is made from the
game's own images by `nort/tools/lion-art.py`, with the video game's Lion emblem and Hildegard (her unit icon, also her
figure on the map) from the Northgard wiki (`expansion/lion/`, asked for on 2026-10-24).

- Clan card "Lion Kingdom" (flash): Recruit 1, then pay up to 2 lore for 1 more unit each in the same territory.
- Clan power, Forts and Lords: 3 Lord tokens. Building a Defense Tower puts a Lord from the reserve on it.
  Defending a territory against a clan, each Lord there adds 2 combat points. Lords never move, never take
  casualties, aren't units and don't hold territory; a Lord goes back to the reserve when its tower is gone or
  the Lion loses the territory. (The design had Lords as figures that could be killed; that was simplified.)
  The Lion keeps the territory, for its Lords, while it has figures there (hidden `LordsWhileContested`, every new
  game since 2026-10-25, after a bug report): before it, a Lord needed the Lion to control the territory alone, so an
  attacker moving in sent it back to the reserve, and Lords never added their combat points.
  Each Lord adds its 2 combat points to every combat in its territory, the Lion attacking or defending, against a clan
  or a creature (hidden `LordsInEveryFight`, every new game since 2026-10-25, after a bug report where the Lion attacked
  a Draugr beside its own Lord; the owner's choice). Older games count them only defending against a clan.
- Chapel: the Lion builds Chapels instead of Carved Stones, on Carved Stone spaces (7, cost 1); each gives 1 lore at
  harvest in every new game (hidden `LionChapelLore`, 2026-10-25), 1 fame in older games; none under a
  Kobold (like the Altar of Kings).
- Rise of the Twelve Peers (upgrade, flash): Recruit 1 in each territory the Lion controls with a Chapel, then may put a
  Lord from the reserve on a Defense Tower without one (every new game: hidden `LionChapelPeers`, the owner,
  2026-10-25; picture `card/clan/lion-rise-of-the-twelve-peers-chapels.webp`). Older games: Recruit 1 in up to 2
  territories with a Defense Tower or Training Camp, then the same Lord.
- Ost (upgrade, in place of Abundance in every new game: hidden `LionOst`, asked for on 2026-10-25, named after
  the video game's Faith tree entry): build 1 Defense Tower for free (on a free space, with a Lord from the reserve as
  usual); until the end of the year, the Lords next to a combat the Lion starts, against a clan or a creature, join it,
  2 combat points each, and go back to their towers after it, won or lost (they never take casualties). With Hildegard's Vow a Lord still counts once. The card
  picture is `card/clan/lion-ost.webp` (`lion-art.py <images> <previews> lion-ost`): the lion emblem, and the Build icon and the Lord token on its bar.
- Abundance (upgrade, older games): Build; then a territory with 3 or more buildings gives its resources as at harvest.
- Hildegard's Vow (upgrade): Move 2; in its combats (against clans or creatures), +2 combat points for each of the
  Lion's Chapels in a territory it controls next to the fight (every new game: hidden `LionChapelVow`, the owner,
  2026-10-25; picture `card/clan/lion-hildegards-vow-chapels.webp`). Older games: +2 for each Lord next to the fight, in
  combats against clans.
- Warchief Hildegard (Warchiefs module): after a combat she was in, 1 lore for each casualty the enemy suffered.
- Faith (every new game since 2026-10-28: hidden `LionFaith`, asked for; the video game's Faith icon from the
  Northgard wiki, set on a disc by `nort/tools/faith-icon.py`, `ui/faith.webp`): a fourth resource only the Lion has, in its
  panel between the lore and the fame. It gains 1 Faith for each casualty the enemy suffers in a combat against a clan
  where its Lords add combat points (in their territory, or next to it with Ost or the older Hildegard's Vow) or Hildegard
  fights (her lore becomes Faith; 1 per casualty once, with both), and 1 Faith for each Chapel at harvest instead of the
  lore. Its clan upgrades cost Faith instead of lore (its Lore Tree is the Faith Tree); Replace and Remove still cost lore.
  Faith is paid and taken in the harvest's 3-for-1 trades like the other resources, and in 1-for-1 trades only with a
  teammate that has Faith too (another Lion), so no other clan holds it; it counts in the final fame's resources (1 per 3).
  With Faith the three clan cards change (`CardVersions.lionFaith` in `nort/editions.scala`, pictures by `lion-art.py`):
  - Ost, the clan card in place of "Lion Kingdom" (flash, corrected on 2026-10-29): only the Lords joining the
    combats the Lion starts next to them until the end of the year, with no free Defense Tower (`lion-ost-lords.webp`).
  - Rise of the Twelve Peers (upgrade, flash): build 1 Defense Tower for free (a Lord from the reserve goes on it as usual),
    then may put a Lord from the reserve on another Defense Tower without one (`lion-rise-of-the-twelve-peers-tower.webp`).
  - Paladins (upgrade, flash, in Ost's place): Recruit 1, then pay up to 4 Faith for 1 more unit each in the same
    territory (5 units at most; `card/clan/lion-paladins.webp`).
  Hildegard's Vow doesn't change.
- Its own starting deck (every new game, hidden `LionOwnDeck`, 2026-10-24; a setup option at first, `LionStartingDeck`, kept for the games that picked it): Adventure (Explore or Move 1), Toil (Build, or collect 1 food or 1 wood) and
  Prey (Recruit 1, or 1 fame), two of each, instead of the six core starting cards.

## Prototype content: Eagle Clan and Dark Vaettir (2026-12-12)

On the Kickstarter list but left out of the published boxes; the designers' side shared the cards and board on Discord to get
feedback. The art is theirs (`nort/tools/eagle-art.py`, sources in `nort/tools/eagle-sources/`). Both count in ranked games (Garrett, 2026-12-12).

**Eagle Clan** (`nort/eagle.scala`): picked in the clan picker's "Prototype content (unpublished)" section; in the Adset draft
(Garrett, 2026-12-12), not in the Random Clan picks.
- Clan power: when the Eagle closes one of its territories it collects 1 food, or, if the territory has a creature lair, 1 food or
  1 lore (its choice).
- Warchief Grif: 3 combat points (1 more) in a fight in a territory with a creature lair.
- Eagle Clan (flash): Explore. The tile may also go next to a neutral territory (open, no figures) adjacent to one the Eagle
  controls; closing such a territory gives the Eagle the closing fame and its clan power, as if it were its own.
- Nomadic Tribe (flash, upgrade): Move 1, or move any number of units (and Grif) from one territory the Eagle controls to any
  territory with a creature lair the Eagle may enter. Into an enemy's territory it starts a fight; into a creature's, the
  creature may be attacked as after a Move.
- Training Field (upgrade): Recruit 2, plus 1 more unit in each territory with a creature lair that Recruit placed units in.
  Only this card's Recruit gets the extra unit (Garrett's pick, 2026-12-12), not every Recruit.
- Blood Eagle (warchief card): Move 2, and 1 more combat point for each casualty inflicted in a combat it starts (as the Lynx's
  The Wise One).

**Dark Vaettir** (`DarkVaettirOption`, under "Prototype content", needs Creatures): its two cards (beige and brown lair) go into
the creature deck. Strength 7, 4 fame, doesn't share its territory: like the Fallen Valkyrie it attacks a clan whose territory it
appears or moves into, and units moving into its territory must fight it. When it attacks, the defender can't spend food as a
combat bonus. It moves towards the most resources, then the most units, then the most buildings.

## Expansions (later)

The rest of Uncharted
Horizons (drafting setup). The TTS mod 3597126237 has its cards and its rulebook PDF.

## Interpretations (choices made where the summary above is not enough)

- Card editions (2026-10-22, `nort/editions.scala`): the 2nd edition Stag Clan card's "Move 1 action with only one of your units"
  moves one unit (not Kaija nor the warchief), from any of the clan's territories, and is a full Move action, so it may attack.
  The 2nd edition Rapacious Exploitation no longer prints "if they don't have enough resources, they must discard"; a player
  who can't pay still has to discard. The draw is offered only when the Snake has cards left to draw.

Check these against the rulebook when it is at hand.

- **Uncharted Horizons Development cards**:
  - An "axe" (Forged for War) is a combat point and a "skull" (Archery Range)
    a casualty, as on the die; the die face with a choice counts as a skull.
    Archery Range removes units only, not the warchief or Kaija; the Defense
    Tower bonus counts when any of your territories next to the target has
    one, and applies even with no skull rolled.
  - Forged for War counts your controlled territories next to each combat
    when that combat starts, so one won earlier counts; it adds to creature
    fights too.
  - Explorer: a combat was triggered when a fight (against a player or a
    creature) took place during the Move; a territory taken without a fight
    doesn't count.
  - Fleeting Prosperity "activates" a Food Silo, Woodcutter Lodge or Carved
    Stone as 3 of its resource, and a Training Camp as 3 units recruited in
    its territory; a Defense Tower can't be chosen.
  - Silent Watchers' "collect 1 resource from its territory" is a resource
    the territory produces. Tamer's unit goes to a territory with no figures
    and no creature (not the Swamp); its creature moves to adjacent
    territories without a creature and then acts as in the Creature phase.
  - Local Trading pays any 2 resources (the same or different) for 1 of
    another kind than at least one of them.
- **The Bridge**: the bridge deck is drawn as part of the valley's area.
- **Training Fields**:
  - Sets of three resources count only the resources printed on the map
    territories a player controls.
  - Each Defense Tower in the territory adds one casualty to the attacker.
  - Recruiting on the base tile needs it free of enemy units.
  - The hidden tiles get random rotations; Explore never asks for one.
  - A retreat can't cross a Rough border (as in the base game).
  - A card with no legal effect can't be played (Refresh always can).
  - Move 2's two steps can move different units.
  - Each player's Action cards are in their player color (the box has gold
    and green sets).

- **Sea module**:
  - The Beach tile is drawn as four map cells: the Port's land tile, the sea
    beyond it and a shore wing on each side of the sea, cut from the
    rulebook's picture (there is no scan of the tile). The sea takes no
    tiles. The Port territory is the Port's land above the shore's dashes;
    each wing's land is two ordinary territories split by the dashes running
    to its outer top corner (owner, 2026-10-06), joining the tiles placed
    beside the Port and beyond the wing like any tile side, so no border
    stops at the shore (a boundary never dead-ends). The Port territory has no resources.
  - With two or four players the Beach goes straight out from the player's
    first tile, beyond an empty space. With three players the Beaches are
    where the rulebook's 3 PLAYER SETUP picture puts them (hidden
    `ThreePlayerBeaches`, every new game; Discord, northgard-feedback,
    2026-11-22; older games went straight out too): with the starting tile at
    (0, 0) and the first tiles west, north and east of it, the west and north
    Beaches straight out (Ports at (-3, 0) and (0, -3)) and the third one
    south, under the east first tile, beyond an empty space (Port at (1, 2),
    sea south). Each player gets the free Beach nearest their first tile
    (`threePlayerBeaches` in `sea.scala`). With five or six players (the
    two-tile starting tile) the Beaches are where the rulebook's five-player
    picture puts them (`fivePlayerBeaches` in `sea.scala`; owner, 2026-10-10):
    with the starting tile at (0, 0) and (1, 0), a ring of empty spaces around
    the first tiles, one Beach on the west side out from the west first tile,
    two on the east side side by side with one space between them (Ports at
    (3, -2) and (3, 2)), one north and one south (Ports at (-1, -3) and
    (-1, 3)). With six players the west side gets two like the east (Ports at
    (-2, -2) and (-2, 2)) and the north and south ones move to (0, -3) and
    (1, 3). Each player gets the free Beach nearest their first tile. The box
    has five Beaches; a sixth is added so six-player games (and 3v3) get one each.
  - Port to Port costs 2 moves, like a Rough border, and the figures may go on
    with the moves left, stopping on the shore only when they attack, like any
    Move (the newer rulebook: "If a player is on a territory adjacent to a Port,
    and use a Move 3, they may use one Move to get on Port and another two to get
    to a different Port"; Discord, 2026-11-08), in
    games with the hidden `SailOnFromPort` every new game gets
    (`SailOnFromPortAction(X)` switches a running game). Effects that ignore Rough
    borders don't make it cheaper, as the sea isn't a border. Older games read the
    first rulebook's "additional moves are ignored": it costs all the moves left.
    It is offered only between territories that aren't next to each other.
  - The Port's +1 is a combat point for whoever defends the Port territory
    against a player or a creature.
  - Raiders stay theirs while no other player has figures in the Port
    territory, even if they sent their last units from it; they are lost at
    the start of the Raid phase if another player is there.
  - Drawing a Raid card is offered only with at least one unit in the Port
    territory to send; a card left on a Port by its last owner can be used
    (send units) or replaced by drawing 2.
  - 1-year actions don't scale with the units sent (as in the rulebook's
    example); resources do.
  - Raider's Reward and Warlord's Tribute take the resources after the
    Harvest, from what the territory produced (as much as the owner has
    left); Raider's Reward (2 years) also takes the territory's fame
    (2 for a closed territory of 3 tiles or more, 1 for a smaller closed one).
    Warlord's Tribute (2 years) takes, in each open enemy territory, the
    produced resource its owner has most of.
  - Conqueror's Tribute counts every open territory controlled by an enemy.
  - Trade and Triumph (2 years): any number of 1:1 exchanges, 1 fame each,
    never taking a resource already given nor giving one already taken.
  - Glory of the Homeland (1 year) counts territories of 1 or 2 tiles; (2
    years) the closed-territory fame as at Harvest, then any number of moves
    of units between the player's own territories.
  - Predator's Pride (2 years): only the fame (2 per lair); its option to move
    two creatures twice each is not implemented.
  - Elder's Wisdom (2 years): the clan upgrade card is any card still in the
    player's upgrade pile (warchief upgrade cards included).
  - Sacred Stones (1 year) and Ancient Wisdom: the Carved Stone may go on a
    small building space or a Carved Stone space; Sacred Stones (2 years)
    needs no space, in territories without a Carved Stone.
  - Cards that remove units or buildings only take units (never a warchief,
    Kaija or the like).
  - Uncharted Journey explores from open territories the player controls or
    open neutral ones.
  - The Automa doesn't raid.

- **Automa**:
  - Its Leaders are its warchief (Leader 1) and its companion figure
    (Leader 2). Without the Warchiefs module they are worth 1 like units
    (the rulebook's example counts "Leader + 3 units" as 4); with it, 3.
  - Creatures: the Automa never moves into a territory with a creature;
    creature prompts aimed at it are answered by its bot.
    When a creature picks where to move, the Automa's figures are ignored
    (a ruling from 2026-10-05): a territory with only Automa
    figures counts as empty, and only the player's figures count for "most
    units".
  - The die's choice face: the casualty only when the enemy has one figure
    left in the fight.
  - Explore's rotation row is measured with the tile in place: resources,
    food, wood and spaces of the territory explored from; the closed icon
    prefers a turn that closes any territory; least rotations last.
  - Explore's territory row ranks the Automa's open territories that have a
    free spot; the compass icon also picks the spot next to that territory.
  - Build: it puts a small building on a small space, then a Carved Stone
    space (large spaces take only large buildings).
  - Snake's Stolen Lore and Rapacious Exploitation adjustments aren't
    implemented (the Automa has no hand or active area).
- **Events**:
  - Happy People acts after drawing, with the other start-of-year Events, so
    its Unrest card may also come from the hand.
  - Blood Moon and Conquests apply to fights between players only. Blood
    Moon's fame counts every figure lost.
  - "Remove 1 unit" (Levy, Infestation, Kraken's Attack) takes a unit first,
    then the warchief, then a companion; Sailor Ghosts and Draugr Invasion
    take units only.
  - Earthquake: wood is paid for as many territories as possible; the unpaid
    ones are those with the fewest large buildings, and the player picks the
    building each one loses.
  - Levy and Infestation look at what a territory produces (tiles and
    buildings). Bountiful Year's territory may be open or closed.
- **Alternative victory**:
  - "Close 6 territories you control" counts territories closed by your own
    Explore actions. Architecture counts every building placed through a
    Build action (Quality of Life's tower doesn't count). Refinement counts
    Remove and Upgrade (Replace doesn't change the deck).
  - The cards are checked at the end of every year, including the last; the
    three-stronghold win stays off even when Large Territories is drawn (it
    is then simply a Map Control card).
- **New Blood** (no rulebook; the boards and cards are the source):
  - Brundr and Kaelinn, and Horse's second warchief Brok (Warchiefs module
    only), use Kaija's rules: one figure, moves with the units, taken as a
    casualty chosen by the player like the warchief, can't be targeted by card
    effects on enemy units, doesn't count for the 14-unit limit. Unlike
    Kaija they may enter enemy territories. Brundr and Kaelinn count
    for winter, each like a unit (2026-11-01; hidden `LynxesCostWinter`, every new game; older
    games left them out, reading the Uncharted Horizons rulebook); Brok does too, like a warchief.
    Without the Warchiefs module Horse has no warchief and no Brok.
  - Brundr and Kaelinn's Move 1 doesn't cross Rough borders; the units with
    it may stay behind (any number go). It is offered before the card (or
    after it), and only for clan cards played, not copied ones.
  - Dragon: only units (not warchiefs or companions) go on the Pyre, and only
    from fights between players. Units on the Pyre are neither on the map
    nor in the reserve (Dragon starts with 13 in reserve). Without a
    sacrifice Dragon gets nothing at the Harvest (no fame, no resources); the
    choice is made before the Harvest. The extra food or wood comes "from one
    of your territories": since 2026-10-19 (hidden `DragonExtraFromTerritory`,
    every new game) only a resource one of them gave at this Harvest, less the
    one Snake's Scorched Earth took there, so no wood without a territory that
    gives wood (the Great Lakes' food doesn't count). Older games offer either
    while Dragon controls a territory. A captured unit with the Pyre full just goes
    back to its owner's reserve. Svarn's Menders puts the attacker's casualties on
    the card during the combat, so they don't go on the Pyre.
  - Kraken: a High Tide token goes back as soon as Kraken has no figures in
    its territory. Its casualty applies to fights between players only. The
    Kraken Clan card's food or wood must be one a territory Kraken controls
    with a High Tide token gives at harvest (its icons and buildings; with
    neither, only the draw is left), as the card says "from a territory"
    (2026-10-19; games started before that, without the hidden
    `KrakenFromTerritory` option, offer either whatever the territory gives).
    Knowledge from Beyond follows the print card posted on 2026-10-20:
    each territory gets its own choice, so one option can be taken for every
    territory; Collect offers only a resource that territory gives at harvest
    (food, wood or lore), and Recruit is a Recruit, so the territory's Training
    Camp adds its unit (and Robotos its extra one), as with Proliferation and
    the other Recruit cards. Games started before that, without the hidden
    `KnowledgeEachTerritory` option, offer each option once, any resource, and
    no Training Camp unit.
  - Ox: the token goes on a free small building space or Carved Stone space
    of the explored tile that Ox picks (small buildings go on both), even in a
    neutral or enemy territory; none if the tile has no such space
    (2026-10-12; games started before that put it on the first free small
    building space, never a Carved Stone one, `OxPicksSpace`). Tokens are used in every fight, against
    creatures too (2026-10-11), chosen before food is spent; against a
    creature token 6's extra casualty does nothing, as creatures ignore
    casualties. A space with a token can't be built on.
  - Horse: "close a territory" means one Horse controls, closed by Horse's
    Explore; one choice per territory. Quality of Life's resource is one of
    the kinds the territory produces.
  - Rat: the closing units are placed automatically (while the reserve
    lasts). Rat Clan's wood stays with Rat if the build doesn't use it.
  - Squirrel's after-harvest gain comes before the trades.
  - Howl from the Sea's unit for a lost combat goes where the first group
    retreats.

- **Wilderness**, where the rulebook says nothing:
  - The Swamp's unit is lost when the figures enter it (units first, then
    the warchief, then Kaija). Figures in the Swamp must leave it with the
    same Move, all together, before any other figures move. The Swamp
    can't be entered with a Fallen Valkyrie or a Wyvern in it, nor left with
    a Brown Bear in it, so no one can be stuck there. Hidden Ways, Bribery,
    Intimidate, retreats, recruiting, setup units and the "no units left"
    placement can't use it.
  - Draugr Jötunn: a player with 2 or more resources must pay (choosing
    which 2); only a player who can't pay is attacked.
  - Eldthurs and Draugr Jötunn act again when they can't move (like the core
    Draugr); Hvedrung doesn't: it only calls a creature when it appears or
    actually moves. Creatures appearing at setup don't act, Hvedrung
    included.
  - The Wyvern driven back to its Den gives no fame (it isn't defeated); it
    gives its 6 fame only when beaten in its Den. A player left with no
    figures after removing the unit before the fight loses it. The Wyvern
    does nothing when it appears (its Den was just explored, so it's
    empty).
  - The Great Lake counts units and warchiefs, not Kaija. The Poisonous
    Swamp removes a unit, or the warchief if there is none (not Kaija). Both
    act on every territory around the tile, however many of its sides it
    touches.
  - The Wyvern's Den gives exactly 2 fame at the Harvest (instead of the 1
    a closed territory of one tile would give), and like other fame from the
    map not with a Wolf creature in it; Ruins' fame likewise.
  - A Spectral Warrior's buildings: no resources from Food Silos,
    Woodcutter's Lodges and Carved Stones, no fame from Altars of Kings, no
    extra card from Forges, no Training Camp units, no Fortress or Defense
    Tower in combat. They still count as buildings (Builder, large building
    victory, creature priorities).
  - The Ancestral Graveyard's own territory is the one with the graves (the
    tile's lair is on the other side of the Rough border). A Spectral Warrior
    may go on a lair with a creature on it.

- **Building spaces**: a large space takes only large buildings, and a small
  building goes on a small or Carved Stone space (`MapExpansion.buildOptions`
  and `buildBlock` in `nort/map.scala`). Small buildings were allowed on large
  spaces between 2026-10-04 and 2026-10-05, when a player pointed out that
  the rules don't allow it.
- **Kaija** (Bear): one figure. It may be one of the three setup figures
  (two units and Kaija), or be recruited instead of a unit. It moves like a
  unit, alone or with others, but not into a territory with enemy figures
  unless The Bear Awakens was played this year. It counts for control and
  for "1 food per figure" in combat, adds 2 combat points, and can be taken
  as a casualty (the player chooses; older games take it after all units). It doesn't count for winter, the 14-unit limit,
  Warlord or Training Camps. Removed Kaija goes back to the reserve.
- **Bear Clan card**: when Kaija is in the move, the territory it leaves
  gives its food and wood (tiles and buildings) before any fight.
- **Scorched Earth** (Snake): before resolving any Snake clan card, and
  again after the Snake Clan card's move, Snake may move the token to an
  enemy-held territory next to one it controls. Snake gets +1 combat point
  fighting there. At harvest, if another player controls that territory,
  Snake may take one resource of a kind it produces; that player gets one
  fewer. In games with the hidden `ScorchedAfterEvents` every new game gets,
  "produces" is what the territory gives at that harvest, after the Events
  (Infestation's 1 food less, a skipped or doubled harvest): in Saga and Clan
  (2026-11-10) Snake took 1 food from a territory Infestation had left with
  none, Horse went to -1 food, and its next fight stopped the game.
  `ScorchedAfterEventsAction(X)` switches a running game and puts any
  resource below 0 back to 0.
- **Hunters, Woodcutters, Loremasters**: icons on tiles and buildings count;
  if the reserve is too small, units are placed one at a time by choice.
  Like every Recruit (and Call to War), each territory's recruit may bring the warchief or a
  companion (Kaija, Brok, a lynx) instead of a unit, and "Done" stops once something is placed
  (hidden `CardRecruitsCompanions`, every new game since 2026-12-12; older games placed only units).
- **Raiding Party**: any enemy unit on the map; the resource comes from
  what the territory produces (tiles and buildings).
- **Future Sight**: takes an Achievement only in the last year, when they
  are the cards on offer; before it, only a revealed Development card
  (`FutureSightLastYear`, given to every new game; older games could take
  a face-up Achievement before the last year, and replay that way).
  An Achievement it takes (or Mimirsbrunn's) is kept aside, face down, and
  scored at the end, not put on top of the draw pile, where a Replace,
  Remove or draw effect would bring it into the hand in place of a card
  (`AchievementsAside`, every new game since 2026-10-28; `takeCard` in `effects.scala`, `FactionState.aside`;
  a running older game can be switched over with `AchievementsAsideAction(X)`).
- **Hidden Ways**: to any open territory, also an enemy one (then a fight). Units it brings in with a creature may attack the creature, as after a Move card (hidden `HiddenWaysCreatures`, every new game since 2026-12-08; older games offered no creature fight).
- **Bribery**: to any adjacent territory (Rough borders ignored) holding at
  most one other player; the moved units attack whoever is there.
- **Teamwork**: two of Recruit 1, Move 1, Explore, Build, like Feast.
- **Enemy Secrets, Stolen Lore, Legendary Heroes** can't copy each other or
  Defensive Strategy.
- **Stolen Lore** can be played at any time, even when the Scorched Earth
  token is in the Snake's own territory or no opponent has a card to copy:
  the Snake may move the token first, and with nothing to copy it does
  nothing.
- **Defensive Strategy**: every time a player plays a card, opponents holding
  it are asked in turn order (so a prompt shows who holds it). The cancelled
  card goes to the discard pile and the player goes on with their turn.
- **Glory of the Clan**: the card says "before or after this Build action",
  so the player picks. By default the territory's resources are collected
  after building (so a new Food Silo etc. counts); before building, the
  player may instead pick "Collect in <territory>, then build there", and the
  Build then goes only in that territory (the card's "this territory"), with
  nothing collected after (2026-12-07). It is offered for each controlled
  territory with something to collect and a free space some building fits,
  wood aside. In games with the hidden `GloryCollectFirst` (every new game)
  it is offered even when nothing can be built yet, as the collected wood may
  pay for the building; older games offer it only beside the build spaces.
- **Intimidate**: the pushed unit goes to any adjacent territory that is
  neutral or the defender's and not in a fight; if no defender is left, the
  attacker wins the combat without rolling (the FAQ: Intimidate is step 1 of
  the combat, so a combat took place), with Wolf's food, Stag's fame and a
  Conquest win (reported, 2026-10-11).
- **Amenities**: small buildings never take a space; they are drawn next to
  the territory number.
- **Industrious Villagers**: a Carved Stone can only replace a building on a
  Carved Stone space.
- **Annexation**: the player chooses Explore first or Move first; exploring
  is optional.
- **Boar Clan**: "explores without closing any territory" is read literally:
  closing anyone's territory (or a neutral one) costs the lore.
- **Teams**, where the summary above says nothing:
  - Each player picks its team on the setup screen; the turn order is the
    seating order (the old fixed variants: seats 1 and 3, or 1, 3 and 5,
    against the others; in 2v2v2 seats 1 and 4, 2 and 5, 3 and 6).
  - Teammates are never enemies: no fights, and cards and powers that target
    enemies, opponents or enemy territories (Plunder, Capture, Raiding Party,
    Bribery, Call to War, Spy, Ancestral Curse, Rapacious Exploitation, Enemy
    Secrets, Stolen Lore, Defensive Strategy, Scorched Earth) skip teammates.
    Hidden Ways can't go to a teammate's territory; Bribery can't move units
    into their own teammate's territory. Retreats can't go there either.
  - Moving through: units entering a teammate's territory must leave it with
    the same Move action, so they may only enter if their remaining moves
    can take them out (Rough borders count double); all the figures passing
    through move on together, and the Move can't end while any are there.
    Kaija may pass through a teammate's territory.
  - Tiles still can't join two players' territories, teammates included.
  - The 1:1 trade is a swap: give one resource, take one of another kind
    from the teammate, any number of times during your trade step.
  - Fame victory: the team with the highest total fame wins (both players).
    Ties: the teams' total territories, then units, then buildings.
  - Three closed territories with large buildings: a team wins when one of
    its players has them. If several teams do, the teams' total fame, then
    territories, units and buildings decide.
- **Creatures**, where the rulebook says nothing:
  - Kaija counts as a unit for the Draugr (units go first) and as 2 combat
    points; a Fallen Valkyrie in a territory makes a tile placement illegal
    if it would join it with units.
  - Setup units don't go in a Fallen Valkyrie's territory unless the tile has
    no other empty territory.
  - A Fallen Valkyrie must be fought by the units that share its territory at
    the end of any Move action; they can't move out before.
  - Two creatures in a territory both block nobody, but nobody may enter a
    territory with two Fallen Valkyries.
  - A player's own die: the point-or-casualty face is always taken as the
    point (a casualty does nothing to a creature). Axe Throwers adds 1 point,
    Shieldbearers cancel 1 casualty, Defense Towers do nothing (they only
    add casualties), Fortresses add 2 to a defender, Scorched Earth adds 1.
  - Wolf Clan collects 1 food for beating a creature as the attacker; Stag
    Clan gains 1 fame only for beating a Fallen Valkyrie (it takes the
    territory).
  - Recruiting into a neutral territory (no units on the map, some cards)
    can't use a Brown Bear's or Fallen Valkyrie's territory; Hidden Ways,
    Bribery, Intimidate and retreats can't go into a Fallen Valkyrie's.
  - The Wolf's harvest rule also applies to collecting "as at harvest"
    (Raven Clan closing, Glory of the Clan).
  - With the second chance tile, a lair creature acts as from an Explore.
- **Warchiefs**, where the rulebook says nothing or the game simplifies
  (confirmed on 2026-10-03):
  - Casualties in a fight (against a clan or a creature) are chosen by their
    player, as the rulebook says: any mix of units, the warchief, Kaija (or
    Brundr and Kaelinn, or Brok) and Jötunn Blainn, asked only when there is
    more than one way (`CasualtyPickAction`; asked for on
    2026-10-11). Games started before 2026-10-11 (without the hidden
    `ChooseCasualties` option) take units first, then the warchief, Blainn
    and Kaija, as the owner had confirmed on 2026-10-03. The Automa still
    loses units before Leaders. Casualties from cards and creatures outside a
    fight (the Draugr, ...) still take units first.
  - The warchief counts as a unit for winter, control, Warlord and ties, but
    not for the 14-unit supply (it's its own miniature) or Training Camps.
  - At setup a Bear player may place one unit, Kaija and Borgild together.
  - A retreat may split the figures: everyone, the units only, one unit,
    Kaija alone or the warchief alone go to each destination picked.
  - The Draugr removes units before the warchief.
  - Powers also work in fights against creatures. Brand brings a unit from
    an adjacent territory held only by Stag.
  - Liv's reroll is offered after seeing the roll; the point-or-casualty
    choice comes after the reroll decision.
- **Warchief upgrade cards**:
  - The card bonuses also apply in fights against creatures started by the
    Move (Borgild's cancelled casualty, Liv's Cunning, Svarn's Menders).
    Confirmed by the owner on 2026-10-03.
  - Svarn's Menders brings back every casualty, the warchief, the
    companion (Kaija, Brundr and Kaelinn, Brok) and Jötunn Blainn included,
    but only casualties, not figures lost for having nowhere to retreat
    (the ruling of 2026-10-12; the hidden `MendFigures` option that
    every new game gets; older games bring back units only).
  - Not confirmed yet:
    - Halvard's Craft: a "new" territory is one with none of the areas the
      player controlled before the Move; the free building follows the usual
      build rules (space, one of each type, no Brown Bear).
    - Signy's Celerity: units in an enemy territory with the token may move
      on; a fight happens only if some stay.
- **Wastelands**, where the rulebook says nothing or the game simplifies:
  - Central tiles impassable in the middle (Relic, Great Lake, Volcano) have
    no middle territory, like the Wilderness Great Lake; the Kobold Camp,
    Jötnar Camp and Naströnd likewise. The printed wood on Naströnd and the
    apples on the Great Lake are reminders of their effects, not resources.
  - Five players with a regular central tile: the five-player tile's middle
    territory joins the central tile's east territory across the side as
    usual, and that territory is joined to the middle territory (the border
    between them ignored). With an impassable central tile the five-player
    tile's middle just joins the east shore.
  - The Wyvern's Den and the Gate of Helheim can only be chosen, or drawn,
    with the Creatures module. The central Den's middle still gives the usual
    fame of a closed territory; the 2 fame once the Wyvern is gone come on
    top. A Wyvern beaten away from its Den goes back to it, as in Wilderness.
  - Hrimgandr is in the game even without the Creatures module (it only
    defends, so only its fights are needed).
  - The central tile can be picked in any game, without the rest of
    Wastelands (owner's request, 2026-10-05): its effects apply, but the
    Environment tiles and the Wastelands creatures stay out unless the
    module is on. "Random" can draw from the nine Wastelands tiles only, or
    from those, the standard tile and the Wilderness Great Lake. The
    Wilderness Great Lake can be the central tile too (owner's request): it
    works as the Wastelands one (the five-player tile with impassable
    borders) but keeps its own food rule (units and warchiefs, not Kaija),
    and it is then left out of the Environment tiles.
  - Wilderness together with Wastelands: 12 Environment tiles are drawn at
    random from both sets (the Wilderness Den still goes below the first
    tiles, as in Wilderness).
  - Jötunn Blainn moves with his clan's figures: he goes along with the last
    group of figures leaving his territory, and is a casualty after units and
    the warchief, before Kaija. Card effects on units don't target him.
  - The Volcano erupts every year, the first one included; its die removes
    units only (not the warchief, Kaija or Blainn), chosen by the target.
  - Myrkalf: the 1 wood is paid automatically when the owner has it.
  - Gate of Helheim: the skull/axe face counts as a skull; the two cards are
    drawn without reshuffling the discard pile (fewer if the deck is short).
  - Mimirsbrunn: the card goes on top of the draw pile and counts as the
    player's Development or Achievement card for the year (`foresaw`).
  - Kobold exchanges and the Kobold Camp happen right after the Harvest's
    collection, then Blainn's recruitment, then the usual trades.
  - Vedrfolnir's tile is placed like a second-chance tile next to an open
    territory; a tile that fits nowhere goes to the bottom of the pile.

## Fan content: Tower PC version (done 2026-10-22)

Fan-made, posted in the Discord's #northgard-fanmade-content
("Tower PC version", 2026-10-22): Defense Towers as in the video game.
The post has four lines; where it is short:

- "If the territory is captured or abandoned, they are destroyed": a tower
  belongs to the clan that held its territory when it was built (or first
  held it after). Once that clan has no figure left there (lost a fight, moved
  everyone out, Winter, Draugr, card effects) the tower goes back to the
  supply. Checked before and after every action (`TowersExpansion.sweep`).
- "They cost 2 wood": discounts still apply (a card's -1 makes it 1) and
  free builds (Quality of Life, Halvard's Craft) stay free.
- "They kill a unit before the fight, not after": at the start of each
  fight (after Intimidate, before Signy, Brand, the Ox's tokens and food),
  each tower kills 1 attacking unit; the attacker picks the figure
  (ChooseCasualties). It adds no casualty after the die. Conqueror ignores
  it; Shieldbearers (and Borgild) cancel it, and then no die casualty. With
  no attacking figure left the defender wins without a roll (a fight for the
  Events and Alternative victory counts).
- "They add 1 axe to a monster fight": 1 combat point per tower in the
  territory, attacking or defending.
- "Can trigger fight with it upon monster entering a tile (before its
  ability)": when a creature appears (not at setup) or moves into a territory
  held by one clan with a tower there, that clan may fight it first, as the
  attacker (no card bonus, food as usual, ties to the creature). Won, the
  creature is defeated as usual and doesn't act; lost (or skipped), its
  ability then happens. The Automa isn't asked.

## Fan content: Lower skill floor Dragon variant (2026-10-24)

Robotos's variant of the Dragon Clan (Discord, northgard-fanmade-content, thread "Lower skill floor
Dragon variant", 2026-10-21; screenshots on 2026-10-24). Option `ModuleOption(DragonVariant)`,
under "Fan content", also in Adset. Its aim, in the post: Dragon pumps fewer resources out of thin air,
every Dragon card burns thralls, and Dragon never kills its own units, so it is easier to pilot.

| | Variant | Replaces |
|---|---|---|
| Power | Sacrificial Pyre as before (2 spots, 1 Dragon unit at the start, enemy casualties after each combat). At the start of the Harvest, may put 1 unit from the reserve on an empty spot (`PyreReserveAction`) | The sacrifice to harvest and the extra food or wood |
| ⚡ Dragon Clan | Recruit 1. With the Pyre full, may empty it to collect 1 food | Dragon Clan |
| ⚡ Enthrall | With the Pyre full, empty it to gain 2 fame. Then put an enemy unit from a territory adjacent to yours on the Pyre (`EnthrallAction`) | Capture for Sacrifice, Enslavement |
| Reluctant Workforce | Draw 2. With the Pyre full, may empty it to draw a 3rd card | Reluctant Workforce, Reluctant Forces |

Readings (`CardVersions.dragonVariant` in `editions.scala`, the rules in `newblood.scala`; card pictures by
`tools/card-text.py`, the board by `tools/board-text.py dragon-variant`):

- "Same rules as original" with "you don't kill yourself" and "fewer resources out of thin air": Dragon
  harvests every year without a sacrifice, and gets no extra food or wood after it.
- "Empty it": every unit on the Pyre goes back to its owner's reserve (as a sacrifice does).
- The post doesn't say which cards are Flash: Dragon Clan says so; Enthrall takes Capture for Sacrifice's
  (Flash) place, Reluctant Workforce the other's (not Flash). The warchief card (Tenacious Grudge, or the
  printed Surtr's Wrath) and Surtr's power don't change.
- Enthrall's emptying is not a choice ("empty it"); its enemy unit must be taken when there is one.
- 2 fame on Enthrall is as written, though Robotos thinks it is probably too much.

## Fan content: Rough border Bear (2026-10-31)

Robotos's "Special Unit Hater's Bear - Rough Border's Edition" (Discord, northgard-fanmade-content, 2026-10-22; a
screen recording of the thread on 2026-10-31). Picked as its own clan, "Bear Clan (variant)", in the clan picker's "Fan-made
clans" section with the Lion Kingdom and the lower skill floor Dragon; its option `ModuleOption(BearBorder)` is hidden, not in
Adset. The aim, in the thread: a Bear without a special unit, playing around Rough borders and defending; Kaija is "a mobile
Rough border token" that "occupies borders, not territories".

| | Variant | Replaces |
|---|---|---|
| Power | Kaija is a token on a border. Before resolving a Bear clan card (the Bear Clan card or an upgrade), Bear may place it on a regular border between a territory it controls and an adjacent territory (`KaijaPlaceAction`). Every clan treats that border as Rough, and may discard any 1 resource to cross it as a regular border for one Move action (`KaijaTollAction`) | Kaija the unit (2 combat points, no entering enemy territories, no Winter food) |
| ⚡ Bear Clan | Move 1. After placing Kaija on a new border, may collect 1 food or wood from the territories it connects (`KaijaCollectAction`) | Kaija collects the food and wood of the territory it leaves |
| ⚡ The Bear Awakens | Recruit 2. For the rest of the year, Bear crosses Kaija's border as a regular border | Kaija may enter enemy territories |
| Protector of the Land | Draw 1 card for each of your territories with a Rough border (Kaija's counts too), at most 3 | Closed territories of 3 or more tiles |

Readings (`CardVersions.bearBorder` in `editions.scala`, the rules in `bear-border.scala`, the borders in `Game.links`; card
pictures by `tools/card-text.py`, the board by `tools/board-text.py bear-border`):

- Kaija's border is Rough for Bear too: Robotos said so later in the thread ("I think it's better if it is a rough border to
  bear as well"), so only The Bear Awakens or a discarded resource lets Bear cross it as a regular one.
- Kaija is never placed at setup and never recruited ("you put it to play by playing your starting clan card"); it isn't a
  figure, so it never fights, counts for control or costs food in Winter.
- One Kaija: placing it again moves it. It stays where it is when Bear loses the territory.
- Rough means a Move costs 2 to cross it, retreats can't cross it (unless they may cross Rough borders, as Wolf's), and the
  moves that ignore Rough borders (Stag Clan, second edition) ignore it too.
- The discard is offered in the Move's menu only when it opens a move the clan couldn't make otherwise; it lasts until the end
  of that Move action (not its combats).
- "Up to 3 cards for each of your territories with a rough border" is read as 1 card per territory, at most 3, as the second
  edition's Protector of the Land.
- Borgild and Borgild's Shield don't change; the Shield's swap with Kaija does nothing, as Kaija is no figure.

## Fan content: Aggressive creatures (2026-10-24)

Marzaus's "Fan creatures", a fun mode (Discord, northgard-fanmade-content, 2026-10-23; a screenshot
on 2026-10-24): "Creatures have no abilities but they are all aggressive ... if they come to you, they attack,
every type of creature can't share territory with them." Option `ModuleOption(AggressiveCreatures)`, under
"Fan content", needs the Creatures module, also in Adset.

"Aggressive" is what the Fallen Valkyrie already does (`game.aggressive`, `game.hostileIn`):

- A creature that appears (Explore, More Creatures) or moves into a territory
  with one clan's figures attacks it (`AggressiveCreaturesExpansion`, the Valkyrie's `CreatureEffectAction`).
  A clan losing to it retreats.
- Units that end a Move in a creature's territory must fight it, one creature a territory; a territory with
  two creatures can't be entered. Nobody recruits there, moves out of it before fighting, or is placed there at
  setup. A tile can't join a clan's units and a creature into one territory (`joins`).
- Stag gains 1 fame for beating any creature as the attacker (it conquers the territory), as with the Valkyrie.
- The Robotos bot's clans are still ignored by creatures.

Abilities that are off (`game.noAbilities`): Brown Bear's lock, Wolf's and Kobold's harvest losses (and the
Kobold exchange), Draugr's and Valdemar's kills and Valdemar's +1 to other creatures, Draugr Jötunn's
payment, Eldthurs's building, Hvedrung's draw, Spectral Warrior's buildings, Myrkalf's double move and payment
(it moves once), Rock Golem's skulls, Giant Boar's skull and 2 more fame, and the Wyvern's reach, its unit
before the fight and its return to the Den. Readings:

- Creatures keep their movement priorities, combat value and fame; that is not an ability.
- Hrimgandr still never moves and stays on its Lair (it is the tile's guardian), but no longer raises Winter
  costs. The Wyvern, Spectral Warriors and Hrimgandr still leave the game when defeated (they aren't in the
  creature deck), and the Wyvern's Den and Hrimgandr's Lair tiles still work.
- Defense Towers (Tower PC version) still get their challenge before the creature attacks.


## Fan content: Alternative fame gains (2026-11-01)

Marzaus's "Alternative fame gains" (Discord, northgard-fanmade-content, 2026-10-22; a screenshot on
2026-11-01). Option `ModuleOption(FameGainsModule)`, under "Fan content", also in Adset; rules in
`fame-gains.scala`. The post:

- Reach 120 Fame and control Altar of Fame to win the game immediately (replaces all victory conditions)
- Altar of Kings gives 3 extra fame when built instantly (5 in total)
- Killing enemy player unit gives 1 fame (warchiefs give 5)
- Winning fights against player gives 1 fame
- Building gives fame (small = 1, big = 2)
- Purchasing upgrade gives 5 fame
- Development cards give fame instantly
- Achievement Card can be resolved during players turn at any point (once only, not an action), gain Fame based
  on the card (pick 2 random Ach. card and keep 1 hidden at the game setup)

Readings (the owner may change them):

- "Altar of Fame" is the Altar of Kings, the board game's only altar. A clan wins as soon as its fame tokens
  (`f.fame`) reach 120 while it controls a territory with an Altar of Kings, checked after every action
  (`Game.loggedPerform`, `FameWinAction`); with teams, its team wins. Several at once: the most fame, then the
  usual tie-breaks.
- "Replaces all victory conditions": three closed territories with large buildings no longer win, and the option
  needs the standard or "Fame victory only" conditions (not Alternative victory). It is the only way to win
  (2026-11-02): nobody at 120 with an Altar after the last year, the game goes on, year after year, until a
  clan wins (`GameEndAction` in `fame-gains.scala`). The extra years reveal no cards once the Development decks
  are used up. Bot games stop after `NORT_FAME_YEARS` (4) extra years and are scored as usual.
- The Altar of Kings still gives its 3 fame each harvest; built, it gives 2 like any large building plus 3 (5).
- Building: every building a clan places, through a Build card or for free (Quality of Life, Cooking Mastery,
  Raid cards, Sacred Stones, free Military paths buildings); Mines count as small buildings. Replacing a
  building (Industrious Villagers, Craftsmen) gives nothing.
- The Altar of Kings must be in a closed territory (2026-11-06: "the altar must be in closed territory"), in games
  with the hidden `FameAltarClosed` every new game gets; older games win with an Altar anywhere.
- Units, Militia and a warchief that the loser of a fight against a clan loses for having nowhere to retreat count as killed
  by the winner: 1 fame each, 5 for the warchief (2026-11-06: "losing units = killing"), in games with the hidden
  `FameRetreatKills` every new game gets (`noRetreat`, `game.retreatWinner`); older games gave nothing for them.
- Kills and wins count only in fights against a clan, not against creatures nor removals by cards outside a
  fight. Kaija and the other companions aren't units; Militia and bodyguards (Military paths) are. Kills before
  the fight (Defense Towers with the Tower PC version, Guardian, Leadership) count, and a win without a roll
  (Intimidate, towers or Leadership killing the last enemy) counts. The Automa gains no fame from these rules.
- Upgrade: the clan upgrade action (lore, or the Lion's Faith), 5 fame.
- A Development card gives its fame when taken (picked after passing, Future Sight, Mimirsbrunn) and none at
  the end of the game, so removing it later loses nothing.
- Achievements: at setup, once the map and the starting units are placed, before the first year, each
  clan in turn order draws 2 at random, keeps 1 face down (`game.fameKept`) and shuffles the other back. Once, at any choice
  of its own turn (the six turn choices, or after a card), it may resolve it for the fame the card gives then
  (counted as at the end of the game, `cardFame`); it is offered dimmed while it would give nothing. An
  Achievement never resolved gives nothing. As they are all dealt at setup, the last year reveals no
  Achievement cards, and passing then takes no card.

## Fan content: PC version (2026-11-11)

A mode the owner designed after the Northgard video game (option `ModuleOption(PCVersion)`, under Fan content; `pc.scala`). The
design and the questions still open are in the Claude Doc "Northgard PC version mode: design proposal". Picking it turns on
Creatures, Warchiefs, Sea, Events (since 2026-11-11), Tower PC version, Warchiefs PC version, Minerals, Military paths, Aggressive creatures (no clan
shares a territory with a creature; 2026-11-11) and the Wilderness, Wastelands and Uncharted Horizons map tiles; turning any of them off turns it off. Not against the Automa, and not in Adset.

- **Map**: built at setup (`buildMap`), the same on every client (a recorded shuffle and a sequence seeded from it). The
  central tile is always a special one (with "Standard" or nothing picked, any of the nine Wastelands centrals or the Great
  Lake). Each clan gets a Beach with a Port at the map's edge, spread around it (`layout`: 2 clans on a 3x5 map, 3 on 5x5, 4 on
  a 7x7 diamond, 5 and 6 on a 9x5 map).
  The homes are balanced (2026-11-11): every clan's home is copies of the same three tiles, turned to fit, picked once
  among those that can: beside the Port on one side (the same side for every clan) a tile whose area by the wing gives only 1
  wood, on the other side one giving only 1 lore, so the wings make two small territories of two tiles each, and inland of the
  Port a tile whose area by the Port gives only 1 food; the beside tiles' areas by the Port give nothing, so the Port territory
  is the Port and those three areas and gives 1 food. After 20 tries the amounts may be larger, after 40 any food will do,
  after 60 anything. Every other space gets a random tile in a legal turn, from the map tiles with every Environment tile.
  The map is tried again (up to 60 times, or 120 with no good try) until the homes are their own territories and 3 (2 clans)
  or 2 territories apart, one fewer after every 10 tries.
  Since 2026-11-11 (hidden `PCVersionUpdate`, every new game; older PC games keep their maps): the two-player map is an
  oval (its three middle rows 5 tiles wide); every home has a Mine territory just outside it: the inland tile has a lair in an
  area of its own on a side across the Port's line, and the tile beyond it an area of its own with a small building space
  there, so lair and space make one territory (a copy of the same fourth tile for every clan); and with 2, 4 and 6 clans the
  map is mirrored (`turnsOf`): each tile is also placed at the cells the layout's half or quarter turns take it to, turned
  the same way, so every clan sees the same map around its home (for the first 40 tries; then it may give up the mirror).
  A tile side with no tile beyond it is coast: it counts as closed (`Board.coast`). The Wyvern's Den isn't used yet.
- **Setup**: each clan gets 4 units in its Port territory and 1 in each of the two beside it (2026-11-11), with no
  choice; Kaija, a lynx, Brok or the Automa's second Leader takes the place of one of the Port's units, and Robotos gets 2
  more there. Creatures from the creature deck go on the territories between the homes (on a shortest way from
  one home to another), lairs first, nearest the centre first, while the deck lasts.
- **Town Hall** (`game.halls`, drawn on the Port tile's meadow left of the rocks, clear of the Port itself (2026-11-11), the Development card Town Hall's thatched hall and, once upgraded, the
  video game's slate-roofed one, by `tools/town-hall.py`; `TownHallInfo` when tapped): not a building of `game.buildings`, so no card
  can build, replace or destroy it. A Build's build can upgrade it for 1 Stone and 1 wood (`HallUpgradeAction`), once. It
  doesn't count as a large building yet (question 7 in the doc).
- **Fog of war**: a clan sees the territories it or a teammate has had figures in or scouted (`game.scouted`, kept by
  `PCExpansion.sweep`). The map draws the rest black for the player asked or waiting on that screen; spectators, and
  everyone once the game is over, see it all; in pass and play the whole map is black between turns. Units move only into
  territories their clan sees. The log is not hidden.
- **Scouting**: each Explore of a card scouts one territory bordering one the clan controls (`ScoutAction`), or with a
  Defense Tower in its Port territory any coastal one (a side on the map's edge, or a Port); enemy territories need the
  upgraded Town Hall. A scout gives what an Explore gives (2026-11-11: "You still get fame and all the other bonuses
  when exploring"): the scouted territory counts as the territory the Explore closed, though the clan doesn't hold it: fame
  for its tiles, Stag's 1 more, Raven collects it, Horse's wood, Rat's unit (only if nobody, creature or clan, is there), Ox's
  token on its tile, Lay of the Land collects it, the Events (New Horizons, the exploration count); Boar's lore too, as
  nothing else on the map closes.
- **Creatures**: only Wolves and Draugr move, Myrkalfar from year 3; every other creature acts where it is. At the start of
  each Creature phase, a Wolf placed at setup that was killed comes back to where it was placed if nobody is there.
- **Out of the game**: after Winter, a clan without its Town Hall territory is out (`game.out`): its figures and the
  buildings in its territories leave the map, its cards, resources and fame are gone, and it passes every turn. If that
  would leave nobody, nobody is out. With **Domination victory** (`DominationVictory`, under Fan victories, only with the PC
  version; 2026-11-12) the last clan or team left wins at once (`LastStandingAction`); the other victory conditions
  still apply. Without it the last one left plays on, and the game ends as the victory conditions say. That choice is in
  games with the hidden `PCDominationChoice` every new game gets; older PC games always had the last one standing win
  (`PCExpansion.dominationWins`). `NORT_DOMINATION=2` with `NORT_PC=1` in the headless host always picks it.
- **Domination victory only** (`DominationOnly`, a Victory conditions choice offered with the PC version from 2026-11-11 to
  2026-11-12, now retired: hidden, still logged, so Winter for Clan keeps it): the last clan or team holding its Town Hall is
  the only winner; fame and the three closed territories with large buildings don't win, and after the last year the game
  goes on year after year until one is left (the bot games stop after `NORT_FAME_YEARS` more years and score as usual;
  `NORT_DOMINATION=1` with `NORT_PC=1` in the headless host).
- **Mines** (`PCVersionUpdate`): a Mine gives 1 Stone at the harvest (an upgraded one 2), with no die roll, while the
  supply has Stone (2026-11-11: upgrades matter so much here).
  Since 2026-11-13 (hidden `PCMineChoice`, every new game): each clan with Mines picks at the harvest that Stone with
  no roll, or the Minerals module's roll of the combat die, which may give Iron or Gem (`MineStoneAction`, `MineRollAction`
  in `nort/pc.scala`); with no Stone left it rolls. Older games always take the Stone; `PCMineChoiceAction(X)` switches a
  running game.
- **Rangers** (Raven, Clan Fame upgrades; hidden `PCRangersScout`, every new game since 2026-11-13): after a scout, once a
  year, Raven may scout once more, any territory on the map it doesn't see (an enemy's still needs the upgraded Town Hall;
  `PCExpansion.rangers`, `scoutableAnywhere`). Before it Rangers was never offered in the PC version (gg's Raven in Longship
  versus Clan, 2026-11-13), as the whole map is built and the PC scout comes before it; `PCRangersScoutAction(X)` switches a
  running game.
- **More creatures** (`PCVersionUpdate`): with 3 clans or more the Wilderness and Wastelands creatures are in the creature
  deck too (`PCExpansion.moreCreatures`, in `Wild.creaturesOn` and `Waste.creaturesOn`), so more territories between the
  homes get one; with 5 or 6 clans the 23 creatures still don't fill every one.

- **Marzaus's playtest (2026-11-14)**, each a hidden option every new game gets, with a `<Option>Action(X)` switch for a
  running game: figures never enter a territory their clan doesn't see, by any move, retreat (no retreat into the fog), the
  Lynx's moves or Hidden Ways (`PCSeenOnly`, `PCExpansion.mayEnter`; a clan retreated into a territory it hadn't scouted and so
  scouted it); each Mine gives its Stone or is rolled for (`PCMinePerMine`, `MineSplitAction`); a Build upgrades one building
  at most, the Town Hall's upgrade included (`PCOneUpgrade`, `game.stoneUsed`); a Port gives its defender 3 combat points, not 1,
  against a clan that attacked it by sea, Port to Port (`PCNavalPort`, `game.navalFights`); a clan fighting in its Town Hall's
  territory ignores 1 casualty rolled on the die against it, by a clan or a creature, like the video game's Healer's Hut
  (`PCHallShield`, `PCExpansion.hallShield`); in years 1 and 2 creatures don't move into a Town Hall's territory or attack there
  (`PCHallSafe`); 22 units, and Winter costs 5 food 3 wood for 16 to 18 units, 6 food 4 wood for 19 or more (`PCArmyCap`,
  Marzaus's "Army cap"); a Defense Tower gives 2 combat points against creatures (`PCTowerPoints`); a scout gives 1 fame, not
  1 a tile (`PCScoutFame`; the clan powers still apply, Stag's 1 more too). The Scorched Earth token (the Snake Clan card, Under Pressure)
  goes only to a territory Snake sees, and Under Pressure may also move it to a neutral territory (no clan there, creatures
  allowed), collecting what that territory gives as anywhere else (`PCScorchedSeen`, `PCExpansion.mayScorch`; 2026-11-15:
  in Winter for Clan it moved into the fog). A neutral territory has no owner, so the token takes nothing there at the Harvest.
  The Jötnar Camp is on the map from the start, so Jötunn Blainn waits there from the start too, and a clan controlling a
  territory next to the camp may recruit him for 1 food at each Harvest, as in the Wastelands rules (`PCJotnarCamp`,
  `PCExpansion.jotnarCamp`; 2026-11-20: the camp was set only when its tile was explored, so in PC games he never came).

## Fan content: Clan Fame upgrades (2026-11-12)

Marzaus's "Clan Fame upgrades (PC)" (Discord, northgard-fanmade-content, posted 2026-10-22; asked for on 2026-11-11):
option `ModuleOption(FameUpgradesModule)` under Fan content, also turned on by the PC version mode. Code in `fame-upgrades.scala`
(`FameUpgrade.all` lists the abilities, `FameUpgradesExpansion.sweep` unlocks them after every action). Only the seven core clans
had upgrades at first ("rest of the clans soon"); the New Blood clans' came on 2026-12-06.

| Clan | Fame | Ability | As played here |
|---|---|---|---|
| Bear | 20 | Shield Mastery | 1 more combat point in every fight, against clans and creatures, attacking or defending |
| Bear | 50 | Hibernation | right after Winter, the food and wood of the Harvest again (as the Harvest would give them now) |
| Boar | 20 | Taming | creatures treat Boar as they treat the Robotos bot where it has figures (no Brown Bear lock or harvest loss; aggressive ones neither attack it nor must be fought; what one does when it appears or moves there doesn't touch Boar). Once a year on its turn, not an action, the warchief tames a creature in its territory (not Hrimgandr; no fame), one at a time: it goes with the warchief and adds its combat points to Boar's fights there, except when Boar attacks a clan; its card ability is left out. It goes to the creature discard pile when the warchief leaves the map or Boar loses Taming |
| Boar | 50 | Legacy | an Altar of Kings costs 1 wood less; each one Boar controls gives 1 more food, wood and lore at the Harvest |
| Goat | 20 | Shepherd | a sheep when unlocked and one at the start of each year after, one a year at most and no cap (2026-11-12), placed at Goat's next turn in a territory it controls. Sheep aren't units (no fighting, control or Winter cost); each gives 1 food at the Harvest; before each Move card's Move (a Feast's too) each sheep may move up to the card's value, through and into territories with no other clan; on its turn, not an action, Goat may kill one for 2 food; one is lost when another clan has figures in its territory and Goat none. Below 20 fame the sheep stay but do nothing |
| Goat | 50 | Feasting | a turn choice once a year: a card from hand goes among the played cards (as with Wait), and Goat harvests its food, wood and lore (no fame) |
| Raven | 20 | Rangers | once a year, after an Explore, one more Explore whose tile may go anywhere; every territory Raven closes gives it its resources (fame only for its own) |
| Raven | 50 | Wartime Economy | on its turn, not an action, as often as it likes: 1 resource (food, wood or lore; Marzaus's update, 2026-12-07, hidden `WartimeAnyResource`, every new game; 1 food before) for 1 unit in a territory it controls with a Training Camp; harvest trades 2 for 1 |
| Snake | 20 | Under Pressure | a turn choice once a year: a card from hand goes among the played cards, the Scorched Earth token moves to an enemy territory next to one of Snake's, and Snake collects what it gives |
| Snake | 50 | Guerilla Tactics | (Warchiefs) before a fight against a clan in Signy's territory, attacking or defending, 1 enemy unit is killed |
| Stag | 20 | Supplies | 5 food, 3 wood and 2 lore, the first time it is unlocked |
| Stag | 50 | Glory of the Clan | each Food Silo gives 1 more food at the Harvest; 1 combat point for every 2 units in a fight, at most 1 for every 20 fame |
| Stag | 100 | Valorous Leader | (Warchiefs) 1 more casualty in a fight against a clan where Brand is; Brand takes 1 more casualty to kill (`Game.chiefCost`) |
| Wolf | 20 | Spoils of War | winning a fight as the attacker: what the territory gives at the Harvest, fame included (closed territory, Altars of Kings) |
| Wolf | 50 | Field Rations | Winter costs Wolf at most 1 food (the wood is still owed) |
| Horse | 20 | Ancestral Influence | (Warchiefs; New Blood, below) on its turn, not an action, as often as it likes: Eitria or Brok removes a small building (not a Defense Tower) in a territory Horse controls where they are, and Horse takes back its cost in wood |
| Horse | 50 | Quality of Life | a building placed with a Build gives its effect at once: Food Silo 1 food, Woodcutter's Lodge 1 wood, Carved Stone 1 lore, Training Camp 1 unit there, Forge 1 card (drawn once the Build is done), Altar of Kings 3 fame; Fortress and Defense Tower nothing |
| Ox | 20 | Military Pressure | Winter costs 1 less for each Training Camp Ox controls; with no choice asked, it lowers first what Ox is short of (wood, then food), then food, then wood |
| Ox | 50 | Warcraft | 1 fame for each enemy figure killed in a fight against a clan (its units and warchief) or a creature defeated, 1 lore when one fight kills 2 or more; Torfin gets 1 combat point |
| Rat | 20 | Pain Suppressant | in a fight against a clan, Rat inflicts 1 more casualty for each casualty inflicted on it (as many as it can lose there); not against creatures, which ignore casualties |
| Rat | 50 | Overcrowding | every building in a territory Rat controls counts as two (`Game.counted`, like the Minerals' upgrade; an upgraded one counts four): harvest, Forge draws, Training Camps, Fortresses and Defense Towers in fights |
| Squirrel | 20 | Stockpiling | right after Winter, 1 more food for every 2 food and 1 more wood for every 2 wood Squirrel has |
| Squirrel | 50 | Kitchen Nightmare | after each Recruit's units, before its Training Camps: 1 food for 1 more unit where a Recruit could place it, as often as Squirrel likes |
| Kraken | 20 | Spectral Warriors | once a Move card, the first unit Kraken loses in a fight it started (against a clan or a creature) waits on the card; once the card's fights are over it comes back in a territory Kraken controls (lost if it controls none) |
| Kraken | 50 | Howl of the Sea Master | before each fight Kraken is in (against a clan or a creature, attacking or defending), it may move one of its High Tide tokens on the map into the fight's territory, enemy ground too; the token gives its usual 1 combat point |
| Lynx | 20 | Spoils of Plenty | 1 food at the Harvest for each small territory (1 or 2 tiles) Lynx controls whose tiles and buildings give no food |
| Lynx | 50 | Archery Mastery | in a fight, 1 combat point for each Lynx unit (not Brundr, Kaelinn or the warchief) in a territory next to it that isn't fighting |
| Eagle | 20 | Boneyard | (Marzaus named it "Shepherd", Goat's name, so here it goes by its token) after Eagle wins a fight (against a clan or a creature, attacking or defending) in a territory it still has figures in, it may put its one Boneyard token there (moving it from where it was); in the Boneyard's territory every casualty inflicted on Eagle in a fight is ignored, against clans and creatures. The token stays when the territory changes hands, and does nothing below 20 fame |
| Eagle | 50 | Foraging | at the Harvest, each territory with a creature lair Eagle controls gives 1 more fame, food and wood |
| Dragon | 20 | Capture | after a fight against a clan (step 6, casualties removed), when Dragon still has figures in the territory and units in its reserve, it picks: as many of its units from the reserve as enemy units lost there (as many as it has) are added to the territory, or the enemy units go on the Sacrificial Pyre as usual. Units added to a lost fight retreat with the rest |
| Dragon | 50 | Draconic Frenzy | in a fight against a clan, with exactly 1 Dragon unit there (its warchief and companions aside), Dragon inflicts 1 more casualty; not against creatures, which ignore casualties |

The New Blood clans' upgrades (Discord, 2026-12-06; Rat, Squirrel, Kraken and Lynx marked "untested ideas") are in games with the
hidden `FameUpgradesNewBlood`, which every new game gets; older games keep only the core clans' upgrades.
The prototype Eagle Clan's and the Dragon Clan's (Discord, 2026-12-13) are in games with the hidden `FameUpgradesEagleDragon`, which
every new game gets (`FameUpgradesEagleDragonAction(X)` switches a running game); the Lion Kingdom has none yet. Capture and Boneyard
are asked after the fight's reports (`FameAfterFightAction`).

Readings (open questions sent to the owner on 2026-11-12):
- A clan has an ability while its fame is at the amount or more: it loses it when its fame drops below, and gets it back with the
  fame (2026-11-12). Supplies is given only the first time.
- Fame is public in this mode (2026-11-12).
- No card fame at the end (2026-11-12): a Development card or an Achievement gives its fame when taken (an Achievement what
  it would score then), an Unrest card loses 5 fame when taken. The resources left still give 1 fame per 3 at the end.
- The abilities that need a warchief are unlocked only with the Warchiefs module.
- `NORT_FAMEUP=1` in the headless host always plays the module; `NORT_FAMEUP_DIV=n` divides the amounts, so bot games reach them;
  `NORT_CORECLANS=1` draws only the seven core clans.
