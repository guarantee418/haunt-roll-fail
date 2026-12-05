# Pincer: handoff

Pincer: A Gentleman's War (Julian Birke), meta `pincer`, URL `/play/pincer`, started on 2026-11-23 from
the rulebook's second draft and the Tabletop Simulator mod. It is a work in progress that the owner's team
playtests; `RULES.md` has the rules as played and the open questions.

## State

- Playable: 2 to 4 players, Local (hotseat), Quick Game and Play Online, with an Easy bot.
- Done: the board (149 hexes, terrain read off the mod's board image), setup, harvest with the two dice
  (and Founder's Oath), moves (roads, bridges, embarking and disembarking frigates), attacks, captures,
  injuries and revives, Counter-Actions, forts, annexation, building, recruiting, trade (and trading
  companies), war and peace, gifts and returning prisoners, the six Maneuver cards, the 14 Royal Seals
  with their bonuses and steals, surrender, and the 8-seal win.
- The player panels are laid out like Northgard's (2026-12-04, asked for): each number under its icon, a row of the Royal Seals held
  against the number that wins (tapping it lists the player's seals, each tappable, `("seals", f)` in `onClick`), cards in hand, trade
- A Trading Company the player holds replaces its resource's icon in the panel's grid with its seal (tappable), the stockpile in gold under the
  cards in hand. Each unit kind on a panel opens `unitInfo` (`("unit", f, k)`): counts, recruit and revive costs with the Leader, Lore and
  seal changes, where it can be recruited now, the road network explained (cavalry), movement and attack. The panels show a thin scrollbar
  (`fstatus`), the captured units grouped by owner and kind under the grid (2026-12-04).
  rate and War cards, a row of colonies and units, then a grid of the six resources (each Maneuver card counted with its resource, as it is one; 2026-12-04) and how many of them are Maneuver cards in hand, counted for the
  player looking at the screen (`viewers`) and "?" for the others (`ledger` in `factionStatus`, `ui.scala`). Display only.
- Tapping a player panel (not the seals or a card on it) opens the mod's Player Reference card (`card/reference.webp`, `"reference"` in
  `onClick` in `ui.scala`), and the Build menu is a button per building with its cost, grayed out when it can't be paid for or has no spot, which opens
  that building's spots with Back and Cancel (`BuildKindAction`, `buildMenu` and `buildChoices` in `game.scala`; 2026-12-04, asked
  for; before, the costs were listed above every spot, `BuildCostInfoAction`, now unused). Recruit works the same way (2026-12-04, asked
  for): a button per unit with its cost (a "wheat/fish" slot takes either), grayed out with none left in the supply, too few resources or
  nowhere to recruit, opening its spots with Back and Cancel (`RecruitKindAction`, `recruitMenu` and `recruitChoices`); before, every unit,
  spot and payment was one list. Soft steps only, so no game records change.
- 2026-12-04, asked for: the panels' top row also counts the forts ("(1 dmg)" for damaged ones) and ports; every choice naming a hex
  shows its resource after the code (`Hex.full`, used in the HexKey actions' options and the units' menus; the log keeps `Hex.elem`, as
  the log's hex hover reads the code's text); a complete road network is drawn as Northgard draws a territory, its hexes tinted 30% in
  the owner's color and a band under its roads and bridges (`networkLinks`: the links on a path between two of the player's own
  colonies, colonies split per link and dead ends pruned; checked against `networks` in bot games). Display only.
- Roads and bridges are picked on the map (2026-12-04, asked for): the Build menu's Road (or Bridge) list folds into "Tap a highlighted
  hex on the map, then the edge to build on" (both ends of every offered road are highlighted), and tapping a hex opens it close up over
  the map with each road from it drawn as a thick line on its edge (a bridge dashed, over the water); tapping a line builds it, anything
  else closes it (`roadZoom`, `roadChoices` in `ui.scala`, a canvas over the map pane). "Show the choices as a list" still lists them.
- The end screen is after Northgard's (2026-12-04, asked for): the winners' Royal Seals (and Leader), "carries the day! By royal charter,
  the Crown names them Governor-General of the New World", how they won (the seals, or every rival surrendered), how each seal was won
  (`sealHow`), and a table of every player's seals, colonies, ports, forts, roads, units, prisoners and cards, the winners' columns gold
  (`Victory` in `game.scala`; `GameOverWonAction` carries it). Display only.
- A frigate carrying a unit is offered "Done" partway through its move: its own passenger no longer counts as another unit in the hex
  (`canStop`; 2026-12-04, it had to use its whole move). Only adds a choice, so older games replay unchanged.
- A defender on a wheat field holding Retreat with no empty land hex in reach is told why it isn't offered (`RetreatInfoAction`, shown
  to the defender only; 2026-12-04, a musketeer whose only land neighbor held its attacker).
- On the main `/play` menu since 2026-11-24 (`HRF.menuMetas`, its card in `topMenu` in `hrf.scala`). No ranking.
- Tutorial (2026-11-27, asked for after Company of Heroes'): "Tutorial" on the Pincer menu (URL `/play/pincer/tutorial`, the core
  `tutorialMenu`) has nine lessons on the rules as this site plays them, from `RULES.md` (`Tutorial.lessons` in `tutorial.scala`, all
  the text in one place): how you win, the land and its resources, your turn, building and trading, units, war and combat, the
  Maneuver cards, the Royal Seals, and playing on this site; then a practice game as Red against the Green Easy bot (hidden
  `TutorialOption`, saved in the browser, kind `tutorial`). A "Tutorial tip" above the choices explains each kind of choice
  (`Tutorial.tip`, shown before the game's own notes by `preinfo` in `ui.scala`), "Hide tips" turns them off
  (`pincer.tutorial-tips-hidden`), and "Tutorial Lessons" under the action pane opens the lessons over the game. How to Play now says
  the rulebook is the authority and points to the Tutorial. When a rule changes in `game.scala` and `RULES.md`, change the lesson too.

- Leaders and Lore (2026-12-03, the owner's fan module, from the Claude Doc "Pincer Leaders and Lore: design proposal"): the setup toggle
  "Leaders and Lore" (`LeadersAndLoreOption` in `leaders.scala`, under Fan content, counted in ranked games): a three-pass snake draft of
  a Leader, a Lore and the starting colony (`SetupPlaceAction` when the option is on), 8 Leaders with a start and an ability and 8 Lore
  (`Leader`, `Lore`; the rules in `game.scala`, `RULES.md`). The cards are drawn by `tools/leaders-art.py` from public-domain pictures
  (`webp2/pincer/images/leader/`, `lore/`), shown on the player panels and opened full screen when tapped; the face-up rows show in the
  action pane during the draft. `PINCER_LNL=1` in `pincer.Host` plays with it and counts how often its choices came up, and
  `PINCER_RANDOM=0.25` mixes in random choices to reach every rule (30 games on 2026-12-03, no errors).

- The Embassy module (2026-12-04, the owner's fan module, from the Claude Doc "Pincer Embassy module: design proposal"): Leaders and Lore
  and The Court (`CourtOption`, `court.scala`: the card objects, the actions, and `CourtRules.perform`; the state and helpers are in
  `game.scala` under "THE EMBASSY MODULE", the hooks in `performInternal`). Every new game gets the hidden `EmbassyRework` (cons and perks,
  `leaders.scala`). Ambassadors are the `Ambassador` kind, not in `Kind.all`; hostages sit in `captured`. Art: `tools/court-art.py`
  (the Ambassador figures, the Cabinet Noir seal), `tools/court-cards.py` (the 20 court cards, `webp2/pincer/images/court/`, from
  public-domain pictures listed in it), and `tools/leaders-art.py` (the `-embassy` cards). The court pane (`courtStatus`
  in `ui.scala`, 2026-12-05), like Arcs' and Northgard's, shows the row's cards with the Ambassadors on each and every player's secured
  Charters (a vacant one dimmed); tapping a card opens it large. It sits above the choices on wide screens and in a strip under the log in
  the phone layout (`layout` in `ui.scala`). `PINCER_COURT=1` in `pincer.Host`
  plays with the Court and the rework and counts its choices. Open: annexation is played as an occupation; whether Julian means a
  permanent color swap is for later.

## Files

- `board.scala`: the hex grid (`Board`), terrain rows, neighbors, distances, `Hex` (named like `D4`:
  column letter, row number).
- `game.scala`: cards, pieces, seals, actions and the rules (`Game`).
- `ui.scala`: the map (pieces placed by hand in each hex, choices highlighted, taps on hexes and units),
  player panels, the Royal Seals overlay.
- `tutorial.scala`: the Tutorial (`TutorialOption`, `Tutorial`: the lessons, the practice game, the tips).
- `bot.scala`: the Easy bot (rules of thumb and chance).
- `host.scala`: headless bot games (`pincer.Host`) and `pincer.Dump` (prints one bot game's moves, to load a
  game in mid-play in the browser).
- `tools/pincer-art.py`: every image in `webp2/pincer/images/` from the mod (see its header): board, cards,
  seals, war cards, die faces, the pieces rendered from the mod's 3D meshes, road planks, hex overlays.

## Board data

The board image is 1376x1376; hex centers are `x = 85.5 + 119.5 * (col - (row odd ? 0.5 : 0))`,
`y = 69 + 104 * row`, fitted by a search for the most uniform hexes. The terrain of each hex was read
from the image's median color around the center and checked by eye on an overlay (two cut edge hexes,
A6 and L10, are mountains the colors missed).

## Testing

- JVM: a project with `common.sbt` (`%%%` to `%%`, no game directories) and `host.xsbt`'s exclusions,
  symlinking the engine's sources and `pincer/` (base.scala needs its `arcs` line removed, as that game
  isn't included). `SBT_OPTS="-Xmx6G -Xss4M" sbt "runMain pincer.Host"` (`PINCER_GAMES=n`): on
  2026-11-23 four games of two Easy bots ended with a winner in 1,700 to 3,600 steps, every action
  written and parsed back. With the default 1 GB heap the bots' choice lists run out of memory.
- Tutorial: `PINCER_TUTORIAL=1` plays the practice game's seating and options and prints each kind of choice Red was offered with a
  tip ("TIP") or without ("NO TIP"); on 2026-11-27 three games showed none without one.
- Browser: see "Browser driving" in `nort/HANDOFF.md`. `pincer.Dump <steps> <players>` prints moves that
  can be put in `localStorage` as `pincer.hotseat.game.<time>` (header: version, title, seating) and
  `pincer.hotseat.moves.<time>` to open a game at that point from Local Game.

## Rulings

The playtest questions answered on 2026-11-23 changed: one unit a hex, moves one step at a time (capturing
along the way, passing through the player's own units), one Counter-Action per unit's action and only
against the active player, cut-off roads, colonies only on hexes without roads at their edges, peace
terms (cards and prisoners) as the only way cards change hands outside trading companies, deposits and
withdrawals on a company's stockpile, fort control and automatic removal of damaged forts, surrender
with too few colony pieces, Retreat and Fortify always asked. Saved games from before don't load.

## Next

- Ask the designer about the open questions in `RULES.md` (Boar's War penalty first).
- The Easy bot plays for the nearest seal since 2026-11-24 (`goals` in `bot.scala`); it finishes its games, but does not plan wars.
- Rulebook diagrams the draft refers to ("fig. x", "pg. X") may change rules when they appear.
