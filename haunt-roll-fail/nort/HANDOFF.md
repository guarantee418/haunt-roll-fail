# Northgard handoff notes

Notes for the next agent working on Northgard: Uncharted Lands (package
`nort`). Read this file, then `RULES.md` (the rules summary and status table),
then the Northgard paragraph in the top-level `CLAUDE.md`.

State on 2026-10-03 (third session): the base game is playable end to end,
with every card effect and all seven clan powers, and was checked against the
English core rulebook (the owner shared the rulebook PDFs in a Dropbox
folder; `RULES.md` lists what that check fixed). The Creatures module and its
More Creatures variant are done (`creatures.scala`, merged and deployed).
The Warchiefs module is done (`warchiefs.scala`, branch
`claude/nort-warchiefs`), from the Warchiefs expansion rulebook found online
(`Warchief_Expansion_rules_EN_light.pdf`); its 7 extra clan upgrade cards
(Egil's Fury, ...) were found in a Tabletop Simulator mod and are in the game
(`MoveSpecial`s `EgilMove` ... `SvarnMove` in `cards.scala`, effects in
`map.scala` and `creatures.scala`). TTS workshop saves can be downloaded
without Steam: `ISteamRemoteStorage/GetPublishedFileDetails` gives the
save's `file_url`; the save is BSON (`pip install pymongo`, `bson.decode`),
and each deck's `CustomDeck` has the `FaceURL` of its card sheet.

## What exists

| File | What it holds |
|---|---|
| `meta.scala` | Clans (picked from a grid of emblems, `factionTile`, with an "i" button for the clan and warchief cards, `factionInfo`; or Random Clan: `randomFactions`, hidden until the game starts), 2–6 players, which options go on which setup page, the asset lists (cards, tiles, units, buildings, `ui-` markers) |
| `options.scala` | Setup options: `ColorOption` per clan, `YearsOption` (5–10, default 7), the Victory conditions (`VictoryChoice`: `StandardVictory`, `FameOnly`, `AltVictoryRandom`, `AltVictoryChosen`; `VictoryModeOption`, `VictoryCardOption`), `FirstSeatStarts`; `Module` and `ModuleOption` for modules and expansions, the team play options `TeamPlay` and `TeamOption` (and the old fixed team variants `TeamsVariant`, `Teams3v3`, `Teams2v2v2`, hidden) |
| `meta.scala` (Quick Game) | `quickMin`/`quickMax` 3 and `quickFactions` the 7 core clans: the main menu's Quick Game is always three core clans with the default (core) options |
| `game.scala` | Factions, player colors by seat, resources, `FactionState`, `Game` (map state and helpers), `CommonExpansion` (setup, decks, the year loop, harvest, winter, end of year, scoring), `Debug.summary` |
| `cards.scala` | Every core card (name, fame, Flash, text, image) and its `Effect`; `MoveSpecial` / `BuildSpecial` mark Move and Build cards with extra rules |
| `effects.scala` | `CardsExpansion`: the card effects that aren't basic actions (recruit per resource, removing enemy units, copying cards, looking at hands, Defensive Strategy, ...) |
| `tiles.scala` | All 35 core tiles as data: areas, the sides each area owns, resources, lairs, building spaces, and borders (regular or rough) |
| `board.scala` | `Board`: placements, joining areas into territories, adjacency, closed/open, legal placements (`consistent`), drawing positions |
| `map.scala` | `MapExpansion`: setup tile/unit placement (with Kaija or the warchief still to place, the starting territory is tapped first (`SetupAreaAction`, Soft) and then what goes there is picked (`SetupUnitsHereAction`, `SetupKaijaHereAction`, `SetupChiefHereAction`, the usual one first); otherwise the old one-step `SetupUnitsAction`; the old `SetupKaijaAction` and `SetupChiefAction` stay for old logs), Recruit (with Kaija and the warchief: when more than one kind can be recruited, a territory is tapped first (`RecruitAreaAction`, Soft) and then a regular unit, Kaija or the warchief is picked (`RecruitUnitHereAction` etc.); with one kind the old one-step `RecruitPlaceAction`, `RecruitKaijaAction`, `RecruitChiefAction` stay), Move (with the Move specials), combat and retreat, Scorched Earth, Explore, Build (with the Build specials; a Build card's builds go `BuildAction` → `BuildSpotAction` (Soft, a free space, tapped on the map or picked from the list; `buildSpots`) → `BuildPickAction` (Soft, the menu of all eight buildings with their costs, the ones that can't go there dimmed with the reason from `buildBlock`) → `BuildConfirmAction` (the building drawn on its space with a green check mark and a red cross above it, `BuildPreview`; the check mark is the confirm action's map target `ConfirmMark`, the cross cancels through `CancelMark` in `UI.clickable`), which goes on to `BuildPlaceAction`. Explore shows the drawn tile above the list of spots (`ExploreTileInfoAction`), so the player sees it before choosing where it goes. Placing a tile (setup, Explore, a second chance) works the same way: the tile is drawn at its spot (`TilePreview`, the `...TurnAction`s) with blue rotate arrows off its top corners (`ui-rotate-left`/`-right`, the map targets `RotateMark(d)` of the `...RotateAction`s, only when it has more than one legal turn) and the check mark and cross at its bottom, each button just outside its own corner of the tile (the scene margin widens on a side where the tile is at the edge); the buttons in the action pane still work too. The other builds (Halvard's Craft, New Blood clans) still use `buildOptions` and `buildChoice`), Feast, units returning at end of year |
| `ui.scala` | Status panels (clan names in the player's color), the court strip on top (cards keep the pane's height and the strip scrolls sideways; see `styles.strip`), the board canvas, map clicks, the build preview. A turn (`TurnAction` stage 0, `turnModes` in `game.scala`) starts with six choices at the top of the action pane: `TurnModeAction` (Soft) for Play cards (1 + any ⚡), Wait, Replace card for 1 Lore, Remove card for 2 Lore, Upgrade for 3 Lore (dimmed with the reason when not possible; the Lore icon is `ui-lore`), and Pass; the hand is shown below as pictures that open full screen. After a choice (`modeChoices`) the hand is shown as that choice's actions (`PlayCardAction`, `WaitCardAction`, `ReplaceCardAction`, `RemoveCardAction`, all `HandChoice` with the card image): tapping a card does it, cards that can't be used are dimmed with the reason, Cancel goes back. Upgrade first shows the clan upgrades (`UpgradePickAction`), then the hand twice: wait with a card, or remove one (`UpgradeCardAction`). After the main card, `playChoices` offers the Flash cards and End turn. Until the turn ends the hand doesn't open full screen (`HandInfoAction` in `Game.info`); the Played cards, the Lore Tree list and the clan board (`ClanBoardInfoAction`, `ClanBoard` in `UI.onClick`) still do. Otherwise `Game.info` shows the hand as `CardInfoAction` pictures, with the Played cards |
| `creatures.scala` | Creatures module: creature kinds and cards, setup deck, apparition on lairs (`TilePlacedAction`), the Creature phase (`CreaturePhaseAction`), declaring and fighting creatures (`MoveEndAction`, `CreatureFightAction`), the More Creatures variant (`PassedAction`) |
| `warchiefs.scala` | Warchiefs module: names and powers (`Warchief`), step 1 powers (Signy, Brand), Liv's reroll prompts |
| `wilderness.scala` | Wilderness expansion: `Wild` (where each Environment tile's feature is), `WildernessExpansion` (tile pile setup with the Wyvern's Den, the new creatures' powers, Ancestral Graveyard, Geysers, Poisonous Swamp, harvest extras) |
| `grid.scala` | `TileGrid`, generated by `tools/tile-masks.py`: per tile, 24 x 24 cells with their area and clutter (0-9), used to put warchiefs, Kaija and creatures on open ground |
| `tools/tile-masks.py` | Makes the territory masks (`webp2/nort/images/tile/mask/<tile>-<area>.webp`) and `grid.scala` from the tile art and `tiles.scala`; rerun after changing a tile's areas, number points or spaces |
| `bot.scala` | `BotXX`, the "Easy" bot: random, with a bias to play cards and never cancel |
| `bot-hard.scala` | `BotHard`, the "Hard" bot (see Bots below) |
| `host.scala` | Headless bot games on the JVM; prints a summary per game, with event counts (cards played, Kaija and Scorched Earth events, `attack-won`/`attack-lost`); `NORT_HARD`, `NORT_CORE`, `NORT_PLAYERS`, `NORT_TRACE`, `NORT_TIMING` (see Bots below) |
| `tutorial.scala` | The main menu's Tutorial: `TutorialOption` (hidden, on in its practice game), `Tutorial.lessons` (the nine lessons' text and images, Stag Clan, in the owner's teaching order: goal, map, deck and year, actions, harvest and winter, combat, clan; the images are in `Meta.menuImages` for the menu and assets in the game), the practice game's seating, bot and options, and `Tutorial.tip` (the tip for each kind of choice, shown above the choices by `preinfo` in `ui.scala`, with live notes: the closed territories, the Winter cost against the food after the Harvest, and the sudden-death win's progress) |
| `replay-check.scala` | `ReplayCheck`: plays bot games headless and checks that undo and loading (replaying the recorded actions with `performVoid`, after writing and parsing them like the server's copy) rebuild the same game; see How to build and test |
| `RULES.md` | Rules summary from the rulebook, plus the status table |

Images are in `webp2/nort/images/`: `card/`, `tile/` (`start`, `start-5`,
`tile-01` to `tile-33`), `token/` (units by color, buildings, other tokens),
`ui/` (generated number badges, spot frames, target ring) and `expansion/`
(Wastelands/Uncharted Horizons tiles, the clan boards, extra tokens; the
boards are shown by the clan picker's Warchief button).

## The map model (read before changing board code)

- Every border on a core tile ends at a tile corner, so each tile side belongs
  to exactly one area (`AreaSpec.edges`). Areas on neighbouring tiles that
  meet across a side join into one territory (union-find in `Board.compute`).
- A placement is legal when, after it, every border of every tile still has
  different territories on its two sides (`Board.consistent`). That is the
  rulebook's "borders must not stop in the middle". New tiles must also touch
  a placed tile and must not join two players' units. With `JoinedTilesOnly`
  (every game since 2026-10-13) only the territories the tile joins are
  checked (`joins` in `map.scala`); older games check every territory, so a
  territory already shared anywhere (teammates, Robotos beside a Fallen
  Valkyrie) stops every placement.
- A territory is closed when every side owned by its areas has a tile next to
  it. Fame for 2 tiles is 1, for 3 or more tiles 2 (harvest); closing by
  exploring gives the number of tiles.
- Rotation `r` is quarter turns clockwise. `Side.rotate` and `Board.rotate`
  (the drawing positions) must stay in step.
- Territories have no names. They are numbered in `Board.territories` order
  (`Board.label`), and the map draws those numbers. Actions store an
  `AreaRef` (the territory's first area), which stays valid until a tile is placed.
- Units are stored per area (`Game.units`) and counted per territory, so
  merging territories needs no re-keying. Buildings are stored per space
  (`SpaceRef`).
- Tile positions in `tiles.scala` were read from the art by eye, then checked
  with overlays. If a building token or unit marker sits off its space, fix
  the numbers there.
  Commit `3760f8c7` (another session) already moved the label points of
  13 tiles inside their areas; tile-01's east area had been drawn in the
  wrong territory.

## Setup screen and options

- The clan picker shows each clan by name (no color) with its initial clan
  card and two upgrades; clans already picked show only their round emblem
  (`webp2/nort/images/clan/`, cut from the New Blood clan boards). The images
  come from `Meta.menuImages`, a hook added to the framework's `MetaBase`,
  because the game's assets aren't loaded yet in the menus. Picked clans use
  another hook, `factionChosenElem`.
- The setup screen (one page): each clan's row has Human/Bot and a color
  button; clicking the color cycles it, and a clan that had the new color
  takes the old one. This is the framework's `factionRowOptions` /
  `factionRowClick` hook; the colors are still `ColorOption` game options,
  just not listed with the others. A clan left without a color (only possible
  from old saved settings) gets a free one in seating order.
  Options are stored space-separated (saved settings, the online game's
  `options` line), so `Meta.writeOption` writes them without spaces
  (`ColorOption(Bear,Red)`). Before 2026-10-04 the space split each color in
  two and online games lost every chosen color, falling back to seat order;
  `parseOption` drops those halves, so the games made then keep seat colors.
- Below that: game length (the Development deck scales: one card per player
  per year except the last, about a third Early, so 7 years is 2 + 4 and
  10 years 3 + 6 as in the rulebook), Fame victory only, First seat goes
  first, and the modules.
- In the game, clan names are still drawn in the placeholder clan colors
  (`styles.scala`) next to the player's color.

## Six players and teams (2026-10-04)

- Six players (`Meta.maxPlayers`) follow the five-player rules (both
  starting tiles, players 4–6 start with 3 food). The sixth color is
  `Orange`: `unit-orange` and `warchief-orange` were recolored from the
  `-original` figures. Red and orange figures now have the original's white
  outline like the others (the light parts of the `-original` image are kept
  over the recolored one), and `PlayerColor.cards` gives the starting cards' banner
  (orange uses yellow's, green blue's).
- Teams: the `ModuleOption`s for `TeamsVariant` (4 players), `Teams3v3`
  and `Teams2v2v2` (6 players, added 2026-10-05) only show for that player
  count (`Meta.optionsFor`), and the wrong count, or two team variants, is
  an error in `validateFactionSeatingOptions`. They have no expansion: the
  rules are in the core code. `Module.sides` gives each variant's number of
  teams; `game.teams`, `teamCount`, `team(f)` (seat index mod `teamCount`,
  so 2v2v2 pairs seats 1+4, 2+5, 3+6), `allied`, `enemy`, `mates`, `sides`,
  `teamName` (Team A, B, C).
- Custom teams (2026-10-07, the owner's ask): the clan picker (custom and
  online games) starts with "Game type": Free-for-all (default) or Teams
  (`Meta.pickerModes`, a hook in `meta.scala`; `customGame` in `hrf.scala`
  remembers the choice in local storage under `nort.picker-mode` and passes
  its options to `startSetup` as `extra`, always on like a mode's). Teams adds
  the hidden `TeamPlay` option, and each clan's row on the setup screen gets
  a team button, Team A to as many letters as players (`TeamOption(clan,
  team)`, `Meta.factionRowMore`, a second row-button hook). Defaults and
  `completeSaved` alternate the teams by seat. `validateFactionSeatingOptions`
  refuses one team and teams against the Automa, and warns when everyone is
  alone. `game.team(f)` is the clan's `TeamOption` (`Meta.teamOf`) with
  `TeamPlay`, else the old seat-based rule. The three team `ModuleOption`s
  are hidden now (kept so old games load). The headless host puts players in
  random teams half the time with 3+ players (`NORT_TEAMS=1`: always).
- Anything that means "enemy" uses `game.enemy(f, _)` instead of `.but(f)`
  (card effects in `effects.scala`, Defensive Strategy, Scorched Earth).
  `present(t)`, `controlled(f)` and retreats are unchanged: a teammate's
  territory isn't f's and isn't neutral.
- Moving through a teammate's territory: `mateHeld`, `passing(f)` (the
  territories f's figures are passing through), `MapExpansion.canPass`,
  `canEnter` and `destinations` (a bounded search that the figures can get
  out again with the moves left). `MoveDoneAction` isn't offered while
  `passing(f)` is non-empty, and figures passing through move on together.
- Harvest: `TeamTradeAction` (swap one resource for one of a teammate's) in
  `TradeAction`. Scoring: `CommonExpansion.best` and `sides` add up totals
  and tie-breakers per team, in `GameEndAction` and `DominationAction`.
- The end screen (`CommonExpansion.victory`, `GameOverWonAction`, 2026-10-05):
  the winners' clan cards (plus their warchief cards with Warchiefs or the
  warchief upgrade cards), "<Clan> tames these lands and triumphs as the
  supreme Jarl" ("tame ... Jarls" for teams), and how they won: for fame, the
  total split into fame tokens, cards, resources and Unrest (`finalFame`,
  `fameWhy`), plus the runner-up or the tie-break that decided it; for three
  territories with large buildings, the year and the territories; for
  Alternative victory, the mode and the cards fulfilled.
- The status panels show each player's team. `NORT_TEAMS=1` makes the
  headless host always use teams with 4 or 6 players; the summary counts
  `team-pass` and `team-trade` events.
- The 2v2 rules come from a review of the final rulebook (the public
  Kickstarter rulebook has no team variant); 3v3 is not in the rulebook.
  Ask the owner to check them against their rulebook (`RULES.md`, Teams).

## Modules (groundwork)

`Module` in `options.scala` lists Creatures, Warchiefs, Wilderness,
Wastelands, New Blood, Uncharted Horizons and the 2v2 and 3v3 Teams variants. Each has
a `ModuleOption`, shown on setup page 2 as "coming later" and impossible to
turn on while `ready` is false. `game.modules` / `game.has(m)` tell which are
on. To implement one:

1. Set `ready = true` and give it an `expansion`. `Game.expansions` puts
   module expansions before `MapExpansion` and `CommonExpansion`, so a module
   can handle any core action first (return `UnknownContinue` to let the core
   handle it) or add its own actions.
2. Add its assets to `Meta.assets` with `has(options, module)` as the
   condition (done for the creature cards in `card/creature/`).
3. New Blood's clans go in `Meta.factions` (and `ColorOption.all` follows).
   Clans are picked before options, so check "New Blood clan without the
   New Blood module" in `validateFactionSeatingOptions`.
4. Write the rules summary in `RULES.md` first; the rulebooks aren't in the repo.

## Creatures module

- State is in `Game`: `creatureDeck`, `creatureDiscard`, `creatureLine` (the
  creatures on the map, in activation order), `creatureAt` (the area each one
  is in: the lair area, or a territory anchor after moving) and
  `creatureFights` (declared for the current Move). Helpers: `creaturesIn`,
  `hostileIn` (a Fallen Valkyrie), `bearIn`, `wolfIn`, `harvest` (`produce`
  without tile resources under a Wolf).
- The core code calls hooks that do nothing without the module:
  `TilePlacedAction` after setup, Explore and second chance tiles,
  `MoveEndAction` after the moves of a Move action, `CreaturePhaseAction`
  between Actions and Harvest, `PassedAction` after passing. The core's
  `CombatsAction` and retreats already know about `creatureFights`, and the
  recruit/move/build/explore filters about Brown Bears and Valkyries.
- `ShuffledTilesAction` is intercepted to shuffle the creature deck first;
  the last step calls `MapExpansion.perform` directly (an oracle action can't
  go through `Then`).
- Creature figures on the map are round tokens cut from the card art
  (`token/creature/`, ring color = the card's color code), drawn above the
  territory number. The creature line is a group in the court strip on top.
- `NORT_CREATURES=1` makes the headless host always use the module.

## Warchiefs module

- `game.chiefs` maps a clan to its warchief's area while it is on the map;
  `chiefIn`, `chiefReady`. `figures` counts it, `strength(t, f, attacking)`
  adds 2 or 3 (`Warchief.strength`), `removeFigures` takes it after the
  units. `FactionState.units` includes it (winter, Warlord, ties).
- Chosen casualties (asked for, 2026-10-11): in a fight, a clan
  that can lose its casualties more than one way (units, the warchief, the
  companion, Blainn) picks which (`casualtyParties`, `pickCasualties` and
  `CasualtyPickAction` in `map.scala`). `CombatResolveAction` and
  `CreatureResolveAction` (split from `CreatureRolledAction`, which only logs
  the creature's roll now) ask before telling anything, store the pick in
  `game.casualtyPicks` and run again; `removeCasualties` in `game.scala`
  takes it. Only in games with the hidden option `ChooseCasualties`, which
  `mandatoryFor` (Meta and MetaAdset), the Tutorial and `randomQuickGame`
  give every new game: older games replay as recorded, units first. Never
  asked of the Automa. `Host` turns it on in 80% of games.
- Card effects on enemy units use `count` (units only), so they can't touch
  warchiefs.
- `MoveUnitsAction` and `HiddenUnitsAction` gained a `chief` field; each has
  a second constructor with the old arity, because saved games are parsed
  by constructor arity (`Serialize`). Do the same whenever a field is added
  to an action that is already in saved games.
- Combat: `ChiefStepOneAction` (Signy, Brand) runs before food, for player
  and creature fights; Liv's reroll is offered in `CombatRolledAction` and
  `CreaturePlayerRolledAction`.
- Combat report (asked for, 2026-10-07): once `CombatResolveAction`
  (or `CreatureResolveAction`, against a creature) has decided a fight, it
  stores a `FightReport` in `game.fightReport` (each side's combat points and
  casualties with their sources, from the same sums, `FightPoints.parts` for
  the figures) and asks both sides (never the Automa) to tap OK
  (`CombatReportAction`, `CombatReportDoneAction`, shown by
  `CombatReport(self)` in `map.scala`) before the retreat. On 2026-10-08 the owner
  asked for it on by default with an in-game way to turn it off, like Root's
  Ambush! setting: each player's "Combat Report" setting under Interface
  (`ShowCombatReport`, the default, or `SkipCombatReport` in `meta.scala`);
  with Skip the UI takes the OK for them (`ask` in `ui.scala`). The game
  options of 2026-10-07 (`CombatReportAttackers`, `CombatReportDefenders`) are
  hidden and do nothing, kept so the games that have them still load. Saved
  games replay as they were: recorded moves carry their own continuation.
- Clan power report (asked for, 2026-10-12): a clan power that
  goes off by itself (Raven's collect and Stag's fame when closing, Boar's
  lore, Goat's food, Wolf's food and Stag's fame when winning an attack, also
  against a creature or by Intimidate, Dragon's Pyre captures, Ox's
  Ancestral Equipment token, Rat's units in closed territories) adds a
  `PowerNote` to `game.powerNotes` (`ClanPowers.note` in `map.scala`). The
  next `ClanPowerReportAction` (after each explored tile and its creatures,
  at the end of a Build, after the combat report) asks each clan with notes
  to tap a button naming its gains ("Collect 1 Lore", "Gain 1 fame", or OK),
  under "You activated your clan power in <territory>." and what the power
  did (`ClanPowerReport`, `ClanPowerCollect`). The gains are made when the
  power goes off, so the step changes nothing in the game. Interactive powers
  (Snake, Horse, Lynx, Squirrel, Kraken's tokens) already ask and get none.
  Only in games with the hidden `ClanPowerReports` option, which
  `mandatoryFor` gives every new game (older games' replays must not stop on
  it); never for the Automa. Each player's "Clan Power Report" setting under
  Interface (`ShowClanPowerReport`, the default, or `SkipClanPowerReport`)
  shows it or has the UI tap it, like the Combat Report setting.
- Clan picker: the framework hook `MetaGame.factionInfo` (label, title,
  contents) adds a button next to each faction in the "Play as" list
  (`hrf.scala`); Northgard's shows the clan board
  (`expansion/board/<clan>.webp`, through `menuImages`) and the warchief
  power. The warchief figures are `token/unit/chief-<clan>-<color>` (`Warchief.figure`).
- `NORT_WARCHIEFS=1` makes the headless host always use the module.

## Wilderness expansion (2026-10-04)

- Rules from the English rulebook found online
  (`https://tesera.ru/images/items/2181167/Northgard_Wilderness_Expansion_rules_EN.pdf`);
  summary and choices in `RULES.md` (Wilderness, and Interpretations).
- One option, `ModuleOption(Wilderness)`: the Environment tiles, plus with
  the Creatures module the five new deck creatures (`Creature.wild`), the
  Ancestral Graveyard (`Creature.spectral`, `game.spectrals`) and the
  Wyvern's Den (`Creature.wyvern`). `Module.priority` puts
  `WildernessExpansion` before `CreaturesExpansion`, so it can take
  `CreaturePhaseAction`, `CreatureEffectAction` and `TilePlacedAction`
  first and hand over by calling `CreaturesExpansion.perform` directly (as
  `CreaturesExpansion` does with `MapExpansion`). `EndOfYearAction` (Geysers)
  and `WinterAction` (Poisonous Swamp) hand over to `CommonExpansion` the
  same way.
- Tiles are `Tiles.environment` (ids `wild-*`, images
  `tile/wild-*.webp`, copies of `expansion/tile/tile-06` ... `-28`, matched to
  the TTS tiles). `BorderSpec.impassable` (`wall(a, b)`) is a border
  `Board.adjacent` ignores but `Board.consistent` still checks. Areas with no
  edges (`""` in `area`) are enclosed: the Wyvern's Den (`d`, always closed,
  one tile) and the Swamp (`m`). The Swamp's and the Lake's tile sides are
  thin strips that join the neighbours' territories.
- The Swamp reuses the team pass-through code: `game.passOnly(f, t)` is
  "a teammate's territory or the Swamp", `game.passing(f)` the territories
  f's figures pass through. `MoveAction` now offers only those while there
  are any (this also stops a 2v2 move from stranding figures in a
  teammate's territory).
- Spectral Warriors: `game.working(t)` is the buildings that have an effect
  (none with a Spectral Warrior); use it, not `buildingsIn`, for anything a
  building does.
- New creature images: `card/creature/` and `token/creature/` `draugr-jotunn-1/2`,
  `eldthurs-1/2`, `hvedrung-1`, `spectral-warrior-1/2`, `wyvern-1`, from the
  TTS mod 2847156187's card images (light = beige 1, medium = brown 2; the
  paw ring on the card shows it), tokens cut around each creature's head
  with the beige or brown ring of the core tokens.
- `tools/tile-masks.py` knows the orange impassable lines (`ORANGE`),
  areas without edges, a fifth area (`K-T` in `TileGrid.groups`) and leaves
  the Great Lake's water untinted. Running it on all tiles changes the
  masks and grid of the photo tiles (`start-5`, `tile-31` to `-33`); only the
  `wild-*` outputs were committed.
- Since 2026-10-10 the Great Lake's water is also no territory in the grid
  (`.`, like the ringed middles), so Kaija, warchiefs and creatures are never
  put on it (a player saw Kaija and a bear standing on the lake), and on the
  Wilderness and Wastelands tiles (`expansion` in `tile-masks.py`) the cells
  within 0.1 of an orange line or 0.075 of a rough border's yellow dashes
  count as cluttered, keeping figures off the ridges, cliffs and rock walls.
  The same goes for the Uncharted Horizons tiles (`horizon-*`), and on all of
  them grey and slate-blue rocks (`rocks`: the walls and the rock bands along
  some roads, also a few statues and Hrimgandr's ice) count as busy art (7).
  `tile-masks.py <tile ...>` now replaces only those tiles' entries in
  `grid.scala`; the 32 `wild-*`, `waste-*`, `start-<name>` and `horizon-*`
  tiles were regenerated that way (their masks came out unchanged).
- `NORT_WILDERNESS=1` makes the headless host always use the module.

## New Blood expansion (2026-10-04)

- Seven clans in `Meta.factions` after the core ones (`NewBlood.clans`). No
  option: `Game.modules` adds `NewBlood` when one of them plays, and
  `NewBloodExpansion` (priority -2, before Wilderness, Creatures and
  Warchiefs) handles them. Rules and choices in `RULES.md` (New Blood, and
  Interpretations).
- Sources: TTS mod 3597126237 ("Northgard: Uncharted Horizons + all DLC
  [ENG]", made from the Tabletopia module): card sheet `deck240` (6x6, the 28
  cards plus three core repeats), all 14 clan boards, the Sacrificial Pyre,
  the Ox tokens (both faces, as `Custom_Token` states) and the High Tide
  token. Images: `card/clan/<clan>-<card>.webp`, `clan/<clan>.webp` (emblems
  cut from the boards like the core ones), `token/ox-<n>` (face up, effect)
  and `token/ox-back-<n>`, `token/high-tide`, `token/pyre`,
  `token/lynx` (Brundr and Kaelinn: the Lynx emblem; no figure art exists).
  Tabletopia itself only has the Uncharted Horizons rulebook (WIP) with five
  of the clans; no New Blood rulebook was found.
- Companions: Kaija's plumbing is shared. `game.companion(f)` is Kaija
  (Bear), `game.lynx` (Lynx's Brundr and Kaelinn) or `game.brok` (Horse's
  second warchief, Warchiefs module only); `kaijaIn`, `kaijaReady`,
  `setCompanion`, `companionStrength` (2, 1, Brok 2 or 1 next to Eitria) and
  `restrained` (only Kaija can't enter enemy territories). Labels use
  `Companion(f)` and `Party(f, n, companion, chief)` instead of `Figures`.
- State in `Game`: `pyre` (owners of the units on it; `reserve` subtracts
  them), `dragonHarvest`, `tides`, `gear` (tokens on spaces; `buildOptions`
  skips those spaces), `gearPile`, `gearReady`, `gearUsed`, `gearFight`,
  `explored` (Warcraft), `howl`.
- Hooks in the core: `NewBloodExpansion.points`, `casualties`, `ignored` and
  `afterCombat` in `CombatResolveAction`; `surtr` in `MapExpansion.rolled`;
  `explored` and `HorseClosedAction` in `ExploreTurnAction`; `howl` in
  `RetreatToAction`; `GearAskAction` before the food step (only with New
  Blood); `AfterHarvestAction` after the Harvest. Other powers intercept
  core actions (`PlayResolveAction` for Kraken, Ox and Lynx clan cards,
  `ScorchedHarvestAction` for Dragon, `ChiefStepOneAction` for Kàra and
  Andhrimnir, `MoveStartAction` for Eitria and Brok's Precision), some only
  for a side effect before returning `UnknownContinue`.
- Dragon's pane draws the Sacrificial Pyre token with the units on it
  (`pyreElem` in `ui.scala`: each unit's figure in its owner's color on one
  of the two circles, an empty circle darkened); tapping it opens it full
  size (`PyreView`). Dragon's Harvest line shows nothing while it has
  nothing to sacrifice or place, and "+1 food/wood" for the sacrifice.
- The status panes show Kraken's tokens in reserve and Ox's
  ready and used tokens. The map draws High Tide tokens by the territory
  number, Ox tokens on their spaces, Brundr and Kaelinn as a round token and
  Brok as a second warchief figure.
- `NORT_NEWBLOOD=1` makes the headless host use only the New Blood clans;
  without it all 14 clans are drawn from. With `NORT_UPGRADES=1` every New
  Blood card was played in bot games without errors.

## Uncharted Horizons: Events and Alternative victory (2026-10-04)

- `horizons.scala`: `EventCard` / `EventsExpansion` (option
  `ModuleOption(EventsModule)`) and `VictoryCard` / `VictoryExpansion`
  (on with `AltVictoryRandom` or `AltVictoryChosen` under "Victory
  conditions", see `Meta.has`; older games have the hidden
  `ModuleOption(VictoryModule)`; mode `VictoryModeOption(jarl)`), both
  priority -3 so they act before New Blood. Images in `card/event/`
  (landscape, 640x414) and `card/victory/`, cut from the TTS mod 3597126237
  sheets `deck235`, `deck236`, `deck237`. Rules in `RULES.md`.
- Setup: both intercept `ShuffledAchievementsAction` to shuffle their decks
  first, then go back to it with `game.internalPerform` (an oracle action
  can't go through `Then`).
- Events: `game.event` (this year's), `game.eventDeck`, `game.eventSteps`
  (the steps already resolved this year, so the intercepts of
  `RevealDevelopmentsAction`, `ScorchedHarvestAction` and
  `AfterHarvestAction` run once), and the Harvest changes `harvestSkip`,
  `harvestDouble`, `harvestLessFood` used by `EventsExpansion.harvest` and
  `fameFrom` in the core `HarvestAction`. Winter goes through
  `EventsExpansion.winterCost`; combats call `EventsExpansion.afterCombat`;
  explores call `EventsExpansion.explored`.
- Victory: `game.victory`, `game.progress` (validation counts by `advance`,
  only with the module), checked at `EndOfYearAction` (`AltVictoryAction`).
  `game.domination` is off with the module. With `AltVictoryChosen` the
  cards come from the `VictoryCardOption`s instead of the shuffle;
  `Meta.validateVictoryCards` refuses to start unless exactly 1 Map Control
  and 2 Wealth cards (3 with teams) are chosen.
- The card strip shows this year's Event and the next one, and the victory
  cards; the status panes list each victory card (✓ when fulfilled) with the
  counts.
- `NORT_EVENTS=1` and `NORT_VICTORY=1` make the headless host always use the
  modules (Alternative victory with random or chosen cards, half each); the summary counts `event-<id>` and `alt-victory-<mode>`. All 20
  Events came up in bot games; the bots rarely meet victory conditions.

## Uncharted Horizons: the Automa (Solo module, 2026-10-04)

- `automa.scala`: `Automa` is a `Faction` in `Meta.factions` (picked with one
  clan; validation refuses other counts and teams), always a bot through
  the new framework hook `MetaGame.botOnly` (`hrf.scala` sets it to its
  default bot on every setup path). `Game.modules` adds `Solo` when it plays;
  `AutomaExpansion` has priority -5. Option `AutomaLevelOption(1..6)`.
- Its Leaders reuse the warchief and companion plumbing: Leader 1 is
  `game.chiefs(Automa)`, Leader 2 `game.leader2` (the companion); they are
  drawn as the white and black Leader miniatures (`Warchief.figure`,
  `Warchief.leader2`).
- State: `automaDeck`, `automaDiscard`, `automaActions` (drawn this year),
  `automaPlayed`, `automaDrawn`, `automaStart`. It intercepts
  `ShuffledAdvancedAction` (two cards out), `ShuffleStartingDecksAction`,
  `SetupPlaceAction`, `RevealDevelopmentsAction` (its draw), `TurnAction`,
  the combat food and die steps, `RetreatAction`, `TradeAction` and
  `EventStepAction`. Ties left by its priorities are asked of the player
  (`choose`).
- The cards (`AutomaCards.specs`) are transcribed from the Tabletopia
  module's 15 Automa cards (images `card/automa/01`..`15`, and
  `reference-1/2`): `AutomaSpec(flash, pass, first, second, picks)` with
  `AutomaRecruit(n, need, prio)`, `AutomaBuild(large, options)` (each option
  a building, or `SiloOrLodge`, with its priorities), `AutomaExplore(on,
  rotate)`, `AutomaMove1(from, to)`, `AutomaMove2(leader, from, to)`.
  Explore's rotations are measured with `Board.withPlaced`. The card strip
  shows the cards it played this year.
- The main menu has "Solo vs Automa" (framework hook `MetaGame.soloFaction`,
  `soloGame` in `hrf.scala`, URL `/play/nort/solo`): pick a clan, then the
  usual setup screen with the Automa added.
- `NORT_AUTOMA=1` makes the headless host play solo games (random level;
  Creatures on from level 3); the summary counts `automa-<action>`.
- Common code changes: `CommonExpansion.cardFame` (Achievement scoring, used
  at the end and for the Automa's last-year pick), `game.strongholdsToWin`,
  the Start of Year draw and Winter skip the Automa.

## Wastelands expansion (2026-10-05)

- `wastelands.scala`: `Waste` (tile ids, `controller`, `around`), the
  `CentralChoice` options (Standard, Random Wastelands tile, Random from all
  of them, one of the nine, or the Wilderness Great Lake `wild-lake`, which
  then stays out of the Environment tiles and gives its food through
  `wildLakeFood` when Wilderness is off; offered in every game, and
  any choice but Standard turns on `WastelandsExpansion` through `Meta.has`,
  while the Environment tiles and the Wastelands creatures need the module
  itself, `Waste.module`) and `WastelandsExpansion`
  (priority -4: before Events, so its Start of Year steps come before the
  Event's side effects). `game.wasteSteps` guards re-dispatched actions within
  a year (reset when `wasteYear` moves on at `StartYearAction`).
- Setup: `ShuffledTilesAction` is caught once to set `game.central` (and put
  Hrimgandr in the creature line), then re-dispatched; `MapExpansion` places
  `game.central` instead of `start`, and with five players
  `Waste.five(central)` east of it, joining the middle to the east territory
  with `Board.join`. `ShuffledTilesBackAction` adds the seven Environment
  tiles; with Wilderness, `game.environment` holds 12 drawn from both and
  Wilderness shuffles those in.
- Tiles: `Tiles.wastelands` (`waste-*`) and `Tiles.central` (`start-*`), in
  `tiles.scala`. `tile-masks.py` treats them like the Wilderness ones
  (`ORANGE`, `RINGED` for impassable middles left untinted, `NO_ICONS` where
  lava or ice passed for resource icons); `BorderLines.java` has `TEAL` for
  the pale dashes of some central tiles. Magma Flow, the Gate of Helheim and
  Hrimgandr's Lair have their roads traced by hand in
  `tools/traced-borders.json` (border `a-b` -> points): `tile-masks.py`
  splits their areas along those lines, and `BorderLines.java` takes the
  pale dashes near a traced line for its border (their colours pass for
  snow, ash and bare ground elsewhere).
- Creatures (`creatures.scala`): Rock Golem, Myrkalf, Giant Boar, Kobold,
  Valdemar and Hrimgandr kinds; combat hooks `creatureFace`,
  `creaturePoints`, `creatureIgnored` in `CreatureResolveAction`. Without the
  Creatures module, Hrimgandr's fights go to `CreaturesExpansion` through
  `creatureCombat`.
- Jötunn Blainn: `game.blainn` (owner and area), counted by `figures`,
  `strength` (2), `units` (Winter) and `removeFigures`. He follows the last
  figures leaving his territory (`follows`, on `MoveUnitsAction` and
  `RetreatToAction`), and `normalize` sends him back to the camp when alone.
- Map drawing (`ui.scala`): Blainn as a round token beside his clan's
  figure, or in the middle of the Jötnar Camp while waiting; Naströnd's two
  wood in its middle until taken; the creature strip also shows when only
  Hrimgandr is in the line.
- `NORT_WASTELANDS=1` makes the headless host always use the module. Every
  game gets a random central tile choice; `NORT_CENTRAL=1` never picks the
  standard tile, and `NORT_CENTRAL=<tile id>` always picks that one.

## Uncharted Horizons: Training Fields (Training Grounds, 2026-10-05)

- Main menu: the framework hooks `MetaGame.modes`, `modeAbout`,
  `modeFactions` and `modeOptions` (`meta.scala`) add a menu line per mode;
  `modeMenu` in `hrf.scala` is its page (`/play/nort/training`) with Local
  Game and Play Online (`/training/local`, `/training/online`). The mode's
  options are added to the mandatory ones in `startSetup`, so the game is
  an ordinary game with `TrainingFieldsOption` (hidden) on. Northgard's
  mode deals two random core clans; the setup screen shows only colors and
  First player (`optionShown`), and validation wants exactly two players.
- `training.scala`: `Training` (tiles, grid, building supply and costs,
  scoring, what each card can do), `Drill` (the seven Action cards),
  `TrainingExpansion` (setup, turns, Refresh scoring, combat) and
  `TrainingEvaluation` (bot heuristics, used by both bots).
  `Game.modules` is just `TrainingFields`; `game.training`,
  `game.hiddenTiles` (face-down tiles, drawn with the `tile-back` image) and
  `game.drills` (each player's cards, face up or down) hold its state.
  `unitLimit` is 10.
- It reuses the base Move (`MoveStartAction`, `MoveEffect`), retreat
  (`RetreatAction`) and building plumbing; `FightStartAction` is intercepted
  for its own combat (`TrainingFightAction` .. `TrainingResolveAction`).
- The player panels show VP, units, resources, what a Refresh would score
  for them and the face-up card count.
- Headless: `NORT_TRAINING=1 NORT_PLAYERS=2 sbt "runMain nort.Host"` plays
  training games (`NORT_TTRACE=1` prints every bot choice). On 2026-10-05,
  Hard beat Easy in 29 of 50, median 473 steps, no serialization errors.
- Action cards: `card/training/<color>-<card>.webp` and `<color>-back`.
  The fronts are cut from the designer's print file (pages 37 to 50 of
  "Northgard UH cards 65x100 FACE EN.pdf", 2026-12-13) by
  `nort/tools/training-cards.py`: yellow and green are the printed ones;
  blue, red, purple and orange are the yellow ones recolored to the colors
  of the earlier cards (the background, ring and dark ground in it shifted,
  the icons and axes kept). The file has no backs, so the backs are still
  the one back from the Tabletopia screenshots the owner sent on 2026-10-06,
  recolored. `DrillCard` draws a player's card (its back while
  face down) at `styles.drillCard` size; on your turn they are the choices,
  otherwise `DrillInfoAction`s in the action pane. See Interpretations in
  `RULES.md`.

## Uncharted Horizons: Sea module (Raids, 2026-10-05)

- `sea.scala`: `RaidCard` (the 24 cards from the TTS mod 3597126237, images
  `card/raid/`), `Raid` (a Port's card, owner, units on the slots and years),
  `RaidKept` (an action waiting for the next Harvest or Start of Year) and
  `SeaExpansion` (priority -6, before every other module: its Raid phase must
  come before the Creature phase, which Wastelands, Wilderness and Creatures
  catch). Module `Sea` in `options.scala`; game state `raidDeck`, `ports`,
  `raids`, `raidKept`, `raidSteps` (per-year guards), `raidExplore` in `game.scala`.
- Beach tiles: four map cells, `Tiles.beach` (`beach-port`, `beach-sea`,
  `beach-wing-w`, `beach-wing-e`), cut from the rulebook's picture by a
  script (the art is upscaled; the port's top edge was filled in). On
  2026-10-06 the four pieces were put back together, scaled up 1.21 times so
  the wings fill their cells and the dashes match a map tile's, and cut again
  (the top of the filled-in edge cropped off); masks and grid redone. A side
  that no area owns is sea: `TileSpec.areaOn` gives None there, `Board`
  joins nothing across it and `frontier` offers no spot beyond it. The
  wings each have two areas (`n` along the top, `w` or `e` along the outer
  side), split by the dashes to the outer top corner; they are not part of
  the Port territory. `tile-masks.py` leaves the sand beyond the shore's
  dashes out of every Beach mask (the sea grows up to the dashes), and
  writes `<tile>-sea.webp` for `BorderLines.java`, which makes the shore's
  dashes borders between each land area and `"sea"` (by what lies across
  each dash); `drawMap` colours only the land side of those.
  They are placed when `TilePlacedAction` of a first-round setup tile goes
  through (`beached`), turned so the sea is away from the starting tile.
  `tile-masks.py` handles them (`BEACH`: the land only; sea and
  transparent parts left out); `beach-sea` has no area and no grid entry.
- Hooks: `FactionState.units` and `Game.reserve` count the raiders,
  `Game.strength` adds the Port's +1 (`SeaExpansion.defense`, listed by
  `FightPoints` and the combat log), `MapExpansion.destinations` adds
  `sailing` (Port to Port, cost 2 with `SailOnFromPort`, else the moves left; `MoveCostLabel` says "by
  sea"), `explorable` takes open neutral territories while `raidExplore`,
  and `BoldMove` gives 2 fame per won combat in `CombatResolveAction` and
  `CreatureResolveAction`.
- The Raid phase is caught at `CreaturePhaseAction`; the Harvest cards at
  `AfterHarvestAction`; Elder's Wisdom's extra card at
  `RevealDevelopmentsAction`.
- Map drawing (`ui.scala`): each Port's Raid card on its sea cell, the
  raiders (with a count) on its left in their first year and on its right
  in the second. The court strip shows the Raid cards on the Ports and the
  kept ones; the player panel counts the units raiding.
- `NORT_SEA=1` makes the headless host always use the module.

## Uncharted Horizons: Development cards and map tiles (2026-10-06)

- Options: `HorizonsDevelopments` ("Development cards" group, listed right after
  "Ban card draw developments") shuffles the 5 Early and 8 Advanced cards
  (`Cards.horizonsEarly`, `Cards.horizonsAdvanced`) and the Mountaineer and
  Sailor Achievements into the decks (`StartAction` and the `Shuffled...`
  actions in `game.scala`). `HorizonsTiles` ("Map tiles" group, right after the
  Central tile choice, in `wastelands.scala`) adds `Tiles.horizons` to the map
  tile pile (`FirstPlayerAction`). Both work without any module.
- Effects: `horizon-devs.scala` (`HorizonDevsExpansion`), reached from the end
  of `NewBloodExpansion.playable` and `resolve`. It is first in
  `Game.expansions` (always on) so it can catch `MoveStartAction` (Explorer),
  `FightStartAction` and `CreatureFightAction` (Forged for War) before the
  modules; it also handles `MayDrawAction` now (it was New Blood's), which the
  "then you may draw 1 card" cards use. Rule choices are under
  Interpretations in `RULES.md`.
- Images: `card/dev/<id>.webp` and `card/achievement/{mountaineer,sailor}`
  (sheet `241` of the TTS mod, 8x2, resized to 412x635 like the clan cards);
  `tile/horizon-{1,2,3,4,bridge}.webp` from the five tile textures by
  `nort/tools/horizon-tiles.py` (crop, colours brought closer to the other
  tiles, the Bridge's cliffs recoloured to the Wilderness orange). Masks, grid
  rows, border dashes and icons were made with the usual tools;
  `tile-masks.py` has the Bridge in `ORANGE`, two `BARRIERS` lines across the
  bridge's ends and manual `ICONS` for the lore stones (only the five new
  tiles' grid rows were added: a full rerun changes other tiles' masks slightly).
- The Bridge (`horizon-bridge`): areas `n` and `s` (the cliffs) and `m` (the
  valley, sides E and W); `wall(n, m)`, `wall(m, s)` and a regular
  `border(n, s)` for the bridge, so the cliffs are adjacent and the valley is
  reached only from the E and W sides. Its n-s border has no dashes, so no
  fame-border line is drawn there.
- `NORT_HORIZONS=1` in the headless host turns both options on; 35 bot games
  (Easy and Hard) played every card without errors.

## Map drawing: territory colours and free ground

- Each territory is tinted with the colour of the player who controls it
  (`UI.tintOf`: yellow and green strong, red and blue medium to light, as the
  owner asked), gray once invaded (more than one clan present, or a creature
  fight declared there) and pink (`game.battle`) while its fight is resolved,
  like Root's red cloud. `game.battle` is set when a fight starts
  (`FightStartAction`, `CreatureCombatAction`) and cleared by
  `FightOverAction`, which wraps the fight's continuation, and by
  `CombatsAction`.
- The tints are the area masks in `tile/mask/`, filled with the colour and
  turned with the tile (`UI.tint`, made once per tile, area, turn and colour).
  Units, buildings, numbers and tokens are drawn above them. The masks come
  from the art: the borders are roads with white or yellow dashes, and
  `tools/tile-masks.py` grows each area from its sides, number and building
  spaces by a watershed on the dash density. The resource icons (found by
  their white rim or apple red; hand-placed in `ICONS` for the photo tiles)
  are cut out of the masks, so they show untinted. All 35 tiles were checked
  by eye. Red's tint is a dark red (brownish over the grass) so it stands
  apart from orange.
- Closed territories that give fame at the Harvest (no Wolf creature) and are
  controlled by one player have their border dashes redrawn in that player's
  colour (`UI.lineOf`, opaque, the same shade as its names and tint since 2026-11-10). Where two such territories of different
  players meet, the dashes alternate between the two colours; a Rough border
  also gets a dotted yellow line (dark-rimmed dots) on each side of its dashes
  (white when one of the colours is yellow). The dashes are vector data in `nort/lines.scala`
  (each a bent bar: three points of its centre line and its width, ordered
  along the border), generated from the tile art and masks by
  `java haunt-roll-fail/nort/tools/BorderLines.java [--check DIR]` (run from
  the repository root; needs ImageMagick; `--check` draws what it found per
  tile). `UI.lineImage` draws a border once per tile, turn and colours at
  half size. A few junction stubs and dashes on busy art aren't found and
  stay white; the Wilderness walls (orange lines, lake, peaks) aren't
  redrawn. Walls with a territory on each side (the Peaks, the Poisonous
  Swamp's four corner lines, `start-5-wall`) get solid rails on both sides of
  their orange line when a side is controlled (`UI.wallImage`, yellow, white
  when a side is yellow), traced by the same tool into `BorderLines.walls`.
  The rings around the Wastelands' impassable middles (`RINGED`) have a
  territory on one side only and get none; the Lake's and the Poisonous
  Swamp's middle walls have no line on the art.
- Resource icons: `nort/icons.scala` lists each tile's icons (centre and
  radius), found as the holes in the masks by
  `java haunt-roll-fail/nort/tools/ResourceIcons.java` (the Peaks' wood isn't
  cut from their masks, so the tool adds it by hand). `UI.freeSpot` treats
  them as obstacles (covering one costs more than hanging over another
  territory), and `UI.iconImage` cuts each icon from the tile art (where no
  mask covers it) to draw it again over all the pieces. Rerun the tool after
  regenerating the masks.
- The layout has the map on the left and the player panels, log and action
  pane on the right (the request on 2026-10-05; an earlier session had
  mirrored it with the log on the left). The ultrawide `layout` override puts
  the log on the far right. `layoutKey` was bumped to drop layouts cached in
  the browser.
- Both are player settings under "Interface" (in-game menu or the main
  menu's Settings), like Root's Clearing Rule: `TerritoryColorSetting`
  (Show / Fights Only: just the gray and pink / Hide) and
  `BorderColorSetting` ("Fame Borders": Show / Hide), in `nort/meta.scala`
  (`settingsList`, `settingsDefaults`), read in `UI.drawMap` through
  `callbacks.settings`. They're stored per browser (`nort.settings` in
  localStorage) and redraw the map when the dialog closes.
- Warchiefs are the size of a warrior figure and Kaija's round token matches a
  warrior's height. Both stand a little apart from their clan's figure on open
  ground. Creatures go on the territory's most open ground (`UI.freeSpot`,
  using `TileGrid`). The cost order is: off the map or out of the territory,
  then covering anything drawn (figures, warchiefs, Kaija, buildings,
  territory numbers, other creatures), then resource icons and building
  spaces (clutter 9, cubed), then busy art. Very small territories still get
  crowded.
- The Kaija and Scorched Earth tokens are round with transparent corners.

## Bots (2026-10-05)

The setup screen offers "Easy" (`BotXX`, random) and "Hard" (`BotHard` in
`bot-hard.scala`) for every clan; Easy stays the default, and the Automa
always plays its own cards.

- **How Hard decides.** The framework explodes every choice into complete
  actions (which card, which units from where to where, which building on
  which space, which tile at which spot and turn). `HardEvaluation` scores
  each by trying it on the live game for a moment (`trying`/`gain`: units,
  buildings, Kaija, the warchief and the clan's resources are put back right
  after; tiles go through `Board.withPlaced`) and valuing the position, in
  hundredths of a fame point (`value`): each controlled territory's
  resources, closed-territory fame, Altars and Forges over the next (at most
  three) harvests, free building spaces; progress towards three closed
  territories with large buildings (`strongholdValue`); units, Kaija and the
  warchief; resources; the coming Winter (an Unrest card is −5 fame); open
  territories to explore from; and the risk of losing each territory to the
  enemies near it (`risk`). Opponents' values count against it
  (`total`), the leader's more, so it attacks a clan close to winning.
- **Defending (2026-10-06, after a Hard Boar gave up an Altar of Kings in a
  game against a person):** `risk` combines the chance of holding against
  each enemy separately (it used to look only at the biggest neighbour, so
  against a 10-unit army across a Rough border it saw no point reinforcing
  against the 4 units that actually attacked); `threat` halves groups that must cross a Rough border and counts groups two
  territories away at 0.4, so a valuable territory behind a weak border is
  reinforced before the enemy arrives; and the bot's own units that are
  attacking somewhere (while a move is tried) no longer count as a threat
  to the territories around them (that made a one-unit attack into a strong
  territory look good). Who stands where is cached per position tried
  (`figuresIn`). Checked on that game (`debzugijnjctkruj` in `hrf-games`):
  at each of Boar's three moves that weakened the Altar, it now moves units
  into the Altar's territory instead. A/B against the previous Hard bot
  (core game): 29 of 50 two-player games, 9 of 30 three-player games (within
  noise of even). A version that also made attacks likelier on valuable
  territories (up to 85%) protected the Altar too but was too defensive: 39 of
  100 two-player games, so that part was left out.
- **Fights** use the exact odds of the two dice (`HardCombat`: the attacker
  picks "1 point or 1 casualty" before the defender rolls, towers add
  casualties, ties go to the defender), for attacking, food spent, the face
  chosen, and creatures (`creatureWin`).
- **Turns:** each card in hand is valued by what its effect would gain now
  (`effectGain`: the best recruits, moves, build, or a sample of three tiles
  from the pile for Explore); Wait, Replace, Remove and Upgrade are valued
  against that (upgrades nearly always win when 3 lore is there); Pass is
  worth the pick it keeps from the others (every player takes a Development
  card when passing, so only the gap between the best card and the one left
  after the players still playing have taken theirs, times the chance one of
  them passes before the bot's next turn, judged by the cards they hold) and
  the first player marker, less the cards left in hand, which are discarded
  unplayed. Until 2026-10-12 it was worth 30% of the best card, which made a
  Hard Boar pass in year 1 with Move and Explore in hand (Discord). Development
  picks count printed fame plus what the card does in the years left;
  Achievements count what they would score now.
- **Replace, Remove and resources** (2026-11-04, from Clan against
  Fjord, two Robotos bots against two players): the
  bots passed with Build and Explore cards they had no room for, ended with
  8 or 9 lore and 15 to 20 wood, and never Replaced or Removed a card, while
  the humans Removed their weak cards 7 times and traded 6 times. Now a card
  drawn is worth what the bot's own draw pile (or discard pile, once it is
  empty) holds (`drawValue`: half the card's value played now, capped at 3
  fame, half its general `utility`), Replace and Remove draw that
  (`replaceGain`, `removeGain`), and Remove also gains what the deck gains in
  the years left without the card (`thinValue`: an average card in its place,
  less for a card that does nothing now; not below a hand's worth of cards).
  Pass counts the Replaces the lore could still make in hand. Resources are
  valued by tiers (`stockValue`, `needs`): what Winter, the free building
  spaces and the clan upgrades left need, less the coming harvest, at their
  full value, the rest at what they score at the end (`surplus`, a third of a
  fame); spending lore (`spendCost`) costs the surplus first. An upgrade's 3
  lore costs at most 40 each. A territory's production is valued the same
  way for the bot itself (`productionValue`): once its stock and the coming
  harvest cover what it can use, the years that spare stock lasts get about
  80% of the surplus value per resource instead of 45 to 55, so it stops
  building Woodcutter's Lodges with 10 wood in stock (2026-11-06). In 25
  three-player core games the old bot built 17 of 105 Lodges holding 6 wood or
  more (4 at 10 or more), the new one none of 79; A/B (new bot in seat 1 of 60
  three-player core games against an all-old control) 19 wins each. A/B against the bot from before (JVM host,
  `NORT_TEAMS=0`, all modules at random): even in two-player games (51 of
  100) and in three and four players (see the PR); the new bot Removes three
  times as often, Replaces less, trades and builds more and passes with cards
  in hand less often. Robotos is the same bot, so it plays the same way.
- **Trades** (`tradeValue` in `bot-hard.scala`): a harvest, teammate or Bonfire trade counts towards the
  Trading victory card only when it pays off by its resources alone (it buys one the clan is short of,
  `short`, and is worth more than what it pays), when it pays only with resources beyond what the clan has
  a use for (`spare`, from `needs`; 2026-11-11), or when it wins the game. Before 2026-11-10, every
  trade was a step towards the card, so in a team game with it the bots traded resources away and straight
  back, giving up what they needed (Stag: 3 wood for lore, wood and 2 lore for food, 3 food for lore).
- **Strategy notes it follows**, from the BoardGameGeek strategy forum (read
  through the `api.geekdo.com` JSON API, since the site's pages refuse
  scripts): most games end with three closed territories holding large
  buildings, so large spaces and closing territories matter; an attacker
  with equal strength wins about a third of the time, so it attacks with an
  edge or spends food; clan upgrades are almost always worth it; a clan
  short of resources builds a Food Silo or Woodcutter's Lodge first; Forges
  early; an attack waits until the defender has passed unless it is worth a
  lot; creatures are steered towards the other players and away from its own
  units (the "Dealing with Creatures" thread: `creatureSpot`, for a tie in the
  Creature phase, More Creatures and the Ancestral Graveyard). A tie in the
  Creature phase goes first towards the human players it is against
  (`creatureMove`: the territory fewest steps from their figures, then the
  most of them on and around it; asked for on Discord on 2026-10-12, as the
  Automa's creatures head for the player). Bots are told apart by the hidden
  `BotClanOption` (`BotSeatOption` in Adset) that `Meta.botOptions` adds for
  every bot seat (`game.human`); in older games only Robotos counts as a bot.
  Nothing is
  taken from the Automa's cards (`automa.scala`); the territory valuation
  only covers similar ground to their priority lists (resources, buildings,
  closed territories, spaces, nearby enemies).
- **PC version** (2026-11-12; the Robotos bot never left its three starting
  territories): an Explore there scouts, so `exploreGain` values the best
  territories in `PCExpansion.scoutable` (`scoutValue`: the fame, Lay of the
  Land and Raven's resources, Stag's and Boar's bonuses, and the territory
  opened to its moves), and `ScoutAction` gets the same. A Move into a
  territory with an aggressive creature (the PC version, Fan creatures) is
  valued as the fight it starts: the territory, the creature's fame and the
  hunting step only with the win, less the units it is likely to lose. The
  Town Hall comes first (`hallValue`: -2500 without it, as the clan is out at
  the end of the year; a few figures there), and `risk` counts the Wolves,
  Draugr and Myrkalfar next door, which move and attack, with the hall's
  stake. In 2-player bot games against Robotos the Hard bot lost its hall in
  year 1 or 2 in 5 of 6 games before, 4 of 8 after (Robotos is the only clan
  the creatures leave alone, so every Wolf goes for the other one).
- **Alternative victory** (2026-10-06): `victoryProgress` measures how far a
  clan is towards each card in play (0 to 1, from the map, its resources, or
  the validation counts), and `victoryValue` turns that into position value:
  Thane needs one Map Control and one Wealth card, Jarl all of them, and a win
  is worth as much as the three territories. Opponents' progress counts
  against the bot, so it attacks a clan close to its cards. Actions that add
  a validation count get the step it is worth (`victoryStep`: a building,
  a trade, removing or upgrading a card, a fight, closing territories by
  exploring, a creature killed).
- **Expansion choices** (2026-10-06): Ox's Ancestral Equipment (taking a
  token, and spending one in a fight by the odds it adds), Liv's Cunning and
  rerolls (Liv's and Ox's token 3, from the exact odds of the face kept
  against a new roll), Kobold and Kobold Camp exchanges, Jötunn Blainn,
  Mimirsbrunn, the Gate of Helheim, Vedrfolnir, the Geysers, every Event
  choice, the Sea module's Raids (drawing, picking and sending, completing or
  continuing, and each Raid effect), the other New Blood clans' choices,
  Bribery, Annexation and Brand's retreats. A choice that only goes on to the
  next step (Done, "Take no token", "No Raid") is worth 0, so the real options
  must beat it. Fame counts in the position value, so trading resources for
  fame is weighed properly.
- **Unvalued choices:** anything else falls back to the Easy bot's random
  choice; failures to value are logged (`HardEvaluation.failed`), and
  `NORT_UNVALUED=1` in the JVM host prints, after each game, the action
  classes the Hard bot left unvalued so far. With every module on, nothing is
  left but the order of Creature fights (it doesn't matter).
- **A/B test of the 2026-10-06 changes** (two-player JVM games, the new Hard
  in the first seat against the Hard bot from before): with every module on,
  25 of 50; core game only, 24 of 50 (no regression); Alternative victory
  only, 39 of 70 (56%, within noise of even). So the choices are now made on
  purpose rather than at random, but the gain in strength isn't measurable
  yet; only 1 of those 70 games ended by an Alternative victory, the others
  on fame. The A/B harness was a scratch `ABHost` (a copy of `Host` whose
  first seat plays `BotHard` and the others a renamed copy of the older
  `bot-hard.scala`); it isn't in the repo.
- **Testing:** in the JVM host (see How to build and test), `NORT_HARD=1`
  makes the first seat Hard and the others Easy (wins print as `HARD WON`),
  `NORT_HARD=all` makes every seat Hard; `NORT_CORE=1` plays the core game
  only; `NORT_PLAYERS=n` (with `NORT_BATCH`, `NORT_TIMES`) sets the player
  count and number of games; `NORT_TRACE=1` prints each Hard choice with its
  best alternatives (and the hand's card values before a Pass);
  `NORT_TIMING=1` prints decisions over 300 ms; `NORT_UNVALUED=1` prints the
  actions it left unvalued; `NORT_HUMAN=1` makes the last seat count as a
  person (`game.human`) and the others as bots.
- **Results (2026-10-05, JVM host):** Hard in the first seat against Easy bots
  won 25 of 25 three-player core games, 20 of 20 four-player core games, and
  40 of 40 games with random modules and 2–6 players. In all-Hard games the
  attacker won 83% of fights (Easy attackers: 35%). Easy is close to random,
  so this shows a big gap, not how hard Hard is for people. Its slowest
  decisions take about 350 ms on the JVM (choosing a setup tile was 5 s until
  `setupPlacement` stopped valuing the opponents; Explore values only the
  bot's own position for the same reason).

## Adset (2026-10-06)

The owner's "Northgard Adset" rules, a free-for-all with a clan draft. It is its
own meta, `nort-adset` (`MetaAdset` in `adset.scala`), opened by the "Adset"
button on the Northgard main menu (`Meta.linkedModes`, rendered in
`metaMenu` in `hrf.scala`; `menuAbout` puts the rules summary at the top of
its menu). Its menu has Local Game (pick 2-6 players) and Play Online.

- **Players are seats.** `Seat(n)` ("Player #n", written `P1`...) extends
  `Player`, like Faction; `nort.F` is `Player`. `Game(players, options)`:
  `setup`, `factions` and `seating` are the clans, filled in as they are
  drafted (seat order); `ptf`/`ftp` map seats and clans (identity without
  Adset). `loggedPerform` sends a clan's Asks to its seat, `info` and the UI
  map the seat back (`factionStatus`/`seatStatus`, `factionElem`).
  `BotAdset` plays the draft at random (it shuffles the choices: the
  bots' sort keeps equal choices in order, so without that it always took
  the first, the standard central tile and Wilderness), then hands over to
  the clan's Easy or Hard bot.
- **Options:** game length, victory conditions, Warchiefs and Sea are
  optional; "Wilderness or Wastelands" (`AdsetLands`): the second seat
  chooses (3+ players), Wilderness, Wastelands or Neither (2-player default).
  Creatures and `HorizonsDevelopments` are always added (`MetaAdset.always`).
  Assets load as if every clan, Wilderness, Wastelands and central tile could
  be in play. In-game choices become options with `game.addOption`, which
  recomputes `modules` and `expansions`.
- **Flow** (`AdsetExpansion`, first in `expansions`): the core setup runs to
  the starting decks (none yet), then seats are shuffled, the 14 clans are
  shuffled and players + 2 drawn (5 with two players), the regular tiles
  shuffled and 3 dealt per seat (`seatTiles`), the first seat bans one,
  Wilderness/Wastelands, then the central tile (third seat, second with two
  players: standard, the Wastelands centrals (not the Den with Wilderness)
  or the Wilderness Great Lake), then `ShuffledTilesAction` as usual. Round 1
  from the last seat: `AdsetPickAction` (with two players the second seat
  then bans one more), `SetupPlaceAction(1, $(clan))`; round 2 the same with
  the second tile (`adsetNext` says where to go on). Then the starting decks,
  the first seat begins (`FirstPlayerAction` doesn't reshuffle the tiles),
  Wilderness/Wastelands shuffle their Environment tiles in, and at the first
  `StartYearAction` the leftover tiles go to the bottom (`leftovers`).
- **Draft look:** the ban, the pick and "Clans in the draft" show each clan as
  the clan picker does (`AdsetExpansion.clanTile`: emblem, name, "i" button;
  emblems are `MetaAdset`'s extra `clan/` assets). The UI's `convertActions`
  override sends a tap on the "i" (`AdsetClanInfo`) to an overlay with
  `Meta.factionInfo` instead of choosing the clan.
  Until it picks its clan, each seat sees its three map tiles under "Your
  map tiles" (`AdsetTileInfoAction`), and the map shows from the central
  tile on (`makeScene` in `ui.scala` draws with no clan state yet).
- **Testing:** `NORT_ADSET=1` in the headless host and ReplayCheck plays
  Adset games with random Adset options.

## Robotos, the cheating bot (2026-10-06)

"Bot / Robotos" on the setup screen (after Easy and Hard) is the Hard bot
playing by other rules, as the owner asked: no Winter costs, creatures ignore
it, and one more unit with every Recruit (on top of Training Camps and the rest).

- **Where the rules live:** the game has to know, since undo, loading and the
  other players' browsers rebuild it from its actions. `startGame` in
  `hrf.scala` asks the game's `Meta.botOptions` for options that follow from
  its bots, and Northgard's adds a hidden `RobotosOption(clan)` (options.scala;
  in `hiddenOptions`, so never on the setup screen) for each clan set to
  Robotos. `game.robotos(f)` checks it. Online games record their bots in the
  lobby, so every client derives the same option.
- **The cheats:** `EventsExpansion.winterCost` is (0, 0) (the player panel's
  Winter line shows "nothing"; the log says "pays no Winter costs
  (Robotos)"); `TrainingCampsAction` in `map.scala` adds the unit where it
  recruited first; `CreaturesExpansion.destinations` avoids territories
  with its units (a creature goes there only when no other territory is
  open, since it must move if it can, and its units count for nothing), and `RobotosExpansion` (robotos.scala, first in
  `game.expansions` when a Robotos clan plays) cancels what a creature does
  when it appears or moves where it has units (any creature, any module).
  A creature already in its territory (one appearing on a lair it explores)
  blocks nothing there either: `hostileIn`, `bearIn`, `wolfIn`, `koboldIn` and
  `ghostIn` in `game.scala` are false where it has units (`robotosIn`).
  It also draws one more card each year (the year's `DrawCardsAction`), gets
  1 more combat point when it attacks, clans or creatures (`map.scala`,
  `creatures.scala`, listed as "Robotos" in the fight info and the log),
  starts with 2 more food and 2 more wood, places 5 units in each setup
  placement instead of 3 (`MapExpansion.robotosSetup`; the warchief and Kaija
  count among them), has 25 units instead of 14 (`game.unitLimit(f)`), and
  upgrades for 2 lore (`game.upgradeCost`).
- **The tag:** its player panel shows "(Robotos)" beside the clan name;
  tapping it lists the cheats (`RobotosInfo` in `ui.scala`, the list is
  `RobotosExpansion.cheats`).
- **The bot:** `BotRobotos` is `BotHard`; the Hard valuation reads
  `game.robotos` (no Winter need, no creature penalty or lair penalty, one more
  unit per Recruit, 1 more combat point attacking, cheaper upgrades), so it plays its cheats out, and Hard opponents judge it
  rightly.
- **Tested:** `NORT_HARD=robotos` in the JVM host puts Robotos in the first
  seat and Hard bots in the others (wins print as `ROBOTOS WON`; the summary
  counts `robotos-winter`, `robotos-recruit`, `robotos-ignored`). Three-player
  games with creatures: Robotos won 17 of 20 with the first three cheats,
  24 of 25 with all of them. `ReplayCheck 6 hard` with
  `NORT_HARD=robotos`: no mismatches.
- **Adset (2026-10-10):** "Robotos" is also a bot for an Adset seat
  (`MetaAdset.getBots`). Its clan is known only after the draft, so
  `MetaAdset.botOptions` adds a hidden `RobotosSeatOption(seat)` instead, and
  `game.cheaters` (now a var, `computeCheaters`) takes the clan each such seat
  drafts, recomputed in `AdsetExpansion.assign`; `RobotosExpansion` is on from
  the start when a seat has the option. The seat drafts at random, like the
  other Adset bots, then plays as the Hard bot (`BotAdset`). `NORT_ADSET=1
  NORT_HARD=robotos` in the host makes the first seat Robotos.

## Card editions (2026-10-22)

- "Card edition" on the setup screen (and in Adset): `FirstEdition` or `SecondEdition` (`EditionChoice`, default
  `EditionChoice.default`). Old games have neither and play the 1st edition, so nothing about them changes.
- `CardVersions.all` in `nort/editions.scala` lists the cards another edition (or fan content) prints differently:
  the card replaced, the option turning the version on, and the version's `CardInfo` (name, image, effect, text).
  `ClanCard`, `StartCard`, `Development` and `Achievement` get `info` through `CardVersions(this, printed)`.
  To add a version: one entry, its image under `webp2/nort/images/` (clan card images under `card/clan/` are picked
  up as assets and menu images automatically), and an option if no existing one fits. New effects need their
  `playable`/`resolve` cases and a value in `bot-hard.scala`.
- `CardVersions.options` is global state: the `Game` sets it on creation and in `addOption`. It is fine with one game
  per page and the JVM checks (one game at a time); a future tool running several games at once would need it per game.
- `nort/host.scala` picks an edition at random, so bot runs cover both.

## Lion Kingdom, a fan-made clan (2026-10-24)

`Lion` in `game.scala` (named "Lion Kingdom", `Meta.factionName`), rules in `lion.scala` (`LionExpansion`, module
`LionKingdom`, turned on by `computeModules` when the Lion plays). Lords are `game.lordSpaces` (tower spaces),
pruned by `LionExpansion.cleanup` after moves, fights and retreats; their combat points go through
`NewBloodExpansion.pointParts`, Hildegard's lore through `afterCombat` (`game.hildegard` set at
`CombatResolveAction`). The Chapel is a `Building` outside `Building.all`, added by `MineralsExpansion.buildings`
and gated by `LionExpansion.allowed`. The Lion's own deck comes with the hidden `LionOwnDeck` every new game gets (or the old `LionStartingDeck` option)
(`LionExpansion.starting`). Art from `tools/lion-art.py` (the video game's emblem and Hildegard icon from the Northgard wiki are its sources in
`webp2/nort/images/expansion/lion/`; Hildegard's map figure is `chief-lion-<color>`, so `Lion` is in `Warchief.pawns`). `NORT_LION=1` puts the Lion in every host game.
Faith (hidden `LionFaith`, 2026-10-28) is `Faith`, a `Resource` left out of `Resource.all` so no card or event offers it;
`FactionState.faith`, `Resource.of(f)` for the trades, `LionExpansion.upgradeResource` for the upgrades, `game.lionLords`
(set at `CombatResolveAction`, like `game.hildegard`) for the casualties' Faith, and the sixth ledger column (`styles.ledgerFaith`).

## Eagle Clan and Dark Vaettir, prototype content (2026-12-12)

Unpublished Kickstarter content the designers' side shared for feedback. The Eagle is a sixteenth clan like the Lion Kingdom
(`nort/eagle.scala`, `EagleExpansion` after `HorizonDevsExpansion`; effects reached through `BearBorderExpansion`'s fallback; the
Eagle Clan card's Explore sets `game.eagleExplore`, read by `explorable` in `nort/map.scala`, and `ExploreTurnAction` adds the
adopted territories' fame and the clan power). Grif is a round portrait (`chief-eagle-<color>`), as no cut-out tool was at hand.
The Dark Vaettir is a creature kind in `nort/creatures.scala` (`DarkVaettirOption`). `NORT_EAGLE=1` and `NORT_VAETTIR=1` in
`nort.Host`. Both count in ranked games and the Eagle is in the Adset draft (Garrett, 2026-12-12; `rankFan`, `unapproved` in
`nort/meta.scala`, `AdsetClansAction` in `nort/adset.scala`; `EagleExpansion` is on in every Adset game, as the draft picks the clans later). Rules and readings in `RULES.md`.

## Stoat Kingdom, a planned fan-made clan (notes, 2026-10-25)

Not built yet. The video game's second kingdom, Kernev (the Stoat Kingdom), would follow the Lion Kingdom's pattern, with
Chapels and Lord tokens. The owner's notes for it so far:

- Its Chapels generate fame at harvest (how much is still open), where the Lion's give lore in new games (`chapelLore`;
  fame in older ones, `chapelFame`).
- Its Lord tokens can move within its own friendly territory. The Lion's never move: they stay on their Defense Towers
  and only join fights from there (`lords`, `lordsNextTo`).
- Its Lord tokens work much like the Kraken Clan's High Tide tokens: placed in its territories, and much alike in what
  they do: they yield harvest gains in their territories and help defend them. The Kraken's are the model to
  start from: two tokens, placed or moved before or after a Kraken card in a territory it controls, back to the reserve
  when it loses the territory or a fight there; the Kraken Clan card and Knowledge from Beyond collect from their
  territories, and enemies fighting the Kraken there suffer 1 casualty (`resourcesIn`, `tideMoves`, `TideMoveAction` in
  `newblood.scala`, and the High Tide row on its player panel, `tideRow` in `ui.scala`). How many tokens, what they give
  at harvest and how they defend are still open.

In the video game the Stoat's Lords can move freely within its territory and the zones next to it (the Faith tree
entry Inland Protection), and its Forts are limited by the fame it has gained.

## Known simplifications and gaps

The status table and the Interpretations section in `RULES.md` are the full
list. In short:

- **Rule choices** for Kaija, Scorched Earth and many cards are listed under
  Interpretations in `RULES.md`; check them against the rulebook.
- **Scout Camp:** the redraw happens before the tile is shown on the map.
- **Defensive Strategy** prompts show who holds the card.
- **Assets checked against Tabletop Simulator (2026-10-04):** every core card,
  all 35 tiles (same orientation) and the tokens were matched by perceptual
  hash against the two TTS mods. TTS saves are fetched as described under the
  Warchiefs module (`GetPublishedFileDetails`, BSON); mod 2847156187 has one
  image per card and 1221x2564 tile textures (front on top, the tile square
  about 1180 px from about (20, 35)); mod 2838546142 has the digital card
  sheets (7x5) and the creature meshes. The missing 52nd
  card was Veiled Threats (Advanced, 2 fame: an opponent randomly discards 1
  card, or draw 1). TTS has green starting cards as photographed scans; ours
  are the blue digital art with the ribbon recoloured to their green. Tiles
  31-33 and start-5 were replaced by the sharper TTS scans, aligned to the old
  crops so the tile data still fits (tile-31's photo was slightly skewed).
  The TTS creature miniatures (OBJ meshes, tinted beige / brown / dark
  brown; Kaija and the Brown Bear share a mesh) were rendered and tried on the
  map; the owner preferred the round tokens cut from the card art, so those
  stay.
  TTS mod 2847156187 also has the seven core warchiefs as standee portraits
  (Figurine_Custom, 259x432 PNGs). They are the map figures of those
  warchiefs (2026-10-05): `nort/tools/warchief-portraits.py` scales each one
  onto a 512x512 canvas with an outline in each player color and a white rim
  (`token/unit/chief-<clan>-<color>.webp`, loaded only for the clans in play),
  and `Warchief.figure` picks the image. New Blood has no standees, so its
  warchiefs (and Brok, `chief-brok-<color>`) are pawns made like Hildegard's:
  the video game's unit renders on the Northgard wiki (Surtr-Icon, Eitria icon,
  Brok icon, Kàra-icon, Mielikki model, Torfin icon, Eir icon, Andhrimnir-model,
  101 to 150 pixels wide, kept in `expansion/warchief/`), their half transparent
  ground shadow left out, scaled to 370 pixels tall and outlined like the
  portraits (`nort/tools/warchief-pawns.py`; `Warchief.pawns`). They were round
  tokens of their head until 2026-10-24, then for a day cut out of the clan
  cards' art with rembg's BiRefNet model (in that script's git history). The Automa's Leaders are its white (Leader 1) and black
  (Leader 2) miniatures, cut from the components photo on page 2 of the
  Uncharted Horizons rulebook PDF in TTS mod 3597126237
  (`nort/tools/automa-leaders.py`, `token/unit/leader-<1|2>-<color>`); Tabletopia
  has no usable images outside a signed-in table. The old warchief figure
  (`warchief-<color>`) is a second warrior design: `Warchief.warrior` picks
  `unit-` or `warchief-` for each stack by a hash of the territory, clan and
  count, so it changes at random when units arrive or leave but is the same
  on every redraw and for every player.
- **Missing assets:** orange starting cards (orange is not in the box and uses
  yellow's).
- **Bots:** "Easy" is random (it favours upgrading); "Hard" plays to win (see Bots below).
- **Big territories** show their number on every area, but units are drawn
  only at the first area.

## What the 2026-10-03 playtest found

- All 35 tile overlays were checked (`tiles.scala` positions: number `x, y`,
  units `ux, uy`, building spaces). Many numbers or unit markers sat on a
  border or off the tile; tile-33's north number was in the wrong area. Fixed.
- A 3-player Local Game (Stag against two bots) through year 2, and a
  Bear/Snake game: tile placement and rotation, unit and building positions,
  fights (food, dice, towers, both sides wiped out), retreats, closing by
  exploring (+Stag bonus), harvest and winter matched the rules by hand.
- Bug fixed: the Unrest card's image name, which froze the client when a
  player took Unrest (`asset unrest not found`).

## Suggested next steps, in order

1. **Check the Interpretations in `RULES.md` with the owner** (they have the
   rulebook) and adjust.
2. **Board UI polish:** clicking anywhere in a territory; the very long
   separator lines in the log.
3. **The Hard bot:** tune it from what people find playing against it (see Bots).
4. **Uncharted Horizons:** Predator's Pride (2 years) still lacks its option to
   move two creatures twice each (Interpretations in `RULES.md`).
5. **Before each deploy**, run the replay check (`nort/replay-check.scala`)
   after changing actions, especially anything marked `Soft`, and the live games
   check (`live-check.scala`, see How to build and test), which loads every
   online game with the new code.

## How to build and test (in a cloud session)

- **sbt isn't installed.** Download it:
  `curl -sSL -o sbt.tgz https://github.com/sbt/sbt/releases/download/v1.11.2/sbt-1.11.2.tgz && tar xzf sbt.tgz`.
  Then `cd scala-js-dom-reduced && sbt publishLocal` once. Maven Central
  sometimes answers 429 (rate limited); retry after a minute, or put Google's
  mirror first in `~/.sbt/repositories` (`[repositories]`, `local`,
  `gcs: https://maven-central.storage-download.googleapis.com/maven2/`, `maven-central`,
  and the `sbt-plugin-releases` ivy line) and run sbt with `-Dsbt.override.build.repos=true`. If the launcher itself still gets 429 (it ignores that file), point coursier at the mirror:
  `~/.config/coursier/mirror.properties` with `central.from=https://repo1.maven.org/maven2` and
  `central.to=https://maven-central.storage-download.googleapis.com/maven2` (2026-11-08).
- **Client:** `cd haunt-roll-fail && SBT_OPTS="-Xmx6G -Xss4M" sbt -batch fullOptJS`
  (about 2–4 minutes). Commit only `hrf-opt.js`, `hrf-opt.js.map`,
  `hrf-opt/main.js` and `hrf-opt/main.js.map` from `target/`; restore or
  delete the rest of the churn (including `project/` and
  `scala-js-dom-reduced/` target files). Don't run `sbt clean`: it deletes
  committed `target/` files.
- **Bot games on the JVM:** make a separate project directory with
  `common.sbt` (change `%%%` to `%%`) plus `host.xsbt` as `build.sbt`,
  symlink the sources, then `sbt "runMain nort.Host"`. It plays 20 games with
  2–5 players and random colors, game lengths and victory options, and checks
  that every action and option serializes and parses back (with 2–6 players,
  random teams half the time with 3 or more). Leave
  out `vast/host.scala`, which doesn't compile. Problems show as
  `UNMATCHING WRITE/PARSE` in the output or as `nort/game-error-*.txt` files
  (delete them, don't commit them). With `NORT_UPGRADES=1` the clan upgrade
  cards start in every deck, so their effects get played (bots rarely have
  3 lore); run both ways. The summary lines list how often each card and
  power event happened.
- **Live games check:** in the same JVM project, clone `guarantee418/hrf-games`
  (`add_repo` it first) and run `sbt "runMain hrf.LiveCheck <its directory>"`.
  It loads every online game (Northgard, Adset and Root) with the code as it
  is now, the way a browser does, and prints `ok` or where each one stopped,
  then `games: <n> bad: <n>`. Games last played before 2026-10-07 already
  stopped loading (14 Northgard, 5 Root, as of 2026-10-24); a game that newly
  fails means the change would break it, as #180 did on 2026-10-12.
- **Replay check:** in the same JVM project, `sbt "runMain nort.ReplayCheck
  [games] [dense] [hard]"` (default 10 games) plays bot games with the host's
  random clans and options (`Host.batch`, so the `NORT_*` variables apply),
  records the actions as the browser journal does, and rebuilds the game
  from about 80 prefixes of them (`dense`: every prefix of the first 400) the
  way undo and loading do (`generateGameVoid` in `runner.scala`: write and
  parse each action, `performVoid` all but the last). It compares every field
  of `Game`, the `FactionState`s and the board placements (by reflection,
  `fingerprint`), and the pending choice, and prints `MISMATCH` with the last
  four actions and the differing fields, or `ok` per game; `failures: 0` at
  the end. `hard` seats the Hard bot first. A state-changing action marked
  `Soft` shows up here (replays skip it). On 2026-10-06 it passed 56 games
  (all modules, `NORT_UPGRADES=1`, `NORT_AUTOMA=1`, `NORT_CORE=1` with the
  Hard bot, and `dense`), and a fault injected into the rebuild (a skipped
  action, a changed fame) was reported.
- **Tile overlays:** to check tile data against the art, draw each area's
  number point, unit point and spaces on the tile image (Pillow:
  `pip install pillow`) with a 0.1 grid; that's how the 2026-10-03 fixes
  were made. The unit points (`ux`, `uy`) were then placed by a search that
  keeps the full size unit figure (300 px of a 948 px tile, with its count
  and Kaija inside its outline) clear of the resource icons (found on the
  art: they have a white outline), the building spaces, the territory
  numbers and the tile's other figures, as close as possible to the old
  point and inside the area; check a changed tile the same way. In a fight
  the clans' figures share that spot at a smaller size.
- **Browser driving:** a small Node server around Playwright that keeps one
  page open and takes `goto`/`click`/`text`/`screenshot` commands over HTTP
  makes step-by-step play from the shell practical. Option buttons with
  images (tiles, cards) have no text; click them by position.
- **Browser:** serve `/play` (from `index.html` with
  `<base href="http://localhost:PORT/hrf/"/>`) and `/hrf/*` (files under
  `haunt-roll-fail/`) from one small local server, and open it on
  `localhost`, not `127.0.0.1`. Playwright is installed globally
  (`/opt/node22/lib/node_modules/playwright`). The live site can't be opened
  from the sandbox browser because of the proxy's certificate; check it with
  `curl -H "Referer: https://games.clean5110.com/play"` instead.
- **Deploy:** merge into `main`, rebuild if `hrf-opt.js` conflicts (it
  always does when both sides changed client code), then
  `git push origin HEAD:main` and `git push origin HEAD:refs/heads/deploy`.
  The server picks it up within a couple of minutes. Get the owner's OK first.

## Code gotchas

- The colmat shorthands (`./`, `.%`, `./~`) have overloads for lists of
  pairs, so `l./(_._1)` on a `$[(A, B)]` doesn't compile. Use `.map`,
  `.filter`, or a two-argument lambda.
- `Die` and `Info` already exist in the framework; the Northgard die is
  `NorthgardDie`.
- Actions marked `Soft` must only return an `Ask` (see `CLAUDE.md`). In
  `map.scala` the soft ones are the tile, spot, move-from and move-to choices.
- Every expansion's `perform` must end with `case _ => UnknownContinue`.
- Everything inside an action must serialize: case classes and objects that
  extend `Record` (effects, `AreaRef`, `Spot`, `DieFace`, `Cap`, `Figures`).
  Tuples don't: use a small `Record` case class instead.
- A card's effect is resolved through `ResolveEffectAction`, so copied
  effects (Enemy Secrets, Stolen Lore, Legendary Heroes) work like played
  ones. Effects that ask for a choice must check for an empty list first
  (Stolen Lore crashed a bot game when the token move left nothing to copy).
- `pkill -f` with a pattern that appears in the same shell command line
  kills that shell too.

## Owner context

- The owner plays on a physical copy and on Tabletopia, and has supplied the
  rulebooks (core, Wilderness, Wastelands, New Blood, Uncharted Horizons) as
  uploads. The PDFs aren't in the repo, so `RULES.md` is the record.
- The repository is a public fork, so the images in it are public. The owner
  was told and went ahead.
- The owner asks to "merge and deploy" when they want things live.
