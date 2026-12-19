# Company of Heroes ("Tactics"): handoff

Company of Heroes: The Board Game, 2nd Edition (Bad Crow Games), meta `tactics`, URL `/play/tactics`, started on
2026-11-23 from the core rulebook (RulesPal) and the Tabletop Simulator mod "Company of Heroes - 2nd Edition" (Steam
workshop 2314664989), which has the Building Boards, the maps and the four books (Rulebook, Faction Guide, Mission
Booklet, Solo Rulebook as PDFs in its save). The owner's team playtests it for Bad Crow Games. `RULES.md` has the rules as
played and the choices made.

## State

- Playable: two players, any two of the five core factions, or team games of three to eight (3v3 on maps of three panels or more, 4v4 on maps of four panels or more, a faction taking a second seat, "Wehrmacht II"), Allies against Axis, or three on the 3 Way Free-for-all (RULES.md, Team games) (US Forces, Wehrmacht, British Forces, Soviet Forces, Oberkommando West;
  thirty core Commanders, six a faction, and the 44 expansion Commanders of the five factions with the Expansion Commanders option, and the Lost Brigades with theirs), on the Mission Booklet's six 2-panel core missions (the setup's
  Map choice, `MapChoice`, Moro River by default: Moro River, Across the Don, Between Two Rivers, Ardennes Forest, Frozen Lake,
  Road to Moscow, with Ice, the Cathedral and multi-hex Buildings on the Ardennes panels); Local (hotseat), Quick Game and Play Online, with
  an Easy bot. The setup's Rules choice: the Full Game Rules (every new game since 2026-11-24: Operations deck, Retreats,
  Assaults, Overwatch, firing arcs and Heavy Vehicle facing, multi-target Heavy Vehicles, HE Splash, Frontal Armor,
  destructible Buildings, Moro River's tank traps, and since 2026-12-09 Assaults on Barbed Wire and Tank Traps (the map's permanent ones too, always falling back),
  `AssaultDefenses`; `TACTICS_OLD_TRAPS=1` in `tactics.Host` plays without it, `TACTICS_FORCE=DefenseAssaultAction` prints how
  each ended) or the First Game Rules (and every game made before the choice). With the
  Full Game Rules, the twelve core Commanders (the Commanders choice, `DrawCommanders`, every new game since 2026-11-24): three drawn
  a player, tiers unlocked with XP, their call-ins (Priest, Easy Eight, Tiger, Assault Engineers, Osttruppen, Stormtroopers),
  Emplacements (MG Bunker, Pak 43), opening abilities and strikes, Smoke, drops and upgrades.
- The Damage Die is the 2nd edition's in every new game since 2026-12-09 (hidden `SecondEditionDie`, `game.faceDie`): its running man
  is black, a hit (`FaceRunner`, `face/facerunner`); older games roll the TTS mod's die, whose running man is green, a crit (`FaceSpeed`).
  `TACTICS_OLD_DIE=1` in `tactics.Host` rolls the old die. The Speed Dice icons keep the green `facespeed` picture.
- On the main `/play` menu since 2026-11-24 (`HRF.menuMetas`, its card in `topMenu` in `hrf.scala`). Its images are in
  `haunt-roll-fail/webp2/tactics/images/`, which the server serves as `/hrf/webp2/`; they were first committed to the repository root's
  `webp2/`, where the live site couldn't find them (404).
  No ranking.
- Tutorial (2026-11-25, "some new players need a tutorial"): "Tutorial" on the Company of Heroes menu (URL `/play/tactics/tutorial`,
  the core `tutorialMenu` Northgard's uses) teaches as the US Forces in two parts (`Tutorial.lessons` in `tutorial.scala`, all the text in
  one place; `Tutorial.groupOf`, the core `tutorialLessonGroup`). First Game Rules: how you win, the map and Control Points, a round,
  Maneuver and CP, Damage, Supply, playing on this site, and what the Full Game Rules add; then a practice game, US Forces against the
  Wehrmacht's Easy bot on Moro River with the First Game Rules, no Commanders, Short (`Tutorial.options`, the hidden `TutorialOption`),
  saved in the browser like the local games (kind `tutorial`). Full Game Rules (asked for the same day): Operations, Retreats, Assaults,
  facing, arcs and Overwatch, HE Splash, Buildings and defenses, Commanders, and where to go next; then its own practice game with the
  Full Game Rules and the Commanders (`Tutorial.fullOptions`, kind `tutorial-full`, URL `/play/tactics/tutorial/tutorial-full`). Each
  part's game is offered after its last lesson (`Tutorial.games`, the core `tutorialGames`, which by default is Northgard's one
  `tutorialGame`). A "Tutorial tip" above the choices explains each kind of choice (`Tutorial.tip`, `preinfo` in `ui.scala`),
  "Hide tips" turns them off (`tactics.tutorial-tips-hidden`), "Tutorial Lessons" under the action pane opens the lessons over the game
  (`TutorialLessonView`). The lessons' resource icons are in `Meta.menuImages` under their asset names (`res:<id>`), so they show in the
  menu as in the game.

## Files

- `board.scala`: `MapData`, a map's grid (its rows, one line a hex: terrain, the six edges' lines, tank trap, Control
  Point), neighbors, distance, line of sight, the edges a line of fire crosses, the Spawn Areas; `MoroRiverFirst`, the rows of
  the games made before the Map choice. `Board` answers for the game's map (`Board.current`, set by `Game`).
- `missions.scala`: the six missions' maps (`MoroRiver` ... `RoadToMoscow`), made by `tools/missions.py`.
- `game.scala`: factions, resources, damage dice, the units and their upgrades (`UnitType`: the five factions' boards, then the
  Commander units; new types go at the end of `UnitType.all`, which orders the units), actions and the rules (`Game`). The British,
  Soviet and OKW rules are unit traits (`builtBy`, `tierBuilding`, `strafing`, `captureMode`, `innate`) and the helpers `emplacements`,
  `conversions`, `buildersOf`, `carries`, `captures`, `evacuate`, `tierBuildingOf`.
  The Full Game Rules are `game.full` (the option `FullGameRules`): their state (`opsDeck`, `facing`, `assaults`, `retreating`,
  `splashes`, `shots`, `ruined`, ...), helpers (the "FULL GAME RULES" section: `inArc`, `heavyOptions`, `retreatChoices`,
  `overwatch`, `splashHexes`, `resolveFull`) and their own actions and `case ... if full` branches; the First Game Rules
  paths are untouched, so older games replay the same (checked: games recorded with the code before replay to the same
  final state). New First Game actions keep their old shape; full-only choices are new actions (`SetUpFacingAction`,
  `HeavyMoveAction`, `AssaultAction`, ...). The US Mortar's XP Splash upgrade is a second slot after the Munitions one,
  so recorded slot numbers keep their meaning.
- `brigades.scala`: the Lost Brigades (`Brigade`, 65 cards, the setup's `LostBrigades` option); their own abilities are in
  `commanders.scala`, their units (Elite Grenadiers, the Command Panthers) in `game.scala`, the cards cut by `tools/commander-art.py`.
  `TACTICS_BRIGADES=1` plays them in `tactics.Host`.
- `commanders.scala`: the Commander cards (`Commander`, their `Tier`s and `Ability`s), the free units, the strikes and the setup
  choice; their rules are in `game.scala`'s "COMMANDERS" section (`unlocked`, `freeEffects`, `commanderSlots`, `commanderPurchases`,
  `openings`, `queueFree`) and the cases after the "COMMANDER PURCHASES" comment.
- `ui.scala`: the map (tokens with health and status, Control Points and their flags, Sandbags, Spawn Areas), panels (laid out as
  Pincer's and Northgard's since 2026-12-04, `factionStatus`: each number under its icon in one table, Manpower, Munitions, Fuel, XP, the
  tier (a Building Board thumbnail, `boardicon/`), Control Points and VP (tappable: how the game ends, where VP come from), the next Supply
  Phase's income in green under them; each kind of unit a count under its token, hurt ones after a cracked heart; Commander and Lost
  Brigades underlined as tappable),
  the Building Boards and unit overlays. A tapped unit (or "About <unit>" under its open menu, as tapping your own unit picks its
  moves) shows its Building Board row (`row/`, by `tools/unit-rows.py`, `Meta.boardRows`; the Flak Gun the "Construct Flak Gun" part of the Sturmpioneers' strip, `PARTS`, `Meta.rowParts`; a Commander's or Lost Brigade's unit its
  card), where it is, its stats and its state (`squadInfo`), then its symbols read one by one for a beginner (`rowLegend`; the boards' symbols in `glyph/`, cut by `tools/unit-rows.py` with OpenCV inpainting the printed numbers out of the hearts and price circles and writing each number back, `Meta.glyphNumbers`); a vehicle carrying Infantry has the boards' Transport icon on its token
- The boards' symbols are used across the game (2026-12-03): `icon/<name>.webp` (cream badges made by `tools/unit-rows.py`'s `icons`, the hearts cut out bare by `hearts` for the map labels' `statImage`) for the damage types and Defense in the log (`Dmg.icon`, `diceNote`), the upgrades (`Effect.icons`), the unit list (`unitNote`) and info (`squadInfo`), the map's damage markers and the Icons legend; the LFG bot shows the faction emblems and option symbols (`tools/lfg-emoji.py`, `sidePicture` in `good-game/Lfg.scala`).
  (`status/transport.webp`), and its info and its passenger's name each other, tappable (2026-12-03, asked for).
- `tutorial.scala`: the Tutorial (`TutorialOption`, `Tutorial`: the lessons, the practice game, the tips).
- `bot.scala`: the Easy bot. `bot-hard.scala`: the Hard bot (2026-12-14, asked for with strategy from BoardGameGeek's forums): it
  values each choice in points on the game as it stands, trying the unit on the hex a move takes it to, with the real dice for the
  damage it would take and deal there, the Control Points it walks toward (round the rivers, `HardPaths`), focus fire, pins and
  purchases that counter the enemy; it won 92% of 560 headless games against Easy on seven maps (its header has the numbers).
  Made harder on 2026-12-19 (team focus fire, teammates splitting the Control Points, upgrades valued against the enemy's units,
  less caution): 70% of 640 games against the bot as it was, 98% against Easy; `HARD_OLD=focus,claim,upg` plays without them.
  `ironbotos.scala`: "Ironbotos", the Hard bot with cheats (asked for on 2026-12-14, after Northgard's Robotos): 2 more starting
  Infantry, 2 more Manpower, Munitions, Fuel and XP each Supply Phase and a free tier 1 Infantry squad each Supply Phase before
  the purchases (`IronFreeAction`); a seat set to it gets the hidden `IronbotosOption` (`Meta.botOptions`), so every client and
  replay plays by its rules (`game.ironbotos`). `host.scala`: headless bot games (`tactics.Host`; `TACTICS_HARD=US,WM` or `all`
  plays those seats by Hard, `TACTICS_IRON=WM` by Ironbotos, `HARD_STATS=1` counts the choices left to Easy's values) and `tactics.Dump`.
- `tools/commander-art.py`: the Commander cards (`commander/`) and the Commander units' tokens, from the Faction Guide's pages.
- `tools/tactics-art.py`: every image in `webp2/tactics/images/` from the mod (`fetch`, then `make`), the Operations cards
  (`ops/`) and the Retreat and HE Splash status icons too; `factions <dir> <out> british soviet okw` makes only those factions'
  boards, tokens (the OKW Tier Buildings and the Flak 37 from `EXTRA`, its picture's red set-up mark painted over by `ERASE`, as the map draws its own red "not set up" badge), emblems, flags and Spawn hexes.
- `tools/map-edges.py`, `tools/map-data.py`: read the cover and impassable lines off the full-size panels and write the
  rows of `MoroRiverFirst` (with the corrections made by eye, the water, Buildings, tank traps and Control Points);
  `tools/ardennes-data.py` the same for the Ardennes panels (AF2 | AF1, the features found by their outline colours and checked by eye).
- `tools/missions.py <dir> <out>`: the missions' maps (`map-mr2mr1`, `map-af1af2`, `map-af2af1`; Moro River and Across the Don use
  `map`) and their rows: the panels joined as each mission's bag in the mod's save lays them, the cover lines read by `map-edges.py`,
  the features and corrections of the two hand-read layouts carried over with their panels, the Control Points from the bag's
  resource tokens. Reproduces `MoroRiverFirst` (but the bridge point) and the Frozen Lake rows exactly.

## Map data

The two panels are 6000x9000 each; joined (12000x9000) the hex centers are at `x = 926 + 923 * col + 461.5 * (odd row)`,
`y = 741 + 751.5 * row` in the original grid (`map-edges.py`), a fifth of that on `map.webp`. In `Board`, row 0 is the
original row -1 (the half row at the top) and column 0 the original column -1. When AF1 or MR2 is the left panel, its hexes
sit half a hex further left: `X0` 464.5 (`map-edges.py`'s fourth argument), `x0` 92.9 in `MapData`, and the rows with an even
number keep their half-hex shift. The missions' Control Points are the bags' resource tokens: a bag's panel (a `Custom_Tile`
26.35 units wide, 39.5 tall) is 6000x9000 pixels, and each pair of tokens is a Control Point at their midpoint; they match the
booklet's pictures (pages 9 and 10). Moro River's first rows had the bridge point a hex off (I4, not I5).

## Testing

- JVM: the same project as Pincer's (see `pincer/HANDOFF.md`), with `tactics/` linked in.
  `SBT_OPTS="-Xmx6G -Xss4M" sbt "runMain tactics.Host"` (`TACTICS_GAMES=n`): on 2026-11-23 two Easy bots finished games in
  about seven rounds, every action written and parsed back. `tactics.Dump <steps> [round]` prints a game's moves (as the
  browser records them, a Milestone's action included) and its final state, stopping at that round's damage assignment if
  given; `tactics.Replay <file>` replays such moves as a browser loading the game does, validating each one, and prints the
  final state as `Dump` does, to compare. `TACTICS_RULES=first` makes all three play the First Game Rules (else Full).
  On 2026-11-24 Full Game bot games finished in 6 to 8 rounds with every action written and parsed back, their dumps
  replayed valid, and four First Game games recorded with the code before the Full Game Rules replayed to the same final
  state; with the Commanders, every pairing of the two factions' cards played through (each card's tiers unlocked), and the
  games recorded before them still replay
  state. With the missions (2026-11-24): bot games finished on all six maps (`TACTICS_MAP=<id>`), the old games replayed to the same
  state, and a scenario run checked each map's stockpile, 12 Control Points (6 VP), Spawn Areas, that every Control Point and the
  other Spawn Area can be reached, Ice and the Cathedral. With the British, Soviet and OKW (2026-11-24): bot games finished for each
  kind of pairing (`TACTICS_FACTIONS=BR,OKW`; US, WM, BR, SU, OKW), with trucks converted, Emplacements and Flak Guns built,
  flamethrower Carriers, Strafing Fire, the T-70's mode and Heroic Sacrifice taken; scenario checks for each; the US and Wehrmacht
  games recorded before replay unchanged. With their eighteen Commanders: every ability unlocked in test games (`LogDump` with `PAIR=<n>`
  forcing each card and `XP=25`), scenario checks for the rarer ones (Ramming, Thorough Salvage, Hold the Line, Crocodile, Thompsons,
  the Emplacements, Assault Tactics' income), the older games still replaying unchanged. sbt can't fetch from Maven Central here at times (HTTP 429): `~/.sbt/repositories` pointing at Google's mirror
  (`https://maven-central.storage-download.googleapis.com/maven2/`) with `-Dsbt.override.build.repos=true` works.
- Tutorial: `TACTICS_TUTORIAL=1` (`full` for the Full Game Rules one) plays the practice game's seating and options and prints each kind of choice the US Forces were
  offered with a tip ("TIP") or without ("NO TIP"); the bot never sees the soft menus (a unit's moves, the spawn hexes), so those were
  checked in Chromium (2026-11-25: the lessons in the menu, the practice game's setup, Maneuver and unit tips, the lessons overlay).
- Browser: see "Browser driving" in `nort/HANDOFF.md`. A dump goes into `localStorage` as `tactics.hotseat.game.<time>`
  ("version ...", "title ...", "seating US WM", "options ") and `tactics.hotseat.moves.<time>`, then Local Game opens it.
  On 2026-11-24 a Quick Game (setup, moves, purchases) and a dumped game at a round 4 Damage Phase (assignments, the rolls,
  a unit destroyed, Sandbags lost, capture) played through in Chromium with no errors.

## Next

- Full Game readings to confirm with the team (RULES.md, Interpretations 7 to 12): the Firing Arc's width, Retreat paths,
  Overwatch on a hex passed through.
- Missions: every mission of the Mission Booklet is in (`tools/missions.py`, `missions-panels.py`, `missions-lmp.py`,
  `missions-bags.py`, `missions-grid.py`; 2026-11-25), with the optional Modular Bunkers as a setup toggle. A new booklet mission
  goes in `missions-bags.py` (it has a bag) or `missions-grid.py` (read off the booklet's picture with `booklet-tokens.py`: check its
  points against the picture and correct any in `FIX`).
- Setup's map picker (2026-11-25): the Map choices sit in one folder, in sections by the booklet's chapters (`MapChoice.sectionOf`),
  each a tile with a thumbnail (`Meta.optionTile`, `optionTileWide`). After adding or changing a map, run `sbt "runMain tactics.MapDump"`
  into a file and `tools/map-thumbs.py <file> webp2/tactics/images` for its thumbnail.
- Desert Warfare (asked for on 2026-11-27): the source is Bad Crow's "3rd printing balance changes" sheet, a Google Doc the owner shared
  (doc id `1djH2anwCN1RWDKUn64P5bt_xWIY_CyMDHOX1L2gP6v0`). It is public: `https://docs.google.com/document/d/<id>/export?format=txt` gives
  its text and `export?format=zip` its HTML with all 324 pictures; the art scripts number the pictures in document order from 1. Done:
  - the DAK faction (its boards, units, art) and its 12 Commanders (`commanders.scala`, readings in RULES.md);
  - its 17 Lost Brigades (`brigades.scala`, 2026-11-28; cards and tokens by `tools/dak-brigade-art.py`; `TACTICS_BRIGADE=<id>` makes
    `tactics.Host` draw, pick and buy one);
  - setup toggles under "3rd printing" (RULES.md, 3rd printing): the Barricade (`Barricades`), Blitz Cubes (`BlitzCubes`), Planes with
    anti-air (`Planes`, tokens by `tools/plane-art.py`) and every new Commander of the sheet (`ThirdPrintingCommanders`, `Commander.printing`:
    the 37 cards, the universal German ones one for each German faction; the DAK's versions of StuG Assault Doctrine and StuG Tactics with its
    expansion Commanders; cards and tokens by `tools/third-printing-art.py`; their rules in `game.scala` under the "3RD PRINTING" comments,
    `printingActions`, and the readings in RULES.md, 3rd printing). `tactics.Host` takes `TACTICS_BARRICADES=1`,
    `TACTICS_BLITZ=1`, `TACTICS_PLANES=1`, `TACTICS_PRINTING=1`, `TACTICS_COMMANDER=<id>` (draws only that card, `tactics.Replay` too),
    `TACTICS_XP=n` and `TACTICS_MUN=n` (a head start for that player) and `TACTICS_FORCE=<action kinds>` (also `Aircraft`, `Unit:<id>`,
    `Effect:<effect>`). On 2026-11-28 every new Commander was played that way, its dumps replaying valid; the M3 Carriage merge was
    checked by hand, as the bots make every Jeep a Veteran Observer first.
  The core factions' 26 new Lost Brigades (pictures 69 to 94) are the setup's `ThirdPrintingBrigades` (`Brigade.printing`, `Brigade.of`
  takes the options; cards and the five new units' tokens by `tools/core-brigade-art.py`); `TACTICS_PRINTING=1` turns them on in
  `tactics.Host` too, and `TACTICS_BRIGADE=<id>` forces one (Dump and Replay force it at the same points, `Host.forceDraw`; with
  no forced Commander, `TACTICS_XP=n` then gives that player n XP once the brigades are drawn). On 2026-11-28 each of the 26 was
  played in two to four bot games that bought or built its units, every dump replaying valid; the Pathfinders' LMG beacon was checked
  on a replayed game by hand, as the bots never spawn Riflemen next to a Pathfinder.
  The boats, the new maps and their scenarios (2026-11-28): Troop Transports (`TroopTransports`, `TroopTransport` in `game.scala`, cards and
  tokens by `tools/boat-art.py`); Black Gold's Fortifications, Twin Beaches' Sea, Anchorages and permanent barbed wire (`board.scala`); the
  17 1v1 scenarios in the Map folder's "3rd printing" section (`MapChoice.printing`), made by `tools/missions-printing.py` from the mod's
  panels (the mod's July 2026 save has the Black Gold and Twin Beaches panels and three of the bags; its BSON save was turned to JSON) and the
  sheet's pictures; `map-edges.py` has a beach mode for the shorelines and wire. `tactics.Host` takes `TACTICS_TRANSPORTS=1`. Each map was
  played by bots with the boats forced (`TACTICS_FORCE=BoatUnlockAction,Unit:troop-transport,EmbarkAction`), every dump replaying valid.
  Nothing on the sheet is left but its new solo tokens (pictures 139 to 141 and 296 to 303), for a solo mode the site doesn't have.
  The sheet's 15 new boards for the five core factions are, compared pixel by pixel on 2026-11-27, the very boards the site already plays (the mod
  had them), and the code follows them, so its "board changes" list needs nothing. The owner's rule (2026-11-27): never replace what
  is played; a printing's changes and new cards go in as setup options, like Northgard's Card edition (so the sheet's new Commanders
  and Lost Brigades for the core factions go behind a "3rd printing" setup toggle, off for older games). 4v4 isn't on the sheet. Keep the
  second seats (`Faction.seconds`) so games made with them load. The Discord LFG (`/coh`) stops at 5 seats and offers no second seats.
- The Hard bot leaves a few choices to the Easy bot's values (starting placement, Commander tiers, the Operation card, facing on spawn; `HARD_STATS=1` lists them).
