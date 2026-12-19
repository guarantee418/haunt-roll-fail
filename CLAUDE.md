# HRF (haunt-roll-fail) fork

Fork of the HRF board game site (hrf.im), with the Twilight Council and
Knaves of the Deepwood factions (playtest and official Root: Homeland
versions; the Homeland ones are `faction-council.scala` and
`faction-knaves.scala`). Written in Scala:

- `haunt-roll-fail/` — the game client, compiled to JavaScript with Scala.js
  (`target/scala-2.13/hrf-opt.js`, about 8 MB, 2.5 MB gzipped)
- `good-game/` — the Akka HTTP server (`GoodGame.scala`) that serves the client
  and stores games in an HSQLDB database
- `scala-js-dom-reduced/` — DOM library the client depends on
  (`sbt publishLocal` once before building the client)

Northgard: Uncharted Lands is being added in `haunt-roll-fail/nort/`
(meta name `nort`, URL `/play/nort`), base game first, expansions later.
`nort/RULES.md` summarizes the rules (the rulebook PDFs aren't in the repo)
and tracks what is done. `nort/HANDOFF.md` has the state, design notes,
known gaps, next steps and how to build and test it. So far: the 7 clans (14 with New Blood), 2–6 players (six on the five-player rules), team
play with any split into teams on the 2v2 rules ("Free-for-all" or "Teams" above the clan
picker, `Meta.pickerModes`; each player's team on its setup row, `TeamOption`), the year loop with
decks, Wait/Replace/Remove/Upgrade/Pass, Flash cards, harvest trading (every player at once, each until "Done trading", like Root's Advanced Setup discards: `TradePhaseAction`, a `MultiAsk`, in `nort/game.scala`; a player done trading can't be traded with any more; a 1:1 trade with a teammate is an offer the teammate accepts or declines, `TeamOfferAction`, `TeamAcceptAction`, `TeamDeclineAction`, with the pending offers in `game.tradeOffers`: the proposer waits for the answer, a player owing an answer can't make offers, and a declined offer isn't offered again that harvest), winter
and Unrest, end-of-game scoring (the end screen shows the winner's clan card, "tames these lands and triumphs as the supreme Jarl", how they won, and a table of every clan's fame by where it came from, exploring, harvests, fights, creatures, effects, events, trading, raids, then cards, resources, Unrest and the total, the winners' columns in gold: `fameTable` in `nort/game.scala`, the sources noted as fame is gained, `FactionState.addFame` and `game.fameFrom`, so replays of older games show it too; asked for on Discord, 2026-11-21; `nort.Host` prints `FAME UNTRACKED` for fame gained without `addFame`), and the real card list in `nort/cards.scala`
(names, fame, text, images), the map: tile data in `nort/tiles.scala`
(areas, borders, resources, spaces, checked against the art), territories
and placement rules in `nort/board.scala`, and setup, Recruit, Move,
Explore, Build, Feast, combat and retreat in `nort/map.scala`. Every card
effect works (special ones in `nort/effects.scala`) and all seven clan
powers, including Bear's Kaija and Snake's Scorched Earth; the Creatures
module (with its More Creatures variant) is in `nort/creatures.scala`, the
Warchiefs module in `nort/warchiefs.scala` (the clan picker's Warchief
button shows each clan's warchief board), the Wilderness expansion
(Environment tiles with impassable borders, and five more creatures plus
the Ancestral Graveyard's Spectral Warriors and the Wyvern's Den) in
`nort/wilderness.scala` (tiles `wild-*` in `Tiles.environment`), and the
New Blood expansion's seven clans (Dragon, Horse, Kraken, Lynx, Ox, Rat,
Squirrel, with their warchiefs and 28 clan cards, from the TTS mod
3597126237) in `nort/newblood.scala`; picking one of them turns it on.
The fan-made Lion Kingdom (the video game's Kingdom of Neustria, designed here on 2026-10-21 with
Robotos's Chapel and alternative starting deck) is a fifteenth clan in `nort/lion.scala`: Lords on its Defense
Towers (a Lord stays while the Lion has figures in the territory, so it defends it: hidden `LordsWhileContested`, every new game
since a bug report on 2026-10-25; older games sent it back once an attacker moved in), and adds its 2 combat points to every fight in its territory, the Lion attacking or defending, against a clan or a creature (hidden `LordsInEveryFight`, every new game, after a bug report on 2026-10-25; older games count it only defending against a clan), Chapels instead of Carved Stones (1 lore each at harvest in new games, hidden `LionChapelLore`, 2026-10-25; 1 fame in older ones), warchief Hildegard, Faith (a fourth resource only it has: 1 for each casualty the enemy suffers in a fight its Lords or Hildegard join and 1 for each Chapel at harvest, instead of lore; its clan upgrades cost Faith, it trades like the other resources; the clan card becomes Ost without its free tower (flash), the upgrade Paladins takes its place (Recruit 1 and 1 more per Faith paid, up to 4), and Rise of the Twelve Peers builds a free Defense Tower before its Lord; hidden `LionFaith`, every new game, 2026-10-28; `Faith` and `Resource.of` in `nort/game.scala`, `CardVersions.lionFaith`, the icon `ui-faith` from the video game's by `nort/tools/faith-icon.py`; the clan board saying Faith, `expansion/board/lion-faith.webp`, `Warchief.board`, drawn by `nort/tools/lion-art.py board-faith`), the upgrade card Ost (a free Defense Tower, then for the rest of the year the Lords next to a
combat the Lion starts join it; in place of Abundance in every new game, hidden `LionOst`, 2026-10-25; Rise of the Twelve Peers recruits
in each territory with a Chapel and Hildegard's Vow gives 2 combat points for each Chapel next to the fight in new games, hidden
`LionChapelPeers` and `LionChapelVow`), and its own starting deck (the Adventure, Toil and Prey; hidden `LionOwnDeck` that every new game gets,
2026-10-24; it was the setup option "Lion Kingdom: alternative starting deck", `LionStartingDeck`, now hidden); picking it turns it on (it is in the clan picker's "Fan-made clans" section, `factionGroup`; not in Adset or the Random Clan picks); its art is made by `nort/tools/lion-art.py`, with the video game's Lion emblem, Hildegard (also on Hildegard's Vow) and the Lord token's Lord from the Northgard wiki; its warriors are a man-at-arms with a longsword and a longbowman (`lion-sword-`, `lion-bow-`, by `nort/tools/lion-warriors.py`, `Warchief.warrior`; no Norse helmets, as asked).
The prototype Eagle Clan (unpublished Kickstarter content shared by the designers' side on Discord, 2026-12-12, for feedback; their art, cut by `nort/tools/eagle-art.py`; Grif's pawn is the video game's render of her from the Northgard wiki, by `nort/tools/warchief-pawns.py`, 2026-12-15) is a sixteenth clan in `nort/eagle.scala`, in the clan picker's "Prototype content (unpublished)" section, ranked and in the Adset draft (Garrett, 2026-12-12), not in the Random Clan picks: food (or lore at a lair) for each territory it closes, warchief Grif stronger at lairs, a clan card exploring beside neutral territories next to its own, Nomadic Tribe moving to any lair territory, Training Field recruiting an extra unit at lairs (only with its own Recruit, Garrett's pick) and Blood Eagle (as The Wise One). The prototype Dark Vaettir (`DarkVaettirOption`, under "Prototype content", needs Creatures) is an aggressive creature like the Fallen Valkyrie whose attacks forbid spending food (`nort/creatures.scala`); see `nort/RULES.md`.
Uncharted Horizons' Events and Alternative victory conditions modules are in
`nort/horizons.scala`. The Alternative victory cards are the printed ones (the designer's print file, Discord, 2026-12-13; `nort/tools/victory-cards.py`): their names and pictures in every game, and in new games (hidden `PrintedVictoryCards`) Building Possession at 7 buildings and a random draw that never deals two cards with the same top left symbol (`VictoryCard.symbols`). Its 13 Development cards and 2 Achievements (option
"Uncharted Horizons Development cards", next to "Ban card draw developments")
are in `nort/horizon-devs.scala`, and its 5 map tiles with The Bridge (option
"Map tiles" in the setup's Uncharted Horizons section) are
`Tiles.horizons` (`horizon-*`, made by `nort/tools/horizon-tiles.py`). Its Sea module (Raids: a Beach tile with a Port for each
player, the Raid phase and the 24 Raid cards, from the TTS mod 3597126237,
whose rulebook PDF has the rules) is in `nort/sea.scala`; Port to Port costs 2 moves and the figures may move on with the rest (hidden `SailOnFromPort`, every new game; Discord, 2026-11-08; older games used up every move left, `SailOnFromPortAction(X)` switches a running game); with three players the Beaches are where the rulebook's 3 PLAYER SETUP picture puts them, the third one south under the east first tile (hidden `ThreePlayerBeaches`, every new game; 2026-11-22; `threePlayerBeaches` in `nort/sea.scala`); the Beach is four
map cells (`Tiles.beach`), and a tile side no area owns is sea. The Wastelands expansion (Environment tiles
`waste-*`, the Central tiles `start-*` chosen with the "Central tile" option, which
is offered in every game (standard tile, any of the nine, the Wilderness Great
Lake, or random) and needs
the module only for the rest of Wastelands,
five more creatures, Hrimgandr and Jötunn Blainn) is in `nort/wastelands.scala`. Tamer (Horizons) never moves Hrimgandr in games with
the hidden `TamerSparesHrimgandr` every new game gets (2026-11-21: a bot game's Tamer moved him, and with the Creatures module off the
step after stopped the game; `tamerCreatures` in `nort/horizon-devs.scala`), and his move does nothing in older games.
The solo Automa (Uncharted Horizons' Solo module) is
in `nort/automa.scala`, with its 15 cards transcribed from the Tabletopia
module ("Solo vs Automa" on the main menu). Its Training Fields module, a two-player duel on
a 4x3 grid of face-down tiles with seven Action cards each, is in
`nort/training.scala`: "Training Grounds" on the main menu opens a page
offering a local or an online game (the `modes` hooks in `meta.scala`,
`modeMenu` in `hrf.scala`); its Explore offers a face-down tile beside a territory the player controls, in games with the hidden `TrainingExploreSides` every new Training Grounds game gets (`Meta.modeOptions`; 2026-11-20: the far side of the neighbouring tile was checked, so a tile under the player's territory wasn't offered and one two tiles away was). "Tutorial", first on the main menu (the `tutorialLessons`,
`tutorialAbout` and `tutorialGame` hooks in `meta.scala`, `tutorialMenu` in `hrf.scala`, URL
`/play/nort/tutorial`), teaches the game as the Stag Clan: nine lessons on the rules and on
playing them on this site (`Tutorial.lessons` in `nort/tutorial.scala`, all the text in one place),
in the owner's teaching order (2026-10-10): how you win (stressing the sudden-death win), the map
(territories, open and closed), the deck and the year (one card a turn, passing), the four actions
(lore left for after the first year), harvest and winter (overexpanding flagged), combat (also
explained in the practice game at the first fight), the clan last, the site, the practice game;
then a practice game, Stag (first) against the Wolf Clan's Easy bot, with the hidden
`TutorialOption`: a "Tutorial tip" above the choices explains each one (`Tutorial.tip`, by the
kind of action offered; `preinfo` in `nort/ui.scala`), "Hide tips" turns them off (each browser
remembers it, `nort.tutorial-tips-hidden`) and "Tutorial Lessons" under the action pane opens the
lessons over the game (`TutorialLessonView`). The practice game is saved like the other local
games (kind `tutorial`). "Adset" on the main menu (the `linkedModes` hook) opens
its own meta, `nort-adset` (`MetaAdset` in `nort/adset.scala`, URL `/play/nort-adset`):
a free-for-all whose players are seats (`Seat`, "Player #n") that draft their clans
during setup (random seat order, players + 2 clans drawn, a ban, Wilderness or
Wastelands, the central tile, then picks and placements from the last seat), always
with Creatures and the Horizons Development cards. The first year's Development cards and the Achievements
are dealt before the draft and shown during it, in the action pane (`AdsetCardInfoAction`) and the card strip
(`drawCards` in `nort/ui.scala`; asked for on 2026-10-14). `Game` takes `players` (clans,
or seats in Adset) and maps them with `ptf`/`ftp`, as Root's Advanced Setup does;
asks for a clan go to its seat in `loggedPerform`, and the in-game choices are added
to `game.options` (`addOption`). Solo, Quick and Local (hotseat) games are saved in the
browser's localStorage as they are played (`newLocalGame` and `savedGamesMenu` in
`hrf.scala`, `LocalStorageJournal` in `journal.scala`; keys `<settingsKey>.<kind>.game.<time>`
with kind `solo`, `quick` or `hotseat`; the 12 newest of each kind are kept, and when storage
is full the oldest of any kind make room), so "Quick Game", "Local Game" and "Solo vs Automa"
offer a new game or a saved one to continue (straight to a new one when none is saved),
like Play Online. Training Grounds games aren't saved. Fan-made modules are listed under "Fan content" on the setup
screen (`Module.fan`, also in Adset): the Minerals module by Maciej Drewing (BoardGameGeek file 255809; asked for on
2026-10-21) is in `nort/minerals.scala`: Mines (a small building, `Mine`, not in `Building.all`, only in a territory with a creature
lair) roll the combat die at the harvest for Stone, Iron and Gem (`game.mineralBank`, each clan's `minerals`), each worth two
resources for trading, Winter and the final fame; Stone upgrades a building during a Build (`game.upgraded`, counted twice by
`Game.counted` and `working`, cleared when the space's building changes, `buildings_=`); in games with the hidden `BuildOrUpgrade` every new game gets, a Build builds or upgrades (the Stone upgrade or the PC version's Town Hall), not both (2026-11-16; `game.builtThisBuild`; `BuildOrUpgradeAction(X)` switches a running game), Iron rolls two dice in a fight, Gem takes a
discarded card's fame while playing cards. The player panels show the Mines and minerals (tapping them, the supply and rules). The "Tower PC version" (fan-made, asked for on 2026-10-22, `TowersModule`, also under Fan content) is in `nort/towers.scala`: a Defense Tower costs 2 wood (`TowersExpansion.cost`, in `buildCost`), is destroyed once the clan holding its territory has no figure left there (`sweep`, run by `Game.loggedPerform` before and after each action, `game.towerHolder`), kills 1 attacking unit per tower before each fight instead of adding a casualty after it (`TowerVolleyAction`, before `FightStartAction`; `killFirst`, the hook for any other rule that makes towers fire first), gives 1 combat point per tower against creatures (`towerPoints`), and lets the holder fight a creature that appears or moves into its territory before the creature's ability (`TowerChallengeAction`). Marzaus's "Warchiefs PC version" (asked for on 2026-10-22; `WarchiefsPC` in `nort/options.scala`, needs the warchiefs) makes the clan's warchief (not Kaija, Brok or the Automa's Leaders) cost 2 units, only into a territory with its Training Camp (1 of the Recruit's and the camp's extra unit there, so the starting Recruit 1 brings it, in games with the hidden `PCChiefCampPays` every new game gets; 2026-11-06, couldn't recruit it, as it took 2 of the Recruit's own units; `PCChiefCampPaysAction(X)` switches a running game), never placed at setup, killed only by 2 casualties in one fight (`game.toughness`; a single one left over spares it), passed by every one-figure removal outside a fight, and left out of Winter costs (`FactionState.winterUnits`); see `nort/RULES.md`. Robotos's "Lower skill floor Dragon variant" (Discord northgard-fanmade-content; asked for on 2026-10-24; `DragonVariant` in `nort/options.scala`; since 2026-10-26 picked as its own clan, "Dragon, lower skill floor", in the clan picker's "Fan-made clans" section with the Lion Kingdom, not on the setup screen or in Adset: `factionVariants` and `factionGroup` in `nort/meta.scala`, the `FactionVariant` hook in `meta.scala`, picked in `customGame` and `soloGame` in `hrf.scala`, which pass its option to the setup screen as always on; the option is now hidden and `Meta.retired`, so older games, Adset ones too, still load and log it) replaces the Dragon Clan's power and clan cards: no sacrifice to harvest and no extra food or wood, a reserve unit may go on an empty Pyre spot at the start of the Harvest (`PyreReserveAction`), and Dragon Clan, Enthrall and Reluctant Workforce empty a full Pyre for 1 food, 2 fame or a third card (`CardVersions.dragonVariant` in `nort/editions.scala`, before the other versions; `PyreEmptyAction` and `EnthrallAction` in `nort/newblood.scala`; card pictures by `nort/tools/card-text.py`, the board `expansion/board/dragon-variant.webp` by `nort/tools/board-text.py`). Fan versions show in the clan info only in games that play them (`CardVersions.fan`). Robotos's "Rough Border's Edition" Bear (Discord northgard-fanmade-content; asked for on 2026-10-31; `BearBorder` in `nort/options.scala`, rules in `nort/bear-border.scala`) is a third fan clan in the picker, "Bear Clan (variant)" (`factionVariants`; hidden option, logged, not in Adset): Kaija is a token on a border (`game.kaijaBorder`, drawn on the border's middle dash), placed before a Bear clan card on a regular border of a Bear territory; every clan, Bear too, treats that border as Rough (`Game.links`, used by the moves and retreats), unless it discards a resource for the Move (`KaijaTollAction`) or is Bear after The Bear Awakens; its cards are `CardVersions.bearBorder` (pictures by `nort/tools/card-text.py`, board `expansion/board/bear-border.webp` by `nort/tools/board-text.py`); see `nort/RULES.md`. Marzaus's "Fan creatures" (Discord northgard-fanmade-content; asked for on 2026-10-24; `AggressiveCreatures` in `nort/options.scala`, under Fan content, needs Creatures) takes away every creature's ability (`game.noAbilities`, checked in `bearIn`, `wolfIn`, `koboldIn`, `ghostIn` and the fight and Wastelands hooks) and makes every creature aggressive like the Fallen Valkyrie (`game.aggressive`, used by `hostileIn`): it attacks a clan whose territory it appears or moves into (`AggressiveCreaturesExpansion` in `nort/creatures.scala`), and units must fight a creature whose territory they move into; Hrimgandr still never moves; see `nort/RULES.md`. The Military paths module by Marzaus (Discord
northgard-fanmade-content; asked for on 2026-10-22) is in `nort/military.scala`: MXP (`game.mxp`) from fights: winning one, 1 per enemy figure it began with (`game.fightSize`; 2026-10-23), and won or lost, 2 per enemy
unit killed, 10 per warchief (2026-10-22), creatures (twice their fame) and enemy Defense Towers destroyed (3), and at 5, 50 and 100 MXP the
levels of a path picked at 5 (`game.paths`): Leadership (only with Warchiefs: a bodyguard, `game.guards`, drawn as its own figure (Horse's Eitria and Brok each have one in games with the hidden `HorseTwoGuards` every new game gets, `game.brokGuard`; 2026-11-06; `HorseTwoGuardsAction(X)` switches a running game), a huscarl with a kite shield marked with the Algiz rune and a spear, `token/unit/bodyguard-<color>`, by `nort/tools/bodyguard-figure.py`, asked for on 2026-10-23, rerolls, an extra move,
captures, a kill before attacking), Guardian (free Defense Towers on no space that kill before the fight, `game.towersUsed`; four
Militia, `game.militia`, figures that stay in the clan's territories (drawn as an unarmored peasant with a pitchfork, the bodyguard's size, `token/unit/militia-<color>`, by `nort/tools/militia-figure.py`; 2026-11-06), one dead one back each year, `game.militiaBack`; a free Fortress a year, `freeFortress`: Marzaus's "Palisade" is the Fortress) and
Legions (free Training Camps on no space that recruit 2 and train a unit each year, points for big armies, rerolls). Leadership's extra warchief move after a Move card starts only from a territory the clan controls (not out of a fight or on through an enemy's territory), in games with the hidden `ChiefMoveFromHeld` every new game gets (Discord, 2026-11-04; `ChiefMoveFromHeldAction(X)` switches a running game), and only after the warchief moved with the card (hidden `ChiefMoveAfterMove`, `game.chiefMoved`; 2026-11-04; `ChiefMoveAfterMoveAction(X)`). Leadership's and Legions' reroll of the combat die is offered against creatures too (once per fight, `MilitaryCreatureKeptAction` in `nort/military.scala`), in games with the hidden `MilitaryRerollCreatures` every new game gets (2026-11-04; `MilitaryRerollCreaturesAction(X)` switches a running game). A clan with both may use the path's reroll and then Liv's (or Ox's Ancestral Equipment 3), whether the path's die was kept or rerolled, in games with the hidden `BothRerolls` every new game gets (Iron for Fame, 2026-12-12: Raven rerolled with Leadership against the Fallen Valkyrie and wasn't offered Liv's, which came only after a kept die; `game.pathRerolled`; `BothRerollsAction(X)` switches a running game). A clan losing one unit outside a fight (Draugr, Valdemar, the Swamp, the Poisonous Swamp, the Volcano, Wyvern, events) with its bodyguard (or Brok's) or a Militia in that territory is asked right after which of them goes, as the bodyguard comes back each year (`noteLoss`, `lossAsk`, `LoneLossKeepAction`, `LoneLossSwapAction` in `nort/military.scala`, asked from `Game.loggedPerform` when the action goes straight on, `game.loneLosses`), in games with the hidden `PickLoneLoss` every new game gets (2026-11-07; `PickLoneLossAction(X)` switches a running game). A clan taking fight casualties where its bodyguard is, with other units there, is asked whether the bodyguard goes first even when it has no other choice to make (`guardChoice` in `nort/map.scala`, `pickCasualties`), in games with the hidden `GuardCasualtyAsked` every new game gets (2026-11-11: with the Warchiefs PC version's 2-casualty warchief he was never asked). A clan picking a fight's casualties loses the warchief only with its bodyguard, and Horse's Brok only with his (`guardsKept` in `CasualtyGoal`, `nort/figures.scala`), in games with the hidden `GuardBeforeChief` every new game gets (2026-11-11: in Saga and Clan Horse won a fight but lost Eitria and a unit, and her bodyguard went to the reserve with her, emptying the territory; `GuardBeforeChiefAction(X)` switches a running game); the Hard bot (and Robotos) values each casualty pick by what the figures lost are worth (a unit or Militia 38, the warchief 70 and the bodyguard it takes along, the bodyguard alone 15, as it comes back each year; `casualtiesGain` in `nort/bot-hard.scala`), where it picked at random before, and counts a casualty it inflicts as worth a unit when picking "1 point or 1 casualty" (`faceChoice`; Boar took the point in a fight it lost anyway, 2026-11-11). The readings of
the short post are listed in `nort/RULES.md` (Military paths); the player panels show the MXP, with the video game's Military Experience icon (crossed swords, `ui-mxp`, `MXP.icon`, from the game wiki's 20x20 file by `nort/tools/mxp-icon.py`; asked for on 2026-10-23), and the path (tapping them, every path). The End of the Year gains (Guardian's towers, Legions' camps, Leadership's units) never came in Wilderness games, as its Geysers skipped the expansions after it, until the hidden `EndOfYearAfterGeysers` every new game gets (`wilderness.scala`; 2026-11-01; `EndOfYearAfterGeysersAction(X)` switches a running game). The
code was checked against the English core rulebook on 2026-10-03; rule
choices the rulebook leaves open are listed under Interpretations in
`nort/RULES.md`.
The setup's "Fan victories" section, right under Fan content (2026-11-12; `FanVictories` and `FanVictory` in `nort/options.scala`: a fan module that is a victory goes in `FanVictories.modules`, a plain option extends `FanVictory`), holds Alternative fame gains and Domination victory; the PC version's trade, knowledge and other victories are to go there.
Marzaus's "Alternative fame gains" (Discord northgard-fanmade-content; asked for on 2026-11-01; `FameGainsModule` in `nort/options.scala`, under Fan victories, rules in `nort/fame-gains.scala`, needs the standard or Fame only victory) gives fame as things are done: 1 or 2 per building placed, 3 more for an Altar of Kings, 1 per enemy unit and 5 per warchief killed and 1 per win in fights against clans (the loser's figures lost with nowhere to retreat count as killed, hidden `FameRetreatKills`, every new game; 2026-11-06), 5 per upgrade, a Development card's fame when taken (none at the end, `cardFame`), and a face-down Achievement each clan keeps of 2 dealt before the first year (`game.fameKept`; none are revealed in the last year), resolved once on its turn for the fame it gives then (`FameResolveAction`); a clan with 120 fame controlling an Altar of Kings (in a closed territory, in games with the hidden `FameAltarClosed` every new game gets; 2026-11-06) wins at once (checked in `Game.loggedPerform`, `FameWinAction`; `NORT_FAME_GOAL` lowers it in bot games), the only way to win: three closed territories with large buildings don't, and after the last year the game goes on year after year until someone does (2026-11-02; `NORT_FAME_YEARS` caps it in bot games); readings in `nort/RULES.md`; `FameGainsOnAction(clans, fame, X)` turns it on in a running game, giving each clan the fame worked out from its log and dealing the kept Achievements (done for Winter for Clan, 2026-11-13). With it, tapping a clan's fame (its icon or number) in the player panel shows, under the cards the clan took, every clan's fame and Altar of Kings, how fame is gained and how the fame win works (`FameGainsView`, `fameGainsView` in `nort/ui.scala`; display only; 2026-11-13).
Marzaus's "Clan Fame upgrades (PC)" (Discord northgard-fanmade-content; asked for on 2026-11-11; `FameUpgradesModule` in `nort/options.scala`, under Fan content and in the PC version, rules in `nort/fame-upgrades.scala`): the seven core clans have abilities while their fame is at least 20, 50 or 100, losing them below (`FameUpgrade.all`, `game.fameUnlocked`, updated by `sweep` from `Game.loggedPerform`; once-a-year ones in `game.fameUsed`), fame is public (`fameHidden`), and the cards' fame (Development cards, Achievements, Unrest) is counted when each is taken, none at the end (`finalFame`; 2026-11-12), shown on the player panels (tapping them, every clan's, the lines wrapping: `onBoardWrap`, as in the Military paths list); Goat's sheep (Shepherd: one a year, no cap, 2026-11-12; `game.sheep`, moved before each Move card's Move, `SheepMovesAction`; drawn `token/sheep.webp` by `nort/tools/sheep-token.py`) and Boar's tamed creature (Taming: `game.tamed`, with the warchief; creatures leave Boar alone through `Game.robotosIn` and `FameCreaturesExpansion`); Valorous Leader's tougher Brand goes through `Game.chiefCost`, which the Warchiefs PC version's 2-casualty warchief uses too; readings in `nort/RULES.md`. The New Blood clans' 20 and 50 fame upgrades (Marzaus, Discord, 2026-12-06: Horse's Ancestral Influence and Quality of Life, Ox's Military Pressure and Warcraft, Rat's Pain Suppressant and Overcrowding, Squirrel's Stockpiling and Kitchen Nightmare, Kraken's Spectral Warriors and Howl of the Sea Master, Lynx's Spoils of Plenty and Archery Mastery; `FameUpgrade.newBlood`) are in games with the hidden `FameUpgradesNewBlood` every new game gets (Overcrowding through `Game.counted`, Pain Suppressant in `CombatResolveAction`, Military Pressure in `EventsExpansion.winterCost`; `game.spectral`, `howlAt`, `kitchenAsked`, `qolDraws`). The prototype Eagle Clan's (Boneyard: after a won fight its one Boneyard token may go there, `game.boneyard`, drawn `token/boneyard.webp` by `nort/tools/boneyard-token.py`, and every casualty inflicted on Eagle in that territory is ignored; Foraging: 1 more fame, food and wood for each lair territory at the Harvest) and the Dragon's (Capture: after a fight against a clan, its reserve units instead of the enemy's lost units on the Pyre, `game.captureDue`; Draconic Frenzy: 1 more casualty with a single unit in the fight) are in games with the hidden `FameUpgradesEagleDragon` every new game gets (Marzaus, Discord, 2026-12-13; Capture and Boneyard asked after the fight's reports, `FameAfterFightAction`; `FameUpgradesEagleDragonAction(X)` switches a running game); the Lion has none yet; `FameUpgradesOffAction(X)` turns the module off in a running game, putting back the cards' and Unrest's fame it counted early, as the end counts them again (Valhalla in Fame, 2026-12-13, Eagle playing with it). Raven's Wartime Economy takes 1 resource of any kind for a unit, not only food, in games with the hidden `WartimeAnyResource` every new game gets (Marzaus's update, 2026-12-07; `WartimeAskAction`, `WartimePayAction`).
Stag's Glory of the Clan ("Before or after this Build action, you may collect resources in this territory") may collect first (asked for on 2026-12-07; it always collected after the build): beside the build spaces, "Collect in <territory>, then build there" for each territory the clan controls with something to collect and a space a building fits (wood aside) collects it, and the Build then offers only that territory's spaces and collects nothing after (`GloryCollectAction`, `gloryFirst` in `nort/map.scala`, `game.gloryFirst`). Every game offers it beside the build spaces, as it only adds choices there; games with the hidden `GloryCollectFirst` every new game gets also offer it when nothing can be built yet (no wood), as collecting may pay for the building (older games went straight on then, so they replay unchanged; `GloryCollectFirstAction(X)` switches a running game). The Hard bot collects first only when it can't build yet.
Hunters, Woodcutters, Loremasters and Call to War recruit like any Recruit: each territory's recruit may bring the warchief or a companion (Kaija, Brok, a lynx) instead of a unit, and "Done" stops once something is placed, in games with the hidden `CardRecruitsCompanions` every new game gets (2026-12-12, Iron for Fame: Bear's Loremasters placed two units with Borgild and Kaija in the reserve; `RecruitCapAreaAction` and the rest in `nort/effects.scala`; `CardRecruitsCompanionsAction(X)` switches a running game); older games place only units.
Hidden Ways ends like a Move: units it brings into a creature's territory may attack the creature there (the Creatures module's declaration, `MoveEndAction`; a Fallen Valkyrie must be fought), in games with the hidden `HiddenWaysCreatures` every new game gets (2026-12-08: Stag moved into a Wolf's territory and no fight was offered, as the card went straight to the clan fights; `hiddenEnd` in `nort/effects.scala`; `HiddenWaysCreaturesAction(X)` switches a running game). It still moves from one territory only, as the card says.
The owner's "PC version" mode (asked for on 2026-11-11, `PCVersion` in `nort/options.scala`, under Fan content, rules in `nort/pc.scala`; design and open questions in the Claude Doc "Northgard PC version mode: design proposal") is played after the video game: picking it turns on (and is turned off with) Creatures, Warchiefs, Sea, Events, Tower PC version, Warchiefs PC version, Minerals, Military paths, Aggressive creatures, Clan Fame upgrades and the Wilderness, Wastelands and Horizons map tiles (`PCVersion.needs`, `tiles`, `ModuleOption.forcedOn`), and picks Domination victory and Alternative fame gains, which can be turned off (`PCVersion.victories`, `alsoOn`, a `BaseOption` hook turned on with an option but not required by it; 2026-11-13); the whole map is built at setup (`buildMap`: a special central tile, a Beach with a Port per clan at the edge, every other space filled, the edge counting as coast, `Board.coast`), each clan starts on its Port (4 units) and the two small territories beside it (1 each), balanced: every home is copies of the same three tiles, 1 food in the Port territory, 1 wood on one side, 1 lore on the other (`attemptMap`), with a Town Hall (`game.halls`, the Town Hall Development card's hall, upgraded the video game's hall from the wiki, `token/building/town-hall*.webp` by `nort/tools/town-hall.py`; upgraded by a build for 1 Stone and 1 wood, `HallUpgradeAction`), creatures hold the territories between, fog of war hides what a clan hasn't had figures in or scouted (`game.scouted`, drawn black by `fogImage` in `nort/ui.scala` for the `viewers`), Explore scouts (`ScoutAction`; enemy territories need the upgraded hall, coastal ones a Defense Tower in the Port territory; a scout gives an Explore's fame and bonuses, the scouted territory counting as the one closed), only Wolves, Draugr and (from year 3) Myrkalfar move, Wolves come back where they started, and a clan ending a year without its Town Hall is out (`game.out`; its Raid units are lost with it, and it gets no three units back as a clan left with none does, 2026-11-12); the Hard bot and Robotos scout, move into creature territories and guard their Town Hall there (`scoutValue`, `hallValue` in `nort/bot-hard.scala`; 2026-11-12: the Robotos bot never left home); in new games (hidden `PCVersionUpdate`, 2026-11-11) the two-player map is an oval, every home has a lair territory with a small building space just outside it for a Mine, Mines give Stone with no roll (or, in games with the hidden `PCMineChoice` every new game gets, each clan picks that Stone or the Minerals roll for Stone, Iron or Gem at each harvest; 2026-11-13; `PCMineChoiceAction(X)` switches a running game); Raven's Rangers (Clan Fame upgrades) scouts once more, anywhere it doesn't see, after a scout (hidden `PCRangersScout`, every new game; 2026-11-13: it was never offered in PC games; `PCRangersScoutAction(X)` switches a running game), the 2, 4 and 6 clan maps are mirrored (`turnsOf` in `attemptMap`) and with 3 clans or more the Wilderness and Wastelands creatures are in (`moreCreatures`); the Town Hall is drawn beside the Port, not over it; Vedrfolnir's controller reveals one random territory it hasn't seen at the end of each year, enemy ones too (hidden `PCVedrfolnirReveal`, every new game; 2026-11-12; `PCVedrfolnirRevealAction(X)` switches a running game; the tile's info box says so, `TileAbilities.textIn`), and its Wastelands tile adding before the Harvest is not offered (hidden `PCVedrfolnirNoTile`, every new game; Bear was asked in Winter for Clan and the tile fit nowhere, 2026-11-12; `PCVedrfolnirNoTileAction(X)` switches a running game); "Domination victory" (`DominationVictory`, under Fan victories, shown only with the PC version) makes the last clan holding its Town Hall win at once, beside the other victory conditions (in games with the hidden `PCDominationChoice` every new game gets; older PC games always had it); the retired "Domination victory only" (`DominationOnly`, hidden, still in Winter for Clan) made it the only winner, the game going on after the last year; from Marzaus's playtest (2026-11-14), new games get hidden `PCSeenOnly` (no move or retreat into a territory the clan doesn't see, `PCExpansion.mayEnter`), `PCMinePerMine` (Stone or the roll for each Mine), `PCOneUpgrade` (one upgrade per Build, the Town Hall's too), `PCNavalPort` (a Port gives 3 combat points against an attack by sea, `game.navalFights`), `PCHallShield` (the Town Hall ignores 1 rolled casualty in its territory, against clans and creatures), `PCHallSafe` (no creature moves into or attacks a Town Hall in years 1 and 2), `PCArmyCap` (22 units, Winter costs up to 6 food 4 wood), `PCTowerPoints` (a Defense Tower gives 2 points against creatures), `PCScoutFame` (a scout gives 1 fame) and `PCScorchedSeen` (2026-11-15: the Scorched Earth token, the Snake Clan card's and Under Pressure's, only goes where Snake sees, `PCExpansion.mayScorch`, and Under Pressure may also move it to a neutral territory, collecting what it gives), each with a `<Option>Action(X)` switch; Jötunn Blainn waits at the Jötnar Camp of the built map, recruitable at the Harvest, in games with the hidden `PCJotnarCamp` every new game gets (2026-11-20: the camp was set only when its tile was explored, so in the PC version he was never there; `PCExpansion.jotnarCamp`, `PCJotnarCampAction(X)` switches a running game); `NORT_PC=1` in the headless host; see `nort/RULES.md`.
The setup screen lists the modules one section per box, as a player laid them out on 2026-10-26: "Base game" (Creatures module,
More creatures!), "Warchief expansion" (once "Warchiefs module"), "Wilderness expansion" and "Wastelands expansion", each split into
its "Environment tiles" and its creatures (`WildernessTiles`, `WildernessCreatures`, `WastelandsTiles`, `WastelandsCreatures` in
`nort/options.scala`; any part turns the expansion's code on, `Meta.has`; `Wild.tilesOn`/`creaturesOn`, `Waste.tilesOn`/`creaturesOn`
say which), with the folded "Ban Environment tiles" (`BanEnvironment`, the two Geysers, Ruins and High Peaks together; the Ancestral
Graveyard and the Wyvern's Den bring their Spectral Warriors and Wyvern) and "Ban creatures" (`BanCreature`, the expansions' deck
creatures) shown for the parts picked, then the Central tile, then "Uncharted Horizons" (Events, Sea, its map tiles); Balanced
starting tiles is under Fan content (2026-11-02; it sat right after Card edition). Older games keep `ModuleOption(Wilderness)` / `ModuleOption(Wastelands)`, both
parts, now hidden (`Meta.retired`, still logged at the start); Adset still adds the whole expansion it drafts.
On the map, territories are tinted with their controlling player's color,
turn gray when invaded and pink during the fight (resource icons and the
printed building space frames stay untinted: `tint` in `nort/ui.scala` cuts them out); closed territories that give fame have their border dashes
drawn in the controller's color (alternating where two players' meet,
dotted yellow or white rails beside Rough borders, solid ones beside
the orange impassable lines of the Peaks, the Poisonous Swamp's corners and the
walled five-player tile), from the dash data in
`nort/lines.scala` made by `nort/tools/BorderLines.java`; the area masks (`tile/mask/`) and the free-ground
grid for placing warchiefs, Kaija and creatures (`nort/grid.scala`) are made
from the tile art by `nort/tools/tile-masks.py` (it keeps figures off the Great Lake's water and,
on the Wilderness, Wastelands and Uncharted Horizons tiles, the rocks and the rock bands along impassable and rough borders; `tile-masks.py <tile ...>`
regenerates only those tiles' grid entries). Warchiefs, Kaija and
creatures are kept off the resource icons (`nort/icons.scala`, the holes in
the masks, made by `nort/tools/ResourceIcons.java`), and the icons are drawn
again over the pieces, so a figure that must overlap one never hides it. Tapping a piece on the map opens what it stands for, unless the tap
picks its territory for an offered action (`pieceInfo` in `nort/ui.scala`): a creature, Jötunn Blainn
or a Raid card its card, a warchief (and Horse's Brok) its board, power and upgrade card (`WarchiefInfo`,
`Meta.warchiefInfo`), and Kaija, Lynx's Brundr and Kaelinn, the High Tide and Scorched Earth tokens their
clan's three clan cards (`ClanAbilityInfo`, `Meta.clanAbility`). An Ox Ancestral Equipment token says what it does in a fight and how Ox takes it (`GearTokenInfo`, `gearTokenView`; asked for on 2026-10-21); when taking a token is offered, the tap takes it. The Automa's Leaders open nothing. Each creature token has its strength (combat value) at its bottom left corner, the battle die's axe and the number on a dark badge with a red rim (`ui/strength-<n>`, by `nort/tools/strength-badges.py`; Discord northgard-feedback, 2026-11-27, "Creature movements vs force"); its place in the creature line (1 moves first, a small gold-on-black square, `ui/order-<n>` by `nort/tools/order-badges.py`, asked for on 2026-11-23) was there until then and is now shown only with Creature Moves, on the creature's first arrow, or by the token of one that stays; display only. "Creature Moves", a button under the action pane while creatures are on the map (Discord northgard-feedback, 2026-11-26, "show monster movement"), shows and hides an arrow from each creature to where the Creature phase would move it as things stand, dashed to each territory of a tie the first player breaks, a Myrkalf's second step on from its first, none into or out of the fog of war (`CreatureForecast` in `nort/creatures.scala`, worked out on the game with `creatureAt` put back; `moveArrow` and `showCreatureMoves` in `nort/ui.scala`); display only. In bot games every first creature of a phase went where it showed; a later one can differ when an earlier one's fight or Hvedrung's call changes the board. Each creature moves and acts before the next one moves, as the rulebook says: the hidden `CreaturesMoveFirst` (every creature moves before any acts, `CreaturesMoveFirstExpansion` in `nort/creatures.scala`; after a bug report of 2026-12-02) was given to new games from 2026-12-03 until 2026-12-04, when it was taken back (Discord northgard-discussion: the rulebook's creature movement); no game had it, and it is no longer in `mandatoryFor` (`NORT_CREATURES_FIRST=1` in `nort.Host` still plays it; `CreaturesMoveFirstAction(X)` still switches a running game over). The tiles with a rule of their own (the Wilderness and Wastelands Environment tiles, the Wastelands central tiles and The Bridge) keep their centrepiece (the Vedrfolnir eagle, ...) out of the territory tint, like the resource icons, with a small "i" at its top right; tapping either opens the tile's name, picture and rule (`TileAbilities` in `nort/tile-abilities.scala`, `TileAbilityInfo`; asked for on 2026-11-01). The fame icons printed on the Ruins, both Wyvern's Dens and Yggdrasil stay out of the tint too, and figures are kept off them (`TileAbilities.fame`; 2026-11-02).
The Northgard layout (`layouter` in `nort/ui.scala`) has the map on the left
and the player panels, log and action pane (choices and hand) on the right;
the owner asked for that on 2026-10-05, undoing an earlier mirrored layout
with the log on the left. Ultrawide screens
(width at least 2.1 times the height, e.g. 21:9) skip the layouter and get
a fixed layout (`layout` override in `nort/ui.scala`): map, then short
player panels in a row, the shared cards and the hand below them, and the
log on the far right, with the
hand cards sized to the pane (`--nort-hand-card`) so the whole hand fits. The shared cards strip (Developments, Achievements, Creatures and the rest, the `court` pane)
has a tab on its left that folds it into a one-line bar listing each group with its card count, and back;
the player panels right above it (ultrawide) grow into the room with a larger font (as far as their width
allows), or else the pane right under it (the map) does, and nothing else moves (`foldCourt` in `nort/ui.scala`). Folded, the player panels are laid out again in one row or several (2x2 for four panels on a phone), whichever gives the largest font that still fits their measured contents, each only as tall as it needs; the rest of the room goes to the pane below. They are measured again once their icons have loaded (an icon takes no room before), so a game loaded folded fits too (`refitFolded`). Open, a row of panels right above the strip (a phone held upright, three players or more) takes the room its contents need from the strip, up to half of it, and shrinks its font for the rest (`openPanels` in `foldCourt0`); their tables were cut off before (2026-10-18). On a phone the map's zoom and arrow buttons start folded into their one corner button until the player unfolds them (`mapButtons`, `<settingsKey>.map-buttons-folded`). The folded bar starts with "Year X of 7". Where the strip sits left of the panels at the top (16:9 and 16:10), its tab points sideways (◂ to fold, ▸ to unfold): folded, it is a one-line bar at the top of the side column, over the player panels, small (at most about 15 px at 1050 px of height) and at most two side by side (2x2 for four players), flush with the log and the action pane under them, and the map takes the whole height on the left (`courtColumn` in `foldCourt0`, `nort/ui.scala`; asked for on 2026-12-08, after the Company of Heroes layout; a narrow tab on the left with the panels across the top before, still used where no column is right of the map) (`courtSideways`). There the tab swaps the top row between the two instead of sharing it (asked for on 2026-10-12): the panels across it with the strip folded into that tab (the default), or the strip across the whole row and no panels (`courtWide`, remembered apart from the other shapes' folding as `<settingsKey>.court-wide`). On a tall screen (a phone held upright) the log is moved out of the player panels' row to beside the action pane at the bottom, the panels take that whole row under the strip and the height their contents need from the map, and during setup, when the strip is empty, its room too (`logBesideAction` in `nort/ui.scala`; asked for on 2026-10-29). With two players (or one) on a tall screen (a phone held upright), the panels are moved up beside the strip (`panelsBesideCourt`), wherever the layouter put them, so it folds sideways there too. Each browser remembers it (`<settingsKey>.court-folded`). The divider right of the map, the one between the log and the action pane, and the bottom edge of the player panels have round drag handles with arrows (`split` and `placeHandles` in `nort/ui.scala`; asked for on 2026-10-08): dragging moves the panes along that edge, each kept at least 15% of the window (moving the map's edge left, an unfolded row of court and panels above it follows; a row of panels starting at the edge shares the room), double-tapping one puts it back, and each browser remembers the offsets per screen shape (`<settingsKey>.split-<tall|wide|ultrawide>`, "x,y,panels,bottom"). The panels' edge stretches or shrinks the panels (to half their height at least) and their font with them, as far as their measured contents fit their width; the court right under them moves along, the panes under that give the room (the log down to 15%, then the action pane). Folded, the extra height is first given to `foldCourt` (its `extra`), which may lay the panels out in more rows with a larger font. The map's bottom edge has one too when panes are right under it (the log and the action pane on a phone held upright, asked for on 2026-10-11): dragging it up makes them taller and their font larger (by the square root of the height), down the other way. A layout with no pane past the map's right edge or under the log or the map shows none of those handles. The log folds in every layout (`foldLog` and `placeLogToggle` in `nort/ui.scala`): a small "–" button in its top right corner (bottom right when a handle is there) folds it into a "+ Log" strip, beside the pane it touches or across, and that pane (the action pane first, else the map) takes the room; each browser remembers it (`<settingsKey>.log-folded`). A page runs one game: `startGame` in `hrf.scala` ignores a second start (`gameStarted`, reset by Play Again), and the handles remove any left by an earlier game UI, after a player saw two of each handle on 2026-10-09. The player panels run left to right in turn order, starting with the clan that went first this year (the order doesn't change when the first player marker moves during the year; `panelOrder` in `nort/ui.scala`, `game.yearFirst`; Adset uses its random seat order, `game.seats`; asked for on 2026-10-13). The player panels show the card counts, then units, warchief and supply, then a small table with grid lines around its cells (`ledger` in `factionStatus`, `nort/ui.scala`; asked for on 2026-10-08): a column per resource and one for fame, the stockpile (other players' fame is "?" until the game is over, as the fame tokens are face down: only the clan whose player is asked or waiting on this screen, and its teammates, show theirs; `viewers` and `fameHidden` in `nort/ui.scala`; spectators see none; the setup screen's "Fame" choice, Private (the default) or Public, `PrivateFame`/`PublicFame` in `nort/options.scala`, shows everyone's in Public games), then under it the clan's next harvest as things stand
(`Harvest.forecast` in `nort/game.scala`, the same sums `HarvestAction` uses; the Dragon's food and wood as ranges, "+1-2", the upper end faint since its sacrifice adds 1 to only one of them) in green (grayed out once that year's harvest is collected, through trading and Winter, as it then only forecasts next year's: `game.harvested`; asked for on 2026-10-22) and its Winter cost (as losses, "-1") in red, on rows marked with a wheat sheaf and a snowflake (`SeasonIcon`, drawn by `nort/tools/panel-icons.py`); tapping the table opens the whole
Winter chart (`winterChart` in `nort/ui.scala`), except the lore (its icon or number), which opens the clan's Lore Tree (`LoreTree`, `loreTree`; moved there from the action pane on 2026-10-08), and the fame, which opens the Development cards, Achievements and clan upgrades the clan took, in the order taken (`CardsTaken`, `cardsTaken`; `FactionState.taken`, filled where cards are taken and rebuilt by replaying, so older games show it too; Marzaus on Discord, 2026-12-03, playing several games at once). Each player can hide the
tints and the colored borders under "Interface" (the Territory Color and
Fame Borders settings in `nort/meta.scala`). The tints are the player colors themselves
(`PlayerColor.hex`: each player color is one shade for the names, the tint and the fame border dashes, `PlayerColor.ink` and `lineOf` in `nort/ui.scala` being the same; red is a neon `#ff0000`, 2026-11-04 and 07, and yellow the yellow units' `#fbfb05`, which the names had since 2026-10-18; every color made one shade on 2026-11-10), at 50% opacity; picking "Custom" under Territory Color
(`CustomTerritoryColor`) shows the "<Color> Territories" rows, where each player sets how
opaque each color is, 0 to 100% in steps of 10 (default 50%) (`TerritoryOpacity`, a
`CompactSetting`: its values are one row of small buttons in the settings screen,
`editSettings` in `hrf.scala`; rows are hidden while `Setting.visible` is false). The "Player Panels" setting (`StackedPanels`, the default since 2026-10-08, `CompactPanels`, or `ReverseStackedPanels`) shows every number in the panels under its icon, beside it ("Compact"), or above it ("Reverse Stacked"). A turn starts with six choices at
the top of the action pane (Play cards, Wait, Replace, Remove, Upgrade,
Pass); after one, tapping a card in hand does it. A Build card's builds: tap
a free space, pick from the menu of all buildings with their costs and how many are left in the supply (7 of each, `SupplyLeft` in `nort/map.scala`, also on the other build and replace choices), then
confirm with the green check mark (or cancel with the red cross) drawn above
the building on the map. Placing a tile works the same way: the tile is shown at its spot with
one button just outside each corner: rotate arrows at the top, the check mark and cross at the bottom. A retreat works like a Move: tap the destination on the map (or in the list),
then pick who goes. Every move (a Move card, a retreat, Brand's Bravery, the Lynx bonus Move) picks its figures one by one after the
destination (`FigurePicker` in `nort/figures.scala`; asked for on Discord on 2026-11-01, when one of Brundr and Kaelinn couldn't retreat alone):
the units as a counter ("−", "3 of 5 units", "+"), a Yes/No switch for the warchief and for each companion (Kaija, Brok, Brundr and
Kaelinn separately, by name: `game.lynxSwapped` names the two lynx slots, and picking the first slot's lynx alone out of a pair records `LynxFirstAction`, which swaps the names before the same recorded action as before (2026-11-02: "The cats are two separate units")), and the button that does it, naming who goes. The switches are
soft and the button is the same recorded action as before (`MoveUnitsAction`, `MoveOneLynxAction`, `RetreatPartyAction`, the new
`RetreatOneLynxAction`, `LynxGoAction`...), so it needs no option and older games load and replay unchanged; `FiguresExplodeAction` lists
every button for bots and move checks. Hidden Ways uses it too (`HiddenGoal`, `HiddenOneLynxAction`). Swamp and teammate passes, Stag's single-unit Move and Military Militia moves keep their own lists. Casualties picked by their player (`ChooseCasualties`) use the same picker (`CasualtyGoal`; 2026-11-02): the units counter (then Militia), Yes/No for the warchief, each lynx or companion, Jötunn Blainn and the Military paths' bodyguard, and a button naming the loss, the same recorded `CasualtyPickAction`, except losing both lynxes while keeping units, which the old list couldn't say (`CasualtyBothLynxAction`, `game.casualtyBothLynx`), and losing the bodyguard before all the units, as it comes back each year (`CasualtyGuardAction`, `game.casualtyGuard`; 2026-11-02; it only adds a choice, so no option). Development
and other card picks show the cards at hand-card size, and the last player to pass
still sees the one card left before taking it. Copies of the same card in hand (and among
the Played cards) are drawn as one card with the copies peeking out behind it
(`Card.handStack` in `nort/cards.scala`), in the hand and in every pick from it. The front card casts a shadow on the copies, which are darkened with a light edge, and its bottom right corner says how many there are ("×2"; asked for on Discord on 2026-10-14, as players kept missing their second Feast). Hand cards (and the card picks shown at hand-card size) are at most a fifth of the action pane, so five fit on a line (`--nort-hand-five`, set by `handFive` in `nort/ui.scala` at each layout; ultrawide keeps its own `--nort-hand-card`), and the discard pile, active cards and Lore Tree show small cards (`styles.discardCard`), so a dozen fit on the screen (a player had to scroll through his hand, 2026-11-22). With a mouse, hovering a card that can be chosen (on a touch screen, holding a finger on it, which doesn't choose it) (a card to play, wait with, replace or remove, a Development card to take, and every other card choice; not cards shown for information) shows it full screen over the map, as a tapped card is, until the mouse leaves it (`CardPreview` in `nort/ui.scala`, wrapped round the choices' over and out in `convertActions0`; asked for on 2026-11-24); the in-game "Card Preview" setting under Interface (`ShowCardPreview`, the default, or `NoCardPreview`) turns it off. As in Root, every card opens full screen when tapped and closes on a second tap; in those piles the second tap goes back to the pile (`PileCard`). A player panel shows the player's name (online games), after the clan's emblem without its gold ring, in a ring of the player's color as in My Online Games (`nameRing`, the `overview-clan-*` images; 2026-12-13, asked for); tapping it swaps every panel to the clans, the clan's emblem and name, and back, as Root's panels do (`showClans` and `"swap-names"` in `nort/ui.scala`; 2026-12-04, asked for; display only); with no player name, the emblem and clan name show. Tapping the emblem, or the clan name where there is no player name, opens its clan's info (`ClanInfo`, the same as the clan picker's "i" button); the clan board that was shown under the Lore Tree was removed for it on 2026-10-08 (asked for). The player panels show numbers with icons, on rows that don't wrap: cards to draw, in hand, played this year (the active cards) and discarded (card icons outlined yellow, green, white and red, `ui-card-draw`, `-hand`, `-played`, `-discard`, drawn on the start card back by `nort/tools/panel-icons.py`; tapping the white card shows the active cards, the red one the discard pile), then the units on the map (the Recruit card's figure, `ui-unit`; with the Sea module, the units away on Raids in brackets beside it with a longship, `ShipIcon`, `ui-ship`, drawn by `nort/tools/panel-icons.py`), the warchief with the Warchiefs module (its token and name, grayed out while in the reserve) and the units left in the supply (`SupplyIcon`, `ui-unit-supply`, the units icon grayed out, by `nort/tools/panel-icons.py`), then the food, wood, lore and fame table, and the first player marker beside the clan name (`ui-first-player`). A clan played by a bot has a robot's head before its name in its panel (`ui-bot`, by `nort/tools/player-type-icons.py`; asked for on Discord on 2026-11-20, a person gets none, as the owner asked); tapping it says the bot's level, Easy, Hard or Robotos (Robotos lists the cheats), or the Automa's level (`PlayerTypeInfo`, `playerType` in `nort/ui.scala`). The level comes from the seats the game was started with (`Callbacks.bot` in `hrf.scala`: an online game's lobby lines, a local game's save), so it is display only and no game records change; a bot it doesn't know is just "Bot" (`game.human`). Ox Clan's panel shows its Ancestral Equipment tokens themselves, the ready ones face up and those used this year grayed out (no line while it has none: "Ancestral Equipment: none" sat under the panels' drag handle); tapping them lists all seven, what each does and where it is (`gearRow`, `gearView` and `GearView` in `nort/ui.scala`; asked for on 2026-10-12). Kraken Clan's panel shows its two High Tide tokens the same way, those on the map in color and those in the reserve grayed out; tapping them says what High Tide does and where each token is (`tideRow`, `tideView` and `TideView` in `nort/ui.scala`; asked for on 2026-10-21, it said "High Tide: 0 in reserve").
Ox Clan picks the free small building space or Carved Stone space of an explored tile its Ancestral Equipment token goes on (`GearPlaceAction` in `nort/newblood.scala`, asked for on 2026-10-12), only in games with the hidden `OxPicksSpace` option every new game gets; older games keep the first free small building space, and so put no token on a tile with no free small building space. A running older game can be switched over with `OxPicksSpaceAction(X)` through an `hrf-games` fix; `OxPicksSpaceAction(GearPlaceAskAction(Ox, <tile>, <spot>, X))` also asks Ox to place the token a tile missed (Draugr against Winter, 2026-10-26: an Ox player explored `tile-05`, whose only free space is a Carved Stone space, and got none).
Replacing a building (Industrious Villagers, Horse's Craftsmen) when there is more than one to replace asks for the building first (tap it on the map or pick it in the list), then what it becomes (`ReplaceSpotAction` and `replaceAsk` in `nort/map.scala`; before, every building's choices were one list with the same names twice, reported on 2026-10-14). Only the soft first step is new, so the recorded moves and old games are unchanged. Craftsmen ("with no other restriction") also offers a Carved Stone in place of a small building on a small building space, which Industrious Villagers and builds keep to Carved Stone spaces (`replacements(f, craftsmen)`; 2026-11-01); it only adds choices, so no option.
A tile can't be placed where it joins two players' units (or a player's and a Fallen Valkyrie, which ignores the Robotos bot) into one territory; only the territories the tile joins are checked (`joins` in `nort/map.scala`), in games with the hidden `JoinedTilesOnly` option every new game gets. Older games check every territory on the map, so two clans sharing one anywhere (teammates, or Robotos beside a Valkyrie) stopped every Explore (Winter of Saga, 2026-10-13).
Naströnd (Wastelands, `waste-nastrond`) gives the two wood it prints, in its west and east territories, at harvest and to everything collecting from a territory (Quality of Life, Lay of the Land, ...), in games with the hidden `NastrondWood` option every new game gets (`Game.areaSpec`); the tile data had no wood there (2026-11-01), so older games keep none.
Dragon Clan's extra food or wood after harvesting is only one that one of its territories gave at that harvest, less what Snake's Scorched Earth took there (`dragonExtra` in `nort/newblood.scala`, `game.scorchedTook`; Dragon collected food from a scorched food territory, reported on Discord on 2026-10-19), in games with the hidden `DragonExtraFromTerritory` option every new game gets; older games offer either.
Snake's Scorched Earth offers only what its territory gives at that harvest after the Events (Infestation's 1 food less, a skipped or doubled harvest; `ScorchedHarvestAction` in `nort/game.scala`, `EventsExpansion.harvest`), in games with the hidden `ScorchedAfterEvents` every new game gets: in Saga and Clan (2026-11-10) Snake took food Infestation had already removed, Horse was left with -1 food and its next fight asked it to spend food from an empty list, which stopped the game. `ScorchedAfterEventsAction(X)` switches a running game and puts any food, wood or lore below 0 back to 0. Every food payment (fights, creatures, the Lion's and Economics) now skips its question when the stock is 0 or less, so a negative stock can't stop a game again.
A clan taking casualties in a fight picks which figures go when it has a choice (units, the warchief, Kaija or the other companions, Jötunn Blainn; `CasualtyPickAction` in `nort/map.scala`, asked for on 2026-10-11), only in games with the hidden `ChooseCasualties` option that every new game gets (`mandatoryFor` in `nort/meta.scala` and `nort/adset.scala`); older games keep taking units first so their replays don't change. A running older game can be switched over from a given fight by wrapping a recorded step in `ChooseCasualtiesAction(X)` through an `hrf-games` fix (`nort/game.scala`; made on 2026-10-15 for Winter of Saga, where Snake wanted to lose its warchief to the Fallen Valkyrie instead of its last unit).
Ancestral Curse's opponents pick the card they discard all at once, each on their own screen (a `MultiAsk`, `CurseAllAction` in `nort/effects.scala`; asked for on 2026-10-16), instead of one after another, only in games with the hidden `SimultaneousCurse` option that every new game gets; older games keep asking in turn order.
The Kraken Clan card offers only the food or wood that a territory Kraken controls with a High Tide token gives (`resourcesIn` in `nort/newblood.scala`; with neither, it goes straight to the draw), as the card says "from a territory" (reported on 2026-10-19), only in games with the hidden `KrakenFromTerritory` option that every new game gets; older games offer either.
Kraken's Knowledge from Beyond follows the print card (2026-10-20): each High Tide territory gets its own free choice of Recruit 1 there (its Training Camp adds a unit, like every Recruit card), Collect 1 resource that territory gives, or Draw 1, so the same one can be picked for every territory, only in games with the hidden `KnowledgeEachTerritory` option that every new game gets; older games offer each option once and any resource.
Before a Kraken card, with both High Tide tokens already out, Kraken may move one to another territory it controls (`TideMoveAction` and `tideMoves` in `nort/newblood.scala`; the board only says "place", and Kraken got nothing to do, reported on 2026-10-21), only in games with the hidden `KrakenMovesTide` option that every new game gets; a running older game can be switched over with `KrakenMovesTideAction(X)` through an `hrf-games` fix, like `KnowledgeEachTerritoryAction`.
Future Sight takes an Achievement only in the last year, when the Achievements are the cards on offer; before it, only a revealed Development card (`futureSightCards` in `nort/effects.scala`; asked for on 2026-10-21), in games with the hidden `FutureSightLastYear` option that every new game gets; older games could take a face-up Achievement in any earlier year, and replay that way. An Achievement taken by Future Sight or at Mimirsbrunn is kept aside, face down, to score at the end (`FactionState.aside`, counted in `deck`), not put on top of the draw pile, where a draw brought it into the hand in place of a card (2026-10-28), in games with the hidden `AchievementsAside` option every new game gets; a running older game can be switched over with `AchievementsAsideAction(X)`.
The setup's "Card edition" choice (`EditionChoice` in `nort/editions.scala`, also in Adset; asked for on 2026-10-22): 1st edition or 2nd edition (`EditionChoice.default`, new games, the Quick Game and the Tutorial). Games made before it have neither and play the 1st edition. Cards that differ are entries in `CardVersions` (`nort/editions.scala`), each naming the card it replaces, the option that turns it on and its own name, image, effect and text; `Card.info` gives the version in play (`Card.printed` is the first printing), so a later erratum or a fan-made card is one entry plus an option. `CardVersions.options` follows the game being played (set by `Game` and `addOption`; one game per page, and the JVM checks run one game at a time), and before a game, as in the clan picker, holds the default edition. The clan info shows the other edition's text under each card that has one. The 2nd edition cards (images `card/clan/*-2e.webp`, cut from screenshots forwarded from Discord): Stag Clan's card lets one unit make a Move 1 ignoring Rough borders from anywhere, a real Move that can attack (`StagMoveEffect`, `StagSingleMove`), Protector of the Land draws at most 3 (`ProtectorMaxEffect`), and Rapacious Exploitation then may draw 1 (`RapaciousDrawEffect`).
The printed New Blood cards and boards (photos from 2026-10-23; the site's were the TTS prototype) are on in games with the hidden `PrintedNewBlood` option every new game gets: 19 clan cards in `CardVersions.printedNewBlood`, and the Squirrel Clan card, missed until a player saw it on 2026-11-06 (1 food after the Recruit if the unit went into a territory producing food; hidden `PrintedSquirrelClan`, every new game) (`nort/editions.scala`, effects in `nort/newblood.scala`), the board rules (Lynx's Brundr and Kaelinn as two figures, `game.lynx2`, each starting placement may take one, so Lynx can start with both, in games with the hidden `LynxBothAtSetup` every new game gets (2026-10-31; before it a second one placed at setup moved the first), and one placement may take both, with one unit or with the warchief (`SetupLynxPairHereAction`, 2026-11-01; it only adds choices to those games); both count as units for Winter costs in games with the hidden `LynxesCostWinter` every new game gets (2026-11-01; `FactionState.winterUnits`; older games left them out); a Training Camp's extra recruit may be a lynx from the reserve, Lynx picking, in games with the hidden `LynxCampRecruitsLynx` every new game gets (2026-11-02; `CampRecruitAction` in `nort/map.scala`; older games always got a unit; a running game can be switched over with `LynxCampRecruitsLynxAction(X)`); with a bonus Move of only them; Mielikki brings a lynx (by name, `mielikkiAsk`; also when she attacks a creature, in games with the hidden `MielikkiAgainstCreatures` every new game gets, 2026-11-02, `MielikkiCreatureAction`; `MielikkiAgainstCreaturesAction(X)` switches a running game); Kraken places or moves High Tide before or after its cards and loses it with a lost fight; Dragon's Pyre; Squirrel after Winter, `AfterWinterAction`) and the board pictures with the printed text (`expansion/board/<clan>-print.webp`, drawn over the old text by `nort/tools/board-text.py`; `Warchief.board`, `Warchief.power`). Older games keep the TTS cards; see `nort/RULES.md` (New Blood).
The designer's print file of the New Blood cards (addidinu, sent on 2026-12-13; `nort/tools/newblood-cards.py` cuts all 31, with the second edition's Stag, Bear and Snake cards) gives every New Blood card its printed picture and name (Eldrich is Andhrimnir's Grit, Blood Ties Eir's Bloodthirst, in every game with `PrintedNewBlood`), and in new games (hidden `NewBloodPrintFile`, `CardVersions.printFile`) three rule changes: Dragon Clan is Move 1, then a unit sacrificed from the Pyre places one of Dragon's units in a territory it controls (`DragonClanMove`, `DragonPlaceAskAction`), Kara's Devotion adds a unit per casualty rolled on Kraken's die, against creatures too (`karaCreature`), and Nimble Paws forces the enemy unit next to a lynx to Move 1 to any territory next to it, the Lynx player picking, a fight there resolved (`NimbleForceAction`; Garrett's reading, as the card doesn't say where).
The setup's "Undo" choice (`UndoChoice` in `nort/options.scala`, also in Adset; asked for on 2026-10-20): Unlimited undo (the default, and every older game), Limited undo, or No undo. A Ranked game (`RankedGame`) always has at least Limited undo, whatever the choice (2026-11-29, owner: no undoing card draws and dice rolls in ranked games); Root's Ranked games likewise offer no "Undo to here" past an `OracleAction` or a card drawn from the deck or a quest revealed (`undoBlocked` in `root/ui.scala`). Display only; Unranked games and games made before the Ranking choice keep their undo. It only changes the log's "Undo to here" (`undoBlocked`, a hook in `grey.scala` that `nort/ui.scala` overrides), so no game records change: No undo never offers it, and Limited undo doesn't go back past a die roll, a shuffle or a random pick (an `OracleAction`), nor past a card, tile or token taken from a face-down pile or a hand looked at (`Game.revealedSince`: each pile in `hiddenPiles` must still end with what it held then, and `peeked` counts cards drawn and put back on top and Spy's and Rapacious's looks at a hand). Limited undo (and a Ranked game) also never goes back past another person's move, only the player's own (and bots' and automatic steps; `othersMovedSince` in `nort/ui.scala`, the seats this device plays being `undoers`, set by the runner; Marzaus on Discord, 2026-12-10). Ranked games of Root, Pincer, Company of Heroes and Arcs likewise never undo past a move by a seat a person plays elsewhere online (`undoOwnMovesOnly`, `othersMovedAfter` and `undoRefused` in `grey.scala`, the runner's `remotes`; Root's Advanced Setup seats count with their factions through `seatSelves`; owner, 2026-12-10), nor past a die roll, a shuffle or a random pick (an `OracleAction`, in `undoRefused`; owner, 2026-12-10), nor past a card drawn from a face-down deck (`drewHidden`, each game's: Pincer's resource and court decks, counted in `game.hiddenDraws`, Company of Heroes' Operations deck, Arcs' action deck, court deck and campaign side deck; owner, 2026-12-10). Where a log line's state is refused only because random picks were recorded right after it (a line is written before its die roll or random pick: the Corvids' "stole a card from" comes before the card is picked, so the state between a steal and the next move had no line of its own), the log offers "Undo to here (keeping the roll or random pick)", which goes to the state right after those picks (`target` in `rewind`, `grey.scala`; every game; 2026-12-02, Wind versus Betrayal: a recruit right after Extortion's steal couldn't be undone). More generally, where the undo rules refuse a log line's state, the log offers "Undo as far back as allowed" under the reason: the earliest later state they allow (found by halving, each state rebuilt by the runner's `stateAfter`), so a player can still take back their own moves made after another player's last one (2026-12-14, Garrett: in Northgard's Limited undo the line before his Feast was another clan's, with its last steps after it, so nothing let him undo the card). Display only, every game.
A clan that can't pay for Winter takes its Unrest card itself: the card is shown and the player taps it (or, with none of the ten left, taps to lose 5 fame and discard the top card of their draw pile), one clan at a time in turn order (`WinterPayAction`, `TakeUnrestAction`, `UnrestGoneAction` in `nort/game.scala`, asked for on 2026-10-12 as it was easy to miss), only in games with the hidden `TakeUnrestCard` option that every new game gets; older games hand it over without asking.
After the die decides a fight (against a clan or a creature), a combat report (one sentence a line: who won and how, then the defender's and the attacker's totals, combat points, casualties inflicted and the fame a clan gained for defeating a creature, `FightSide.fame`, then each side's sources, defender first; the figures lost aren't listed, as the casualties say it; laid out on 2026-10-26 and 28) is shown to both sides before the retreat, to be tapped OK (`CombatReportAction` in `nort/map.scala`); each player can skip theirs with the in-game "Combat Report" setting under Interface (`ShowCombatReport`, the default, or `SkipCombatReport`, like Root's Ambush! setting; the UI then taps OK for them, `ask` in `nort/ui.scala`). The old game options `CombatReportAttackers` and `CombatReportDefenders` are hidden and do nothing. In a local game with more than one human clan, each time another of them is asked the action pane shows "Pass to <clan>" and a "Show Hand and Choices" button instead of its hand and choices, and every clan's fame shows "?" until the tap (`passTo`, `passedTo` and `passing` in `nort/ui.scala`, like Root's pass screen; `Callbacks.hotseat` in `hrf.scala`); notifications wait for the tap too. The "Pass and Play" setting under Interface (`ShowPassScreen`, the default, or `NoPassScreen` in `nort/meta.scala`) turns it off (asked for on 2026-10-17).
A clan power that goes off by itself (Raven, Stag, Boar, Goat, Wolf, Dragon's Pyre, Ox's token, Rat's units) is told to its player in a box after the action, "You activated your clan power in <territory>." with a button naming the gains ("Collect 1 Lore"), in games with the hidden `ClanPowerReports` option that every new game gets (`ClanPowers` and `ClanPowerReportAction` in `nort/map.scala`, asked for on 2026-10-12); the gains are already made, and the in-game "Clan Power Report" setting under Interface (`ShowClanPowerReport`, the default, or `SkipClanPowerReport`) skips it. The reroll step (Liv's, with the Warchiefs module, and Ox Clan's Ancestral Equipment token 3) shows what was rolled and both sides' combat points with that roll above "Reroll the combat die" and "Keep the result", and, for the attacker, that the defender rolls next (`RerollInfoAction` in `nort/map.scala`, asked for on 2026-10-13; an info box, so no game records change).
In games with the hidden `ReportsDontWait` option every new game gets (not the Tutorial's practice game, which explains the boxes), the combat report and the clan power report don't stop the game: each reader gets them as a notification (`ReportNote` in `nort/map.scala`, `game.notify`), shown over their screen the next time it updates (`showNotifications` in `nort/ui.scala`, which leaves out the kinds their Skip settings turn off); asked for on 2026-10-21, as nobody should wait for another player to tap OK on a box only they read.
Explore writes "drew a tile to explore" when the tile is drawn (`ExploreChooseAction` in `nort/map.scala`), so the log has a line between the draw and the placement and Limited undo can go back to the drawn tile to place it again (2026-10-21; the line before was the card played before the draw, which Limited undo refuses).
In every game, the log's word for how a fight ended ("won", "defeated", "drove", "wiped out") opens that fight's report (`CombatReport.link`, `FightReportView`).
Combat points and casualties are drawn as the battle die's axe and skull wherever they come up (fight info, die results, the log, card and rules text): `CombatIcon` and, for rules text, `CombatText` in `nort/game.scala`, with `ui-axe` and `ui-skull` cut from the die texture `token/die.webp` (TTS mod 2838546142) by `nort/tools/dice-icons.py`.
Images are in `webp2/nort/images/` (`card/`, `tile/`, `token/`), from a
Tabletopia export the owner uploaded, with gaps filled from two Tabletop
Simulator mods (Steam Workshop 2838546142 and 2847156187; see
`nort/HANDOFF.md`): all 35 core map tiles (`tile-31` to `tile-33` and
`start-5` are TTS scans aligned to the old photo crops), all 52 development
cards (Veiled Threats from TTS), and the warchief upgrade cards. Green starting cards are the blue ones with the ribbon
recoloured to the printed green. Expansion tiles, clan
boards and tokens are in `expansion/` for later. Unit figures are in
`token/unit/` (`unit-<color>`, and `warchief-<color>` for the Warchiefs
expansion), recolored from the `-original` images. The seven core clans'
warchiefs are drawn as their portraits instead (`chief-<clan>-<color>`, outlined
in the player's color, from the TTS standees by `nort/tools/warchief-portraits.py`;
`Warchief.figure`), and the New Blood warchiefs (and Horse's Brok) as pawns:
the video game's unit renders from the Northgard wiki (`expansion/warchief/<name>.webp`,
like the Lion's Hildegard), without their ground shadow, outlined the same way
(same names, `brok` for Brok, by `nort/tools/warchief-pawns.py`; asked for by the
owner on 2026-10-24 and 25, they were round tokens of the warchief's head, then
cut out of the clan cards' art). The Automa's Leaders are its two miniatures
(`leader-<1|2>-<color>`, white and black, cut from the Uncharted Horizons
rulebook photo by `nort/tools/automa-leaders.py`). The old warchief figure is
now a second warrior design: each stack of warriors is drawn with one of the
two, picked by a hash of the territory and the count (`Warchief.warrior`). Colors belong to
players, not clans: each clan's player picks one on its row of the setup screen
(`ColorOption`, default blue, red, yellow, purple, green, orange by seat;
`game.colors`); starting cards show that color's banner (orange has no
cards of its own and uses the yellow ones). The clan picker (custom, online and solo games) is a grid of
clan emblems (`factionTile` in `nort/meta.scala`, the `factionPick` helper in
`hrf.scala`); each clan's "i" button opens its clan ability, both clan
upgrades, warchief board and power, and warchief card (`factionInfo`). It also
offers two Random Clan picks, one of the seven core clans or one of all fourteen
(`randomFactions` in `nort/meta.scala`, the hook in `meta.scala`): the clan is
drawn among those not already picked and is shown only as "Random Clan" until
the game starts (`hidden` in `customGame` and `startSetup` in `hrf.scala`;
picking the drawn clan by hand draws again). The setup screen's first page has "Back" instead of "Cancel" when the clans were picked on the screen before (`picked` in `startSetup`): it returns to the picker with the picks kept, in every game (Northgard, Adset, Root and the rest; asked for on 2026-10-26). Those buttons (Back or Cancel, then Start or Next) are at the top of every setup page as well as the bottom (`buttons` in `setupQuestions`; 2026-10-26). The setup options
(colors, game length, victory conditions, first player, "Ban card draw developments"
(`NoDrawDevelopments`: leaves the seven Development cards that only draw cards
out of the decks), "Ban Defensive Strategy" (`NoDefensiveStrategy`, asked for on 2026-10-14;
also offered in Adset), Marzaus's Development card counts, under Fan content (moved there on 2026-10-26, asked for; once a "Development cards each year" section whose
default, one per player, is now the hidden `NormalDevelopments` older games keep) as two toggles that turn each other off (`DevelopmentsChoice`: `FewerDevelopments`, one fewer from year 2 on, "hard mode", asked for on 2026-10-22; or one extra, `ExtraDevelopment`, `game.devsIn(year)`,
suggested for two players on 2026-10-19, made for every player count on 2026-10-20; not against the
Automa; in the main setup and Adset; the card left after everyone passes is discarded; when the core decks can't last
every year, as with six players in a long game, the Uncharted Horizons Development cards are added, `ExtraDevelopment.needsHorizons`,
`game.horizonsDevelopments`, asked for on 2026-10-20, and the setup screen warns of it),
"Ban Development cards" (`BanDevelopment(id)`, one toggle per Development card, a folded section; the Uncharted Horizons ones
only with their option, all of them in Adset; `BanDevelopment.cards` gathers every ban for `ShuffledEarlyAction` and
`ShuffledAdvancedAction`, and the setup screen warns when the bans leave too few cards for every year, `Meta.tooManyBans`;
asked for on 2026-10-21), "One more Achievement card" (`ExtraAchievement`: the last year reveals players + 1
Achievements and the one left is set aside; asked for on 2026-10-19, also in Adset),
"Balanced starting tiles" (`BalancedStartTiles`, under Fan content since 2026-11-02 (first in it), off by default, also in Adset;
asked for on 2026-10-19 from Marzaus's group's house rule: each player's three starting tiles show at least one food,
one wood and one lore: each gets one tile from a food, a wood and a lore pile, a two-resource tile in the pile of the rarer
one (`startPileOf`), blank tiles not dealt, `dealStart` in `nort/map.scala`; picked over redrawing), and the modules and
expansions; Creatures, Warchiefs, Wilderness, Wastelands and Events are implemented, the others are shown but disabled) are in `nort/options.scala`.
"Victory conditions" picks one of: the standard rules, fame only, Alternative
victory with random cards (the rulebook's way), or Alternative victory with
cards chosen from the 21 listed below it (exactly 1 Map Control and 2 Wealth,
3 with teams, or Start is refused); plus Thane or Jarl (with teams, a team needs every card in both, the rulebook's 2 vs. 2 note, in games with the hidden `TeamVictoryAllCards` every new game gets, `TeamVictoryAllCardsAction(X)` switches a running game; 2026-11-07). Thane/Jarl and the
cards are listed only when they apply (`optionShown` in `nort/meta.scala`, a
hook the setup screen in `hrf.scala` calls for every option). Long sections fold under a tappable
heading with an arrow (`Folds` in `ui.scala`, `BaseOption.fold`): on the setup screen Game length, Victory conditions,
Fame, Undo, Card edition, Automa difficulty, Central tile and Adset's Wilderness or Wastelands
(every single-choice setup section, asked for on 2026-10-26) and Fan content (2026-10-29), in the settings Font Size, Scroll Speed (every game) and Territory Opacity. Folded,
a section shows only what is picked (Territory Opacity a one-line summary, `Setting.foldSummary`); every section starts
folded and the open ones are remembered in the browser (`hrf.open-sections`). A folded section with nothing picked shows its heading over "None" (before 2026-10-26 it vanished, so the
Ban sections could not be opened). Victory conditions stays open while the
chosen cards are the wrong number (`Meta.optionFoldOpen`). Northgard no longer sets `underConstruction`
in its `Meta` (setting it to `true` would put an "Under Construction" note under
its name on the game list and a disclaimer at the top of its menu). The main page (`/play`) ends with an "About" button that opens "About this site" (`Credits` in `hrf.scala`): JT's HRF engine, the AI note (Claude Code wrote most of the added code), the publishers, and links to hrf.im, HRF's source and JT's Ko-Fi; every game's About menu (Northgard's too, since then) starts with the same (asked for on 2026-10-30). Every game's own menu (`/play/nort`, `/play/root` and the rest) ends with "Back", which loads the main page `/play` afresh, or for Adset its parent game's menu `/play/nort` (`metaMenu` in `hrf.scala`, a meta whose `linkedModes` name it; asked for on 2026-10-31).
`nort/host.scala` runs bot games headless (JVM only,
like the other `host.scala` files). `live-check.scala` (`sbt "runMain hrf.LiveCheck <hrf-games checkout>"`, same setup)
loads every online game with the code as it is, the way a browser does; run it before deploying (see `nort/HANDOFF.md`). `nort/replay-check.scala` (`sbt "runMain nort.ReplayCheck"`,
same setup) checks that undo and loading rebuild the same game; see
`nort/HANDOFF.md`. Northgard has two bots: "Easy" (`BotXX` in
`nort/bot.scala`, random) and "Hard" (`BotHard` in `nort/bot-hard.scala`, which
values each choice by trying it on the game and scoring the position, and breaks creature movement
ties towards the human players it is against, told apart by the hidden `BotClanOption`/`BotSeatOption`
that `botOptions` adds for every bot, `game.human`; see Bots
in `nort/HANDOFF.md`), plus "Robotos" (`nort/robotos.scala`), the Hard bot with
cheats: no Winter costs, ignored by creatures, one more unit with every Recruit,
one more card each year, 1 more combat point when attacking, a head start (2 more food and
wood, 5 units in each setup placement), 25 units instead of 14 and upgrades for 2 lore; tapping the bot icon on its panel
lists the cheats.
Its rules come from a hidden `RobotosOption` that `startGame` in `hrf.scala` adds
for each clan set to it (`Meta.botOptions`), so every client and replay agrees.
Adset seats can be set to Robotos too: `MetaAdset.botOptions` adds a hidden
`RobotosSeatOption(seat)`, and the clan that seat drafts cheats (`game.cheaters`,
recomputed in `AdsetExpansion.assign`).

Pincer: A Gentleman's War (Julian Birke, a work in progress the owner's team playtests; asked for on 2026-11-23) is in
`haunt-roll-fail/pincer/` (meta `pincer`, URL `/play/pincer`, on the main menu since 2026-11-24: `HRF.menuMetas`), played from the
rulebook's second draft with the art of the Tabletop Simulator mod 3778939778 (`pincer/tools/pincer-art.py`, images in
`webp2/pincer/images/`); a bridge is drawn as a road's plank long enough to cross its water hex, and the units (musketeer, cavalry,
cannon, frigate) have a white outline like Root's and Northgard's pieces, as do the colonies, forts, ports, roads and bridges (2026-12-04, asked for; `structures` and `plank` in the script), and an injured one is drawn as Arcs draws its damaged
pieces, every other triangle of a row across it darkened, standing as the others (`<unit>-<color>-damaged`), 2026-12-04, asked for; `planks`, `units` and `damaged` in the script). New games need 7 Royal Seals to win with 2 players, 6 with 3 and 5 with 4, from the designer's "Map to Victory" sheet (hidden `SealsByPlayers`, `game.sealsToWin`; 2026-12-02); older games keep the draft's 8. Every Maneuver card is also a resource card of its deck's resource (owner, 2026-12-04): it pays costs, trades, revives and peace terms as one card of that resource, the plain ones spent first (`Costs.cardsFor` in `pincer/game.scala`), and the panels count it with that resource; it only adds ways to pay, so no option. Tapping a player panel opens the mod's Player Reference card; the panels are laid out like Northgard's, each number under its icon, the seals held a tappable count opening that player's seals, and a grid of the resources and Maneuver cards in hand, counted only for the player looking (`ledger` in `pincer/ui.scala`; 2026-12-04, asked for), a Trading Company held showing its seal in its resource's place with its stockpile; each unit kind tappable for its cost, movement, attack and where it is recruited, with the road network explained (`unitInfo`); the panel scrolls, with a thin scrollbar, to the captured units; and Build offers a button per building with its cost, grayed out when it can't be paid for, opening its spots with Back and Cancel (`BuildKindAction`; 2026-12-04; it listed the costs above every spot from 2026-11-24), and Recruit likewise a button per unit (`RecruitKindAction`; 2026-12-04). The panels also count each player's forts (the damaged ones after the count) and ports, and every choice naming a hex (moves, builds, recruits, the units' menus) gives its resource beside its code, "D5 Mustang" (`Hex.full` in `pincer/board.scala`; the log keeps the bare code). A complete road network is highlighted on the map as Northgard highlights a territory: its hexes tinted in the owner's color and a band of that color under its roads and bridges, dead-end spurs left out (`networkLinks` in `pincer/game.scala`, the `networks` layer in `pincer/ui.scala`; display only; all three 2026-12-04, asked for). Tapping a seal (in a player's seals or the Royal Seals list) shows what it is, who holds it, how and on which turn they got it (`game.sealHow`, set by `claim`; display only, rebuilt by replay) and what it takes to take it away, with the counts that matter now (`sealDetails` in `pincer/ui.scala`; 2026-12-04, asked for; a seal tap on a panel did nothing, as it came with the panel's own "reference"), and the game info box with the trading companies' stockpiles scrolls when it doesn't fit (`statusScroll`). Tapping a card in the action pane (the hand, a card drawn) opens it full screen over the map and a second tap closes it, as in Root and Northgard (`OnClickInfo` on `ViewCardInfoAction` and `DrewCardInfoAction`, `styles.zoomCard`; 2026-12-02, asked for; the card images are 240 px wide, so it is a little soft). Roads and bridges are built by tapping a hex, which opens it close up with each offered road a tappable line on its edge (`roadZoom` in `pincer/ui.scala`; 2026-12-04, asked for), and the end screen is after Northgard's: the winners' seals, the line crowning them, how each seal was won and a table of every player's empire (`Victory` in `pincer/game.scala`; 2026-12-04). On a tall screen (a phone held upright) the turn box and the player panels are one row across the top, above the map, and the log is a strip under the map, above the choices, a fixed layout rather than the layouter's pick (`layout` override in `pincer/ui.scala`; 2026-12-04, asked for: in a column beside the map the panels cut off the counts, beside the log they were cut off too, and the layouter's pick differed from phone to phone); with four players the turn box goes beside the log under the map and the panels take the whole top row, their phone font, `--pincer-panel-font` in `index.html`, shrunk to their width so every icon fits, 2026-12-05, asked for). The court strip (Embassy module) folds into a "▸ The Court" tab over the map's bottom left corner with the ◂ at its start, and back, the map or the choices taking its room (`courtFolded`, `foldCourt` in `pincer/ui.scala`, remembered as `<settingsKey>.court-folded`; 2026-12-05, asked for); on a phone held upright it is a strip under the map (it wasn't placed there before), and folded, a two-line tab at the right end of the log strip, the log that much narrower (2026-12-07, asked for: over the map's corner it hid hexes; `tabW` in `layout`, `styles.courtTabSide`). On the main menu since 2026-11-24 (`HRF.menuMetas`). "How to Play" on its menu (and Company of Heroes') links the publisher's own pages and explains the site's controls, never the rules (`Meta.howToPlay`, `howToPlayLinks`, `howToPlayMenu` in `hrf.scala`, URL `/play/<meta>/how-to-play`; 2026-11-24). "Tutorial" on its menu (2026-11-27, asked for after Company of Heroes'; the core `tutorialMenu`, URL `/play/pincer/tutorial`) teaches the rules as played here in nine lessons (`Tutorial.lessons` in `pincer/tutorial.scala`), then a practice game as Red against the Green Easy bot (hidden `TutorialOption`) with a "Tutorial tip" above each choice (`Tutorial.tip`, `preinfo` in `pincer/ui.scala`), "Hide tips" and "Tutorial Lessons" as in Northgard's; How to Play points to it; `PINCER_TUTORIAL=1` in `pincer.Host` lists the choices with and without a tip. Online features like Root's and Northgard's (2026-11-27, asked for, `pincer/online.scala`): a Ranked or Unranked choice online (`RankedGame`, `UnrankedGame`) and its own Rankings ladder (each player a side, the Royal Seals the score), each player's colony in the games list (`overview`), turn ping reasons (`TurnReasons`: an attack, a counter-action, a peace offer, a surrender, a prisoner, the Founder's Oath, the harvest, setup; `sideReasons` in `good-game/TurnPings.scala` words them, with the color's emoji) and the Pamphleteer's jests (`Jests`: a frigate captured, a Royal Seal lost, war declared, a colony taken; `pamphleteerJests` in `good-game/Heckler.scala`). "Leaders and Lore" (2026-12-03, the owner's fan module after Arcs' Leaders & Lore, designed in the Claude Doc "Pincer Leaders and Lore: design proposal"; `LeadersAndLoreOption` in `pincer/leaders.scala`, a setup toggle under Fan content, counted in ranked games) gives each player one of 8 historical Leaders (Champlain, de Ruyter, Vauban, Colbert, Prince Rupert, Gustavus Adolphus, George Wade, Lord Charles Hay: a start and a lasting ability) and one of 8 Lore (Flintlock, Wisselbank, Westphalia, Tull's Seed Drill, Coehoorn Mortar, Turnpike Trust, Harrison's Chronometer, Lloyd's: a lasting edge), drafted in a three-pass snake draft where each turn takes a Leader, a Lore or places the starting colony, the last in the third pass going first; cards drawn by `pincer/tools/leaders-art.py` from public-domain pictures, shown on the player panels. The Embassy module (2026-12-04, the owner's, after Arcs' court; Claude Doc "Pincer Embassy module: design proposal") puts Leaders and Lore and "The Court" (`CourtOption`, `pincer/court.scala`) in one "Embassy module (fan content)" section, each playable alone: a court row of players + 1 of 11 Charters (lasting while one of their owner's Ambassadors staffs them) and 9 Intrigues (once), Ambassadors (6 each, recruited for 2 Wheat or Fish straight onto a row card; drawn as the Arcs agent in the player's color since 2026-12-06, asked for) and Secure in Build (a majority, as in Arcs, then the card's one resource card; rivals' Ambassadors on it go home at peace, are taken hostage at war), hostages from annexing a rival's colony (all its Ambassadors on one row card, once per colony per war) and a fifteenth seal, the Cabinet Noir (the most hostages; Ransom: a captive back for 3 bank cards); every new game's hidden `EmbassyRework` gives each Leader a con and five a court perk (`LeadersAndLore.cons`, `perks`; the `-embassy` cards), Peace of Westphalia an Intrigue at each peace, and without the Court leaves Champlain and Westphalia out of the draft; art by `pincer/tools/court-art.py` and the 20 court cards by `pincer/tools/court-cards.py` (public-domain pictures from Wikimedia Commons); the court is its own pane, like Arcs' and Northgard's (`courtStatus` in `pincer/ui.scala`: the row with each card's Ambassadors, then each player's secured Charters, a tap opening a card; 2026-12-05, asked for); `PINCER_COURT=1` in `pincer.Host`. `pincer/RULES.md` has the rules as played and the draft's open questions (the Boar's War penalty
isn't in it yet), `pincer/HANDOFF.md` the state, files and testing (`pincer.Host` bot games, `pincer.Dump`).

Company of Heroes is shared with the public from its own site (2026-12-15: Bad Crow Games allowed it; Northgard's publisher too, the same day).
`/coh` on the main site redirects there (the site in the server's `good-game/sites` whose meta is `tactics`, else `/play/tactics`). Until the
same day `/coh` turned on a browser mode showing only Company of Heroes (localStorage `hrf.coh-only`); it was taken out, as the owner couldn't
get back to the main page, and the main site's client clears that key on load (`SingleGame.leave`).

Separate sites (2026-12-15, owner: a site of its own for Company of Heroes, and one for Northgard; no Discord on them, it stays the main
site's): each is an address the same server answers with one game, from the same games, players and rankings (`good-game/Sites.scala`).
The server's file `good-game/sites` (not in the repository) lists them, a line "<address> <meta>" each (`tactics`, `nort`). A site's pages
load its own build of the client, which holds only that game: `HRF_SITE=tactics sbt fullOptJS` (or `nort`) builds
`target/site-<meta>/scala-2.13/hrf-<meta>-opt.js` (`hrfSite` in `common.sbt`), with `sites/<meta>/site.scala` in place of the main
site's `sites/all/site.scala` (the game list, the main page, the Root, Cyclades and Arcs menus; `Site` is all the core knows of the games,
and `sites/*/games.scala`, `SiteGames`, what the JVM build needs). In it the game's menu is the main page, My Online Games, My Account and
the rankings show only its games (`SingleGame`, which is also the main site's `/coh` mode), About names only its publisher, and every
Discord part (turn pings settings, roles, the LFG catalog) is gone (`Site.discord`). The server serves such an address only that build, the
fonts, the page's few pictures, `webp2/<meta>/` and the game's `webp2/lfg/emoji/` pictures (`Sites.serves`), redirects its other pages to
the game's menu, refuses `/discord`, `/lfg`, `/tournament` and `/art`, and a game whose lobby is written through it is kept in
`good-game/site-games.tsv` and gets nothing in Discord (`Sites.local`, checked by `TurnPings` and `Heckler`), unless its site's turns webhook is set: the changes `tactics-site-turns <url>` and `nort-site-turns <url>` (2026-12-16, asked for: coh.clean5110.com's games in Bad Crow Games' Discord, the main site's in its own) send that site's games' posts, turn pings, final scores and the Propaganda War there (`TurnPings.slotOf(meta, game)`, `discordFor`, threads in `turns/threads-<meta>-site.tsv`, Watch links to the site's address, `Sites.hostOf`); such a game's lobby gets its opening post (title, a line per seat with what it plays, bots by level, and the Watch link) there too, and any game whose thread doesn't exist yet gets that post before whatever comes first (`introduce` in `TurnPings.post`; 2026-12-18: The Mill by the Hedgerow's thread opened with the Major's Round 1 report), never the hecklers' jabs, which are the main server's (`hecklable`). Posts through `tactics-site-turns` that carry no persona of their own go out as The Major with `the-major.png`, as the webhook there was made by hand (Bad Crow's "CoHBGWH", Discord's default picture; 2026-12-16, asked for: "brand the turn pings"; `TurnPings.sitePersona`, used by `Tournament.post`). With it set, `coh-announce` (and `nort-announce` with `nort-site-turns`) also posts each announcement in one thread of that forum, "Signal Corps updates" (`Announce.siteThread`, kept under the key `announcements` in that site's threads file; asked for the same day). One certificate covers every
address: `setup-https.sh <main address> "" <site address> ...`. After changing client code (the core, `tactics/` or `nort/`), build the
site clients too and commit their `.js` (not their source maps).

Company of Heroes: The Board Game, 2nd Edition (Bad Crow Games; a work in progress the owner's team helps test; asked for on
2026-11-23) is in `haunt-roll-fail/tactics/`, listed as "Company of Heroes" (once "Tactics"; 2026-11-24) (meta `tactics`, URL `/play/tactics`, on the main menu since
2026-11-24): the core rulebook (RulesPal's copy), any two of its five factions (US Forces, Wehrmacht, and since 2026-11-24 British Forces, Soviet
Forces and Oberkommando West, read off their Building Boards in the mod, with their eighteen core Commanders; the OKW's SWS truck converts into its Tier Buildings,
the British and OKW build Emplacements; `tactics/RULES.md`, Factions) on the Mission Booklet's six 2-panel core missions (the setup's
Map choice, `MapChoice`, 2026-11-24: Moro River, the default, Across the Don, Between Two Rivers, Ardennes Forest, Frozen Lake and Road to
Moscow, maps in `tactics/missions.scala` made by `tactics/tools/missions.py`, with Ice, the Cathedral and multi-hex Buildings on the Ardennes
panels; games made before the choice play `MoroRiverFirst`; since 2026-11-25 also the booklet's 1-panel skirmishes The River and Frozen Pond and its 3-panel team maps Between Two Rivers and Ardennes Forest, `MapData.panels`, made by `tactics/tools/missions-panels.py`; and ten 2-panel Large Map Pack missions on the Hill 331, Trois Ponts and Stalingrad panels, with Stalingrad's Ice and Hill 331's Bunker, `Board.bunkers`, made by `tactics/tools/missions-lmp.py`; and the other 27 LMP missions the mod has bags for, on the Monastery panels too, on 2, 3 and 4 panels in a row, with the Hill 331 3 Way and Cologne 4 Way free-for-alls (`MapData.players`), made by `tactics/tools/missions-bags.py`, which turns panels round as the bags and booklet do; and the booklet's last missions, the ones with no bag (their Control Points found on the booklet's pictures by `tactics/tools/booklet-tokens.py`) and the square 4-panel missions and 5 Way free-for-alls as maps of two rows of panels (`MapData.rows`, hexes past Z named AA...), made by `tactics/tools/missions-grid.py`; the setup toggle Optional Modular Bunkers, `OptionalMapFeatures`, adds the bunkers some missions mark, `MapData.optional`; the setup shows the maps in one Map folder, folded to the map picked, in sections by the booklet's chapters (`MapChoice.section`, `ordered`), each map a wide tile (the core hook `optionTileWide`) with a thumbnail marking its Spawn Areas and Control Points, `webp2/tactics/images/thumb/`, drawn by `tactics/tools/map-thumbs.py` from `tactics.MapDump`, and its panels and players; 2026-11-25), its Full Game Rules in every new game
(the setup's Rules choice, `FullGameRules`, 2026-11-24: Operations deck, Retreats, Assaults, Overwatch, firing arcs and Heavy Vehicle
facing, HE Splash, Frontal Armor, destructible Buildings, Moro River's tank traps; `game.full`) with its thirty core Commanders (the
setup's Commanders choice, `DrawCommanders`, 2026-11-24: `tactics/commanders.scala`, cards cut from the Faction Guide by
`tactics/tools/commander-art.py`) or its First Game Rules (`FirstGameRules`,
and every game made before the choice, which replay unchanged), with the Building
Boards, map panels and books of the Tabletop Simulator mod 2314664989 (`tactics/tools/tactics-art.py`, images in
`webp2/tactics/images/`; the map's lines read off the art by `tactics/tools/map-edges.py` and `map-data.py` into `Board.data`).
Since 2026-11-24, three to five players play team games (six, 3v3, since 2026-11-27, on maps of three panels or more, and seven or eight, 4v4, since 2026-12-04, on maps of four panels or more, `Meta.panelsFor`, a side's fourth player taking a second seat; a new game for 6 defaults to Between Two Rivers (3 panels), for 7 or 8 to Six Bridges: or a faction takes a second seat, "Wehrmacht II", `SecondFaction` in `tactics/game.scala`, playing its first's boards and art with "II" on its tokens), Allies (US, British, Soviet) against Axis (Wehrmacht, OKW, and since 2026-11-27 the Desert Warfare expansion's Deutsches Afrikakorps, `DAK`, its three Building Boards from Bad Crow's "3rd printing balance changes" sheet, a Google Doc the owner shared; its twelve Commanders since the same day, `dak-*` in `tactics/commanders.scala`, cards and tokens by `tactics/tools/dak-commander-art.py`; its seventeen Lost Brigades since 2026-11-28, `brigades.scala`, cards and tokens by `tactics/tools/dak-brigade-art.py`; the sheet's Barricade, Blitz Cubes and Planes with anti-air since 2026-11-28, setup toggles in a "3rd printing" section, `Barricades`, `BlitzCubes`, `Planes` (a unit carrying orange Blitz Cubes shows an orange cube and their count beside its health, in the Blitz Cube's orange from the mod's bag, as the game prints no icon for it, and the log's "an orange cube", the unit's info and Icons open the rules, `blitzRules` in `tactics/ui.scala`; 2026-12-15, asked for); under every unit's health a small row of its upgrades, bought or given by its Commander, each by the Building Boards' symbol on the faction's colour, so they show without tapping the unit (`mapUpgrades`, `upgradeIcons`, `upgradeImage` in `tactics/ui.scala`; Discord, 2026-12-15, asked for; display only; the unit's info also lists the Commander's as "From the Commander"), and every one of its 37 new Commanders since 2026-11-28, `ThirdPrintingCommanders`, the owner's "3rd printing" toggle for the core factions' new cards (`Commander.printing`), and its 26 new core Lost Brigades since 2026-11-28, `ThirdPrintingBrigades`, `Brigade.printing`, cards and tokens by `tactics/tools/core-brigade-art.py`; and its Troop Transports (boats, `TroopTransports`), the Black Gold and Twin Beaches panels (Fortifications, Sea, Anchorages, permanent barbed wire, `board.scala`) and its 17 1v1 scenarios, the Map folder's "3rd printing" section, by `tactics/tools/missions-printing.py` and `boat-art.py`, since 2026-11-28), sharing VPs
(3 more to end), sight and Control Points, 2 starting Infantry each, teams alternating turns and purchases (`teams`, `mates`, `foe`,
`nextTurn`, `interleaved` in `tactics/game.scala`; two players are two teams and play as before), and three the Mission Booklet's
3 Way Free-for-all on Moro River (`MoroRiverFFA`, `MapData.areas` and `trigger`; VP to every player who damaged a destroyed unit).
Online features like Root's and Northgard's (2026-11-27, asked for, `tactics/online.scala`): a Ranked or Unranked choice online (`RankedGame`, `UnrankedGame`, also `/coh`'s `ranked`) and its own Rankings ladder (a team one side, its VP the score, the map in the Maps stats), the map and the factions in the games list (`overviewIcons`, the maps' pictures `webp2/lfg/emoji/coh_<map>.png` made from the setup thumbnails), turn ping reasons (`TurnReasons`: setup, the Operation card, the Damage Phase's fire, bracing, smoke, Final Retreats, demolitions, the Supply Phase; worded in `good-game/TurnPings.scala` with the faction's emoji) and the Assault Specialist's jests (`Jests`: a unit destroyed, a Control Point neutralized; `sergeantJests` in `good-game/Heckler.scala`). Each Commander has an icon of its own, its signature unit's token (no two alike within a faction; Ranger Company the Major, the Wehrmacht's Tank Buster Doctrine the Panzer Grenadiers, the OKW's the Raketenwerfer) or, for Festung Support, Lightning War and Italian Desert Raid, a drawn gold insignia (`tactics/tools/commander-icons.tsv` and `commander-icons.py`, into `webp2/tactics/images/overview/overview-<commander id>.webp`; Garrett, 2026-12-11): My Online Games shows each seat as its Commander's icon in a ring of its faction's color once it has one, like Arcs' leaders (`overview` in `tactics/meta.scala`, `.hrf-ring-coh-*` in `index.html`), and the turn pings name the Commander after the faction's emoji (`TurnReasons.side` in `tactics/online.scala`, "US:Airborne_Company"); each of the 117 Commander names has its own ping lines (`good-game/CommanderLines.scala`, 2026-12-12, asked for): three jabs the Assault Specialist uses for Roast Me members on their own turn (the Commander's half the time, the faction's a quarter, the general lines the rest; `Heckler.sergeantOwn`) and three friendly lines, one under every other player's own-turn ping (`Heckler.friendly`, the owner's pick), keyed by the name's letters and digits, a name shared by factions one entry. Its Rankings show Company of Heroes 3's leagues (2026-12-01, asked for; `rankingTiers` in `tactics/meta.scala`, from coh3stats.com's wiki): Brass, Bronze, Iron, Silver and Gold with three tiers each at the game's Elo thresholds (1000, the start, is Bronze 2), Challenger 5 to 1 for the first five places at 1600+ (`RankingTier.top`, `RankingTier.of` in `meta.scala`), "Placement" before 5 games (`rankingUnplaced`), the leaderboard's key one pill per league (`leagues` in `hrf.scala`), and the mode filters 1v1, 2v2, 3v3, 4v4, FFA and Teams (`rankingModeNames`). Each league tier shows its Company of Heroes 3 badge on the Rankings pages (the Codex, the leaderboard's tier rows), as Northgard's leagues show theirs (`RankingTier.icon`, the `ranking` assets in `tactics/meta.scala`, the badges `webp2/tactics/images/ranking/` the Discord leaderboard uses; 2026-12-19, Garrett: it showed letters in circles). The end screen is after Northgard's and Pincer's (2026-12-13, asked for: it said only "Deutsches Afrikakorps won"): the winners' emblems, the line crowning them, the VP they finished with against the best rival, the map and round (the 3 VP for the most VP Control Points only as the table's row since 2026-12-18, Garrett: the line above the table said it twice), and a table of every player, the winners' columns in gold: VP from Control Points, for enemy units destroyed and the bonus, the total (and the team's), then Control Points held, enemy units destroyed, units lost, units on the map, Tier and XP (`Victory` and `GameOverReportAction` in `tactics/game.scala`; the counts are `Player.vpFrom`, `destroyed` and `lost`, kept as the game plays, so replays of older games show them too; display only). `tactics/RULES.md` has the rules as played and the readings, `tactics/HANDOFF.md` the state, files, testing (`tactics.Host`,
`tactics.Dump`, `tactics.Replay`; `TACTICS_RULES=first` for the First Game Rules) and what is next. The faction picker has an Allies and an Axis section, the second seats ("Wehrmacht II") folded under "Doubled Factions", opened by a tap and remembered per browser (`factionGroup`, `foldedFactionGroups` in `tactics/meta.scala`; `grouped` in `hrf.scala` keeps each group together under one heading; 2026-11-28). Teammates share Retreat Points in new games (hidden `TeamRetreatPoints`, `Meta.mandatoryFor`; Reinforce, Repair and sight were already shared). New games (2026-12-01) spawn under the Mission Booklet's spawn boxes on the four core maps and have the Control Points the booklet's pictures show where the mod's bags differ (hidden `BookletMaps`, `MapData.booklet` and `bookletPoints`, `withBooklet` in `tactics/board.scala`; Moro River, Trois Ponts, Carentan, Stalingrad, Hill 331, Caen, Hilltop Monastery), and the half hexes on the map's edges are never playable (hidden `NoEdgeHalfHexes`, `MapData.withoutHalves`; the owner's rule), a Spawn Area on a half row moving onto the whole hexes next to it. A unit's moves reach every empty hex its CP left take it to in one tap (`longMoves`, `LongMoveAction` in `tactics/game.scala`; ironhide on Discord, 2026-12-01), played as one Move after another and stopping where Overwatch hits it, in games with the hidden `MultiHexMoves` every new game gets; older games move a hex at a time; the bots don't take them. Units with a Wrench build barbed wire and tank traps (Full Game Rules, 2026-11-25; `defenseChoices`, `canAssault`, `destroyDefenses` in `tactics/game.scala`). The map shows the hexes each enemy's units moved through since it began its last turn, in its color: the hex left outlined in dashes, the hexes entered tinted, an arrow along the way (ironhide on Discord, 2026-12-01, "instead of watching the log"; `Trail`, `noteTrail`, `movesSince`, `turnStarts` in `tactics/game.scala`, `drawOpponentMoves` in `tactics/ui.scala`, rebuilt with the game, so display only); the Interface setting "Opponent Moves" (`ShowOpponentMoves`, the default, or `HideOpponentMoves`) turns it off. Attack Lines (Garrett, 2026-12-17: red lines for units attacking each other, as Root and Northgard mark their battles): an arrow from each unit to the unit or hex it fires at (attacks, strafes, HE Splash, shots at Buildings and defenses, rams), from the edge of its token with a dot of its faction's color, solid red while the Damage Phase is assigned and rolled, then faint and dashed through the Supply Phase, as a recap for players who weren't there, cleared when the next round's Maneuver Phase starts, as the units then move (Garrett, the same day); the Overwatch fired at a unit in the Maneuver Phase (machine guns, anti-air) in yellow, dashed, until that unit's player starts its next turn, as its move's trail; every team's, as the Damage Phase is simultaneous (`Fire`, `fires`, `firesResolved`, `noteFire` in `tactics/game.scala`, `drawAttackLines` and the `fireLines` layer over the units in `tactics/ui.scala`; each arrow a small canvas drawn turned, `CanvasImageAngled` in `sprites.scala`, as a canvas the size of a long arrow's box would use up a phone's canvas memory); rebuilt with the game, so display only; the Interface setting "Attack Lines" (`ShowAttackLines`, the default, or `HideAttackLines`) turns it off. Holding the red arrow button in the game info box, after Map info and Last roll info (shown while there are attack lines; over the map's bottom right corner until the owner's ask the same day, `holdRow`), or the L key, draws them over everything, labels and units too, at full strength with a white outer glow, until let go; otherwise they are drawn faint (about a third of their strength while the Damage Phase is assigned and rolled, a fifth for the recap), so they don't clutter the map (Garrett, the same day) (Bryk of Bad Crow Games on Discord, 2026-12-18: on a crowded map they hid under the labels; `fireGlow`, `glowButton`, the `fireGlowLayer` on top of the scene in `tactics/ui.scala`; display only). A flag button beside it, or the F key, held, draws every Control Point's resources and its holder's flag the same way, over everything with a white outer glow; the flags are drawn as before otherwise (Bryk, the same day: "I'd rather have control flags do this", maybe with a button of their own; `flagGlow`, `flagButton`, `holdButton`, `glowIcon`, the `flagGlowLayer` in `tactics/ui.scala`; display only). "Attack Ranges", the Building Boards' range symbol heading the player panels' units table, in the first row of the cracked heart's column, white while off and in the panel's faction color while on (after Northgard's Creature Moves; Garrett, 2026-12-10; first a button under the action pane, then over the map's bottom right corner; the crosshair redrawn centred on no background, `icon/range-bare` and `range-<faction short>`, by `tactics/tools/range-toggle.py`), shows and hides the reach of the unit picked, its menu open or the last unit tapped on the map, any team's (a tap then only picks it): each hex it can fire into tinted in its faction's color with a solid line round the area, the hexes a Building or Smoke hides that only its indirect dice reach fainter with a dashed line; minimum range, Firing Arc (set up, fixed guns; a Weapon Team's or Emplacement's arc, and so a machine gun's Overwatch, is a cone from the hex in front, only that hex at distance 1, in games with the hidden `ArcFromFront` every new game gets, `Board.inConeFromFront`, `ArcFromFrontAction(X)` switching a running game; ironhide on Discord, 2026-12-10: an MG facing south-east showed the hexes east and south-west of it; older games keep the 120 degree arc from the unit's own hex; a Heavy Vehicle's fixed guns and Frontal Armor use the same cone in games with the hidden `HeavyArcFromFront` every new game gets, `HeavyArcFromFrontAction(X)` switching a running game, as 4.1.3 and 5.7 say; ironhide, 2026-12-13: a Command Tiger beside an M10's front got its Frontal Armor) (an eye under it, in the second row, `icon/overwatch-bare` and `overwatch-<faction short>` by `tactics/tools/overwatch-toggle.py`, shows and hides the Overwatch of every set-up machine gun on the map at once, any team's, Full Game Rules only: the hexes `game.covers` gives, its own hex too, hatched in its faction's color with a solid line round them; `showWatch`, `watchCell`, `drawWatch`; Garrett, 2026-12-11; display only; with Planes it also puts the boards' anti-air symbol, framed in the faction's color, on each hex an anti-air unit's Overwatch reaches, `game.aaCovers`, `aaWatchers`, `aaBadge`, asked for the same day) (Overwatch is explained in a set-up machine gun's unit info, its Building Board row legend and Icons, the Facing line there and the tutorial's arc lesson describing the cone; 2026-12-10, asked for: only the tutorial mentioned it) and range bonuses count; since 2026-12-17 (Garrett: "make sure it's consistent across every single unit"; its 2026-12-12 Overwatch hatching over a facing-limited gun's reach is gone, as it meant two things and covered all of a set-up unit's area) the tint is strong with a solid line where every one of its attack dice reaches and pale with a dashed line where only some do (a turret's dice outside a fixed gun's arc, past the close-range dice's hex, indirect dice over a Building or Smoke beside direct ones; an all-indirect unit is strong there), the Building Boards' sight symbol is crossed out on each hex of it no unit of its team sees or holding a Camouflaged enemy it can't see (`seesHexBy`, `seenBy`; Camouflage is shown on the board, so nothing hidden), and a unit that can't fire now (pinned, rested, packed up, retreating) gets only the dashed outline, no tint, all round a packed-up unit (`diceAt`, `unseenMark`); nothing names the unit in the game info box, as asked (`showRanges`, `rangesOffered`, `rangeCell`, `reach`, `drawRanges` in `tactics/ui.scala`; display only, this page's view). The Damage Phase's log gives each damaged unit a line under its damage: each attacker with the dice it put on it, each HE die followed by the face it rolled, "HE: face" (2026-12-05, ironhide: the two icons read as two dice; the Defense Dice line starts "Defense roll:"), (splash and Commander strikes after), then its Defense Dice and where they came from (the Defense Matrix, Cover, Frontal Armor, the unit's Defense...), then the sum, "→ 3 hits − 1 saved = 2 damage" (Flame added, as it can't be saved; `damageSum`; ironhide, 2026-12-05, still couldn't follow it), in place of one line of every HE die and one of every Defense Die rolled (ironhide on Discord, 2026-12-01: a side's dice were lumped together; `diceNote` and `Hit.note` in `tactics/game.scala`; display only, as the log is rebuilt by replaying). The game info box beside the map (laid out on 2026-12-18, ironhide on Discord: he read the dice faces, a soldier and a tank, as unit icons, and opened the dice window by accident) starts with an online game's title, then the map's name, "Round 4 · Supply Phase", the last roll under a "Last dice rolled" heading with each die framed as a die (`boxDie`), and two buttons pinned at its bottom, "Map info" and "Last roll info", the only things in it that open a window (`gameStatus` in `tactics/ui.scala`; display only); "Map info" opens the map's name, Optional Modular Bunkers (when the map marks any), the rules and the game length (shown only there since 2026-12-06, asked for: `rulesNotes`; the Maneuver turn's CP left, turn count and Operation, also in the box until then, are a line under the current player's name in its panel, `maneuver` in `factionStatus`; three lines: the CP left as the game's cubes in the player's color, three a turn, each spent one grayed out, as the game prints no CP icon (`game.cpCubes`, also above the units' menus in place of "Maneuver: 3 CP left this turn"; `icon/cube-<faction>` and `cube-spent` by `tactics/tools/cp-cubes.py`), then "Turn 3/5", then the Operation; the team that picked the Operation sees its real number of turns there, "Turn 1/4" and "Operation bottom: 4 turns", the others the side's max, `opsKnown`, 2026-12-14; the turn and Operation lines stay on the player's own panel while another player takes the turn, 2026-12-14), the map's setup picture, its section, panels and players, the map modifications and every option the game was made with (`mapLine`, `mapInfo` in `tactics/ui.scala`, the `thumb:` assets; since 2026-12-10, asked for, it ends with "A round, step by step" under the map info: the rulebook's own "Full Round - Step by Step" chart from its back cover, `reference:round-steps` by `tactics/tools/round-steps.py`, then how each step goes on this site, the current phase marked, `roundSteps`; 2026-12-02, a player couldn't tell which map a game was on); the box scrolls when its contents don't fit, `statusScroll`, as the map line pushed the dice out of sight on a phone). Display only. Under it, the last roll's dice, a line for each who rolled them: each team's first player roll, or in a Damage Phase each faction's HE dice and then each target's Defense Dice under the unit's name (`game.lastRollGroups`, filled by `resolve` and `resolveFull` through `heRolledBy` and `defenseRolledBy`, rebuilt by replaying; 2026-12-06, asked for: who rolled what); tapping them explains the Damage Die (`"dice-info"` in `tactics/ui.scala`), starting with "The last roll": the same lines, each HE line followed by the hits its dice are worth and each target by what the roll came to for it, the hits, the saves, Flame, the damage and the health left or destroyed, a target with no Defense Dice too (`heWorth`, `rollOutcome`, the outcomes set once the damage is applied; 2026-12-07, asked for: what the dice mean for the units, in that window, not in the box), and the Building Boards link that was under them is gone, as the player panels' tier opens the boards. Display only. Its player panels are laid out as Pincer's and Northgard's (2026-12-04, asked for; `factionStatus` in `tactics/ui.scala`): the player's name after the faction's emblem, tapped, the faction's name on every panel, and back, as in Root (`showFactions`, `"swap-names"`; display only); each number under its icon in one table: Manpower, Munitions, Fuel, XP (the medal), the tier (a thumbnail of that tier's Building Board, as the art has no tier icon; tapping it, the Building Boards), Control Points (the faction's flag) and VP (the team's in brackets; tapping it, a window on how the game ends and where VP come from), the next Supply Phase's income in green under the resources and VP; the units in a second table, a column per kind with its token over the count of its healthy units, and when any are hurt a row of the hurt counts in red under it (the two rows add up) headed by a small cracked heart (`icon/heart-cracked`, by `tactics/tools/cracked-heart.py`; the thumbnails `boardicon/` by `tactics/tools/board-icons.py`), each unit's health in the hint; the Commander and the Lost Brigade each on its own line, underlined, as tapping them opens their cards (2026-12-04, asked for); the panels' pane is tall enough for all of it (`BasicPane("status"` in `layouts`), and scrolls with a thin scrollbar when it isn't (`styles.fstatus`; the bottom of the unit table was cut off). The setup's Expansion Transports (2026-12-03, asked for): a vehicle carrying Infantry shows the Building Boards' Transport icon (cut from the Willys Jeep's row by `tactics/tools/unit-rows.py`, `status/transport.webp`); tapping a unit shows its Building Board row (`row/<unit>-<faction>`, same script, `Meta.boardRows`; a Commander's or Lost Brigade's unit its card, a plane its token, what it cost, its 3-Munitions attack and how it flies, 2026-12-05: it showed the Commander's card), where it is, its stats and its state (`squadInfo` in `tactics/ui.scala`), a vehicle naming its passenger and the passenger its vehicle, each tappable for the other's info; under it, "Reading the board, symbol by symbol" reads the row's symbols for a beginner, each beside the board's own symbol (health, range, attack dice, what hurts it, bonus icons, price, each upgrade; `rowLegend` in `tactics/ui.scala`, the symbols `glyph/` cut by `unit-rows.py`, the hearts and price circles also written with each number, `Meta.glyphNumbers`; 2026-12-03, asked for as a "hieroglyphic translator"), the window scrolling; the same symbols stand everywhere the game draws one (2026-12-03, asked for: "use those official icons whenever and wherever you can"): the log's damage types and Defense Dice, the upgrades, the unit list and info (health, range, sight, Defense, Speed, Pinned, Slow, Packed up), the map's damage markers and its units' hearts, and a "Building Board symbols" section in Icons, as small cream badges in `icon/` (the hearts also cut out of the parchment, `-bare`, for the map; `icons` and `hearts` in `unit-rows.py`, eager assets), and the LFG bot shows the faction emblems (`pick:tactics:<faction>` in `icons.tsv`, `sidePicture` in `good-game/Lfg.scala`) and the 3rd printing and Commander options by those symbols (`tools/lfg-emoji.py`; the turn pings keep Unicode, as a webhook can't post the bot's emojis); on your turn "About <unit>" under the unit's open menu shows it; the Building Board rows include the Afrikakorps'; the unit list says "carrying ..." and "aboard the ..." (`unitNote`), `/card` also has each unit's Building Board row (beside its token, then named "<unit> (token)") and the Transport icon (`lookup-index.scala`), and the Maneuver lesson and the Board and Leave tips explain transports. Units with a Wrench build barbed wire and tank traps (Full Game Rules, 2026-11-25; `defenseChoices`, `canAssault`, `destroyDefenses` in `tactics/game.scala`); in games with the hidden `AssaultDefenses` every new Full Game Rules game gets, a unit may Assault the Barbed Wire or Tank Trap keeping it out of an empty hex, firing from there at any target meanwhile, holding the hex if they are destroyed that Damage Phase, else falling back; the map's tank traps can be assaulted too but are never destroyed, so a Vehicle assaulting one always falls back (`DefenseAssaultAction`, `defAssaults`; 2026-12-09, ironhide on Discord, rule 6.0's first Assault Clarification). The setup's Expansion
Commanders toggle (`ExpansionCommanders`, `Commander.pool` in `tactics/commanders.scala`, 2026-11-24) adds the expansion packs'
Commanders to the draw: all 44 of the five factions (Faction Guide pages 11 and 12, 17 and 18, 23 and 24, 29 and 30, 36 and 37, cut by `tactics/tools/commander-art.py`).
"Tutorial" on its menu (2026-11-25, asked for as "some new players need a tutorial"; the core `tutorialMenu`, URL `/play/tactics/tutorial`) teaches as the US Forces in two parts (`Tutorial.lessons` in `tactics/tutorial.scala`), the First Game Rules in eight lessons, then the Full Game Rules and the Commanders in seven more (asked for the same day), each part ending with its own practice game against the Wehrmacht's Easy bot on Moro River (hidden `TutorialOption`; kinds `tutorial` and `tutorial-full`; the core `tutorialGames` and `tutorialLessonGroup` hooks, which give Northgard its one game as before) with a "Tutorial tip" above each choice (`Tutorial.tip`, `preinfo` in `tactics/ui.scala`), "Hide tips" and "Tutorial Lessons" (opening the game's own part) as in Northgard's; `TACTICS_TUTORIAL=1` (or `full`) in `tactics.Host` lists the choices with and without a tip.
Its bots (2026-12-14, asked for): "Easy" (`BotXX` in `tactics/bot.scala`), "Hard" (`BotHard` in `tactics/bot-hard.scala`, from the strategy players and the designer give on BoardGameGeek's forums: it values each choice by trying it on the game, the real dice for the damage a hex would take and deal, the Control Points walked to round the rivers (`HardPaths`), focus fire and pins, counter purchases and Retreats; it won 92% of 560 headless games against Easy on seven maps, `TACTICS_HARD=<faction>` in `tactics.Host`; made harder on 2026-12-19, Garrett: "needs to be harder and smarter": units placed by what their fire adds to their team's on a target, teammates splitting the Control Points, upgrades valued against the enemy's units and less caution, 70% of 640 games against the bot as it was and 98% against Easy, `HARD_OLD=focus,claim,upg` plays without them) and "Ironbotos" (`tactics/ironbotos.scala`, after Northgard's Robotos: the Hard bot with 2 more starting Infantry, 2 more Manpower, Munitions, Fuel and XP each Supply Phase and a free tier 1 Infantry squad each Supply Phase, `IronFreeAction`; a seat set to it gets the hidden `IronbotosOption` from `Meta.botOptions`, so every client and replay agrees, `game.ironbotos`; `TACTICS_IRON=<faction>`; since 2026-12-19, Garrett: "play extremely aggressively and just try to overwhelm people and control points", it plays with other weights, the Control Points first (the enemy's most), little caution, Assaults, late Retreats (`aggro` in `HardEvaluation`; 77% against itself without them in 160 mirror games, `IRON_CALM=all` plays it the old way), and gets 5 CP a turn in new games, hidden `IronbotosFiveCP`, `Game.turnCP`, each unit still at most 3 a round; `TACTICS_IRON_OLD_CP=1`); in new games it also places its usual starting Infantry in the Spawn Area and its 2 extra ones and its free squad in the empty hexes next to it, so its teammates keep their room on crowded team maps (hidden `IronbotosOverflow`, `overflowHexes` in `tactics/game.scala`; Garrett, the same day), and gives one of its units a free +1 Speed Die in each Supply Phase, one a unit (hidden `IronbotosFreeSpeed`, `IronSpeedAction`; `TACTICS_IRON_OLD_SPAWNS=1`, `TACTICS_IRON_OLD_SPEED=1`, and `TACTICS_IRON_TRACE=1` prints its placements and Speed Dice). Games with a bot are Unranked. A Quick Game never picks a hidden option (`Meta.quickOptions` leaves out `hiddenOptions`; 2026-12-16, Bad Crow Games: a Quick Game as the OKW drew the hidden `IronbotosOption` for the person's own side, so they got 4 starting Infantry and a free squad every Supply Phase; every Company of Heroes Quick Game drew some, and could draw the `TutorialOption` too).
The factions' emblems (`webp2/tactics/images/emblem/<faction>.webp` and the main page's `<faction>-home.webp`; the panels, setup, My Online Games, the end screen and the Discord faction emojis `coh_e_<faction>`) are the Company of Heroes 2 video game's own emblems, cut out on a transparent background, and the Company of Heroes 3 coin for the Afrikakorps, which CoH2 lacks (2026-12-17, Garrett: the squares cut from the Building Boards kept the board's frame and rope; `tactics/tools/faction-emblems.py`, from the files coh2stats.com and coh3stats.com serve; the Discord emojis got new slugs, as the bot keeps an uploaded picture).
A Control Point's flag is in its holder's own color, a second seat's ("Wehrmacht II") too (`Faction.flag` in `tactics/game.scala`, `status/flag-<id>[-2]` by `tactics/tools/tactics-art.py flags`; 2026-12-16, Bad Crow's Bryk: the flags kept the colors from before the factions' colors changed, so the Wehrmacht's showed red beside the Soviets').
The Control Point flags' shape is each player's Interface setting "Control Point Flags" (`FlagSetting` in `tactics/meta.scala`, `flagOf` in `tactics/ui.scala`): a rectangle, the default (Bryk of Bad Crow Games on Discord, 2026-12-18: "rectangles just like our TP1", their first test print; Garrett: the default), the pennant it was before, or the faction's insignia in a frame of the player's color, drawn larger on the map (`status/flag-rect-<id>[-2]`, `flag-<id>[-2]`, `flag-insignia-<id>[-2]` by `tactics/tools/tactics-art.py flags`). Display only. The Discord flag emojis are the rectangles too since 2026-12-18 (`coh_fr_<id>`, `lfg-emoji.py`; Garrett: the reports still showed pennants).
Only a game's own map picture is loaded before it starts (`deferrable` in `tactics/meta.scala`; 2026-12-16, Bad Crow's Bryk on an iPhone on LTE saw a few blank hexes filling the screen: every game loaded all 70 map pictures, about 100 MB), and the map's scene takes the board's size, not the picture's (`scene` in `tactics/ui.scala`), so a picture that fails to decode leaves the hexes where they belong.
The log's Overwatch damage line (a machine gun's, or anti-air's against a plane) starts with the Overwatch eye in the firing faction's color and ends with the unit's health left, "(2 of 4 health left)", and a multi-hex move cut short by it says "stopped in D5 by Overwatch fire" (2026-12-18, ironhide on Discord asked for a log line when Overwatch damage is taken: the line was there but read like the moves around it; `watchMark`, `healthLeft` in `tactics/game.scala`; display only, as the log is rebuilt by replaying).
The hex under the mouse always shows its code (D3) under it: hovering redraws the map when the hex changes (`processHighlight` in `tactics/ui.scala`; 2026-12-18, Rudy on Bad Crow Games' Discord: the code came and went, drawn only when something else redrew the map). Display only.
A unit moves through any number of units in a row (allied or enemy) on its way to an empty hex, paying 1 CP a hex, as rule 4.1 allows, in games with the hidden `ThroughUnitsInARow` every new game gets (2026-12-14, That Dutch Guy on Discord: in Orchard past Farm a Scout Car went round its Sniper and Conscripts standing in a row, 4 CP where 3 would do; `onward` in `tactics/game.scala`, used by `longMoves` and `heavyOptions`); older games go through one unit at a time, and `ThroughUnitsInARowAction(X)` switches a running game.
The free moves a unit buys after its first CP (Armored Assault Tactics' Recon Mode, Emergency War Speed, Step on it and the Breakthroughs, Raid Point, Rapid Production, Bersaglieri's dash) are offered when that CP was the turn's last too, in games with the hidden `FreeMoveOnLastCP` every new game gets (2026-12-17, That Dutch Guy on Discord: in Crossing past Ford his T-70's first CP left the turn none, and Recon Mode wasn't offered, as a unit with no points left got no choices and the turn ended; `freeOnLastCP`, `freeMove` in `unitActions`, `tactics/game.scala`); older games end the turn there, and `FreeMoveOnLastCPAction(X)` switches a running game. `TACTICS_OLD_FREE_MOVE=1` in `tactics.Host` plays without it.
The Command Tiger's XP upgrade (the command marker) is bought in each Supply Phase for 2 XP, picking then the Vehicle that captures the next round, in games with the hidden `CommandMarkerEachRound` every new game gets (2026-12-14, Bad Crow's That Dutch Guy: "it's not a permanent upgrade"; `commandTigers`, `CommandBuyMenuAction`, `CommandBuyAction` in `tactics/game.scala`; `CommandMarkerEachRoundAction(X)` switches a running game); older games buy it once and put the marker on a Vehicle for free in each Maneuver Phase.
Smoke blocks Overwatch (4.1.4: "blocked by Buildings, Destroyed Buildings, or Smoke"; a machine gun in Smoke, or a smoked hex, covered only next to it) in games with the hidden `OverwatchSmokeBlocks` every new game gets (2026-12-17, Garrett's review of the Range and Overwatch views; `covers` in `tactics/game.scala`, `game.watchSmoke`); older games let Smoke through, and `OverwatchSmokeBlocksAction(X)` switches a running game. `TACTICS_OLD_WATCH=1` in `tactics.Host` plays without it.
Smoke follows the rulebook's Smoke box (p. 16) in games with the hidden `SmokeByTheBook` every new game gets (2026-12-12, asked for): a unit in a smoked hex can't spot for its team (it still attacks the units next to it itself; `spots`, `seenBy`, `seesHexBy` in `tactics/game.scala`) and indirect fire doesn't go past a smoked hex (`indirectPast`, also in the Attack Ranges); older games let the smoked unit spot and indirect fire go over Smoke (`SmokeByTheBookAction(X)` switches a running game). "Disrupting Pins" is still not modeled.
A line of sight or fire running along the edge of a Building, Destroyed Building or smoked hex is blocked, in games with the hidden `EdgesBlockSight` every new game gets (2026-12-15, That Dutch Guy and ironhide on Discord: in Orchard past Farm a 76mm AT Gun in F5 was offered an SdKfz 222 in J6, the line grazing the Destroyed Building in H6; `lineTouches` in `tactics/board.scala`, `blocked` and `buildingsClear` in `tactics/game.scala`; `EdgesBlockSightAction(X)` switches a running game); older games block a line only when both sides of the edge are blocked.
A line along a Building's or Destroyed Building's edge is not blocked again in games with the hidden `BuildingEdgesSee` every new game gets (2026-12-17, ironhide on Discord, with the rulebook's 5.6.1: "the attack line must fully intersect the two hex lines to be blocked, not just run along the edge of them"; in Bridge under Chapel his Mortar Emplacement in J4 wasn't offered the Building in J8, his Infantry Section in H7 seeing it along the edge of the Building in I7); a line touching a smoked hex's edge stays blocked (`buildingsClear`, `lineClear` in `tactics/game.scala`; `BuildingEdgesSeeAction(X)` switches a running game).
A line along a smoked hex's edge is not blocked either in games with the hidden `SmokeEdgesSee` every new game gets (2026-12-17, Bryk, Bad Crow Games' Creative Director, on Discord, answering the update for `BuildingEdgesSee`: "Smoke behaves like a building"): Smoke blocks a line only when it crosses the smoked hex, for fire, sight, Overwatch and indirect fire past Smoke (`lineClear`, `indirectPast` in `tactics/game.scala`; `SmokeEdgesSeeAction(X)` switches a running game; `TACTICS_SMOKE_EDGES_BLOCK=1` in `tactics.Host` plays without it).
Only a line that really runs along hex sides (straight north or south, or 30 degrees off east or west, corner to corner) is spared by a Building, Destroyed Building or Smoke beside it in games with the hidden `CrossedEdgesBlock` every new game gets (2026-12-19, Rudy of Bad Crow Games on Discord, River by Ford: the 76mm AT Gun in C11 was offered the Panzerjaeger in B7, the line cutting the corner of the Building in B9): a line through the middle of a hex side goes into both hexes there, crossing two lines of each (5.6.1), so either blocks it; the cube rounding found such a line on the side and took it for a run along it (`Board.lineCrosses`, `alongSides`, `alongBlocked` in `tactics/game.scala`). That also blocks Orchard past Farm's F5 to J6 past the Destroyed Building in H6 (the `EdgesBlockSight` report) while ironhide's H7 to J8 along the Building in I7 stays clear. Older games keep the old lines, and `CrossedEdgesBlockAction(X)` switches a running game. `TACTICS_OLD_CROSSED_EDGES=1` in `tactics.Host` plays without it.
A passenger whose vehicle's upgrade ends its Transport (the SdKfz 250's Mortar Halftrack, the Universal Carrier's flamethrower) leaves to an empty hex next to it that its player picks, in games with the hidden `PickPassengerExit` every new game gets (2026-12-14, a Bad Crow tester on Discord: it was put in the nearest empty hex toward a Retreat Point by itself; `PassengerExitAction`, `exitsFor` in `tactics/game.scala`; with no empty hex next to it, it falls back as before; `PickPassengerExitAction(X)` switches a running game). With the vehicle in its team's Spawn Area, the passenger stays in it (a Spawn Area hex next to the vehicle, else any empty one), as it is placed in the Supply Phase, in games with the hidden `PassengerExitInSpawn` every new game gets (2026-12-15, Discord: Assault Grenadiers leaving a Mortar Halftrack in I2 on Moro River were offered I3 and H3, in front of the spawn line; `upgradeExits`; `PassengerExitInSpawnAction(X)` switches a running game).
The units in a destroyed Building each Retreat to the nearest empty hex their player picks when there are several, one unit at a time at the end of the Damage Phase or of a Demolition, in games with the hidden `PickBuildingRetreat` every new game gets (2026-12-14, ironhide on Discord; rule 5.6.1's "towards any chosen allied Retreat Point"; `collapsing`, `fallBacks`, `BuildingRetreatStepAction`, `BuildingRetreatAction` in `tactics/game.scala`; older games put each in the one nearest a Retreat Point; `PickBuildingRetreatAction(X)` switches a running game). A failed Assault still falls back on its own.
Moro River's Spawn Areas are eight whole hexes each, F2 to M2 and B12 to I12, so each team's VP and Manpower point is 4 hexes from its spawn, in games with the hidden `MoroRiverSpawnAreas` every new game gets (2026-12-15, That Dutch Guy on Discord: moving the booklet's half-row boxes inward with `NoEdgeHalfHexes` took one hex too many, E2 and J12; `MoroRiverSpawns` in `tactics/missions.scala`, `moroSpawns` in `tactics/game.scala`; `MoroRiverSpawnAreasAction(X)` switches a running game).
Black Gold's Spawn Areas are seven whole hexes each, as long as the 3rd printing sheet's bars, B2 to H2 and G12 to M12, so the Munitions and Fuel point beside each (K4, D10) is 4 hexes away, in games with the hidden `BlackGoldSpawnAreas` every new game gets (2026-12-19, Rudy of Bad Crow Games on Discord: moving the half rows behind the bars inward added I2 and F12, 3 hexes from those points; `BlackGoldSpawns` in `tactics/missions.scala`); older games keep eight, and `BlackGoldSpawnAreasAction(X)` switches a running game. The other 3rd printing maps' bars were moved inward the same way and may have the same extra hex at an end (none reported yet).
Between Two Rivers' and Frozen Lake's Team 2 Spawn Areas take G12 too (G12 to N12, G12 to M12), the map turned round matching Team 1's (B2 to I2, B2 to H2), in games with the hidden `MirroredSpawnAreas` every new game gets (2026-12-16, Bryk of Bad Crow Games on Discord: in Crossing past Ford he couldn't spawn on his leftmost hex, while Team 1 had its rightmost; the booklet's Team 2 box left out the hex half under its inner end that Team 1's took; `MirroredSpawns` in `tactics/missions.scala`, `mirroredSpawns` in `tactics/game.scala`; `MirroredSpawnAreasAction(X)` switches a running game).
A Heavy Vehicle in Company of Heroes moving through an occupied hex spends a CP on each hex, each a move forward or backward that may turn one hex side before or after (4.1.7), so it may turn in the hex it passes through, in games with the hidden `HeavyTurnThroughUnits` every new game gets (2026-12-19, Bryk of Bad Crow Games on Discord: "Need to be able to move through an enemy unit"; his Luchs in J6 on Moro River could pass the Universal Carrier in I6 only straight on, where H6, which a vehicle can't enter, stopped it, not on to H5; `heavyOptions` in `tactics/game.scala`); older games go straight on through, and `HeavyTurnThroughUnitsAction(X)` switches a running game. `TACTICS_OLD_HEAVY_THROUGH=1` in `tactics.Host` plays without it.
A move through units in Company of Heroes (one, or any number in a row with `ThroughUnitsInARow`) may end in an Assault on the enemy unit past them, 1 CP for each hex moved through and 1 for the Assault, and a passenger leaving its vehicle moves through units like any move, to an empty hex past them or into such an Assault, in games with the hidden `AssaultThroughUnits` every new game gets (2026-12-19, Bryk of Bad Crow Games on Discord: in Crossing past Ford his Panzer Grenadiers in a Kubelwagen in B9 wanted to leave through the Soviet Scout Car assaulting in B8, not stopping there, and Assault the Conscripts in B7; a passenger was offered only the empty hexes next to its vehicle; `throughAssaults`, `leavesThrough`, `ThroughAssaultAction`, `LeaveThroughAction` in `tactics/game.scala`); a passenger still never Assaults the hex next to its vehicle straight from it. Older games keep both out, and `AssaultThroughUnitsAction(X)` switches a running game. `TACTICS_OLD_ASSAULT_THROUGH=1` in `tactics.Host` plays without it.
A passenger in Company of Heroes may board another empty transport of its own next to its vehicle for 1 CP ("left Kubelwagen 3 and boarded Kubelwagen 1"), beside "Leave to" an empty hex (2026-12-18, Bryk of Bad Crow Games on Discord: Panzer Grenadiers couldn't hop from one Kubelwagen to the next, as a passenger was offered only the empty hexes; the passenger branch of `unitActions` and `EmbarkAction` in `tactics/game.scala`). It only adds a choice, so no option.
An assaulted unit (or one assaulting a Battlefield Defense) builds no Sandbags, as it already built no Barbed Wire, Tank Trap or Barricade (4.1.2), in games with the hidden `NoSandbagsWhenAssaulted` every new game gets (2026-12-18, Bryk of Bad Crow Games on Discord: "Assaulted units cannot build battlefield defenses"; assaulted Grenadiers in E7 were offered Sandbags; `sandbagsBarred` in `tactics/game.scala`); older games still offer them, and `NoSandbagsWhenAssaultedAction(X)` switches a running game. `TACTICS_OLD_SANDBAGS=1` in `tactics.Host` plays without it.
A unit with two Wrenches (Sturmpioneers, the Assault and Combat Engineers, Guastatori...) builds two Battlefield Defenses for 1 CP, as rule 4.1.1 says: after Sandbags, Barbed Wire, a Tank Trap or a Barricade it is offered a second one for free, or "Build nothing more", in games with the hidden `TwoDefensesPerCP` every new game gets (2026-12-16, Corin of Bad Crow Games on Discord: no "build x2 with 2 wrenches on Sturmpioneers"; `freeDefense`, `buildDefense`, `SecondDefenseDoneAction` in `tactics/game.scala`); older games build only Barbed Wire and a Tank Trap together, and `TwoDefensesPerCPAction(X)` switches a running game. `TACTICS_OLD_DEFENSES=1` in `tactics.Host` plays without it.
Every teammate in a Company of Heroes team game collects the Manpower, Munitions and Fuel of every Control Point the team holds, as the rulebook says ("the corresponding income on each team member's HQ board increases by one"), a Victory Point Control Point's VP still counted once, for its holder, as the team's VP are its players' together, in games with the hidden `TeamPointIncome` every new game gets (2026-12-18, Phayd415 on Bad Crow's Discord: three teammates collected different amounts; `incomePoints` in `tactics/game.scala`); older games gave each player only their own points', and `TeamPointIncomeAction(X)` switches a running game. `TACTICS_OLD_TEAM_INCOME=1` in `tactics.Host` plays without it. With it, a team player's panel splits the income: the row under the stock, headed by the faction's emblem, is what the player's own Control Points (and the base 1) give, and a row under it, headed by the team's marker, what the teammates' points add (their VPs going to the team; `mateIncome`, `split` in `tactics/ui.scala`; Garrett, 2026-12-18); none for a player alone on their team. In every team game the panel's VP is the team's together, as VPs count together, and tapping it lists each teammate's VP by where they came from and its next Supply Phase's (`"vp"` in `tactics/ui.scala`; Garrett, 2026-12-18; it showed the player's own with the team's in brackets).
A unit that Retreats on its team's turn in Company of Heroes makes no more Retreat in that round's final Retreats, as a unit Retreats once a round (rule 4.2: "each round, all Retreating units may choose their Retreat Point, moving up to six hexes toward it"), in games with the hidden `OneRetreatPerRound` every new game gets (2026-12-18, Bryk of Bad Crow Games on Discord: "My Sturms I chose to retreat mid round, so they already retreated this round, they do not get to retreat again"; `oneRetreat`, `finalMoved` in `tactics/game.scala`); a Retreat started in an earlier round still goes on there. Older games move it again, and `OneRetreatPerRoundAction(X)` switches a running game. `TACTICS_OLD_RETREATS=1` in `tactics.Host` plays without it.
A forced Retreat in Company of Heroes (a failed Assault, on a unit or a Battlefield Defense, or a destroyed Building) ends in the nearest empty hex closer to a Retreat Point than where it starts, the player picking among several, else the nearest empty hex as before, and a unit falling back from an Assault, a Vehicle and its passenger too, is Retreating until the round ends, so it doesn't capture or neutralize in the Supply Phase (rule 6.0: "This Retreat occurs even for units that do not normally Retreat, such as Vehicles"), in games with the hidden `ForcedRetreatTowardPoint` every new game gets (2026-12-18, Bryk of Bad Crow Games on Discord: in Crossing past Ford an SdKfz 222's failed Tank Trap Assault fell back two hexes across the river, away from its Retreat Points, where he wanted the three hexes next to his Panzer Grenadiers, and a Scout Car that failed its Assault, a Sniper aboard, captured a Control Point; `fallBacks`, `fallBackTo`, `FallBackStepAction`, `FallBackAction` in `tactics/game.scala`); older games keep the old way, and `ForcedRetreatTowardPointAction(X)` switches a running game. `TACTICS_OLD_FALL_BACK=1` in `tactics.Host` plays without it, `TACTICS_FALLBACK=1` prints each pick.
A Heavy Vehicle falling back from a failed Assault faces the way it moved, the side of its new hex away from the hex it left, in games with the hidden `FallBackFacing` every new game gets (2026-12-19, Rudy of Bad Crow Games on Discord: "when a tank retreats from a failed assault it should change the facing on how it moved as well"; `movedFacing`, `fallBackTo` in `tactics/game.scala`); older games keep the facing it assaulted with, and `FallBackFacingAction(X)` switches a running game. `TACTICS_OLD_FALL_BACK_FACING=1` in `tactics.Host` plays without it.
In Company of Heroes games made from a Discord post or an open table, the team without the host picks whether it goes first or second, with no roll, as the host picked the map and their side (2026-12-17, Bryk of Bad Crow Games on Discord; the rulebook's competitive play box, 4.0): `Lfg.create` adds the hidden `HostOption(<host's faction>)`, and with two teams `firstPlayer` in `tactics/game.scala` asks the other team's first player (`TurnOrderPickAction`) instead of rolling; free-for-alls, local games and older games roll. `TACTICS_HOST=<faction>` in `tactics.Host`.
Moro River's Team 1 Fuel and Munitions point is at I5, as Bad Crow's erratum (a sticker for the 2nd edition's Mission Booklet) has it, not at I4 where the booklet's picture put it (2 hexes from the Team 1 Spawn Area, Team 2's E9 being 3 from its own), in games with the hidden `MoroRiverPointErratum` every new game gets (2026-12-16, Corin and Bryk of Bad Crow Games on Discord; `MoroRiverErratum` in `tactics/missions.scala`, `moroErratum` in `tactics/game.scala`, `MapData.withPoints`; `MoroRiverErratumAction(X)` switches a running game, dropping any hold on I4).
The 88mm FLAK 36's Munitions upgrade gives +1 Health and removes Slow together for its 3 Munitions, as its board prints no OR there (every other two-symbol slot has one), in games with the hidden `Flak88BothUpgrades` every new game gets (2026-12-14, a Bad Crow tester on Discord; `HealthNoSlow`, bought as `HealthUp` and `RemoveSlow`, `slotOptions` and `bothSlot` in `tactics/game.scala`); older games pick one, and `Flak88BothUpgradesAction(X)` switches a running game.
A unit spawned outside its Spawn Area (next to a Tier Building, the Major...) gets one more Slow its first round, so a unit already Slow is Double Slow (1 CP), and a free unit a Commander gives (Terror Doctrine West's King Tiger, Osttruppen, Travel Speed's vehicles...) gets it too, in games with the hidden `ForwardSpawnSlow` every new game gets (2026-12-18, Bryk of Bad Crow Games on Discord: "my King Tiger should have double slow, 1 for having Slow, 1 for forward spawning next to the tier 3"; its free King Tiger had only its own Slow; `forwardSlow` in `tactics/game.scala`); older games took 2 more CP from a bought unit already Slow and none from a free one, and `ForwardSpawnSlowAction(X)` switches a running game. `TACTICS_OLD_FORWARD_SLOW=1` in `tactics.Host` plays without it, `TACTICS_FREE_SLOW=1` takes the free spawns outside the Spawn Area and prints each spawned unit's CP.
The King Tiger rolls 3 AP from its turret, as its Lost Brigades card and Terror Doctrine's King Tiger Call-In print, in games with the hidden `KingTigerThreeAP` every new game gets (2026-12-18, Phayd415 on Bad Crow's Discord: it rolled 2; `attacksOf0` in `tactics/game.scala`); older games roll 2, and `KingTigerThreeAPAction(X)` switches a running game. `TACTICS_OLD_KING_TIGER=1` in `tactics.Host` plays without it.
The Damage Die is the 2nd edition's in games with the hidden `SecondEditionDie` every new game gets (2026-12-09, a player on Discord: a Stuka's HE die on the running man counted 2): only the explosion is green, the running man is black, a hit (`FaceRunner`, its picture `face/facerunner` by `tactics/tools/tactics-art.py`), as the rulebook's 5.3 shows; older games roll the TTS mod's die, whose running man (`FaceSpeed`) is green, a crit, so they replay unchanged (`game.faceDie`).
The setup's Lost Brigades toggle (`LostBrigades`, rulebook 9.0, Full Game Rules only; `tactics/brigades.scala`, 2026-11-24) deals each player
three of their faction's thirteen Lost Brigade Building Extensions (its twelve and the universal Command Panther; cards cut by
`tactics/tools/commander-art.py`): one may be picked, once, for its XP in the purchases (0 XP ones before the starting Infantry, some giving
starting Infantry), and its units need no Tier Building; a brigade gives the matching Commander abilities through `unlocked` (`abilities`
is Commanders or brigades), at the card's price (`Brigade.price` in `costOf`).
The setup's "Draw four, ban one" toggle under Commanders (`BanOneOfFour` in `tactics/commanders.scala`, off by default; That Dutch Guy of Bad Crow Games on Discord, 2026-12-16) deals four Commanders, and four Lost Brigades when they are on, in place of three, and before the first roll each player's first opponent after them in turn order sees them and bans one of each (`BanOpeningAction`, `CommanderBanAction`, `BrigadeBanAction`, `banner` in `tactics/game.scala`), leaving three; games without it are unchanged. `TACTICS_BAN=1` in `tactics.Host`.
Each map says the match-up the Mission Booklet recommends for it (2026-12-17, Garrett: "what's a good 3v3 map?"; its Map Setup, p. 2, and the rulebook's 2.2: one panel a 2-player skirmish, two panels 1v1, three 2v2, four (and the square maps) 3v3 or 4v4, the 3rd printing's scenarios 1v1, a free-for-all its Spawn Areas' number; `MapChoice.bestFor`, `sectionBest` in `tactics/game.scala`): "Best for ..." on each map's setup tile and in the game's map info, the section headings after their name (the core `groupNote` hook, `heading` in `setupQuestions`), and in Discord each map's label (the core `lfgLabel` hook, the catalog's label: "Stalingrad · best for 1v1" in the panel, the command's choices and the post) and the /coh map options' descriptions (`tacticsCommand` in `good-game/LfgSetup.scala`). Advice only: the site still allows up to five players on two panels and a 3v3 on three.
Free teams (2026-12-17, Garrett: players "will play any faction versus any faction and any team versus any team"): in a team game each seat picks its team, Allies or Axis, on its row of the setup screen, whatever its faction (`SideOption(faction, axis)` in `tactics/game.scala`, `factionRowMore` in `tactics/meta.scala`); a seat without one plays its faction's side, as every older game does. In Discord, `/coh` posts of three players or more add a "Pick your team" menu under the faction menu (and in a bot's menus), defaulting to the faction's own side, and a "Teams (3v3)" line saying how many still pick (`teamsLine`, `teamMenu`, the `team` event, `Post.sides` in `good-game/Lfg.scala`); a Random faction with no team goes to the smaller team, and the game gets a `SideOption` for each seat. `TACTICS_SIDES=US:axis,WM:allies` in `tactics.Host`. Any `/coh` post lets a faction be picked twice: once it is taken, its second seat ("US Forces II") is on the faction menu, in a 1v1 too, as the site no longer keeps second seats to games of three or more; a second seat never draws a Commander its first drew (`commanderPool` in `tactics/game.scala`, drawing fewer when too few are left), so no two players play the same Commander (Garrett, 2026-12-17). With a faction picked twice, Draw four, ban one needs Expansion Commanders (eight of the faction's Commanders drawn; the setup screen and `/coh` refuse it otherwise; Garrett, the same day). The post's Players line is then a line per team, "🔵 **Allies** 2/3: <players>", "🔴 **Axis** 1/3: ...", then "⚪ No team yet: ..." (`playersLines`; Garrett, the same day: the team after each player read as messy). `/northgard`'s standard mode takes `teams` ("Teams: each player picks a team on Join", the hidden `TeamPlay`, `@teams` in `LfgSetup.scala`): with 3 players or more each player picks Team A, B (C with six) in the menu under their clan and color, the Players line shows them, a line per team, a player with no team goes to the smallest when the game is made, and each clan's `TeamOption` is its player's team (`Post.nortTeams`, `teamList`, `nortTeamOf` in `good-game/Lfg.scala`; asked for the same day).
In team games each Company of Heroes player panel starts with its team's marker, the team the player picked (`game.axisSide`, `SideOption.axisOf`): the Allies' star in a laurel wreath, the Axis' winged iron cross ("Faction symbols (allies & axis)" by jreijonen, OpenGameArt.org, CC-BY 3.0, credited in the game's About and the teams window; `status/team-allies`, `team-axis` by `tactics/tools/team-markers.py`); tapping it lists both teams (`"teams"` in `tactics/ui.scala`). None in two-player games or free-for-alls (2026-12-17, Garrett: a 3v3 player couldn't tell who was on their team). Display only.
A tap on a unit on the map that would spend resources on it (an upgrade, the Command Tiger's marker, bracing, smoke) never does it at once, even when it is the only choice there: it lists the choice with "About <unit>" and Cancel (`spends` and `choose` in `tactics/ui.scala`; 2026-12-16, Bryk of Bad Crow Games: in the Supply Phase's upgrades a tap on his Kübelwagen, to look at it, bought its XP upgrade). Display only. `RefundUpgradeAction(squad, slot, X)` gives back an upgrade bought by mistake in a running game (wrap a forced step or a move and repeat it on the next line).
The map's hex highlights leave the terrain under a unit visible (2026-12-17, BadCrow Bryk on Discord: "I cannot see if there is cover or not"): the picked and targeted hexes are outlines with no fill (`hex-select-line`, `hex-target-line`, by `tactics/tools/tactics-art.py hexes`; `hex-select` and `hex-target` had a fill, doubled for the hex pointed at), and Opponent Moves' hexes a faint tint and a thinner line (`moveHexImage`). A Heavy Vehicle's or set-up Weapon Team's facing is an arrow, a shaft and a head in its faction's color with a white edge, out of the token toward the hex side it faces (`arrowImage` in `tactics/ui.scala`), not the small triangle on the token's edge, which read as pointing three ways and sat where the attack arrows' heads land (the same day: flags, targets and firing arcs are triangles too). Display only.

Cyclades (Bruno Cathala and Ludovic Maublanc, Matagot, 2009; asked for on 2026-11-27), the base game for 2 to 5
players, is in `haunt-roll-fail/cyclades/` (meta `cyclades`, URL `/play/cyclades`, on the main menu since 2026-11-27: `HRF.menuMetas`), with the
art of the Tabletop Simulator mods (`cyclades/tools/cyclades-art.py`, images in `webp2/cyclades/images/`): the 2-3 side, the 4-5 side
and the 4-player board of the two halves (`Layouts` in `cyclades/board.scala`, isles named after the Cyclades, sea spaces by row and
column), offerings with outbidding, the five gods, battles and retreats, the 17 Creatures and their figures, Metropolises. GP are
hidden behind screens in both editions (GentleGerry on Discord, 2026-12-17): a player panel shows only the player's own GP (and
teammates' in the Legendary Edition), everyone's once the game is over, none to spectators (`viewers`, `look`, `goldShown` in
`cyclades/ui.scala` and `cycladesle/ui.scala`); the log keeps offerings, payments and revenue, as at the table. Display only, so
running games get it too. `cyclades/RULES.md` has the rules as played and the readings, `cyclades/HANDOFF.md` the state, files and testing
(`cyclades.Host`, `cyclades.Check`, `cyclades.LogDump`; `CYCLADES_RANDOM=0.4` mixes in random choices to reach every rule).
"Tutorial" on its menu (2026-11-27, asked for; the core `tutorialMenu`, URL `/play/cyclades/tutorial`) teaches the rules in nine lessons
(`Tutorial.lessons` in `cyclades/tutorial.scala`), then a practice game as Blue against the Red and Green Easy bots (hidden `TutorialOption`)
with a "Tutorial tip" above each choice (`Tutorial.tip`, `preinfo` in `cyclades/ui.scala`), "Hide tips" and "Tutorial Lessons" as in
Northgard's; How to Play points to it; `CYCLADES_TUTORIAL=1` in `cyclades.Host` lists the choices with and without a tip.
The game info pane of both editions shows the gods board as on the table (Marzaus on Discord, 2026-12-13): the god tiles numbered top to bottom in this cycle's order with each offering's marker beside its tile, Apollo last with his markers on his numbered spaces, the face-down tiles under them and how the row turns next cycle; the god acting framed in gold, the gods done or won by no one dimmed; tapping a tile offers to that god when it is offered, else shows what it does (`godsBoard`, `godText`, `GodInfo` in `cyclades/ui.scala` and `cycladesle/ui.scala`; `fitGods` shrinks the tiles until the pane holds it all). Display only.
In both editions the standard buttons (Notifications, Interface, Report a Bug, Main Menu, My Online Games, Resign) are a fixed bar across the bottom of the window, left to right, the game's own (The Gods, Creatures, Heroes) staying in the action pane (addidinu on Discord, 2026-12-15; Cyclades only for now, Garrett's pick): a game opts in with `GUI.menuBarPane` in `grey.scala`, whose `resize` lays the panes out in the height above it (`menuBarHeight`, 34 to 48 px), and fills it itself (`updateMenuBar` in `cyclades/ui.scala` and `cycladesle/ui.scala`; shorter labels under 700 px wide, Alerts, Report Bug, My Games; styles `xstyles.menuBar`, `menuBarButton`). Display only.
In the Legendary Edition, a choice about one construction site (a god's free building, building in place of one, the Cyclops, the Metropolis) rings each offered site on the map in gold, numbered when its land has more than one (in reading order, `Board.siteOrder`), and a tap on a ring picks that site; the list says "on Milos West, site 2" (`SiteKey`, `siteName` in `cycladesle/game.scala`, `siteRing` in `cycladesle/ui.scala`; Marzaus on Discord, 2026-12-15: three identical "on Milos West"). The sites are alike in its rules, so this is display only. The Classic edition keeps no building positions (its Metropolis covers the dotted square's spaces, `IsleData.metro`).
The Legendary Edition's offerings follow its offering track, 1, 2, 3, 5, 7, 10, 15 or 25 GP, in games with the hidden `OfferingTrack` every new game gets (`mandatoryFor` and `lfgOptions` in `cycladesle/meta.scala`, `bidsFor` in `cycladesle/game.scala`; GentleGerry on Discord, 2026-12-13); older games take any amount from 1 up. A running game gets it by adding `OfferingTrack` to its lobby's `options` line, as the game's log records no options.
`/cyclades` in the LFG channel (2026-11-27) posts a game like `/pincer`: 2 to 5 players picking a color on Join (or a random one), no options and so no setup panel, pinging the `cyclades` role (or `cyclades-lfg`; `Lfg.cyclades`, `cycladesPicks`, `lfgPlayers` in `cyclades/meta.scala`); since 2026-12-07 it asks for the edition first (its required `edition` option, a mode as Arcs' is, `Kind.modeName` and `modeAsked`): Classic, or the Legendary Edition (`Lfg.cycladesLE`, the `cycladesle` meta, 3 to 5 players each on their own, Purple among the colors, `lfgPlayers` in `cycladesle/meta.scala`; team play is left to the site's own setup), whose online games get the same turn pings, heckler and announcements as Classic's.
Its Discord section (2026-11-27, asked for): the `cyclades` role and category with #cyclades-announcements, -discussion, -lfg, -games,
-feedback and -results, like Pincer's; turn pings in #cyclades-games through the bot-made "Herald of Olympus" (Zeus from his god tile;
`cyclades-turns` in `TurnPings.slots`, led by 🏛️), game updates in #cyclades-announcements as the "Oracle of Delphi" (Apollo; `cyclades-announce
<name>`, `Announce.cyclades`), the Roast Me heckler the Satyr (`Heckler.satyr`, the Satyr card's art), avatars by `tools/webhook-avatars.py`.

Oath: New Foundations (Cole Wehrle; Leder Games / Buried Giant Studios; the owner asked for New Foundations on 2026-12-04) is in
`haunt-roll-fail/oath/` (meta `oath`, URL `/play/oath`, off the main menu for now: listed on 2026-12-05, then taken out of `HRF.menuMetas` the same day, the owner's ask; its tile in `topMenu` is ready, with four suit emblems cut from the cards by `oath/tools/home-emblems.py`, `webp2/oath/images/suit/`): the first game of a Chronicle
(rule 3: no Empire, everyone an Exile) is playable since 2026-12-05 with the core rules (Search, Travel, Campaign with the real
dice, Muster, Trade, Forge, Recover, Challenge, the minor actions, the Oathkeeper of Supremacy, Usurper and Vision wins, War
Exhaustion), the card powers (`oath/powers.scala`; their costs and restrictions read off the card art, `oath/card-costs.tsv`),
battle plans (`oath/battle.scala`), Negotiate with consent, the card art (cut from the TTS sheets by `oath/tools/oath-art.py`,
on-demand assets `card:<id in lowercase>`), a board of each region's site cards with their denizens and pieces, and an Easy bot;
the powers that need the Empire, Citizens or a later game, and a few others, aren't played (`oath/RULES.md`, "Not played"). Seats are generic
lineages (`Faction`, seven colors, 2 to 6 players). What a game starts from is data in `oath/setup.scala` (`Atlas`, `FirstGame`,
`World`), so a later Chronicle game can be built from a finished one. `oath/cards.scala` is generated from `oath/cards.json` by
`oath/tools/oath-cards.py`. `oath/RULES.md` has the rules summary, what is played and the readings, `oath/HANDOFF.md` the state,
files, testing (`oath.Host`, `oath.LogDump`) and what is next. Don't commit the rules text (this repository is public).

Arcs (Leder Games; `haunt-roll-fail/arcs/`, meta `arcs`, on the main menu since 2026-12-05, its tile showing four leaders' portraits and opening a choice of the Base Game (`arcs.Meta`) or the Campaign (`arcs.MetaBR`, four fates' portraits; `arcsMenu` in `hrf.scala`, like Cyclades'), the portraits cut by `arcs/tools/home-leaders.py` into `webp2/arcs/images/home/`; every image its asset lists name is there since 2026-12-06,
checked by playing it in a browser and logging each failed load: the Pink flagship, seat, star agent and conspiracy marker were added by
`arcs/tools/lvfl-art.py`, and JT's easter eggs, cluster 3's out-of-play panel drawn as `map-out-3-betrayal` in about one page load in eight and
`map-out-3-catan` in one in a hundred (`Meta.easterEgg`), were fetched from hrf.im, which serves its images at `/hrf/webp2/arcs/images/`) has Beyond the Reach as
official content (2026-12-05, asked for from the kits' Dropbox folder; art cut by `arcs/tools/lvfl-art.py` into
`webp2/arcs/images/`): a fifth player (Pink, the five-player setup cards, Mandate cards, markers with a third place), the
second Court deck (`ReachCourtDeck`, `game-reach-court.scala`), leaders 17 to 26 (`ReachLeaders` adds them to the Leaders and
Lore draft, `game-leaders.scala`), the Fated Leaders' support cards, the 11 artifacts and the Last Testament and the Lost Vaults
setup (`LostVaultsSetup`: two leaders and a family heirloom, then Search the Archives; `game-reach-vaults.scala`), and the six
Reach Politics and four Reach Features (one-of-group setup sections with None and Random, `game-reach-politics.scala`); a Politics card brings its set in from "the other Court deck", so it goes with either deck, which the setup's ? and an LFG post's "Court:" line say, `arcsCourtLine` in `good-game/LfgSetup.scala`, 2026-12-08. New
locations extend `ReachCourtLocation` and the like so the tracker's `-->` works on them (`game.scala`). `arcs/RULES-REACH.md`
has the readings and how to test (`arcs.BaseGameHost` with `ARCS_PLAYERS`, `ARCS_OPTIONS`, `ARCS_GAMES`, `ARCS_ECHO`). The base game takes
two players (2026-12-06, asked for; the campaign stays 3 or 4), after hrf.im's: the four 2-player setup cards (`Setup2PFrontiers`,
`Setup2PMixUp1`, `Setup2PHomelands`, the default, `Setup2PMixUp2`; `Board2*` in `arcs/game-base.scala`, a player's C a gate and a planet,
Frontiers and Mix Up 1 read off the cards, which hrf.im doesn't have), the
out-of-play planets' resources on the ambitions (`AmbitionResources`, `TwoPlayers` in `arcs/game.scala`: material and fuel on Tycoon,
weapons on Warlord, relics on Keeper, psionics on Empath), which compete for them as a rival would when they are scored, and each
chapter the player without initiative may put their hand at the bottom of the deck and draw again (`MulliganAskAction`). Every setup card in the art is offered (2026-12-06): the 3-player Homelands and the 4-player Frontiers and Mix Up 3 (`Board3Homelands`, `Board4Frontiers`, `Board4MixUp3`), which hrf.im doesn't have either, were read off the cards the same way. The ambition track is on the map whenever a cluster is out of play (2026-12-06, asked for: "like HRF did"), in cluster 3 or 4 as printed, else cluster 3's panel scaled into cluster 6, 2 or 5 (`ambitionPanel` in `arcs/ui.scala`), and in the side pane only with five players and in the campaign (`sideAmbitions`). In My Online Games each Northgard clan is its emblem without the gold ring, ringed in its player's color (2026-12-13, asked for; `ringed` and `overviewLobby` in `nort/meta.scala`, `.hrf-ring-ng-*` in `index.html`, the images `webp2/nort/images/overview/overview-clan-<clan>.webp` by `nort/tools/overview-clans.py`). In My Online Games each Arcs player is shown as their leader (base game) or fate (campaign), a round portrait in a ring of their color, and as their pawn until they have one (2026-12-11, asked for; `overview` and `overviewPortraits` in `arcs/meta.scala`, the token `ring:<color class>:<image>` read by `overviewIcons` in `hrf.scala`, `.hrf-ring-arcs-*` in `index.html`; portraits `webp2/arcs/images/overview/` by `arcs/tools/overview-portraits.py`, the campaign kit's fates without art left out). Beyond the Reach's Edenlord adds the Edenguard ambition to the Tyrant box: the printed cluster 3 panel at full size draws it as a full-size box of its own right above the Tyrant box, in the space over the panel (`ambition-edenguard-box`, the campaign's Edenguard box with Tyrant's 3, by `arcs/tools/edenguard-reach.py`; Garrett, 2026-12-14), the other map panels in the Tyrant box (`ambition-edenguard-reach`, on the dark of space), its markers on it at half size, and the side pane as a row of its own, from the leader's pick on, as the card says "when chosen" but its setup adds it only after the draft (`edenguardShown`, `edenguardBox` in `arcs/ui.scala`; 2026-12-14, it showed nowhere; display only). Tapping a system on the map (when no Cancel is offered) shows who rules it and each color's fresh and damaged ships, flagship and pieces there (`showSystem`; display only). The court row scrolls sideways (drag or the wheel; the campaign's wheel still scrolls its stacked cards) past the court cards to the Doctrine card (turned over for Wisdom) and the Lost Vaults artifacts still to unearth, each group after a labeled gold divider (`extraGroups`, `divider` in the court pane of `arcs/ui.scala`; 2026-12-08, asked for), the action pane's "Artifacts" section was taken out for it (2026-12-09, asked for), and the player panels list the artifacts each player holds, the Lightbringer's Last Testament too (`artifacts` in `factionStatus`; only Guild cards were listed); display only. The Doctrine markers (Lost Vaults, and the Believer's Ideals in the campaign) are drawn on the ambitions wherever they are, a red Z or blue W hexagon the shape and size of an ambition marker at each box's right, the declared markers moved left of it (2026-12-08, asked for: they were small, in the box's corner, then round at the box's left) (`doctrineMarker` in `arcs/ui.scala`, tokens `token/doctrine-zeal` and `-wisdom` by `arcs/tools/doctrine-markers.py` from the Doctrine card's lettering and an ambition marker's outline, as the kit's token sheet isn't here; 2026-12-08, asked for; display only). The Move counter's −, the ships with their count and + are on one line, as Northgard's figure picker (`moveCount`, `moveCountInfo` in `arcs/styles.scala`, `styleAction` in `arcs/ui.scala`; 2026-12-15, asked for: they were one under another), and the button under them shows one figure of each kind with how many go, "×3", not a figure for each (`label` in `MoveCounter.choice`, `arcs/movement-counter.scala`; the same day). Two map settings under Interface, both on by default (2026-12-06, asked for): "Ships", Stacked (one ship of each player's fresh or damaged ships in a system, with a count badge, like Root's warriors; `StackedShips`, `SeparateShips`) or Separate, and "System Control", Tinted (each system's area, `map-regions-select`, in its ruler's color at about a third opacity, fainter than Northgard's territories; `ColorState.rules`, the most fresh ships, the flagship one more; a system the Empire and, on their turn, the Regent commanding its ships both rule is striped in both colors, and tapping it names both, 2026-12-13, as such systems showed no ruler; `ShowSystemControl`, `HideSystemControl`; `drawControl` in `arcs/ui.scala`, one half-size canvas redrawn when the rulers change) or Off. Display only. Root's and Northgard's interface polish was brought to Arcs on 2026-12-08 (asked for: Arcs had been hidden and kept small buttons): the buttons under the action pane in rows of three, or two on a narrow pane (`menuRowButton`), the action pane's text half as large again (its layout width / 1.5), buttons at least 44 px tall on touch screens (`index.html`), cards at most a third of the action pane (`--arcs-hand-five`, `handFive`), Northgard's hover or hold card preview (`CardPreview`, the "Card Preview" setting), overlays over the map only, and the Pass and Play screen for local games with several people (`passTo`, the "Pass and Play" setting); display only. The Blighted Reach campaign's eight first Fates (Steward to
Believer) play their Acts II and III (2026-12-05, before adding the new campaign kit): each Fate's later acts follow its Act I in
`fate-<name>.scala`; `arcs/RULES-CAMPAIGN.md` has where each piece is, the readings and simplifications, and how to test
(`arcs.Host` with `ARCS_FULL=1`). The Blighted Reach "New Campaign" kit (a playtest prototype, 2026-12-05) is the setup's
"Campaign cards" choice, Updated (the default) or Original (older campaigns): its updated core cards and Fate tweaks
(`game-campaign-updated.scala`, `game.updated`) and its seven new Fates, one file each
(`fate-councilor.scala`; `Fates.kit1` to `kit3` in `game-blight.scala`); `RULES-CAMPAIGN.md` lists them and the readings. Online features and Discord like Pincer's and Company of Heroes' (2026-12-05, asked for; `arcs/online.scala`): a Ranked or Unranked
choice online and one `arcs` Rankings ladder for the base game and the campaign (each player a side, the Power the score), turn ping
reasons (`TurnReasons`: setup, lead, follow, defend, Summit, consent, Imperial Council, discards; each color followed by ":<leader or Fate>" once the player has one, so the ping calls them by it after the color's emoji, the color alone before; 2026-12-08, asked for) and the Agitator's jests (`Jests`: a fleet
wiped out, a city destroyed, a new Outrage, Tyrant declared with no captives, a lead of 1; `agitatorJests` in `good-game/Heckler.scala`);
new base games default to a Random setup card (`RandomSetupCard`, since 2026-12-08, asked for; a Mix Up card before), replaced when the game is created by a card for its players (`startOptions(options, players)` in `arcs/meta.scala`, and `arcsStartOptions` in `good-game/Lfg.scala` for an LFG game, so a post can change its player count); The bot's own emojis for Arcs (2026-12-06, asked for: "update the lfg bot"; `arcs_*` by `haunt-roll-fail/tools/lfg-emoji.py`, as the server has none
of its own): the colors by their glyphs (`pick:arcs:` and `pick:arcs-br:`), the setup cards by their maps, Leaders and Lore, the Reach options and
the campaign's by their cards' art, the Reach Politics as their names on the cards' stars. `/arcs` in the LFG channel (its `mode` the base game, 2 to 5, or the Blighted Reach campaign, 3 or 4, `Lfg.arcs` and `Lfg.arcsCampaign`;
the command sets ranked and the base game's setup card, Reach Politics and Reach Feature or the campaign's mode and cards, the panel the rest,
`arcsCommand`, `arcsCampaignCommand`, `arcsPanel` in `LfgSetup.scala`, and MetaBR's `lfgPlayers`; 2026-12-05, asked for: it took Root's map and
deck options; a color picked on Join, Pink in a game of any size since 2026-12-07 (a purple circle 🟣 in the posts and pings since 2026-12-08, as the owner disliked the pink heart), `arcsPicks` in `good-game/Lfg.scala`), turn pings in #arcs-games through the Quartermaster (`arcs-turns`, led by 🚀),
game updates in #arcs-announcements as the Archivist (`arcs-announce <name>`), the Roast Me heckler the Agitator (avatars
`arcs-quartermaster.png`, `arcs-archivist.png`, `heckler-arcs.png`, by `tools/webhook-avatars.py`), its court cards, leaders, lore and
Fates in `/card`; the category "Arcs: Conflict and Collapse in the Reach" is private to the `arcs` role (owner's choices).
"Tutorial" on the Arcs Base Game menu (2026-12-14, asked for; the core `tutorialMenu`, URL `/play/arcs/tutorial`) teaches the base game in nine lessons (`Tutorial.lessons` in `arcs/tutorial.scala`, with Arcs' own art: the suit plaques, dice, resources, pieces and ambition markers, also shown on the menu through `Meta.menuImages`), then a practice game as Red against the White and Blue Easy bots on the 3-player Frontiers card without Leaders and Lore (hidden `TutorialOption`) with a "Tutorial tip" above each choice (`Tutorial.tip`, `preinfo` in `arcs/ui.scala`), "Hide tips" (`arcs.tutorial-tips-hidden`) and "Tutorial Lessons" as in Northgard's; the campaign has none; `ARCS_TUTORIAL=1` in `arcs.BaseGameHost` lists the choices with and without a tip.

Brass: Pittsburgh (Gavan Brown, Roxley Games, 2026; asked for on 2026-11-27 by the owner, who reviews it for Roxley) is parked until
the other games are done: `haunt-roll-fail/brass/RULES.md` has the rules from Roxley's rulebook v2026.01 with the readings and open
questions, `brass/HANDOFF.md` the data still missing (card list, player mat, tile pools, art), a first reading of the board and the plan.
Nothing is built and the folder isn't in `common.sbt`. When built, keep it unlisted (not in `HRF.menuMetas`, no Discord section) until
Roxley says it may be public.

## Building

```
cd scala-js-dom-reduced && sbt publishLocal
cd haunt-roll-fail && sbt fullOptJS
```

- `index.html` loads the optimized build `hrf-opt.js` from `sbt fullOptJS`
  (Scala.js optimizer plus Closure Compiler, about 4 minutes from scratch).
  `sbt fastOptJS` still works for quick local builds, but its 49 MB
  `hrf-fastopt.js` is not used by the site and is git-ignored; to try it,
  temporarily point the script in `index.html` at `hrf-fastopt`.
- The client build needs more than sbt's default 1 GB heap or it fails with
  `OutOfMemoryError`. Use `SBT_OPTS="-Xmx6G -Xss4M"`.
- Of the build output under `target/`, only the optimized client is
  committed: `hrf-opt.js`, `hrf-opt.js.map`, `hrf-opt/main.js` and
  `hrf-opt/main.js.map`, so the server can run without building it (it
  compiles `good-game` itself when it starts). `.gitignore` ignores the rest
  of every `target/` (issue #11). After changing client code, run
  `sbt fullOptJS` and commit those four files.
- The separate sites' clients (Company of Heroes', Northgard's) are built apart:
  `HRF_SITE=tactics sbt fullOptJS` and `HRF_SITE=nort sbt fullOptJS` (each into
  its own `target/site-<meta>/`, so the builds don't undo each other). Rebuild
  and commit `target/site-<meta>/scala-2.13/hrf-<meta>-opt.js` whenever the
  core or that game changes, or that site keeps the old client.

## Live server

- URL: https://games.clean5110.com/play. `live-server.sh` runs it (`deploy`, `start`, `stop`,
  `restart`, `log`, `auto-deploy`, `backup-sync`, ...), and `setup-https.sh` sets up its
  Let's Encrypt certificate.
- Where it runs, how to reach it, DNS, https, starting and stopping, auto-deploy, the game
  copies and fixes, backups and the bug report setup are in `notes/server.md` in the private
  repository `guarantee418/hrf-games` (add it with `add_repo`). They were moved there on
  2026-11-17 because this repository is public. Keep server addresses, hosting and access
  details, and players' names, out of this repository.
- Deploying: no session can reach the server; it watches the GitHub branch `deploy` and
  deploys any commit on `main` that branch is pushed to, within about 2 minutes:

  ```
  git fetch origin main && git push origin origin/main:refs/heads/deploy
  ```

- The server's checkout keeps only the last 10 commits (`DEPTH` in `live-server.sh`): every
  fetch there is shallow, and auto-deploy runs `git gc --prune=now` (`trim_git`) before each
  deploy. Full history, with the built files in every commit, filled the disk on 2026-12-15.
  A deploy commit must be within those 10 commits of `main` when it is fetched.

- Rankings (two ladders, Northgard with its Adset, and Root with its Advanced Setup and Mirror; asked for on 2026-11-18): there are no accounts, so the name a player types on
  joining a ranked game (`Meta.ranking`) is claimed with a random key kept in that browser (`PlayerKey`, `hrf.player-key`;
  `claimName` in `hrf.scala`): the server (`good-game/Ranking.scala`, files in `good-game/ranking/`, copied to `ranking/` in
  `hrf-games`) keeps the key's SHA-256 with the name and refuses the name to any other key. The key is the player's "player code",
  shown under Rankings, which another device can enter to play under the same names. A seat named before then claims its name when
  the game is opened. The first client to reach a game's end (`onOver` in `Runner.run`) posts its sides (`Meta.rankingSides`: a team
  or a clan; people only, by seat user) to `/report-result`, and the server keeps one report per game. "Rankings" on the Northgard menu
  (`rankingsMenu`, URL `/play/nort/rankings`) gets every result (`/rankings/nort,nort-adset`, names resolved: the seat's claimed name,
  else the name typed for it) and works out Elo there (`Elo` in `hrf.scala`: start 1000, Root's 1100 since 2026-11-27, which raised every Root rating by 100, as Elo moves only by rating differences (`MetaGame.rankingStart`; Root's tiers kept where they were), K 32 split over the other sides, a winning
  side beats each losing side, sides rated by their people's average; fewer than 5 games is "provisional", shown with "?"), only
  games with people on two sides or more, and never a game with a bot in it, in ratings or stats (its lobby's `bot` line, checked by `Ranking.list` on the server, so games already reported drop out too; owner, 2026-11-21). The games that ended before are in `good-game/ranking-seed.tsv` (found with
  `LiveCheck <hrf-games> ranking`; their times only keep the order).
  Each seat reported also says what it played (`Meta.rankingSeat`, `RankingSeat.token`: "user/faction/seat/players/score", the clan
  and final fame, or the Root faction, a Vagabond with its character, and VP, "D" for a dominance), for the menu's "Faction stats"
  (filtered by player count) and "Turn order stats" (by player count), like the Root leagues' (rootleague.pliskin.dev): games,
  score (1 per win, shared between winning sides), relative score (per game, beside what a seat would expect) and average score;
  each player's page has them too, and the leaderboard the win rate, peak and last change. Root's Elo starts with the games
  reported from 2026-11-18 (owner's ask); its finished games before then are in the seed with every seat (bots too) as "*", no one,
  so they count in the stats but in no rating (`Result.rated`; `STATS` lines of `LiveCheck <hrf-games> ranking`). Games created before then count toward no rating either when they end, Root's and Northgard's, as fan content (`good-game/ranking-before.tsv`, `Ranking.beforeRankings`, also marking them Unranked in My Online Games; Garrett, 2026-12-17, after a resign in Command and Fight, created 2026-11-09; the nine finished before then were unrated by a `ranking-changes` file); a `rate` change still rates one. When a game ends,
  the rating changes it made are added as a line at the end of its log (`showRatings` in `hrf.scala`). Games with fan content
  (`Meta.rankingFan`: Northgard's fan clans only, the Lion Kingdom and the Dragon and Bear variants, `rankFan` in `nort/meta.scala`, as its fan modules and options are rated since 2026-11-21 (owner: much modular content, few players); Root's fan, playtest and mirror
  factions, fan maps, decks, hirelings and scenarios, `rankFan` in `root/meta.scala`; asked for on 2026-11-18) are reported with an
  "X fan" line, kept as the side `X:fan`, and count in the stats but in no rating (`Result.fan`). Ranked or unranked (asked for on 2026-11-22): an online Root or Northgard game's setup starts with a "Ranking" choice, Ranked
  (the default) or Unranked (`RankedGame`, `UnrankedGame`, each game's `RankingOption`, a core `RankingChoice` that `startSetup` in
  `hrf.scala` offers only online; Mirror never, as its factions are never rated). An unranked game is reported as a fan game: it
  counts in the stats, not in the ratings or win rates (owner, 2026-11-22). What isn't approved for ranked play is
  `Meta.rankingUnapproved` (Root's `unapproved` and `unapprovedPick`, which adds fan factions in Advanced Setup's pool; Northgard's
  fan clan variants, and the Lion Kingdom by faction): marked "unranked" beside the option on an online setup screen, and a Ranked game
  with any of it can't be started (`rankedCheck`, in `validateFactionSeatingOptions`). Root's Tidal Flats, Tundra and Gloom maps and
  the Dawn and Dusk deck are approved since 2026-11-22, and the Simple Landmarks and the Negabond (a second Vagabond, `approved`) since 2026-11-23 (owner). A ranked game with a bot gets a warning. A ranked Root Advanced Setup game needs every official faction (`Meta.official` and `Meta.homeland`) in its draft pool, the Knaves or the Vagabond being enough of those two (both, or a second Vagabond, still count; owner, 2026-12-01): without them the setup screen refuses Ranked, the Discord bot creates it Unranked (`MetaGame.rankingNeeds`, the catalog's `rankneed` lines, `LfgSetup.missing`) and it is reported as unranked (`MetaAdset.rankingFan`, `draftMissing`), in games with the hidden `RankedFullDraft` (`RulesVersion10`; older games keep counting). The Discord bot's `/root` and
  `/northgard` take `ranked` (`LfgSetup.sections`), the catalog's tenth field marks each unapproved option (its menus say "makes the
  game unranked"), the post says Ranked or Unranked and why (`rankingLine`), and a Root Advanced Setup post always lists the factions in the draft by their emojis, picked or left as the defaults (`summary` in `LfgSetup.scala`; 2026-11-25), and a Ranked game with unapproved picks is created
  Unranked (`rankedOptions`). The post (and the panel, and the started game's post) also says Live or Async, from the Live Game picked in the panel (`paceLine`, only for a catalog with `LiveGameMode`, so not Northgard's; 2026-11-27). `/root-live` (2026-12-03, the owner's: live games have their own command, on the same bot, and `/root` no longer takes a start time or invites) pings the `root-live` role (else `root`; 2026-12-04, members pick it under `/roles`) and posts a Root Advanced Setup game that is always a Live Game (`Kind.live`, `Lfg.rootLive`: its panel picks `LiveGameMode` and leaves out the hits and ambushes, a post made with the site's defaults gets it too in `create`, so the game gets no turn pings, `TurnPings.live`); its posts and panels are told from `/root`'s by the command in the `open` event (its seventh field after the title, `Post.command`, `Draft.command`, `Lfg.kindOf`). It takes a start time (from `/root`, where it was added on 2026-12-01): `start` (8pm, Fri 19:30, Dec 5 7pm, in 2h, a pasted `<t:...>`) read in `timezone` (suggested by city or ET, CET..., remembered per Discord user in `lfg-zones.tsv`, else UTC), both suggested back as typed so the host sees what was understood (`good-game/StartTime.scala`, `Kind.times`); it picks Live Game on the panel, the panel and post show it as Discord's `<t:X:F>` and `<t:X:R>` tags (each reader's own time zone), and at the time the bot replies under the post mentioning its players (`Lfg.remind`, every 30 seconds; the post's place is the event `where` in `lfg.tsv`, the reminder `remind`). It also takes `invite1` to `invite5` (Discord members; asked for on Discord the same day, "invite players and avoid pinging everyone"): the post pings them instead of the role, only they (and the host) can Join, and the seats are the host and them unless `players` gives more (`Post.invited`, the `open` event's field before the command). Its `setup` option (2026-12-03, asked for on Discord) picks who sets the game up: the bot (the setup panel, the default) or the host on the site (`site`, `Post.gather`): then no panel, and when the table is full or the host presses Start the bot makes no game: the post says the table is gathered, the bot opens a thread from the post (Create Public Threads in the LFG channel) and posts there, mentioning the players, that the host makes the game on the site and shares the seat links (`gatherTable`; events `gathered` and `thread` in `lfg.tsv`; without the bot or a thread, under the post). Its `invite_role` (a role, never @everyone or a bot's) is pinged in place of the Root role, and only its members, the host and invited players can Join (`Post.inviteRole`, `mayJoin`, from the pressing member's roles); the `open` event's last two fields are the role and `gather`. Names are released or
  moved by committing `ranking-changes/<name>.txt` to `hrf-games` (`release <name>`, `rename <name> -> <new>`, `seat <user> <name>`, and `merge <name> -> <into>` for one player under two names, which gives `<into>` the first name's devices and seats and frees it, 2026-11-22; `key <name> -> <SHA-256 of a new 24-letter code>` gives a name one more player code, for a player who lost their device's, as codes can't be read back, 2026-11-28; `rate <game> ...` makes games reported as fan content count toward the ratings, as what made them fan was approved later, and `unrate <game> ...` undoes it, kept in `ranking/rated.tsv` (2026-11-30: a Root game of 2026-11-19 on the Tidal Flats, approved on 2026-11-22);
  `Ranking.change`, applied once each by `Backup`, outcome in `<name>.result`).
  A name can have several player keys (each `names.tsv` row with a hash adds one, a row with an empty hash releases it), and
  its owner can set a code of their own under Rankings, "Set my own code" (8 characters or more, `codes.tsv`, salted SHA-256,
  never copied to `hrf-games`; `/set-code`): "Use a code from another device" then takes the name and that code (`/has-code`,
  `/sign-in`), which adds the device's key to the name; 5 wrong codes lock the name for an hour (`Ranking.wrong`, in memory).
  "Lost my code" sends a reset request (`/name-reset`, `Ranking.request`): the name, an optional message and what the server
  knows of the name go to `ranking/requests.tsv` (copied to `hrf-games`), and a GitHub issue labeled `name reset` gives only the
  request id, as issues are public; the owner releases the name with a `ranking-changes` file if satisfied (2026-11-19).
- The Rankings pages are tables, not pills (2026-12-18, Garrett: "I'm a bigger fan of tables"; he picked the layout grouped by tier):
  the tabs, modes and player-count filters are a grid of boxes, the picked one lit (`cells` in `rankingsMenu`, `.rk-cells` in `index.html`);
  every list is a table with a header row (`headRow`, `.rk-thead`, `.rk-trow`, a grid per kind, `.rk-tbl-<kind>`); the leaderboard is one
  table (rank, player, factions, rating, games, wins, win rate, peak, last; on a phone rank, player, rating, games, last) split by a header
  row per tier, or per league where tiers share a style (Company of Heroes' Gold 1 to 3, each row then naming its tier), with "no one yet"
  for an empty one, then the provisional players under their own header (`ladder`, `tierHead`, `leagueGroups`; games with no tiers get the
  same table without them); the stats' bars are columns (Expected, Relative, Share). Root's tier icons are the Stoic Protector's stag, the
  suits without their card (the map's clearing suits, and a bird traced from the crossbow card by `root/tools/bird-suit-icon.py`,
  `icon/card/suit-bird`) and the Harrier for Squirrel. The Faction (Clan) stats and the Draft tab are a table per picker section: the official factions first, then each section the faction picker puts fans' and mirrors' in, "Fan Factions", "Mirror Factions", Northgard's "Fan-made clans" and prototype clans (2026-12-18, Garrett; `bySection`, `Ranked.group` from `Meta.factionGroup`, in `rankingsMenu`). Display only.
  Northgard's leagues (Wood to Rimesteel) and ranks by wins (Villager to Norse God) are the video game's own icons from its wiki's
  "Player ranks & leagues" page (`webp2/nort/images/ranking/`, by `nort/tools/league-icons.py`; 2026-12-18, Garrett: in place of the letters
  in colored circles): a league's on its `RankingTier`, a rank's through `Meta.rankingTitleIcon`, before the rank's name in the Codex and the
  player's page, alone in a leaderboard row (`titleShort` in `rankingsMenu`).
- Play Online's "Your Active Games" (`onlineGame` in `hrf.scala`, the server's `/my-games`) highlights in gold, with "Your turn", and lists
  first the games waiting on the signed-in player (asked for on 2026-11-20). The server doesn't run the games, so each client, once it has
  read the whole log and reached a question, posts the factions asked (`Journal.turn`, called from `Runner.run`'s `Ask` and `MultiAsk`
  cases; `/turn/<user>/<secret>/<game>`, kept in `turns.tsv` by `good-game/Turns.scala`), and `/my-games` matches them to the lobby's
  "user <faction> <user>" lines. A game nobody has opened since this was deployed shows no highlight until a player opens it. The tournament game ("Your Tournament Game", `/tournament/mine`, its seventh field from `Tournament.mine`) is highlighted the same way (2026-11-21). Each game in the list shows what's in it (2026-11-22, asked for): its map (Root's map, Northgard's central tile and expansion map tiles, the `webp2/lfg/emoji/` pictures, `Meta.overviewIcons`) and its factions' glyphs, in seating order (`overviewOf` in `hrf.scala`). A client reporting a turn adds the game's icons as a fourth line (`Meta.overview`, `Journal.turn`), kept in `overviews.tsv` (`Turns.setOverview`) and sent as `/my-games`' seventh field; for a game no client has reported, the server sends the lobby's seating and options instead and the client works them out (`Meta.overviewLobby`; Advanced Setup's seats draft their factions in the game, so those show the map only until someone opens it). The tournament game shows them too, from its game's reported icons (`/tournament/mine`'s eighth field, `Turns.overview`; 2026-11-22). Every game also says who else plays in it, "as <name> against <names>" like the tournament game: each seat's ranking name, else the name typed for it, and the bots by level, in seating order (`/my-games`' eleventh field, `othersOf` in `GoodGame.scala`), and another game's short name is NGUL, NGUL Adset or Root Adset (`myGame` in `hrf.scala`; owner, 2026-11-22). A completed game also says who won, "🏆 Won by <name> (<faction>, <score>)", or "🏆 You won", in gold (`/my-games`' twelfth and thirteenth fields, `winnersOf` in `GoodGame.scala`, from the game's first reported result; 2026-11-25, asked for). A game no result is reported for (one against a bot, as the rankings take people on two sides) is completed once a client reaches its end: the turn report it sends then asks nobody and has an eighth line "over" (`journal.turn`'s `over`, from `Runner.run`'s `GameOver`), kept in `finished.tsv` (`Turns.setFinished`, `Turns.finished`; taken back by a later report without it, as after an undo), which also stops its turn pings (`TurnPings.over`) and `/mylinks`; it shows no winner (2026-12-09: Fjord of Longship, a Northgard game against Robotos, stayed under Your Active Games after it ended). In Advanced Setup and Northgard's Adset, the drafted factions no seat took (and Adset's banned clan) follow the picked ones, grayed out ("off:<glyph>" in the overview, `hrf-overview-off`; `overviewOf` in `root/meta.scala` and `nort/meta.scala`; asked for on 2026-11-22). A finished game's report adds them too ("U <faction> ..." and "B <faction> ...", kept as the sides `U:` and `B:`; `Meta.rankingDraft`, `RankingSeat.draft`), and the games reported before have theirs in `good-game/ranking-drafts.tsv` (the `DRAFT` lines of `LiveCheck <hrf-games> ranking`, merged in by `Ranking.list`), for the Rankings' "Draft" tab: how often each faction drawn for a draft was picked (and banned), and its score per pick (`Elo.drafts`, `drafts` in `rankingsMenu`). A finished Root game's report also lists its landmarks and hirelings ("K <landmark> ..." and "H <hireling> ...", the sides `K:` and `H:`, not `L:`, a losing side; `Meta.rankingSetup`, `rankSetup` in `root/meta.scala`; asked for on 2026-11-23), the games before have theirs in `ranking-drafts.tsv` too (merged in per kind, so a game reported with a draft but before the landmarks still gets them), for Root's "Landmarks & Hirelings" tab: how many games had each and which factions won them (`Elo.setups`, `setups` in `rankingsMenu`). Each report also gives the map ("M <map>", the side `M:`; Root's map, the tournament's picked one, Northgard's central tile, `rankSetup` in `root/meta.scala` and `nort/meta.scala`; 2026-11-23, asked for), filled in for the games before in `ranking-drafts.tsv`; the tab is "Maps & Setup" for Root and "Maps" for Northgard.
  The games with a bot (the lobby's `bot` line, checked by `my-games`) or with fan content, which count toward no rating (`Meta.rankingFan`), are in an "Unranked Games" folder under them while they
  go on (finished ones go to Completed Games, marked "Unranked"; open by default while one waits on the player; 2026-11-21): the turn report adds a fifth line "fan" (`Runner.run`'s
  `unranked`), kept in `turns.tsv`'s fifth field (`Turns.fan`), and a finished game's result says it ("X:fan"); `/my-games` gives it as
  the tenth field. A game nobody has opened since that was deployed stays under Your Active Games until a player opens it.
  Since 2026-12-08 (asked for) the games still going, ranked and unranked, are one list, "Your Active Games", with a 🏅 before a
  ranked game's name (the Unranked Games and Active folders are gone), and above it, for every player with a game (one title too, since 2026-12-18, Garrett: it showed only with two titles or
  more), a boxy row of cells, one for each title (its home page emblem and count, no name, after an "All"), a cell highlighted gold like a game row
  when one of its games waits on the player (Root's and All's counts include the running tournament's games, listed apart, 2026-12-18, Garrett); picking one shows only that title's games and Completed Games
  (`onlineFilter`, `gameTitles`, `gameTitleOf` in `hrf.scala`; the page is headed "My Online Games"; each title's modes together, except Arcs' campaign, "Arcs: The Blighted Reach", a cell of its own with a Blight piece (2026-12-13, asked for; `arcs-br`, the longest key matching a meta's name winning); My Online Games remembers the pick as
  `hrf.online-filter`, a game's own Play Online starts on that game). "Start a New Online Game" was a button there opening its own page,
  `/play/new-game` (`newGameMenu` in `hrf.scala`), the games as cards like the home page's, each opening its own new online game (Root's
  Advanced Setup; Cyclades and Arcs a choice of edition first); it was a folder from 2026-11-28 (2026-12-08, asked for); the button was taken off My Online Games the same day
  (asked for; the page and `newGameMenu` stay). Back is above the account row, which is last on My Online Games, and the Root cat in the filter cells is a little smaller (`hrf-filter-emblem-root`).
- Resign (2026-12-11, asked for: players couldn't get unwanted online games off their list): "Resign", last in every game's in-game
  menu, for a player's own seat of an online game until it ends (`Callbacks.canResign`, `resign`, `resignGame` in `hrf.scala`), asks
  first (a browser confirm), then posts `/resign/<user>/<secret>/<lobby>` (`good-game/Resign.scala`, `resigned.tsv`) and the game ends for
  everyone (owner's pick): the lobby gets `resigned <faction> <user>`, so every client opens it read-only with "X resigned. The game is
  over." in the log and the wait (`Resigned` in `runner.scala`); the game's journal takes no more moves (a page whose move is refused
  asks `/resigned/<game>` and reloads, `ServerJournal.write`); My Online Games lists it under Completed Games, "🏳️ X resigned" (the
  fourteenth and fifteenth fields of `/my-games`); its turn pings stop and its thread says who resigned (`TurnPings.resigned`). With
  people on two sides or more the client sends the result with it: the resigner's side (a team in a team game) lost and every other side
  won, so the resigner loses to each other side and the others' ratings don't move against each other; an unranked or bot game rates no
  one. Nothing is written to the game's own log, so no replay changes.
- The main page (`/play`) lists the games alphabetically by label (`topMenu` sorts `HRF.menuMetas`; 2026-12-05, asked for).
- The main page (`/play`) has "My Online Games" and "My Account" above About (`topMenu` in `hrf.scala`; asked for on 2026-11-22),
  each its own page, `/play/my-games` and `/play/account` (served like a meta's page, `data-meta` naming them, and shown by a Root
  `HRFMetaUI` with `siteWide` set, whose Back loads `/play`). My Online Games is Play Online's list for every game (a seat is listed only under a claimed name, `Ranking.seatsOf`, so a name typed in a game with no Rankings, Cyclades' or Oath's, is claimed too since 2026-12-13, `claimName`; a Cyclades LFG game didn't show for a player whose Discord had no ranking name) (`onlineGame` with
  `siteWide`: the account row opens My Account, no New Online Game or Archived Games, "Start a new online game" buttons opening each
  game's `/play/<meta>/online/new`, Root's being Root Adset's, 2026-11-23). My Account (`myAccount`) gathers the names this device holds, each name's rating on every ladder
  (from `/rankings/<metas>`, tapping opens that game's Rankings), Discord and turn pings, other devices and codes, Switch account and
  Sign out; Play Online's Account and the Rankings' player code section stay. Client only.
- Fixing a running game: through the `hrf-games` repository (copy `games/<id>.tsv` to
  `fixes/<id>.tsv` and edit it; its README and `notes/server.md` say how).
- The in-game "Report a Bug" button posts to `/report-bug`; the server saves the report,
  copies it to `bug-reports/` in `hrf-games` and opens a GitHub issue labeled `bug report`.
  Reports never include the page URL, because player links contain the player's secret.
- "Notes", right before "Report a Bug" in every game's in-game menu (in Cyclades' bottom bar too; 2026-12-18, ironhide and geffrey on
  Discord, after Twilight Wars' notepad): a private free-text pad for the player's own seat in that game, up to 2000 characters, saved as
  it is typed (`GameNotes` in `game-notes.scala`, `Callbacks.canNotes` and `notes`, `notesStore` in `hrf.scala`). Kept in the browser only
  (Garrett's pick: no server change): an online seat's as `<settingsKey>.notes.<lobby>.<user>`, a saved local game's (one person playing)
  as `<settingsKey>.<kind>.notes.<time>`, deleted with that game when storage is short (`web.Local`); spectators, replays and hotseat games
  get none. Display only.
- Under "Report a Bug", every game's in-game menu has a "Main Menu" button (asked for on
  2026-10-13): it loads `/play/<meta>` afresh (`returnToTitle` in `hrf.scala`), where online and saved
  local games can be picked up again; a game kept only in memory (Training Grounds) asks first.
  After it, every game's in-game menu has "My Online Games" (asked for on 2026-11-24), which loads `/play/my-games`
  (`canMyGames` and `myGames` in `Callbacks`, `hrf.scala`), asking first the same way.

## Several sessions or accounts

More than one Claude account (or person) can work on the site. Each needs
write access to `guarantee418/haunt-roll-fail` (a GitHub collaborator) and
GitHub connected in Claude (https://claude.ai/connect-github); the Claude
GitHub App is already installed on the repo. Nothing else is needed: this
file covers the build and deploy, and `notes/server.md` in `hrf-games` the
server. No session can reach the server, and none needs to.

- Anyone with write access can deploy, and so restart the live server, by
  pushing the `deploy` branch. Only give write access to people trusted with
  that.
- Work on separate branches and merge through pull requests; don't have two
  sessions pushing to `main`.
- Don't edit the same area in parallel (e.g. two sessions both in `nort/`).
- The committed build output (`hrf-opt.js`, `hrf-opt.js.map`,
  `hrf-opt/main.js`, `hrf-opt/main.js.map`) conflicts whenever two branches
  both change client code. Never merge those files by hand: resolve the
  source conflicts, run `sbt fullOptJS` again, and commit the new build.

## Gotchas

- Over https (or on `localhost`), the loaders in
  `haunt-roll-fail/loader.scala` store files in Cache Storage with
  `cache.add`. When that rejects (a missing file or a failed request) they
  load the file directly instead. Without that fallback the game hangs on
  "Loading assets". Over plain http from an IP there is no secure context,
  `window.caches` is undefined, and the loaders always fetch directly. Never
  call `dom.window.caches.toOption.get` unguarded: it gives a black screen
  with `None.get` in the console. Test changes to the loaders both on
  `localhost` (cache path) and through a non-localhost http address (no
  cache).
- Some webviews have Cache Storage that never answers or refuses: Discord's in-app browser on an iPad stayed on the first
  log lines ("John 3:16", the game's name), as every image, the menus' too, waited on `caches.open` (2026-11-26). The three
  cached loaders share `CacheFirstLoader` in `loader.scala`: a cache that rejects, or hasn't answered in 6 seconds (20 for
  `cache.add`, which downloads), is given up for the page's life (`CacheGuard.broken`) and every load waiting on it, and
  after, goes straight to the network. Test with Chromium and `CacheStorage.prototype.open` replaced by a never-settling or
  rejecting promise: the menu should show after about 6 seconds.
- localStorage never stops a page (2026-12-17, addidinu on Discord: in Discord's in-app browser on an iPhone and iPad, Northgard
  showed only "John 3:16" and its name on a black page, while Safari worked): Northgard's saved local games (12 of each kind, each
  growing a move at a time) filled the webview's storage, which is apart from Safari's, and the settings saved on load threw a
  QuotaExceededError. `web.Local` (`web.scala`) now catches every error, and a write that doesn't fit deletes the oldest saved local
  game (keys `<settings key>.<kind>.game.<time>` and `.moves.<time>`, any game, never the one being written) and tries again; storage
  refused altogether reads as empty. Every game. Test: fill localStorage with `nort.quick.moves.<time>` keys in Chromium and open
  `/play/nort`: the menu should show, with "storage full, deleted saved local game" in the console.
- Timers and a page that never starts (2026-12-17, addidinu on Discord: Northgard still blank in Discord's in-app browser on iPhone and iPad
  after the localStorage fix): `index.html`'s `fix-timer` runs every timer in a worker (HackTimer), and a worker that never answers stops
  every timer and so the page, blank. It now checks the worker: with no answer in 2 seconds it puts back the page's own timers and moves
  what was waiting to them (`window.hrfTimers` says which). Its `startup-check` script shows a box when nothing (no choice, no canvas, no
  action pane text) is on the page 20 seconds after it began loading: the game, the timers, local storage, Cache Storage, the log and the
  last console lines (never the address; the seat's user and secret are cut out), with Reload and "Send to the site" (a `/report-bug`
  issue titled "Page didn't start"). `window.onerror` in `hrf.scala` logs an error with no error object by its message (it threw before).
  Test both with WebKit: `PLAYWRIGHT_BROWSERS_PATH=<dir> node <playwright>/cli.js install webkit` (installs into its own folder; its
  host check fails but the browser runs once the apt packages it names are installed), a `Worker` replaced by one that never answers,
  and `hrf-opt.js` blocked.
  Timeouts waiting when it falls back keep the time they had left (they all went off at once before, the cache's 6 and 20 second
  checks too; 2026-12-18, addidinu: loading very slow since the day before, not reproduced). A full Cache Storage (`cache.add`
  rejecting with QuotaExceededError) is given up for the page's life (`CacheGuard.full` in `loader.scala`), as each picture was
  downloaded twice, once for the refused add and once directly.
- The game's script is fetched again when it fails to load (2026-12-18, ironhide on Discord: Company of Heroes on Android Chrome, opened
  two minutes after a deploy while the server restarted, got no script and showed the startup check's box): `load-hrf-version` in
  `index.html` retries 2 s, 4 s, 8 s ... then every minute, only after an error, so it never runs twice, and keeps its state in
  `window.hrfScript`. The startup check's box gives that state ("Script: downloading for 25 s", "failed, fetching again in 16 s (try 4)";
  it said "loaded" once the element existed), says "The game is still downloading" while it is on its way, keeps its facts current and
  goes away by itself once the game shows. A request that hangs rather than fails gets no retry, so the box says to tap Reload.
- Full screen isn't in every browser (2026-12-18, addidinu on Discord: Northgard still blank in Discord's browser on iPad and iPhone
  after the timer fix; a Company of Heroes player on iPhone Edge sent the page's own report): iPhones and the in-app browsers (WKWebView)
  on iPads have no `requestFullscreen`, and the "Full Screen: Always" setting called it while the settings were applied (`applySettings`
  in `hrf.scala`), so for a player who had picked it the page threw before the menu and stayed on "John 3:16" and the game's name. It goes
  through `requestFullScreen` now, which does nothing where the API is missing and ignores a refusal. Test: WebKit with an iPhone profile
  and localStorage `<settings key>.settings` = `AlwaysFullScreen`.
- A picture that fails to load (the server is down for a few minutes at each deploy; a 404; a dropped request) no longer stays
  broken for the page's life (2026-12-16: a Northgard game opened during a deploy showed a broken Market Place card and black map
  tiles; Arcs did the same): `CachedBlobImageLoader.direct` in `loader.scala` treats an error answer like a failed request, gives the
  game an empty image so it starts, and `BlobRetry` fetches it again in the background, 2 s, 4 s, 8 s ... then every minute, for about
  seven minutes; once it comes, the same image element takes it (`BlobImageWrapper.replace`, and the deferred assets' copies through
  `follow`), the panes' `<img>` showing the old address are given the new one and a `resize` event redraws the canvases. Every game.
- Browsers keep every image in Cache Storage under `hrf-image-cache-<imageDataVersion>`
  (`HRF.imageDataVersion` in `haunt-roll-fail/hrf.scala`) and never refetch it. When an image
  changes but keeps its file name, bump `imageDataVersion`, or players keep seeing the old one
  (the large Northgard buildings kept their black corners that way). Older caches are deleted
  on load.
- Northgard building space positions (`small`, `large`, `carved` in `nort/tiles.scala`) were
  measured from the printed slot frames on 2026-10-06; after moving any, rerun
  `nort/tools/tile-masks.py` for the grid (it regenerates the photo tiles' masks slightly
  differently on other library versions, so keep only the tiles you changed).
- The 23 Squires and Disciples deck cards (`SquiresDeck`, listed in
  `effectsSquires` in `haunt-roll-fail/root/cards.scala`) have images in
  `webp2/root/images/card/deck/`, `apprentice.webp` through
  `the-faithful.webp`. They come from the Leder Card Library
  (https://cards.ledergames.com/, data at
  `https://ledercards.netlify.app/cards.min.json`, images under
  `https://ledercards.netlify.app/cards/root/en-US/`), cropped and resized
  to the 512x708 size of the other deck cards.
- The Squires and Disciples card effects are in `root/deck-squires.scala`
  (`SquiresDeckExpansion`), with small hooks in `turn.scala` (Shadow Council,
  Brazen Demagogue), `battle.scala` (The Faithful, Friend ambushes),
  `game.scala` (Silver-Tongue rule, Brazen Demagogue scoring, Friend crafting
  limit) and `ui.scala`. Rulings follow the Root Database FAQ. Deliberate
  simplifications:
  - Friend of the ___: once per turn, on your turn, an X card in hand is
    replaced by a `FriendCard` of the chosen suit until the end of the turn
    (`revertDisguises` at `CleanUpAction`). On other players' turns it
    works for ambushes, and for paying a Squires card's cost with a card of
    the Friend's suit as any suit (`PayFriend`, offered by `payments`, e.g.
    Mice-in-a-Bush, which only took cards of the clearing's suit until
    Wood through Conquest on 2026-10-27; it only adds choices, so no option). A Dominance card can be disguised too, to be spent as
    another suit (e.g. to take a Dominance of that suit; 2026-10-21);
    spent, it goes to the available Dominances when the disguise ends.
  - Silver-Tongue: in games with the hidden default option `SilverTongueOneEffect` (2026-10-30) the chosen
    clearing counts as ruled for one effect, as the card says: it ends when the next recorded move made while it holds, and
    the questions it asks on the way (the Council's Assemble asks for Loyalists before it checks the ruling; 2026-10-30),
    come back to a menu, at the first `soft()` (`silverTongueOneEffect` in `root/deck-squires.scala`, which wraps the `Void`
    `loggedPerform` hands on, so replays stop at the same point), and a
    Negotiations there asks no card for the clearing's other ruler. Older games keep it until the end of the current phase,
    and their Negotiations still asks a card for the other faction that rules the clearing; a running game can be switched over
    with `SilverTongueOneEffectAction(X)` (done for Destiny in Right on 2026-10-30).
    The Keepers' whole Recover is that one effect: the ruled clearings are counted once when it starts, so a Silver-Tongue clearing
    counts for every relic recovered (`RetinueRecoverContinueAction` in `root/faction-expedition.scala` carries the count). It ended
    after the first relic, so in Right of Betrayal (2026-11-25) a Jewel 2 after a Jewel 1 discarded the Faithful Retainer. New games
    get the hidden `SilverTongueWholeRecover`, in `RulesVersion6`; a running game can be switched over with `SilverTongueWholeRecoverAction(X)`.
    Lilypad Diaspora's Settle (16.5.1) is one effect too: a clearing treated as ruled holds through the whole Settle, the moves in
    (by `RuledMove`), then the battle or the Peaceful enclave, until `InvasiveEEEDoneAction` (`game.silverTongueHold`, which
    `silverTongueSoft` leaves alone). The ruling ended as soon as the Settle was picked, so in Revolution and Upheaval (2026-12-19) only
    the Lake's waterway moves were offered. New games get the hidden `SilverTongueWholeSettle`, in `RulesVersion15`; a running game can be
    switched over with `SilverTongueWholeSettleAction(X)`.
  - Brazen Demagogue: the dominance can be activated only right when it is
    taken; the player keeps scoring (`demagogue` flag in `FactionState`).
  - Feather Rufflers, Spy Network, Silver-Tongue and Friend are usable from
    the Birdsong, Daylight and Evening menus on your own turn.
  - Feather Rufflers is resolved when crafted in games with the hidden default option
    `FeatherRufflersOnCraft` (`root/meta.scala`, `FeatherRufflersCraftedAction` in `root/deck-squires.scala`):
    it places its two warriors in a clearing with the crafter's pieces and is discarded, as its parchment text
    box (like the Favor cards') says (2026-10-30: the Knaves crafted it with Apprentice and it stayed
    among their crafted cards). Older games keep it as a crafted card used later from those menus (and returned to hand to pay
    for a Squires card); a running one can be switched over with `FeatherRufflersOnCraftAction(X)` (the Air versus Might,
    2026-11-04, the Council crafting it again after returning it).
- The Dawn and Dusk deck (`effectsDusk` in `root/cards.scala`, effects in `root/deck-dusk.scala` and hooks in `battle.scala`,
  `turn.scala`, `craft.scala`, `movement.scala`) was checked against its 31 printed cards (`webp2/root/images/card/dusk/`) on
  2026-11-13 (it "had a lot of bugs"). New games get the hidden default option `DuskDeckFixes`: Fowl Play is in the deck (it was
  left out, with no reroll; `Deck.fowlPlay`, last in `Deck.catalog`, as saved games name cards by their place there): after the roll
  the attacker may pick a die and discard a bird card or Fowl Play to reroll it, again after each reroll (`FowlPlayAskAction` in
  `battle.scala`); Sly Dog is asked only when the attacker could battle another enemy there, and a skip passes on that battle alone
  (`SlyDogSkipAction`; it skipped Sly Dog for the rest of the turn); Old Friend is asked only for a draw of a card or more with cards in
  the discard pile, and is offered beside Informants at the Evening draw; a defender's Guard and Hoarders are offered only when they
  can save a piece, as an attacker's are. Readings kept: Public Relations is one more card of hand limit, Dusk Awakening draws after the
  hand limit, and Service of the Foxes, Rabbits and Mice must be used at the next Birdsong (no "may"). `ReplayCheck <games> all dusk`
  plays it with every official faction and counts the cards' choices (empty regions are left out of its comparison, as the cards'
  `game.dawn`, `noon` and `dusk` are registered lazily).
- The Clockwork bots (Leder's Clockwork Expansions 1 and 2, the Law of Rootbotics; asked for on 2026-12-19): Mechanical Marquise 2.0,
  Electric Eyrie, Automated Alliance, Vagabot, Logical Lizards, Riverfolk Robots, Drillbit Duchy and Cogwheel Corvids (`CWMC` ... `CWCC`,
  `root/clockwork-<faction>.scala`, each header listing the readings), with the general bot rules, difficulties, traits, priority markers,
  the Map Interactions, the Riverfolk Basic Services and the Corvid Bot Interactions in `root/clockwork.scala` (`ClockworkExpansion`,
  `ClockworkRiverfolkExpansion`). Each bot extends its human faction's trait with `Clockwork`, its state the human state with
  `ClockworkState`. In the standard setup they are the picker's "Clockwork Bots" group, played only by bots (`Meta.botOnly`), each with its
  "Difficulty" and "Traits" sections and Fully Cooperative (`Meta.clockworkOptions`). In Advanced Setup (Law of Root A.3) each is a toggle,
  "Clockwork Bots" (`AdsetBotOption`): a picked bot is a player of its own beside the seats (`MetaAdset.createGame`), seated at random with
  them, set up in its turn of the faction setup, and left out of the card and faction drafts (`game.drafters`); the faction it replaces isn't
  drawn (Vagabonds aside), and with one or two humans the dominance cards leave the deck before the card draft. The runner asks the meta's
  `builtInBot` for a player that isn't a seat. Bots never ambush. A game with a bot is unranked. The panel shows a line with the bot's
  difficulty, traits and order card, and its overlay the rules and a link to its Law of Rootbotics chapter. Not played: the Riverfolk
  Advanced Services and the fan bots. `ReplayCheck <games> cw` (`cwhard`: Nightmare with every trait, `cwlog`: the game `CWGAME`'s log)
  and `cwadset draft` play them.
- The fan-made Doomed Expansion for Root (slugfacekillah; BGG 482234, PnP files on Google Drive, rules "LAW of DOOM", section D3;
  asked for on 2026-11-13, its three "Decks & Things" first): the Frankendeck is the Deck choice "Frankendeck (fan-made)"
  (`FrankenDeck` in `root/meta.scala`): a core of 30 in its own art (`card/franken/`, cut from the PnP 63x88 PNGs with their
  bleed trimmed; the 20 items are `Deck.frankenItems`, its Sabotage! is a Saboteurs card, and the ambushes and dominances are the
  usual cards drawn with the Franken art, `Deck.art` and `Deck.frankenArt`, set by `Game`) plus 30 persistent effects of the
  Might and Right (no Favors), Exiles and Partisans, Dawn and Dusk and Squires and Disciples decks, drawn at setup by suit and
  cost (`frankenRecipe`, `FrankenDeckAction` in `root/setup.scala`, before the map); the rest go out of the game. Its back is
  `card-back-art-fd`. `ReplayCheck <games> franken` plays it. The Action! Deck Booster (D3.2) is the toggle "Action! Deck Booster (fan-made)"
  under Deck, offered with 5 or more players (`ActionBooster`): its 10 cards (`Deck.actionBooster`, `ActionCard` in `root/deck-action.scala`,
  art `card/action/`) go into the deck once for each player above 5, once with 5, twice at most (`Deck.boosters`). An Action! card is spent from
  its owner's menus on their turn (`ActionCardMainAction`; a move or battle it starts is paid when done, `ActionPayAction`, like the Squires),
  the sword's extra hit also in a battle they are in (`ActionSwordHitAction`, in `BattlePostRollAction`); the bag adds 2 to the hand limit
  that turn (`HandLimitAction`); the Secret! cards are birds, either discarded to draw the top card, the Cancel one a counter-ambush
  (`askCounterAmbush`), the Score one 3 VP at the start of Birdsong (`SecretScoreAction`). Using a card as its item isn't done.
  `ReplayCheck <games> six action` (or `seven`) plays it. The Dark Deck (D3.1) is the Deck choice "Dark Deck (fan-made)" (`DarkDeck`):
  its 66 cards (`Deck.darkDeck`, art `card/dark/`, back `card-back-art-dd`), the Abomination suit (counts as fox, rabbit or mouse,
  never bird; `SuitAsset.matches`), the Cursed card (can't be spent or discarded, `DirectDiscard` leaves it in hand; crafted with 4 of
  any suit for 3 VP and the Cursed Idol, then out of the game), Dark Dominance (the Idol and 3 connected ruled clearings), the dark items
  added to the shared supply (Torch, Book of Names, Rabbit's Paw, Cursed Idol; `Item.title` is their display name, `name` what saves
  write) and the persistent effects, all in `root/deck-dark.scala` (`DarkDeckExpansion`, its header lists the readings). Traps and the
  Golden Knight is drawn on the map (`GoldenKnightMarker`, display only). Two pieces are ownerless-style hirelings added when their card is
  crafted (`ensure`): Bear Traps' two traps are tokens of the card's owner that can be battled (`TrapLayer`, owner `game.trapOwner`, which
  `HirelingEx.owner` reads, as an effect would make the hireling transfers hand it on), and Rodent Zero's 20 Infected are their own player
  (`InfectedHorde`, no owner, so asks for it go to the current player), defenders that always take the higher roll, counting for rule
  (`DarkDeckExpansion.plague` beside `game.unhired`), spreading at the end of the owner's Evening (at `CleanUpAction`, as the factions'
  expansions take `EveningEndAction` first) with the Hundreds' suit die. Neither is listed with the hirelings. The Vagabond's Book of
  Names (`HeroPlayer.named`, allied until the end of the turn, its marker unmoved), Rabbit's Paw (`HeroPlayer.paw`, in Daylight any other item)
  and Cursed Idol (never exhausted, damaged or discarded: `ToExhaust`, `ToDamage`, `ToDiscard` in `root/items.scala`; it counts
  toward the Evening item limit but is never the one dropped) follow Law of Doom D3.1.2; with Book of Names, aiding the named faction
  scores 1 and leaves its attitude unmoved, and Infamy in a battle alongside it scores every second time (`namedInfamy`, half rounded down).
  `ReplayCheck <games> base dark` plays it.
  The Doomed Vagabonds (D7) are the toggle "Doomed Vagabonds (fan-made)" under the Vagabond (`DoomedVagabonds` in `root/meta.scala`):
  seven more characters, Bard, Barkeep, Berserker, Blacksmith, Swindler, Zealot and Grouch (`DoomedCharacters` and
  `DoomedVagabondsExpansion` in `root/doomed-vagabonds.scala`, its header lists the readings), their starting items and special actions
  from the cards (Inspire takes hits with cards matching the clearing; Raging, Hammertime, Encouragement, Grift, Devour and Scram! are
  Daylight actions). Their pictures and titles are cut from the PnP cards by `root/tools/doomed-vb.py` (the art keeps the card's
  background, as there is no cut-out). `ReplayCheck <games> vb doomedvb` plays two Vagabonds a game and takes their special actions
  whenever they are offered.
  The Doomed Knave Captains (D6) are the toggle "Doomed Knave Captains (fan-made)" under the Knaves (`DoomedCaptains` in `root/meta.scala`):
  six more Captain cards, Bard, Barkeep, Berserker, Blacksmith, Swindler and Zealot (`Knaves.doomed` in `root/faction-knaves.scala`, its
  comment lists the readings), dealt with the twelve official ones (`Knaves.captainsFor`). Their pieces are the stickers' heads, cut by
  `root/tools/doomed-captains.py`. `ReplayCheck <games> kd doomedcap` picks them whenever dealt and takes their choices whenever offered.
  The Turnlings (D8) are eight double-sided hireling cards, sixteen hirelings offered in their own folded sections, "Staunch Turnlings
  (fan-made)" and "Demoted Turnlings (fan-made)", none picked by default (`Meta.turnlings`, apart from `Meta.hirelings`), and the toggle
  "Turn Over Hirelings" (`TurnOverHirelings`): a player reaching a hireling marker gives the hireling to another player, who rolls for
  its control (`TurnOverHirelingAction`). All of it is in `root/turnlings.scala` (`TurnlingsExpansion`, before `HirelingsExpansion`; its
  header lists the readings): Whisperers in forests, the Infected (their own warriors here, not the Dark Deck's `InfectedHorde`), the
  Golden Knight, Cardinals and Caravans, Doomsayers and the Flame, Vultures, Bugs, Grunts and Fine Swine, Forest Connections
  (`ForestShortcut` in `game.transports`), Bottom Feeder, Golden Pig, Corporate Overreach's Demand die and Miracle Cure-All (copies a
  crafted card through `dopple`). The Infected and the Golden Knight aren't drawn with the Dark Deck. Card art and pieces are cut from
  the PnP cards and stickers by `root/tools/turnlings-art.py` (`card/<style>-card`, `turnling-*`). `ReplayCheck <games> base
  hire:TMM,TIN,... turnover turn` plays them and takes their choices half the times they are offered.
  The Legends Scenarios (D5) are the folded choice "Legends Scenario (fan-made)" (`LegendsScenario`, `Meta.legendsOptions`): a
  thirteenth clearing, the scenario space (`LegendSpace`, `Clearing(0)`, registered by every `FactionState` and in
  `game.clearings` once placed, `game.limboClearings` for the Limbo loops), put at setup in a forest beside the most inner clearings
  (`game.legendForest`) and linked by trails (`LegendsExpansion.connected`, `linked` in `Roads` and `ForestRoads`), drawn at that
  forest's name (`center` in `root/ui.scala`). Castles & Catacombs and The Fifth Ruin (its Ring, a ninth item `Ring`, with eight Ring
  rules and five capture rules) are in `root/legends.scala`; Dark Rituals and Hunt the Legend, with the five Legendary Monsters (their
  own player `LegendBeast`, health in `game.monsterHealth`, roaming at the start of each Evening from round 2, blocking moves out of
  their clearing until appeased, slain at the ghost face for their weapon items `Mauler` ... `Bushblazer`), in
  `root/legends-monsters.scala`. Both headers list the readings. Art is cut from the PnP sticker sheet and cards by
  `root/tools/legends-art.py` (`webp2/root/images/legends/`, the items in `item/`). `ReplayCheck <games> base castles legend`,
  `vb fifth ring:<Rule> capture:<Rule> legend`, `base rituals monster:Pick<Monster> legend` and `vb hunt legend` play them.
  The Doomed factions are three fan factions in the picker's Fun Factions (`Meta.fun`), with their art cut from the PnP boards and token
  sheets by `root/tools/doomed-factions-art.py` (warriors from the Turnlings' pieces) and a simple bot (`GameEvaluationDoomed` in
  `root/bots/bot-doomed.scala`); each file's header lists the readings. The Warriors Wake (WW, `root/faction-wake.scala`): Vultures,
  Despair tokens (no buildings in their clearings, `Game.freeSlots`), the Mess (warriors removed in their Frenzy go there, `game.wakeFrenzy`
  in `game.dead`), Bolster, Converge, Frenzy, Feast, Consume and Scavenge; the discard pile is hidden from the others (Hoarders). The
  Doomsayers Union (DU, `root/faction-doomsayers.scala`): demand dice (`DemandDie`, black, orange, yellow), the union card (strikes,
  locks, Cats on Strike!), Recruit, Renegotiate, Crusade, Consecrate and Craft with revealed cards scored in Evening, Flames in enclosed
  forests (no enemy moves there, `validDest`) and The End, their win when no Flame is left to light. The Whisperers Guild (WG,
  `root/faction-whisperers.scala`, only with 5 or more players, `validateFactionCombination`): warriors in the forests, face-down Insight
  markers known only to the Guild (`insight`, shown to it in the action pane, `Game.viewInsight`, and to everyone as the hex back), revealed
  on other players' turns: `WhisperersExpansion` is second in `expansionsFor` and looks before every phase step (`TopLevelAction`) at the
  buildings placed, crafts made and removals since (`watch`), offering what they set off. The Favored Suit counts cards discarded from an
  enemy's hand (`WhisperersExpansion.discarded`, called from `DirectDiscard`), Midnight actions come at the start of a turn after another
  player's, and Instigate's points go to the Guild. `ReplayCheck <games> ww`, `du` and `wg` (5 and 6 players) play them.
  The Re-Imaginings are four more Fun Factions, each file's header listing its readings, art by `root/tools/reimaginings-art.py`.
  Eyrie's End (EE, `root/faction-eyries-end.scala`) is an `Aviary` (the Eyrie's Decree, Turmoil and leaders, with the new leaders Patron,
  Megalomaniac and Hedonistic in `faction-aviary.scala`): five Cardinals drawn at random with its warriors, which other factions may move as
  their own on their turn (The Red Menace, added to every `MoveInitAction` by `EyriesEndExpansion.redMenace`), caravans that craft and move
  with its warriors, the clearing's ruler drawing a card (Roving Caravans: the transport marker `CaravanDrawn` keeps it to once a move), and
  rule where tied on its turn (Lords of Corruption, in `ruleValue`); A New Roost places 3 warriors, as the rules say, and the board picture was changed from "up to 6" to 3 (2026-11-15; `new_roost_3` in the art script). Dawn of the Marquistadors (DM, `root/faction-marquistadors.scala`): the
  ship landing on an edge river clearing, outposts placed with two matching treaties (cards kept face up), treaties counted as warriors in
  battle, wood moved to the ship for the Keep (all 8 win). The Doomed Vagabond (DV, `root/faction-doomed-vagabond.scala`, 4 or more players)
  is a `Hero`: Despot Infamy (`faction-hero.scala`), peace offers with Hostile factions and the Collect Bounty quests (in `Quest.all`, so
  saves name them) offered in every menu of the current faction (`DoomedVagabondExpansion.anytime`, beside the Lilypad Negotiations in
  `internalPerform`), quests freshened each Evening. The Naifs of the Deep Woods (NW, `faction-knaves.scala`) are the Knaves with Alliance
  warriors (`Knaves.warriorName`). `ReplayCheck <games> ee`, `dm`, `dv` and `nw` play them.
  The Urban Legends maps (the Drive's "And what is THIS" folder; 2026-11-17) are two more Map choices, "Urban (fan-made)" and
  "Legends (fan-made)" (`UrbanMap`, `LegendsMap`; `UrbanBoard` and `LegendsBoard` in `root/maps.scala`, images in `urban/` and `legends-map/`,
  as `legends/` holds the Legends Scenarios art), also drawn by "Random" (not "Random Official"). The boards print no names, so the clearing
  and forest names are made up (Lumberyard, not Sawmill, as region ids must not clash with piece names); Urban's ruins are its three R slots and
  the 0 slot, Legends' its four keeps, and a Legends Scenario's space is always in Legends' stone circle (`Board.scenarioForest`).
  The regions, water masks and names are made by `root/tools/urban-legends-art.py`. `ReplayCheck <games> urban` or `legendsmap` plays them.
  The seven Doomed factions and Re-Imaginings are in Advanced Setup's faction pool too, off by default like the other fan factions
  (`AdvancedSetup.doomed`; 2026-11-17). With one of them in the pool, the draw leaves out sets that hold factions that can't play
  together, or the Whisperers Guild under 5 seats or the Doomed Vagabond under 4 (`AdvancedSetup.clash`); pools without one draw as before.
  `ReplayCheck <games> doomed adset` plays Advanced Setup games, the seats drafting at random.
- The Outsiders Expansion for Root (slugfacekillah; BGG's top-rated fan expansion; PnP files on Google Drive, rules "Law of Slug"; asked for on 2026-11-17) is being added one part at a time; Croakers Coven (`XC`) and the Grouch Vagabond were already on the site. Art is cut
  by `root/tools/outsiders-art.py` from the token sheets and boards, and the warriors from the meeple file "Meeples.svg" (Outsiders meeples
  by The Irreverend; its header says how to render it). Bone Patrol! (BP, `root/faction-bone-patrol.scala`, its header lists the readings)
  is a Fun Faction and in Advanced Setup's pool (`AdvancedSetup.doomed`): pugs (`Pug`) led by the Alpha (`Alpha`, never removed, an extra
  hit attacking, absorbs one hit where it is, Protective Breed; always rules its clearing, 99999 in `ruleValue`), stashes, and twelve bones,
  `Bone(suit)` face up (a token moving with the warriors, `BoneMove`) or `BuriedBone(suit)` face down (Tenacious, never hittable or
  attackable: `BonePatrolExpansion.hittable` in the battle's hit assignment, `validAttackTarget`), with the Rollover and the Bone Collection
  as locations of the player (`rollover`, `collection`). Obedient moves (`ObedientMove`) start or end at the Alpha; Guard Dogs is offered
  in every phase menu of the other players (`guardDogs`, shared rule in `rules` through `BonePatrolExpansion.guarded`, cleared at their
  `CleanUpAction`). `ReplayCheck <games> bp` plays it.
  The Winged Menace (WM, `root/faction-winged-menace.scala`, its header lists the readings) is a Fun Faction and in Advanced Setup's
  pool: bats (`Bat`) spawning in The Nexus (`TheNexus`, a region of its own next to the four caves, `WingedMenaceExpansion.adjacent`),
  the ruins turned into caves (`game.caves`, drawn as `Cave` and taking their slot when emptied, `freeSlots0`), Fight or Fright picked at
  each battle's start and revealed before the hits (Fright moves the enemy's warriors instead, `MenaceFrightAction`), Squatters
  (an infestation where it removes an enemy building), infestations on two rows (`top`, `bottom`: Spawn and draw bonuses), Guano as
  its own ownerless player (`GuanoMess`, not listed with the hirelings) and Dark Passage, offered in every phase menu of the other
  players. `ReplayCheck <games> wm` plays it.
  The Order of the Forest (OF, `root/faction-order-forest.scala`, its header lists the readings) is a Fun Faction and in Advanced
  Setup's pool: warriors (`Devotee`) and four suited High Priest pawns (`HighPriest(suit)`, warriors in battle removed last, `Rearguard`,
  never ruling, `case _ : HighPriest => 0` in `ruleValue`, moving alone ignoring rule, `PriestsMove`), the Foreseen and the Order Card
  (`foreseen`, `order` card piles; Daylight actions only in clearings matching it), Minister (soup and coins tokens), Witness (its hits
  swap enemy warriors for its own, the swapped ones going to The Ranks, `ranks`, a location of the Order holding other factions'
  figures, scored at Rest), abbeys (`OrderAbbey(suit)`) and Congregate (crafting with pawns and abbeys of their own suit, in one clearing,
  `pick`), Martyrs (removed pawns go to `altar`, each giving its suit's ability), Power of Faith (tokens add to its hits) and Reclamation
  (an enemy removing its warriors on its turn may return as many of one player's from the Ranks, at `ForcedRemoveCleanupAction`).
  `ReplayCheck <games> of` plays it.
  The Twelve Colonies (TW, `root/faction-twelve-colonies.scala`, its header lists the readings; "TC" is the Twilight Council's, so its
  images are `tw-*` in `faction/colonies/`) is a Fun Faction and in Advanced Setup's pool: snakes (`Snake`, warriors) and turtles
  (`Turtle`, warriors dealing no hits, Hard Shelled; on a path they are in `onPaths` and counted in `paths`, drawn at the path's middle,
  and any other player moving along that path by trail pays a card matching one of its clearings, `TWTollAction`), Capitols and Commons
  (Colonize, Recruit with ballots, Claim), and the Democratic Process each Birdsong: the one of 3 Laws (of 16, `ColonyLaw`, art `tw-law-<name>`)
  drawn and kept, nominations and seconds for an Election (`Nominee`), two voting rounds with ballots from the Public Trust (bought
  by removing warriors), the Colonies breaking ties. A Law in effect reaches the rest of the game through `TwelveColoniesExpansion`'s
  checks: `battleAllowed` in `canAttack` (the Paxes, Omnius Exitus), `usable` in `canPlace` and `passable` in `Roads`, `artifex` in
  `craftableWith`, `ruleless` in `RuledMove`, `noWild` in `canAmbushWith`. `ReplayCheck <games> tw` plays it.
  Old Man Tinker (OMT, `root/faction-old-man-tinker.scala`, its header lists the readings; images in `faction/tinker/`) is a Fun Faction
  and in Advanced Setup's pool: three robot pawns (`Robot`: Wolfbot, Birdbot, Owlbot, never hit, `OldManTinkerExpansion.hittable` in the
  battle's hit assignment) whose R.S.I. gears are warriors of their own in the robot's clearing (`RobotGear(robot)`, moving only all
  together with the robot, `RobotMove`; a hit turns one into a gear token there), gear tokens (`Gear`) and drones (`Drone`, warriors)
  sharing twenty tokens (`tokensLeft`), the Old Man (`OldMan`, a token that moves into forests too, so the player registers the forests as
  locations), factories, Production (level 0 to 2, gears or drones), the Breakage Dice, Bustle, Tinker, Repair, Overproduce, Restructure
  and Do-Over. `ReplayCheck <games> omt` plays it.
  Its Upstarts & Renegades deck is the Fan Deck "Upstarts & Renegades" (`UpstartsDeck`; 2026-11-18): the base deck's ambushes, items and
  dominances (its cards 1 to 29 are those) and 25 persistent effects (`Deck.upstarts`, art `card/upstarts/` and back `card-back-art-ur` cut
  by `root/tools/upstarts-art.py`), all in `root/deck-upstarts.scala` (`UpstartsDeckExpansion`, before the other decks' expansions; its header
  lists the readings; its Sabotage! cards are the Saboteurs, so `ExilesDeckExpansion` is on with it). State is `game.upstarts`. The Murder Hawk
  is a warrior of the crafter (`MurderHawk`, waiting in each faction's `HawkPerch`; moving with it ignores rule, `RuledMove`), the warriors on
  Baron Von Costume sit in `OnCostume`, the Trailblazers' trail is a transport (`TrailMove`, only in games with the deck), the Escorts' ruled
  clearing goes through `rules` (`escortRules`), Cooperative Housing adds a slot (`game.slots`), and one check before every recorded action
  scores its clearing's new enemy buildings, discards the Murder Hawk's card when the hawk is removed and Baron Von Costume when none of its
  owner's warriors are left on it. `ReplayCheck <games> base upstarts` plays it; `upstartsall` deals every effect out crafted at the first
  Birdsong (the hidden `UpstartsTestDeal`) and counts their choices.
- The fan deck "Sorcery of the Enchanted Woods" (`SorceryDeck`, a Fan Deck; 2026-11-19, asked for on Discord as "the Magic deck") is from
  the Tabletop Simulator mod 2413287097 (uploaded by slugfacekillah, "Not Mine": its designer isn't named; no rulebook, the card text is
  the rules): the base deck's ambushes, items and dominances, 25 persistent effects (`Deck.sorcery`) and a fifth, bird Dominance for six
  crafted improvements (`SorceryDominance`, last in `Deck.catalog`), all in `root/deck-sorcery.scala` (`SorceryDeckExpansion`; its header
  lists the readings). Art `card/sorcery/`, back `card-back-art-se` and the Garden of Glory and Wizards Tower pieces (`GloryGarden`, a
  token, and `WizardsTower`, a building, waiting off the map in `SorceryShelf`) are cut from the mod's sheet by `root/tools/sorcery-art.py`.
  State is `game.sorcery`. Living Buildings counts its owner's buildings twice in `ruleValue` and adds a rolled hit in battle; The Wizards
  Tower is a crafting piece of any suit (`frogCraft`); Treewalking is the `TreeWalk` transport; Hailstorm's picks are recorded one clearing at
  a time (`game.sorcery.hail`), as a soft pick made the bots try every combination. `ReplayCheck <games> base sorcery` plays it;
  `sorceryall` deals every effect but Hailstorm out crafted at the first Birdsong (the hidden `SorceryTestDeal`) and counts their choices.
  Its two maps are Fan Maps, "Deep Woods" and "Wastelands" (`DeepWoodsMap`, `WastelandsMap`; `DeepWoodsBoard` and `WastelandsBoard` in
  `root/maps.scala`, images in `deep-woods/` and `wastelands/` made by `root/tools/outsiders-maps.py`, which also prints the Deep Woods
  building slots), also drawn by "Random". Clearing and forest names are made up. Their own rules are toggles in the setup's "Fan Map
  Rules", shown only with their map (2026-11-17), unfolded right under the maps, both on by default (Settling 2026-11-18, Water and Barren Trails 2026-11-19; `defaultsFor`, and
  `Meta.settlingOn` in `completeSaved` for setups saved without that map picked), all in `root/outsiders-maps.scala` (`OutsidersMaps`, its header lists the
  readings). Off, the Deep Woods is played settled, each clearing tile baked into the art on the clearing of its number (Law of Slug
  S.1.7), and the Wastelands' barren trails are plain paths. "Deep Woods - Settling" (`DeepWoodsSettling`, S.1): clearings start
  unsettled (wild, crafting pieces pay for nothing, `Unusable` in `root/game.scala`; one slot; two pieces a player), drawn with their
  printed circle (`unsettled-<n>`) until a card settles them with a face-down tile (`tile-<n>`, `game.settled`; slots from
  `DeepWoodsBoard.tileSlots`, `OutsidersMaps.gates` for the UI); a move that would bring a third piece settles first (`mayEnter`), a
  placement is checked before the next step (`TopLevelAction`). "Wastelands - Water and Barren Trails" (`WastelandsWater`, S.2): Water
  (`game.water`, `waterSupply`), the `BarrenTrail` transport (paid with a Water, a staying warrior or a Vagabond item), the Water
  actions, Surrender and Seizure. The "Map Rules" button under the action pane (and tapping a barren trail) shows the rules and where
  the game stands (`"view-map-rules"` in `root/ui.scala`); it shows on both maps, saying so when their rules are off (2026-11-19). `ReplayCheck <games> deepwoods [settling]` or `wastelands [water]` plays them.
- The Capitalists and Anarchists deck (`CapitalistsDeck`, among the Decks since 2026-11-21, a Fan Deck before; the owner's own variation of Might and Right, designed in a thread on
  2026-11-19) keeps the base deck's items, ambushes, dominances and Armorers, puts Dawn and Dusk's three Services in place of the
  Favors, and changes the other effects (`Deck.capitalists`; rules in `root/deck-capitalists.scala`, `CapitalistsDeckExpansion`, its header
  lists them): Command Warren, Cobbler, Brutal Tactics (no point for the defender), Sappers (as printed, 1 mouse) and Scouting Party (cancels one ambush; 1 mouse) cost one card and are paid for at each use with a card matching the clearing (a bird
  matches) or by discarding them; Better Burrow Bank (1 rabbit) is optional and goes back to hand; Stand and Deliver! (1 mouse) must be used at the start of the next Birdsong
  and is discarded, the enemy drawing a card instead of scoring; Tax Collector (1 of any suit, draws two) and Codebreakers are used once when crafted; Royal Claim
  must be used at the next Birdsong. The effects are the base deck's objects, changed where `options.has(CapitalistsDeck)` (`turn.scala`,
  `battle.scala`, the effect hints in `root/ui.scala`). Pictures `card/capitalists/ca-*` by `root/tools/capitalists-art.py` (the base card
  with another card's cost plank and new text, a tan box for the once-used ones). `ReplayCheck <games> base capitalists` plays it;
  `capitalistsall` deals the effects out at the first Birdsong (the hidden `CapitalistsTestDeal`). The bot's `/card Capitalists and Anarchists` shows its 14 different crafted effects on one sheet with their copies (`ca-effects-sheet`, by `root/tools/deck-effects-sheet.py`; 2026-12-11, asked for), and `/card Exiles and Partisans`, `Squires and Disciples` and `Dawn and Dusk` theirs, a row per suit (`ep-`, `sd-`, `dd-effects-sheet`, the same script; 2026-12-12, asked for).
- The Noxious Battery (NX, `root/faction-noxious-battery.scala`, its header lists the readings; images `nx-*` in `faction/battery/`, cut by
  `root/tools/noxious-art.py` from the print-and-play folder's ASSETS; S.P. Shaman's fan Nemesis Expansion, art by disasterman; asked for on
  2026-11-18) is a Fun Faction and in Advanced Setup's pool (reach 5): skunks (`Skunk`), a cannon pawn (`Cannon`, starting damaged on a ruin,
  `damaged` in `NoxiousBatteryPlayer`; damaged it isn't hit, removed or battled alone, `NoxiousBatteryExpansion.hittable` in the battle's hit
  assignment and `untouchable` in `validAttackTarget`; a move with it ignores rule, in `RuledMove`; removed undamaged by an enemy it flips, the
  enemy scores 1 and the Bore's cannonballs roll to adjacent clearings), cannonballs (`Cannonball`, in The Bore, `bore`, scoring 3, 2, 1 when
  fired; Keep on Rollin' rolls one an enemy removes to an adjacent clearing), scent marks (`ScentMark`; Foul Stench moves each enemy's warriors
  and pawns out of their clearings at its `CleanUpAction`). Birdsong: Levy, Fire! (any number of times), Repair; Daylight: craft with scent
  marks, then 4 of Recruit, Battle, Rollout (`CannonballMove`), Rearm; Evening: Spray, Load, draw. `ReplayCheck <games> nx` plays it.
- United Dove Corps ii (UDC, `root/faction-dove-corps.scala`) and Arachnid Association ii (AA, `root/faction-arachnid-association.scala`) are Fan
  Factions and in Advanced Setup's pool (2026-11-19; asked for from a Discord post). There is no rulebook: the rules are their faction boards and
  Advanced Setup cards in the TTS mod "Root - Ultimate Collection" (its `Fan Factions` block), and each header lists the readings; the ii versions
  were picked over the originals. Art in `faction/dove/` and `faction/arachnid/`, cut by `root/tools/dove-arachnid-art.py`; their ? links the Root
  Database page. The Corps: ceasefire and peace tokens (`UnitedDoveCorpsExpansion.battleAllowed` in `canAttack`, `protectedFrom` in `canRemove`),
  refugee cards, a Mandate each Daylight. The Association: adult spiders and spiderlings (`SpiderMove` lets a move take one adult), webs in
  clearings (`SpiderWebFull` holds a captive) and on paths (`paths`, drawn at the path's middle), captives in `cocoon` (`held` says on which web),
  Hunters in `BattleDealHitAction`, path webs catching movers in `MoveListAction`, eggs, mutations (`AAMutation`; Agility is the `SpiderForest`
  transport), Weavers in `craftableWith`, Arachnophobia after the hand limit. `ReplayCheck <games> udc` or `aa` plays them, `dovearachnid adset`
  in Advanced Setup.
- A fan faction's in-game overlay (tapping its player panel) links the designer's print-and-play folder above "More Info"
  (`FanInfo.pnpLink`, the link its ? has; 2026-11-18). The fan decks' ? pictures are in the setup screen's image list
  (`original` in `hrf.scala`), as the setup screen loads no game assets: missing, the picture threw and the box had no Ok
  (2026-11-18); `showOverlay` now always shows the Ok.
- Every fan, playtest and mirror faction has a "?" (2026-11-17): who made it, then what it does and how it plays, a line
  each (`FanInfo.about` in `root/fan-info.scala`). The faction picker shows it as a "?" button beside the name (`Meta.factionInfo`,
  `xstyles.infoButton` in `pickElem`), and Advanced Setup's "Available Factions" toggles as the setup's usual ? (`IncludeFaction.explain`).
  Official factions have none. Display only.
  Every Doomed and Outsiders faction's ?, and the ? of the Doomed setup options (its decks, maps, Vagabonds, Captains, Turnlings and
  Legends Scenarios) and the Outsiders maps, link the designer's print-and-play folder for the whole expansion (`FanInfo.doomedLink`,
  `FanInfo.outsidersLink`; 2026-11-17 and 18): a new part of either gets that link too.
- Root's fan content is grouped apart from the official (2026-11-17): the faction picker's "Fan Factions" (once "Fun Factions",
  `factionGroup`) starts folded to one line ("18 Fan Factions") and opens on a tap (`Meta.foldedFactionGroups`, `grouped` in `hrf.scala`,
  remembered as `picker.<meta>.<group>`); the setup has "Fan Maps" (Tidal Flats, Tundra and Gloom too, since 2026-11-18) and "Fan Decks" sections (Mixed and Dawn and Dusk too, since 2026-11-18, and Might and Right since 2026-11-21, when Capitalists and Anarchists took its place among the Decks as the base deck's playable version; the three still count as official for the rankings) (`FanMap`, `FanDeck` in `root/meta.scala`:
  the same single choice as Map and Deck, through `OneOfGroup.oneOf`, so a folded Map shows "Urban (Fan Maps)"), Adset's "Available Fan
  Factions", and two folders (`BaseOption.folder`, a heading that folds several sections, `folder.<name>`): "Fan Hirelings" (the
  Turnlings) and "Scenarios" (the Legends Scenarios; Ring Rule, Capture Rule and the monster only once their scenario is picked,
  `Meta.optionShown`). A new fan map or deck extends `FanMap` or `FanDeck`, a fan faction goes in `Meta.fun`, a scenario sets
  `folder = Meta.scenarios`. Display only, as options are saved by name.
- The playtest Lilypad Diaspora versions (`LDvB`, `LDvC`, `LDvD`) and the Tidepool Diaspora (`TD`) are no longer offered
  (2026-11-17): they are `Meta.retiredFactions`, out of `Meta.factions`, but still parsed (`parseFaction`) and their `IncludeFaction`
  options kept (older Adset games list them), so older games load.
- The deck cards of the base, Exiles and Partisans and Squires and Disciples decks and the Homeland
  Lilypad Diaspora cards (`faction/invasive/card/hl-*`) have the newer text layout (no title in the text
  box) and the Homeland errata, from a player's Google Drive (2026-10-10). The shared deck's back follows
  the deck option (`deckBack` in `root/ui.scala`: `card-back-art`, `-ep`, `-sd`). The same Drive has
  the revised Council and Knaves boards (English and French), now `tc-board-h` and `kd-board-h`. The
  code already followed most of their changes (Banish hits only warriors and the Council picks where
  they go, Have at Thee! only for the Acting Captain, Run Away!'s forest picked by the enemy); since
  then, Empower's removed warriors wait in the supply (`empowered` in `CouncilPlayer`) until they go to
  the Loyalists, and Governors keeps the Knaves from crafting with a Captain or acclaim at a Governing
  assembly (Filch and Serve).
- Coffin Makers has three rules: forcibly removed warriors only (no option), any warrior returned to a
  supply (`UnthematicCoffinMakers`), or the Homeland errata, "warriors removed, not replaced, from the
  map to their supply" (`ErrataCoffinMakers`, the default and in the Official presets). In `root/game.scala`,
  `dead` is forcible removal, `recycle` any return, `removed` a removal from the map without being forced
  or replaced, and `unreplaced` the same for removals that went to the supply before the errata (Council's
  Empower). Replacements (Hundreds' Anoint and Mob, Lilypad's flips) and returns from off the map
  (officers, acolytes, payments, captives) don't go to Coffin Makers under the errata.
- The Gorge map (`GorgeBoard` in `root/maps.scala`, option `GorgeMap`) uses
  the plain board art the owner uploaded (2026-10-06, no score track, item slots
  or logo; `map-art.webp`), scaled and shifted onto the 2416x2214 frame of the
  earlier printed-board image so every position still fits. The board prints no clearing names, so
  the names (Ranch, Bluff, ...) are made up from the art; the layout card's
  numbers are 1 Ranch, 2 Mesa, 3 Camp, 4 Chapel, 5 Bluff, 6 Saloon,
  7 Lookout, 8 Rapids, 9 Homestead, 10 Forge, 11 Fork, 12 Pueblo. The dam
  path (Forge - Saloon) divides forests (Law of Root M.6.1), so the forests
  above and under it are adjacent in pairs (`acrossDam`: West - Center,
  North - East). The Fork - Pueblo path runs only through the dam's tunnel,
  so it makes no forests adjacent: Center and East (and West and North) are
  not, as a player pointed out on 2026-10-12. The bridge path (Homestead -
  Lookout) divides nothing.
- Root map drawing (`drawMap` in `root/ui.scala`): warriors of the same
  faction and kind in a region are drawn as one figure with a count badge
  (`stacks`, `drawCount`), like the Northgard unit counts. The in-game "Warriors" setting
  (`StackWarriors`, the default, or `SeparateWarriors` in `root/meta.scala`) can
  switch back to drawing every warrior. Every board has a score tracker
  along its bottom edge and an item tracker in its top left corner, where the
  printed boards have them: `scoreTrack` (centre of the 0 box, box spacing) and
  `itemSlots` in `Board` (`root/game.scala`), overridden for the board images
  of other sizes (Autumn, Winter, Mountain, Marsh) in `root/maps.scala`.
  `drawTrackers` draws the tracker image
  (`webp2/root/images/tracker/score-track.webp`, from the owner) there and
  `drawScoreTrack` puts each faction's VP marker on its
  score, stacked upwards when tied, with a count badge past 30. A clearing
  name that would cover the score tracker is drawn just above it instead
  (`nameOverTrack`). The in-game "Board Trackers" setting (`ShowBoardTrackers`, the
  default, or `HideBoardTrackers`) hides both trackers and their markers. Tapping a clearing on the map picks the
  choice about it (`tapKeys`, `tapClearing` in `root/ui.scala`; 2026-11-26), a choice alone on offer too (Battle in
  Fen beside Cancel; 2026-11-27), and a forest the same way (a Knaves move into a forest; `forestAt`, the
  `map-regions` area its centre is in; 2026-11-27), a tappable forest coming before the water's info; a clearing with several choices about it (a Council's Protection Racket: Recruit and Assemble in Crest) is marked and the action pane then lists only its choices, with "All Choices" to go back (`showTapped`; 2026-12-02, asked for), a choice that opens more with it in its list among them (Move from it; `tapChoices`, 2026-12-15: a Council's revealed card listed Recruit, Battle and Assemble in Marsh and no Move), so the next tap takes one; a forest is found anywhere in its woods, inside the clearings round it (`forestAt`, else the nearest forest centre within 450 pixels at the map's edge; 2026-11-30), and a clearing or forest no choice is about opens what is in it: its suits, ruler, building slots, neighbours and every piece by owner, with the map's own icons (`"view-region"`, `styles.regionpiece`; face-down relics and plots stay face down; 2026-11-30, asked for), the water's info still coming before a forest's; the rings around the tappable clearings are drawn only with the in-game "Tappable
  Clearings" setting `ShowTapRings` (`HideTapRings`, the default since 2026-11-27, as most players disliked them). Official VP marker art (`webp2/root/images/vp/`, `officialVP` in
  `root/ui.scala`) exists for the Homeland Twilight Council, Knaves and
  Lilypad Diaspora, cut from page 17 of `root-factions/`. The ten other Leder
  factions (Marquise, Eyrie, Alliance, Vagabond, Riverfolk, Lizards, Duchy,
  Corvids, Hundreds, Keepers) have markers made in the same style: the
  Council marker's laurel separated from its background, on a tile of the
  faction colour (the head colour darkened 8%), with the faction head from
  the Root Database (https://www.therootdatabase.com/,
  `/media/small_component_icons/custom/<animal>100.webp`, the same heads the
  official markers print). They aren't official art; swap in the official
  markers from Leder's print-and-play files if they become available.
  The mirror factions' markers recolour those heads to the mirror colour
  (Negabond's head is the Vagabond's in negative; Longtail Kaliph is a black
  rat on red). Fan factions are deliberately left on their `-glyph` head icon.
- The Gladiator, Cheat and Jailor Captain pieces
  (`webp2/root/images/faction/abduct/kd-captain-*.webp`) are the official
  Homeland meeples, rendered front-on from the 3D models (mesh plus texture)
  in the Tabletop Simulator mod "Root - Ultimate Collection - Homeland
  Expansion" (Steam workshop 3354438467; the save file comes from the
  `file_url` of Steam's public `GetPublishedFileDetails` API, BSON, the
  pieces are the `Vagabond - <name>` objects in its scripts).
- Lilypad Diaspora's Frog cards go into the shared deck only after every faction has set up, so no
  starting hand gets one (reported on Discord, 2026-10-10: the Knaves drew Settlers in a standard setup).
  New games get the hidden default option `FrogCardsAfterStartingHands` (`root/meta.scala`), and the shuffle
  then waits for `SetupDoneAction` (`faction-invasive-eee.scala`); games started before it keep shuffling them
  in during Lilypad's setup, so their replays don't change. `ReplayCheck <games> ldkd` checks starting hands
  (`oldfrogs` for the old timing).
  Advanced Setup draws the hands first (A.7, `CardDraftFive`) and sets up each faction as it is picked (A.8.3), so there the
  Diaspora shuffles them in during its own setup, as its board's 3rd setup step says, and a faction set up after it can draw
  them in its setup (the Woodland Alliance's supporters): new games get the hidden default option `FrogCardsAtDiasporaSetup`
  (`frogsAfterSetup` in `faction-invasive-eee.scala`; 2026-11-11, Betrayal of Right). Without the five-card draft the
  hands are drawn as each faction sets up, so they still wait. `ReplayCheck <games> ldkd draft` checks it.
- Discarded Frog cards skip the Lizard Cult's Lost Souls and go straight to the Pond (or the playtest Lilypads'
  piles), and so do Companions' disguised Frog cards (asked for on 2026-10-13). New games get the hidden
  default option `FrogCardsSkipLostSouls` (`root/meta.scala`, checked in `QuietDiscard` in `root/game.scala`); older
  games keep putting them in the Lost Souls. `ReplayCheck <games> ldlc` plays Lilypad with the Lizards. A running
  game can be switched over by hand: replace the last line of its log (a forced action `X`, e.g. `Next`) with
  `FrogCardsToPondAction(X)` through an `hrf-games` fix; it moves any Frog cards in the Lost Souls to the Pond and sets
  `game.frogsSkipLostSouls` (done for Power for Destiny on 2026-10-13).
- The Woodland Alliance's supporters that are Frog cards show the Frog card back on its player panel, last in the row, and
  are counted in its hint and info overlay ("5 supporters (3 Frog)"), as Frog cards in hand already do, since their back
  shows (`supporterBacks` in `root/ui.scala`; 2026-11-01). Display only.
- The Pond (Lilypad Diaspora's face-up Frog card pile) is shown only with the deck and the discard pile (or among the
  card piles on the map), like the Lost Souls, as any player may draw from it; it was also on the Diaspora's player
  panel until a player found the two copies confusing and the public spot was picked (2026-10-14).
- A spent Frog Ambush goes to the bottom of the Pond (`toPondBottom` in `root/faction-invasive-eee.scala`), as the Homeland
  card says; the log says so. The first reformatted Ambush cards (`hl-frog-ambush`, `card/deck/fr/frog-ambush`) left
  that out, and he replaced them on 2026-10-20.
  Every other discard of it (hand limit, Lizard Cult's Lost Souls skip, Companions) goes there too, as the card says
  "Discard this to the Pond bottom." (2026-10-22: the Lizards' hand limit discard put it on top), in games with the
  hidden default option `FrogAmbushToPondBottom` (`DirectDiscard` in `root/game.scala`, `pondBottom`); older games keep it on top.
  A running game can be switched over with `FrogAmbushToPondBottomAction(X)`, which also moves one already in the Pond to the bottom.
  Leder Games ruled that it goes to the bottom only when played as an ambush (relayed on 2026-10-23), so new games
  get the hidden default option `FrogAmbushBottomOnlyAsAmbush` instead, which turns `FrogAmbushToPondBottom` off
  (`frogAmbushAlwaysBottom` in `root/faction-invasive-eee.scala`): any other discard puts it on top like every Frog card. Games
  started from 2026-10-22 with `FrogAmbushToPondBottom` alone, or switched over by the action, keep it.
- Lilypad Diaspora's Companions stays with the faction that crafted it until the Frog card it turned into another suit
  is discarded (spent), and can't turn a second card meanwhile (asked for on 2026-10-15); it was
  discarded as soon as the card was turned. New games get the hidden default option `CompanionsUntilSpent`
  (`root/meta.scala`; `disguisedBy` in `InvasiveEEEPlayer`, `disguiseSpent` called from `DirectDiscard` in
  `root/game.scala`). A card added to the Eyrie decree is discarded only at Turmoil, so Companions stays until then.
  A running game can be switched over like the fixes below, with `CompanionsUntilSpentAction(X)`.
- Lilypad Diaspora's Negotiations is offered in every menu of an enemy's turn that a soft action makes (a player couldn't
  negotiate from the Twilight Council's Convene menu on 2026-10-16), not only where a faction's menus call the phase hooks
  (`birdsong`, `daylight`, `evening`): `internalPerform` in `root/game.scala` passes each Ask to
  `InvasiveEEEExpansion.anytimeNegotiations`, which adds it with that soft action as its `then`, as a soft action is safe to
  perform again. Not in menus about a card (`aboutCard`: the card may be the one given away), nor when that soft action holds a menu
  button (`unsaved`: the Knaves' move with a pending Nab carries a `WrapAction`, which a recorded move can't be read back with, so
  the negotiation broke the game on load; found by `ReplayCheck <games> ldkd` on 2026-10-18), sub-menus with Cancel, or
  Hobson's choices. It depends only on the game state, so bots, move checks and replays agree (an earlier try that tracked
  soft choices in a `Game` field broke them); old games replay the same, as it only adds choices. `ReplayCheck <games> ldtc`
  plays Lilypad with the Council. Nor in the payment for Riverfolk services (`paying`: `PayForServicesAction` is soft and its
  Ask is one hidden button the runner takes by itself; with Negotiations beside it the menu showed only Negotiations and the
  purchase never went on, 2026-11-04, buying Mercenaries; a card bought with it was already left out by `aboutCard`;
  no game could get past that menu, so it needs no option). `ReplayCheck <games> ldrf` plays Lilypad with the Riverfolk and
  fails if a payment menu offers Negotiations. Those menus head it with the Lilypad faction's name, as the button already says
  Negotiations ("Négociations" showed twice). The Council's "Convene Woodfolk" is in the Council's colour.
- Frog suit text (clearing names in menus and the log, and the two-suit gradients, `Frog` and `FoxFrog` ... in
  `root/styles.scala`) is the Homeland Lilypad Diaspora's yellow-green `#b7b13c` (owner, 2026-10-17, after trying the frog
  decree icons' `#7b9f3c`), and so are the playtest frog factions (`TD`, `LDvB` to `LDvD`, once teal `#3c7174`) and the frog
  part of the map's clearing name tints (`feature/text/frog`, `fox-frog`, `rabbit-frog`, `mouse-frog`,
  `fox-rabbit-mouse-frog`), so a frog clearing's name now looks like its `-hl` highlight. The old teal images were
  recoloured to it too (owner, 2026-10-17): the frog suit icon beside clearing names (`feature/clearing-suit-frog`), the
  frog card, deck and pile icons (`icon/card/*frog*`), the frog craft icons (`icon/craft/*frog*`), and the playtest frog
  faction's action icons, glyph, enclave tokens and titles (`td-*`, `ld-title`), by shifting the teal hue band onto
  `#b7b13c`. A clearing's name tint is named by its suits in Fox, Rabbit, Mouse, Frog order; every mix up to the four has one,
  three-suit ones with Frog since 2026-11-01 (Air of Conquest's Pass, Mouse with Foxburrow and a Peaceful enclave, stopped the map),
  and a mix with no image draws the plain name instead (`stk` in `drawMap`). The playtest frog cards (`faction/invasive/card/`, not `hl-*`), warriors (`td-frog`, `td-frog-x5`), boards and
  character art stay teal (owner's choice). The frog
  decree and relic icons stay `#7b9f3c`, the green of the Homeland frog cards (owner's choice). The solid `frog` tint is saved lossy (a one-colour lossless WebP is a few dozen bytes, the kind iPhones
  failed on).
- Lilypad Diaspora crafts by clearing (asked for on 2026-10-13): when more than one set of its enclaves could
  pay for a card, it picks the clearings (`InvasiveEEECraftSelectAction`), and the enclaves used stay used for the turn
  (`craftedIn` in `InvasiveEEEPlayer`) until removed (`ForcedRemoveTargetEffectAction`), so losing an unused enclave
  doesn't use up the craft of a used one, and flipping a used enclave doesn't free it. New games get the hidden default
  option `FrogsCraftByClearing` (`root/meta.scala`); older games craft by suit as before. A running game can be switched
  the same way as above, with `FrogsCraftByClearingAction(X)` (sets `game.frogsCraftByClearing`). The menu's picks and
  undos are `InvasiveEEECraftPickAction`, a `HalfExplode` that expands straight to the crafts it can still lead to (only the
  recorded one when validating a move): walking the menu tried every order of picks and undos, and bots and move checks ran
  out of memory with many enclaves (found 2026-10-16).
- Governors (17.2.3) stop Lilypad Diaspora's enclave flips at an enemy Council's Governing assemblies, as they already stopped
  placing (`canPlace`): Provoke, Reconcile, Fears Come to Pass, Negotiations and the Militias Frog card leave those clearings out
  (`flippable` in `root/faction-invasive-eee.scala`; reported on 2026-10-17, who could Provoke at Delta and Bayou).
  New games get the hidden default option `GovernorsStopEnclaveFlips`; older games keep flipping there so their replays don't
  change, and a running game can be switched over like the fixes above, with `GovernorsStopEnclaveFlipsAction(X)`. Provoke's log
  now says "flipped Peaceful Enclave to Militant Enclave".
- Governors don't stop the Keepers' Delve: delving moves a relic from the forest to the clearing and places nothing (owner,
  2026-10-21, withdrawing the rule asked for earlier that day; battling never needed an Entreat either). The hidden option
  `GovernorsStopDelve` (and `GovernorsStopDelveAction(X)`, used for Wind against Upheaval) that blocked the relics at an enemy
  Council's Governing assembly is no longer given to new games; in the games that have it the relics can be delved again, and
  the Delve still offers its Entreat choice so their recorded moves load (`RetinueDelveAction` in `root/faction-expedition.scala`).
  `ReplayCheck <games> ki` plays the Keepers with the Council.
- Lilypad Diaspora's Birdsong "Rally or Reconcile" is skipped when neither would do anything: no Militant enclave it may
  flip, and none it could place a warrior at (asked for on 2026-10-21); the Birdsong extras (Entreat and the rest)
  are still offered then, with "Done". New games get the hidden default option `SkipIdleRallyReconcile`; older games keep
  asking so their replays don't change.
- Lilypad Diaspora's Reconcile flips its Militant enclaves one at a time: each pick is its own move, the clearing's ruler draws
  its card, and then the Diaspora picks the next one or "Done" (`InvasiveEEEReconcileOneAction` and `InvasiveEEEReconcileNextAction`
  in `root/faction-invasive-eee.scala`; 2026-11-05: every enclave was picked at once, before any card was seen).
  New games get the hidden default option `ReconcileOneAtATime`; older games keep picking them all at once so their replays don't change.
- Lilypad Diaspora's Fears Come to Pass places its warriors once the warriors the battle or removal took are back in the supply, and
  with too few for every flipped clearing the Diaspora picks which get one (`InvasiveEEEFearsPlaceAction` in
  `root/faction-invasive-eee.scala`). The removed warriors waited off the map until the removal's cleanup, after the fears, so in
  Movement as Betrayal (2026-11-08) the Eyrie's battle at Effigy flipped Effigy and Lower Jaw but only Effigy, listed first, got a frog.
  New games get the hidden default option `FearsAfterRemoval`; older games keep the old way, and a running game can be switched over
  with `FearsAfterRemovalAction(X)`.
- When the Knaves' Nab battle sets off Lilypad Diaspora's Fears Come to Pass, the Knaves (the active player) pick whether the Fears
  or the Acting Captain's move after the Nab resolves first, as they have the same timing (Root rules channel, 2026-11-20): moving first,
  the Fears flip the Peaceful enclaves where the Knaves are after the move. The Fears wait in `nabFears` (`InvasiveEEEPlayer`) for the
  battle's end, where `KnavesNabAfterAction` asks (`KnavesNabFearsFirstAction`, `KnavesNabMoveFirstAction` in `root/faction-knaves.scala`),
  only when the Captain can move and the Diaspora has a Peaceful enclave; a Nab move put first sets them off when it is done or skipped.
  The Fears always came first, during the battle's removal. New games get the hidden `NabFearsOrder`, in `RulesVersion4`; a running game
  can be switched over with `NabFearsOrderAction(X)`. `ReplayCheck <games> ldkd` takes Nab half the times it is offered and picks the order at random.
- The Eyrie's Charismatic leader recruiting with one warrior left in its supply places it, then falls into Turmoil, as the card
  wasn't fully done (Law of Root 7.7 and 7.8.3; the Leder FAQ: "you must place as many as possible"; reported 2026-11-25): it went
  into Turmoil placing none, as the Recruit needed two warriors (`AviaryMainDecreeAction` and `AviaryRecruitAction` in
  `root/faction-aviary.scala`, Eyrie's End's in `root/faction-eyries-end.scala`). New games get the hidden `CharismaticPlacesWhatItCan`,
  in `RulesVersion5`; a running game can be switched over with `CharismaticPlacesWhatItCanAction(X)`.
- The Twilight Council's Convene Woodfolk (17.6.1) offers "Return all to hand" beside the revealed cards: every card left goes back
  to hand at once and none of them acts, ending the step (`CouncilConveneAllAction` in `root/faction-council.scala`; 2026-11-22, asked
  for in Right of Betrayal). It only adds a choice, so no option; the bots never take it.
- An Entreat (17.2.4) asks the Twilight Council to gain a Loyalist or place some in the clearing only when it has Loyalists it could
  place there; otherwise it gains one without being asked, or nothing happens when it can't (`CouncilEntreatAction` in
  `root/faction-council.scala`; 2026-10-29: the Council was asked only to "place 0"). New games get the hidden default option
  `EntreatGainUnasked`; older games keep asking so their replays don't change.
- The Twilight Council may clear a Mountain map path in Evening, right after Convene Woodfolk, when it didn't in Daylight
  (`EveningNAction(30, f : Council)` and `Council.clearPathWanted` in `root/faction-council.scala`): it reveals its cards in
  Birdsong and gets them back only in Evening, so its Daylight hand was empty and the path never came up (Discord,
  2026-11-04). New games get the hidden default option `CouncilEveningClearPath`; older games keep their Evening so their replays
  don't change, and a running game can be switched over with `CouncilEveningClearPathAction(X)`. Taken out again on 2026-11-25
  (Discord root-feedback: clearing a path is Daylight only): `RulesVersion8` is `RulesVersion7` without it, so new games don't offer it;
  the games that have it keep it, and `CouncilNoEveningClearPathAction(X)` switches one off. `ReplayCheck <games> mountain`
  plays the Mountain map with the Council.
- Governors (17.2.3) stop Lilypad Diaspora's enclaves and the Corvids' plots at an enemy Council's Governing assemblies from
  crafting until the Council is entreated (`Council.craftingIn` in `root/faction-council.scala`, used by `craftEnclaves` and
  `MischiefPlayer.craft`; the other factions already left those clearings out). The Diaspora crafted with its Bayou enclave in
  Season in Control on 2026-10-30. New games get the hidden default option `GovernorsStopCrafting`; older games keep crafting there
  so their replays don't change, and a running game can be switched over with `GovernorsStopCraftingAction(X)`.
- The Riverfolk Company crafts with the icons its placed trade posts uncover on its board (Law of Root 8.2), not with pieces in a
  clearing, so Governors don't stop it: a trade post at an enemy Council's Governing assembly still crafts, with no Entreat (`craft` in
  `TraderPlayer`, `root/faction-trader.scala`). Before, it was left out, and in Destiny and Right (2026-11-07) the Riverfolk had to entreat
  at Haven to craft, closing the assembly and giving the Council a Loyalist. New games get the hidden default option
  `RiverfolkCraftUngoverned`; older games keep the old way, and a running game can be switched over with `RiverfolkCraftUngovernedAction(X)`.
- Governors (17.2.3) keep a correct exposure of a Corvid plot at an enemy Council's Governing assembly from removing it: the exposer may
  still show a card and guess, a wrong guess gives the card to the Corvids, and a right one leaves the plot face down, scores nothing and
  returns the card, and the exposer can't guess there again that turn unless the assembly stops governing (entreated) (`ExposeAction` in
  `root/faction-mischief.scala`, `game.governedGuesses`). The exposure removed the plot and scored (2026-11-10,
  Destiny and Right; the owner picked guessing with no removal over not offering it). New games get the hidden default option
  `GovernorsStopExposure`; older games keep the old way, and a running game can be switched over with `GovernorsStopExposureAction(X)`.
  `ReplayCheck <games> cctc` plays the Corvids with the Council, exposing whenever it can, and redoes each exposure on a copy with a
  Governing assembly there.
- The Twilight Council's Banish is offered only against an enemy with warriors it could move in the clearing (not the Warlord),
  or a Lilypad Diaspora Peaceful enclave there, as battling one sets off Fears Come to Pass (`banishable` in
  `root/faction-council.scala`; a lone Underground Duchy tunnel could be banished on 2026-10-30, and the frogs were pointed out).
  New games get the hidden default option `BanishNeedsWarriors`; older games keep offering it so their recorded moves load.
  While banishing, the defenseless extra Hit isn't logged ("dealt an extra Hit to defenseless"), as a Banish can't hit buildings or tokens.
  A banished defender ignores the first hit first (Stubborn, Armored, Devout Knights, Badger Bodyguards, Dazzle;
  `BattleExpansion.ignoresFirstHit` in `root/battle.scala`), so one warrior fewer moves (the Season for Revolution, 2026-11-04:
  two Stubborn Rats were banished by 2 hits). New games get the hidden default option `BanishAfterIgnoredHits`; older games keep the old
  way, and a running game can be switched over with `BanishAfterIgnoredHitsAction(X)`.
  A Banish moves the Knaves' Captains only once no other Knave warrior there is left to move (`Rearguard`, as hits reach a Captain
  only then; 2026-11-18, Control as Struggle: the Captain was banished from Pit and the Skunk stayed). New games get the hidden
  `BanishCaptainsLast`, the first fix of `RulesVersion2`; a running game can be switched over with `BanishCaptainsLastAction(X)`.
  `ReplayCheck <games> tckd` plays the Council with the Knaves.
- Outrage with no card of the clearing's suit to give shows the hand to the Woodland Alliance in its action pane, and the
  game waits for its "Ok" (`PeekCardsAsk` and `PeekCardsSeenAction` in `root/cards.scala`; the playtest Pacifism the same).
  It was only a notification, and the game went on (the Alliance couldn't see the Lilypad Diaspora's hand on 2026-10-17). New games
  get the hidden default option `OutragePeekNeedsOk`; older games keep the notification so their replays don't change, and a running game can be
  switched over like the fixes above, with `OutragePeekNeedsOkAction(X)` (done for Ground and Might on 2026-10-17).
  The owner asked for the notification back on 2026-10-31, as it held up the game: new games no longer get `OutragePeekNeedsOk`
  (still hidden, so the games that have it keep waiting; `InsurgentExpansion.peekWaits`), and a running game can be switched
  back with `OutragePeekNotifiesAction(X)`.
  In every game, the words "looked at" in the log line of that look ("Woodland Alliance looked at ... cards, no ... cards") are tappable
  and show the cards seen again to the faction that saw them (everyone once the game is over; others get "Only ... saw them"), so
  the Alliance's player can find them later without the Notifications list (`PeekedHandView` in `root/cards.scala`, shown by
  `onClick` in `root/ui.scala`; 2026-11-09). Log text only, so no game records change.
- Root remembers in each browser how many notifications (cards drawn, hands seen) it has shown in each online game
  (`<settingsKey>.notifications-seen.<lobby>`, `seenBefore` and `saveSeen` in `root/ui.scala`), saved at the first tap after
  they show, so opening a game shows only those that came since; before 2026-10-31 every notification of the game popped up
  each time a game was opened (taken for a pause in Season in Control). The "Notifications" button shows them all.
- Mice-in-a-Bush counts as an ambush card, so the attacker is offered a counter-ambush against it before its hit
  (`askCounterAmbush` in `root/battle.scala`, the same menu as against an ambush card, with 1 hit instead of 2, and no other ambush follows it, as it is the defender's ambush); it dealt
  its hit straight away until Ground and Might on 2026-10-18 (the Root rules channel confirmed it can be countered).
  New games get the hidden default option `CounterMiceInABush`; older games keep the old way so their replays don't change,
  and a running game can be switched over like the fixes above, with `CounterMiceInABushAction(X)`.
  `ReplayCheck <games> base squires` plays with the Squires and Disciples deck.
- `craftableWith` in `root/game.scala` matches the leftover costs to assets (augmenting paths) instead of trying every
  order of the assets, which took factorial time with many assets that pay only some costs (Lizard gardens, the Lost City).
- Knaves items are the Captains' items, not crafted items: the Vagabond
  can't take them in trade when it aids the Knaves (`AidTradeAction` in
  `root/faction-hero.scala`), the Hundreds can't loot them (Looters in
  `root/faction-horde.scala`), and the Knaves can't aid The Exile
  (`anytime` in `root/hirelings.scala`, `canAidExile` in `root/game.scala`).
- The Lizard Cult's clearing rule flag (`flag-bg-lizards.webp`, drawn under the cloth by `flag` in `root/ui.scala`) was
  recoloured on 2026-10-22 to the lime of its warriors and gardens (`#b6dc6c`), lighter than the olive it had (owner's ask).
- Lizard Cult crafting (house rule, asked for on 2026-10-13): gardens of the Outcast suit craft as
  usual, and every other garden pays only for wild (any suit) cost icons (`WildOnly` in `root/game.scala`, `craft` in
  `root/faction-fanatic.scala`). Law of Root 10.2.1 allows only Outcast gardens. Players took it for a bug (2026-11-25,
  Tournament 1 Table B: Saboteurs offered with no Outcast garden), so new games get the hidden `LizardsOutcastOnly`, in
  `RulesVersion7`: only Outcast gardens craft (`FanaticExpansion.outcastOnly`); older games keep the house rule, and a running game
  can be switched over with `LizardsOutcastOnlyAction(X)` (done for that table).
- Laborers (the Homeland Lilypad Diaspora's Frog cards), Charm Offensive and Cobbler all happen at the start of Evening, so the player
  whose turn it is picks their order (Law of Root 1.1.3): a menu offers Laborers beside the other two, which come back to it with
  Repeat until Laborers is picked (`startOfEveningOrder`, `InvasiveEEELaborersStartAction` in `root/faction-invasive-eee.scala`;
  2026-12-16, Tournament 1 Final: a player wanted to draw with Charm Offensive before crafting with Rabbit Laborers). Laborers always
  came first. New games get the hidden `StartOfEveningOrder`, in `RulesVersion14`; a running game can be switched over with
  `StartOfEveningOrderAction(X)`. The Capitalists deck's paid Cobbler keeps its own menu. `ReplayCheck <games> ld exiles laborers`
  deals Charm Offensive and the three Laborers crafted at the first Evening (hidden `LaborersTestDeal`) and picks the order at random.
- The Knaves' Captains "cannot be replaced" (Law of Root 18.2.5), so the Lizard Cult's Convert and Propaganda Bureau, both
  replacements, never offer one (`KnavesExpansion.replaceable` in `root/faction-knaves.scala`; 2026-12-15, Discord root-feedback: a
  Convert offered the Captain in Beach). New games get the hidden `CaptainsNotReplaced`, in `RulesVersion13`; older games keep offering
  them so their recorded moves load, and a running game can be switched over with `CaptainsNotReplacedAction(X)`. `ReplayCheck <games>
  lckd` plays the Lizards with the Knaves and fails if a Captain is offered.
- Lizard Cult Outcast gardens pay for their clearing's suits, not their printed suit (Homeland Lilypad Diaspora rules,
  posted on 2026-10-15): only frog at a Militant enclave, either at a Peaceful one, any of the Lost City's three,
  and either of a double suited Mousehold, Foxburrow or Rabbittown clearing (`c.asset`, a `OneOf`). New games get the hidden
  default option `LizardsCraftByClearing` (`root/meta.scala`, `FanaticExpansion.craftByClearing`); older games keep the
  printed suit. A running game can be switched over like the Frog fixes above, with `LizardsCraftByClearingAction(X)`
  (sets `game.lizardsCraftByClearing`). The two- and three-suit craft icons missing for landmark clearings
  (`craft-suit-fox-rabbit` ... `-rabbit-mouse-frog`) were composed by `root/tools/craft-suit-icons.py`; `CraftSuit` in
  `root/styles.scala` names them in Fox, Rabbit, Mouse, Frog order.
- Root's "Assign Hits: Auto Assign If No Choice" setting (`AutoAssignHits`, `ask` in `root/ui.scala`), the
  out-of-turn auto assign switch and the `AutoHitsAssignmentMode` game option count the ways to assign hits with
  `HitsVariants.distinct` (`root/game.scala`): how many of each piece of each faction are removed. The hits prompt
  picks figures in order, and the old check counted buildings picked in another order as another choice, so
  losing, say, both a sawmill and a workshop still asked (reported 2026-10-16).
- Those two settings act only on the asked player's own device while the game is open, so an absent player held up every
  battle (2026-10-18). Each player's in-game switches under the action pane while waiting, "Auto Assign Hits in
  Battle (If No Choice)" (`UseAutoAssignHits`) and "Auto Skip Ambush (If None)" (`AutoSkipAmbushIfNone`, `root/meta.scala`),
  are stored with the game (`callbacks.switches`) and shown whatever the Out of Turn Actions setting; any open client takes
  the only choice for that player (`shadowCheck` in `root/ui.scala`). New Adset games also start with
  `AutoHitsAssignmentMode`, as Root's do.
- Root's "Bluff Mode" (asked for on 2026-10-21): under Async in setup, `BluffMode` and `AutoAmbushSkippingMode`
  ("Auto Skip Ambushes", once "Auto Ambush Skipping", same saved name) are one choice (`OneOfGroup`), Bluff Mode the default
  for new games and Adset until 2026-11-17 (now off by default, see below); each has a "?" popup. Auto Skip skips an attacked player (and the attacker's counter-ambush, also
  against Mice-in-a-Bush) holding no ambush they can play (`battle.scala`). Bluff Mode asks every time, and stops the
  "Ambush!: Auto Skip If None" setting and the "Auto Skip Ambush (If None)" switch (`ask` and `shadowCheck` in
  `root/ui.scala`, `switchesFor` hides it), which skipped at once and so showed who held none. Skips that reveal nothing
  stay (empty hand, Scouting Party, Riverfolk's open hand, every ambush card seen). Games with neither option keep the old
  behaviour; UI only, so no records change. Forced Async Mode now turns on Auto Hits Assignment and Auto Skip Ambushes
  (`forcedOn`) instead of waiting for both to be picked.
- Root's "Hits and Ambushes – Offline Players" setup section (2026-11-12) replaced the Async
  section above: toggles `BluffMode` ("Ambush Bluff Mode"; off, an attacked player with no ambush is skipped),
  `AutoHitsAssignmentMode` ("Auto Assign Hits (If No Choice)", a choice again, no longer `settled`), `OffTurnHitsPreset` (the
  "Adjust priorities" order Forced Async had) and `OffTurnFieldHospitals` (only with the Marquise; Adset always), or `LiveGameMode`,
  which `blocked`s them all, so the game decides nothing and each player's own settings apply. Partisans are used off turn when
  nothing is discarded in every game that isn't a Live Game. New games get the hidden `HitsAndAmbushesSetup`, which tells them
  from older ones: `game.offlinePlayers`, `autoSkipAmbush`, `autoAssignHits`, `autoHits`, `offTurnPartisans`, `offTurnFieldHospitals`
  in `root/game.scala`. `AutoAmbushSkippingMode`, `ForcedAsyncMode` and `ForcedAsyncChooseHits` are `retired`: older games keep them
  and play as before. The two Off Turn Actions switches show only where they still change something (`switchesFor` in
  `root/ui.scala`), so in new games the box is gone unless the Out of Turn Actions setting adds shortcuts (in a Live Game the two auto switches never show, as everyone is there to answer; Discord root-feedback, 2026-12-03), and the Interface's
  "Assign Hits" and "Ambush!" fold into one "Hits and Ambushes when Online (Live Games)" section. `ReplayCheck <games> base offline`
  plays bot games with Bluff Mode off and the Field Hospitals plan; `preset` adds the hits preset, but bot games with the preset
  order (like `async`) run out of memory, as they did before the section.
  Auto Assign Hits is on by default and Ambush Bluff Mode off (`defaultsFor`; 2026-11-17), also when a browser's saved setup
  holds none of Auto Assign Hits, Live Game or the hits preset (`Meta.autoHitsOn`, in `completeSaved`): setups saved before the section
  never held Auto Assign Hits, as it was then always on, so it showed off, and held Bluff Mode, then the default.
- Root's Live Game shows the map as JT drew it (asked for on Discord, 2026-11-27, root-feedback "Root live game options"): every
  warrior (`SeparateWarriors`), the faded big warrior for a clearing's ruler (`ShowRule`) and the board's relic tokens (`ClassicRelics`),
  in place of the player's own Warriors, Clearing Rule and Relics settings (`Meta.gameSettings` in `meta.scala`, Root's in
  `root/meta.scala`; Adset and Mirror use Root's). Each player can change them under Interface for that game only: `GameSettings` in
  `hrf.scala` keeps those groups' picks as `<settingsKey>.game-settings.<lobby>`, and `editSettings` saves the other groups as the
  player's own, so their other games keep theirs; "Reset All Settings" clears the game's picks too. The Relics setting itself
  (`ContrastRelics`, the default, or `ClassicRelics`, in every game) picks the high-contrast map tokens of 2026-11-24 or the board
  tokens. Display only, so no game records change.
- A setting group can explain itself (`Setting.help`, 2026-12-03): its heading in the settings screen gets a ?, and tapping the heading shows or hides the lines above its choices (`editSettings` in `hrf.scala`). Root's Out of Turn Actions has one, saying which shortcuts it offers (asked on Discord what it does).
- Root pass and play (asked for on 2026-10-17): in a local game with more than one human faction
  (`Callbacks.hotseat` in `hrf.scala`: a memory or localStorage journal), each time another human faction is asked
  the action pane shows "Pass to <faction>" and a "Show Hand and Choices" button instead of its hand and choices
  (`passTo` and `passedTo` in `root/ui.scala`). Notifications (cards drawn or given) wait for that tap too: `wait`
  shows none, and a tap marks only the revealed faction's as seen. The "Pass and Play" setting (`ShowPassScreen`,
  the default, or `NoPassScreen` in `root/meta.scala`) turns it off. Display only, so no game records change.
- Root hirelings (asked for on 2026-10-17): all 26 cards, the 20 of the Marauder, Riverfolk and Underworld
  packs and Homeland's Sunny Advocates / Bat Messengers, River Roamers / Frog Tinkers and Prosperous / Struggling Farmers,
  are in `root/hirelings.scala` and offered in setup (`Meta.hirelings`). The rules follow the cards and the hireling
  booklet from the TTS mod "Root - Ultimate Collection" (Steam workshop 2516434159; its `Hirelings` entries hold each card,
  face staunch, back demoted, the pieces, the 4/8/12 markers and the control die) and Law of Root appendix H (Root
  Database). Card art is `webp2/root/images/faction/hireling/card/<style>-card.webp` (loaded on demand as `hireling-card:`);
  the Homeland pieces were rendered front-on from the mod's meshes and textures; the markers' top tabs are
  `hireling-tab-4/8/12/back`. New games get the hidden `HirelingsByTheCard` option (older games keep the earlier rules so
  their replays don't change): the Bands stop only the enemies that moved into their clearing that turn
  (`game.movedInto`), the Forest Patrol saves one warrior of each removal, the Spring Uprising has 4 warriors and the Warm
  Sun Prophets start in every ruin. Judgment calls where the cards leave room: the River Roamers lend their lilypads'
  clearing suits as crafting icons for the rest of the turn (`extraCraft`, with a craft menu right away); the Frog
  Tinkers' card is one more crafting icon (a bird for any suit), discarded at the end of the turn; Bat Messengers notice
  the controller's new buildings and tokens in clearings before the next action (`game.batSeen`, like the 4/8/12
  thresholds' check) and offer the warrior then; the Vagabond can't be forced to move by the Warm Sun Prophets, and on a
  Highway Bandits path damages an item; pawns can't be burned or tolled; the Brigand's ruin items are added when setup
  is done if no Vagabond or Hundreds put them; the Struggling Farmers leave the clearings their former controller
  doesn't rule once handed over. The hireling markers still on the score track are drawn on their spaces (`drawScoreTrack`
  in `root/ui.scala`); tapping one, or the "Hirelings" button under the action pane, lists the hirelings in the game with
  their cards and who controls them (`showHirelings`), and a card opens larger. `ReplayCheck <games> base hire:FRP,SAD,...`
  plays bot games with those hirelings (`oldhire` without `HirelingsByTheCard`), checks every action writes and parses
  back, and lists how often each hireling choice was taken.
- The Knaves' Serve activates acclaim in every clearing sharing a suit with the acting clearing, and each acclaim pays for
  the suits the two share (`serveSuits` and `serveAsset` in `root/faction-knaves.scala`). It matched only clearings with
  exactly the same suits, so acclaim at a Lilypad Peaceful enclave (rabbit and frog) or a landmark's second suit was left out
  (the Knaves couldn't craft Coins with their rabbit acclaim in Bayou and Fen on 2026-10-21). Not gated by an option: it only
  adds craft choices, so recorded games replay the same.
- With Tunnels crafted, the Knaves' Acting Captain is one of their crafting pieces (Filch crafts in its clearing), so a move with it
  may go between its clearing and any clearing with their acclaim (`TunnelRoads.crafting` in `root/movement.scala`; Root Discord,
  2026-11-30: "the captain can become a traveling tunnel-portal"); only acclaim counted before. New games get the hidden
  `KnavesCaptainTunnels`, in `RulesVersion11`; a running game can be switched over with `KnavesCaptainTunnelsAction(X)`.
  `ReplayCheck <games> kd exiles kdtunnels` gives the Knaves Tunnels at their first Birdsong (hidden `KnavesTunnelsTestDeal`) and counts the moves.
- A Knaves craft (Filch or Serve, `KnavesCraftAction`) is recorded and spends the action before the card's costs are matched
  to the acclaims, so that pick has no Cancel (`CraftAction(f : Knaves, ...)` in `root/faction-knaves.scala`): the generic one's
  Cancel after a recorded move threw "cancel on non-soft external action", and Wind of Victory stopped loading on 2026-10-30 when
  the Knaves served Bake Sale (two rabbits) with frog, rabbit and rabbit-or-frog acclaim. Only takes away a choice that threw.
- The Knaves' acclaim already activated to craft this turn with Serve is drawn grayed out on the map until the end of the
  Knaves' turn, like the physical token flipped to its other side (`usedAcclaim` in `drawMap`, `root/ui.scala`, from
  `KnavesPlayer.activated`; images `kd-acclaim-used`, `nw-acclaim-used`; Discord root-discussion, 2026-11-26: players took the
  used acclaim for a bug). Display only, so no game records change.
- The Knaves' captain list (player panel and info overlay) says "(retired)" for a captain the Knaves retired, "(removed)" for one
  an enemy removed from the map, and "(retired, removed)" for both (`status` in `KnavesPlayer`, `root/faction-knaves.scala`;
  "removed" is a captain that has been on the map, `placed`, and isn't now). Asked for on Discord on 2026-11-03 (Glory through
  Air: the Harrier, removed by the Keepers, read the same as the Vagrant). Display only, so no game records change.
- The Knaves' Have at Thee! (18.2.6) takes prisoners from every enemy warrior removed in the battle, the co-defender's too: the
  Twilight Council's Bats when the Knaves battle another faction at a Council assembly, or Riverfolk mercenaries (Root rules channel,
  2026-11-11; in Betrayal versus Glory the Woodland Alliance gave both hits to Bats at Peat and the Knaves were offered none, as only
  the defender's warriors were looked at). The Knaves pick which (`KnavesPrisonersAction`, `KnavesTakeCodefPrisonerAction` in
  `root/faction-knaves.scala`). New games get the hidden default option `PrisonersFromCodefenders`; older games keep the old way, and
  a running game can be switched over with `PrisonersFromCodefendersAction(X)`.
- The Knaves' Run Away! (18.2.7) with no Knave warrior in the supply waits for the end of the removal that took the acclaim, when
  the warriors removed with it are back in the supply (or in the Coffin Makers), and then asks where one runs away (`runAways` in
  `KnavesPlayer`, `KnavesRunAwayLaterAction` in `root/faction-knaves.scala`, asked at `ForcedRemoveCleanupAction`; 2026-12-02, Discord
  root-feedback: the Marquise routed two Skunks and the acclaim at Bulrush and no Skunk ran away). New games get the hidden
  `RunAwayAfterRemoval`, in `RulesVersion12`; a running game can be switched over with `RunAwayAfterRemovalAction(X)`.
- In Advanced Setup the Knaves' four Captain cards are dealt when the factions are drawn, and the draft shows them under
  the Knaves (meeple, name and items; `FactionChoice.desc` in `root/setup.scala`, `game.draftCaptains`, asked for on
  2026-10-20); the Knaves then choose 3 of those. New games get the hidden default option `KnavesCaptainsInDraft`; older
  games deal them when the Knaves set up, so their replays don't change.
- A Twilight Council move or battle reveals its card before it happens (`CouncilRevealCardAction`), and the end of the action
  (`CouncilRevealedAction`) revealed or spent the card "in hand" again: when a Ferry move drew another copy of the same card,
  that copy was revealed too (Season against Land, 2026-10-26: two Feather Rufflers for one move), and a battle at an assembly
  would have discarded the hand copy instead. New games get the hidden default option `CouncilRevealOnce` (`acting` in
  `CouncilPlayer`); older games keep the old way, and a running game can be switched over with `CouncilRevealOnceAction(X)`.
- Forced Async Mode assigns every hit by a preset damage order, which players set at the end of their turn ("Adjust
  priorities": which of their kinds of buildings or tokens in one clearing goes first, and the Vagabond's items). The Async
  option "Players Choose Hits" (`ForcedAsyncChooseHits` in `root/meta.scala`, only with Forced Async; asked for in Season in
  Control on 2026-10-28, where the Woodland Alliance wanted to pick between a base and sympathy each time) lets players with a
  real choice pick their hits instead, and drops the end-of-turn order (`game.autoHits` in `root/game.scala`). A running game
  can be switched over with `ForcedAsyncChooseHitsAction(X)` (`root/turn.scala`). `ReplayCheck <games> base choosehits`
  (or `async` for the preset order) plays bot games with it.
- Root's setup screen folds its sections like Northgard's (asked for on 2026-10-28): Setup Type, Async, Map, Clearings,
  Landmarks, Deck, Cards, the AdSet buffs, the faction tweak sections (Marquise, Vagabond, Lizards, Corvids), Mirror Factions and the
  four Hirelings sections start folded, showing only what is picked (`FoldedOption` in `root/meta.scala`, which sets `BaseOption.fold`
  to `root.<group>`). Sections of a single option (Dominance, Riverfolk's Export) don't fold. Display only, so no game records change.
- Root's setup options were cleaned up on 2026-10-31: the Presets are "Site Defaults" and "Official Rules", each with a ?
  (`presetsInfo`, a hook in `meta.scala`; the Official | Hirelings, Sunday Games and Adset's expansion-pool presets are gone). Auto Hits
  Assignment and the card rulings Official Rules picked (Partisans discard birds, Coffin Makers errata, Propaganda Bureau, the two Tunnels
  rulings) are no longer choices (`Meta.settled`); Hostile Takeover and Shared History, which did nothing, and Coffin Makers' "any warrior"
  are no longer offered (`Meta.retired`, dropped from saved setups by `completeSaved`, still read so old games load). Every new game gets
  the hidden new-game options through `mandatoryFor` (`Meta.newGame`): before, a setup screen that started from options saved in the
  browser left out any hidden toggle added since, as toggles aren't added from the defaults. The AdSet setup buffs are always on, and the
  setup always Homelands, in Adset (`MetaAdset.mandatoryFor`, hidden there), and Off by default in the standard setup. The Async heading
  has a ? explaining the section (`groupInfo`, a hook in `meta.scala`, shown by `setupQuestions` in `hrf.scala`). Recorded games keep
  their options, so none of this changes a game already started.
  The site defaults (Site Defaults, and a new setup) are Random Official map, All Random clearings, the Mountain suited landmark choice
  and the Squires and Disciples deck, in Root and Adset (`defaultsFor`; 2026-10-31).
- Root's rules fixes are hidden options (`Meta.fixes`), but a new game records only its rules version (`RulesVersion1` in
  `root/meta.scala`, `Meta.newGame`), which `Game.options` expands to every fix it stands for (`RulesVersion.expand`; `Game.recorded`
  is what the game was made with, what `OptionsAction` and `GameOverAction` hold). Games made before 2026-11-15 recorded each fix and
  load as before. A new fix gets its hidden option (for older games and its `...Action(X)` switch) and goes into a new version
  (`RulesVersion2`, its `fixes` RulesVersion1's and the new one), made `RulesVersion.latest` and added to `RulesVersion.all`; never
  add to an existing version's fixes, as games that recorded it would change. A game's log no longer lists the fixes, the settled rulings
  or the rules version (`Meta.unlisted`, in `OptionsAction`; 2026-11-15: the opening log had about 35 such lines).
- Advanced Setup's insurgent lock (2026-11-04; Destiny and Right drafted four insurgents): the "Insurgent Lock" choice on the
  first setup page, Adset only (`InsurgentLockOn`, the default, or `InsurgentLockOff`; `Meta.adsetOnly` in `root/meta.scala`). With it, the
  last faction drawn, if insurgent, can't be picked until a militant faction (`AdvancedSetup.militant` in `root/setup.scala`: Marquise,
  Eyrie, Duchy, Hundreds, Keepers, and the Lilypad Diaspora, which the draw now counts too) has been, and the draft's heading says so. Games with neither option (started before it) draft as before.
- The Root tournament (asked for on 2026-11-20): "Tournament" on the Root menu (`tournamentMenu` in `hrf.scala`, URL
  `/play/root/tournament`, `Meta.tournament` names the meta its games use; Root's Adset menu has the button too, opening that page,
  2026-11-20) signs players up with their ranking name; the
  16th sign-up starts it, and the server (`good-game/Tournament.scala`, its header has the files and the hand changes,
  `tournament-changes/<name>.txt` in `hrf-games`) makes four Advanced Setup tables of four itself, from the version and
  options a client sent with its sign-up (`Meta.tournamentOptions` in `root/meta-adset.scala`: official factions without the
  Vagabond, no hirelings). Each table's winner, as reported to the rankings, goes to the final; its winner's name is golden
  (`hrf-golden` in `index.html`) on the Tournament and Rankings pages until the next champion. Since 2026-12-16 (pivert, Tournament 1, asked for) the champion's name is gold with a 🏆 in front wherever the site shows player
  names: the Rankings of every game, the Tournament page, My Online Games and every game's player panels (`Champion` in `hrf.scala`,
  asked of the server's `/champion` once a page; `Champion.in` marks the name inside a line of text), and in Discord the role
  "Tournament Champion" (made with the server change `role Tournament Champion | color #f5c542 | top`, `top` putting it right under
  the bot's own highest role so its color shows) goes to each new champion when the final ends and comes off the one before
  (`DiscordServer.crown`). Play Online lists the player's
  tournament game first (`/tournament/mine`). A Discord webhook (`HRF_DISCORD_WEBHOOK`, or the file `discord-webhook`) is told
  of the start, each table's winner and the champion (as each game finishes, a congratulation mentioning the winner, with every player's faction and final score from the game's reported result, `finals` and `win` in `good-game/Tournament.scala`; 2026-11-24), and invited to sign up, with the Tournament page's link, once for each
  tournament as soon as its sign-ups open and a webhook is set (`invite` in `good-game/Tournament.scala`, `tournament/invited.tsv`;
  at the server's start, when the webhook is set, when a final starts or a tournament is cancelled; the `invite` change posts it
  again; asked for on 2026-11-20, as nobody could find the page, which is only on the Root menu), and at 8, 12 and 15 sign-ups. Each table (and the final) gets a Discord thread at its start naming its players, pinged by the Discord linked to
  each one's ranking name (the page asks only the account name since 2026-12-15, Garrett's ask: the Discord comes from an LFG seat, the `discord`
  change or an earlier Tournament page; `/tournament/discord`, `tournament/discord.tsv`, thread
  ids in `tournament/threads.tsv`), in the forum channel of a second webhook (`HRF_DISCORD_FORUM_WEBHOOK` or the file
  `discord-forum-webhook`, set by the `forum <url>` change), else in the announcements' channel; a forum channel gets every post in
  a thread, a text channel in the channel itself (2026-11-20).
  The tournament change `status` posts the running tournament's tables (else the last one's) to the announcements' webhook (the owner's
  "Royal Claim"; asked for on 2026-11-22): each table's round, every player's faction and VP in seat order (`game.ordering`; 2026-11-22), whose turn it is or its winner, and its
  spectator link (`Tournament.status`); a table with no status reported lists its players and whoever its last turn report waits on. The round and scores come from the clients' turn reports, a sixth line (`Meta.status`, Root's
  `statusOf`: "r<round>" then "<seat>:<faction>:<VP>"), kept in `statuses.tsv` (`Turns.setStatus`); a table nobody has opened since
  says "no progress reported yet".
  From Tournament 2 on (owner, 2026-12-13) the tournament is a round robin (`RoundRobin.scala`, the cup's `robin`; Tournament 1 stays
  "classic"): the 16 players are shuffled onto the affine plane of order 4, 5 rounds of 4 tables (ids `1A` to `5D`), so each meets every
  other exactly once, the seats at each table random (owner: not balanced); every game starts at once (the change `format robin rounds`
  before the start plays a round at a time). Each finished table's scores are kept (`scores` events); the standings are win rate, then
  head to head (who finished ahead where the tied met: the winner, else more VP; three or more tied, how many of the others each finished
  ahead of), then total VP (a dominance 30). The top four's seats in the final are picked on the Tournament page, first place first, the
  fourth getting the seat left (`pickSeat`, `/tournament/seat`), before the final's game is made, each finalist pinged in turn in the final's thread, which opens when the round robin ends (Garrett, 2026-12-15; they were pinged in the announcements); the final is a series (owner, 2026-12-13): the four keep playing until one has won two games, 2 to 5 games, `F`, `F2`..., picking their seats again before each game in the same order (owner, 2026-12-13; `nextFinal`, cleared picks when a final game is made) (`isFinal`, `finalWins`, `winsToChampion`; a classic final is one game), all in the final's Discord thread, and `winner F3 <name>` settles a game with no single winner; the changes `standings`, `scores`,
  `finalists` and `seat` and `replace * <name> -> <new>` are the organizer's. Tournament games from then on offer Dawn and Dusk and Might and Right too
  (hidden `TournamentFiveDecks`). `sbt "runMain hrf.gg.RoundRobinCheck"` in `good-game` checks the schedule. Players can also sign up from Discord (2026-12-13, asked for as signing up by reacting, which the interactions-only bot can't see): the change `signup-button <channel> [| text <text>]` has the bot post a "Sign up" button there (`signupButton`, as a webhook's post, Royal Claim's, carries no buttons); a press signs the member up under the ranking name linked to their Discord (`storedId`, as `/mylinks`; with two names it asks which), a second press takes them off the list, the answer private (`discordPress`, through `Lfg.interaction`'s `tourney:` ids); with no linked name it points them to the Tournament page. A "Who's signed up?" button beside it lists everyone signed up so far, privately, and the Sign up and withdraw answers end with that list too (2026-12-13, asked for; the Tournament page already lists them, `signup` rows). It needs the template a page sign-up left, so the first sign-up is on the page.
  `Tournament.start` takes the server's URL argument for the link. The games have the hidden `TournamentDraft` (`root/tournament.scala`):
  the factions are drawn first (the flop), the first seat picks the deck (Capitalists and Anarchists, Exiles and Partisans or Squires and Disciples, in games with the hidden `TournamentCapitalists` every new tournament game gets, 2026-11-21; older ones offered Might and Right in its place), the second the map, on the Mountain the third the one
  landmark for the Tower's clearing (the Tower, a suited landmark or the Birdsong Tower), then the factions are picked as usual; the game starts with no
  map or deck, `game.options` and `game.board` are vars set by the picks, and `root/ui.scala` rebuilds its board view
  (`BoardView`) when the board changes and draws no map until it is picked (`game.mapPending`). `ReplayCheck <games> official
  tournament` plays it.
- Discord turn pings (asked for on 2026-11-20; `good-game/TurnPings.scala`, its header has the rules and files): each online Root game
  (`root`, `root-adset`; `TurnPings.metas`) gets a post (a thread) in the forum channel of the webhook `HRF_DISCORD_TURNS_WEBHOOK` or
  the file `discord-turns-webhook` (set by the tournament change `turns <url>`; the owner's "Command Warren" webhook, forum #root-games)
  when its lobby is written, naming its players and its spectator link, and a seat is @mentioned there 10 seconds after the game starts waiting for
  it, whatever it is asked (owner, 2026-11-24; it was a minute, and 30 seconds for a battle on another's turn, the "defend" reason, as a Table A ambush was answered before the ping came), a new wait, pinged the same way, when the log passed a turn or phase boundary since the last report that waited for it (`TurnPings.boundaries`: Root's turn start and end, Northgard's turns and year phases; owner, 2026-11-24: gg picked a Development card, his turn ended, the creature phase and harvest ran on and the Kobold exchange asked Stag again with no other seat asked in between, counted as the wait already pinged, so no ping came; the Kobold exchanges are their own reason, "kobold"), and reminded 12 hours after its last ping, twice at most (never in a Root Live Game, `LiveGameMode` in its lobby's options, `TurnPings.live`: its players are together; its thread, first turn line and final scores stay; Discord root-feedback, 2026-12-03), whether or not its player has the game open (owner, 2026-11-22: "Always ping
  players even if their tab is open"); a sweep every 10 seconds (`TurnPings.start`, `sweep`) sends them, never within a minute (2 minutes before 2026-11-24) of their last
  ping in that game (it waits), or after the game's end (`over`: its log holds the game over, as Root's and Arcs' do, or a result was reported, `ended`; and the client reports a turn asking nobody once it reaches the end, `GameOver` in `runner.scala`; 2026-12-07, Company of Heroes' Ford at Bridge was reminded twice the day after it ended). Each seat's start is the time on its `turns/state.tsv` row, so restarts lose and repeat
  none; seats waited for since before that (2026-11-21, when the owner found the pings inconsistent: timers lost at restarts, and pings
  within 10 minutes dropped) are pinged only by the `ping waiting` changes, and from their next turn on. The server can't read a game: it takes the factions asked from the clients' turn reports (`/turn`,
  `good-game/Turns.scala`, which calls `TurnPings.report`) and the lobby's "user <faction> <user>" lines. A soft step inside a MultiAsk (a card picked before "Keep") still reports every seat it asks (`turnMulti` in `runner.scala`): one player's pick took the others off the list (2026-11-22). Every open page reports the same turn, and for it a seat's reason only replaces a kept one it doesn't shorten (`Turns.report`): a page open since before a deploy reported "defend/LC" after a newer one's "defend/LC/KD", so the ping named no attacker (2026-11-23). Only seats under a ranking name whose owner gave a Discord user
  ID (or a username the bot found, or one the owner set) and didn't turn pings off ("Discord turn pings" under Rankings, `discordPings` in `rankingsMenu`; `/discord/mine`, `/discord/pings`,
  `tournament/discord-pings.tsv`; on unless turned off since 2026-11-20, asked for) are mentioned, each by their own mention
  (`allowed_mentions` lists only them, never @everyone). Each ping leads with the seat's faction or clan emoji (the one its reason names, else the seat's own in a standard game; 2026-11-22, as some pings had none), as does the first-turn line; a battle, a fight or an Entreat also names the other side with its emoji and name, "you're under attack ⚔️ by X", "your battle ⚔️ against X", "X entreated you" (the sword or axe right after "attack", "battle" or "fight", and the Partisans card right after "Partisans") (the reason's third part, "defend/<seat faction>/<other>", from the asking action's attacker and defender, else the clan whose turn it is or the other clan in the fought territory; 2026-11-22; a Northgard creature as "~<its name>", from the asking action's creature, else `game.creatureFights` or the fought territory, shown as "the **Brown Bear**" with the Discord server's emoji of that name if it has one), and says why the seat is asked, with an emoji in the server's style (asked for on 2026-11-21; `TurnPings.reasonOf`): the
  client adds a third line to its turn report, "<seat>=<reason>", from `Meta.turnReason` (`root/turn-reasons.scala` and
  `nort/turn-reasons.scala`, `TurnReasons`: the action that asked, `game.asker`, set in `internalPerform`, and the choices offered),
  kept in `turns.tsv`'s fourth column (`Turns.reason`): Root's under attack or a battle (the server's sword emoji), a Twilight Council Banish as "you're being banished 💨 by" or "your banish 💨 of" (the tags `banished` and `banish`; 2026-11-24, asked for), a draw from the deck or the Lilypad Diaspora's Pond as "draw from the deck <card> or the Pond <lilypad>" (the tag `pond`, the server's emoji named lilypad or pond, else 🪷; 2026-11-24), the cards kept
  at the start, the hand limit, the faction draft, the tournament picks, Partisans, prisoners, an Entreat,
  Field Hospitals, setup and the faction's own turn (its head); Northgard's fights (the axe), harvest trading and Winter (plain ⚖️
  and ❄️ after the words, so the webhook can post them, not the bot's `ng_trade` and `ng_winter` badges; 2026-11-23), card picks ("pick a card" then the server's Northgard card emoji, `ng_card`, else 🃏; 2026-11-27: the bot's cards badge, an application emoji, sent the ping from the bot, not the Northgard webhook, and the heckler dropped it; the draft, raid and Event icons likewise fall back to Unicode, never the bot's, `nortIcon`), setup, the Adset draft, raids, Events and the clan's own turn (its emblem). A Lilypad Diaspora negotiation is never a reason (2026-11-23, asked for: it is never owed, and the ping reminded the enemy of it): its menus report the seat's turn. The
  reasons say nothing only the seat may know (an ambush question and assigning hits are both "under attack"). `NORT_REASONS=1` in
  `nort.Host` prints them. A game's thread also says who takes the first turn, the first time the game waits on one seat alone
  (`announceFirst`, `turns/firsts.tsv`; mentioning them; only games first reported since 2026-11-21, when
  an Advanced Setup game's drawn first player opened it within the minute and the thread never said whose turn it was). Only the bot can post its own (application) emojis, `hrf_*` and `ng_*`, never a webhook (2026-11-22: pings showed ":hrf_rt_tw:" as text): a post holding one goes out from the bot into its thread, and when the bot can't post there the webhook posts it without them (`Tournament.post`, `Lfg.appEmojiIds`); the bot needs View Channel and Send Messages in Threads in the forum. The tournament change `no-discord` lists the claimed ranking names with no Discord to ping (none given, or a username no member has), most seats first (`Tournament.noDiscord`), and Play Online asks a device holding such a name, once, to add it ("Add my Discord" or "Not now", remembered per name as `hrf.discord-asked.<name>`; `discordRows` in `onlineGame`, `HRF.discordMissing`; 2026-11-22). The tournament change `pings <game> ...` lists what the server knows of those games' pings, each turn report (log index, seats waited for, time) and each ping sent (`TurnPings.history`), to check a missed one. The tournament change `ping waiting` pings every seat the games wait
  for at once (`TurnPings.pingWaiting`). `ping waiting <game> ...` pings only those games (their server ids, the `server` line of their lobbies), and its `.result` says for each
  who was pinged and why anyone wasn't (`TurnPings.pingWaitingIn`; 2026-11-21). A tournament table's game pings in its table's thread (the forum webhook's), with no
  turns webhook needed, every player who gave a user ID unless they turned pings off. A webhook can't ping a username, and the first tournament's players
  gave usernames, so no one was pinged (2026-11-20): with the Discord bot set up (`good-game/DiscordBot.scala`; its token in
  `HRF_DISCORD_BOT_TOKEN` or the file `discord-bot-token`, set by the tournament change `bot <token>`; the server is the
  announcements' webhook's, or `guild <id>`), a username is looked up among the server's members when given (`Tournament.setDiscord`;
  "notfound" if no member has it) and kept with the user ID found (`tournament/discord.tsv`'s third field, `Tournament.discordId`,
  used by the threads and the turn pings); without the bot only user IDs are taken ("nobot"). The owner can set a name's Discord for a player
  who didn't give it with the tournament change `discord <name> -> <username or user ID>` (`-> off` forgets it). The bot needs the Server Members
  Intent and only to be in the server. Keep its token out of this repository.
- Discord LFG games (`good-game/Lfg.scala`, `LfgSetup.scala`; their headers have the rules and files): in the LFG channel `/root` (Root:
  Advanced Setup, pinging the `root` role, `root-lfg` until 2026-11-27, when `ng-lfg` became `northgard` too; `Kind.roles` keeps the old names as fallbacks) and, since 2026-11-21, `/northgard` (pinging `ng-lfg`; its `mode` a standard game, the
  default, whose players pick their clans on Join from a menu only they see (the prototype Eagle too since 2026-12-12, `Lfg.protoClans`, though never drawn by the random picks; the Dark Vaettir reaches the setup panel through the client's catalog, under "Prototype content"), or a random one drawn at the start, and each clan gets its
  seat's team, and the color its player picked in the second menu the clan pick brings up ("Clan and color", `lfg:color`; asked for
  on 2026-11-22), else one of the colors left in seating order, and the command's `central` option sets its central (starting) tile (2026-11-22, `nortStdCommand` in
  `LfgSetup.scala`; Adset drafts it in the game); or Adset, the clan draft; in both, Wilderness and Wastelands as tiles, creatures or both: a standard game's
  `WildernessTiles` ..., Adset's `WildPartsBoth` ... for the expansion drafted or agreed, `AdsetParts` in `nort/adset.scala`, whose absence
  is the whole module; the clans shown with the Discord server's own clan emojis, found by name (`Lfg.serverEmoji`), or for a clan
  it has none of, the bot's application emoji `ng_<clan>` uploaded at the server's start from `webp2/nort/images/clan/emoji/`, `Lfg.syncClanEmojis`) open a setup panel only the host sees, then post the game with Join, Leave, Start and Cancel; the server creates the game when the
  seats fill (or the host starts it), the bot DMs each player their seat link (every player since 2026-11-21, `welcome`;
  only players the site didn't know before) and Get my link gives it again. A player whose Discord is linked to a ranking name (given
  on the Tournament page, set by the `discord` change, or an earlier LFG seat's) plays under it from the start, so the game is in
  their Play Online (`rankingNameOf`, a `name` lobby line and a `seats.tsv` row, as the tournament does; 2026-11-21). The other way round, an LFG seat's player who claims a ranking name gives that name the Discord user ID they joined with, when it has none yet (`Lfg.learnDiscord`, after `/claim-name`; seats claimed before are caught up at the server's start, `learnAll`), so the Rankings page, the tournament and the turn pings of Play Online games know it too (2026-11-22). Since 2026-11-27 also `/pincer` (2 to 4 players, pinging the server's `pincer` role (or `pincer-lfg`); no options, so no setup panel: the post goes up at once) and `/coh` (Company of Heroes, 2 to 8, a 3v3 on a map of three panels or more since 2026-11-27 (`wideMap` in `Lfg.scala`), a 4v4 (or 4v3) on one of four panels or more since 2026-12-04 (`bigMap`; posts of more than six seats offer the second seats on Join, "US Forces II", `US2`; one whose first nobody took plays that first, `Picks.normalize`, and a random pick draws one only once its first is in, `Picks.requires`), pinging the `coh` role (or `coh-lfg`); the command sets the map (`map`: core, skirmish and the core and Large Map Pack 3-panel missions; `large_map`: the Large Map Pack 2-panel ones; `big_map`: its 4-panel and square ones; `printing_map`: the 3rd printing's scenarios; `ffa_map`: the free-for-alls, which set the players to their count; split as a menu lists 25 at most; 2026-11-28), the game length and the rules, the panel the Commanders, the Lost Brigades, the 3rd printing's additions and the map options, `tacticsCommand` and `tacticsPanel` in `LfgSetup.scala`; each map's player counts come with the catalog, `MetaGame.lfgPlayersFor`, so a game whose seats don't fit its map isn't created): their players pick a side on Join as Northgard's pick a clan (`Lfg.Picks`: Pincer's colors, Company of Heroes' factions, each with random picks; the Northgard clans are `nortPicks`, only they pick a color too), and a game whose sides can't play together isn't created (`Picks.check`: with three players or more Allies against Axis, the skirmishes for two; random picks are drawn again until they fit). Each game is an `Lfg.Kind`; its options come from
  the client (`lfgOptions`, `lfgPlayers`, `lfgCatalog` in `meta.scala`, overridden in `root/meta-adset.scala` and `nort/adset.scala`,
  sent by Play Online), kept per meta (`lfg-catalog-<meta>.tsv`, `lfg-template-<meta>.tsv`; Root's keep their first names). The setup panel offers every option the setup screen does that the command doesn't set (asked for on 2026-11-28; `menus` and `pages` in `LfgSetup.scala`): first the sections it always listed, then every other section in the setup screen's order, one of more than 25 options in several menus, three menus a page with Back and Next when there is more than one page; only Northgard's Card edition is left out (always the site's default), and the hirelings' and Turnlings' drafts while no hirelings are picked. Changing the players keeps a one-pick section filled with that count's default (`recount`). The posts and the panel's menus show an emoji wherever they can (asked for on 2026-11-21): each section and pick
  (the Discord server's emoji of that name, else the server's emoji whose name matches the option's label, saved name or a word of
  them or its section, `LfgSetup.serverMatch`, so the server's emojis are used first; else the bot's own `hrf_<slug>`, made from the game's art by `haunt-roll-fail/tools/lfg-emoji.py`
  into `webp2/lfg/emoji/` with `icons.tsv` naming each option's icon and uploaded at the server's start, `Lfg.iconOf`, else a Unicode one,
  `LfgSetup.unicode`; a map or deck takes only a server emoji named for it, `LfgSetup.themed`). The bot's icons follow the server's own
  emojis' style (seen 2026-11-21): Root's factions as their heads, maps as a square of the map, decks as a card tilted in a white border,
  Northgard's options in a gold-ringed round badge with a ribbon naming them, like the server's clans and WILD and WASTE. And the Host, Players, seats and buttons; a changed picture needs a new slug, as an uploaded one is kept. The tournament change `emojis` lists the server's emojis and what each is shown for ("unused" for none). Northgard's
  online games get their posts and turn pings in their own forum (`TurnPings.webhookFor`: `HRF_DISCORD_NORT_TURNS_WEBHOOK` or the file
  `discord-nort-turns-webhook`, set by the tournament change `nort-turns <url>`); with none set they get none. Pincer and Company of Heroes
  (`pincer`, `tactics`) get theirs the same way in their own forums (`pincer-turns <url>`, `tactics-turns <url>`; `TurnPings.slots`;
  2026-11-24), their pings led by a drum or a medal emoji (🎖️, a field radio until 2026-11-27), as their clients give no reasons. The bot makes those webhooks itself,
  with personas, "Drum and Fife" (a drummer boy since 2026-12-02, `drummer-boy.png`, from a poster the owner sent; `rename-webhook Drum and Fife -> Drum and Fife | avatar drummer-boy.png`) and "Field Wireless", since 2026-11-27 "The Major" (asked for, with the US Major's portrait from his unit token, `the-major.png`; `rename-webhook Field Wireless -> The Major | avatar the-major.png`) (avatars in `webp2/lfg/webhooks/`, drawn by
  `haunt-roll-fail/tools/webhook-avatars.py`): the tournament changes `webhooks`, `make-webhook <name> | in <channel> | avatar <file> |
  for <turns channel>` (sets it as that turns channel without anyone copying its URL), `rename-webhook <name> -> <new> [| avatar <file>]` and `test-ping <turns channel> | role <role>` (a "Test ping" thread through that webhook, mentioning the role) (`DiscordServer.scala`;
  the bot needs Manage Webhooks).
- Open tables (2026-12-16, ironhide on Discord: picking every side when starting an online game was counterintuitive): an online
  Company of Heroes game starts with the host picking only their own side (`Meta.openTables`, `tableRandom` in `meta.scala`, overridden in
  `tactics/meta.scala`; the picker's "Sides" row, "Each player picks theirs", the default, or "I pick every side", the old way, and
  "Players", remembered as `<meta>.open-table` and `-players`). The setup screen then lists the seats, each open or a bot, and Start opens a
  table (`openTable` in `hrf.scala`, POST `/table/new`) at `/play/<meta>/online/table/<id>` (`tableMenu`): its link is shared, each joiner
  types a name and taps a side among those still free that can play with the others (GET `/table/<id>[/<key>]`, POST `/table/<id>/join`,
  `/table/<id>/<key>/leave`), and once every seat is taken the server makes the game as an LFG post's (`Lfg.create`, given the client's
  version and options and the site, `good-game/Tables.scala`, events in `tables.tsv`) and every page goes to its seat link. The game
  is made the old way, so no option is needed.
- Company of Heroes' "Random Faction" (2026-12-16, Bad Crow's Corin: an "any faction" random button), first in the faction picker, before
  Random Allies and Random Axis, in local games and open tables (host and joiners, the server's `Random` pick): any of the six factions,
  drawn on the side with fewer picks so the teams stay even (`randomDraw`, `randomNameIn`, hooks in `meta.scala`, overridden in
  `tactics/meta.scala`); the setup screen shows only "Random Faction", and its note naming the sides ("Team game: US + BR against ...")
  is left out while any pick is random. Quick Game no longer draws hidden options (`quickOptions` in `meta.scala`): it gave Ironbotos'
  cheats to any side, the player's too, and could turn on a TutorialOption (Corin, the same day: 4 starting Infantry as the OKW).
- Bots in Discord LFG posts (2026-12-14, asked for: "allow hosts to include bots in setup to help fill out a team", Company of Heroes and
  Northgard; the site's own online setup already let a host set any seat to a bot): `/coh` and `/northgard` posts (standard and Adset) have a
  second row of buttons, Add bot and Remove bot, for the host only (`Kind.bots`, the levels, the first the default; `Kind.botSide`, the
  random pick a new bot plays). Add bot takes an empty seat (a player `bot1`, `bot2`... in the post's events, its level as its name;
  `Post.botSeats`, `people`, `isBot`) and shows the host its menus: its side among those free, its level (Easy, Hard, Robotos for
  Northgard; Easy, Hard, Ironbotos for Company of Heroes), Remove this bot (`botMenu`, `lfg:botside`, `lfg:botlevel`, `lfg:botremove`, the event `botlevel`). A bot taking the last
  seat never starts the game: the host presses Start. The game gets a `bot <seat> <level>` lobby line for each (no seat user, no link,
  no pings) and is played Unranked (`Post.gameOptions`), as the post says.
- The bot's `/card <name> [game] [private]` (2026-11-22, asked for as a "bot to call cards and other art"): posts a Root or Northgard card,
  faction or clan board, quest, landmark, hireling or creature (and since 2026-11-28 Pincer's resource and Maneuver cards, Royal Seals and Player
  Reference, Company of Heroes' units, Commanders, Lost Brigades, Building Boards and Operations cards, and Cyclades' Creatures and their figures,
  gods, buildings and cards, and since 2026-12-05 Arcs' court cards, leaders, lore and Fates, and since 2026-12-06 its action cards, setup cards,
  artifacts, Fated Leader cards, Reach Politics and Features and each Fate's own cards, objectives, laws and edicts, read off the `fate-*.scala`
  sources, and since 2026-12-16 Root's thirteen official factions' Advanced Setup cards, from the Leder Card Library by `root/tools/adset-cards.py`, as "<faction> (Advanced Setup)"; `Lookup.games`) with its picture, the name suggested as it is typed (autocomplete). The list
  is `webp2/lfg/cards.tsv`, made from the games' cards and asset lists by `hrf.LookupIndex` (`haunt-roll-fail/lookup-index.scala`, JVM host
  project): run it again and commit the file after adding or renaming cards. Discord fetches the pictures from `/art/<path>`, which serves
  only the files that list names (`Lookup.artFile`). The bot's commands other than the LFG ones are `BotCommand`s in `BotCommands.all`
  (`good-game/Lookup.scala`), registered with `/root` and `/northgard` and answered by `Lfg.interaction` (use and autocomplete); a new one
  (a translator, a rules helper) is one more entry there. `sbt "runMain hrf.gg.LookupCheck ../haunt-roll-fail"` in `good-game`
  (`LookupCheck.scala`, 2026-12-06, asked for: "make sure /rules and /cards work 100%") runs every `/card` and `/rule` entry through the bot's
  own code: each picture there and served, each suggestion's value under Discord's 100 characters and bringing its entry back, each answer JSON;
  run it after changing either list.
- The bot in other Discord servers (2026-12-16, asked for): `/card`, `/rule`, `/mylinks` and `/newcode` are global commands (`BotCommand.global`,
  `globalRegistration`, sent apart by `Lfg.register` to `/applications/<app>/commands`, also usable in DMs and as a user install), so any server
  the bot is invited to has them; the LFG commands and `/roles` stay registered for the site's own server only. Outside that server (`Lookup.away`,
  from the interaction's `guild_id`, which `Lfg.interaction` adds to the command's data) `/card` and `/rule` leave out what isn't published
  (`Lookup.unpublished`: Pincer; the prototype Eagle Clan too until 2026-12-18). Invite link: `https://discord.com/oauth2/authorize?client_id=<application id>&scope=applications.commands+bot&permissions=0`,
  with Public Bot on in the Developer Portal.
- LFG in other Discord servers (2026-12-16, asked for: `/coh` in Bad Crow Games' server): the change `lfg-server <server ID or name> -> coh [| role <role name>]`
  registers those LFG commands in that server too (`LfgGuests.scala`, `turns/lfg-guests.tsv`; `lfg-server <server> off` takes them away, `lfg-servers`
  lists the bot's servers). A command may have another name there, `lfg-server <server> -> northgard as ngul` (2026-12-19, Garrett: the official
  Northgard server is mostly the video game's players, whom /northgard would confuse): registered as /ngul there and answered as /northgard
  (`Guest.shown`, `named`, `own`; `commandJson`'s `shown`). A post made there pings that server's role (the one named, else the kind's usual names), shows only the bot's own and
  Unicode emojis (`LfgGuests.away` empties `LfgSetup.emojiMap`), and makes its game on the separate site that shows the game (`Sites.forMeta`:
  coh.clean5110.com), so its seat links point there and its post and turn pings go to that site's turns webhook (`tactics-site-turns`); the post
  remembers its server (the `guild` event). Other servers' interactions are answered inside `LfgGuests.current`. The change `bot-profile <server> | nick <name> [| avatar <file>.png]` gives the bot its own nickname and picture in a guest server (Discord's per-server profile; the avatar a picture in `webp2/lfg/webhooks/`; `off` puts back its own): Cobbler is The Major in Bad Crow Games' server (2026-12-16, asked for). The change `bot-account | name <name> [| avatar <picture>]` sets the bot's own name and picture everywhere (Modify Current User; DMs always show it, two name changes an hour), and a picture in `bot-profile` or `bot-account` may also be `current` (the bot's picture as it is) or `icon <server>` (that server's icon), and a server `home` (the site's own): the bot is "5110 Games" with the home server's drop, and Cobbler only as its nickname in the home server (`bot-profile home | nick Cobbler | avatar current` first; 2026-12-16, asked for: Company of Heroes players were sent DMs by "Cobbler").
- The Discord server's roles and channels are managed through the bot by tournament changes (2026-11-24, asked for so a Claude
  session, which can't reach Discord, can do it): `roles`, `role <name> [| color #rrggbb] [| hoist] [| mentionable]`, `rename-role`,
  `give-role <user> -> <role>`, `take-role`, `channels`, `category <name> [| private] [| see <roles>] [| read-only <roles>]`,
  `channel <name> [| in <category>] [| text|voice|forum|announcement|stage] [| topic <text>] [| private] [| see ...] [| read-only ...] [| synced]`,
  `rename-channel`, `move-channel <name> -> <category>|none`, `move-category <category> -> above|below <category>` (2026-12-05), `order <category> -> <channel>, ...`, and `merge-role <role> -> <role>` (everyone holding the first gets the second and loses the first; 2026-11-25, used to merge ng-spectator into root-spectator, renamed spectator) (`good-game/DiscordServer.scala`, its header has the forms). Creating
  changes the one of that name if there is one. On purpose nothing is deleted, nobody kicked or banned, and a role is never given
  server permissions; every request carries the audit log reason "HRF server change". `webhooks`, `make-webhook`, `rename-webhook` and `test-ping` take `| server <name or ID>` to act in another server the bot is in (`serverOf`; 2026-12-16, a bot-made webhook in Bad Crow Games' forum), and so do `channels`, `rename-channel`, `move-channel` and `order` (the same day, renaming and reordering Bad Crow's LFG channel and forum; `order none -> ...` orders the channels in no category), and `make-webhook ... | like <webhook>` with no `in` makes it in that webhook's channel. `commands-access <channel> [| server <s>]` says whether members may use the bot's slash commands there (Use Application Commands for @everyone and each role, Send Messages in Threads, and what the server's Integrations page allows, which a bot can read but never change), and `allow-commands <channel or category> [| role <role>] [| server <s>]` adds Use Application Commands to that one overwrite, leaving the others as they are (2026-12-16, asked for: Bad Crow Games' players couldn't use the bot in its game threads). The bot needs Manage Roles and Manage Channels,
  and its role above the roles it manages.
- Discord's Onboarding, the questions a new member answers on joining (2026-11-27, asked for: one question, every game, Spectator sixth,
  at least one pick, in place of a yes/no question per game): the tournament changes `onboarding` (lists the questions) and
  `onboarding-question <title> | <answer> = <role> [= <emoji> [= <description>]] | ... [| single] [| optional]` (`DiscordServer.scala`; the emoji Unicode, a server emoji's name, `clan:Wolf` or `faction:MC`, the Root cat),
  which puts that question first, several picks and required by default, and drops the questions whose answers give only roles among
  its own (or roles since deleted), and `onboarding-remove <title>` takes a question out; `onboarding-channels <answer> -> <channel or category>, ...` sets the channels an answer adds to the member's list (2026-12-16: with onboarding on, a channel neither default nor added by an answer shows only under Suggested, so the Company of Heroes and Arcs categories, private to their roles and so never default, got none; `onboarding-question` keeps an answer's channels); roles with server permissions or a bot's are refused, as in `SelfRoles`. The bot needs Manage Server and Manage Roles.
- Members give and take the game and ping roles themselves (2026-11-24, asked for): `/roles`, or the "Pick my roles" button under the
  bot's role picker post, opens a menu only they see with their roles ticked (`good-game/SelfRoles.scala`, a `BotCommand`; its button and
  menu go through `Lfg.interaction`). Only the roles the owner lists are offered (`tournament/self-roles.tsv`, set by the tournament changes
  `self-roles`, `self-role <role>, ...`, `self-role-off <role>, ...`; `role-picker <channel> [| text <text>]` posts the button), and only
  while each gives no server permission, isn't a bot's and sits under the bot's role, checked again at every pick, so Manager or any
  moderating role is never handed out. Another server the bot is in has a list of its own (2026-12-16, asked for: a role Bad Crow Games' members give themselves to be
  pinged for `/coh` games): `self-roles`, `self-role`, `self-role-off` and `role-picker` take `| server <ID or name>` (the list in
  `tournament/self-roles-<server ID>.tsv`), `/roles` is registered there once its list has a role (`Lfg.register`, `SelfRoles.guestServers`),
  and its button and `/roles` act on the server they are used in (`SelfRoles.here`, from `LfgGuests.current`); `roles` and `role` take
  `| server` too, to make the role there. My Account offers the site's own server's roles only. A guest server's role of the Roast Me role's name (`troll`; `role troll | server <s>`, then `self-role troll | server <s>`) gives its members the heckler's jabs in the separate site's games, as the My Account opt-in does (`Heckler.guestRoasted`, `roastedIn`; 2026-12-17, asked for, Bad Crow Games). My Account offers the same roles to each name the device holds whose Discord is known ("Discord Roles", `roleRows` in
  `myAccount`, `hrf.scala`; `/discord/roles` and `/discord/role`, `SelfRoles.site` and `siteSet`, the player code proving the name;
  2026-11-26, asked for): tapping one gives or takes it, with the same checks; a name whose Discord isn't a server member is told to join.
- `/mylinks` (2026-11-28, asked for: a tournament player on a new phone couldn't get back into their game): the bot answers, to the one
  who asked only (Discord's ephemeral flag, `Lfg.privately`, as a seat link lets anyone play the seat), with the link of each of their seats in
  games still going, their turn first: the seats under a ranking name whose stored Discord ID is theirs (`Tournament.storedId`,
  `Ranking.seatsOf`: Play Online and tournament games) and the LFG seats they joined (`Lfg.Started`). `good-game/MyLinks.scala`, a `BotCommand`. It and the turn pings' 🔗 button answer Discord at once with "thinking" (only the one who asked sees it) and put the links in that answer once found (`MyLinks.later`, the interaction's webhook), as Discord waits only 3 seconds and the lookups took longer (2026-12-18: "didn't respond in time" in a Root game's thread); the lobby lines are read a lobby at a time, by the Entries key.
- Every turn ping (and the first-turn line) carries a small 🔗 button, an icon with no text (2026-12-16, asked for: "a button on every turn ping for players to tap it and receive their in-game link", as small as possible): a tap gets the tapper, privately, their own seat's link in that game, found by their Discord as `/mylinks` finds them, or, with no seat there, the game's spectator link (`TurnPings.watchLink`; 2026-12-18, asked for) (`TurnPings.linkButton`, custom_id `seatlink:<game>`, `MyLinks.forGame`, through `Lfg.interaction`). Discord takes such buttons only from a webhook the bot made (application-owned, `?with_components=true`), so `Tournament.post` adds them only then (`botOwned`, asked of Discord once per webhook) or when the bot posts itself; a post with buttons through a hand-made webhook goes instead through a bot-made webhook of the same channel the server is set with, which posts in the same threads (`standIn`; 2026-12-17: the old games' and tournament tables' pings, the Roast Me ones too, had no 🔗), and goes without only when there is none. To swap a hand-made turns webhook for a bot-made one without moving running games, `make-webhook <name> | in <channel> | like <old webhook> | for turns | new games` (or the change `turns <url> | new games`): `like` copies the old one's picture (`avatarOf`), a hand-made webhook of the same name is left alone (only the bot's own are renamed), and `new games` moves the running games' threads, with the old webhook's URL, to `<threads>-old.tsv` (`TurnPings.oldThreads`, `oldThread`), so they keep pinging through the old webhook in their threads and only new games use the new one; keep the old webhook until those games end. Tournament tables ping in their table threads through the tables' forum webhook (`forum`), which was made by hand, so their pings had no 🔗 until `make-webhook <name> | for forum` (2026-12-17; no `in`: the current forum webhook's channel) set a bot-made one, keeping the tables' threads (`Tournament.setForum`; the `forum` change starts new threads). `make-webhook ... | for royal-claim` sets the bot-made webhook as Royal Claim (`Tournament.setRoyalClaim`, only the URL, no announcement), and `signup-button` in Royal Claim's channel then posts through it, buttons and all, where the bot itself can't post (`hookChannel`).
- Old turn pings are deleted (2026-12-18, Garrett: the game threads were a scroll of pings with the table talk lost among them): each
  turn ping, reminder and first-turn line is kept in `turns/ping-posts.tsv` (game, user, thread, message, the webhook that posted it or
  none for the bot), and when a new one goes out in the game the earlier ones are deleted, those of seats the game no longer waits for and
  the same seat's; a seat still waited for keeps its ping. When the game ends (final scores, a resignation) the ones left go too. The
  game's post and the final scores stay; each voice's posts (the hecklers' jests, the Herald's reports, the Propaganda War's remarks, kept as `~<voice>`) and the Major's round reports (`~report`) keep only their newest, an older one deleted when a newer one posts, the last staying after the game ends (Garrett, 2026-12-18) (`tidy`, `clearPings`, `Posted` in `good-game/TurnPings.scala`;
  `Tournament.post` returns the message it posted). A webhook deletes its own messages and the bot its own, so no permission is needed;
  pings sent before the deploy aren't known, so they stay, until the tournament change `old-pings` (it lists them per running game's thread, with the old jests, bulletins and reports, by a voice's name, teaser or button) and `old-pings delete` (deletes them, a waited seat's newest ping staying, final scores and table talk kept; `OldPings.scala`; Garrett, the same day). The `bot-profile` and `bot-account` pictures may also be `like <webhook>`, that webhook's own picture (the bot at home, nicknamed Command Warren, kept its own picture).
- The bot posts in the game threads, and the voices speak behind a button (2026-12-18, Garrett: "moving all turn pings over to the bot to
  help keep all threads tidy and promote table talk", every game and every system): once a game's thread is there, every post in it
  (turn pings, reminders, first-turn lines, final scores, the Major's reports) goes out from the bot itself (`Tournament.botPost`, from
  `TurnPings.post`; the webhook only makes the thread and posts when the bot can't: no token, or a thread that refused the bot, which is
  left alone for ten minutes, `botRefused`). A post with a persona, a voice speaking (the hecklers' jabs and jests, the Herald's war
  reports, the Propaganda War's remark), is from the bot one line, "<the voice's picture> A message from **The Court Crow**", with a
  "Tap to see" button: a tap shows whoever tapped, and only them, the voice's picture and name as the embed's author, the words and the
  GIF (`good-game/Voices.scala`, custom_id `said:<id>`, kept in `turns/said.tsv`; a private answer always shows the bot's own name above
  it, as Discord gives no other). A Roast Me turn ping keeps its ping line visible, with the teaser and the button under it, the 🔗
  beside it (`said` in `TurnPings.post`, the jab apart in `Heckler.ping`). Through the webhook (the bot can't post) everything goes whole,
  as before. The voices' pictures are the bot's emojis `hrf_v_<name>` (`voice:<file>` in `icons.tsv`, by `tools/lfg-emoji.py` from
  `webp2/lfg/webhooks/`).
- The Major's emoji library (2026-12-17, Garrett: "go crazy with his emoji library ... especially from Company of Heroes"): about 420
  more of the bot's own emojis, every piece of Company of Heroes art that reads at emoji size: the team markers, the resources, every
  unit's token, every Commander's icon, the Control Point flags, the CP cubes, the Damage Die's faces, the damage types, the Operations
  cards and the Building Boards' symbols (`tools/lfg-emoji.py`, keyed `lib:tactics:<kind>:<name>` in `webp2/lfg/emoji/icons.tsv`, a
  Commander also as `<faction short>:<Its_Name>`; `Lfg.cohEmoji`), uploaded at the server's start or with `lfg-commands`. `/coh` posts show
  each team by its marker (Players lines and the team menu, `teamShown`, `teamEmojiField`), and Company of Heroes turn pings, first-turn
  lines and final scores show the faction's emblem, the Commander's icon and the reason's symbol from the art (`mark`, `sym` in
  `TurnPings.reasonOf`, `factionIcon`): a post holding the bot's emojis goes out from the bot itself (Cobbler at home, The Major in Bad
  Crow Games' server), the webhook posting it with Unicode when the bot can't post in the thread (`Tournament.post`).
- Command Warren's emoji library (2026-12-18, Garrett: "build out its emoji library for every single game, the same way you did for Company
  of Heroes", now that the bot posts every ping): about 880 more of the bot's own emojis from Root's, Arcs', Northgard's and Pincer's art
  (`tools/lfg-emoji.py`, keyed `lib:<meta>:<kind>:<name>` in `webp2/lfg/emoji/icons.tsv`, `Lfg.libEmoji` and `Lfg.lib`): Root's every
  faction's warrior and pieces, the items, suits, cards and craft icons, landmarks, VP markers and the Legends die; Arcs' every figure in every
  color, the dice and their faces, resources, card backs and every leader's and Fate's portrait (by its name, as the pings give it); Northgard's
  every figure in every color (each clan's warchief, units, bodyguards, Militia), the creatures (by title), buildings, tokens and panel icons;
  Pincer's every piece in every color, its icons, Royal Seals, dice faces, Leaders and Lore. The turn pings use them (`reasonOf` in
  `TurnPings.scala`): one emoji a faction, never stacked (Garrett, the same evening: "You're duplicating emojis or overusing"): a Root
  faction's head, a Northgard clan's emblem (no warrior after a Root head; a clan's warchief in its player's color only in games with the Warchiefs module or WarchiefPawns, Garrett: "only when the warchiefs are in play"), a creature by its token, a Marquise (or any faction) whose
  prisoners the Knaves release "your prisoners are being released by <Knaves>", harvest trading, Winter, cards and raids by the game's icons; Arcs'
  pings the color's glyph and the leader's or Fate's portrait, its battles the three dice, its turns the seat's flagship or ship; Pincer's its
  color's colony, its attacks, peace, harvest and prisoners by its own icons and pieces; no ping shows the picture of the voice posting it (the
  Quartermaster, The Major ...; `gameIcon` is no longer used in pings), Cyclades' leading with the seat's color, and the final scores show Arcs' colors by
  their glyphs and Pincer's by their colonies. Discord gives an application 2,000 emojis: the sync deletes the bot's `hrf_` emojis no icon names
  any more when the new ones wouldn't fit, and its answer says how many the bot has.
- The Propaganda War with emojis (2026-12-17, Garrett: "use emojis as much as possible", and the Control Points taken): its bulletins
  show each faction's emblem, each unit's token, the damage and HE symbols, and a "front line" part for Control Points neutralized (in
  the Damage Phase or the Supply Phase) and captured, each with its flag, its resources and the capturer's team marker (`pointLine` in
  `good-game/Casualties.scala`; the clients' jests `neutralized` and `took` and the tokens added to `hit` and `destroyed`, `Jests` in
  `tactics/online.scala`). A bulletin holding the bot's emojis is posted by the bot itself (`Tournament.post`'s `asBot`, its GIF in
  `extra`), under the bot's name, else by the webhook as the Propaganda War without them. Company of Heroes turn pings add the seat's three
  CP cubes to a turn of its own and the three resources to the Supply Phase.
- The Company of Heroes ping library (2026-12-17, Garrett: "Build out the ping library for coh ... The trolls, regular pings, and propaganda updates"): The Major's turn pings say each reason in one of several lines with the bot's emojis (`good-game/MajorLines.scala`, filled by `TurnPings.reasonOf`; its reminders open with one of `MajorLines.reminders`), the Assault Specialist has more lines for every reason, faction and slow turn, more jests for units destroyed and points neutralized, and a "took" jest for a troll member capturing a Control Point (`sergeantJests` in `Heckler.scala`; the heckler's three jests a report are now picked among the events its book has lines for, so a Damage Phase's hits no longer use them up), and the Propaganda War has more openers, lines for each kind of loss, Control Point lines, quiet lines and ruined-Building lines (`ruinLines` in `Casualties.scala`).
- `/newcode [name]` (2026-12-01, asked for after a player wanting a second device had to wait for a `key` change): the bot gives the one who
  asked, privately, a new 24-letter player code for the ranking name whose stored Discord ID is theirs (`Tournament.storedId`, as `/mylinks`),
  and adds its SHA-256 to the name's keys in `names.tsv`, like the `key` change; the name's other devices keep working. One a user every
  10 minutes. `good-game/NewCode.scala`, a `BotCommand`.
- The "Roast Me" role (2026-11-25, asked for: a notification role that makes fun of you while you play): a member with it gets each of their
  turn pings from the game's heckler instead of the turns webhook's plain ping: one message, the ping with a jab on its second line, posted
  by the same webhook in the same thread under the heckler's own name and picture (a webhook post's `username` and `avatar_url`, `persona` in
  `Tournament.post`; `Heckler.ping`; asked for on 2026-11-25: no double pings), the jab fitting the ping's reason: Root's Court Crow (the Corvid character art in a jester's cap, peeking out of a trash can), Northgard's Ratatoskr (the Norse squirrel who
  carries the eagle's insults down Yggdrasil; a painting of a glowing-eyed squirrel on a branch the owner sent, in a gold ring, `heckler-ratatoskr.png`, 2026-11-29, the Squirrel Clan's emblem before), Pincer's Pamphleteer (the Player Reference card's Musketeer, `heckler-pincer.png`; 2026-12-02, it had no picture and wore the turns webhook's drum) and Company of Heroes' Assault Specialist (once the Sergeant Major; the Urban Assault Company commander card's rifleman, `heckler-tactics.png` by `webhook-avatars.py`; 2026-11-27) (`good-game/Heckler.scala`, its
  lines there; the jabs mock the play, never the person). The Court Crow also mocks, in the game's thread, what happens to a
  player with the role on anyone's turn (asked for the same day): a 3-0 roll against them, their own 0-3 (both only when the 3 hits can land: the roller has 3 warriors and the victim 3 pieces there, or is the Vagabond; 2026-12-03, owner), their own 0-3 attacking the Woodland Alliance's warriors, or with none there 2 of its pieces (a base and sympathy; always, but not a lone defenseless base or sympathy, which the defenseless hit makes 1-0; `whiffedwa`, with the crow's dice or its laugh every time), an ambush, a Raze, a Revolt, a
  Lizard Convert or Sanctify, the Eyrie's Turmoil, a Corvid bomb, The Faithful's extra hit against them drawing the card that keeps it, a battle leaving them with nothing where they had 4 pieces or a building (`game.jestBattle`), still 0 VP at the third round, last alone when another reaches 25 VP, the Vagabond turning Hostile, the Knaves taking their warriors prisoner, and their own dominance card (2026-11-25). An attacker's run of 0-0 rolls in its battles in a row (never a single one) gets the crow too, harsher at 2, 3 and 4 or more, with its own lines when the run is all in one turn (`zero2`, `zero2t`, `zero3`, `zero3t`, `zero4`, `game.jestZeros`; GIFs always from 3 on, Emotional Damage or the can at 4; 2026-12-11, asked for after two 0-0 battles in a row in Victory in Struggle). The Root game notes each event with its victim as it plays out, before the
  board changes (`Jests` in `root/jests.scala`, from `internalPerform`; `game.jests`, display only, numbered in order, so every client numbers
  them alike, which `ReplayCheck` checks), the clients send the last 12 with their turn reports (the seventh line, `Meta.jests`), and the
  server takes each number once (`Heckler.jests`, `turns/jests.tsv`; a game's first report only sets where it starts). A Court Crow post carries one of its animated GIFs under the line only when the line gives it a reason, and sparingly (asked for:
  "sometimes the crow just sends a trolling gif, with some context"; owner, 2026-11-25: "you don't need to send GIFs for no reason", then
  "GIFs should be used sparingly ... too frequently and they become annoying from cluttering the thread"): a game lost on 29 VP always gets
  Vegeta, anything else with a GIF of its own one time in four and never within half an hour of the last GIF in that game's thread
  (`Heckler.gifFor`, `lastGif`, a webhook embed): a 3-0 or 0-3 roll the crow's dice (`webp2/lfg/gifs/crow-dice.gif`, made by
  `heckler-art.py`, served by `/art/`), a Lizard Cult conversion an unmasking lizard (`convert.gif`, the owner's Klipy pick), under attack or
  banished a frightened animal from GIPHY, the attacked faction's own animal (a cat for the Marquise, a bearded dragon for the Lizards, creepy crows for the Corvids, bats for the Twilight Council, ...; `Heckler.factionScared`, 2026-12-09, asked for), else any (`Heckler.animalScared`; Northgard's Ratatoskr Vikings fleeing, fighting or screaming, `vikingScared`, and a battered Viking beside Emotional Damage for its harshest, `vikingHurt`; 2026-12-09, asked for: the terrified Rick Moranis, `terrified.gif`, came with every attack and is retired for a while; each pool, the Klipy laughs too, gives none of the last half of its GIFs again, `Heckler.fresh`), an ambush or The Faithful's lucky draw the crow laughing or one of 18
  laughing GIFs from Klipy (the library Discord's GIF picker searches, the first results of its "lol" search, picked by the owner and linked
  from Klipy's servers, `Heckler.klipyLaughs`), the harshest events (a Raze, a Revolt, Turmoil, a bomb, a Sanctify, last place) Emotional
  Damage (a Klipy video made a GIF, `emotional-damage.gif`, `Heckler.harsh`) or the crow popping out of its trash can; a plain turn ping or
  a reminder none. Northgard's Ratatoskr has a library to match (2026-11-26, asked for): more lines for every reason, each clan's own turn lines half the time (`clanTurns`), and the jests of `nort/jests.scala` (`ratJests`: a territory lost, an attack repelled, wiped out, beaten by a creature, both sides wiped out, Unrest, a fallen warchief, a creature appearing or moving in; from the public log only, never hidden fame; `NORT_JESTS=1` in `nort.Host` prints them), its GIFs the shared ones (no crow art), slow turns (`ratSlow`) and, once a game is over, a loss or win by one fame and last place (`ratLostByOne`, `ratWonByOne`, `ratLast`). A turn of a day or more gets the crow once the troll member moves (`Heckler.slow`, from `TurnPings.waiting`; in every game since 2026-12-10, each game's heckler with its own lines, `slowOf`: Arcs, Cyclades, Pincer and Company of Heroes got nothing before), the crow's turn pings use its faction's own lines half the time (`Heckler.factionTurns`), and a loss or a win by one VP gets the crow too (`lostByOne`, `wonByOne`; 2026-11-25). A troll member who loses a Root game on exactly 29 VP gets the crow in its thread with Vegeta in the
  rain (`vegeta-rain.gif`, `Heckler.gameOver`, from `/report-result`). On the Riverfolk's own turns the crow has its own lines (`otterLines`),
  and sometimes Milhouse flirting (`milhouse-flirt.gif`; "otters trying to sell"). The role is called @troll on the server since 2026-11-25 (`roast-role troll`). The tournament change `troll-intro`
  gives every member with the role one first jab at once, in the thread of the game it is about, for the first thing found in their games:
  a game waiting on them (and for how long), last on VP in a Root game, last place in a finished game (`ranking/results.tsv`), a game that
  needed 4 or more turn pings, 8 VP or more behind the leader, or a lost game; nothing found, nothing posted (no welcome, owner's ask;
  `Heckler.intro`, once each, `turns/troll-intros.tsv`). The bot checks the role on each ping. The owner makes it with the server changes
  `role Roast Me` and `self-role Roast Me`; `roast-role <role>` picks another (`off`: none), `roasts` says how it stands. The pictures are
  `webp2/lfg/webhooks/heckler-*.png`, served by `/art/` (`Lookup.artFile` serves that folder), and the crow as a Discord server emoji,
  `webp2/lfg/server-emoji/root_crowjester.png`, and peeking out of a trash can, `root_jestercan.png`, both uploaded to the server by hand; `haunt-roll-fail/tools/heckler-art.py` makes them.
- Final scores (owner, 2026-11-25: "when a game ends, always have Command Warren post the final scores with a congratulation message"): the
  first result a finished game reports (`/report-result`) is posted in its thread by its turns webhook (Command Warren for Root, and the
  Northgard, Pincer and Company of Heroes forums' own): the winners congratulated and mentioned when they can be pinged, then every seat's
  faction and final score, winners first, each led by its faction's or clan's emoji (2026-11-25, asked for) (`TurnPings.finished`), a minute after the result comes in, so the game's last bulletins (the Propaganda War's last Damage Phase, the Herald's, the hecklers') go first and the scores are the thread's last post (`finishedLater`; 2026-12-13, asked for); the tournament change `final-scores <game> ...` posts it again, or for a game that ended before. A tournament table's game is left out, as `Tournament.reported`
  congratulates it.
- Company of Heroes Damage Phase bulletins (2026-12-07, asked for: "whenever a unit dies, send a WW2 GIF to the game channel", then a
  summary of every Damage Phase): each Damage Phase of an online Company of Heroes game is one post in the game's thread (never split;
  condensed to fit Discord's 2000 characters): who fired at whom, the damage each unit took, the units destroyed and Buildings ruined,
  in a newsreel's voice, with one archival WW2 GIF from GIPHY (most from the U.S. National Archives) fitting what happened, the most
  dramatic first: three or more units lost a barrage, a vehicle lost tanks, a plane planes, a squad men landing, a Building ruined a
  town under fire, damage or HE the guns firing, nothing got through the quiet ones (`Casualties.category` and the pools in
  `good-game/Casualties.scala`). A unit destroyed outside a Damage Phase (Overwatch, a failed Assault) gets a bulletin of its own. They
  go through the game's turns webhook (`tactics-turns`, The Major; the owner's choice, no webhook of its own; none set, nothing posted)
  under the name "Propaganda War" (the video game's Wehrmacht Terror Doctrine ability, the owner's pick) and its icon from the Company
  of Heroes wiki (`propaganda-war.png`, by `tools/webhook-avatars.py propaganda` from `tools/sources/propaganda-war.webp`), as the
  hecklers post. The events are the clients' jests (`tactics/online.scala`: `hit`, `destroyed` with the unit's kind, `ruined` and
  `phase`, all noted in `ApplyDamageAction`, spaces written "_"; the last 40 sent, the server keeping 48 a report), which `Heckler.jests`
  takes once each by number, so only the server posts, once, and a reload, replay or undo posts nothing old. Since 2026-12-17 (Garrett: the round updates clogged the thread) each report is The Major's one line, what was hit, lost and taken, with a "Full action report" button that shows the whole report, in The Major's dry voice and with its GIF, only to whoever taps it (custom_id `cohreport:<id>`, `Casualties.show` through `Lfg.interaction`, the reports kept in `turns/reports.tsv`, never condensed, the Supply Phase's Control Points always in the round's report, its GIF on the last piece (2026-12-18, Garrett: a long round's Control Points went to a report of their own, cut mid-emoji, and the GIF never came, as the kept embed was wrapped twice); the answer is deferred and sent in pieces of at most 1900 characters cut at line breaks, as a whole Damage Phase's report, its emojis written out, ran past Discord's 2000 and the tap got "didn't respond in time", 2026-12-18, `Casualties.pieces`; a Control Point's resources arrive glued, "vpmunitions", as the server keeps only letters, digits and :/_-# of a jest, and are read off by name, `resList`), then the Propaganda War's one snarky remark on the round (`remark`, its newsreel lines); a button needs the bot to post or a webhook it made, else the full report is posted as before (`Tournament.post`'s `fallback`). The Allies' and Axis' team markers show only in team games (more than two seats, not a free-for-all; `Casualties.teamGame`; Garrett, the same day: they showed in 1v1 reports).
- The Herald's war reports (2026-12-09, asked for: "space reports of successful raids, powerful intercepts, and unlucky skirmishes", Arcs'
  counterpart of the Propaganda War): each notable battle of an online Arcs game (base game or campaign) gets a news report in its thread,
  posted through the arcs-turns webhook as "The Herald" (the campaign Fate, the owner's pick; `arcs-herald.png`, `webhook-avatars.py herald`):
  a raid taking 2 or more prizes or a court card, 3 or more intercept hits, a fleet of 2 or more ships wiped out, the attacker taking more
  damage than it dealt, 3 or more skirmish dice with no hits, and always a city destroyed (with its outrage) and a world broken (Planet Breaker
  or the Planet-Eater). Star Wars and Star Trek GIFs from GIPHY, newsreel footage only (ships blowing up, troopers occupying, raiders escaping; never a character reacting, as the Agitator comments; owner, 2026-12-09): always for a broken world (the Death Star destroying Alderaan), a city, a
  wiped fleet and an attacker taking more damage; else one time in three (`good-game/Herald.scala`). The clients note the events as jests
  (`WarReports` and `game.heraldBattle` in `arcs/online.scala`, tags `herald`, `razed`, `broke`), so display only; a jest's spaces are now
  `_` (the Agitator's systems were cut at their space). The Agitator never reports what the Herald just did: for a fleet wiped out or a city destroyed that the Herald posted, a troll member gets the Agitator's comment on the report, posted after it (`agitatorOnHerald` in `good-game/Heckler.scala`, from the set `Herald.report` returns; owner, 2026-12-09).
- Announcements can carry pictures (2026-12-03, asked for: the Pincer Leaders and Lore cards): a line `image: <path>` in an
  `announcements/<name>.md` (a picture `/art` serves, so one `webp2/lfg/cards.tsv` lists, e.g. `image: pincer/images/leader/wade.webp`)
  puts it under its message as an embed, in grids of four, eight to a message (`posts` and `embeds` in `good-game/Announce.scala`).
  New cards go in the list through `hrf.LookupIndex` (`lookup-index.scala`; the Leaders and Lore were added then).
- The Company of Heroes leaderboard in Discord (2026-12-16, asked for by Bad Crow Games, "can you get the leaderboard in there as well?"):
  one message, the ladder as the Rankings show it (Elo, the leagues, placement players after), in a thread "Company of Heroes Leaderboard",
  posted once and then edited in place a minute and a half after each ranked game's result (after its final scores) and after a ranking
  change (`good-game/Leaderboard.scala`, its own Elo after `Elo.compute`, from `Ranking.list`; nobody pinged). Each message is edited through the webhook that posted it, so a webhook changed for its forum (as Bad Crow's turns webhook was, 2026-12-16) no longer makes new posts, and any older copy is deleted through its own webhook (2026-12-19, asked for; the board file's fifth field is that webhook's URL, older rows finding it by hash among every slot's webhooks and the `-old.tsv` ones). The bot posts the board itself once its thread is there (2026-12-19, Garrett: "use the emojis in the table ... the tiers and everything"), as only its own posts show its emojis: each size an embed, each line its place, its league's badge (Company of Heroes 3's own tier badges, `webp2/tactics/images/ranking/` by `tactics/tools/league-icons.py` from coh3stats.com; Northgard's leagues), the faction or clan played most, then name, Elo and W-L in a monospaced span so the columns line up (`Leaderboard.rich`; the emojis `lib:tactics:league:Gold_1`, `lib:nort:league:Gold`, `lib:nort:rank:Jarl` in `tools/lfg-emoji.py`); the webhook's copy is deleted, a forum thread's opening edited into a line pointing below (board file mode `intro`, a bot row's fifth field `bot`). Where the bot can't post, the webhook keeps the plain board: each message is a small table like the Rankings page's, a code block with padded columns (rank, player, Elo, league, W-L, win rate; the placement players with Elo, W-L and games), as Discord has no table markup (2026-12-19, asked for: "a mini version of the rankings page"). Two boards: the main site's
  server (the change `tactics-leaderboard <url>`, a forum of its own, else a thread of the `tactics-turns` forum) and the Company of Heroes
  site's, Bad Crow's (`tactics-site-leaderboard <url>`, else a thread of the `tactics-site-turns` forum; no custom emojis there, as the main
  server's don't show in another). The change `leaderboard` posts or edits both now; the message ids are in `turns/leaderboard-<main|site>.tsv`. Since 2026-12-17 (Garrett, to Rudy on Discord: "Each type will get its own tab") each game size is a ladder of its own, rated from its games only, a team by its players' average: 1v1, 2v2, 3v3, 4v4, Free-for-all and Uneven teams (a 2v1, a 4v3), shown together in one message since 2026-12-19 (asked for: "only show the top 3 to 5 anyway"): each size's top 5 under its heading (4 or 3 when they don't fit under Discord's 2,000 characters), a size with no one placed saying how many are placing, the link to the full rankings last; kept as the first size's message, so the other sizes' older messages are deleted (`Leaderboard.combined`, `modes`, `modeOf`; the board file's rows gained the mode, a row without one being the first mode's message), and the site's Rankings show no ladder of every mode together, starting on the first mode with games (`Meta.rankingModesApart`, `apart` in `rankingsMenu`). Northgard has the same leaderboard (2026-12-18, for the official Northgard Discord): one message, standard and Adset games together, its top 5 the same way since 2026-12-19 (asked for), its leagues Rimesteel to Wood, kept only where its own webhooks are set, `nort-leaderboard <url>` and `nort-site-leaderboard <url>`, never in a turns forum (`Leaderboard.nort`, `Ladder`). The prototype Eagle Clan and Dark Vaettir are offered and shown in every server, `/card` too (Garrett, 2026-12-18: "Show it everywhere").
- General Announcements (2026-11-26, asked for): a webhook in the server's #announcements channel (General category, above #welcome), named
  "General Announcements" with a scroll picture, that posts each announcement under the next of four names from Samson's riddle, in turn, each
  with its own picture: Eater to Eat, Sweeter than Honey, Strength became Sweet, Stronger than a Lion (a sun, Judges 5:31; a fist before 2026-11-26) (`good-game/Announce.scala`; pictures
  `webp2/lfg/webhooks/general-announcements.png` and the four, drawn by `haunt-roll-fail/tools/announce-avatars.py`, served by `/art/`). Made
  by the tournament change `make-webhook General Announcements | in announcements | avatar general-announcements.png | for general` (its URL
  in `discord-general-webhook`); the texts are `announcements/<name>.md` in `hrf-games`, posted by the change `announce <name>` (a line of
  `---` starts a new message, longer ones split at blank lines; a message pings only when it says @everyone or @here); `announce-voices` says which name is next. The how-tos for the
  Discord and the site are `announcements/discord-how-to.md` and `site-how-to.md`.
  Northgard Announcements (2026-11-26, asked for): a second desk, the webhook Vedrfolnir in #ng-announcements, always posting under that
  name: the hawk at the top of Yggdrasil that sees all nine worlds (the Wastelands tile), paired with the heckler Ratatoskr, who runs down
  that tree with the eagle's insults (`Announce.nort`, `Announce.Desk`; avatar `webp2/lfg/webhooks/vedrfolnir.png`, the eagle with the glowing eye from the video game's Clan of the Eagle
  painting (its GOG page's `eagle614.jpg`), by `announce-avatars.py <painting>`; a drawing, the Wastelands tile's eagle, the clan's emblem and
  a painting of the eagle on Yggdrasil were turned down). Made by `make-webhook Vedrfolnir | in ng-announcements | avatar vedrfolnir.png | for nort-announcements` (its URL in
  `discord-nort-announce-webhook`); `nort-announce <name>` posts `announcements/<name>.md` through it.
- Game updates go to their game's announcements channel (the owner's standing rule, 2026-11-26): after a deploy that changes something
  players of a game will notice (a feature, a fix, a rules change), post it there, each through its own webhook and name (`Announce.desks`):
  Northgard's in #ng-announcements as Vedrfolnir (`nort-announce <name>`), Root's in #root-announcements through Royal Claim, the
  tournament's webhook, as Informants (`root-announce <name>`), Pincer's in #pincer-announcements as Dispatch Rider (`pincer-announce
  <name>`), Company of Heroes' in #coh-announcements as Signal Corps (`coh-announce <name>`). Write the post as `announcements/<name>.md` in
  `hrf-games` and add the change line to a `tournament-changes/<name>.txt` there, after the deploy is live. Never post a game's update through
  General Announcements (site-wide news only), another game's webhook or a turns webhook; a change to the whole site goes to General.
  Avatars in `webp2/lfg/webhooks/` (`informants.png` from the Informants card, `dispatch-rider-cavalry.png` the Player Reference card's cavalry officer (`webhook-avatars.py`; the Mustang card's medallion before 2026-12-02),
  `signal-corps.png` the Mechanized Company commander card's crewman in his radio headset; `announce-avatars.py`).
- The bot's `/rule <rule> [game] [private]` (2026-11-22, asked for as a bot "to help cite the rules", not to interpret them): Root's
  rules by their Law of Root number (`4.3.2`, `H.1`, a section lists the rules under it) or name, with the rule's text and the link to
  it on the Root Database (`webp2/lfg/rules-root.tsv`, made by `haunt-roll-fail/tools/law-index.py` from the Root Database's copy, kept up
  to date with Leder's; official chapters only); Northgard's rulebooks have no numbers, so its rules are cited by book, page and section
  heading and shown with the page (`webp2/lfg/rules-nort.tsv` and the pages in `webp2/lfg/rulebook/nort/`, made by
  `haunt-roll-fail/tools/nort-rules-index.py` from the rulebook PDFs, kept in the project files, not in this repository; its sections are
  listed by hand in the script). Since 2026-12-06 (asked for: "/rules ... for the 6 visible games") also Arcs (the rulebook and the Blighted
  Reach campaign rulebook), Cyclades and Company of Heroes (its rulebook, cited by its rule numbers, `7.1`, its Faction Guide's Commander FAQs and
  its Mission Booklet's map rules), the same way (`webp2/lfg/rules-<game>.tsv` and `webp2/lfg/rulebook/<game>/`, by
  `haunt-roll-fail/tools/rulebook-index.py`, which names the PDFs: Leder's and Matagot's, and those of the Company of Heroes TTS mod), and Pincer,
  whose rulebook is the designer's unpublished draft, from the site's own `pincer/RULES.md`, a section at a time with its text and a link to it
  (`haunt-roll-fail/tools/rules-md-index.py`; run it after changing that file). `RuleLookup` in `good-game/Lookup.scala` (`Lookup.ruleGames`,
  `ruleBooks`); `/art` serves those pages too. Run the scripts again when the Law of Root changes or a rulebook is added.
- Advanced Setup's default faction pool leaves out the Vagabond, Negabond
  and the fan factions (`defaultFactions` in `root/meta-adset.scala`); the
  "Official | Riverfolk ..." presets add the Vagabond back.
- Root's layout (`layoutsFor` in `root/ui.scala`) mostly picks the "-fulldim" map, which fills the window's height, so
  going full screen used to widen the map and squeeze the player boards, log and cards (2026-10-14). In full
  screen the map is now capped at the height the window had before (`mapMaxHeight`, remembered per screen width as
  `root.windowed-height.<width>`, else 90% of the screen; `FullDimPane`'s `maxHeight` in `panes-again.scala`), so the
  side panes keep their width and the action pane takes the extra height. Other games don't pass `maxHeight`.
- Chancellor's Utopia (fan, `root/faction-utopia.scala`) shows its Corruption track on its player panel (2026-11-20, asked for on
  Discord): the seven spaces cut from its board (`cu-track-<v1|v3>-<n>`, `Utopia.trackBoard`, by `root/tools/utopia-track.py`), each
  space above the corruption with a morality token drawn on it (`-m`); space 1 never has one, so at corruption 1 no space is
  emptied but the first. Display only.
- Face-down relics in the Root forests (the Keepers', and the old Keepers') are drawn on the map from `<style>-<type>-hidden-map`,
  and the flipped ones from `<style>-<type>-<value>-map` (`ok-<type>-map` for the old Keepers; 2026-11-24):
  the token on an opaque disc with more contrast, a gold rim and a dark shadow, 120 px instead of 90, as the half-transparent board
  tokens vanished on the green forest art (2026-11-24, asked for; `root/tools/relic-hidden-map.py`). The panels keep the board tokens. Display only.
- The Twilight Council's Loyalists on its player panel are drawn head down, hanging like bats (`styles.hanging` in
  `root/styles.scala`; 2026-11-17). Display only.
- Tapping a Root faction's status pane opens its overlay (`onFactionStatus` in
  `root/ui.scala`) with its faction board. The boards of the base and
  expansion factions (`boardImage`; `mc-board`,
  `ed-board`, ..., `tc-board-h`, `kd-board-h`, loaded on demand) are the
  board fronts from the Tabletop Simulator mod "Root - Ultimate Collection"
  (Steam workshop 2516434159; its objects are JSON strings inside the
  `EVERYTHING['Standard'][<faction>]` Lua tables). Its Council and Knaves
  boards were replaced on 2026-10-10 by the revised ones a player shared (see above). Mirror factions show their original's board. Marquise,
  Eyrie, Alliance, Vagabond, Riverfolk, Lizards and Corvids have overlays
  like the Homeland ones: board, turn phases (`phases`), pieces, and a
  "More Info" toggle with short rule notes. Panes are tappable before a
  faction is set up too (`factionStatus` and `updateStatus`); a faction
  without state yet shows just its board ("Not set up yet").
- Root's "Card Piles" setting (`CardPilesInPanel`, `CardPilesOnMap` in `root/meta.scala`) defaults to the map (deck, discard, Pond, Lost Souls
  and the available Dominances drawn there). A browser that saved its settings while the side panel was the default kept it, so each
  browser moves a saved side panel to the map once (2026-11-24, owner; `Meta.settingsMoves`, applied by `loadSettings` in `hrf.scala` and
  remembered as `root.moved.card-piles-on-map`), after which the setting is the player's again. A later default change can add an entry there.
- Once play starts, the Root map draws the ruins only when someone can use them (`ruinsHidden` in `root/ui.scala`): the
  Vagabond, the Hundreds, the Brigand hireling, or the Knaves with the Adventurer as a Captain, who draws a card for acclaim
  at a ruin (added 2026-10-31: Air of Conquest showed none). Display only, so no game records change.
- `itemSlots` (`itemGrid` for the usual 2x6 layout) places the item tracker;
  `drawTrackers` draws `tracker/item-track.webp`, on a dark translucent panel so
  its light slots show on the snowy maps, under
  them and `drawItemSlots` draws `game.uncrafted` on them.
- The boxes on the Root map (the item tracker, the score tracker and, with the Card Piles on Map setting, the card piles) never
  hide a piece (2026-11-09: in Movement as Betrayal the items covered the pieces in Effigy): warriors, tokens and pawns are
  placed off them (`overlayRects` in `root/ui.scala`, a cost in the free placement, and pieces kept from an earlier draw under one
  are placed again), the rule flags too (`findFlagSpot`), and the boxes are drawn after the Marquise's Keep but under every other
  piece, so a building in a slot under one still shows. The card piles' taps come after the pieces' (`cardPileTargets`). Display only.
- The Homeland Marsh map is `MarshBoard` in `root/maps.scala` (option
  `MarshMap`, images in `webp2/root/images/marsh/`; the map is the plain board art
  the owner uploaded on 2026-10-06, aligned to the earlier printed-board image and
  105 pixels taller than it (2400x2250, room for the score tracker below the
  Delta and Bayou names), and the flood markers come from the Homeland
  print-and-play PDF). The printed board
  has no clearing names, so the names (Thatch, Sedge, Weir, ...) are made up;
  comments give the Law of Root diagram numbers. The seven forests are named after wetland trees and woods (owner,
  2026-10-17): Alder (north-west), Willow (west), Osier (north), Cypress (centre), Tamarack (east), Mangrove
  (south-west, by the Delta) and Carr (south); only their labels, so saved games are unchanged. The names are drawn on
  the map at the forests' centres, under the pieces (`drawForestNames` in `root/ui.scala`), which are placed off them (`forestNameRects` with the overlays in `drawMap`; relics, Knaves and the Vagabond covered them, 2026-11-29; a named forest's pieces go in a column through its name, `nameSpot` and `column`, as close to it as they fit, above first, and off the clearing names, `clearingNameRects`, as out to the sides they looked to be in the next clearing: the Mountain's Sequoia Knaves beside Pass, the same day; and off the clearings round the forest and the paths between them, taken as straight lines, `offWoods`, 2026-11-30: the Bristlecone relic sat on the Valley - Ridge path; and within 165 pixels of the name, each step past 80 costing, as Autumn's Maple relic and Cheat went to the cliffs at the map's top). The Autumn, Winter, Lake,
  Mountain and Gorge maps got the same that day: their unnamed forests (and the Gorge's, once compass points) are named
  after trees (Maple, Fir, Linden, Cedar, Mesquite, ...), the old names (Witchwood, Deadwood, Mirkwood, Acres Wild,
  Heart of Oak, Liar Wind, Nada Moonshine) stay, and `Board.forestLabel` places a name where `center` picks at random
  or would put it on water. Tidal, Tundra and Gloom got theirs on 2026-10-30: Tupelo, Bayberry, ... on Tidal, Arolla, Silver Fir, ... on Tundra,
  Blackthorn, Hawthorn, ... on Gloom, drawn at the forests' centres.
  Those maps no longer draw their `map-woods` overlay (shown only with a faction that uses forests, like the Vagabond or
  the Knaves): it printed the old names, or the Gorge's compass letters, a second time (seen on 2026-10-17).
  Region ids must be unique across all boards (`Serialize.parseRegion`),
  so the Marsh river fork is Confluence, not Fork (Gorge has a Fork).
  Rules follow Law of Root M.5: with 1-4 players one clearing of each colored pair (`floodPairs`) is
  flooded at random and the paths on its flood marker (`floodPaths`) link its
  neighbours (`game.floodLinked`, used by `game.connected` and `Roads`); with
  5+ players one of each pair is left without a suit (`game.unsuited`) and
  gets Mousehold, Foxburrow or Rabbittown at random. Ruins go in Crossing and
  Confluence plus the two lowest numbered slots not flooded (`ruinsIn`).
- Root's Map section has a "Random Official" choice (`RandomOfficialMap` in `root/meta.scala`, asked for on 2026-10-30): one of Autumn,
  Winter, Lake, Mountain, Gorge and Marsh (`officialMaps`) is drawn when the game is created (the "Random" choice of any map, `RandomMap`,
  is retired since 2026-11-18: a setup a browser saved with it gets Random Official, `Meta.randomOfficial` in `completeSaved`), by the `startOptions` hook in `meta.scala` (Root and Adset override it; `hrf.scala`
  calls it at the setup screen's Start), so the game, its log and every client only ever see the drawn map. Default clearings
  can be picked with it and become No Clusters when the draw isn't Autumn, as on the other maps.
- Tapping a landmark on the Root map (Ferry, Lost City, Tower, Mousehold, Foxburrow, Rabbittown) shows its card large
  over the map (`landmarkCard` and `"view-landmark"` in `root/ui.scala`; asked for on 2026-10-29). The cards are the
  English ones from the Leder Card Library (`landmark-<name>.webp`, see the Squires and Disciples note), resized to 600 px
  wide in `webp2/root/images/card/landmark/` (loaded on demand as `landmark-card:`); there are no French ones.
  Tapping a hireling's piece on the map opens that hireling's card the same way (`"view-hireling-card"`, the overlay the
  Hirelings list opens; 2026-10-29).
- Tapping water on the Root map (a river, the Lake map's lake, a flooded clearing on the Tidal Flats or the Marsh) says what it
  does: what makes pieces move along it, the clearings by it, and only what uses it in that game (Riverfolk, Lilypad Diaspora,
  Riverboats, Boat Builders, Riversteads, the water hirelings, the Ferry); water that is only scenery (the sea on some maps) says so
  (`waterAt`, `"view-water"` in `root/ui.scala`; asked for on 2026-10-30). Where the water is comes from the masks
  `<map>/map-water.webp` (a quarter of the map's size, red for river or lake, blue for scenery), traced by hand in
  `root/tools/water-masks.py`; flooded clearings are tested against their flood images. A tap on a clearing (within `clearingAt`'s reach) never
  shows it, even when no choice is about that clearing (2026-11-27: a river clearing tapped for an action brought up the river's info).
- Tapping the Tundra map's blizzard, or one of the snowflakes marking the spots it may move to, says what it does: it blocks the
  way (path or river) between its two clearings, which aren't adjacent while it is there, and after every round it moves at random
  to one of its six spots, maybe the same (`"view-blizzard"` in `root/ui.scala`; asked for on 2026-10-31).
- Simple Landmarks (the owner's own rules, 2026-11-20) are four toggles in their own setup section, "Simple Landmarks" (`SimpleLandmark`
  in `root/meta.scala`), beside any Landmarks choice: Forge (a crafting piece of its clearing for anyone with pieces there, `forgeCraft` in
  `frogCraft`), Market (once a turn, with pieces there, discard a card to draw one; offered in the phase menus), Birdsong Tower (ruling it
  at the start of Birdsong scores 1, at `BirdsongStartAction`) and Royal Tree (one more building slot, `game.slots`, and on your turn you rule
  it with any piece there, `treeRules` in `rules`), all in `root/simple-landmarks.scala` (its header lists the readings). They are placed at
  setup like the other landmark toggles, where the Landmarks Pack's setup cards put them, after the map's own landmarks. On the Mountain map the Birdsong Tower replaces the Tower: with no landmark in the Tower's clearing (Pass, as with No Landmarks) it starts there, drawn on the Tower's spot; with Map Default landmarks the Tower stays in Pass and the Birdsong Tower goes in another clearing, apart from the landmarks, drawn in inverted colors (`feature/birdsong-tower-inverted`, whenever the Tower is in the game) (owner, 2026-11-29; hidden `BirdsongTowerAtTower`, in `RulesVersion9`, new games; 2026-11-28). Tapping any of the four on the map shows its piece, rule, who can use it now and its setup (`"view-landmark"` in `root/ui.scala`). Their pieces are the
  Landmarks Pack's Legendary Forge, Black Market and Elder Treetop (`feature/simple-forge`, `simple-market`, `royal-tree`, cut from the Leder
  Card Library cards by `root/tools/simple-landmarks-art.py`) and the Tower. They are approved for ranked play (`unapproved` in `root/meta.scala`): the Birdsong Tower since 2026-11-20, the other three since
  2026-11-23 (owner); before, those three made a game fan content. In the tournament draft the Birdsong Tower is one of the third seat's
  choices for the Mountain's Tower clearing (`landmarks` in `root/tournament.scala`; the Tournament page says so). The draft keeps any
  Simple Landmark options when it sets the map's landmarks. `ReplayCheck <games> base simplelm` plays them, `birdsong` the Birdsong
  Tower alone.
- The Homeland landmarks Mousehold, Foxburrow and Rabbittown are landmark
  options on any map (`MouseholdLandmark` etc. in `root/meta.scala`). Each
  adds its suit to its clearing, kept when a Lilypad enclave covers the suit
  (`game.landmarkSuits`). Foxburrow is the `FoxburrowRoads` transport,
  Rabbittown a Daylight action and Mousehold a hook in `battle.scala`; the
  effects are in `MapsExpansion` in `root/maps.scala`.
  Rabbittown can be used for its battle alone when no warriors can be placed (empty supply, no other rabbit clearing,
  or a clearing they can't place in): the card is discarded, nothing is placed, and the battle follows (2026-10-31:
  the Hundreds with no warriors left in Season in Control). Not gated by an option: it only adds a choice.
  Mousehold places only removed warriors that went to the supply, and a Field Hospitals plan the Marquise made at the end of
  its turn asks instead of healing when Mousehold could take the cats for free (the Control versus Power, 2026-11-02: the plan
  put his cat at the Keep and Mousehold then offered it again). New games get the hidden `MouseholdFromSupply`
  (`MouseholdAction` in `root/maps.scala`, `ForcedRemoveProcessAction` in `root/faction-feline.scala`); a running game can be
  switched over with `MouseholdFromSupplyAction(X)`.
- A player buying Riverfolk services in Birdsong may buy up to 1, plus 1 for each Riverfolk trade post in a clearing where they
  have pieces, and what a purchase leaves of that limit is offered again right after it (`BirdsongNAction(22)` repeats while
  `limit` is above 0, `root/faction-trader.scala`): the first purchase used up the whole limit, so the Underground Duchy, at a
  trade post and able to buy 2, bought one card and couldn't buy another (2026-11-03, Ground in Conquest). New games get
  the hidden `BuyServicesAgain`; older games keep the single purchase so their replays don't change.
  The Landmarks choice "Map Default, or on Mountain a random suited landmark" (`MountainSuitedLandmark`;
  2026-10-30) plays Map Default, except that on the Mountain map one of Lost City, Mousehold, Foxburrow and
  Rabbittown is drawn at setup and goes in the Tower's clearing (Pass)
  instead of the Tower, making it two-suited unless it is of the clearing's own suit (`SuitedLandmarkAtTowerAction` in `root/setup.scala`; games
  before the hidden `SuitedLandmarkAnySuit`, in `RulesVersion3`, 2026-11-19, never drew the clearing's own suit). Air of
  Conquest was switched to it after its draft (Foxburrow), lobby and game options both, as an Adset game won't load
  when its `OptionsAction` differs from the lobby's `options` line.
  The Landmarks choice "Map Default, or Birdsong Tower on Mountain" (`MountainBirdsongTower`; owner, 2026-12-01) plays Map Default,
  except that on the Mountain map the Simple Landmarks' Birdsong Tower starts in the Tower's clearing (Pass), on the Tower's spot, instead
  of the Tower (`SetupLandmarksAction` in `root/setup.scala`; a new choice, so older games are unchanged). `ReplayCheck <games> mountain
  mtbirdsong` plays it.
- Root has a French display language: the "Language" setting (`EnglishLanguage`,
  `FrenchLanguage` in `root/meta.scala`, shared by all the Root metas) and a "Root en français"
  entry on the main menu (`rootLanguage` in `hrf.scala`, which only saves that setting). It is
  display only: `hrf.elem.Translation` passes every `Text`, `Header` and image id through the
  meta's `translation` when `html.materialize` draws it, so game state, saved moves and online
  games are the same in both languages, players in one game can each pick theirs, and switching
  mid-game redraws the page in place (`html.retranslate`). The words are in `root/french.scala`
  (whole pieces of text first, then names and terms inside longer ones; anything missing stays
  English), following the official French edition. A word the game uses with another meaning in one place gets a
  context in square brackets in the code, `"to [in order to]"` (Knaves' "flipped Teapot to Revel"): `Translation.text`
  in `elem.scala` shows it without the brackets, and `french.scala` translates it apart from the plain "to"
  (asked for on 2026-10-15). French card art for the base and Exiles and
  Partisans decks and the eight base and Riverfolk/Underworld faction boards are in
  `webp2/root/images/card/deck/fr/` and `faction/fr/` (asset prefix `fr:`), cut by
  `root/tools/french-assets.py` from the TTS mod "Root FR" (Steam workshop 1829904481); the boards
  (and the Hundreds, Keepers and Lilypad Diaspora ones) were replaced on 2026-10-10 by newer scans from a player.
  The same player's Google Drive gave the French Squires and Disciples cards, newer Ambushes (used for every deck)
  and the Homeland Frog cards (`hl-*`, `frog-ambush`, `hl-frog-dominance`) in `card/deck/fr/`, listed in `French.cards`
  with their names; `french-assets.py` no longer makes the Ambushes.
- Phones give a page only so much canvas memory, and once it is used up every new canvas draws nothing, with no error.
  Northgard's map turned each rotated tile into a canvas of its own (948x948, about 3.6 MB each); the PC version's whole map,
  mostly turned tiles as it is mirrored, used it up on a player's phone (2026-11-14): only the unturned tiles showed, and the
  tints and the fog of war (canvases too) were gone, so his own home was black and Snake's home in plain view. Map tiles are now
  `RawImageTurned` (`sprites.scala`), which `RenderableSprite` turns while drawing (`tileImage` in `nort/ui.scala`). Don't make a
  canvas per big image; small ones (the 237 px masks' tints and fog) are fine. So that a failed canvas never shows what the fog
  hides, a fog image that comes out blank (or whose mask isn't loaded) is not used (`fogsFailed`) and its whole tile is covered with
  `tile/fog.webp`, a 16 px image in the fog's colour (`fogSquare`, also over every tile not seen at all; it was a canvas).
  Checked by replaying the game in Chromium with canvases past a pixel budget left blank.
- Drawing an image that failed to load or decode throws on a canvas ("InvalidStateError: The HTMLImageElement provided is
  in the 'broken' state"), which on iPhones stopped Root's map partway (Ground and Might, Marsh map, 2026-10-16), and with
  it the action pane and the menu. The `broken-images` script in `index.html` wraps `drawImage` for every game: a broken
  image is skipped and its name kept in `window.hrfBrokenImages` (the loaders tag cached images with `data-url`, as they are
  shown from `blob:` addresses). Root's `drawMap` (`root/ui.scala`) writes those names, or any error it catches with its
  stack, across the top of the map (`mapNote`), so a player's screenshot shows them; map `hrf-opt.js` line:column positions
  to the sources with that build's `hrf-opt.js.map` (the `source-map` package in `/opt/node-tools` works). It was the Marsh
  map's `marsh/map-woods-2250.webp`, a fully transparent 2400x2250 overlay that iPhones failed to load even after it was
  saved again like the other maps' `map-woods` (lossy with an alpha chunk); as it drew nothing, the Marsh now has no woods
  overlay at all (removed from its assets in `root/meta.scala`, and `drawMap` draws `map-woods` only for maps that have one).
- Bot games can be run headless on the JVM with `root/host.scala` (see
  `host.xsbt` for the source exclusions); it also checks that every action
  serializes and parses back.
- The runner (`runner.scala`) takes an `Ask` with a single choice by itself without showing it. A step that
  must pause the game on one button (Northgard's combat report, `CombatReportAction`) adds `.needOk`; bots skip
  the hidden OK.
- Undo, and loading a game, rebuild it by replaying the recorded actions
  with `performVoid`, which stops at the first `Soft` action in a chain.
  So an action marked `with Soft` must only offer choices (return an `Ask`);
  if it changes the game (places pieces, moves on with `Next`), replays
  skip that and the game breaks (blank map, `... not found among ...` in
  the console). Lilypad Diaspora's `InvasiveEEEMusterAction` had this bug, and so did `MarchAction` (`root/movement.scala`):
  after its last move it went straight on to its forced `then`, so a reload or undo lost the Underground Duchy Brigadier's
  `WorkDoneAction` and the Brigadier could work again that turn. It now offers a forced `then` as the only choice
  (`NoAsk`, recorded), as `WageWarAction` does (found 2026-10-16). `ReplayCheck` ignores the Riverfolk's chosen currency
  (`TraderPlayer.current`, menu state set by soft actions) in its comparisons.
  `root/replay-check.scala` plays bot games and checks that replaying every
  prefix of the recorded actions matches the live game:
  `sbt "runMain root.ReplayCheck <games> [base|ld|tc|kd|ki] [dense]"` with the
  `host.xsbt` setup. `ReplayCheck <games> marsh` or `marsh5` plays the
  Marsh map with 4 or 5 players and the three Homeland landmarks.
- The undo texts ("Stag undid 5 actions", and "Undo 5 actions" in the confirm box) count the player moves that left a line in
  the log and still stand (`loggedMoves` in `runner.scala`, `GameUI.movesIn` in `base.scala`, used by `grey.scala`), not every
  recorded entry undone: those include the automatic steps (`Next`, phase changes, draws), so five crossed-out lines read
  "undid 35 actions" (Discord northgard-feedback, 2026-11-26). Display only, every game.
- Looking at an earlier state in the log (tapping a line) no longer jumps to the latest state when other players' moves come
  in (`ui.overrideGame` checks in `runner.scala`; a spectator, 2026-10-21); "Back", or the player's own turn, does.
- A finished game's "Save Replay As File" (`Quine.save` in `quine.scala`) inlines the whole client and every image of
  the game, about 63 MB for Northgard, too big for Discord (2026-10-23). "Save Small Replay File" under it
  (Northgard and Root, not offline) saves an .html of a few dozen KB (`Quine.saveSmall`): it only sends the browser to
  `/play/<meta>#small-replay=<moves>`, the lobby lines and moves deflated (`CompressionStream`) and base64url encoded.
  `onDocumentLoad` in `hrf.scala` unpacks that (`Quine.openSmall`) into the page's `lobby` and `replay` elements and
  `data-replay`, as a full replay file has them (`HRF.replay` is lazy for it). The part after `#` never reaches the
  server, so it needs no server change, but the replay plays with the site's current code and images.
- Each online game has a Spectator link and one link per player. Spectator
  accounts can read the game but not add moves. A move posted by one gets a
  500 with `empty result set ... "right" = 'append'` in the server log.
- Player and spectator links (`/play/<meta>/<secret>`) are served with an
  empty `<title>` and no `og:title` (`gameIndex` in `GoodGame.scala`), so
  Discord and other chat apps show no "Chronicles" preview card under each
  shared link. The client sets the real title when it loads.
- An online game's page reloads itself when a new client is deployed (2026-11-22: a page open since before a deploy kept sending turn
  reports from the old code, so a ping named no attacker): it asks the server for the client build's fingerprint (`/client-version`,
  a hash of `hrf-opt.js`, `clientVersion` in `GoodGame.scala`) when the game starts, and again before each turn report and each time the
  page comes back into view, and reloads when it has changed, sending no report from the old code (`ClientVersion` in `journal.scala`).
  Nothing is lost, as the moves are on the server; a server-only deploy changes no fingerprint, so it reloads nothing.
- Every game's board zooms and pans the same way (2026-12-08, asked for: pinch on phones, the wheel or a trackpad on computers,
  no buttons): `PanZoom` in `grey.scala` (Northgard's handlers made shared), used by `MapGUI` (`mapControl`, `zoomMin` and `zoomMax`
  in `grey-map.scala`; Northgard, Pincer, Company of Heroes, Cyclades and the rest), by `CanvasPaneX` panes that set `panZoom`
  (Arcs' map), and by Root's map (`mapPanZoom`, `viewZoomBase`, `viewDX`, `viewDY` and `viewTransform` in `root/ui.scala`, folded
  into `mapTransform`, so taps still pick; up to four times, the map kept in view). A tap that dragged or pinched picks nothing.
  The view is kept only in the page, so a reload shows the whole board again. No game but Northgard zooms out past the whole
  board fitting its pane (`zoomMin` 0, the board centred again there), so zooming all the way out resets the view (2026-12-09,
  asked for); Northgard zooms further out (`zoomMin` -990) and keeps its zoom and arrow buttons. Its buttons also turn the board a quarter turn left or right (2026-12-10, asked for; Northgard only): the tiles, tints, fog and arrows turn, the pieces stay upright with their badges beside them (`Scene`'s `turn` in `sprites.scala`, `OrderedLayer(true)` with `addFlat` for board art and `addBeside` for badges; `mapTurn` and `turnMap` in `nort/ui.scala`), remembered per online game in the browser (`<settingsKey>.map-turn.<lobby>`); the middle button puts it back north-up. Display only.
  `startGame` in `hrf.scala` stops two-finger moves and Safari's gestures elsewhere on a game's page, as iOS ignores
  `user-scalable=no` and a pinch zoomed the whole page.
- `good-game` wraps static files in `encodeResponse`, so the 8 MB client is
  sent gzipped (about 2.5 MB).
- In a Northgard game the tab's icon is the player's clan emblem (`clan/<clan>.webp`, the clan picker's; in Adset the clan the seat
  drafted), blinking while it is their turn, as Root does with its faction glyphs (`glyph` in `nort/meta.scala` and
  `nort/adset.scala`; asked for on 2026-11-04).
- The site's icon is a drop (the drawing), not HRF's crow: the
  favicon is a 64x64 PNG data URI in the `icon` link of `index.html`
  (`HRF.defaultGlyph`; games swap in faction glyphs), and `drop.png` is the
  backdrop behind the loading screen, in the crow's old dark red.
