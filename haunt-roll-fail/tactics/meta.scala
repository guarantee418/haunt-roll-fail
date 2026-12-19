package tactics
//
//
//
//
import hrf.colmat._
import hrf.logger._
//
//
//
//

import hrf.meta._
import hrf.elem._

object Meta extends MetaGame { mmm =>
    val gaming = tactics.gaming

    type F = Faction

    def tagF = implicitly

    val name = "tactics"
    val label = "Company of Heroes"

    // the five factions and their second seats ("Wehrmacht II", ...), for 3v3 and 4v4 team games (2026-11-27, 4v4 2026-12-04)
    val factions = Faction.seats

    // The picker in two sides, Allies and Axis, and the second seats ("Wehrmacht II") folded apart under "Doubled Factions",
    // opened by a tap (asked for on 2026-11-28); display only
    override def factionGroup(f : Faction) : |[Elem] = |(f.second.?("Doubled Factions").|(f.axis.?("Axis").|("Allies")).txt)

    override def foldedFactionGroups : $[String] = $("Doubled Factions")

    // Random picks for each side (asked for on 2026-12-10): one of its three factions, not a second seat, drawn among those not
    // already picked and shown as "Random Allies" or "Random Axis" until the game starts; and "Random Faction", any of the six
    // (Bad Crow's Corin, 2026-12-16: an "any faction" button), drawn on the side with fewer picks so the teams stay even (either
    // side when even), shown as "Random Faction", first in the picker
    override def randomFactions = ((Faction.seats.%(_.second.not), "Random Faction") +: $(false, true)./(axis => (Faction.seats.%(f => f.second.not && f.axis == axis), "Random " + axis.?("Axis").|("Allies"))))./ { case (pool, name) =>
        (Div("?".hlb.spn(styles.pickRandom), styles.pickRandomBox) ~ Div(name.hlb), pool)
    }
    def anySide(pool : $[Faction]) = pool.exists(_.axis) && pool.exists(_.axis.not)
    override def randomGroup(pool : $[Faction]) = anySide(pool).?(None).|(|((if (pool.exists(_.axis)) "Axis" else "Allies").txt))
    override def randomNameOf(f : Faction) = "Random " + f.axis.?("Axis").|("Allies")
    override def randomNameIn(f : Faction, pool : $[Faction]) = anySide(pool).?("Random Faction").|(randomNameOf(f))
    override def randomDraw(pool : $[Faction], picked : $[Faction]) = {
        val left = pool.diff(picked)
        val axis = picked.count(_.axis)
        val allies = picked.num - axis
        val even = left.%(f => if (axis < allies) f.axis else if (allies < axis) f.axis.not else true)
        even.some.|(left).shuffle.starting
    }

    // the host picks only their own side, the players joining theirs (2026-12-16, a player on Discord; good-game/Tables.scala)
    override def openTables = true
    override def tableRandom(pool : $[Faction]) = anySide(pool).?("Random").|(pool.exists(_.axis).?("RandomAxis").|("RandomAllies"))

    // eight, a 4v4, since 2026-12-04 (asked for): every side takes a second seat of one of its factions at least
    override val maxPlayers = 8

    val minPlayers = 2

    val options = $[O]() ++ RankingOption.all ++ RulesChoice.all ++ CommandersChoice.all ++ $(ExpansionCommanders) ++ $(LostBrigades) ++ $(BanOneOfFour) ++ $(ThirdPrintingCommanders, ThirdPrintingBrigades, Barricades, BlitzCubes, Planes, TroopTransports) ++ $(RandomMapOption) ++ MapChoice.ordered ++ $(OptionalMapFeatures) ++ Length.all ++ SideOption.all ++ hiddenOptions

    // hidden rules fixes every new game gets, so games made before keep their rules
    override def settingsList = super.settingsList ++ $(ShowOpponentMoves, HideOpponentMoves, ShowAttackLines, HideAttackLines, RectangleFlags, TriangleFlags, InsigniaFlags)
    override def settingsDefaults = super.settingsDefaults ++ $(ShowOpponentMoves, ShowAttackLines, RectangleFlags)

    override def hiddenOptions = $[O](TeamRetreatPoints, BookletMaps, NoEdgeHalfHexes, MultiHexMoves, AssaultDefenses, SecondEditionDie, ArcFromFront, HeavyArcFromFront, SmokeByTheBook, CommandMarkerEachRound, Flak88BothUpgrades, KingTigerThreeAP, ForwardSpawnSlow, PickPassengerExit, PassengerExitInSpawn, PickBuildingRetreat, ThroughUnitsInARow, HeavyTurnThroughUnits, FreeMoveOnLastCP, NoSandbagsWhenAssaulted, OneRetreatPerRound, EdgesBlockSight, OverwatchSmokeBlocks, BuildingEdgesSee, SmokeEdgesSee, TwoDefensesPerCP, ForcedRetreatTowardPoint, MoroRiverSpawnAreas, MirroredSpawnAreas, MoroRiverPointErratum, SideSpawnsInward, TeamPointIncome, TutorialOption) ++ IronbotosOption.all ++ HostOption.all

    // The main menu's "Tutorial" (tutorial.scala): lessons on the First Game Rules as the US Forces, then on the Full Game Rules,
    // each part with a practice game against the Wehrmacht's Easy bot with a tip for every choice
    override def tutorialAbout = Tutorial.about
    override def tutorialLessons = Tutorial.lessons
    override def tutorialGames = Tutorial.games
    override def tutorialLessonGroup(i : Int) = Tutorial.groupOf(i)

    override def mandatoryFor(n : Int, l : $[F]) = $[O](TeamRetreatPoints, BookletMaps, NoEdgeHalfHexes, MultiHexMoves, AssaultDefenses, SecondEditionDie, ArcFromFront, HeavyArcFromFront, SmokeByTheBook, CommandMarkerEachRound, Flak88BothUpgrades, KingTigerThreeAP, ForwardSpawnSlow, PickPassengerExit, PassengerExitInSpawn, PickBuildingRetreat, ThroughUnitsInARow, HeavyTurnThroughUnits, FreeMoveOnLastCP, NoSandbagsWhenAssaulted, OneRetreatPerRound, EdgesBlockSight, OverwatchSmokeBlocks, BuildingEdgesSee, SmokeEdgesSee, TwoDefensesPerCP, ForcedRetreatTowardPoint, MoroRiverSpawnAreas, MirroredSpawnAreas, MoroRiverPointErratum, SideSpawnsInward, TeamPointIncome)

    // new games play the Full Game Rules (2026-11-24); a game with neither choice (made before) plays the First Game Rules
    // (a map that fits the players: six a 3-panel one, seven or eight a 4-panel one, as the Discord setup panel takes the count's default; 2026-12-04)
    override def defaultsFor(n : Int, l : $[F]) = $(FullGameRules, DrawCommanders, (n > 6).?(SixBridgesMap).|((n > 5).?(BetweenTwoRiversWideMap).|(MoroRiverMap)), ShortGame, RankedGame) ++ l./(f => SideOption(f, f.axis))

    // each seat's team on its row of the setup screen, in a game of three or more (free teams, 2026-12-17); only the seats' own
    override def optionsFor(n : Int, l : $[F]) = options.%{ case SideOption(f, _) => l.has(f) ; case _ => true }
    override def optionPages(n : Int, l : $[F]) = $(optionsFor(n, l).%(_.is[SideOption].not))
    override def factionRowMore(f : F, l : $[F], selected : $[O]) = (l.num > 2).$($(SideOption(f, false), SideOption(f, true)))

    // a setup saved in the browser before the rules choice gets the Full Game Rules
    override def completeSaved(n : Int, l : $[F], options : $[O]) : $[O] = {
        val o = options.of[RulesChoice].any.?(options).|(options :+ FullGameRules)
        val p = o.of[CommandersChoice].any.?(o).|(o :+ DrawCommanders)
        val q = p.of[MapChoice].any.?(p).|(p :+ MoroRiverMap)
        q ++ l.%(f => q.of[SideOption].exists(_.faction == f).not)./(f => SideOption(f, f.axis))
    }

    // Discord LFG games (good-game/Lfg.scala, /coh; 2026-11-27): the site's defaults, two to five players, each picking a faction on Join
    override def lfgOptions : $[O] = (mandatoryFor(2, factions.take(2)) ++ completeSaved(2, factions.take(2), defaultsFor(2, factions.take(2)))).distinct
    override def lfgPlayers = $(2, 3, 4, 5, 6, 7, 8)
    // a map's player counts for the Discord setup panel, as validateFactionSeatingOptions checks them: a free-for-all takes one player
    // for each of its Spawn Areas (or the count it names), a skirmish two, a 3v3 a map of three panels or more (2026-11-28), and seven
    // or eight (4v3, 4v4) one of four panels or more (2026-12-04)
    override def lfgPlayersFor(o : O) : $[Int] = o match {
        case c : MapChoice => c.map.players./($(_)).|((c.map.areas.num > 2).?($(c.map.areas.num)).|(lfgPlayers.%(n => n <= 2 || n <= c.maxPlayers)))
        case _ => lfgPlayers
    }

    // Rankings, turn ping reasons and the Assault Specialist's jests (online.scala; 2026-11-27): a ladder of its own, a team one side,
    // its Victory Points the score; the games list shows the map, then each player's faction
    override def ranking = |("tactics")
    override def rankingSides(g : G, winners : $[Any]) = Online.rankSides(g, winners)
    override def rankingSeat(g : G, f : F) = Online.rankSeat(g, f)
    override def rankingFan(g : G) = Online.rankFan(g)
    // The ladder's leagues follow Company of Heroes 3's ranked play (asked for on 2026-12-01; coh3stats.com's wiki, "Ranking Tiers and
    // Leagues", patch 3.0.3): Brass, Bronze, Iron, Silver and Gold, three tiers each, at its Elo thresholds (1000, where ratings start
    // here, is Bronze 2 there too), and Challenger 5 to 1 at 1600+ for the top of the ladder: the game's top 50 (#1, 2-5, 6-10, 11-25,
    // 26-50), here the first five places, as the ladder is small; Placement until the provisional games are played (the game's 10 there)
    override def rankingTiers = {
        def ch(n : Int, note : String) = RankingTier("Challenger " + n, |(1600), note, |("league-challenger-" + n), |("challenger"), |(n))
        def t(league : String, n : Int, min : |[Double], note : String) = RankingTier(league + " " + n, min, note, |("league-" + league.toLowerCase + "-" + n), |(league.toLowerCase))
        $(
            ch(1, "The top of the ladder"), ch(2, "Second place at 1600 or more"), ch(3, "Third place at 1600 or more"), ch(4, "Fourth place at 1600 or more"), ch(5, "Fifth place at 1600 or more"),
            t("Gold", 1, |(1600), "1600 or more, outside the top five"), t("Gold", 2, |(1500), "1500 to 1599"), t("Gold", 3, |(1400), "1400 to 1499"),
            t("Silver", 1, |(1350), "1350 to 1399"), t("Silver", 2, |(1300), "1300 to 1349"), t("Silver", 3, |(1250), "1250 to 1299"),
            t("Iron", 1, |(1200), "1200 to 1249"), t("Iron", 2, |(1150), "1150 to 1199"), t("Iron", 3, |(1100), "1100 to 1149"),
            t("Bronze", 1, |(1050), "1050 to 1099"), t("Bronze", 2, |(1000), "1000 to 1049, where everyone starts"), t("Bronze", 3, |(800), "800 to 999"),
            t("Brass", 1, |(600), "600 to 799"), t("Brass", 2, |(300), "300 to 599"), t("Brass", 3, None, "Under 300"))
    }
    override def rankingTierWord = "League"
    override def rankingUnplaced = |("Placement")
    override def rankingModes = true
    // a rating for each game size (2026-12-17, Garrett: "Each type will get its own tab"), as the Discord leaderboard has one for each
    override def rankingModesApart = true
    override def rankingModeNames = $("1v1", "2v2", "3v3", "4v4", "FFA", "Teams")
    override def rankingTiersNote(provisional : Int, start : Double) = |("The leagues are Company of Heroes 3's: Brass, Bronze, Iron, Silver and Gold, each with three tiers (3 the lowest), at the game's Elo thresholds, and Challenger at 1600 or more for the top of the ladder (the game's top 50; here the first five places, Challenger 1 the first). Everyone starts at " + start.round + ", Bronze 2, and plays " + provisional + " rated games to be placed (the game's 10); until then a rating is provisional, shows a ? and the league says Placement.")
    override def rankingNotTracked = |("A ladder for each faction, rank decay and seasons: each game size (1v1, 2v2, 3v3, 4v4, free-for-all, uneven teams) is a ladder of its own, a team rated by its players' average.")
    override def rankingSetup(g : G) = $("M" -> g.options.of[MapChoice].single./(_.map.name).|(MoroRiver.name))
    // only the game's own map picture is loaded before it starts; every other asset list is wanted in every game anyway. All 70 maps
    // were loaded for each game (2026-12-16: about 100 MB, and on an iPhone on LTE the map showed no art, a few hexes filling the screen)
    override def deferrable(a : ConditionalAssetsList) = true

    override def overviewIcons = MapChoice.all./(c => c.toString -> ("coh_" + c.toString.toLowerCase.stripSuffix("map")))
    // in My Online Games each player shows their Commander once they have one (2026-12-11, asked for, like Arcs' leaders): the unit
    // the card brings into play, or a drawn insignia for the three cards with no unit of their own, in a ring of the seat's color
    // ("ring:coh-<short>:overview-<card id>", .hrf-ring-coh-* in index.html; the pictures by tools/commander-icons.py), else the emblem
    override def overview(g : G) = overviewOptions(g.options./(writeOption)) ++ g.setup./~(f => g.commanderOf.get(f)./(c => "ring:coh-" + f.short.toLowerCase + ":overview-" + c.id).orElse(glyph(f)))
    override def turnReason(g : G, f : Any, actions : $[Any]) : String = f match {
        case f : Faction => TurnReasons.of(g, f, actions)
        case _ => ""
    }
    override def jests(g : G) = Jests.report(g, f => turnSeat(g, f))

    val quickMin = 2
    val quickMax = 2
    // a Quick Game is a 1v1 on the site's defaults, on a random map the booklet recommends for 1v1 (2026-12-18: every option was drawn
    // at even odds, so a quick game could come with the First Game Rules, Draw four ban one, Planes or a free-for-all map refused at
    // the start)
    override def quickOptions = MapChoice.all.%(_.bestFor == "1v1")./(c => (c : O) -> 0.5).toMap

    override val about = $[Elem](
        "Company of Heroes: The Board Game".hlb ~ ", 2nd Edition, by Bad Crow Games, licensed from SEGA and Relic Entertainment: a work in progress played here by a team helping to test it.",
        "The rules are the core rulebook's Full Game Rules with its thirty core Commanders, the five factions' 44 expansion Commanders and their Lost Brigade Building Extensions as setup options (or its First Game Rules, a setup choice), the six factions' Building Boards (US Forces, Wehrmacht, British Forces, Soviet Forces, Oberkommando West, and the Desert Warfare expansion's Deutsches Afrikakorps, from Bad Crow's 3rd printing change sheet) and the Mission Booklet's ten core missions (six on 2 panels, two skirmishes on 1, two team maps on 3) and every one of its Large Map Pack missions (on 2, 3 and 4 panels, in a row or square, four of them free-for-alls), two players, teams of up to eight (3v3 or 4v4, a faction taking a second seat) or a free-for-all of three to five; the art is from the Tabletop Simulator mod \"Company of Heroes - 2nd Edition\".",
        "The team markers are \"Faction symbols (allies & axis)\" by jreijonen, from OpenGameArt.org, under CC-BY 3.0.",
        "© SEGA. Developed by Relic Entertainment Inc. SEGA, the SEGA logo, Relic Entertainment and Company of Heroes are either registered trademarks or trademarks of SEGA Corporation or its affiliates.",
    )

    // How to Play on the menu (2026-11-24): the publisher's pages, and how the site is used, never the rules themselves
    override def howToPlayLinks = $[(Elem, String)](
        ("Rulebooks and manuals".hh ~ ", from Bad Crow Games (Rulebook, Faction Guide, Mission Booklet)") -> "https://badcrowgames.com/rulebooks-and-manuals/",
        ("Tutorial videos".hh ~ ", from Bad Crow Games") -> "https://badcrowgames.com/tutorial-videos/",
    )

    override def howToPlay = $[(Elem, $[Elem])](
        ("The rules".txt, $[Elem](
            "The rules are Bad Crow Games', in the Rulebook linked above (the First Game Rules first, then the Full Game Rules). " ~ "Tutorial".hh ~ " on this menu teaches both, with a practice game for each. The site keeps to them for you, offering only the moves the rules allow.",
            "Played here: any two of the six factions (the Deutsches Afrikakorps from the Desert Warfare expansion) against each other, or team games of three to eight players, Allies (US, British, Soviet) against Axis (Wehrmacht, OKW, DAK), six (3v3) on maps of three panels or more and seven or eight (4v4) on maps of four panels or more, a faction taking a second seat (\"Wehrmacht II\"), on the ten core missions (two of them 1-panel skirmishes for two players, two 3-panel maps for teams) and all 53 Large Map Pack missions on 2, 3 and 4 panels, in a row or square (Hill 331, Trois Ponts, Stalingrad and Monastery panels), four of them free-for-alls for three to five players. " ~ "Optional Modular Bunkers".hh ~ " adds the bunkers some missions mark. The setup's " ~ "Rules".hh ~ " choice picks the Full Game Rules or the First Game Rules, " ~ "Commanders".hh ~ " whether they are drawn, " ~ "Map".hh ~ " the mission.",
            "In a team game teammates share their VPs (the game ends at 3 more), their sight and their Control Points; each starts with 2 Infantry, the missions being 2-panel ones. Teams alternate turns and purchases; teammates, who play at the same time in the rulebook, take theirs one after another.",
        )),
        ("Starting a game".txt, $[Elem](
            "Quick Game".hh ~ " starts at once against an Easy bot.",
            "Local Game".hh ~ " lets you make each side a person or a bot; people take turns on this device.",
            "Play Online".hh ~ " makes a game with a link for each player, so each plays from their own device, whenever they like.",
            "Local games are kept in this browser, so you can leave and pick them up again from the same button.",
        )),
        ("Making your moves".txt, $[Elem](
            "When it's your turn, your choices are listed in the action pane on the right, and the hexes and units they concern are outlined on the map.",
            "Tap a choice in the list, or tap an outlined unit or hex on the map. If it has several choices, they open over the map: pick one, or Cancel.",
            "A unit's moves reach every hex its CP left take it to: tapping a hex three away moves it there in one go, one hex after another, stopping if Overwatch hits it on the way (games made before 2026-12-01 move a hex at a time).",
            "With many hexes to choose from, the list folds into \"Tap a highlighted hex on the map\"; \"Show the choices as a list\" unfolds it.",
            "Zoom the map with the mouse wheel or by pinching, and drag it to look around.",
        )),
        ("Seeing what's going on".txt, $[Elem](
            "Tap any unit on the map that has nothing to do to see its card: health, weapons and upgrades.",
            "The player panels show each side's points, resources and tier; the panel under them shows the round, the phase and the last dice.",
            "Building Boards".hh ~ " (in that panel, and under the action pane) shows both sides' boards, and " ~ "Icons".hh ~ " explains the status icons and the map's cover lines.",
        )),
        ("Undo, replays and help".txt, $[Elem](
            "Tap a line in the log to see the game as it was then: from there you can replay the game from that point, or undo back to it. In an online game, undo only what the other player agrees to.",
            "Interface".hh ~ " under the action pane has the display settings, " ~ "Report a Bug".hh ~ " sends a report to the site, and " ~ "Main Menu".hh ~ " goes back to this menu.",
        )),
    )

    def randomGameName() = {
        val n = $("River", "Ridge", "Crossing", "Hedgerow", "Bridge", "Farm", "Mill", "Ford", "Orchard", "Chapel").shuffle
        val c = $("at", "by", "over", "past", "beyond", "under").shuffle
        "The " + n.head + " " + c.head + " the " + n.last
    }

    // two players, any two factions; three to six play Allies (US, British, Soviet) against Axis (Wehrmacht, OKW, DAK), or three a
    // free-for-all (2026-11-24)
    // A second seat of a faction ("Wehrmacht II", 2026-11-27) only with its first and three players or more, as the rulebook lets
    // the same faction play twice in a team game; eight players at most, four a side (a 4v4 since 2026-12-04)
    def validateFactionCombination(factions : $[Faction]) =
        if (factions.num < 2)
            ErrorResult("Select two players or more")
        else
        if (factions.num > 8)
            ErrorResult("Eight players at most")
        else
        if (factions.%(_.second).exists(f => factions.has(f.base).not))
            ErrorResult(factions.%(_.second).%(f => factions.has(f.base).not)./(f => f.name + " needs " + f.base.name).mkString(", "))
        else
            InfoResult("Company of Heroes")

    // a free-for-all mission takes its number of players (3 or 4); three or more on another map play Allies against Axis
    // the team whose Spawn Area has fewer hexes than its starting Infantry, as Game places them (startInfantry, teams)
    def spawnShort(factions : $[Faction], options : $[O]) : |[String] = {
        val map = GameMap.of(options)
        if (map.areas.num > 2 || factions.num < 2)
            None
        else {
            val teamGame = factions.num > 2
            val teams = if (teamGame) { val (a, b) = factions.partition(f => SideOption.axisOf(f, options) == SideOption.axisOf(factions(0), options)) ; $(a, b) } else factions./(f => $(f))
            val each = map.infantry.|(teamGame.?(2).|(3))
            val bots = options.of[IronbotosOption]./(_.side)
            teams.zipWithIndex.filter { case (t, i) => t.num > 0 && i < 2 && t./(f => each + bots.has(f).??(Ironbotos.extraInfantry)).sum > map.spawn(i).num }.headOption./ { case (t, i) =>
                map.name + ": " + t./(_.short).mkString(" + ") + " need " + t./(f => each + bots.has(f).??(Ironbotos.extraInfantry)).sum + " starting Infantry and their Spawn Area has " + map.spawn(i).num + " hexes"
            }
        }
    }

    def validateFactionSeatingOptions(factions : $[Faction], options : $[O]) = {
        val ffa = options.of[MapChoice].single.exists(_.map.areas.num > 2)
        val players = options.of[MapChoice].single./~(_.map.players)
        def axis(f : Faction) = SideOption.axisOf(f, options)
        if (players.exists(_ != factions.num))
            ErrorResult(options.of[MapChoice].single.get.map.name + " takes " + players.get + " players")
        else
        // a faction twice draws eight of its Commanders with Draw four, ban one, more than the core ones (2026-12-17, Garrett)
        if (options.has(BanOneOfFour) && factions.%(_.second).exists(f => Commander.pool(f, options).num < 8))
            ErrorResult("Draw four, ban one with a faction picked twice needs Expansion Commanders")
        else
        if (ffa)
            InfoResult("Free-for-all: " + factions./(_.short).mkString(", "))
        else
        if (factions.num > 2 && (factions.exists(axis).not || factions.exists(f => axis(f).not).not))
            ErrorResult("Team games: each team needs a player (pick each seat's team, Allies or Axis, on its row), or a free-for-all mission")
        else
        if (factions.%(axis).num > 4 || factions.%(f => axis(f).not).num > 4)
            ErrorResult("Team games: four players a side at most")
        else
        if (factions.num > 6 && options.of[MapChoice].single.exists(c => c.map.panels * c.map.rows < 4))
            ErrorResult((factions.num > 7).?("4v4").|("4v3") + " needs a map of four panels or more")
        else
        if (factions.num > 5 && options.of[MapChoice].single.exists(c => c.map.panels * c.map.rows < 3))
            ErrorResult("3v3 needs a map of three panels or more")
        else
        // each player places their starting Infantry in their team's Spawn Area, so it must have a free hex for every one
        // (2026-12-18: a 3v2 on a map of 5 spawn hexes a side, Across the Don, Hill 331, Tobruk..., stopped at the third player's)
        if (options.of[MapChoice].single.any && spawnShort(factions, options).any)
            ErrorResult(spawnShort(factions, options).get)
        else
        if (factions.num > 2)
            InfoResult("Team game: Allies " + factions.%(f => axis(f).not)./(_.short).mkString(" + ") + " against Axis " + factions.%(axis)./(_.short).mkString(" + "))
        else
            InfoResult("Company of Heroes")
    }

    // the panels a map needs for that many players: a 3v3 three, a 4v3 or 4v4 four (2026-12-04)
    def panelsFor(n : Int) = (n > 6).?(4).|((n > 5).?(3).|(1))

    def factionName(f : Faction) = f.name
    def factionElem(f : Faction) = f.name.styled(f)

    // (its own plain face, not the storybook one)
    override def bodyFont = |("tactics-ui")

    // the reworked setup screens, with the factions' emblems
    override def setupDesign = true
    override def menuImages = Faction.all./(f => ("menu-" + f.id) -> ("/hrf/webp2/tactics/images/emblem/" + f.id + ".webp")).toMap ++
        MapChoice.all./(c => ("thumb-" + c.toString.toLowerCase) -> ("/hrf/webp2/tactics/images/thumb/" + c + ".webp")).toMap ++
        MapChoice.all./(c => ("preview-" + c.toString.toLowerCase) -> ("/hrf/webp2/tactics/images/preview/" + c + ".webp")).toMap ++
        // the resource icons in the Tutorial's lessons, under their game asset names, as the lessons show in the menu and in the game
        // (XP is the boards' medal, "icon:xp", Res.image; it was missing, so lessons 5, 6 and 14 failed with "asset icon:xp not found")
        $(Manpower, Munitions, Fuel, VP, XP)./(r => r.image -> ("/hrf/webp2/tactics/images/" + r.image.replace(":", "/") + ".webp")).toMap ++
        Map("status:transport" -> "/hrf/webp2/tactics/images/status/transport.webp")

    // the Map choices as tiles: the map's picture with its Spawn Areas and Control Points (tools/map-thumbs.py), its name, panels and
    // players; an image is fetched only when its section is open
    // (2026-12-18, site review: one short line under the name, the match-up only where it isn't the section's, beside its heading)
    override def optionTile(o : O) = o match {
        case c : MapChoice => |(Image("thumb-" + c.toString.toLowerCase, $(xstyles.tilePicture)) ~ Div(c.map.name.hlb) ~
            Div((c.panelsText + " · " + c.playersText).spn(xstyles.smaller85)) ~
            MapChoice.sectionBest(c.section).has(c.bestFor).not.?(Div(("Best for " + c.bestFor).spn(xstyles.smaller85))).|(Empty))
        case RandomMapOption => |(Div("🎲".spn(ExternalStyle("setup-dice"))) ~ Div("Random map".hlb) ~ Div("one that fits the players, drawn at the start".spn(xstyles.smaller85)))
        case _ => None
    }
    override def optionTileWide(o : O) = o.is[MapChoice] || o == RandomMapOption
    // maps for another number of players are left out of the picker until "Show all maps" (2026-12-18, site review)
    override def hideUnfit : |[String] = |("Map")
    override def startOptions(options : $[O], players : Int) : $[O] =
        options.has(RandomMapOption).?(options./{
            case RandomMapOption => MapChoice.randomFor(players)
            case o => o
        }).|(options)
    // a map for another number of players is dimmed with the reason (2026-12-18): a free-for-all its count, a skirmish two, the rest
    // up to MapChoice.maxPlayers (panels and Spawn Area hexes)
    override def optionUnfit(o : O, players : Int) = o match {
        case c : MapChoice if players >= 2 => c.map.players.%(_ != players)./(n => "Takes " + n + " players").orElse(
            (c.map.areas.num > 2 && c.map.areas.num != players).?("Takes " + c.map.areas.num + " players").orElse(
            (c.map.areas.num <= 2 && c.map.players.none && players > c.maxPlayers).?("Up to " + c.maxPlayers + " players")))
        case _ => None
    }
    // each map section says the match-up the Mission Booklet recommends for its maps, and so does each map in Discord (2026-12-17)
    override def groupNote(o : O) = o match {
        case c : MapChoice => MapChoice.sectionBest(c.section)./(b => ("(best for " + b + ")").txt)
        case _ => None
    }
    override def lfgLabel(o : O) = o match {
        case c : MapChoice if c.section != "Free-for-all" => c.valueOn ~ (" · best for " + c.bestFor).txt
        case _ => o.valueOn
    }
    override def factionTile(f : Faction) = |(Div(Image("menu-" + f.id, ExternalStyle("setup-emblem"), "")) ~ Div(f.name.hlb))
    override def factionRowIcon(f : Faction) : Elem = Image("menu-" + f.id, ExternalStyle("setup-row-emblem"), "")
    override def factionChosenElem(f : Faction) = factionRowIcon(f) ~ factionElem(f).spn(xstyles.bold)

    override def glyph(f : F) : |[String] = |("emblem:" + f.id)
    override def glyph(g : G) : |[String] = Option(g.current)./~(glyph)
    override def glyph(g : G, f : F) : |[String] = glyph(f).%!(_ => g.highlightFaction.has(f) && hrf.HRF.uptime() / 1000 % 2 == 1)

    def createGame(factions : $[Faction], options : $[O]) = new Game(factions, options)

    // Easy (bot.scala), Hard (bot-hard.scala) and Ironbotos, the Hard bot with cheats (ironbotos.scala)
    def getBots(f : Faction) = $("Easy", "Hard", "Ironbotos")

    def getBot(f : Faction, b : String) = b match {
        case "Hard" | "Ironbotos" => new BotHard(f)
        case _ => new BotXX(f)
    }

    // a side played by Ironbotos plays by its rules: every client and replay gets them from the seats
    override def botOptions(seating : $[Faction], bots : Map[Faction, String]) = seating.%(f => bots.get(f).has("Ironbotos"))./(IronbotosOption(_))

    def defaultBot(f : Faction) = "Easy"

    def writeFaction(f : Faction) = f.short
    def parseFaction(s : String) : |[Faction] = factions.%(_.short == s).single

    def writeOption(o : O) = o.toString
    def parseOption(s : String) = options.%(o => o.toString == s)

    def parseAction(s : String) : Action = Serialize.parseAction(s)
    def writeAction(a : Action) : String = Serialize.write(a)

    val start = StartAction(gaming.version)

    // the units with a row on the Building Boards ("<unit>-<faction>"), the others coming from Commanders and Lost Brigades
    // the board symbols written with each number (tools/unit-rows.py), up to the number given
    val glyphNumbers = Map("heart-g" -> 12, "heart-y" -> 12, "heart-r" -> 12, "heart-p" -> 12, "cost-mp" -> 8, "cost-fuel" -> 8, "mun" -> 6, "xp" -> 6)

    // the rows that are part of another unit's row (the Flak Gun on the Sturmpioneers'), half its width
    val rowParts = $("flak-okw")
    val boardRows = $("riflemen-us", "us-mortar-us", "jeep-us", "fifty-cal-us", "at-gun-us", "greyhound-us", "major-us", "sherman-us", "wolverine-us",
        "grenadiers-wehrmacht", "mg42-wehrmacht", "kubelwagen-wehrmacht", "panzer-grenadiers-wehrmacht", "wm-mortar-wehrmacht", "sdkfz-222-wehrmacht",
        "ostwind-wehrmacht", "panzer-iv-wehrmacht", "brummbar-wehrmacht",
        "infantry-section-british", "vickers-british", "universal-carrier-british", "six-pounder-british", "mortar-emplacement-british", "bofors-british",
        "cromwell-british", "centaur-british", "churchill-british",
        "conscripts-soviet", "sov-mortar-soviet", "scout-car-soviet", "zis3-soviet", "sniper-soviet", "t70-soviet", "t34-soviet", "su76-soviet", "su85-soviet",
        "sturmpioneers-okw", "volksgrenadiers-okw", "sws-truck-okw", "flak-okw", "raketenwerfer-okw", "stuka-halftrack-okw", "luchs-okw", "obersoldaten-okw", "panther-okw", "sturmtiger-okw",
        "assault-grenadiers-dak", "panzerjaeger-dak", "flakvierling-dak", "sdkfz250-dak", "stug-d-dak", "eight-rad-dak", "panzer-iii-dak", "flak88-dak", "command-tiger-dak")

    val assets =
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "", "", "webp")(
        ImageAsset("hex-select-line") ::
        ImageAsset("hex-target-line") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "", "", "webp")(
        Faction.all./(f => ImageAsset("hex-spawn-" + f.id))
    ) ::
    // each map's picture, loaded only for its own games
    (("map" +: MapChoice.all./(_.map.image)).distinct./(m =>
        ConditionalAssetsList((factions : $[F], options : $[O]) => (options.of[MapChoice].single./(_.map.image).|("map") == m), "", "", "webp")(
            ImageAsset(m) ::
        $))) ++ (
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "token", "token:", "webp")(
        UnitType.all./(t => ImageAsset(t.id + "-" + t.faction.id)) ++ UnitType.shared./{ case (t, f) => ImageAsset(t.id + "-" + f.id) }
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "emblem", "emblem:", "webp")(
        Faction.all./(f => ImageAsset(f.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "res", "res:", "webp")(
        $(Manpower, Munitions, Fuel, VP, XP)./(r => ImageAsset(r.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "dmg", "dmg:", "webp")(
        $(AI, AP, HE, Flame)./(d => ImageAsset(d.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "face", "face:", "webp")(
        (Face.all :+ FaceRunner)./(f => ImageAsset(f.toString.toLowerCase))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "status", "status:", "webp")(
        ($("pinned", "setup", "nofire", "slow", "retreat", "splash", "transport", "team-allies", "team-axis", "bot") ++ Faction.seats./~(f => FlagSetting.all./(_.of(f))))./(ImageAsset(_))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "ops", "ops:", "webp")(
        (0.until(Operations.designs.num).$./("ops-" + _) :+ "ops-back")./(ImageAsset(_))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "commander", "commander:", "webp", lzy = Laziness.OnDemand)(
        Commander.all./(c => ImageAsset(c.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "overview", "", "webp", lzy = Laziness.OnDemand)(
        Commander.all./(c => ImageAsset("overview-" + c.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "brigade", "brigade:", "webp", lzy = Laziness.OnDemand)(
        Brigade.all./(b => ImageAsset(b.id))
    ) ::
    // the rulebook's "Full Round - Step by Step" (its back cover), shown with the map's info (tools/round-steps.py; 2026-12-10)
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "reference", "reference:", "webp", lzy = Laziness.OnDemand)(
        ImageAsset("round-steps") :: Nil
    ) ::
    // the map's setup picture, for the map's info in the game
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "thumb", "thumb:", "webp", lzy = Laziness.OnDemand)(
        MapChoice.all./(c => ImageAsset(c.toString.toLowerCase, c.toString))
    ) ::
    // the Rankings' league badges, Company of Heroes 3's own (tools/league-icons.py, also the Discord leaderboard's); loaded only by the
    // Rankings page, from its own sources (2026-12-19, Garrett: the page showed letters in circles, Northgard's its icons)
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "ranking", "", "webp", lzy = Laziness.OnDemand)(
        ($("challenger") ./~(l => 1.to(5)./(l + "-" + _)) ++ $("gold", "silver", "iron", "bronze", "brass")./~(l => 1.to(3)./(l + "-" + _)))./(n => ImageAsset("league-" + n, n))
    ) ::
    // the Building Boards as thumbnails, the Tier column's icon on the player panels (tools/board-icons.py; 2026-12-04)
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "boardicon", "boardicon:", "webp")(
        Faction.all./~(f => 1.to(3)./(t => Tiers.board(f, t))).distinct./(ImageAsset(_))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "board", "board:", "webp", lzy = Laziness.OnDemand)(
        Faction.all./~(f => 1.to(3)./(t => ImageAsset(Tiers.board(f, t))))
    ) ::
    // each unit's row of its Building Board, shown when the unit is tapped (tools/unit-rows.py)
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "row", "row:", "webp", lzy = Laziness.OnDemand)(
        boardRows./(ImageAsset(_))
    ) ::
    // the boards' symbols on cream tiles, used across the game (the log, menus, unit info, the map's markers; tools/unit-rows.py; 2026-12-03)
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "icon", "icon:", "webp")(
        $("ai", "ap", "he", "flame", "he-indirect", "pinned", "slow", "nofire", "splash", "camouflage", "spots-camo", "defense", "wrench", "capture", "speed",
            "reinforce", "veteran", "sight", "sight-range", "range", "range-up", "health-up", "antiair", "no-bldg", "no-trans", "xp", "heart-g", "heart-y",
            "heart-r", "heart-p", "heart-g-bare", "heart-y-bare", "heart-r-bare", "heart-p-bare", "heart-cracked", "range-bare", "overwatch-bare", "turreted", "fixed", "pip-1", "pip-2", "pip-3", "pip-4", "pip-5", "pip-6")./(ImageAsset(_)) ++
            (Faction.all ++ $(US2, Wehrmacht2, British2, Soviet2, OKW2, DAK2))./~(f => $(ImageAsset("range-" + f.short.toLowerCase), ImageAsset("overwatch-" + f.short.toLowerCase))) ++
        // the CP cubes, and the orange Blitz Cube (tools/cp-cubes.py)
        ($("us", "wehrmacht", "british", "soviet", "okw", "dak")./~(f => $(f, f + "2")) :+ "spent" :+ "blitz")./(f => ImageAsset("cube-" + f))
    ) ::
    // the boards' symbols, read out under the row (tools/unit-rows.py)
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "glyph", "glyph:", "webp", lzy = Laziness.OnDemand)(
        $("antiair", "atk-ai", "atk-ap", "atk-flame", "atk-he-indirect", "atk-he", "camouflage", "capture", "cost-fuel", "cost-mp", "defense", "fixed",
            "health-up", "heart-g", "heart-p", "heart-r", "heart-y", "mun", "no-bldg", "no-trans", "nofire", "pinned", "range-min", "range-up", "range",
            "reinforce", "sight-range", "sight", "slow", "speed", "splash", "spots-camo", "turreted", "veteran", "wrench", "xp")./(ImageAsset(_)) ++
        glyphNumbers.$./~{ case (n, k) => 1.to(k)./(i => ImageAsset(n + "-" + i)) }
    ) ::
    $)

}

// The hexes each enemy's units moved through since it began its last turn, drawn on the map in their colors (ironhide on
// Discord, 2026-12-01; drawOpponentMoves in ui.scala), or not
trait OpponentMovesSetting extends hrf.Setting with hrf.options.OneOfGroup {
    val group = "Opponent Moves"
}

case object ShowOpponentMoves extends OpponentMovesSetting {
    val valueOn = "Show".hlb ~ " (Hexes Each Enemy Moved Through on Its Last Turn)".hl
}

case object HideOpponentMoves extends OpponentMovesSetting {
    val valueOn = "Off".hlb
}

// Attack Lines (Garrett, 2026-12-17): an arrow from each unit to what it fires at, solid red while the Damage Phase is assigned and
// rolled, then faint through the Supply Phase, and the Overwatch fired at a unit in yellow until its player's next turn
// (drawAttackLines in ui.scala), or not
trait AttackLinesSetting extends hrf.Setting with hrf.options.OneOfGroup {
    val group = "Attack Lines"
}

// The Control Point flags' shape (Bryk, Bad Crow Games' Creative Director, on Discord, 2026-12-18: "Can we get rectangle flags?",
// like their first test print): a rectangle, the default (Garrett, the same day: "matches the TP one"), the pennant it was before,
// or the faction's insignia in a frame of the player's color (`flag-rect-`, `flag-`, `flag-insignia-` by `tactics-art.py flags`);
// display only
trait FlagSetting extends hrf.Setting with hrf.options.OneOfGroup {
    val group = "Control Point Flags"
    def prefix : String
    def of(f : Faction) = "flag-" + prefix + f.flag.drop(5)
}

object FlagSetting {
    def all = $[FlagSetting](RectangleFlags, TriangleFlags, InsigniaFlags)
}

case object TriangleFlags extends FlagSetting {
    val prefix = ""
    val valueOn = "Triangle".hlb ~ " (Pennants)".hl
}

case object RectangleFlags extends FlagSetting {
    val prefix = "rect-"
    val valueOn = "Rectangle".hlb ~ " (as on Bad Crow's Test Print)".hl
}

case object InsigniaFlags extends FlagSetting {
    val prefix = "insignia-"
    val valueOn = "Faction Insignia".hlb ~ " (in the Player's Color)".hl
}

case object ShowAttackLines extends AttackLinesSetting {
    val valueOn = "Show".hlb ~ " (Who Fired at Whom in the Last Damage Phase, and Overwatch)".hl
}

case object HideAttackLines extends AttackLinesSetting {
    val valueOn = "Off".hlb
}
