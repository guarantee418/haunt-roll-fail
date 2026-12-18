package nort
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
import hrf.options._
import hrf.elem._

import nort.elem._


case class UnknownOption(o : String) extends GameOption {
    val group = "Unknown"
    val valueOn = "Unknown Option " ~ o
}


object Meta extends MetaGame { mmm =>
    val gaming = nort.gaming

    type F = Faction

    def tagF = implicitly

    val name = "nort"
    val label = "Northgard: Uncharted Lands"

    // The core clans, then New Blood's
    val factions = $(Bear, Boar, Goat, Raven, Snake, Stag, Wolf) ++ NewBlood.clans :+ Lion :+ Eagle :+ Automa

    // The clans with cards and boards (not the Automa)
    val clans = factions.but(Automa)

    // The Automa plays by its cards, never by a person
    override def botOnly(f : Faction) = f == Automa

    // The main menu's "Solo vs Automa"
    override def soloFaction = |(Automa)

    // The main menu's "Training Grounds": Uncharted Horizons' Training Fields duel, local or online, between two core clans
    // (the clans only name the players: they have no powers there)
    override def modes = $(("Training Grounds", "training"))

    override def modeAbout(mode : String) =
        "Uncharted Horizons' Training Fields: a quick duel for two players on a small map of twelve tiles, most of them face down.".txt ~ Break ~
        "Each turn, play one of your seven Action cards. Control resources and buildings: the first to 5 victory points wins.".txt

    override def modeFactions(mode : String) = $(Bear, Boar, Goat, Raven, Snake, Stag, Wolf).shuffle.take(2)

    override def modeOptions(mode : String) = $(TrainingFieldsOption, TrainingExploreSides)

    // The main menu's "Tutorial" (tutorial.scala): lessons as the Stag Clan, then a practice game against the Easy bot with tips
    override def tutorialAbout = Tutorial.about
    override def tutorialLessons = Tutorial.lessons
    override def tutorialGame = |((Tutorial.seating, Tutorial.bots, Tutorial.options))

    // The main menu's "Adset": its own game (MetaAdset in adset.scala), where the clans are drafted during setup
    override def linkedModes = $(("Adset", "nort-adset"))

    // Rankings (asked for on 2026-11-18): Northgard and its Adset share one ladder; a team is one side, else each clan
    override def ranking = |("nort")
    override def rankingSides(g : G, winners : $[Any]) = Meta.rankSides(g, winners)
    override def rankingSeat(g : G, f : F) = Meta.rankSeat(g, f)
    // the games list (overview in meta.scala): the central tile and the expansions' map tiles, then the clans in their seating order
    override def overviewIcons = $(
        "DenCentral" -> "ng_c_den", "GreatLakeCentral" -> "ng_c_lake", "WildLakeCentral" -> "ng_c_lake", "HelheimCentral" -> "ng_c_helheim",
        "HrimgandrCentral" -> "ng_c_hrimgandr", "MagmaFlowCentral" -> "ng_c_magma", "MimirCentral" -> "ng_c_mimir", "RelicCentral" -> "ng_c_relic",
        "VolcanoCentral" -> "ng_c_volcano", "YggdrasilCentral" -> "ng_c_yggdrasil",
        "ModuleOption(PCVersion)" -> "ng_pc",
        "ModuleOption(Wilderness)" -> "ng_wilderness", "WildernessTiles" -> "ng_wilderness", "WildPartsTiles" -> "ng_wilderness", "WildPartsBoth" -> "ng_wilderness", "LandsWilderness" -> "ng_wilderness",
        "ModuleOption(Wastelands)" -> "ng_wastelands", "WastelandsTiles" -> "ng_wastelands", "WastePartsTiles" -> "ng_wastelands", "WastePartsBoth" -> "ng_wastelands", "LandsWastelands" -> "ng_wastelands",
        "HorizonsTiles" -> "ng_horizons")
    override def overview(g : G) = overviewOf(g)
    // and in Adset the drafted clans no seat took and those banned, grayed out ("off:" before their glyph, hrf.scala; 2026-11-22)
    // each seated clan is its emblem without the gold ring, ringed in its player's colour ("ring:ng-<color>:overview-clan-<clan>",
    // .hrf-ring-ng-* in index.html, the images by tools/overview-clans.py; 2026-12-13, asked for: the rings were all gold)
    def overviewOf(g : Game) : $[String] = overviewOptions(g.options./(writeOption)) ++ g.seating./~(f => ringed(f, g.colors.get(f))).distinct ++
        (g.draft.diff(g.setup).diff(g.banned) ++ g.banned)./~(f => glyph(f))./("off:" + _).distinct

    def ringed(f : Faction, color : |[PlayerColor]) : |[String] = glyph(f)./(g => color./(c => "ring:ng-" + c.id + ":overview-clan-" + f.style).|(g))

    // a game nobody has reported yet: the colours from the lobby's options, the clans without one taking the free ones in seating
    // order, as Game.colors does (Adset's clans are drafted in the game, so it gives none)
    override def overviewLobby(factions : $[String], options : $[String]) : $[String] = {
        val seats = factions./~(parseFaction)
        val chosen = options./~(o => scala.util.Try(parseOption(o) : $[O]).getOrElse($[O]())).of[ColorOption].%(o => seats.has(o.clan)).groupBy(_.clan)./{ case (f, l) => f -> l.head.color }.toMap
        val colors = chosen ++ seats.%(f => chosen.contains(f).not).zip(PlayerColor.all.diff(chosen.values.$)).toMap
        overviewOptions(options) ++ seats./~(f => ringed(f, colors.get(f))).distinct
    }

    // the draft stats (MetaGame.rankingDraft, Adset): the clans drawn that no seat took, "U", and the one banned, "B"
    def rankDraft(g : Game) : $[(String, String)] = g.draft.diff(g.setup).diff(g.banned)./(f => "U" -> factionName(f)) ++ g.banned./(f => "B" -> factionName(f))
    override def rankingFan(g : G) = Meta.rankFan(g)
    // the map stats (MetaGame.rankingSetup; 2026-11-23, asked for): the central tile, picked or drawn ("Standard starting tile" when none)
    def rankSetup(g : Game) : $[(String, String)] = $("M" -> Waste.name(g.central))
    override def rankingSetup(g : G) = rankSetup(g)

    // the clan, its place in the first year's turn order, and its final fame
    def rankSeat(game : Game, f : Faction) : |[RankingSeat] = {
        val order = game.firstYearFirst./(game.from).|(game.seating).but(Automa)
        order.has(f).?(RankingSeat(factionName(f), order.indexOf(f) + 1, order.num, |(CommonExpansion.finalFame(f)(game).total.toString)))
    }

    // fan content (rankingFan): only a fan clan, the Lion Kingdom or a fan version of a clan (the lower skill floor Dragon, the
    // Bear variant); fan modules and options are rated, as Northgard has much modular content and few players (owner,
    // 2026-11-21; before, any fan module or option kept a game out of the ratings)
    // and a game picked as unranked (UnrankedGame, 2026-11-22)
    def rankFan(game : Game) : Boolean = game.options.has(UnrankedGame) || game.setup.has(Lion) || game.options.exists(unapproved)

    def unapproved(o : O) : Boolean = o match {
        case ModuleOption(DragonVariant) | ModuleOption(BearBorder) => true
        case _ => false
    }
    override def rankingUnapproved(o : O) = unapproved(o)

    // a ranked game with a fan clan is refused (the setup screen's Start), naming it
    def rankedCheck(factions : $[Faction], options : $[O]) : |[ValidationResult] = options.has(RankedGame).??{
        val why = factions.has(Lion).$("the Lion Kingdom") ++ options.has(ModuleOption(DragonVariant)).$("the lower skill floor Dragon") ++ options.has(ModuleOption(BearBorder)).$("the Bear variant")
        why.any.?(ErrorResult("Fan content isn't approved for ranked play: pick Unranked to play " + why.mkString(" or ")))
    }

    def rankSides(game : Game, winners : $[Any]) : $[($[Faction], Boolean)] = {
        val clans = game.setup.but(Automa)
        val groups = game.teams.?(clans.groupBy(game.team).toList.sortBy(_._1).map(_._2)).|(clans./(f => $(f)))
        groups./(l => l -> l.exists(f => winners.contains(f)))
    }

    val minPlayers = 2
    // Six players build on the five-player rules
    override val maxPlayers = 6

    // Games made before the Victory conditions options turned the Alternative victory module on with its module option
    // Training Fields is turned on by the main menu's Training Grounds only
    // Robotos (robotos.scala) comes from the bot chosen for a clan, not from the setup screen, and so does BotClanOption
    // Team play comes from the choice above the clan picker (pickerModes), the old fixed team variants are no longer offered
    // The Tutorial's practice game has its tips on
    // Chosen casualties are on in every new game (mandatoryFor), not in older ones
    override val hiddenOptions = $(ModuleOption(VictoryModule), ModuleOption(Wilderness), ModuleOption(Wastelands), TrainingFieldsOption, TrainingExploreSides, TutorialOption, TeamPlay, CombatReportAttackers, CombatReportDefenders, ChooseCasualties, TakeUnrestCard, ClanPowerReports, MendFigures, OxPicksSpace, JoinedTilesOnly, NastrondWood, SimultaneousCurse, KrakenFromTerritory, DragonExtraFromTerritory, KnowledgeEachTerritory, KrakenMovesTide, ReportsDontWait, FutureSightLastYear, TamerSparesHrimgandr, CreaturesMoveFirst, AchievementsAside, EndOfYearAfterGeysers, PrintedNewBlood, PrintedSquirrelClan, NewBloodPrintFile, LynxBothAtSetup, LynxesCostWinter, LynxCampRecruitsLynx, MielikkiAgainstCreatures, ChiefMoveFromHeld, ChiefMoveAfterMove, MilitaryRerollCreatures, HorseTwoGuards, PickLoneLoss, GuardBeforeChief, ScorchedAfterEvents, PCChiefCampPays, FameRetreatKills, FameAltarClosed, GuardCasualtyAsked, TeamVictoryAllCards, SailOnFromPort, ThreePlayerBeaches, PCVersionUpdate, PCVedrfolnirReveal, PCVedrfolnirNoTile, PCMineChoice, PCRangersScout, PCSeenOnly, PCMinePerMine, PCOneUpgrade, BuildOrUpgrade, PCNavalPort, PCHallShield, PCHallSafe, PCArmyCap, PCTowerPoints, PCScoutFame, PCScorchedSeen, PCJotnarCamp, PCDominationChoice, DominationOnly, LionStartingDeck, LionOwnDeck, LordsWhileContested, LordsInEveryFight, LionOst, LionChapelPeers, LionChapelVow, LionChapelLore, LionFaith, FameUpgradesNewBlood, FameUpgradesEagleDragon, WartimeAnyResource, GloryCollectFirst, HiddenWaysCreatures, CardRecruitsCompanions, BothRerolls, PrintedVictoryCards, NormalDevelopments, ModuleOption(DragonVariant), ModuleOption(BearBorder)) ++ RobotosOption.all ++ BotClanOption.all ++ Module.teams.keys.$./(ModuleOption)

    // Options no longer offered on the setup screen that games still have, and log at the start (the Dragon is picked as its
    // own clan in the picker since 2026-10-26, factionVariants)
    val retired : $[O] = $(DominationOnly, ModuleOption(Wilderness), ModuleOption(Wastelands), ModuleOption(DragonVariant), ModuleOption(BearBorder))

    // New Blood has no option: picking one of its clans brings it in
    // The modules come in one section per box, as Robotos laid them out (2026-10-26): Base game, Warchief expansion, Wilderness and
    // Wastelands expansions (with their bans and the Central tile), Uncharted Horizons; Balanced starting tiles before them
    val options : $[O] = RankingOption.all ++ ColorOption.all ++ TeamOption.all ++ YearsOption.all ++ $(StandardVictory, FameOnly, AltVictoryRandom, AltVictoryChosen, VictoryModeOption(false), VictoryModeOption(true)) ++ VictoryCardOption.all ++ $(FirstSeatStarts) ++ FameChoice.all ++ UndoChoice.all ++ EditionChoice.all ++ $(ModuleOption(Creatures), MoreCreatures) ++ WarchiefsChoice.all ++ $(WildernessTiles, WildernessCreatures, WastelandsTiles, WastelandsCreatures) ++ BanEnvironment.all ++ BanCreature.all ++ CentralChoice.all ++ $(ModuleOption(EventsModule), ModuleOption(Sea), HorizonsTiles) ++ $(NoDrawDevelopments, NoDefensiveStrategy, ExtraAchievement, HorizonsDevelopments) ++ BanDevelopment.all ++ AutomaLevelOption.all ++ $(BalancedStartTiles, DarkVaettirOption) ++ DevelopmentsChoice.fan ++ Module.all.%(_.fan).but(LionKingdom).but(DragonVariant).but(BearBorder).diff(FanVictories.modules)./(ModuleOption) ++ FanVictories.modules./(ModuleOption) ++ $(DominationVictory) ++ hiddenOptions

    // Colors and teams only for the clans in the game, as many teams as players
    override def optionsFor(n : Int, l : $[F]) = options.%{
        case ColorOption(f, _) => l.has(f)
        case TeamOption(f, t) => l.has(f) && t < n
        case ModuleOption(m) if Module.teams.contains(m) => false
        case AutomaLevelOption(_) => l.has(Automa)
        case _ : DevelopmentsChoice => l.has(Automa).not
        case ModuleOption(VictoryModule) => false
        case _ => true
    }

    // The Victory conditions list stays short: Thane / Jarl only with an Alternative victory choice, the cards only with chosen cards
    // Training Fields has only the colors and the first player
    override def optionShown(o : O, selected : $[O]) = o match {
        case o if selected.has(TrainingFieldsOption) => o.is[ColorOption] || o == FirstSeatStarts
        case TeamOption(_, _) => false
        case VictoryModeOption(_) => VictoryChoice.alternative.exists(selected.has)
        case VictoryCardOption(_) => selected.has(AltVictoryChosen)
        case DominationVictory => selected.has(ModuleOption(PCVersion))
        case BanDevelopment(id) => BanDevelopment.horizons(id).not || selected.has(HorizonsDevelopments)
        // Bans only for the parts in play
        case o @ BanEnvironment(_) => selected.has(o.wild.?(WildernessTiles).|(WastelandsTiles))
        case o @ BanCreature(_) => selected.has(o.wild.?(WildernessCreatures).|(WastelandsCreatures))
        case _ => true
    }

    // Victory conditions stays open while the chosen cards are the wrong number, so the message's cause is in view
    override def optionFoldOpen(fold : String, factions : $[F], selected : $[O]) = fold == "Victory conditions" && validateVictoryCards(factions, selected).any

    // Colors and teams are chosen on each clan's row of the setup screen, the rest below
    override def optionPages(n : Int, l : $[F]) = {
        val all = optionsFor(n, l)
        $(all.diff(all.of[ColorOption]).diff(all.of[TeamOption]))
    }

    // Free-for-all or teams, above the clan picker; a team game gets each player's team on its row of the setup screen
    override def pickerModes = $(("Free-for-all".txt, $), ("Teams".txt, $(TeamPlay)))

    override def factionRowMore(f : F, l : $[F], selected : $[O]) = selected.has(TeamPlay).$(0.until(l.num).toList./(TeamOption(f, _)))

    override def factionRowOptions(f : F, l : $[F]) = PlayerColor.all./(ColorOption(f, _))

    override def factionRowNone = "No color".txt

    // Next color; a clan that had it takes this clan's old color
    override def factionRowClick(f : F, l : $[F], selected : $[O]) = {
        val current = selected.of[ColorOption].%(_.clan == f)./(_.color).single
        val next = current./(c => (PlayerColor.all ++ PlayerColor.all).dropWhile(_ != c).drop(1).head).|(PlayerColor.all.first)
        val other = selected.of[ColorOption].%(o => o.color == next && o.clan != f)./(_.clan).single
        $(ColorOption(f, next)) ++ other./~(g => current./(ColorOption(g, _)))
    }

    // Saved colors are kept; a clan that wasn't in the last game gets its seat's color if no one has it, else the first free one
    override def completeSaved(n : Int, l : $[F], options : $[O]) = {
        var taken = options.of[ColorOption].%(o => l.has(o.clan))./(_.color)
        val added = l.zipWithIndex.%{ case (f, _) => options.of[ColorOption].exists(_.clan == f).not }./{ case (f, i) =>
            val c = PlayerColor.all.lift(i).%(taken.has(_).not).|(PlayerColor.all.diff(taken).head)
            taken :+= c
            ColorOption(f, c) : O
        }
        // Teams by seat, alternating, for the clans without one
        val teams = l.zipWithIndex.%{ case (f, _) => options.of[TeamOption].exists(o => o.clan == f && o.team < n).not }./{ case (f, i) => TeamOption(f, i % 2) : O }
        // Robotos's Dragon comes with its pick in the clan picker (factionVariants), never from the last setup (it was a setup option)
        options.%{ case TeamOption(f, t) => t < n ; case ModuleOption(DragonVariant) => false ; case ModuleOption(BearBorder) => false ; case _ => true } ++ added ++ teams
    }

    // Chosen casualties, taking the Unrest card and the clan power report: every new game gets them; a loaded game keeps the options it was started with
    override def mandatoryFor(n : Int, l : $[F]) = $(ChooseCasualties, TakeUnrestCard, ClanPowerReports, MendFigures, OxPicksSpace, JoinedTilesOnly, NastrondWood, SimultaneousCurse, KrakenFromTerritory, DragonExtraFromTerritory, KnowledgeEachTerritory, KrakenMovesTide, ReportsDontWait, FutureSightLastYear, TamerSparesHrimgandr, AchievementsAside, EndOfYearAfterGeysers, PrintedNewBlood, PrintedSquirrelClan, NewBloodPrintFile, LynxBothAtSetup, LynxesCostWinter, LynxCampRecruitsLynx, MielikkiAgainstCreatures, ChiefMoveFromHeld, ChiefMoveAfterMove, MilitaryRerollCreatures, HorseTwoGuards, PickLoneLoss, GuardBeforeChief, ScorchedAfterEvents, PCChiefCampPays, FameRetreatKills, FameAltarClosed, GuardCasualtyAsked, TeamVictoryAllCards, SailOnFromPort, ThreePlayerBeaches, PCVersionUpdate, PCVedrfolnirReveal, PCVedrfolnirNoTile, PCMineChoice, PCRangersScout, PCSeenOnly, PCMinePerMine, PCOneUpgrade, BuildOrUpgrade, PCNavalPort, PCHallShield, PCHallSafe, PCArmyCap, PCTowerPoints, PCScoutFame, PCScorchedSeen, PCJotnarCamp, PCDominationChoice, LionOwnDeck, LordsWhileContested, LordsInEveryFight, LionOst, LionChapelPeers, LionChapelVow, LionChapelLore, LionFaith, FameUpgradesNewBlood, FameUpgradesEagleDragon, WartimeAnyResource, GloryCollectFirst, HiddenWaysCreatures, CardRecruitsCompanions, BothRerolls, PrintedVictoryCards)

    // Quick games take only the selected options, not the mandatory ones
    override def randomQuickGame() = super.randomQuickGame() match { case (f, l, d, o) => (f, l, d, (o :+ ChooseCasualties :+ TakeUnrestCard :+ ClanPowerReports :+ ReportsDontWait :+ MendFigures :+ OxPicksSpace :+ JoinedTilesOnly :+ NastrondWood :+ DragonExtraFromTerritory).distinct) }

    // Colors by seat, as before colors could be chosen
    // Teams alternate by seat (two teams), as the old team variants did
    override def defaultsFor(n : Int, l : $[F]) = (l.zip(PlayerColor.all)./{ case (f, c) => ColorOption(f, c) : O } ++ l.zipWithIndex./{ case (f, i) => TeamOption(f, i % 2) : O } :+ (YearsOption.standard : O) :+ (StandardVictory : O) :+ (VictoryModeOption(false) : O) :+ (PrivateFame : O) :+ (UnlimitedUndo : O) :+ (EditionChoice.default : O) :+ (StandardCentral : O) :+ (RankedGame : O)) ++ l.has(Automa).$(AutomaLevelOption(2) : O)

    // What some options or clans bring
    override def deferrable(a : ConditionalAssetsList) = true

    override def quickOptions = options./(o => o -> 0.0).toMap

    def has(options : $[O], m : Module) = options.has(ModuleOption(m)) || (m == Warchiefs && options.has(WarchiefPawns)) || (m == TrainingFields && options.has(TrainingFieldsOption)) || (m == VictoryModule && VictoryChoice.alternative.exists(options.has)) || (m == Wastelands && CentralChoice.picked(options)) || (m == Wastelands && options.has(ModuleOption(PCVersion))) || (m == Wilderness && (options.has(WildernessTiles) || options.has(WildernessCreatures))) || (m == Wastelands && (options.has(WastelandsTiles) || options.has(WastelandsCreatures)))

    // Quick Game: always three players, core clans and core rules (no option is turned on beyond the defaults)
    val quickMin = 3
    val quickMax = 3

    override def quickFactions = $(Bear, Boar, Goat, Raven, Snake, Stag, Wolf)

    def randomGameName() = {
        val n = $("Winter", "Clan", "Fjord", "Longship", "Saga", "Draugr").shuffle
        val c = $("for", "against", "versus", "through", "and", "of", "in", "as").shuffle
        n.head + " " + c.head + " " + n.last
    }

    def validateFactionCombination(factions : $[Faction]) = None ||
        (factions.num < 2).?(ErrorResult("Minimum two clans")) ||
        (factions.has(Automa) && factions.num != 2).?(ErrorResult("The Automa plays against one clan only")) ||
        (factions.num > 6).?(ErrorResult("Maximum six clans")) |
        InfoResult("Northgard: Uncharted Lands")

    def validateFactionSeatingOptions(factions : $[Faction], options : $[O]) : ValidationResult =
        if (options.has(TrainingFieldsOption))
            ((factions.num != 2 || factions.has(Automa)).?(ErrorResult("Training Fields is a duel for two clans")) | InfoResult("Training Fields"))
        else
            validateFactionCombination(factions) && {
                val colored = options.of[ColorOption]
                val missing = factions.%(f => colored.exists(_.clan == f).not)
                val teams = options.has(TeamPlay).??(sides(factions, options))
                (options.has(TeamPlay) && factions.has(Automa)).?(ErrorResult("No teams against the Automa")) ||
                (options.has(TeamPlay) && teams.num < 2).?(ErrorResult("Put the players in at least two teams")) ||
                (factions.has(Automa) && options.has(ModuleOption(PCVersion))).?(ErrorResult("The PC version is not for the Automa")) ||
                (factions.has(Automa) && options.of[AutomaLevelOption].exists(_.level >= 3) && has(options, Creatures).not).?(ErrorResult("Automa levels 3 and up need the Creatures module")) ||
                rankedCheck(factions, options) ||
                validateVictoryCards(factions, options) ||
                missing.any.?(WarningResult(missing./(factionName).mkString(", ") + " will get a free color")) ||
                tooManyBans(factions, options).?(WarningResult("The banned Development cards leave too few: some years will reveal fewer cards")) ||
                (factions.has(Automa).not && ExtraDevelopment.needsHorizons(options, factions.num, options.of[YearsOption].single./(_.years).|(YearsOption.standard.years))).?(WarningResult("Uncharted Horizons Development cards will be added, so the decks last with the extra card")) ||
                (options.has(TeamPlay) && teams.num == factions.num).?(WarningResult("Every player is on a team alone: a free-for-all")) |
                InfoResult("Northgard: Uncharted Lands")
            }

    // Cards banned one by one (BanDevelopment) leaving fewer Development cards than the years reveal
    def tooManyBans(factions : $[Faction], options : $[O]) : Boolean = options.of[BanDevelopment].any && {
        val years = options.of[YearsOption].single./(_.years).|(YearsOption.standard.years)
        val horizons = options.has(HorizonsDevelopments) || (factions.has(Automa).not && ExtraDevelopment.needsHorizons(options, factions.num, years))
        DevelopmentsChoice.total(options, factions.num, factions.has(Automa), 1, years) > (Cards.earlyCards ++ Cards.advancedCards ++ horizons.??(Cards.horizonsEarlyCards ++ Cards.horizonsAdvancedCards)).diff(BanDevelopment.cards(options)).num
    }

    // Alternative victory with chosen cards: exactly one Map Control card and two Wealth cards (three with teams)
    def validateVictoryCards(factions : $[Faction], options : $[O]) : |[ValidationResult] = if (options.has(AltVictoryChosen).not) None else {
        val chosen = options.of[VictoryCardOption]./(_.card)
        val maps = chosen.count(_.mapControl)
        val wealth = chosen.count(_.mapControl.not)
        val needed = (options.has(TeamPlay) || Module.teams.exists { case (m, n) => has(options, m) && factions.num == n }).?(3).|(2)
        (maps != 1 || wealth != needed).?(ErrorResult("Choose 1 Map Control card (" + maps + " chosen) and " + needed + " Wealth cards (" + wealth + " chosen)"))
    }

    // Team play: the players of each team, teams in the order of their letters (the same teams Game.team makes)
    def sides(factions : $[Faction], options : $[O]) : $[$[Faction]] =
        factions./(teamOf(factions, options, _)).distinct.sorted./(t => factions.%(teamOf(factions, options, _) == t))

    // f's team in team play: its TeamOption, else alternating by seat
    def teamOf(factions : $[Faction], options : $[O], f : Faction) : Int = options.of[TeamOption].find(_.clan == f)./(_.team).|(factions.indexOf(f) % 2)

    def factionName(f : Faction) = (f == Automa).?("Automa (solo)").|(f.name + (f == Lion).?(" Kingdom").|(" Clan"))
    // Random clans in the clan picker: one of the core clans, or one of all fourteen (a New Blood clan brings New Blood in)
    override def randomFactions = $(
        (Div("?".hlb.spn(styles.pickRandom), styles.pickRandomBox) ~ Div("Random".hlb) ~ Div("core seven".spn(xstyles.smaller85)), $(Bear, Boar, Goat, Raven, Snake, Stag, Wolf)),
        (Div("?".hlb.spn(styles.pickRandom), styles.pickRandomBox) ~ Div("Random".hlb) ~ Div("all fourteen".spn(xstyles.smaller85)), clans.but(Lion).but(Eagle))
    )
    override def randomName = "Random Clan"

    // The fan-made clans have their own section of the clan picker (2026-10-26): the Lion Kingdom, and Robotos's Dragon,
    // picked as its own clan (it was the setup option "Lower skill floor Dragon", DragonVariant)
    val fanClans : Elem = "Fan-made clans".txt
    // The prototype Eagle Clan (eagle.scala, 2026-12-12): the designers' unpublished clan, in a section of its own
    val prototypeClans : Elem = "Prototype content (unpublished)".txt
    override def factionGroup(f : Faction) = (f == Lion).?(fanClans).orElse((f == Eagle).?(prototypeClans))
    override def factionVariants = $(FactionVariant(Dragon, "Dragon Clan (variant)",
        Div(Image("clan-" + Dragon.style, styles.pickIcon)) ~ Div(Dragon.name.hlb) ~ Div("lower skill floor".spn(xstyles.smaller85)),
        Image("clan-" + Dragon.style, styles.menuIcon) ~ "Dragon Clan (variant)".spn(xstyles.bold),
        |(("i".txt, "Dragon Clan".hlb ~ ", lower skill floor variant", dragonVariantInfo)),
        |(fanClans), $(ModuleOption(DragonVariant))),
        // Robotos's border Bear (BearBorder, 2026-10-31)
        FactionVariant(Bear, "Bear Clan (variant)",
        Div(Image("clan-" + Bear.style, styles.pickIcon)) ~ Div(Bear.name.hlb) ~ Div("Kaija on a border".spn(xstyles.smaller85)),
        Image("clan-" + Bear.style, styles.menuIcon) ~ "Bear Clan (variant)".spn(xstyles.bold),
        |(("i".txt, "Bear Clan".hlb ~ ", Rough Border's Edition", bearBorderInfo)),
        |(fanClans), $(ModuleOption(BearBorder))))

    // Robotos's border Bear in the clan picker: its cards and board as a game with it has them
    def bearBorderInfo : $[Elem] = {
        val before = CardVersions.options
        CardVersions.options = before :+ ModuleOption(BearBorder)
        try {
            clanAbility(Bear) ++ $(HorizontalBreak) ++ warchiefInfo(Bear)
        }
        finally {
            CardVersions.options = before
        }
    }

    // Robotos's Dragon in the clan picker: its cards and board as a game with it has them
    def dragonVariantInfo : $[Elem] = {
        val before = CardVersions.options
        CardVersions.options = before :+ ModuleOption(DragonVariant)
        try {
            clanAbility(Dragon) ++ DragonVariant.about./(_.div(styles.menuText)) ++ $(HorizontalBreak) ++ warchiefInfo(Dragon)
        }
        finally {
            CardVersions.options = before
        }
    }

    // No clan colors here: colors belong to players and are chosen on the setup screen
    def factionElem(f : Faction) = factionName(f).txt
    // The rankings page has no players' colors to go by, so each clan shows in its own color there (styles.scala)
    override def rankingElem(f : Faction) = factionName(f).styled(f)
    // The rankings follow the video game's ranked play (asked for on 2026-11-19): its leagues (Wood to Rimesteel, 200 Glory
    // Points apart, new players in Stone at 300 GP) as rating bands 100 apart with Stone around the 1000 start, its player
    // ranks by wins, and its modes
    override def rankingTiers = $(
        RankingTier("Rimesteel", |(1350), "The very top", |("league-rimesteel")),
        RankingTier("Gemstone", |(1250), "Few get this far", |("league-gemstone")),
        RankingTier("Gold", |(1150), "Proven in many battles", |("league-gold")),
        RankingTier("Iron", |(1050), "Above the start", |("league-iron")),
        RankingTier("Stone", |(950), "Where everyone starts", |("league-stone")),
        RankingTier("Wood", None, "Below the start", |("league-wood")))
    // (the leagues' and ranks' icons are the video game's own, from its wiki: nort/tools/league-icons.py; 2026-12-18, asked for)
    override def rankingTitleIcon(title : String) : |[String] = |("rank-" + title.toLowerCase.replace(" ", ""))
    override def rankingTierWord = "League"
    override def rankingTitles = $("Villager" -> 0, "Warrior" -> 10, "Warchief" -> 25, "Thane" -> 50, "Jarl" -> 100, "King" -> 250, "High King" -> 500, "Norse God" -> 1000)
    override def rankingModes = true
    // The initial clan card and its two upgrades (the clan's i button shows them)
    override def factionNote(f : Faction) =
        if (f == Automa)
            HorizontalBreak ~ "The solo opponent from Uncharted Horizons: a neutral clan with two Leaders that plays by its own cards. Pick it and one clan.".txt
        else
            HorizontalBreak ~ $(0, 1, 2)./(n => Image(ClanCard(f, n).info.image, styles.menuCard)).merge
    // The browser tab's icon: the emblem of the player's clan, blinking while it is their turn, as in Root
    // (the clan whose turn it is for spectators); the Automa has no emblem
    override def glyph(f : Faction) : |[String] = (f != Automa).?("clan-" + f.style)
    override def glyph(g : G) : |[String] = g.highlight.current./~(glyph)
    override def glyph(g : G, f : Faction) : |[String] = glyph(f).%!(_ => g.highlight.faction.has(f) && hrf.HRF.uptime() / 1000 % 2 == 1)

    // The clan picker is a grid of emblems; the rest is behind each clan's i button
    override def factionTile(f : Faction) = |(
        if (f == Automa)
            Div("Automa".hlb) ~ Div("solo opponent".spn(xstyles.smaller85))
        else
            Div(Image("clan-" + f.style, styles.pickIcon)) ~ Div(f.name.hlb)
    )
    override def setupDesign = true
    override def factionsWord = "clans"
    override def setupRowsLabel = "Clans"
    override def factionRowIcon(f : Faction) : Elem = (f == Automa).?(Empty : Elem).|(Image("clan-" + f.style, styles.menuIcon))
    // Once picked, just the clan's emblem
    override def factionChosenElem(f : Faction) = (f == Automa).?(factionElem(f).spn(xstyles.bold)).|(Image("clan-" + f.style, styles.menuIcon) ~ factionElem(f).spn(xstyles.bold))

    // The clan picker's i button: the clan ability and the two clan upgrades (the clan cards), then the clan board with
    // the warchief's portrait and power, and the warchief's upgrade card (Warchiefs box)
    override def factionInfo(f : Faction) = |((
        "i".txt,
        factionName(f).hlb,
        if (f == Automa)
            $("The solo opponent from Uncharted Horizons: a neutral clan with two Leaders that plays by its own cards. Pick it and one clan.".txt.div(styles.menuText))
        else
            clanAbility(f) ++ $(HorizontalBreak) ++ warchiefInfo(f)
    ))

    // The clan's three clan cards, its ability and upgrades (also opened by tapping Kaija, High Tide and the other clan tokens on the map)
    def clanAbility(f : Faction) : $[Elem] = $(
        $(0, 1, 2)./(n => Image(ClanCard(f, n).info.image, styles.menuCard)).merge.div(styles.menuText),
        ("Clan ability: ".hl ~ ClanCard(f, 0).info.textElem ~ otherVersions(ClanCard(f, 0))).div(styles.menuText),
        (ClanCard(f, 1).name.hl ~ " (clan upgrade): " ~ ClanCard(f, 1).info.textElem ~ otherVersions(ClanCard(f, 1))).div(styles.menuText),
        (ClanCard(f, 2).name.hl ~ " (clan upgrade): " ~ ClanCard(f, 2).info.textElem ~ otherVersions(ClanCard(f, 2))).div(styles.menuText),
    ) ++ (f == Lion).$(
        // The fan-made Lion Kingdom has no printed clan board: its power and Chapel in words
        ("Clan power, Forts and Lords: ".hl ~ CombatText("3 Lord tokens. When you build a Defense Tower, put a Lord from your reserve on it. " + CardVersions.options.has(LordsInEveryFight).?("In every combat in a territory with your Lord, attacking or defending, against a clan or a creature, each Lord there adds 2 combat points.").|("When an enemy attacks a territory with your Lord, each Lord there adds 2 combat points to your defense.") + " Lords never move, never take casualties and are not units; a Lord goes back to your reserve when its tower is removed or you lose the territory.")).div(styles.menuText),
        ("Chapel: ".hl ~ ("you build Chapels instead of Carved Stones, on Carved Stone spaces. Each Chapel gives 1 " + CardVersions.options.has(LionFaith).?("Faith").|(CardVersions.options.has(LionChapelLore).?("lore").|("fame")) + " at harvest.").txt).div(styles.menuText),
    ) ++ (f == Lion && CardVersions.options.has(LionFaith)).$(
        ("Faith: ".hl ~ ("a fourth resource, only yours. Gain 1 Faith for each casualty your enemy suffers in a combat where your Lords or Hildegard fight. Your clan upgrades cost Faith instead of lore (Replace and Remove still cost lore). Faith is traded like the other resources and counts towards your final fame.").txt).div(styles.menuText),
    ) ++ (f == Lion).$(
        ("Fan-made, not part of the published game.".styled(xstyles.warning)).div(styles.menuText),
    ) ++ (f == Eagle).$(
        // The prototype Eagle Clan's power is on its board; the clan card's "adjacent neutral territory" as read here (RULES.md)
        ("Clan power: ".hl ~ "when you close your territory, collect 1 food. If any creature lair is present in it, you can collect 1 lore instead.".txt).div(styles.menuText),
        ("Eagle Clan card: ".hl ~ "the tile may go next to a neutral territory adjacent to one you control; closing it gives you its closing fame and your clan power, as if it were yours.".txt).div(styles.menuText),
        ("Prototype content: on the Kickstarter list but not in the published game, shared by the designers' side for feedback.".styled(xstyles.warning)).div(styles.menuText),
    ) ++ (f == Bear && CardVersions.options.has(ModuleOption(BearBorder))).$(
        // Robotos's border Bear: Kaija is a token on a border
        ("Clan power, Kaija: ".hl ~ "Kaija is a token, not a unit, and never lies in a territory. Before resolving one of your clan cards (not Borgild's Shield), you may place it on a regular border between a territory you control and an adjacent territory. Every clan, you too, treats that border as Rough; a clan may discard any 1 resource to cross it as a regular border for the rest of a Move action.".txt).div(styles.menuText),
        ("Robotos's fan-made variant (Rough Border's Edition), not part of the published game.".styled(xstyles.warning)).div(styles.menuText),
    )

    // A card's text in the other editions (CardVersions in editions.scala), under its text in the one in play
    def otherVersions(c : Card) : Elem = CardVersions.others(c)./{ case (edition, info) => Break ~ (edition + ": ").hl.spn(xstyles.smaller85) ~ info.textElem.spn(xstyles.smaller85) }.merge

    // The clan's warchief: board, power and upgrade card (also opened by tapping the warchief on the map)
    def warchiefInfo(f : Faction) : $[Elem] = $(
        ("Warchief: ".hl ~ Warchief.name(f).hlb).div(styles.menuText),
        Image(Warchief.board(f), styles.menuBoard),
        ("Warchief power: ".hl ~ CombatText(Warchief.power(f))).div(styles.menuText),
        Image(ClanCard(f, 3).info.image, styles.menuWarchiefCard),
        (ClanCard(f, 3).name.hl ~ " (warchief upgrade): " ~ ClanCard(f, 3).info.textElem).div(styles.menuText),
    )

    // Images shown in the menus, before the game's assets are loaded
    override def menuImages = (
        (clans./~(f => $(0, 1, 2, 3)./(n => ClanCard(f, n).printed.image)) ++ CardVersions.all./(_.info.image).%(_.startsWith("card-clan-")))./(i => i -> ("/hrf/webp2/nort/images/card/clan/" + i.drop("card-clan-".length) + ".webp")) ++
        clans./(f => ("clan-" + f.style) -> ("/hrf/webp2/nort/images/clan/" + f.style + ".webp")) ++
        clans./(f => ("board-" + f.style) -> ("/hrf/webp2/nort/images/expansion/board/" + Warchief.boardFile(f) + ".webp")) ++
        Warchief.printedBoards./(f => ("board-" + f.style + "-print") -> ("/hrf/webp2/nort/images/expansion/board/" + Warchief.printedFile(f) + ".webp")) ++
        $("board-dragon-variant" -> "/hrf/webp2/nort/images/expansion/board/dragon-variant.webp") ++
        $("board-bear-border" -> "/hrf/webp2/nort/images/expansion/board/bear-border.webp") ++
        $("board-lion-faith" -> "/hrf/webp2/nort/images/expansion/board/lion-faith.webp") ++
        // The combat icons in rules text (CombatText), and the icons in the Tutorial's lessons
        $("axe", "skull", "food", "wood", "lore", "faith", "fame", "harvest", "winter", "confirm", "cancel")./(i => ("ui-" + i) -> ("/hrf/webp2/nort/images/ui/" + i + ".webp")) ++
        // The Tutorial's lessons: the blue starting cards, the buildings, the phases aid and the starting tile
        $("recruit", "move", "explore", "build", "feast")./(n => ("card-start-blue-" + n) -> ("/hrf/webp2/nort/images/card/start/blue-" + n + (n == "feast").??("-1") + ".webp")) ++
        Building.all./(b => b.image -> ("/hrf/webp2/nort/images/token/building/" + b.image.drop("building-".length) + ".webp")) ++
        $("phases")./(n => ("card-aid-" + n) -> ("/hrf/webp2/nort/images/card/aid-" + n + ".webp")) ++
        $("tile-start" -> "/hrf/webp2/nort/images/tile/start.webp")
    ).toMap

    def createGame(factions : $[Faction], options : $[O]) = new Game(factions, options)

    // Hard: BotHard (bot-hard.scala); the Automa plays by its own cards
    // Robotos: the Hard bot, cheating (robotos.scala)
    def getBots(f : Faction) = (f == Automa).?($("Easy")).|($("Easy", "Hard", "Robotos"))

    // Discord LFG games (good-game/Lfg.scala, /northgard; 2026-11-21): the site's defaults for four players, without the clans' colors
    // and teams (the server gives each clan picked on Join its seat's color, as the setup screen does), and two to six players
    override def lfgOptions : $[O] = {
        val four = clans.take(4)
        (mandatoryFor(4, four) ++ completeSaved(4, four, defaultsFor(4, four))).distinct.%{ case _ : ColorOption | _ : TeamOption => false ; case _ => true }
    }
    override def lfgPlayers = $(2, 3, 4, 5, 6)

    override def botOptions(seating : $[Faction], bots : Map[Faction, String]) =
        seating.%(f => bots.get(f).has("Robotos") && f != Automa)./(RobotosOption(_)) ++ seating.%(f => bots.contains(f) && f != Automa)./(BotClanOption(_))

    def getBot(f : Faction, b : String) = (f, b) match {
        case (f : Faction, "Hard") if f != Automa => new BotHard(f)
        case (f : Faction, "Robotos") if f != Automa => new BotRobotos(f)
        case (f : Faction, _) => new BotXX(f)
    }

    def defaultBot(f : Faction) = "Easy"

    override def turnReason(g : G, f : Any, actions : $[Any]) : String = TurnReasons.of(g, f, actions)
    override def jests(g : G) = Jests.report(g, f => turnSeat(g, f))

    def writeFaction(f : Faction) = f.short
    def parseFaction(s : String) : |[Faction] = factions.%(_.short == s).single

    // Options are stored space-separated (saved setup, the online game's "options" line), so they are written without spaces:
    // ColorOption(Bear, Red) became two words and every color was lost
    def writeOption(o : O) = Serialize.write(o).replace(" ", "")
    // The halves of a color written with a space, in games created before that fix, are dropped: those games keep their colors by seat
    def parseOption(s : String) =
        if (s.startsWith("ColorOption(") && s.endsWith(")").not || (s.endsWith(")") && PlayerColor.all.exists(c => s == c.name + ")")))
            $
        else
            $(options.find(o => writeOption(o) == s) || options.find(o => o.toString == s) | (UnknownOption(s)))

    def parseAction(s : String) : Action = Serialize.parseAction(s)
    def writeAction(a : Action) : String = Serialize.write(a)

    val start = StartAction(gaming.version)

    // Images are in webp2/nort/images/; the green starting cards are the blue ones with the ribbon recoloured to the printed green; there are no orange ones, so orange uses the yellow ones
    val assets =
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "card/start", "card-start-", "webp")(
        PlayerColor.all./~(c => $("recruit", "move", "explore", "build", "feast")./(n => ImageAsset(c.id + "-" + n, c.cards + "-" + n + (n == "feast").??("-1"))))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "card/clan", "card-clan-", "webp")(
        (Cards.clan.values.$.flatten ++ CardVersions.all./(_.info))./(_.image).%(_.startsWith("card-clan-"))./(_.drop("card-clan-".length)).distinct./(ImageAsset(_))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "card/dev", "card-dev-", "webp")(
        Cards.developments.keys.$./(ImageAsset(_))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "card/achievement", "card-achievement-", "webp")(
        Cards.achievements.keys.$./(ImageAsset(_))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Creatures), "card/creature", "card-creature-", "webp")(
        Creature.all./(c => ImageAsset(c.token.drop("creature-".length)))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Creatures) && has(options, Wilderness), "card/creature", "card-creature-", "webp")(
        Creature.expansion./(c => ImageAsset(c.token.drop("creature-".length)))
    ) ::
    // Wastelands: its creatures, Hrimgandr and Jötunn Blainn
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(DarkVaettirOption), "card/creature", "card-creature-", "webp")(
        Creature.darkVaettir./(c => ImageAsset(c.token.drop("creature-".length)))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Wastelands), "card/creature", "card-creature-", "webp")(
        (Creature.waste :+ Creature.hrimgandr)./(c => ImageAsset(c.token.drop("creature-".length))) :+ ImageAsset("blainn")
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "card", "card-", "webp")(
        $(ImageAsset("unrest"))
    ) ::
    // The Automa's cards (Solo module)
    ConditionalAssetsList((factions : $[F], options : $[O]) => factions.has(Automa), "card/automa", "card-automa-", "webp")(
        1.to(15).$./(n => ImageAsset("%02d".format(n))) ++ $(ImageAsset("reference-1"), ImageAsset("reference-2"))
    ) ::
    // Uncharted Horizons: the Event cards and the Alternative victory cards
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, EventsModule), "card/event", "card-event-", "webp")(
        EventCard.all./(c => ImageAsset(c.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, VictoryModule), "card/victory", "card-victory-", "webp")(
        VictoryCard.all./(c => ImageAsset(c.id)) ++ $(ImageAsset("building-ownership-9"))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "tile", "tile-", "webp")(
        Tiles.all.diff(Tiles.environment).diff(Tiles.wastelands).diff(Tiles.central).diff(Tiles.beach).diff(Tiles.horizons)./(t => ImageAsset(t.id))
    ) ::
    // Training Fields: the Action cards in each player color, and their backs
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(TrainingFieldsOption), "card/training", "training-", "webp")(
        PlayerColor.all./~(c => (Drill.all./(_.id) :+ "back")./(n => ImageAsset(c.id + "-" + n)))
    ) ::
    // Training Fields: the back of the tiles still face down
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(TrainingFieldsOption), "tile", "tile-", "webp")(
        $(ImageAsset("back"))
    ) ::
    // PC version: the fog of war's colour, an image and not a canvas, over a tile not seen at all, or a whole tile when an
    // area's fog (a canvas) couldn't be drawn (fogImage in ui.scala)
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, PCVersion), "tile", "tile-", "webp", lossless = true)(
        $(ImageAsset("fog"))
    ) ::
    // The shape of each area, tinted on the map with the colour of the player who controls it
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "tile/mask", "mask-", "webp")(
        Tiles.all.diff(Tiles.environment).diff(Tiles.wastelands).diff(Tiles.central).diff(Tiles.beach).diff(Tiles.horizons)./~(t => t.areas./(a => ImageAsset(t.id + "-" + a.id)))
    ) ::
    // Uncharted Horizons' map tiles
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(HorizonsTiles), "tile", "tile-", "webp")(
        Tiles.horizons./(t => ImageAsset(t.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(HorizonsTiles), "tile/mask", "mask-", "webp")(
        Tiles.horizons./~(t => t.areas./(a => ImageAsset(t.id + "-" + a.id)))
    ) ::
    // Sea: the Beach tiles and the Raid cards
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Sea), "tile", "tile-", "webp")(
        Tiles.beach./(t => ImageAsset(t.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Sea), "tile/mask", "mask-", "webp")(
        Tiles.beach./~(t => t.areas./(a => ImageAsset(t.id + "-" + a.id)))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Sea), "card/raid", "card-raid-", "webp")(
        RaidCard.all./(c => ImageAsset(c.id))
    ) ::
    // Wilderness: the Environment tiles
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Wilderness) || options.has(WildLakeCentral) || options.has(RandomAnyCentral) || has(options, PCVersion), "tile", "tile-", "webp")(
        Tiles.environment./(t => ImageAsset(t.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Wilderness) || options.has(WildLakeCentral) || options.has(RandomAnyCentral) || has(options, PCVersion), "tile/mask", "mask-", "webp")(
        Tiles.environment./~(t => t.areas./(a => ImageAsset(t.id + "-" + a.id)))
    ) ::
    // Wastelands: the Environment and central tiles
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Wastelands), "tile", "tile-", "webp")(
        (Tiles.wastelands ++ Tiles.central)./(t => ImageAsset(t.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Wastelands), "tile/mask", "mask-", "webp")(
        (Tiles.wastelands ++ Tiles.central)./~(t => t.areas./(a => ImageAsset(t.id + "-" + a.id)))
    ) ::
    // The clan boards (clan power, warchief and power), shown below the Lore Tree; loaded when shown
    // the clan emblems without their gold ring, for My Online Games (overviewOf) and, ringed in the player's color, the player panels' names
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "overview", "", "webp")(
        clans./(f => ImageAsset("overview-clan-" + f.style))
    ) ::
    // the Rankings' league and rank icons (nort/tools/league-icons.py); loaded only by the Rankings page, from its own sources
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "ranking", "", "webp", lzy = Laziness.OnDemand)(
        $("wood", "stone", "iron", "gold", "gemstone", "rimesteel")./(n => ImageAsset("league-" + n)) ++
        $("villager", "warrior", "warchief", "thane", "jarl", "king", "highking", "norsegod")./(n => ImageAsset("rank-" + n))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "expansion/board", "board-", "webp", lzy = Laziness.OnDemand)(
        mmm.clans./(f => ImageAsset(f.style, Warchief.boardFile(f))) ++
        Warchief.printedBoards./(f => ImageAsset(f.style + "-print", Warchief.printedFile(f))) :+
        // Robotos's Dragon variant (DragonVariant)
        ImageAsset("dragon-variant") :+
        // Robotos's border Bear (BearBorder)
        ImageAsset("bear-border") :+
        // The Lion Kingdom's board with Faith (LionFaith)
        ImageAsset("lion-faith")
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "token/unit", "unit-", "webp")(
        PlayerColor.all./(c => ImageAsset(c.id, "unit-" + c.id))
    ) ::
    // The second warrior figure (the old warchief figure; Warchief.warrior)
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "token/unit", "warchief-", "webp")(
        PlayerColor.all./(c => ImageAsset(c.id, "warchief-" + c.id))
    ) ::
    // The Lion Kingdom's two warrior figures (Warchief.warrior)
    $("sword", "bow")./(k => ConditionalAssetsList((factions : $[F], options : $[O]) => factions.has(Lion), "token/unit", "lion-" + k + "-", "webp")(
        PlayerColor.all./(c => ImageAsset(c.id, "lion-" + k + "-" + c.id))
    )) :::
    // The Lion Kingdom's Faith (LionFaith)
    ConditionalAssetsList((factions : $[F], options : $[O]) => factions.has(Lion), "ui", "ui-", "webp")(
        $(ImageAsset("faith"))
    ) ::
    // The Automa's Leaders
    ConditionalAssetsList((factions : $[F], options : $[O]) => factions.has(Automa), "token/unit", "leader-", "webp")(
        $(1, 2)./~(l => PlayerColor.all./(c => ImageAsset(l + "-" + c.id, "leader-" + l + "-" + c.id)))
    ) ::
    // The warchiefs as portraits (core clans) or pawns (New Blood, and Horse's Brok) in each player color (Warchief.figure); only the clans in play
    (Warchief.portraits ++ Warchief.pawns).flatMap(f => (f.style +: (f == Horse).$("brok")).map(n => ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Warchiefs) && factions.has(f), "token/unit", "chief-" + n + "-", "webp")(
        PlayerColor.all./(c => ImageAsset(c.id, "chief-" + n + "-" + c.id))
    ))) :::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "token", "token-", "webp")(
        $(ImageAsset("kaija"), ImageAsset("scorched-earth"))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Wastelands), "token", "token-", "webp")(
        $(ImageAsset("blainn"), ImageAsset("wood"))
    ) ::
    // Clan Fame upgrades: Goat's sheep, Eagle's Boneyard token
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, FameUpgradesModule) || options.has(ModuleOption(PCVersion)), "token", "token-", "webp")(
        $(ImageAsset("sheep"), ImageAsset("boneyard"))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(DarkVaettirOption), "token/creature", "creature-", "webp")(
        Creature.darkVaettir./(c => ImageAsset(c.token.drop("creature-".length)))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Wastelands), "token/creature", "creature-", "webp")(
        (Creature.waste :+ Creature.hrimgandr)./(c => ImageAsset(c.token.drop("creature-".length)))
    ) ::
    // The Lion Kingdom (fan content): the Lord token, the Chapel, and the alternative starting cards
    ConditionalAssetsList((factions : $[F], options : $[O]) => factions.has(Lion), "token", "token-", "webp")(
        $(ImageAsset("lord"))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => factions.has(Lion), "token/building", "building-", "webp")(
        $(ImageAsset(Chapel.image.drop("building-".length)))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => factions.has(Lion), "card/start", "card-start-", "webp")(
        PlayerColor.all./~(c => $("adventure", "toil", "prey")./(n => ImageAsset(c.id + "-" + n, c.cards + "-" + n)))
    ) ::
    // New Blood: Brundr and Kaelinn, the High Tide tokens, the Ancestral Equipment tokens
    ConditionalAssetsList((factions : $[F], options : $[O]) => factions.exists(NewBlood.clans.has), "token", "token-", "webp")(
        $(ImageAsset("lynx"), ImageAsset("high-tide"), ImageAsset("pyre")) ++ 1.to(7).$./~(n => $(ImageAsset("ox-" + n), ImageAsset("ox-back-" + n)))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Creatures), "token/creature", "creature-", "webp")(
        Creature.all./(c => ImageAsset(c.token.drop("creature-".length)))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, Creatures) && has(options, Wilderness), "token/creature", "creature-", "webp")(
        Creature.expansion./(c => ImageAsset(c.token.drop("creature-".length)))
    ) ::
    // The Tutorial's lessons, opened in its practice game
    ConditionalAssetsList((factions : $[F], options : $[O]) => options.has(TutorialOption), "card", "card-aid-", "webp", lzy = Laziness.OnDemand)(
        $(ImageAsset("phases", "aid-phases"))
    ) ::
    // The clan emblems (the clan picker's), for the tab's icon (glyph)
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "clan", "clan-", "webp")(
        clans./(f => ImageAsset(f.style))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "token/building", "building-", "webp")(
        Building.all./(b => ImageAsset(b.image.drop("building-".length)))
    ) ::
    // Minerals module (fan content): the Mine and the mineral icons
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, MineralsModule), "token/building", "building-", "webp")(
        $(ImageAsset(Mine.image.drop("building-".length)))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, MineralsModule), "ui", "ui-", "webp")(
        Mineral.all./(m => ImageAsset(m.name.toLowerCase))
    ) ::
    // PC version (fan content): the Town Hall and the upgraded Town Hall (nort/tools/town-hall.py)
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, PCVersion), "token/building", "building-", "webp")(
        $(ImageAsset("town-hall"), ImageAsset("town-hall-upgraded"))
    ) ::
    // Military paths module (fan content): the MXP icon, the Leadership path's bodyguard figure and the Guardian path's Militia
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, MilitaryModule), "ui", "ui-", "webp")(
        $(ImageAsset("mxp"))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, MilitaryModule), "token/unit", "bodyguard-", "webp")(
        PlayerColor.all./(c => ImageAsset(c.id, "bodyguard-" + c.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => has(options, MilitaryModule), "token/unit", "militia-", "webp")(
        PlayerColor.all./(c => ImageAsset(c.id, "militia-" + c.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "ui", "ui-", "webp")(
        (1.to(99).map(n => ImageAsset("label-" + n)) ++ 1.to(15).map(n => ImageAsset("count-" + n)) ++ 1.to(30).map(n => ImageAsset("order-" + n)) ++ 1.to(15).map(n => ImageAsset("strength-" + n)) ++ 1.to(40).map(n => ImageAsset("spot-" + n))).toList :+ ImageAsset("target") :+ ImageAsset("lore") :+ ImageAsset("food") :+ ImageAsset("wood") :+ ImageAsset("fame") :+ ImageAsset("confirm") :+ ImageAsset("cancel") :+ ImageAsset("rotate-left") :+ ImageAsset("rotate-right") :+ ImageAsset("unit") :+ ImageAsset("unit-supply") :+ ImageAsset("card-draw") :+ ImageAsset("card-hand") :+ ImageAsset("card-played") :+ ImageAsset("card-discard") :+ ImageAsset("first-player") :+ ImageAsset("bot") :+ ImageAsset("axe") :+ ImageAsset("skull") :+ ImageAsset("harvest") :+ ImageAsset("winter") :+ ImageAsset("ship")
    ) ::
    $

    // Map display settings, chosen by each player under "Interface" (like Root's Clearing Rule)
    override def settingsList = super.settingsList ++ $(ShowTerritoryColor, CustomTerritoryColor, FightsTerritoryColor, HideTerritoryColor) ++ TerritoryOpacity.all ++ $(ShowBorderColor, HideBorderColor, CompactPanels, StackedPanels, ReverseStackedPanels, ShowCombatReport, SkipCombatReport, ShowClanPowerReport, SkipClanPowerReport, ShowPassScreen, NoPassScreen, ShowCardPreview, NoCardPreview)
    override def settingsDefaults = super.settingsDefaults ++ $(ShowTerritoryColor, ShowBorderColor, StackedPanels, ShowCombatReport, ShowClanPowerReport, ShowPassScreen, ShowCardPreview) ++ PlayerColor.all./(TerritoryOpacity(_, 50))
}


// The combat report after each fight (CombatReportAction in map.scala): shown, to be tapped OK, or skipped (tapped OK
// for the player by the UI, ask in ui.scala; like Root's Ambush! setting). Every report stays in the log either way
trait CombatReportSetting extends hrf.Setting with OneOfGroup {
    val group = "Combat Report"
}

case object ShowCombatReport extends CombatReportSetting {
    val valueOn = "Show".hlb
}

case object SkipCombatReport extends CombatReportSetting {
    val valueOn = "Skip".hlb
}

// The clan power report (ClanPowerReportAction in map.scala): shown, to be tapped, or skipped (tapped for the player by
// the UI, ask in ui.scala), like the Combat Report setting
trait ClanPowerReportSetting extends hrf.Setting with OneOfGroup {
    val group = "Clan Power Report"
}

case object ShowClanPowerReport extends ClanPowerReportSetting {
    val valueOn = "Show".hlb
}

case object SkipClanPowerReport extends ClanPowerReportSetting {
    val valueOn = "Skip".hlb
}

// Local games with more than one human player: a "Pass to <clan>" screen hides the action pane (hand and choices) and
// the clan's fame whenever another player on the device is asked, until that player taps it (ask in ui.scala), like Root's
trait PassScreenSetting extends hrf.Setting with OneOfGroup {
    val group = "Pass and Play"
}

case object ShowPassScreen extends PassScreenSetting {
    val valueOn = "Pass Screen".hlb ~ " (Local Games: Hand Hidden Until the Next Player Taps)".hl
}

case object NoPassScreen extends PassScreenSetting {
    val valueOn = "Off".hlb
}

// Hovering a card that can be chosen shows it large (CardPreview in ui.scala; mouse only), or not
trait CardPreviewSetting extends hrf.Setting with OneOfGroup {
    val group = "Card Preview"
}

case object ShowCardPreview extends CardPreviewSetting {
    val valueOn = "On Hover".hlb ~ " (Cards You Can Choose, Mouse Only)".hl
}

case object NoCardPreview extends CardPreviewSetting {
    val valueOn = "Off".hlb
}

// Territories tinted with their controller's colour (gray when invaded and pink during a fight are kept with Fights Only)
trait TerritoryColorSetting extends hrf.Setting with OneOfGroup {
    val group = "Territory Color"
}

case object ShowTerritoryColor extends TerritoryColorSetting {
    val valueOn = "Show".hlb
}

// Like Show, with the opacity of each colour set by the player (the rows below it, shown only when this is picked)
case object CustomTerritoryColor extends TerritoryColorSetting {
    val valueOn = "Custom".hlb
}

case object FightsTerritoryColor extends TerritoryColorSetting {
    val valueOn = "Fights Only".hlb
}

case object HideTerritoryColor extends TerritoryColorSetting {
    val valueOn = "Hide".hlb
}

// How strongly each player colour tints its territories, 0 to 100 percent (50 by default)
case class TerritoryOpacity(color : PlayerColor, percent : Int) extends hrf.CompactSetting with OneOfGroup {
    val group = color.name + " Territories"
    val valueOn = (percent + "%").hlb
    override def visible(selected : $[BaseOption]) = selected.has(CustomTerritoryColor)
    // The six rows fold under one Territory Opacity heading (hrf.ui.Folds)
    override def fold = |("Territory Opacity")
    override def foldSummary = color.name ~ " " ~ valueOn
}

object TerritoryOpacity {
    val all : $[TerritoryOpacity] = PlayerColor.all./~(c => 0.to(100, 10).toList./(TerritoryOpacity(c, _)))
}


// The border dashes of closed territories that give fame, in their controllers' colours
trait BorderColorSetting extends hrf.Setting with OneOfGroup {
    val group = "Fame Borders"
}

case object ShowBorderColor extends BorderColorSetting {
    val valueOn = "Show".hlb
}

case object HideBorderColor extends BorderColorSetting {
    val valueOn = "Hide".hlb
}


// The player panels' numbers: beside their icons, each icon above its number, or each number above its icon
trait PanelLayoutSetting extends hrf.Setting with OneOfGroup {
    val group = "Player Panels"
}

case object CompactPanels extends PanelLayoutSetting {
    val valueOn = "Compact".hlb
}

case object StackedPanels extends PanelLayoutSetting {
    val valueOn = "Stacked".hlb
}

case object ReverseStackedPanels extends PanelLayoutSetting {
    val valueOn = "Reverse Stacked".hlb
}
