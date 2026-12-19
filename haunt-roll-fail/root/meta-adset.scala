package root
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
import hrf.options._

import root.elem._

import helper.&


case class IncludeFaction(faction : Faction) extends GameOption with ToggleOption {
    // the fan factions in a folded section of their own, like the picker's
    val group = Meta.fun.has(faction).?("Available Fan Factions").|("Available Factions")
    override def fold = Meta.fun.has(faction).?("root.Available Fan Factions")
    val valueOn = faction.elem
    // the fan, playtest and mirror factions' ? (who made it, what it does)
    override val explain = FanInfo.about(faction)
}

object MetaAdset extends MetaGame {
    val gaming = root.gaming

    type F = PlayerN

    def tagF = implicitly

    val name = "root-adset"
    val label = "Root: Advanced Setup"

    override def settingsList = Meta.settingsList
    override def settingsDefaults = Meta.settingsDefaults
    override def gameSettings(options : $[O]) = Meta.gameSettings(options)
    override def settingsMoves = Meta.settingsMoves

    override val about = Meta.about

    override def settingsKey = Meta.settingsKey

    override def translation(settings : $[hrf.Setting]) = Meta.translation(settings)

    override def setupDesign = true
    override def menuImages = Meta.menuImages
    override def setupRowsLabel = "Players"
    override def optionTile(o : O) = o match {
        case IncludeFaction(f) => Meta.factionTile(f)
        case AdsetBotOption(f) => Meta.factionTile(f)
        case _ => None
    }
    override def seatingNote(selected : $[O]) : Elem = selected.has(SeatingRandom).?("Seats are drawn at random when the game starts.".txt : Elem).|("Seats are in the order listed.".txt)

    val factions = $(PlayerN(1), PlayerN(2), PlayerN(3), PlayerN(4), PlayerN(5), PlayerN(6), PlayerN(7), PlayerN(8))

    val minPlayers = 2

    // the Doomed Expansion's factions and Re-Imaginings last (2026-11-17); the draw keeps out sets that can't play together
    val realFactions = Meta.official ++ $(NB) ++ $(XC) ++ $(CUv2) ++ $(FH) ++ $(LDvE) ++ $(TC) ++ $(KD) ++ AdvancedSetup.doomed

    // not in the pool by default: Vagabond, Negabond and the fan factions
    val defaultFactions = realFactions.diff($(VB, NB, XC, CUv2, FH)).diff(AdvancedSetup.doomed)

    val options = Meta.options

    // the Clockwork bots (Law of Root A.3), each with its difficulty and traits, shown once picked (optionShown)
    val bots = Clockwork.all./(AdsetBotOption)

    override def optionsFor(n : Int, l : $[F]) = Meta.optionsFor(n, realFactions) ++ Meta.adsetOnly ++ bots ++ Meta.clockworkOptions(Clockwork.all)

    override val hiddenOptions = Meta.hiddenOptions
        .diff($(SeatingGiven, SeatingRandom))
        .diff(realFactions./(IncludeFaction))
        .appended(RandomCharacter)
        .appendedAll($(AdSetBuffOn, AdSetBuffOff, SetupTypeCorners, SetupTypeHomelands))

    // Advanced Setup always has its setup buffs and Homelands setup (2026-10-31), so they aren't choices here
    override def mandatoryFor(n : Int, l : $[F]) = Meta.newGame ++ $(KnavesCaptainsInDraft, AdSetBuffOn, SetupTypeHomelands)

    override def completeSaved(n : Int, l : $[F], options : $[O]) = Meta.settlingOn(Meta.autoHitsOn(Meta.randomOfficial(options).diff(Meta.retired).diff(RulesVersion.implied).diff($(AdSetBuffOff, SetupTypeCorners))))

    override def groupInfo(o : O) = Meta.groupInfo(o)
    override def optionShown(o : O, selected : $[O]) = o match {
        case CWDifficultyOption(f, _) => selected.has(AdsetBotOption(f))
        case CWTraitOption(f, _) => selected.has(AdsetBotOption(f))
        case FullyCooperative => selected.of[AdsetBotOption].any
        case _ => Meta.optionShown(o, selected)
    }

    override def optionPages(n : Int, l : $[F]) : $[$[GameOption]] = Meta.optionPages(n, realFactions) match {
        case first :: rest => (first ++ Meta.adsetOnly) +: rest :+ (bots ++ Meta.clockworkOptions(Clockwork.all))
        case pages => pages
    }

    override def startOptions(options : $[O]) : $[O] = Meta.startOptions(options)

    override def defaultsFor(n : Int, l : $[F]) = $(
        RankedGame,
        SeatingRandom,
        FactionSeatingRandom,
        RandomOfficialMap,
        AllRandomClearings,
        SquiresDeck,
        AdSetBuffOn,
        SetupTypeHomelands,
        SetupOrderReverse,
        CardDraftFive,
        InsurgentLockOn,
        AutoHitsAssignmentMode,
        KnavesCaptainsInDraft,
        FolkHeroCharacter,
        RandomCharacter,
        MountainSuitedLandmark,
        DeepWoodsSettling,
        WastelandsWater,
        NoHirelings
    ) ++ defaultFactions./(IncludeFaction) ++ Meta.hirelings./(IncludeHireling) ++ Clockwork.all./(CWDifficultyOption(_, CWDefault))

    // Two presets, as in the standard setup (2026-10-31)
    override def presetsFor(n : Int, l : $[F]) = $(
        ("Site Defaults".spn, $, $),
        ("Official".hl ~ " Rules", $(
            AllRandomClearings,
            SquiresDeck,
        ), $),
    )

    override def presetsInfo(n : Int, l : $[F]) = $(
        $(
            "Puts every option back to what the site starts with:",
            &("Random Official".hh ~ " map, ") ~ &("All Random".hh ~ " clearings, ") ~ &("Map Default".hh ~ " landmarks (on " ~ "Mountain".styled(Fox) ~ " a random suited one), ") ~ &("Squires and Disciples".hh ~ " deck, ") ~ &("Auto Assign Hits".hh ~ " (no " ~ "Bluff Mode".hh ~ "), ") ~ &("no hirelings, ") ~ &("and every faction in the draft") ~ " " ~ &("but the " ~ "Vagabond".styled(VB) ~ " and the fan factions."),
        ),
        $(
            "The rules as Leder Games prints them:",
            &("All Random".hh ~ " clearings") ~ " " ~ &("and the " ~ "Squires and Disciples".hh ~ " deck."),
            "Nothing else changes.",
        ),
    )

    override val indistinguishableFactions : Boolean = true
    override val gradualFactions : Boolean = true

    // Quick Game is the site's defaults with random factions (as Northgard's): each option at random, retired ones too, took up to
    // a minute to settle and made games that couldn't start
    override def quickOptions = Map()

    val quickMin = 4
    val quickMax = 4

    override val quickFactions = factions.take(4)

    def randomGameName() = {
        val n = $("Power", "Victory", "Glory", "Destiny", "Might", "Fight", "Right", "Betrayal", "Wood", "Land", "Air", "Ground", "War", "Dominance", "Wind", "Struggle", "Upheaval", "Control", "Command", "Conquest", "Movement", "Revolution", "Season").shuffle
        val c = $("for", "against", "versus", "through", "and", "of", "in", "as").shuffle
        n.head + " " + c.head + " " + n.last
    }

    def validateFactionCombination(factions : $[F]) = InfoResult("")

    // the factions the draft can draw: those picked, but for any whose bot plays (AdsetBotOption)
    def draftable(options : $[O]) = {
        val keys = options.of[AdsetBotOption]./(_.f.clashKey)
        realFactions.%(f => options.has(IncludeFaction(f)) && (f.clashKey.in(keys).not || f.is[Hero]))
    }

    def validateFactionSeatingOptions(factions : $[F], options : $[O]) =
        (if (factions.num + options.of[AdsetBotOption].num > 8)
            ErrorResult("At most eight players and bots")
        else
        if (draftable(options).num < factions.num)
            ErrorResult("Not enough factions selected")
        else
        if (draftable(options).num < factions.num + 1)
            WarningResult("Not enough factions selected")
        else
            InfoResult("")) && Meta.rankedCheck($, options) && options.has(RankedGame).??{
                val missing = draftMissing(options)
                missing.any.?(ErrorResult("A ranked game needs every official faction in the draft. Missing: " + missing./(_./(_.name).mkString(" or ")).mkString(", ") + ". Add " + (missing.num > 1).?("them").|("it") + ", or pick Unranked"))
            }

    // RANKED DRAFTS (owner, 2026-12-01): a ranked game's draft pool holds every official faction (Meta.official and Meta.homeland),
    // the Knaves of the Deepwood or the Vagabond being enough of those two, as the rules let a game have one or the other (both, or
    // a second Vagabond, still count); fan factions are never official. Each group needs one of its factions in the pool
    val draftNeeds : $[$[Faction]] = (Meta.official ++ Meta.homeland).diff($(VB, KD))./(f => $(f)) :+ $[Faction](KD, VB)
    def draftMissing(options : $[O]) : $[$[Faction]] = draftNeeds.%(_.exists(f => options.has(IncludeFaction(f))).not)
    override def rankingNeeds : $[$[O]] = draftNeeds./(_./(f => IncludeFaction(f) : O))

    def factionName(f : F) = f.name
    def factionElem(f : F) = f.name.hh

    override def glyph(g : G) : Option[String] = Meta.glyph(g)
    override def glyph(g : G, f : F) : Option[String] = Some(f)./~(g.ptf.get)./~(f => Some(f.style + "-glyph").%!(_ => g.highlightFaction.has(f) && hrf.HRF.uptime() / 1000 % 2 == 1))

    // the bots picked (AdsetBotOption) join the seats as players of their own; a faction whose bot plays isn't drawn (Clockwork.adsetPool)
    def createGame(factions : $[F], options : $[O]) = new Game(factions ++ options.of[AdsetBotOption]./(_.f), options.of[IncludeFaction]./(_.faction), options)

    // The site's tournament (root/tournament.scala): Advanced Setup with the tournament draft, which picks the deck, the map and
    // the Mountain's landmark in the game, and the official factions but the Vagabond (2026-11-20)
    override def tournament = |(name)
    override def tournamentOptions : $[O] = {
        val four = factions.take(4)
        (mandatoryFor(4, four) ++
            defaultsFor(4, four).notOf[MapOption].notOf[DeckOption].notOf[ClearingsOption].notOf[LandmarksOption].notOf[IncludeFaction].notOf[IncludeHireling].but(DeepWoodsSettling).but(WastelandsWater) ++
            $(AllRandomClearings, MountainSuitedLandmark, TournamentDraft, TournamentCapitalists, TournamentFiveDecks) ++
            (Meta.official.but(VB) ++ $(LDvE, TC, KD))./(IncludeFaction)
        ).distinct
    }

    // Discord LFG games (good-game/Lfg.scala): the site's defaults, as New Online Game starts with them for four players
    override def lfgOptions : $[O] = {
        val four = factions.take(4)
        (mandatoryFor(4, four) ++ completeSaved(4, four, defaultsFor(4, four))).distinct
    }

    // Discord setup (good-game/Lfg.scala): two to six players, with at least as many factions in the draft as players
    override def lfgPlayers = $(2, 3, 4, 5, 6)
    override def lfgNeed = |(("IncludeFaction(", 0))

    // the seat that drafted the faction asked (P1, P2...), as the lobby's "user" lines name the seats; a seat still drafting is asked itself
    override def turnSeat(g : G, f : Any) : String = f match {
        case p : PlayerN => writeFaction(p)
        case f : Faction => g.ftp.get(f).collect { case p : PlayerN => writeFaction(p) }.|(f.short)
        case _ => ""
    }

    // Rankings: the Root ladder, each faction's side given to the seat that drafted it
    override def ranking = Meta.ranking
    override def rankingStart = Meta.rankingStart
    override def rankingSides(g : G, winners : $[Any]) = Meta.rankSides(g, winners)./{ case (l, w) => (l./~(f => g.ftp.get(f))./~(_.as[PlayerN]), w) }
    override def rankingSeat(g : G, f : F) = g.ptf.get(f)./~(c => Meta.rankSeat(g, c))
    // the games list (overview in meta.scala): the map, then the factions once drafted
    override def overviewIcons = Meta.overviewIcons
    override def overview(g : G) = Meta.overviewOf(g)
    override def status(g : G) = Meta.statusOf(g, f => turnSeat(g, f))
    // games started before RankedFullDraft keep counting as they did (owner: new games only)
    override def rankingFan(g : G) = Meta.rankFan(g) || g.players.of[Clockwork].any || (g.options.has(RankedFullDraft) && draftMissing(g.options).any)
    override def rankingUnapproved(o : O) = Meta.rankingUnapproved(o)
    override def rankingDraft(g : G) = Meta.rankDraft(g)
    override def rankingSetup(g : G) = Meta.rankSetup(g)

    def getBots(f : F) = $("None")

    override def defaultBot(f : PlayerN) = "None"

    def getBot(f : F, b : String) = new BotAdset(f)

    // the Clockwork bots seated beside the players (AdsetBotOption): their few questions are answered by the game's own bot
    override def builtInBot(g : G, f : Any) = f.as[Clockwork]./(f => new BotXX(f))

    override def turnReason(g : G, f : Any, actions : $[Any]) : String = TurnReasons.of(g, f, actions)
    override def jests(g : G) = Jests.report(g, f => turnSeat(g, f))

    def writeFaction(f : F) = f.short
    def parseFaction(s : String) = factions.%(_.short == s).single

    def writeOption(o : O) = o.toString
    def parseOption(s : String) = Meta.parseOption(s)

    def parseAction(s : String) : Action = Serialize.parseAction(s)
    def writeAction(a : Action) : String = Serialize.write(a)

    val start = StartAction(gaming.version)

    override val path = "root"

    override val intLinks = $(("Root: Standard Setup".spn -> "root"), ("Root: Mirror".spn -> "root-mirror"))

    override val extLinks = Meta.extLinks

    override def bodyFont = Meta.bodyFont

    val assets = Meta.assets./(m => ConditionalAssetsList((factions : $[F], options : $[O]) => m.condition(Meta.factions, options), m.path, m.prefix, m.ext, m.lzy, m.scale, m.lossless)(m.list))

    override def deferrable(a : ConditionalAssetsList) = Meta.mapPaths.has(a.path)

}
