package cycladesle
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
    val gaming = cycladesle.gaming

    type F = Faction

    def tagF = implicitly

    val name = "cycladesle"
    val label = "Cyclades: Legendary Edition"

    val factions = Faction.all

    val minPlayers = 3

    val options = $[O](TeamsOption, FourMetropolisesOption) ++ hiddenOptions

    // the Tutorial's practice game (tutorial.scala)
    override def hiddenOptions = $[O](TutorialOption, OfferingTrack)

    // every new game, the Discord's too
    override def mandatoryFor(n : Int, l : $[F]) = $[O](OfferingTrack)
    override def lfgOptions = $[O](OfferingTrack)

    // The menu's "Tutorial" (tutorial.scala; 2026-12-05): lessons on the rules and on the site, then a practice game as Blue
    // against the Red and Green Easy bots with a tip for every choice
    override def tutorialAbout = Tutorial.about
    override def tutorialLessons = Tutorial.lessons
    override def tutorialGame = |((Tutorial.seating, Tutorial.bots, Tutorial.options))

    // the Discord bot's /cyclades, edition Legendary Edition (good-game/Lfg.scala, cycladesLE): 3 to 5, each on their own
    override def lfgPlayers = $(3, 4, 5)

    val quickMin = 3
    val quickMax = 5

    override val about = $[Elem](
        "Cyclades: Legendary Edition".hlb ~ " by Bruno Cathala and Ludovic Maublanc, illustrated by Miguel Coimbra, published by The Crowdfunding Agency and Matagot (2023).",
        "3 to 5 players each on their own, or teams of two: 4 colours (also the 2-player game, each player playing a team) or 6. The art is from the Tabletopia room of the Legendary Edition; Purple's pieces are Blue's, recoloured.",
    )

    override def howToPlayLinks = $[(Elem, String)](
        ("Cyclades: Legendary Edition".hh ~ " on BoardGameGeek, with its rulebook") -> "https://boardgamegeek.com/boardgame/360297/cyclades-legendary-edition",
    )

    override def howToPlay = $[(Elem, $[Elem])](
        ("The rules".txt, $[Elem](
            "The rules are the Legendary Edition's rulebook's: this site keeps to them for you, offering only the moves they allow. " ~ "Tutorial".hh ~ " on this menu teaches them, with a practice game. Where they leave room, the choices made here are in the game's RULES notes.",
            "Each cycle: collect your income, make offerings to the gods (Apollo is free), keep your Creature miniatures for a Priestess each, then act with your god. The first to 3 Metropolises at the end of a cycle wins; ties go to the most GP.",
            "Team play".hh ~ " (an option in Local Game and Play Online): 4 or 6 colours in teams of two, the 1st and 3rd colours against the 2nd and 4th (with 6: 1st and 4th, 2nd and 5th, 3rd and 6th). Teammates share their GP (10 to start), can't attack each other, may move through each other's areas paying for each area, and build a Metropolis as soon as the team has all four kinds of building. For " ~ "2 players".hh ~ ", pick 4 colours and Team play: each player plays both colours of a team.",
        )),
        ("Starting a game".txt, $[Elem](
            "Quick Game".hh ~ " starts at once against Normal bots (Easy bots are in Local Game and Play Online).",
            "Local Game".hh ~ " lets you pick 3 to 6 colours and make each one a person or a bot; people take turns on this device.",
            "Play Online".hh ~ " makes a game with a link for each player, so everyone plays from their own device, whenever they like.",
        )),
        ("Making your moves".txt, $[Elem](
            "When it's your turn, your choices are listed in the action pane, and the land and sea areas they concern are outlined on the map.",
            "Tap a choice in the list, or tap an outlined area on the map. If it has several choices, they open over the map: pick one, or Cancel.",
            "Offerings are made in two steps: tap a god, then the GP to offer.",
            "Moving Troops is done in steps: where from, where to, then the units to take, then Move.",
            "Zoom the map with the mouse wheel or by pinching, and drag it to look around.",
        )),
        ("Seeing what's going on".txt, $[Elem](
            "The player panels show each player's GP, Priestesses, Philosophers, Fleets, Troops, Heroes, buildings and Metropolises; the panel under them shows the cycle, the gods and offerings, the Creature track and the Hero track.",
            "Tap a Creature or a Hero anywhere to see its card large; tap again to close it.",
        )),
        ("Undo, replays and help".txt, $[Elem](
            "Tap a line in the log to see the game as it was then: from there you can replay the game from that point, or undo back to it.",
            "Interface".hh ~ ", in the bar at the bottom of the screen, has the display settings, " ~ "Report a Bug".hh ~ " sends a report to the site, and " ~ "Main Menu".hh ~ " goes back to this menu.",
        )),
    )

    def randomGameName() = {
        val n = $("Legends", "Heroes", "Oracles", "Triremes", "Hoplites", "Temples", "Offerings", "Krakens", "Priestesses", "Metropolises").shuffle
        val c = $("for", "against", "versus", "through", "and", "of", "in", "as").shuffle
        n.head + " " + c.head + " " + n.last
    }

    def validateFactionCombination(factions : $[Faction]) = None ||
        (factions.num < 3).?(ErrorResult("Select at least three players")) ||
        (factions.num > 6).?(ErrorResult("Max six colours")) |
        InfoResult("Cyclades: Legendary Edition")

    def validateFactionSeatingOptions(factions : $[Faction], options : $[O]) = None ||
        (factions.num == 6 && options.has(TeamsOption).not).?(ErrorResult("Six colours play in teams: turn on Team play")) ||
        (options.has(TeamsOption) && factions.num != 4 && factions.num != 6).?(ErrorResult("Team play is for 4 or 6 colours")) ||
        (options.has(FourMetropolisesOption) && options.has(TeamsOption).not).?(ErrorResult("4 Metropolises is for team play")) ||
        options.has(TeamsOption).?(InfoResult("Teams: " + factions.take(factions.num / 2).zip(factions.drop(factions.num / 2))./{ case (a, b) => a.name + " and " + b.name }.mkString(", "))) |
        InfoResult("Cyclades: Legendary Edition")

    def factionName(f : Faction) = f.name
    def factionElem(f : Faction) = f.name.styled(f)

    override def setupDesign = true
    override def factionsWord = "players"
    override def setupRowsLabel = "Players"
    override def menuImages = Faction.all./(f => ("menu-" + f.id) -> ("/hrf/webp2/cycladesle/images/piece/troop-" + f.id + ".webp")).toMap ++
        // the gods' heads and the buildings in the Tutorial's lessons, under their game asset names
        (God.tiles :+ Apollo)./(g => ("god:head-" + g.id) -> ("/hrf/webp2/cycladesle/images/god/head-" + g.id + ".webp")).toMap ++
        (Building.all./(_.id) :+ "metropolis")./(b => ("building:" + b) -> ("/hrf/webp2/cycladesle/images/building/" + b + ".webp")).toMap
    override def factionTile(f : Faction) = |(Div(Image("menu-" + f.id, ExternalStyle("setup-emblem"), "")) ~ Div(f.name.hlb))
    override def factionRowIcon(f : Faction) : Elem = Image("menu-" + f.id, ExternalStyle("setup-row-emblem"), "")
    override def factionChosenElem(f : Faction) = factionRowIcon(f) ~ factionElem(f).spn(xstyles.bold)

    override def glyph(f : F) : |[String] = |("piece:troop-" + f.id)
    override def glyph(g : G) : |[String] = Option(g.current)./~(glyph)
    override def glyph(g : G, f : F) : |[String] = glyph(f).%!(_ => g.highlightFaction.has(f) && hrf.HRF.uptime() / 1000 % 2 == 1)

    def createGame(factions : $[Faction], options : $[O]) = new Game(factions, options)

    def getBots(f : Faction) = $("Normal", "Easy")

    def getBot(f : Faction, b : String) = b match {
        case "Easy" => new BotXX(f)
        case _ => new BotNormal(f)
    }

    def defaultBot(f : Faction) = "Normal"

    def writeFaction(f : Faction) = f.short
    def parseFaction(s : String) : |[Faction] = factions.%(_.short == s).single

    def writeOption(o : O) = o.toString
    def parseOption(s : String) = options.%(o => o.toString == s)

    def parseAction(s : String) : Action = Serialize.parseAction(s)
    def writeAction(a : Action) : String = Serialize.write(a)

    val start = StartAction(gaming.version)

    val assets =
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "", "", "webp")(
        ImageAsset("prosperity") ::
    $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => factions.num <= 3, "", "", "webp")(ImageAsset("map-6") :: $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => factions.num == 4, "", "", "webp")(ImageAsset("map-8") :: $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => factions.num >= 5, "", "", "webp")(ImageAsset("map-10") :: $) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "piece", "piece:", "webp")(
        Faction.all./~(f => $("troop", "fleet", "territory")./(n => ImageAsset(n + "-" + f.id))) :+ ImageAsset("mercenary")
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "god", "god:", "webp")(
        God.tiles./~(g => $(ImageAsset(g.id), ImageAsset(g.id + "-down"), ImageAsset("head-" + g.id))) ++ $(ImageAsset("apollo"), ImageAsset("head-apollo"))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "building", "building:", "webp")(
        (Building.all./(_.id) :+ "metropolis")./(ImageAsset(_))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "creature", "creature:", "webp")(
        Creature.all./(c => ImageAsset(c.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "figure", "figure:", "webp")(
        Creature.all.%(_.figure)./(c => ImageAsset(c.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "hero", "hero:", "webp")(
        Hero.all./(h => ImageAsset(h.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "herofig", "herofig:", "webp")(
        Hero.all./(h => ImageAsset(h.id))
    ) ::
    ConditionalAssetsList((factions : $[F], options : $[O]) => true, "card", "card:", "webp")(
        $(ImageAsset("priestess"), ImageAsset("philosopher"))
    ) ::
    $
}
