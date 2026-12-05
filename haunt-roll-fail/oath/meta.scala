package oath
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
    val gaming = oath.gaming

    type F = Faction

    def tagF = implicitly

    val name = "oath"
    val label = "Oath: New Foundations"

    // not listed on the main menu yet: /play/oath only (HANDOFF.md)
    override val underConstruction = true

    // seats are lineages (colors), not factions to pick
    val factions = Faction.all

    val minPlayers = 2

    val options = $[O]()

    val quickMin = 2
    val quickMax = 4

    override val about = $[Elem](
        "Oath".hlb ~ " with the " ~ "New Foundations".hlb ~ " expansion, by Cole Wehrle, published by Leder Games and Buried Giant Studios.",
        "The first game of a Chronicle: everyone an Exile, no Empire.",
    )

    def randomGameName() = {
        val n = $("Oaths", "Exiles", "Relics", "Banners", "Visions", "Bandits", "Warbands", "Secrets", "Sites", "Usurpers").shuffle
        val c = $("for", "against", "versus", "through", "and", "of", "in", "as").shuffle
        n.head + " " + c.head + " " + n.last
    }

    def validateFactionCombination(factions : $[Faction]) = None ||
        (factions.num < 2).?(ErrorResult("Select at least two lineages")) ||
        (factions.num > 6).?(ErrorResult("Max six lineages")) |
        InfoResult("Oath: New Foundations")

    def validateFactionSeatingOptions(factions : $[Faction], options : $[O]) = InfoResult("Oath: New Foundations")

    def factionName(f : Faction) = f.name
    def factionElem(f : Faction) = f.name.styled(f)

    override def factionsWord = "lineages"

    def createGame(factions : $[Faction], options : $[O]) = new Game(factions, options)

    def getBots(f : Faction) = $("Easy")

    def getBot(f : Faction, b : String) = new BotXX(f)

    def defaultBot(f : Faction) = "Easy"

    def writeFaction(f : Faction) = f.short
    def parseFaction(s : String) : |[Faction] = factions.%(_.short == s).single

    def writeOption(o : O) = o.toString
    def parseOption(s : String) = options.%(o => o.toString == s)

    def parseAction(s : String) : Action = Serialize.parseAction(s)
    def writeAction(a : Action) : String = Serialize.write(a)

    val start = StartAction(gaming.version)

    // the card art, cut from the Tabletop Simulator sheets by tools/oath-art.py; loaded as cards come up
    val assets = ConditionalAssetsList((factions : $[F], options : $[O]) => true, "card", "card:", lzy = Laziness.OnDemand)(
        CardData.all.%(i => Cards.hasArt(i.id))./(i => ImageAsset(i.id.toLowerCase, i.id))
    ) :: $
}
