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


// Game setup options, chosen on the setup screen after the clans

// Each clan's player color; picking a color takes it away from any other clan
case class ColorOption(clan : Faction, color : PlayerColor) extends GameOption {
    val group = (clan.name + " Clan color").txt
    def valueOn = color.elem
    override def forcedOff(all : $[BaseOption]) = all.of[ColorOption].%(o => o != this && (o.clan == clan || o.color == color))
}

object ColorOption {
    val all : $[ColorOption] = Meta.factions./~(f => PlayerColor.all./(c => ColorOption(f, c)))
}

// Team play, picked above the clan picker (Meta.pickerModes): each player is on the team of its TeamOption, chosen on its row of
// the setup screen; any split of the players into two or more teams. The team modules below are what games made before used
case object TeamPlay extends GameOption {
    val group = "Game type".txt
    def valueOn = "Teams".hlb
}

// A clan's team in team play: 0 is Team A, 1 Team B, and so on; picking a team takes the clan off its old one
case class TeamOption(clan : Faction, team : Int) extends GameOption {
    val group = (clan.name + " Clan team").txt
    def valueOn = ("Team " + TeamOption.letter(team)).hl
    override def forcedOff(all : $[BaseOption]) = all.of[TeamOption].%(o => o != this && o.clan == clan)
}

object TeamOption {
    def letter(team : Int) = "ABCDEF".charAt(team).toString
    val all : $[TeamOption] = Meta.factions./~(f => $(0, 1, 2, 3, 4, 5)./(TeamOption(f, _)))
}

// A clan played by the "Robotos" bot, which cheats (robotos.scala): no Winter costs, creatures ignore it, one more
// unit with every Recruit. Not on the setup screen: the game gets it for each clan set to "Bot / Robotos"
// (Meta.botOptions, called by startGame in hrf.scala), so every client and every replay plays by the same rules
case class RobotosOption(clan : Faction) extends GameOption {
    val group = "Robotos".txt
    def valueOn = (clan.name + " Clan").txt
}

object RobotosOption {
    val all : $[RobotosOption] = Meta.factions./(RobotosOption(_))
}

// The same for a seat of an Adset game (adset.scala), whose clan is known only once it is drafted:
// the clan the seat picks plays by the Robotos rules (game.cheaters)
case class RobotosSeatOption(seat : Seat) extends GameOption {
    val group = "Robotos".txt
    def valueOn = seat.name.txt
}

object RobotosSeatOption {
    val all : $[RobotosSeatOption] = MetaAdset.factions./(RobotosSeatOption(_))
}

// A clan (or Adset seat) played by any bot, Easy, Hard or Robotos. Hidden, added by Meta.botOptions like Robotos, so the
// Hard bots can tell the human players apart (game.human): they break creature movement ties towards them
case class BotClanOption(clan : Faction) extends GameOption {
    val group = "Bots".txt
    def valueOn = (clan.name + " Clan").txt
}

object BotClanOption {
    val all : $[BotClanOption] = Meta.factions./(BotClanOption(_))
}

case class BotSeatOption(seat : Seat) extends GameOption {
    val group = "Bots".txt
    def valueOn = seat.name.txt
}

object BotSeatOption {
    val all : $[BotSeatOption] = MetaAdset.factions./(BotSeatOption(_))
}

// The Automa's difficulty (Solo module): 1, the player also wins with four closed territories with large buildings;
// 3 and up need the Creatures module; from 4, the Automa draws one more card each year per level above 3
case class AutomaLevelOption(level : Int) extends GameOption with OneOfGroup with ImportantOption {
    val group = "Automa difficulty".txt
    override def fold = |("Automa difficulty")
    def valueOn = ("Level " + level).hlb
    override def decorate(e : Elem) = e ~ (level match {
        case 1 => " (or four closed territories with large buildings)"
        case 3 => " (Creatures module)"
        case n if n >= 4 => " (Creatures module, " + (n - 3) + " more card" + (n > 4).??("s") + ")"
        case _ => ""
    }).spn
    override val explain = $(
        "Level 1: win with four closed territories each with a large building, or with more fame than the Automa after the last year.",
        "Level 2: win with more fame after the last year. Level 3: the same with the " ~ "Creatures".hl ~ " module. Level 4 and up: the Automa draws one more card each year per level above 3.",
    )
}

object AutomaLevelOption {
    val all = 1.to(6).$./(AutomaLevelOption(_))
}

// Number of years; developments revealed scale with it (Game.earlyPerPlayer, Game.advancedPerPlayer)
case class YearsOption(years : Int) extends GameOption with OneOfGroup with ImportantOption {
    val group = "Game length".txt
    override def fold = |("Game length")
    def valueOn = years.hlb ~ " years"
    override def decorate(e : Elem) = e ~ (years == 7).?(" (standard)".spn).|(Empty) ~ (years == 10).?(" (long variant)".spn).|(Empty)
    override val explain = $(
        "The standard game lasts " ~ 7.hl ~ " years: " ~ 2.hl ~ " Early and " ~ 4.hl ~ " Advanced Development cards per player, the Achievement cards in the last year.",
        "The rulebook's long variant lasts " ~ 10.hl ~ " years, with " ~ 3.hl ~ " Early and " ~ 6.hl ~ " Advanced cards per player, and is usually played with " ~ "Fame victory only".hl ~ ".",
        "Other lengths are not in the rulebook. One Development card per player is revealed each year except the last; about a third of them are Early cards.",
    )
}

object YearsOption {
    val all : $[YearsOption] = 5.to(10).$./(YearsOption(_))
    val standard = YearsOption(7)
}

// VICTORY CONDITIONS: one of the four ways to win, then (Alternative victory) the mode and, if chosen by hand, the cards
trait VictoryChoice extends GameOption with OneOfGroup with ImportantOption {
    val group = "Victory conditions".txt
    override def fold = |("Victory conditions")
}

// The core rules: three closed territories each with a large building at the end of a year, otherwise the most fame
case object StandardVictory extends VictoryChoice {
    def valueOn = "Three territories with large buildings, or fame".txt
    override val explain = $(
        "The core rules: a player who controls three closed territories, each with a large building, wins at the end of a year.",
        "Otherwise the player with the most fame wins at the end of the last year.",
    )
}

case object FameOnly extends VictoryChoice {
    def valueOn = "Fame victory only".txt
    override val explain = $(
        "Only fame counts, at the end of the last year; three closed territories with large buildings don't win.",
        "The rulebook suggests it for the " ~ 10.hl ~ "-year game.",
    )
}

// Uncharted Horizons' Alternative victory conditions with the cards drawn at random, as the rulebook says
case object AltVictoryRandom extends VictoryChoice {
    def valueOn = "Alternative victory, random cards".txt
    override def decorate(e : Elem) = e ~ " " ~ "(Uncharted Horizons)".spn(xstyles.smaller85)
    override val explain = VictoryModule.about ++ $("One Map Control card and two Wealth cards (three with teams) are drawn at random at setup, as in the rulebook.".txt)
}

// The same with the cards chosen below (VictoryCardOption); Meta.validateFactionSeatingOptions checks their number
case object AltVictoryChosen extends VictoryChoice {
    def valueOn = "Alternative victory, chosen cards".txt
    override def decorate(e : Elem) = e ~ " " ~ "(Uncharted Horizons)".spn(xstyles.smaller85)
    override val explain = VictoryModule.about ++ $("Choose exactly one Map Control card and two Wealth cards (three with teams) below.".txt)
}

// PC version only (2026-11-11): the last clan or team with its Town Hall wins, whenever that is; nothing else wins, and after
// the last year the game goes on year after year (PCExpansion). No longer offered (Meta.retired): Domination is one of the Fan
// victories since 2026-11-12, beside the other victory conditions (DominationVictory); the games that picked it keep it
case object DominationOnly extends VictoryChoice {
    def valueOn = "Domination victory only".txt
    override def decorate(e : Elem) = e ~ " " ~ "(PC version)".spn(xstyles.smaller85)
    override val explain = $(
        "Only for the " ~ "PC version".hl ~ ": the last clan (or team) that still has its " ~ "Town Hall".hl ~ " wins.",
        "Fame and three closed territories with large buildings don't win, and after the last year the game goes on year after year until one is left.",
    )
    override def required(all : $[BaseOption]) = $($(ModuleOption(PCVersion)))
}

object VictoryChoice {
    val alternative : $[VictoryChoice] = $(AltVictoryRandom, AltVictoryChosen)
}

// The Alternative victory mode
case class VictoryModeOption(jarl : Boolean) extends GameOption with ImportantOption {
    val group = "Victory conditions".txt
    override def fold = |("Victory conditions")
    def valueOn = jarl.?("Jarl: all three cards").|("Thane: Map Control and one Wealth card").txt
    override val explain = $("Needs " ~ "Alternative victory".hl ~ ". Thane is the default. With teams, a team needs every card in both modes.")
    override def required(all : $[BaseOption]) = VictoryChoice.alternative./(o => $[BaseOption](o))
    override def forcedOff(all : $[BaseOption]) = $(VictoryModeOption(jarl.not))
}

// An Alternative victory card chosen by hand
case class VictoryCardOption(card : VictoryCard) extends GameOption with ToggleOption with ImportantOption {
    val group = "Victory conditions".txt
    override def fold = |("Victory conditions")
    def valueOn = (card.mapControl.?("Map Control: ").|("Wealth: ").spn(xstyles.smaller85) ~ card.name.txt)
    override def decorate(e : Elem) = e ~ VictoryExpansion.needsCreatures(card).?(" (Creatures module)".spn(xstyles.smaller85)).|(Empty)
    override val explain = $(card.name.hl ~ ": " ~ card.info.textElem, "Needs " ~ "Alternative victory, chosen cards".hl ~ ".")
    override def required(all : $[BaseOption]) = $($[BaseOption](AltVictoryChosen) ++ VictoryExpansion.needsCreatures(card).$(ModuleOption(Creatures)))
}

object VictoryCardOption {
    val all : $[VictoryCardOption] = VictoryCard.all./(VictoryCardOption(_))
}

// FAN VICTORIES: ways to win from fan-made rules, under Fan content (2026-11-12; trade, knowledge and the video game's other
// victories are to come). Each adds to the Victory conditions picked above, unless its own rules say otherwise. A fan-made module
// that is a victory goes in FanVictories.modules; a plain option extends FanVictory
object FanVictories {
    val group = "Fan victories"
    val modules : $[Module] = $(FameGainsModule)
}

trait FanVictory extends GameOption with ImportantOption {
    val group = FanVictories.group.txt
    override def fold = |(FanVictories.group)
}

// Domination (PC version): the last clan (or team) still holding its Town Hall wins at once, beside the other victory conditions
// (2026-11-12: "Don't limit Domination victory to Domination victory only"). In PC version games with the hidden
// PCDominationChoice every new game gets, only this option makes the last one standing win; older ones always did
case object DominationVictory extends FanVictory with ToggleOption {
    def valueOn = "Domination victory".txt
    override def decorate(e : Elem) = e ~ " " ~ "(PC version)".spn(xstyles.smaller85)
    override val explain = $(
        "Needs the " ~ "PC version".hl ~ ": the last clan (or team) that still has its " ~ "Town Hall".hl ~ " wins at once.",
        "The Victory conditions picked above still win too. Without it, a clan that ends a year without its Town Hall is still out, but the last one left doesn't win until the game ends.",
    )
    override def required(all : $[BaseOption]) = $($(ModuleOption(PCVersion)))
}

// Every new game (mandatoryFor): the PC version's last clan standing wins only with DominationVictory
case object PCDominationChoice extends GameOption with ToggleOption {
    val group = "Fan victories".txt
    def valueOn = "Last clan holding its Town Hall wins only with Domination victory".txt
}

// WARCHIEF EXPANSION: the whole expansion (ModuleOption(Warchiefs)), only its third clan upgrade cards (WarchiefCards),
// or only its warchiefs (WarchiefPawns); at most one of the three. "Warchiefs module" until Robotos asked for its name (2026-10-26)
object WarchiefsChoice {
    val group = "Warchief expansion".txt
    def all : $[GameOption] = $(ModuleOption(Warchiefs), WarchiefCards, WarchiefPawns)
    def others(o : BaseOption) : $[BaseOption] = all.%(_ != o)
}

// Each clan's warchief upgrade card (its third clan upgrade card, all 14 clans) without the warchiefs, which the rulebook allows
case object WarchiefCards extends GameOption with ToggleOption {
    val group = WarchiefsChoice.group
    def valueOn = "Warchief upgrade cards only".txt
    override val explain = $(
        "Each clan gets its warchief upgrade card, a third clan upgrade card (Egil's Fury, Brand's Bravery, Borgild's Shield, ...), but no warchief.",
        "Borgild's Shield then ignores its Kaija and Borgild part.",
    )
    override def forcedOff(all : $[BaseOption]) = WarchiefsChoice.others(this)
}

// The warchiefs (pawns and powers) without the warchief upgrade cards; Meta.has counts it as the Warchiefs module
case object WarchiefPawns extends GameOption with ToggleOption {
    val group = WarchiefsChoice.group
    def valueOn = "Warchief pawns only".txt
    override val explain = $(
        CombatText("Each clan gets its warchief: a unit worth 2 combat points with a power of its own (see the Warchief button when picking clans)."),
        "No warchief upgrade cards: every clan has its usual two clan upgrades.",
    )
    override def forcedOff(all : $[BaseOption]) = WarchiefsChoice.others(this)
}

// Leaves the Development cards whose effect is to draw cards out of the decks (Game: ShuffledEarlyAction, ShuffledAdvancedAction).
// Cards that only draw 1 besides another effect (Negociation, Spy, Ancestral Curse, Veiled Threats) stay
case object NoDrawDevelopments extends GameOption with ToggleOption {
    val group = "Development cards".txt
    def valueOn = "Ban card draw developments".txt
    override val explain = $(
        "Removes the " ~ NoDrawDevelopments.cards.num.hl ~ " Development cards that draw cards: " ~ NoDrawDevelopments.cards./(_.info.name).mkString(", ").hl ~ ".",
        "Cards that draw 1 besides another effect (Negociation, Spy, Ancestral Curse, Veiled Threats) stay in. With six players in a long game fewer Development cards may be revealed.",
    )

    lazy val cards : $[Card] = (Cards.early ++ Cards.advanced).%((_, info) => info.effect.is[DrawEffect]).lefts./(Development(_))
}

// Leaves Defensive Strategy (an Advanced Development card that cancels another player's card) out of the decks
// (Game: ShuffledEarlyAction, ShuffledAdvancedAction)
case object NoDefensiveStrategy extends GameOption with ToggleOption {
    val group = "Development cards".txt
    def valueOn = "Ban Defensive Strategy".txt
    override val explain = $(
        "Removes " ~ "Defensive Strategy".hl ~ " from the Development cards, so no card played can be cancelled.",
    )

    val cards : $[Card] = $(Development("defensive-strategy"))
}

// Development cards left out of the decks one by one (asked for on 2026-10-21: Future Sight, Market Place,
// "any cards you want"); Game: ShuffledEarlyAction, ShuffledAdvancedAction
case class BanDevelopment(id : String) extends GameOption with ToggleOption {
    val group = "Ban Development cards".txt
    override def fold = |("Ban Development cards")
    def info = Cards.developments(id)
    def valueOn = info.name.txt
    override def decorate(e : Elem) = e ~ " " ~ BanDevelopment.deck(id).spn(xstyles.smaller85)
    override val explain = $(info.name.hl ~ ": " ~ info.textElem)
}

object BanDevelopment {
    val all : $[BanDevelopment] = (Cards.early ++ Cards.advanced ++ Cards.horizonsEarly ++ Cards.horizonsAdvanced).lefts./(BanDevelopment(_))

    def horizons(id : String) = (Cards.horizonsEarly ++ Cards.horizonsAdvanced).lefts.has(id)

    def deck(id : String) = (Cards.early ++ Cards.horizonsEarly).lefts.has(id).?("(Early").|("(Advanced") + horizons(id).??(", Uncharted Horizons") + ")"

    // Every card the setup leaves out: the two ban options and the cards banned one by one
    def cards(options : $[BaseOption]) : $[Card] =
        options.has(NoDrawDevelopments).??(NoDrawDevelopments.cards) ++ options.has(NoDefensiveStrategy).??(NoDefensiveStrategy.cards) ++ options.of[BanDevelopment]./(o => Development(o.id))
}

// DEVELOPMENT CARDS EACH YEAR: one per player (the rules), one more (suggested by Marzaus for two players on 2026-10-19, for every
// player count by the owner on 2026-10-20), or one fewer from year 2 on, "hard mode" (2026-10-22). Game.devsIn; not offered
// against the Automa (optionsFor in meta.scala). Games made before the choice have none of these, or ExtraDevelopment.
// Marzaus's two variants are listed under Fan content as toggles, each turning the other off (2026-10-26); the rules'
// NormalDevelopments, once the third choice of a "Development cards each year" section, is hidden and kept for the games that have it
trait DevelopmentsChoice extends GameOption with ToggleOption {
    val group = "Fan content".txt
    override def fold = |("Fan content")
    override def forcedOff(all : $[BaseOption]) = all.of[DevelopmentsChoice].but(this)
}

case object NormalDevelopments extends DevelopmentsChoice {
    def valueOn = "Development cards: one per player".txt
    override val explain = $(
        "The rules: each year as many Development cards are revealed as there are players.",
    )
}

// One more Development card revealed each year than there are players; the one left after everyone passes is discarded
case object ExtraDevelopment extends DevelopmentsChoice {
    def valueOn = "Development cards: one extra each year".txt
    override val explain = $(
        "Fan-made variant by Marzaus. Each year one more Development card is revealed than there are players (" ~ 3.hl ~ " in a two-player game), so the last player to pass still has a choice. The card left over is discarded.",
        "When the decks can't last every year (six players in a long game), the " ~ "Uncharted Horizons Development cards".hl ~ " are added.",
    )

    // The core Development cards left after the bans can't give one more card than the players every year but the last:
    // the Uncharted Horizons ones join in (Game.horizonsDevelopments; told on the setup screen, validateFactionSeatingOptions)
    def needsHorizons(options : $[BaseOption], players : Int, years : Int) : Boolean =
        options.has(ExtraDevelopment) && options.has(HorizonsDevelopments).not &&
            (players + 1) * (years - 1) > (Cards.earlyCards ++ Cards.advancedCards).diff(BanDevelopment.cards(options)).num
}

// One fewer Development card than there are players from the second year on: the last player to pass gets none
case object FewerDevelopments extends DevelopmentsChoice {
    def valueOn = "Development cards: one fewer after year 1 (hard mode)".txt
    override val explain = $(
        "Fan-made variant by Marzaus. Year " ~ 1.hl ~ " reveals one Development card per player. From year " ~ 2.hl ~ " on, one fewer is revealed than there are players, so the last player to pass gets none.",
    )
}

object DevelopmentsChoice {
    val all : $[DevelopmentsChoice] = $(NormalDevelopments, ExtraDevelopment, FewerDevelopments)

    // The two offered under Fan content
    val fan : $[DevelopmentsChoice] = $(ExtraDevelopment, FewerDevelopments)

    // Development cards revealed in a year (not the last, which reveals the Achievements)
    def in(options : $[BaseOption], players : Int, automa : Boolean, year : Int) : Int =
        if (automa) players
        else if (options.has(ExtraDevelopment)) players + 1
        else if (options.has(FewerDevelopments) && year > 1) players - 1
        else players

    // Development cards revealed in the years from..until (until excluded)
    def total(options : $[BaseOption], players : Int, automa : Boolean, from : Int, until : Int) : Int =
        (from until until)./(in(options, players, automa, _)).sum
}

// One more Achievement card than there are players is revealed in the last year (Game: ShuffledAchievementsAction);
// the one left over after everyone has passed is set aside
case object ExtraAchievement extends GameOption with ToggleOption {
    val group = "Development cards".txt
    def valueOn = "One more Achievement card".txt
    override val explain = $(
        "Reveals one more " ~ "Achievement".hl ~ " card than there are players in the last year, so the last player to pass still has a choice. The card nobody takes is set aside.",
    )
}

// Uncharted Horizons' 5 Early and 8 Advanced Development cards and 2 Achievement cards, shuffled into their decks
// (Game: ShuffledEarlyAction, ShuffledAdvancedAction, ShuffledAchievementsAction; effects in horizon-devs.scala)
case object HorizonsDevelopments extends GameOption with ToggleOption {
    val group = "Development cards".txt
    def valueOn = "Uncharted Horizons Development cards".txt
    override val explain = $(
        "Shuffles the " ~ 13.hl ~ " Development cards of Uncharted Horizons into the decks: Early " ~ Cards.horizonsEarly.rights./(_.name).mkString(", ").hl ~ "; Advanced " ~ Cards.horizonsAdvanced.rights./(_.name).mkString(", ").hl ~ ".",
        "The Achievement cards " ~ "Mountaineer".hl ~ " (2 fame per territory with a Rough border) and " ~ "Sailor".hl ~ " (2 fame per open territory) join the Achievements.",
        "As many Development cards are revealed as usual; there are just more to draw from.",
    )
}

// Each player's three starting tiles are one from a food, a wood and a lore pile (the group's house rule, asked for
// by the owner on 2026-10-19, who picked three piles over redrawing; MapExpansion.dealStart). Listed under Fan content (2026-11-02;
// it was a "Map tiles" section after Card edition)
case object BalancedStartTiles extends GameOption with ToggleOption {
    val group = "Fan content".txt
    override def fold = |("Fan content")
    def valueOn = "Balanced starting tiles".txt
    override val explain = $(
        "Each player's " ~ 3.hl ~ " starting tiles show at least one " ~ Food.elem ~ ", one " ~ Wood.elem ~ " and one " ~ Lore.elem ~ ".",
        "The map tiles are sorted into a food, a wood and a lore pile, and each player gets one tile from each. A tile with two resources is in the pile of the rarer one; tiles with none aren't dealt.",
    )
}

case object FirstSeatStarts extends GameOption with ToggleOption {
    val group = "First player".txt
    def valueOn = "First seat goes first".txt
    override val explain = $(
        CombatText("By the rules the first player is chosen at random (most axes on the dice)."),
        "With this option the player in the first seat goes first.",
    )
}

// RANKED OR UNRANKED (asked for on 2026-11-22): an online game picks whether it counts toward the rankings; offered only online
// (startSetup in hrf.scala). A ranked game can't be started with a fan clan (Meta.rankedCheck); fan modules and options are rated
// (owner, 2026-11-21). An unranked game counts in the stats, not in the ratings or win rates
trait RankingOption extends RankingChoice with OneOfGroup {
    val group = "Ranking".txt
    override def fold = |("Ranking")
}

case object RankedGame extends RankingOption {
    val ranked = true
    def valueOn = "Ranked".hlb
    override val explain = $(
        "Counts toward the Elo ratings and the clan and turn order stats, when every seat is a person (a game with a bot never counts).",
        "Everything is approved for ranked play, the fan modules and options too, but the fan clans: the Lion Kingdom, the lower skill floor Dragon and the Bear variant.",
        "Undo can't go back past a combat die roll, a shuffle or a card or tile drawn, as with Limited undo, whatever the Undo choice (No undo still allows none).",
    )
}

case object UnrankedGame extends RankingOption {
    val ranked = false
    def valueOn = "Unranked".hlb
    override val explain = $(
        "Doesn't count toward the Elo ratings or win rates, whatever is played; the clan and turn order stats still count it.",
    )
}

object RankingOption {
    val all : $[RankingOption] = $(RankedGame, UnrankedGame)
}

// FAME: whether the player panels show every clan's fame (nort/ui.scala, fameHidden). Private is the rule (the fame tokens are
// kept face down) and the default; games made before the choice have neither option and stay private
trait FameChoice extends GameOption with OneOfGroup {
    val group = "Fame".txt
    override def fold = |("Fame")
}

case object PrivateFame extends FameChoice {
    def valueOn = "Private fame".txt
    override val explain = $(
        "The rules: fame tokens are kept face down. Each player sees only their own fame (and their teammates'), everyone's once the game is over.",
    )
}

case object PublicFame extends FameChoice {
    def valueOn = "Public fame".txt
    override val explain = $(
        "Every player's fame is shown in the player panels all game.",
    )
}

object FameChoice {
    val all : $[FameChoice] = $(PrivateFame, PublicFame)
}

// UNDO: how far "Undo to here" in the log may go back (undoBlocked in nort/ui.scala; asked for on 2026-10-20).
// Display only, so recorded games replay the same; games made before the choice have none of these and keep unlimited undo
trait UndoChoice extends GameOption with OneOfGroup {
    val group = "Undo".txt
    override def fold = |("Undo")
}

case object NoUndo extends UndoChoice {
    def valueOn = "No undo".txt
    override val explain = $(
        "Nothing can be undone. The log still replays the game.",
    )
}

case object LimitedUndo extends UndoChoice {
    def valueOn = "Limited undo".txt
    override val explain = $(
        "Undo can't go back past a combat die roll, a shuffle, a card or tile drawn, or Developments, creatures or events revealed.",
        "Each player can only undo their own moves, never another player's.",
        "After an Explore, the tile can be placed again, but not drawn again.",
    )
}

case object UnlimitedUndo extends UndoChoice {
    def valueOn = "Unlimited undo".txt
    override val explain = $(
        "Anything can be undone, back to any line of the log.",
    )
}

object UndoChoice {
    val all : $[UndoChoice] = $(UnlimitedUndo, LimitedUndo, NoUndo)
}


// Casualties are chosen by their player: units, the warchief, Kaija (or Brundr and Kaelinn, or Brok) and Jötunn Blainn,
// in any mix (CasualtyPickAction in map.scala; asked for on 2026-10-11). Hidden, and given to every new game
// (Meta.mandatoryFor): games started before it took units first, then the warchief, Blainn and the companion, and their
// replays must not stop on a choice they never recorded
case object ChooseCasualties extends GameOption with ToggleOption {
    val group = "Casualties".txt
    def valueOn = "Chosen by their player".txt
}

// Ox Clan's Ancestral Equipment token after an Explore goes on a free small building space or Carved Stone space of the tile
// that Ox picks (GearPlaceAction in newblood.scala; asked for on 2026-10-12). Hidden, and given to every new game
// (Meta.mandatoryFor): games started before it put the token on the tile's first free small building space, never on a
// Carved Stone space, and their replays must not stop on a choice they never recorded
case object OxPicksSpace extends GameOption with ToggleOption {
    val group = "Ancestral Equipment".txt
    def valueOn = "Ox picks the space".txt
}

// A tile placement is refused only when it joins two players' units (or a player's units and a Fallen Valkyrie) into one
// territory: the territories it is part of are checked, not every territory on the map (MapExpansion.placements). Without it,
// teammates sharing a territory, or the Robotos bot's units beside a Fallen Valkyrie, anywhere, stopped every Explore.
// Hidden, and given to every new game (Meta.mandatoryFor): older games drew and set aside other tiles, and their replays must not change
case object JoinedTilesOnly extends GameOption with ToggleOption {
    val group = "Tile placement".txt
    def valueOn = "Checks only the territories joined".txt
}

// Naströnd (Wastelands) prints a wood in its west and in its east territory, which the tile data left out, so neither was
// counted at harvest, by Quality of Life or anything else collecting from a territory (2026-11-01). Hidden, and given
// to every new game (Meta.mandatoryFor): older games had no wood there (Game.areaSpec), and their replays must not change
case object NastrondWood extends GameOption with ToggleOption {
    val group = "Naströnd".txt
    def valueOn = "Wood in the west and east territories".txt
}

// Svarn's Menders brings back the warchief, the companion (Kaija, Brundr and Kaelinn, Brok) and Jötunn Blainn among the
// casualties too, not only units (the ruling of 2026-10-12; figures lost for having nowhere to retreat still stay lost).
// Hidden, and given to every new game (Meta.mandatoryFor): older games brought back units only, and their replays must not stop
// on a choice they never recorded
case object MendFigures extends GameOption with ToggleOption {
    val group = "Svarn's Menders".txt
    def valueOn = "Brings back every figure".txt
}

// Ancestral Curse's opponents pick the card they discard all at once, each on their own screen (CurseAllAction in effects.scala;
// asked for on 2026-10-16), instead of one after another in turn order. Hidden, and given to every new game
// (Meta.mandatoryFor): older games recorded the discards one by one, and their replays must not change
case object SimultaneousCurse extends GameOption with ToggleOption {
    val group = "Ancestral Curse".txt
    def valueOn = "Opponents discard at once".txt
}

// Dragon Clan's extra food or wood after harvesting comes "from one of your territories": only a resource one of them gave at
// this harvest, less what Snake's Scorched Earth took from it (NewBloodExpansion.dragonExtra; reported on Discord on 2026-10-19,
// food was collected from a food territory whose food Snake had taken). Hidden, and given to every new game (Meta.mandatoryFor):
// older games could take either, and their replays must not lose a recorded choice
case object DragonExtraFromTerritory extends GameOption with ToggleOption {
    val group = "Dragon Clan".txt
    def valueOn = "Extra resource from a territory".txt
}

// The Kraken Clan card collects 1 food or 1 wood only if a territory Kraken controls with a High Tide token gives it (reported
// by Marzaus on 2026-10-19: wood was offered from a tile without any). Hidden, and given to every new game (Meta.mandatoryFor):
// older games may have recorded a resource no such territory gives, and their replays must not change
case object KrakenFromTerritory extends GameOption with ToggleOption {
    val group = "Kraken Clan".txt
    def valueOn = "Collects from the territory".txt
}

// Knowledge from Beyond as on the print card Marzaus posted on 2026-10-20: for each High Tide territory, any of Recruit 1
// (with its Training Camps), Collect 1 resource that territory gives, or Draw 1, the same one again if wanted. Hidden, and
// given to every new game (Meta.mandatoryFor): older games offered each option once and any resource, and replay that way
case object KnowledgeEachTerritory extends GameOption with ToggleOption {
    val group = "Kraken Clan".txt
    def valueOn = "Knowledge from Beyond for each territory".txt
}

// The Kraken clan cards, with both High Tide tokens out, may move one to another territory Kraken controls (asked for by the
// owner on 2026-10-21; the clan board only says "place"). Hidden, and given to every new game (Meta.mandatoryFor): older
// games' replays must not stop on a step they never recorded
case object KrakenMovesTide extends GameOption with ToggleOption {
    val group = "Kraken Clan".txt
    def valueOn = "Clan cards move a High Tide token".txt
}

// The combat report and the clan power report are notifications that don't stop the game (2026-10-21: nobody
// should wait for another player to tap OK on a box only they read): each player sees them over their screen the next time
// it updates (ReportNote in map.scala). Hidden, and given to every new game (Meta.mandatoryFor): older games recorded the OKs
case object ReportsDontWait extends GameOption with ToggleOption {
    val group = "Clan powers".txt
    def valueOn = "Reports don't wait".txt
}

// Future Sight's "or Achievement" only in the last year (2026-10-21): the Achievements are the cards on offer then, so
// before it Future Sight takes only a revealed Development card. Hidden, and given to every new game (Meta.mandatoryFor):
// older games could take an Achievement early, and replay that way
case object FutureSightLastYear extends GameOption with ToggleOption {
    val group = "Development cards".txt
    def valueOn = "Future Sight takes Achievements only in the last year".txt
}

// Tamer (Uncharted Horizons) never moves Hrimgandr, who never moves (2026-11-21: a bot game's Tamer moved him off his Lair, and
// with the Creatures module off the move then stopped the game). Hidden, and given to every new game (Meta.mandatoryFor): older
// games could move him, and replay that way
case object TamerSparesHrimgandr extends GameOption with ToggleOption {
    val group = "Development cards".txt
    def valueOn = "Tamer doesn't move Hrimgandr".txt
}

// In the Creature phase every creature moves before any of them acts (attacks, takes a unit, ...): the moves are made from left to
// right, then each creature that moved or stayed acts, in the creature line's order (bug report, Iron for Fame, 2026-12-02: a
// Fallen Valkyrie's fight came before the Wyvern moved in, so the Wyvern went where the fight had left units). Hvedrung's call still
// comes as it moves, so the creature it calls moves next. Hidden. New games got it from 2026-12-03 until 2026-12-04, when it was
// taken back (Discord northgard-discussion: the rulebook says each creature moves, then acts, before the next one); no game had it
// by then, and new games act as each creature arrives. CreaturesMoveFirstAction(X) still switches a running game over
case object CreaturesMoveFirst extends GameOption with ToggleOption {
    val group = "Creatures".txt
    def valueOn = "Creatures all move before any acts".txt
}

// An Achievement taken by Future Sight or at Mimirsbrunn (the last year) is kept aside, face down, to score at the end, not put on
// top of the draw pile, where a Replace, Remove or draw effect brought it into the hand in place of a card (Marzaus and Robotos,
// relayed on 2026-10-28). Hidden, and given to every new game (Meta.mandatoryFor): older games replay the old way, and a
// running one can be switched over with AchievementsAsideAction(X)
case object AchievementsAside extends GameOption with ToggleOption {
    val group = "Development cards".txt
    def valueOn = "Achievements taken early are kept aside".txt
}

// With the Wilderness, its Geysers took over the End of the Year and went straight on to the core one, so the expansions after it
// (the Military paths' MXP for towers, camps and the warchief's units, Legions' new units, a dead Militia or bodyguard back) never
// ran (2026-11-01). Hidden, and given to every new game (Meta.mandatoryFor): the Geysers go first, then the End of the
// Year goes on through every expansion. A running game can be switched over with EndOfYearAfterGeysersAction(X)
case object EndOfYearAfterGeysers extends GameOption with ToggleOption {
    val group = "Wilderness".txt
    def valueOn = "The End of the Year goes on after the Geysers".txt
}

// Printed Lynx Clan (PrintedNewBlood): each starting placement may take a lynx, so Lynx can start with both Brundr and Kaelinn
// (2026-10-31: "Lynx is supposed to have 2 cat tokens"). Before it, a lynx placed in the second placement moved the first
// one there and Lynx started with one. Hidden, and given to every new game (Meta.mandatoryFor); older games replay the old way
case object LynxBothAtSetup extends GameOption with ToggleOption {
    val group = "New Blood".txt
    def valueOn = "Lynx may start with both lynxes".txt
}

// Mielikki's power ("attacking, she may bring Brundr or Kaelinn") also when she attacks a creature (2026-11-02: attacking a
// Wolf with her, he wanted to bring his lynx); it was only offered against clans. Hidden, and given to every new game (Meta.mandatoryFor);
// older games replay the old way (MielikkiCreatureAction in newblood.scala)
case object MielikkiAgainstCreatures extends GameOption with ToggleOption {
    val group = "New Blood".txt
    def valueOn = "Mielikki brings a lynx against creatures".txt
}

// Military paths, Leadership 2: the warchief's extra move after a Move card starts only from a territory the clan controls, as every
// Move does, so not out of a fight it walked into, nor on through an enemy's territory (reported on Discord on 2026-11-04: Mielikki
// moved on from an invaded territory). Hidden, and given to every new game (Meta.mandatoryFor); older games replay the old way.
// A running game can be switched over with ChiefMoveFromHeldAction(X)
case object ChiefMoveFromHeld extends GameOption with ToggleOption {
    val group = "Military paths".txt
    def valueOn = "The warchief's extra move starts from a controlled territory".txt
}

// Military paths, Leadership 2: the extra move is "once more", so only after the warchief moved with the Move card (2026-11-04:
// Mielikki was offered it without having moved). Hidden, and given to every new game (Meta.mandatoryFor); older games replay the old
// way. A running game can be switched over with ChiefMoveAfterMoveAction(X)
case object ChiefMoveAfterMove extends GameOption with ToggleOption {
    val group = "Military paths".txt
    def valueOn = "The warchief's extra move only after it moved".txt
}

// Military paths, Leadership 2 and Legions 3: the reroll of the combat die works in fights against creatures too (2026-11-04:
// "leadership rerolls arent working against creatures and they should"); it was offered only against clans. Hidden, and given to
// every new game (Meta.mandatoryFor); older games replay the old way. A running game can be switched over with MilitaryRerollCreaturesAction(X)
case object MilitaryRerollCreatures extends GameOption with ToggleOption {
    val group = "Military paths".txt
    def valueOn = "Leadership's and Legions' rerolls against creatures".txt
}

// Military paths, Leadership 1: Horse Clan's two warchiefs each have a bodyguard, Eitria's (game.guards) and Brok's (game.brokGuard)
// (2026-11-06: "horse leadership should have 2 bodyguards (1 for each chief)"); Brok had none. Hidden, and given to every new
// game (Meta.mandatoryFor); older games replay the old way. A running game can be switched over with HorseTwoGuardsAction(X)
case object HorseTwoGuards extends GameOption with ToggleOption {
    val group = "Military paths".txt
    def valueOn = "Horse Clan's Brok has a bodyguard too".txt
}

// Snake Clan's Scorched Earth takes only what its territory gives at this harvest, after the Events that change it (Infestation's
// 1 food less, a skipped or doubled harvest): Snake took 1 food from Horse's territory that Infestation had left with none, so Horse
// was left with -1 food and the next fight asked it to spend food from an empty list (Saga and Clan, 2026-11-10). Hidden, and given
// to every new game (Meta.mandatoryFor); older games replay the old way. A running game can be switched over with
// ScorchedAfterEventsAction(X), which also puts any resource left below 0 back to 0
case object ScorchedAfterEvents extends GameOption with ToggleOption {
    val group = "Snake Clan".txt
    def valueOn = "Scorched Earth takes only what the territory gives after the Events".txt
}

// Military paths: a clan losing one unit outside a fight (Draugr, the Swamp, Valdemar, an event, ...) with its bodyguard or a Militia in
// that territory picks which of them goes, as the bodyguard comes back each year (2026-11-07: "if i am to automatically loose
// a unit, if there is bodyguard available, kill it or let me choose"; a unit always went). Hidden, and given to every new game
// (Meta.mandatoryFor); older games replay the old way. A running game can be switched over with PickLoneLossAction(X)
case object PickLoneLoss extends GameOption with ToggleOption {
    val group = "Military paths".txt
    def valueOn = "Pick the bodyguard or a Militia for a unit lost outside a fight".txt
}

// Military paths: a fight's casualties picked by their player (ChooseCasualties) lose the warchief only with its bodyguard, and Horse's
// Brok only with his (HorseTwoGuards), as the bodyguard goes before the warchief and is wherever it is (2026-11-11, Saga and
// Clan: Horse won a fight but lost Eitria and a unit, and its bodyguard went to the reserve with her, so the territory was emptied).
// Hidden, and given to every new game (Meta.mandatoryFor); older games replay the old way. A running game can be switched over with
// GuardBeforeChiefAction(X)
case object GuardBeforeChief extends GameOption with ToggleOption {
    val group = "Military paths".txt
    def valueOn = "The warchief is lost in a fight only with its bodyguard".txt
}

// Warchiefs PC version: the warchief is recruited for 1 of a Recruit's units plus the extra unit of its territory's Training Camp, so the
// starting Recruit 1 can bring it (2026-11-06: "i cant recruit the chief, the robobot doesnt have one either"; it took 2 of the
// Recruit's own units, so only the Recruit 2 cards could). Hidden, and given to every new game (Meta.mandatoryFor); older games replay
// the old way. A running game can be switched over with PCChiefCampPaysAction(X)
case object PCChiefCampPays extends GameOption with ToggleOption {
    val group = "Warchiefs PC version".txt
    def valueOn = "The warchief costs 1 unit and the Training Camp's extra one".txt
}

// Brundr and Kaelinn count as units for Winter costs (2026-11-01: "The lynx cats count towards winter costs"); the site had
// left them out, reading the Uncharted Horizons rulebook's note on companions. Hidden, and given to every new game (Meta.mandatoryFor);
// older games replay the old way (FactionState.winterUnits)
case object LynxesCostWinter extends GameOption with ToggleOption {
    val group = "New Blood".txt
    def valueOn = "Brundr and Kaelinn count for Winter costs".txt
}

// A Training Camp's extra recruit may be Brundr or Kaelinn when one is in Lynx's reserve (Marzaus, relayed on 2026-11-02:
// "i recruited 1 cat and camp added another unit - but i wanted 2 cats"); before it the camp always added a regular unit.
// Hidden, and given to every new game (Meta.mandatoryFor); older games replay the old way (CampRecruitAction in map.scala)
// A running game can be switched over with LynxCampRecruitsLynxAction(X) (game.scala) through an hrf-games fix
case object LynxCampRecruitsLynx extends GameOption with ToggleOption {
    val group = "New Blood".txt
    def valueOn = "Training Camps may recruit Brundr or Kaelinn".txt
}

// New Blood as printed (the owner sent the printed cards and boards on 2026-10-23): the 19 clan cards in CardVersions (editions.scala)
// and the clan board rules (Lynx's bonus Move and Mielikki, Kraken's High Tide and Kàra, Dragon's harvest, Squirrel after Winter).
// The site had followed the TTS mod's prototype cards and boards. Hidden, and given to every new game (Meta.mandatoryFor), in either
// card edition: older games keep the old cards and rules, and replay that way
case object PrintedNewBlood extends GameOption with ToggleOption {
    val group = "New Blood".txt
    def valueOn = "Printed clan cards and boards".txt
}

// The printed Squirrel Clan card (2026-11-06), which PrintedNewBlood missed: Recruit 1, then 1 food if the unit went into a
// territory producing food (CardVersions.printedNewBlood, SquirrelPrintEffect in newblood.scala). Hidden, and given to every new game
// (Meta.mandatoryFor): older games keep the prototype card (1 food or a quarter of the units in fame), and replay that way
case object PrintedSquirrelClan extends GameOption with ToggleOption {
    val group = "New Blood".txt
    def valueOn = "Printed Squirrel Clan card".txt
}

// The New Blood cards as the designer's print file has them (addidinu, sent by the owner on 2026-12-13; CardVersions.printFile):
// Dragon Clan is Move 1, then a unit sacrificed from the Pyre places one of Dragon's units in a territory it controls; Kara's
// Devotion adds a unit per casualty rolled, against creatures too; Nimble Paws moves the enemy unit anywhere 1 step away (the
// owner's reading). Hidden, and given to every new game (Meta.mandatoryFor): older games keep the cards as photographed
case object NewBloodPrintFile extends GameOption with ToggleOption {
    val group = "New Blood".txt
    def valueOn = "Clan cards as in the print file".txt
}

// The clan power report (ClanPowers in map.scala; asked for on 2026-10-12). Hidden, and given to every new game
// (Meta.mandatoryFor), like ChooseCasualties: older games' replays must not stop on a step they never recorded
case object ClanPowerReports extends GameOption with ToggleOption {
    val group = "Clan powers".txt
    def valueOn = "Reported".txt
}

// A player who can't pay for Winter takes the Unrest card themselves, by tapping it (TakeUnrestAction in game.scala; asked
// for by Robotos on 2026-10-12, as it was easy to miss). Hidden, and given to every new game (Meta.mandatoryFor): older games
// gave it without asking, and their replays must not stop on a choice they never recorded
case object TakeUnrestCard extends GameOption with ToggleOption {
    val group = "Unrest".txt
    def valueOn = "Taken by the player".txt
}

// The game options of 2026-10-07 for who saw the combat report. Since 2026-10-08 the report is asked of both sides and
// each player's "Combat Report" setting (ShowCombatReport, SkipCombatReport in meta.scala) shows or skips it, so these are
// hidden and do nothing; they stay so the games that have them still load
abstract class CombatReportChoice(label : String, side : String) extends GameOption with ToggleOption {
    val group = "Combat report".txt
    def valueOn = label.txt
}

case object CombatReportAttackers extends CombatReportChoice("Combat report for attackers", "attacking player")
case object CombatReportDefenders extends CombatReportChoice("Combat report for defenders", "defending player")


// Modules and expansions. Each one is a game option; until a module is implemented its option
// is shown but can't be turned on. To implement one: set `ready`, give it an `expansion`
// (tried before the core ones in Game.expansions, so it can take over any action), and add its
// assets to Meta.assets with `Meta.has(options, module)` as the condition.
abstract class Module(val label : String, val box : String) extends NamedToString with Record {
    def ready : Boolean = false
    def about : $[Elem]
    def expansion : |[Expansion] = None
    // Lower goes first among the module expansions
    def priority : Int = 0
    // Fan-made, listed under "Fan content" on the setup screen
    def fan : Boolean = false
    // The options it needs, any one of the lists (BaseOption.required)
    def requires : $[$[BaseOption]] = $($())
}

case object Creatures extends Module("Creatures", "core box") {
    override def ready = true
    override def expansion = |(CreaturesExpansion)
    def about = $("Creature cards (Wolves, Brown Bears, Draugr, Fallen Valkyries) and the creature lairs printed on the map tiles.")
}

case object Warchiefs extends Module("Warchiefs", "Warchiefs expansion") {
    override def ready = true
    override def expansion = |(WarchiefsExpansion)
    def about = $(
        CombatText("Each clan gets its warchief: a unit worth 2 combat points with a power of its own (see the Warchief button when picking clans)."),
        "It can be placed at setup instead of one unit, or recruited instead of a unit, and goes back to the reserve when it dies. Card effects on enemy units can't target it.",
        "Each clan also gets its warchief upgrade card, a third clan upgrade card.",
    )
}

case object Wilderness extends Module("Wilderness", "expansion") {
    override def ready = true
    override def expansion = |(WildernessExpansion)
    // Before the Creatures module, so its Environment tiles can act first in the Creature phase
    override def priority = -1
    def about = $(
        "Environment tiles: the Great Lake, two Geysers, two Ruins, the Swamp, the Poisonous Swamp and two High Peaks are shuffled into the map tiles after setup. Impassable borders (orange lines) can't be crossed.",
        "With the " ~ "Creatures".hl ~ " module: the Draugr Jötnar, Eldthursar and Hvedrung join the creature deck, and the Ancestral Graveyard (Spectral Warriors) and the Wyvern's Den (the Wyvern) are added to the map tiles.",
    )
}

case object Wastelands extends Module("Wastelands", "expansion") {
    override def ready = true
    override def expansion = |(WastelandsExpansion)
    // Before Events, New Blood and Wilderness, so its Start of Year steps and setup come first
    override def priority = -4
    def about = $(
        "Seven Environment tiles (the Kobold Camp, the Jötnar Camp with Jötunn Blainn, Naströnd, Landvidi, Thor's Wrath, Urdarbrunn and Vedrfolnir) are shuffled into the map tiles after setup; with " ~ "Wilderness".hl ~ " twelve Environment tiles of both are drawn.",
        "A Central tile can replace the starting tile (" ~ "Central tile".hl ~ " below, also offered without this module).",
        "With the " ~ "Creatures".hl ~ " module: Rock Golems, Myrkalfar, Giant Boars, Kobolds and Valdemar join the creature deck.",
    )
}

// Seven more clans; on whenever one of them plays (Game.modules), so its option isn't listed
case object NewBlood extends Module("New Blood", "expansion") {
    override def ready = true
    override def expansion = |(NewBloodExpansion)
    // Before Wilderness, Creatures and Warchiefs, so the clans' powers can act first
    override def priority = -2
    def about = $("Seven more clans: Dragon, Horse, Kraken, Lynx, Ox, Rat and Squirrel.")

    val clans : $[Faction] = $(Dragon, Horse, Kraken, Lynx, Ox, Rat, Squirrel)
}

case object UnchartedHorizons extends Module("Uncharted Horizons", "expansion") {
    def about = $("The rest of the expansion: the drafting setup. Its Development cards and map tiles are options of their own (Development cards, Map tiles), and its Training Fields duel is Training Grounds on the main menu.")
}

// Uncharted Horizons' Training Fields module (training.scala): a two-player duel of its own, played instead of the usual game.
// On only with TrainingFieldsOption, which the main menu's Training Grounds turns on (Meta.modes), so it has no module option
case object TrainingFields extends Module("Training Fields", "Uncharted Horizons") {
    override def ready = true
    override def expansion = |(TrainingExpansion)
    // Before everything: it takes over the start of the game
    override def priority = -10
    def about = $("A duel for two players on twelve tiles of the base game. Players take turns playing one of their seven Action cards; the first to " ~ 5.hl ~ " victory points wins.")
}

case object TrainingFieldsOption extends GameOption with ToggleOption {
    val group = "Training Fields".txt
    def valueOn = "Training Fields duel".txt
}

// Training Fields: Explore offers the face-down tiles next to a territory the player controls, checking the side of the
// neighbouring tile that faces the face-down tile (Training.explorable). Before it, the neighbour's far side was checked
// (Discord, 2026-11-20: a tile far from the player's base was offered, and the tile right under their territory wasn't).
// Hidden, and given to every new Training Grounds game (Meta.modeOptions); older games keep the old check
case object TrainingExploreSides extends GameOption with ToggleOption {
    val group = "Training Fields".txt
    def valueOn = "Explore next to your territories".txt
}

// Uncharted Horizons' Solo module: on whenever the Automa plays (Game.modules), so its option isn't listed
case object Solo extends Module("Solo", "Uncharted Horizons") {
    override def ready = true
    override def expansion = |(AutomaExpansion)
    override def priority = -5
    def about = $("Play alone against the Automa: pick it and one clan.")
}

// Uncharted Horizons' Events module (horizons.scala)
case object EventsModule extends Module("Events", "Uncharted Horizons") {
    override def ready = true
    override def expansion = |(EventsExpansion)
    override def priority = -3
    def about = $(
        "A face-up deck of Event cards, one fewer than the years played. From the second year on, one Event applies each year: at the start of the year, during the actions and combats, at the Harvest or in Winter.",
        "The next Event is always visible, so players can prepare for it.",
    )
}

// Uncharted Horizons' Sea module (sea.scala)
case object Sea extends Module("Sea", "Uncharted Horizons") {
    override def ready = true
    override def expansion = |(SeaExpansion)
    // First: the Raid phase comes before the Creature phase, and the Beach tiles before other setup steps
    override def priority = -6
    def about = $(
        "Each player places a Beach tile after their first map tile, leaving an empty space between them. Its territory has a Port: units can move from one Port to another with a Move of 2 or more, and its defender gets +1 in combat (+3 against an attack by sea in the PC version).",
        "At the end of the Actions phase, the controller of a Port may draw 2 Raid cards, keep one and send 1 or 2 units from the Port on the Raid. A year later they come back with resources or the card's action, or 2 units stay away a second year for a bigger reward.",
    )
}

// Uncharted Horizons' Alternative victory conditions module (horizons.scala); turned on by the Victory conditions
// (AltVictoryRandom, AltVictoryChosen), so its option isn't listed (games made before keep ModuleOption(VictoryModule))
case object VictoryModule extends Module("Alternative victory", "Uncharted Horizons") {
    override def ready = true
    override def expansion = |(VictoryExpansion)
    override def priority = -3
    def about = $(
        "One Map Control card and two Wealth cards (three with teams) are drawn at setup. At the end of each year, a player who fulfils the chosen mode's conditions wins at once: " ~ "Thane".hl ~ " needs the Map Control card and one Wealth card, " ~ "Jarl".hl ~ " all three. With teams, a team needs every card in both modes.",
        "The three closed territories with large buildings no longer win. If nobody fulfils the conditions by the end of the last year, the most fame wins.",
    )
}

// The fixed team variants, from before the teams were chosen per player (TeamPlay); no longer offered, kept for the games made with them.
// Team play (Game.teams): seats alternate between the two teams, so teammates sit opposite each other.
// Teammates add their scores together, may move through each other's territories but not stop there,
// never fight or target each other, and trade resources with each other 1:1 at harvest
case object TeamsVariant extends Module("2v2 Teams", "core box variant") {
    override def ready = true
    def about = $(
        "Four players in two teams; teammates sit opposite each other (seats 1 and 3 against seats 2 and 4) and add their scores together.",
        "Units may move through a teammate's territory but not stop there. During the harvest teammates may trade resources with each other 1:1.",
    )
}

// The same rules with six players
case object Teams3v3 extends Module("3v3 Teams", "variant, 2v2 rules") {
    override def ready = true
    def about = $(
        "Six players in two teams of three, with the 2v2 rules; seats alternate between the teams (seats 1, 3 and 5 against seats 2, 4 and 6).",
        "Teammates add their scores together, may move through each other's territories but not stop there, and may trade resources with each other 1:1 during the harvest.",
        "Not in the rulebook.".styled(xstyles.warning),
    )
}

// Three teams of two with six players; teammates sit opposite each other
case object Teams2v2v2 extends Module("2v2v2 Teams", "variant, 2v2 rules") {
    override def ready = true
    def about = $(
        "Six players in three teams of two, with the 2v2 rules; teammates sit opposite each other (seats 1 and 4, 2 and 5, 3 and 6).",
        "Teammates add their scores together, may move through each other's territories but not stop there, and may trade resources with each other 1:1 during the harvest.",
        "Not in the rulebook.".styled(xstyles.warning),
    )
}

// FAN CONTENT
// The Minerals module (minerals.scala), fan-made by Maciej "Niedźwiedź" Drewing (BoardGameGeek file 255809, 2023; asked for by the owner
// on 2026-10-21): Mines on territories with a creature lair dig up Stone, Iron and Gem at the Harvest
case object MineralsModule extends Module("Minerals", "fan-made module by Maciej Drewing") {
    override def ready = true
    override def fan = true
    override def expansion = |(MineralsExpansion)
    def about = $(
        "A new small building, the " ~ "Mine".hl ~ ": " ~ Amount(1.hl, Wood.elem) ~ ", only in a territory with a creature lair (" ~ 7.hl ~ " in the supply).",
        CombatText("At the Harvest each player rolls the combat die, times their Mines: 2 axes give a Stone, an axe and a skull an Iron, 2 skulls a Gem."),
        "Minerals are limited. Each is worth two resources of your choice for trading, Winter and the final fame; spent minerals leave the game.",
        "Stone".hl ~ ": during a Build, upgrade one of your buildings (" ~ 1.hl ~ " for a small one, " ~ 2.hl ~ " for a large one); it then counts as two.",
        "Iron".hl ~ ": in a fight, roll two combat dice instead of one.",
        "Gem".hl ~ ": when playing cards, gain the fame of a card in your discard pile and put it on top of your draw pile.",
        "Fan-made, not part of the published game.".styled(xstyles.warning),
    )
}

// The Tower PC version (towers.scala), fan-made (Discord, 2026-10-22): Defense Towers as in the video game.
// First of all the module expansions, so it steps in before the Creatures module and the fights
case object TowersModule extends Module("Tower PC version", "fan-made by Marzaus") {
    override def ready = true
    override def fan = true
    override def expansion = |(TowersExpansion)
    override def priority = -20
    def about = $(
        CombatText("Defense Towers work as in the Northgard video game:"),
        "A " ~ "Defense Tower".hl ~ " costs " ~ Amount(2.hl, Wood.elem) ~ ".",
        "It is destroyed when its territory is captured or abandoned (the clan holding it has no figure left there).",
        "It kills 1 attacking unit before the fight, not after it; with no attacker left, the defender wins without a roll.",
        CombatText("A clan fighting a creature in a territory with a Defense Tower gets 1 more combat point per tower (2 in the PC version); when a creature appears or moves into such a territory, the clan holding it may fight it first, before the creature's ability."),
        "Fan-made, not part of the published game.".styled(xstyles.warning),
    )
}

// Warchiefs PC version (game.scala, map.scala), fan-made (Discord, northgard-fanmade-content; asked for by the owner on
// 2026-10-22): the warchiefs play more like the video game's. Needs the warchiefs (the Warchiefs module or its pawns)
case object WarchiefsPC extends Module("Warchiefs PC version", "fan-made variant by Marzaus") {
    override def ready = true
    override def fan = true
    override def requires = $($(ModuleOption(Warchiefs)), $(WarchiefPawns))
    def about = $(
        "The warchiefs (not Kaija, Brok, Brundr and Kaelinn) play more like the video game's:",
        "Recruiting a warchief costs " ~ 2.hl ~ " units, into a territory you control with a " ~ TrainingCamp.elem ~ ": " ~ 1.hl ~ " of the Recruit's and the extra unit the " ~ TrainingCamp.elem ~ " would give there. No warchief is placed at setup.",
        CombatText("It takes 2 casualties to kill a warchief; a single one left over does nothing to it. Effects that remove a unit outside a fight never take it."),
        "Warchiefs don't count for Winter costs.",
        "Needs the warchiefs (" ~ "Warchiefs module".hl ~ ").",
        "Fan-made, not part of the published game.".styled(xstyles.warning),
    )
}

// The Military paths module (military.scala), fan-made (Discord, northgard-fanmade-content; asked for by the owner on
// 2026-10-22): MXP from fights, and at 5 MXP one of three paths, each with three levels
case object MilitaryModule extends Module("Military paths", "fan-made module by Marzaus") {
    override def ready = true
    override def fan = true
    override def expansion = |(MilitaryExpansion)
    def about = $(
        "Clans gain military experience (MXP): twice the fame of each creature they defeat; for winning a fight against a clan, 1 for each enemy figure in it; in a fight against a clan, won or lost, 2 for each enemy unit and 10 for an enemy warchief killed; 3 for destroying an enemy Defense Tower.",
        "At 5 MXP (level 1) a clan picks a path for the rest of the game; levels 2 and 3 come at 50 and 100 MXP.",
        "Leadership".hl ~ " (with the Warchiefs module): a bodyguard for the warchief, rerolls, an extra move and point, captures, a kill before attacking.",
        "Guardian".hl ~ ": free Defense Towers that kill before the fight, Militia, a free Fortress each year.",
        "Legions".hl ~ ": free Training Camps that recruit more and train units, more points for big armies, rerolls.",
        "Fan-made, not part of the published game.".styled(xstyles.warning),
    )
}

// Alternative fame gains: the units (Militia too) and warchief a clan loses for having nowhere to retreat after a lost fight against a
// clan count as killed by the winner (2026-11-06: "losing units = killing"). Hidden, and given to every new game
// (Meta.mandatoryFor); older games replay the old way
case object FameRetreatKills extends GameOption with ToggleOption {
    val group = "Alternative fame gains".txt
    def valueOn = "Figures lost with nowhere to retreat count as killed".txt
}

// Alternative fame gains: the Altar of Kings wins only in a closed territory (2026-11-06: "the altar must be in closed
// territory"). Hidden, and given to every new game (Meta.mandatoryFor); older games replay the old way
case object FameAltarClosed extends GameOption with ToggleOption {
    val group = "Alternative fame gains".txt
    def valueOn = "The Altar of Kings must be in a closed territory".txt
}

// Military paths: a clan taking casualties where its bodyguard is, with other units there, is asked whether the bodyguard goes
// first even when it has no other choice to make (2026-11-11: never asked). Hidden, and given to every new game
// (Meta.mandatoryFor); older games replay without the question
case object GuardCasualtyAsked extends GameOption with ToggleOption {
    val group = "Military paths".txt
    def valueOn = "Asked whether the bodyguard is lost first".txt
}

// PC version, the second round (2026-11-11): every home has a lair territory with a small building space just outside it,
// for a Mine; Mines give Stone with no die roll; the two-player map is wider in the middle; with 3 clans or more the Wilderness and
// Wastelands creatures are in. Hidden, and given to every new game (Meta.mandatoryFor); older PC games keep their maps and rolls
case object PCVersionUpdate extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "Mine territories, Stone from Mines, the wider two-player map, more creatures".txt
}

// PC version: Raven's Rangers (Clan Fame upgrades) is offered after a scout, and its one more scout goes anywhere on the map (the owner,
// 2026-11-13: it was never offered, as the PC version's map is whole). Hidden, and given to every new game (Meta.mandatoryFor); a
// running game can be switched over with PCRangersScoutAction(X)
case object PCRangersScout extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "Rangers scout anywhere".txt
}

// PC version: no figure enters a territory its clan doesn't see: retreats, the Lynx's moves, Hidden Ways and every other move, as
// the Move card already did (2026-11-14: Marzaus retreated into a territory he hadn't scouted and so scouted it for free).
// Hidden, and given to every new game (Meta.mandatoryFor); a running game can be switched over with PCSeenOnlyAction(X)
case object PCSeenOnly extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "Figures enter only territories their clan sees".txt
}

// PC version: 22 units instead of 14, and Winter costs 5 food and 3 wood for 16 to 18 units, 6 food and 4 wood for 19 or more,
// Marzaus's "Army cap" (NG Expansions by Marzaus; 2026-11-14). Hidden, and given to every new game (Meta.mandatoryFor); a
// running game can be switched over with PCArmyCapAction(X)
case object PCArmyCap extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "22 units, higher Winter costs".txt
}

// PC version: a Defense Tower is worth 2 combat points against creatures, not 1 (2026-11-14: Marzaus found towers too weak
// against creatures). Hidden, and given to every new game (Meta.mandatoryFor); a running game can be switched over with
// PCTowerPointsAction(X)
case object PCTowerPoints extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "Defense Towers: 2 points against creatures".txt
}

// PC version: a scout gives 1 fame, not 1 a tile of the scouted territory as a closed one does (2026-11-14: Marzaus found
// the fame win came too fast). Hidden, and given to every new game (Meta.mandatoryFor); a running game can be switched over with
// PCScoutFameAction(X)
case object PCScoutFame extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "1 fame a scout".txt
}

// PC version: the Scorched Earth token (the Snake Clan card, Under Pressure) goes only to a territory Snake sees, and Under Pressure
// may also move it to a neutral territory (no clan there), collecting what it gives as elsewhere (2026-11-15: in Winter for
// Clan, Under Pressure moved it into the fog). Hidden, and given to every new game (Meta.mandatoryFor); a running game can be
// switched over with PCScorchedSeenAction(X)
case object PCScorchedSeen extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "Scorched Earth: only where Snake sees, neutral territories too".txt
}

// PC version: a Port is worth 3 combat points (not 1) to its defender against a clan that attacked it by sea (2026-11-14).
// Hidden, and given to every new game (Meta.mandatoryFor); a running game can be switched over with PCNavalPortAction(X)
case object PCNavalPort extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "Ports: 3 points against attacks by sea".txt
}

// PC version: a clan fighting in its Town Hall's territory ignores 1 casualty rolled on the die by a clan or a creature, like the
// video game's Healer's Hut (2026-11-14). Hidden, and given to every new game (Meta.mandatoryFor); a running game can be
// switched over with PCHallShieldAction(X)
case object PCHallShield extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "Town Hall ignores 1 rolled casualty".txt
}

// PC version: in the first two years creatures don't move into a Town Hall's territory or attack there (2026-11-14: a
// Draugr killed Marzaus's clan in the first year). Hidden, and given to every new game (Meta.mandatoryFor); a running game can be
// switched over with PCHallSafeAction(X)
case object PCHallSafe extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "No creature attacks on Town Halls in years 1 and 2".txt
}

// PC version: at the harvest a clan with more than one Mine picks for each one, Stone or the roll (relayed on
// 2026-11-14: PCMineChoice asked once for them all). Hidden, and given to every new game (Meta.mandatoryFor); a running game can be
// switched over with PCMinePerMineAction(X)
case object PCMinePerMine extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "Mines: Stone or a roll for each".txt
}

// PC version: one upgrade per Build, the Town Hall's or one with Stone (Marzaus, relayed on 2026-11-14: a Build upgraded
// the Town Hall and another building). Hidden, and given to every new game (Meta.mandatoryFor); a running game can be switched over
// with PCOneUpgradeAction(X)
// Minerals module: a Build either builds or upgrades, never both (2026-11-16: in Winter for Clan Snake's Feast built a Food
// Silo and was then offered a Stone upgrade, as the module's text allows, "regardless if new building has been placed or not").
// The upgrade (with Stone, or the PC version's Town Hall) is offered only before anything is built, and ends the Build. Hidden, and
// given to every new game (Meta.mandatoryFor); a running game can be switched over with BuildOrUpgradeAction(X)
case object BuildOrUpgrade extends GameOption with ToggleOption {
    val group = "Minerals".txt
    def valueOn = "A Build builds or upgrades".txt
}

// Glory of the Clan ("Before or after this Build action, you may collect resources in this territory"): the player may collect
// first, in a territory picked then, and build there after (asked for on 2026-12-07: the card always collected after the build).
// In every game the choice sits beside the build spaces when there are some; with this hidden option, given to every new game
// (Meta.mandatoryFor), it is also offered when nothing can be built yet (no wood), as collecting may pay for it. A running game
// can be switched over with GloryCollectFirstAction(X)
case object GloryCollectFirst extends GameOption with ToggleOption {
    val group = "Clan cards".txt
    def valueOn = "Glory of the Clan may collect first".txt
}

// Hidden Ways is a move: units it brings into a creature's territory may attack it, as a Move card's do (Garrett, 2026-12-08: his
// units went into a Wolf's territory and no fight was offered, as the card went straight to the clan fights). In games with this
// hidden option, given to every new game (Meta.mandatoryFor), it ends like a Move (MoveEndAction: the creatures to attack are
// declared, a Fallen Valkyrie must be fought); older games keep going straight to CombatsAction. A running game can be switched
// over with HiddenWaysCreaturesAction(X)
case object HiddenWaysCreatures extends GameOption with ToggleOption {
    val group = "Development cards".txt
    def valueOn = "Hidden Ways may attack creatures".txt
}

// Hunters, Woodcutters, Loremasters and Call to War recruit like any Recruit: the warchief or a companion (Kaija, Brok, a lynx)
// may come instead of a unit (Iron for Fame, 2026-12-12: Bear's Loremasters placed only units, with Borgild and Kaija in the
// reserve). In games with this hidden option, given to every new game (Meta.mandatoryFor), each territory's recruit offers them,
// and "Done" ends it once something was placed; older games place only units. A running game can be switched over with
// CardRecruitsCompanionsAction(X)
case object CardRecruitsCompanions extends GameOption with ToggleOption {
    val group = "Development cards".txt
    def valueOn = "Recruit cards may bring the warchief".txt
}

// Military paths' reroll and Liv's (or Ox's Ancestral Equipment 3) are separate: a clan with both may use both in one fight. The
// path's is offered first, and Liv's only when the path's die was kept (Iron for Fame, 2026-12-12: Raven rerolled with Leadership
// against the Fallen Valkyrie and wasn't offered Liv's). In games with this hidden option, given to every new game
// (Meta.mandatoryFor), Liv's (or Ox's) reroll is offered after the path's reroll too, against clans and creatures; older games
// replay the old way. A running game can be switched over with BothRerollsAction(X)
case object BothRerolls extends GameOption with ToggleOption {
    val group = "Military paths".txt
    def valueOn = "Liv's reroll after the path's reroll".txt
}

case object PCOneUpgrade extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "One upgrade per Build".txt
}

// PC version: at the harvest each clan with Mines picks 1 Stone a Mine with no roll, or the Minerals module's roll for Stone, Iron
// or Gem (2026-11-13: PCVersionUpdate gave only Stone). Hidden, and given to every new game (Meta.mandatoryFor); a running
// game can be switched over with PCMineChoiceAction(X)
case object PCMineChoice extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "Mines: Stone or a roll".txt
}

// PC version: Vedrfolnir's controller reveals one random territory it hasn't seen at the end of each year, instead of adding a map
// tile, as the map is whole (2026-11-12). Hidden, and given to every new game (Meta.mandatoryFor); a running game can be
// switched over with PCVedrfolnirRevealAction(X)
case object PCVedrfolnirReveal extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "Vedrfolnir reveals a random territory each year".txt
}

// PC version: Vedrfolnir's controller isn't asked to add the top map tile just before the Harvest, as the whole map is built at
// setup and the tile fits nowhere (Winter for Clan, 2026-11-12: Bear drew one and put it back). Hidden, and given to every new
// game (Meta.mandatoryFor); a running game can be switched over with PCVedrfolnirNoTileAction(X)
case object PCVedrfolnirNoTile extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "Vedrfolnir adds no map tile".txt
}

// PC version: Jötunn Blainn waits at the Jötnar Camp when the map is built with it, so a clan next to the camp can recruit him at
// the Harvest. The camp was only set when its tile was explored, which never happens in the PC version's whole map, so he was
// never there (Winter of Draugr, 2026-11-20). Hidden, and given to every new game (Meta.mandatoryFor); a running game can be
// switched over with PCJotnarCampAction(X)
case object PCJotnarCamp extends GameOption with ToggleOption {
    val group = "PC version".txt
    def valueOn = "Jötunn Blainn at his camp".txt
}

// Alternative victory with teams: a team wins only when its players fulfil every card in play, Thane or Jarl, as the Uncharted
// Horizons rulebook says for 2 vs. 2 ("A team wins if each Victory Condition card is fulfilled by at least one player from the
// same team"; 2026-11-07). Hidden, and given to every new game (Meta.mandatoryFor); older games keep Thane's Map Control
// and one Wealth card for a team. A running game can be switched over with TeamVictoryAllCardsAction(X)
case object TeamVictoryAllCards extends GameOption with ToggleOption {
    val group = "Victory conditions".txt
    def valueOn = "With teams, a team needs every card".txt
}

// Alternative victory: the printed cards (the designer's print file, sent on Discord on 2026-12-13, "yours looks more prototype
// like"): Building Possession needs 7 buildings (the TTS card's Building Ownership 9), and the random draw sets aside a card with
// the same top left symbol as one already drawn (resources, lore, combat, buildings: VictoryCard.symbols), so none is drawn with
// another of its kind. The names, texts and pictures are the printed cards' in every game. Hidden, and given to every new game
case object PrintedVictoryCards extends GameOption with ToggleOption {
    val group = "Victory conditions".txt
    def valueOn = "Printed victory cards".txt
}

// Sea module: Port to Port costs 2 moves and the figures may go on with the moves left, stopping on the shore only for a fight, like any
// Move (the newer Uncharted Horizons rulebook: "use a Move 2 (similar to crossing rough borders)", "use one Move to get on Port and two
// to get to a different Port"; Discord, relayed on 2026-11-08). It used up all the moves left. Hidden, and given to
// every new game (Meta.mandatoryFor); older games replay the old way. A running game can be switched over with SailOnFromPortAction(X)
case object SailOnFromPort extends GameOption with ToggleOption {
    val group = "Uncharted Horizons".txt
    def valueOn = "Port to Port costs 2 moves".txt
}

// Sea module, three players: the Beaches where the rulebook's 3 PLAYER SETUP picture puts them (SeaExpansion.threePlayerBeaches):
// west and north straight out from the first tiles, the third one south, under the east first tile (Discord, northgard-feedback,
// relayed on 2026-11-22); each Beach went straight out from its first tile. Hidden, and given to every new game (Meta.mandatoryFor);
// older games keep their Beaches. Setup only, so no switch for running games
case object ThreePlayerBeaches extends GameOption with ToggleOption {
    val group = "Uncharted Horizons".txt
    def valueOn = "Three-player Beaches as in the rulebook".txt
}

// Marzaus's "Alternative fame gains" (fame-gains.scala; Discord, northgard-fanmade-content, 2026-10-22; asked for by the owner on
// 2026-11-01): fame as things are done, and 120 fame with an Altar of Kings wins at once. It replaces the other victory conditions,
// so it needs the Standard or Fame only victory
case object FameGainsModule extends Module("Alternative fame gains", "fan-made variant by Marzaus") {
    override def ready = true
    override def fan = true
    override def expansion = |(FameGainsExpansion)
    // First, so it deals the Achievements before any other module's start of the first year
    override def priority = -30
    override def requires = $($(StandardVictory), $(FameOnly))
    def about = $(
        "A clan with " ~ Amount(120.hl, FameIcon()) ~ " that controls an " ~ AltarOfKings.elem ~ " in a closed territory wins at once. It is the only way to win: three closed territories with large buildings don't win, and if nobody has won by the end of the last year, the game goes on, year after year, until someone does.",
        "Building gives fame: " ~ 1.hl ~ " for a small building, " ~ 2.hl ~ " for a large one; an " ~ AltarOfKings.elem ~ " gives " ~ 3.hl ~ " more when built (" ~ 5.hl ~ " in all).",
        "In a fight against a clan: " ~ 1.hl ~ " fame for each enemy unit killed, " ~ 5.hl ~ " for a warchief, and " ~ 1.hl ~ " for winning. Units and a warchief the loser loses for having nowhere to retreat count as killed.",
        "Buying an upgrade gives " ~ 5.hl ~ " fame. A Development card gives its fame when taken (not at the end).",
        "At setup each clan draws 2 random Achievement cards and keeps 1 face down. Once, at any point of its turn (not an action), it may resolve it for the fame it gives then. The last year reveals no Achievement cards.",
        "Needs the " ~ "standard".hl ~ " or " ~ "Fame victory only".hl ~ " victory conditions.",
        "Fan-made, not part of the published game.".styled(xstyles.warning),
    )
}

// Marzaus's "Clan Fame upgrades (PC)" (fame-upgrades.scala; Discord, northgard-fanmade-content, 2026-10-22; asked for by the owner on
// 2026-11-11): the seven core clans unlock abilities at 20, 50 and 100 fame. Part of the PC version mode
case object FameUpgradesModule extends Module("Clan Fame upgrades", "fan-made module by Marzaus") {
    override def ready = true
    override def fan = true
    override def expansion = |(FameUpgradesExpansion)
    def about = $(
        "Each clan (the seven core clans and the New Blood ones) has new abilities while its fame is at least " ~ Amount(20.hl, FameIcon()) ~ ", " ~ Amount(50.hl, FameIcon()) ~ " and (Stag) " ~ Amount(100.hl, FameIcon()) ~ ": it loses one when its fame drops below, and gets it back with the fame.",
        "Fame is public. The cards' fame (Development cards, Achievements, Unrest) counts when each card is taken, not at the end.".txt,
    ) ++ FameUpgrade.all./(u => ((u.clan.name + " Clan").hlb ~ ", " ~ Amount(u.fame.hl, FameIcon()) ~ ": " ~ u.name.hl ~ " — " ~ CombatText(u.text) ~ u.ready.not.?(" (not in the game yet)".spn(xstyles.smaller85)).|(Empty)) : Elem) ++ $(
        "Fan-made, not part of the published game.".styled(xstyles.warning),
    )
}

// Clan Fame upgrades: Marzaus's 20 and 50 fame upgrades for the New Blood clans (Horse, Ox, Rat, Squirrel, Kraken, Lynx; Discord,
// 2026-12-06). Hidden, and given to every new game (Meta.mandatoryFor); older games keep only the seven core clans' upgrades, so their
// replays don't change
case object FameUpgradesNewBlood extends GameOption with ToggleOption {
    val group = "Clan Fame upgrades".txt
    def valueOn = "New Blood clans' upgrades".txt
}

// Clan Fame upgrades: Marzaus's 20 and 50 fame upgrades for the prototype Eagle Clan (Boneyard, Foraging) and the Dragon Clan (Capture,
// Draconic Frenzy; Discord, 2026-12-13). Hidden, and given to every new game (Meta.mandatoryFor); older games keep those clans without
// upgrades, so their replays don't change. FameUpgradesEagleDragonAction(X) switches a running game
case object FameUpgradesEagleDragon extends GameOption with ToggleOption {
    val group = "Clan Fame upgrades".txt
    def valueOn = "Eagle and Dragon clans' upgrades".txt
}

// Clan Fame upgrades: Raven's Wartime Economy pays 1 resource of any kind (food, wood or lore) for each unit, as Marzaus updated it
// (Discord, 2026-12-07); before it, 1 food. Hidden, and given to every new game; older games keep paying food
case object WartimeAnyResource extends GameOption with ToggleOption {
    val group = "Clan Fame upgrades".txt
    def valueOn = "Wartime Economy: any resource".txt
}

// Robotos's "Lower skill floor Dragon variant" (Discord, northgard-fanmade-content, 2026-10-21; asked for on 2026-10-24):
// Dragon Clan's power and clan cards (CardVersions.dragonVariant in editions.scala, the rules in newblood.scala)
case object DragonVariant extends Module("Lower skill floor Dragon", "fan-made variant by Robotos") {
    override def ready = true
    override def fan = true
    def about = $(
        "Dragon Clan".hl ~ " plays by Robotos's variant: it never sacrifices its own units, and makes fewer resources out of thin air.",
        CombatText("The Sacrificial Pyre starts with 1 Dragon unit, and enemy casualties go on it after each combat, as before."),
        "Dragon harvests without a sacrifice and gets no extra food or wood; at the start of each Harvest it may put 1 unit from its reserve on an empty Pyre spot.",
        "Dragon Clan".hl ~ " (Flash): Recruit 1; with the Pyre full, may empty it for " ~ Amount(1.hl, Food.elem) ~ ".",
        "Reluctant Workforce".hl ~ ": draw 2; with the Pyre full, may empty it to draw a third card.",
        "Enthrall".hl ~ " (Flash): with the Pyre full, empty it for " ~ Amount(2.hl, FameIcon()) ~ "; then put an enemy unit from a territory adjacent to yours on it.",
        "Emptying the Pyre sends its units back to their owners' reserves. Surtr and his card don't change.",
        "Fan-made, not part of the published game.".styled(xstyles.warning),
    )
}

// Robotos's "Special Unit Hater's Bear, Rough Border's Edition" (Discord, northgard-fanmade-content, 2026-10-22; asked for by the owner on
// 2026-10-31): Kaija as a token on a border, picked as its own clan in the clan picker (factionVariants in meta.scala), the rules in
// bear-border.scala, the cards in CardVersions.bearBorder (editions.scala)
case object BearBorder extends Module("Rough border Bear", "fan-made variant by Robotos") {
    override def ready = true
    override def fan = true
    override def expansion = |(BearBorderExpansion)
    // With New Blood's and the Lion's, before Wilderness, Creatures and Warchiefs
    override def priority = -2
    def about = $(
        "Bear Clan".hl ~ " plays by Robotos's variant: " ~ "Kaija".hl ~ " is no unit but a token that lies on a border, never in a territory.",
        "Kaija".hl ~ " starts off the map. Before resolving one of its clan cards (the Bear Clan card or an upgrade, not Borgild's Shield), Bear may place it on a regular border between a territory it controls and an adjacent territory.",
        "Every clan, Bear too, treats the border with " ~ "Kaija".hl ~ " as a Rough border; a clan may discard any 1 resource to cross it as a regular border for the rest of a Move action.",
        "Bear Clan".hl ~ " (Flash): Move 1. After placing " ~ "Kaija".hl ~ " on a new border, you may collect 1 " ~ Food.elem ~ " or " ~ Wood.elem ~ " from the territories it connects.",
        "The Bear Awakens".hl ~ " (Flash): Recruit 2. For the rest of the year, Bear crosses the border with " ~ "Kaija".hl ~ " as a regular border.",
        "Protector of the Land".hl ~ ": draw 1 card for each of your territories with a Rough border (the border with " ~ "Kaija".hl ~ " counts too), at most 3.",
        "Borgild and Borgild's Shield don't change; the Shield's part about " ~ "Kaija".hl ~ " does nothing.",
        "Fan-made, not part of the published game.".styled(xstyles.warning),
    )
}

// Marzaus's "Fan creatures" (Discord, northgard-fanmade-content, 2026-10-23; asked for on 2026-10-24), a fun mode
// (creatures.scala, AggressiveCreaturesExpansion): no creature has its ability, and every creature is aggressive like the Fallen Valkyrie
case object AggressiveCreatures extends Module("Aggressive creatures", "fan-made variant by Marzaus") {
    override def ready = true
    override def fan = true
    override def expansion = |(AggressiveCreaturesExpansion)
    // After the Tower PC version's challenge, before the creatures' own abilities (Wilderness, Wastelands, Creatures)
    override def priority = -15
    override def requires = $($(ModuleOption(Creatures)))
    def about = $(
        "Creatures have no abilities, but every one of them is aggressive, like the " ~ "Fallen Valkyrie".hl ~ ":",
        "No clan shares a territory with a creature. A creature that appears or moves into a clan's territory attacks it, and units that move into a creature's territory must fight it.",
        "Creatures still move by their priorities, and their strength and fame don't change. Hrimgandr still never moves, but no longer raises Winter costs.",
        "Needs the " ~ "Creatures".hl ~ " module.",
        "Fan-made, not part of the published game.".styled(xstyles.warning),
    )
}

// The Lion Kingdom (lion.scala), a fan-made clan: the video game's Kingdom of Neustria (2026-10-21, with Robotos's Chapel and
// alternative starting deck). On whenever the Lion plays (Game.modules), like New Blood, so its option isn't listed
case object LionKingdom extends Module("Lion Kingdom", "fan-made clan") {
    override def ready = true
    override def fan = true
    override def expansion = |(LionExpansion)
    // With New Blood's, before Wilderness, Creatures and Warchiefs
    override def priority = -2
    def about = $("The video game's Kingdom of Neustria as a clan: Lords on its Defense Towers, Chapels instead of Carved Stones, and Hildegard as its warchief.")
}

// The prototype Dark Vaettir (creatures.scala; asked for on 2026-12-12): a creature on the Kickstarter list that wasn't published,
// shared by the designers' side for feedback; its two cards (beige and brown lair) go into the creature deck
case object DarkVaettirOption extends GameOption with ToggleOption {
    val group = "Prototype content".txt
    override def fold = |("Prototype content")
    def valueOn = "Dark Vaettir (creature)".txt
    override val explain = $(
        CombatText("Adds the Dark Vaettir's two cards to the creature deck: strength 7, 4 fame. It does not share its territory with players: it attacks a clan whose territory it appears or moves into, and units moving into its territory must fight it. When it attacks, the defender cannot spend food as a combat bonus."),
        "It moves to the territory with the most resources, then the most units, then the most buildings.",
        "Needs the " ~ "Creatures".hl ~ " module. Ranked.",
        "Prototype content: on the Kickstarter list but not in the published game, shared by the designers' side for feedback.".styled(xstyles.warning),
    )
    override def required(all : $[BaseOption]) = $($(ModuleOption(Creatures)))
}

// Robotos's alternative starting deck for the Lion Kingdom (Discord, 2026-10-21): 2 Adventure (Explore or Move 1), 2 Toil (Build, or
// 1 food or 1 wood) and 2 Prey (Recruit 1, or 1 fame) instead of the usual six cards. It was a setup option at first; it is the Lion's
// own deck in every new game (LionOwnDeck, 2026-10-24), and this option, now hidden, stays for the games that picked it
case object LionStartingDeck extends GameOption with ToggleOption {
    val group = "Fan content".txt
    override def fold = |("Fan content")
    def valueOn = "Lion Kingdom: alternative starting deck".txt
}

// The Lion always starts with its own deck (LionStartingDeck's), in every new game (mandatoryFor); games started before it keep the
// usual starting cards unless they picked the old option, so their replays don't change
case object LionOwnDeck extends GameOption with ToggleOption {
    val group = "Fan content".txt
    override def fold = |("Fan content")
    def valueOn = "Lion Kingdom plays its own starting deck".txt
}

// A Lord stays on its Defense Tower while the Lion has figures in the territory, so it defends it in a fight (bug report, 2026-10-25):
// it needed the Lion to control the territory alone, which an attacker moving in ends, so Lords never added their combat points and
// went back to the reserve at the next move. Hidden, and given to every new game (mandatoryFor); older games replay the old way
case object LordsWhileContested extends GameOption with ToggleOption {
    val group = "Fan content".txt
    override def fold = |("Fan content")
    def valueOn = "Lion Kingdom's Lords stay while the Lion is in the territory".txt
}

// A Lord adds its 2 combat points to every fight in its territory, the Lion attacking or defending, against a clan or a creature
// (bug report, 2026-10-25: the Lion attacked a Draugr beside its own Lord, which added nothing; the owner chose this). Hidden, and given
// to every new game (mandatoryFor); older games count the Lords only defending against a clan, and replay that way
case object LordsInEveryFight extends GameOption with ToggleOption {
    val group = "Fan content".txt
    override def fold = |("Fan content")
    def valueOn = "Lion Kingdom's Lords fight in every combat in their territory".txt
}

// The Lion's upgrade card Ost (after the video game's Faith tree entry) in place of Abundance (2026-10-25): a free Defense
// Tower, and for the rest of the year its Lords join the combats it starts next to them. Hidden, and given to every new game
// (mandatoryFor); older games keep Abundance (CardVersions.lionOst in editions.scala) and replay that way
case object LionOst extends GameOption with ToggleOption {
    val group = "Fan content".txt
    override def fold = |("Fan content")
    def valueOn = "Lion Kingdom plays Ost instead of Abundance".txt
}

// The Lion's Rise of the Twelve Peers recruits 1 unit in each territory it controls with a Chapel (2026-10-25), instead
// of in up to 2 with a Defense Tower or Training Camp. Hidden, and given to every new game (mandatoryFor); older games keep the old
// card (CardVersions.lionOst in editions.scala) and replay that way
case object LionChapelPeers extends GameOption with ToggleOption {
    val group = "Fan content".txt
    override def fold = |("Fan content")
    def valueOn = "Lion Kingdom's Rise of the Twelve Peers recruits by its Chapels".txt
}

// The Lion's Hildegard's Vow gives 2 combat points for each of its Chapels next to the fight (2026-10-25), instead of
// for each Lord (Ost brings the Lords). Hidden, and given to every new game (mandatoryFor); older games keep the old card
// (CardVersions.lionOst in editions.scala) and replay that way
case object LionChapelVow extends GameOption with ToggleOption {
    val group = "Fan content".txt
    override def fold = |("Fan content")
    def valueOn = "Lion Kingdom's Hildegard's Vow counts its Chapels".txt
}

// The Lion's Chapels give 1 lore each at harvest instead of 1 fame (2026-10-25; the planned Stoat Kingdom's give fame).
// Hidden, and given to every new game (mandatoryFor); older games keep the fame and replay that way
case object LionChapelLore extends GameOption with ToggleOption {
    val group = "Fan content".txt
    override def fold = |("Fan content")
    def valueOn = "Lion Kingdom's Chapels give lore".txt
}

// The Lion's Faith (2026-10-28): a fourth resource, 1 for each casualty its Lords or Hildegard deal in a fight and 1 for each
// Chapel at harvest (instead of lore); its clan upgrades cost Faith; Paladins (Recruit 1, and 1 more for each Faith
// paid, up to 4) in Ost's place, Rise of the Twelve Peers builds a free Defense Tower and Ost, only bringing the Lords, is the clan card. Hidden, and given to every new
// game (mandatoryFor); older games keep the lore and the earlier cards (CardVersions.lionFaith in editions.scala) and replay that way
case object LionFaith extends GameOption with ToggleOption {
    val group = "Fan content".txt
    override def fold = |("Fan content")
    def valueOn = "Lion Kingdom collects and spends Faith".txt
}

// PC version (pc.scala; asked for on 2026-11-11): a mode inspired by the Northgard video game. The map is built at setup,
// every clan starts on its Port with a Town Hall, fog of war hides what it hasn't scouted, and Explore scouts. It plays with every
// fan-made "PC" module, Minerals and the Sea module's Ports, which it turns on (and is turned off with them)
case object PCVersion extends Module("PC version", "fan-made mode") {
    override def ready = true
    override def fan = true
    override def expansion = |(PCExpansion)
    // First of all: it builds the map in place of the setup's tile placements
    override def priority = -40
    // (the Events module too since 2026-11-11, the owner)
    def needs : $[Module] = $(Creatures, Warchiefs, Sea, EventsModule, TowersModule, WarchiefsPC, MineralsModule, MilitaryModule, AggressiveCreatures, FameUpgradesModule)
    // and the map tiles of every expansion (2026-11-11)
    def tiles : $[GameOption] = $(WildernessTiles, WastelandsTiles, HorizonsTiles)
    // and picks the Fan victories it is played with by default, which can be turned off (2026-11-13)
    def victories : $[GameOption] = $(ModuleOption(FameGainsModule), DominationVictory)
    def about = $(
        "A mode inspired by the Northgard video game. The map is built at setup around a special central tile (a random one unless one is picked).",
        "Each clan starts on its " ~ "Port".hl ~ " with a " ~ "Town Hall".hl ~ " and the two small territories beside it; creatures hold the territories between the clans.",
        "Fog of war".hl ~ ": a clan sees only its territories and the ones it has scouted. Each Explore scouts one territory bordering its own; an enemy's needs an upgraded Town Hall (a build, " ~ Amount(1.hl, Stone.elem) ~ " and " ~ Amount(1.hl, Wood.elem) ~ "). A Defense Tower in the Port territory scouts the coast. A scout gives what an Explore gives: the scouted territory counts as the territory the Explore closed (" ~ Amount(1.hl, FameIcon()) ~ ", the clan powers, Lay of the Land, the Events). Figures never enter a territory their clan doesn't see.",
        "Each clan has up to " ~ 22.hl ~ " units; Winter costs " ~ Amount(5.hl, Food.elem) ~ " " ~ Amount(3.hl, Wood.elem) ~ " for 16 to 18 units, " ~ Amount(6.hl, Food.elem) ~ " " ~ Amount(4.hl, Wood.elem) ~ " for 19 or more.",
        "The " ~ "Town Hall".hl ~ " ignores 1 casualty rolled against its clan in its territory, by a clan or a creature, and creatures leave it alone in years 1 and 2. A " ~ "Port".hl ~ " gives its defender 3 combat points against an attack by sea. A " ~ "Defense Tower".hl ~ " gives 2 combat points against creatures.",
        "A Build upgrades one building at most, the Town Hall included. At the harvest, each Mine gives its Stone or is rolled for.",
        "Creatures are aggressive (no clan shares a territory with one) and have no abilities.",
        "Only Wolves and Draugr move (Myrkalfar from year 3). A Wolf killed comes back where it started, unless a clan holds that territory.",
        "A clan that ends a year without its Town Hall is out of the game; with " ~ "Domination victory".hl ~ " (under Fan victories), the last clan (or team) standing wins. The other victory conditions still apply.",
        "Picks the " ~ "Domination victory".hl ~ " and " ~ "Alternative fame gains".hl ~ " (Fan victories), which can be turned off.",
        "Turns on Creatures, Warchiefs, Sea (its Ports), Tower PC version, Warchiefs PC version, Minerals, Military paths, Aggressive creatures, Clan Fame upgrades, and the Wilderness, Wastelands and Uncharted Horizons map tiles.",
        "Fan-made, not part of the published game.".styled(xstyles.warning),
    )
}

object Module {
    // The setup screen's section of a module that isn't fan-made (2026-10-26: one section per box)
    def section(m : Module) : String = m match {
        case Creatures => "Base game"
        case Wilderness => "Wilderness expansion"
        case Wastelands => "Wastelands expansion"
        case EventsModule | Sea | VictoryModule | Solo | TrainingFields | UnchartedHorizons => "Uncharted Horizons"
        case _ => "Modules and expansions"
    }

    val all : $[Module] = $(Creatures, Warchiefs, Wilderness, Wastelands, NewBlood, EventsModule, VictoryModule, Sea, Solo, UnchartedHorizons, TeamsVariant, Teams3v3, Teams2v2v2, TrainingFields, MineralsModule, TowersModule, WarchiefsPC, MilitaryModule, FameGainsModule, FameUpgradesModule, DragonVariant, AggressiveCreatures, LionKingdom, BearBorder, PCVersion)

    // The team variants and the number of players each one needs
    val teams : Map[Module, Int] = Map(TeamsVariant -> 4, Teams3v3 -> 6, Teams2v2v2 -> 6)

    // How many teams each variant has
    val sides : Map[Module, Int] = Map(TeamsVariant -> 2, Teams3v3 -> 2, Teams2v2v2 -> 3)
}

// WILDERNESS AND WASTELANDS: each expansion is two modules, its Environment tiles and its creatures, and each has bans (asked for by
// Robotos on 2026-10-26: Wilderness tiles with the base game's creatures only, no Ruins or Graveyard, no Hvedrung). Any part turns
// the expansion's code on (Meta.has); Wild.tilesOn, Wild.creaturesOn, Waste.tilesOn and Waste.creaturesOn say which. Games made
// before have ModuleOption(Wilderness) or ModuleOption(Wastelands), both parts, which are no longer offered (Meta.hiddenOptions)
case object WildernessTiles extends GameOption with ToggleOption with ImportantOption {
    val group = "Wilderness expansion".txt
    def valueOn = "Environment tiles".txt
    override val explain = $(
        "The Great Lake, two Geysers, two Ruins, the Swamp, the Poisonous Swamp and two High Peaks are shuffled into the map tiles after setup. Impassable borders (orange lines) can't be crossed.",
        "With the " ~ "Creatures".hl ~ " module, the Ancestral Graveyard (Spectral Warriors) and the Wyvern's Den (the Wyvern) are added too.",
        "Single tiles can be left out under " ~ "Ban Environment tiles".hl ~ ".",
    )
}

case object WildernessCreatures extends GameOption with ToggleOption with ImportantOption {
    val group = "Wilderness expansion".txt
    def valueOn = "Wilderness creatures".txt
    override val explain = $(
        "The Draugr Jötnar, the Eldthursar and Hvedrung join the creature deck.",
        "Needs the " ~ "Creatures".hl ~ " module. The Spectral Warriors and the Wyvern come with their tiles, the Ancestral Graveyard and the Wyvern's Den (" ~ "Environment tiles".hl ~ "). Single creatures can be left out under " ~ "Ban creatures".hl ~ ".",
    )
    override def required(all : $[BaseOption]) = $($(ModuleOption(Creatures)))
}

case object WastelandsTiles extends GameOption with ToggleOption with ImportantOption {
    val group = "Wastelands expansion".txt
    def valueOn = "Environment tiles".txt
    override val explain = $(
        "Seven Environment tiles (the Kobold Camp, the Jötnar Camp with Jötunn Blainn, Naströnd, Landvidi, Thor's Wrath, Urdarbrunn and Vedrfolnir) are shuffled into the map tiles after setup; with the Wilderness Environment tiles, twelve of both are drawn.",
        "A Central tile can replace the starting tile (" ~ "Central tile".hl ~ " below, also offered without this module). Single tiles can be left out under " ~ "Ban Environment tiles".hl ~ ".",
    )
}

case object WastelandsCreatures extends GameOption with ToggleOption with ImportantOption {
    val group = "Wastelands expansion".txt
    def valueOn = "Wastelands creatures".txt
    override val explain = $(
        "Rock Golems, Myrkalfar, Giant Boars, Kobolds and Valdemar join the creature deck.",
        "Needs the " ~ "Creatures".hl ~ " module. Single creatures can be left out under " ~ "Ban creatures".hl ~ ".",
    )
    override def required(all : $[BaseOption]) = $($(ModuleOption(Creatures)))
}

// An Environment tile left out of the pile; the two Geysers, Ruins and High Peaks are banned together (Wild.tiles, Waste.tiles)
case class BanEnvironment(id : String) extends GameOption with ToggleOption {
    val group = "Ban Environment tiles".txt
    override def fold = |("Ban Environment tiles")
    def wild = id.startsWith("wild-")
    def valueOn = BanEnvironment.name(id).txt
    override def decorate(e : Elem) = e ~ " " ~ ("(" + wild.?("Wilderness").|("Wastelands") + BanEnvironment.creatureOnly.has(id).??(", Creatures module") + ")").spn(xstyles.smaller85)
    override val explain = $(("Leaves the " ~ BanEnvironment.name(id).hl ~ " out of the Environment tiles."))
    override def required(all : $[BaseOption]) = $($(wild.?(WildernessTiles).|(WastelandsTiles)))
}

object BanEnvironment {
    val creatureOnly = $("wild-graveyard", "wild-den")
    val all : $[BanEnvironment] = ($("wild-lake", "wild-geyser", "wild-ruins", "wild-swamp", "wild-poison", "wild-peaks") ++ creatureOnly ++ Tiles.wastelands./(_.id))./(BanEnvironment(_))

    def name(id : String) : String = id match {
        case "wild-lake" => "Great Lake"
        case "wild-geyser" => "Geysers (both)"
        case "wild-ruins" => "Ruins (both)"
        case "wild-swamp" => "Swamp"
        case "wild-poison" => "Poisonous Swamp"
        case "wild-peaks" => "High Peaks (both)"
        case "wild-graveyard" => "Ancestral Graveyard (Spectral Warriors)"
        case "wild-den" => "Wyvern's Den (the Wyvern)"
        case _ => Waste.name(id)
    }

    def allowed(tile : String, options : $[BaseOption]) = options.of[BanEnvironment].exists(b => tile == b.id || tile.startsWith(b.id + "-")).not
}

// A Wilderness or Wastelands creature left out of the creature deck (Creature.deck)
case class BanCreature(id : String) extends GameOption with ToggleOption {
    val group = "Ban creatures".txt
    override def fold = |("Ban creatures")
    def kind = BanCreature.kinds.%(_.id == id).head
    def wild = Creature.wild.exists(_.kind == kind)
    def valueOn = kind.title.txt
    override def decorate(e : Elem) = e ~ " " ~ ("(" + wild.?("Wilderness").|("Wastelands") + ")").spn(xstyles.smaller85)
    override val explain = $((kind.title.hl ~ ": " ~ CombatText(kind.text)))
    override def required(all : $[BaseOption]) = $($(wild.?(WildernessCreatures).|(WastelandsCreatures)))
}

object BanCreature {
    val kinds : $[CreatureKind] = (Creature.wild ++ Creature.waste)./(_.kind).distinct
    val all : $[BanCreature] = kinds./(k => BanCreature(k.id))

    def allowed(kind : CreatureKind, options : $[BaseOption]) = options.of[BanCreature].exists(_.id == kind.id).not
}

case class ModuleOption(module : Module) extends GameOption with ToggleOption with ImportantOption {
    // The Warchiefs module has its own section, with its parts (WarchiefsChoice); fan-made modules have theirs, Fan content;
    // the core box's Creatures is under Base game, with More Creatures, and Events and Sea under Uncharted Horizons, with its map tiles
    val group = (module == Warchiefs).?(WarchiefsChoice.group).|(FanVictories.modules.has(module).?(FanVictories.group).|(module.fan.?("Fan content").|(Module.section(module))).txt)
    // Fan content folds like the single-choice sections (2026-10-29), and so do the Fan victories
    override def fold = FanVictories.modules.has(module).?(|(FanVictories.group)).|(module.fan.?("Fan content"))
    def valueOn = (module == Warchiefs).?("Full expansion: warchief pawns and upgrade cards").|((module == Creatures).?("Creatures module").|(module.label)).txt
    override def forcedOff(all : $[BaseOption]) = (module == Warchiefs).??(WarchiefsChoice.others(this))
    override val explain = module.about ++ module.ready.not.$("Not implemented yet.".styled(xstyles.warning))
    // A module that isn't ready requires itself, so it can never be turned on
    override def required(all : $[BaseOption]) = module.ready.?(module.requires).|($($[BaseOption](this)))
    // The PC version turns on the modules it plays with, and is turned off with any of them
    override def forcedOn(all : $[BaseOption]) = (module == PCVersion).??(PCVersion.needs./(ModuleOption) ++ PCVersion.tiles)
    // and picks the Domination and Alternative fame gains victories, which can be turned off (2026-11-13)
    override def alsoOn(all : $[BaseOption]) = (module == PCVersion).??(PCVersion.victories)
}
