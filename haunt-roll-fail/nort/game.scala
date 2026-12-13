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

import hrf.elem._

import nort.elem._


// Who plays: a clan, or in an Adset game (adset.scala) a seat that drafts its clan during setup
trait Player extends BasePlayer

// An Adset player, before and after drafting a clan (Game.ptf gives the clan)
case class Seat(n : Int) extends Player with Elementary with Record {
    def short = "P" + n
    def name = "Player #" + n
    def elem : Elem = name.hh
}

// A clan's name shows in the color its player picked
trait Faction extends NamedToString with Styling with GameElementary with Player with Record {
    def short = name
    def style = name.toLowerCase
    def elem(implicit game : Game) : Elem = (name + (this == Lion).?(" Kingdom").|((this != Automa).??(" Clan"))).styled(game.colors.get(this)./(c => c : Styling).|(this))(styles.title)(xstyles.bold)
}

// The seven clans of the core game
case object Bear extends Faction
case object Boar extends Faction
case object Goat extends Faction
case object Raven extends Faction
case object Snake extends Faction
case object Stag extends Faction
case object Wolf extends Faction

// The solo opponent (Uncharted Horizons' Solo module, automa.scala): a neutral clan with two Leaders, played by its cards
case object Automa extends Faction

// The seven clans of the New Blood expansion (newblood.scala)
case object Dragon extends Faction
case object Horse extends Faction
case object Kraken extends Faction
case object Lynx extends Faction
case object Ox extends Faction
case object Rat extends Faction
case object Squirrel extends Faction

// The fan-made Lion Kingdom (lion.scala)
case object Lion extends Faction

// The prototype Eagle Clan is in eagle.scala


// Player colors mark a player's units and starting cards; they are not tied to the clan
trait PlayerColor extends NamedToString with Styling with Elementary with Record {
    def id = name.toLowerCase
    // The one colour of the player everywhere: their territories on the map, the fame border dashes of the closed
    // ones they control, and their player and warchief names (2026-11-10: red first, on 2026-11-04 and 07,
    // then every colour; yellow is its units' bright yellow, which the names had since 2026-10-18)
    def hex = this match {
        case Blue => "#4e78bc"
        case Red => "#ff0000"
        case Yellow => "#fbfb05"
        case Purple => "#a56ca5"
        case Green => "#4f9e3a"
        case Orange => "#ff7a1a"
    }
    // The colour of the player's name and warchief's name in the panels and the log: the same as the territories
    def ink = hex
    // The banner on the starting cards: orange has no cards of its own and uses yellow's
    def cards = this match {
        case Orange => "yellow"
        case c => c.id
    }
    override def elem : Elem = name.styled(this)
}

case object Blue extends PlayerColor
case object Red extends PlayerColor
case object Yellow extends PlayerColor
case object Purple extends PlayerColor
case object Green extends PlayerColor
// The sixth player's color; there are no orange starting cards, so orange uses the yellow ones
case object Orange extends PlayerColor

object PlayerColor {
    val all : $[PlayerColor] = $(Blue, Red, Yellow, Purple, Green, Orange)
}


// Shown as its icon (ui-food, ui-wood, ui-lore), with the name as the text alternative
trait Resource extends NamedToString with Styling with Elementary with Record {
    override def elem : Elem = Image("ui-" + name.toLowerCase, styles.inlineIcon).alt(name)
}

case object Food extends Resource
case object Wood extends Resource
case object Lore extends Resource
// The Lion Kingdom's Faith (LionFaith, lion.scala): only the Lion has it, so it isn't in Resource.all
case object Faith extends Resource

object Resource {
    val all : $[Resource] = $(Food, Wood, Lore)

    // The resources f trades: the Lion's Faith too
    def of(f : Faction)(implicit game : Game) : $[Resource] = LionExpansion.faith(f).?(all :+ Faith).|(all)
}


trait GameImplicits {
    implicit def factionToState(f : Faction)(implicit game : Game) : FactionState = game.states(f)

    def log(s : Any*)(implicit game : Game) {
        game.log(s : _*)
    }

    implicit class FactionEx(f : Faction)(implicit game : Game) {
        def log(s : Any*) { if (game.logging) game.log((f +: s.$) : _*) }
    }

    def options(implicit game : Game) = game.options
    def factions(implicit game : Game) = game.factions
}


class FactionState(val faction : Faction)(implicit game : Game) {
    var food = 0
    var wood = 0
    var lore = 0
    // The Lion Kingdom's Faith (LionFaith)
    var faith = 0
    var fame = 0

    // Units on the map, with the warchief (Warchiefs module); Horse Clan's second warchief, Brok, counts too
    def units = game.onMap(faction) + game.chiefs.contains(faction).??(1) + ((faction == Horse && game.brok.any) || (faction == Automa && game.leader2.any)).??(1) + game.blainnOf(faction).any.??(1) + SeaExpansion.raiders(faction)

    // The units Winter costs count: Warchiefs PC version leaves the warchief out; Brundr and Kaelinn count in games with LynxesCostWinter
    def winterUnits = units - (game.pcChief(faction) && game.chiefs.contains(faction)).??(1) + (faction == Lynx && game.options.has(LynxesCostWinter)).??(game.lynxes.num)

    var draw : $[Card] = $
    var hand : $[Card] = $
    var active : $[Card] = $
    var discard : $[Card] = $

    var upgrades : $[Card] = $

    // The Development cards, Achievements and clan upgrades taken, in order (display only: CardsTaken, rebuilt by replaying)
    var taken : $[Card] = $

    // Cards drawn by a card effect, before choosing what to keep
    var drawn : $[Card] = $

    var passed = false

    // Cards played this year (Legendary Heroes)
    var played : $[Card] = $
    // Future Sight was played this year: no card when passing
    var foresaw = false
    // Conqueror was played this year
    var conqueror = false

    // Achievements taken by Future Sight or at Mimirsbrunn in the last year, kept face down beside the clan board (AchievementsAside)
    var aside : $[Card] = $

    def deck = draw ++ hand ++ active ++ discard ++ aside

    def unrest = deck.count(_ == UnrestCard)

    def resources = food + wood + lore + faith

    def has(r : Resource) = r match {
        case Food => food
        case Wood => wood
        case Lore => lore
        case Faith => faith
    }

    def gain(r : Resource, n : Int) = r match {
        case Food => food += n
        case Wood => wood += n
        case Lore => lore += n
        case Faith => faith += n
    }

    // Minerals module (minerals.scala): the Stone, Iron and Gem tokens held, each worth two resources
    var minerals : Map[Mineral, Int] = Map()

    def mineral(m : Mineral) = minerals.getOrElse(m, 0)

    def gainMineral(m : Mineral, n : Int) { minerals += m -> (mineral(m) + n) }

    def mineralCount = minerals.values.sum

    // Fame gained or lost, with where it came from, for the end screen's table (game.fameFrom)
    def addFame(n : Int, source : FameSource) {
        fame += n
        game.fameFrom += (faction, source) -> (game.fameFrom.getOrElse((faction, source), 0) + n)
    }
}


object Winter {
    // Food and wood owed for the number of units on the map
    def cost(units : Int)(implicit game : Game) : (Int, Int) =
        if (units <= 3) (0, 0)
        else if (units <= 6) (1, 0)
        else if (units <= 9) (2, 0)
        else if (units <= 12) (3, 1)
        else if (units <= 15 || armyCap.not) (4, 2)
        else if (units <= 18) (5, 3)
        else (6, 4)

    // PC version (PCArmyCap): 22 units, and Winter costs going on past 15 units, from Marzaus's "Army cap"
    def armyCap(implicit game : Game) = PCExpansion.on && game.options.has(PCArmyCap)

    // The chart's rows
    def rows(implicit game : Game) : $[(Int, Int)] = $((0, 3), (4, 6), (7, 9), (10, 12)) ++ armyCap.?($((13, 15), (16, 18), (19, 99))).|($((13, 99)))
}

// What a clan is set to collect at the next harvest, as things stand (shown in the player panels)
case class HarvestForecast(food : Int, wood : Int, lore : Int, fame : Int, faith : Int = 0)

// Harvest amounts, shared by HarvestAction and the forecast in the player panels
object Harvest {
    // A Wolf creature leaves only the buildings' fame and resources;
    // the Wyvern's Den (Wilderness) gives its own fame instead;
    // Events: Frozen Sea gives 1 fame per territory instead; Bountiful Year's territory gives none
    // Wastelands: a Kobold's territory gives no fame, its buildings' included
    def territoryFame(f : Faction)(implicit game : Game) : Int = {
        val territories = game.controlled(f).%(t => game.koboldIn(t).not)

        if (game.eventIs("frozen-sea"))
            territories.%(t => game.wolfIn(t).not).%(t => Wild.denIn(t).not).num
        else
            territories.%(game.board.closed).%(t => game.wolfIn(t).not).%(t => Wild.denIn(t).not).%(EventsExpansion.fameFrom)./(t => (game.board.tiles(t) >= 3).?(2).|(1)).sum
    }

    def altarFame(f : Faction)(implicit game : Game) : Int = 3 * game.controlled(f).%(t => game.koboldIn(t).not)./~(game.working).count(_ == AltarOfKings)

    def resources(f : Faction)(implicit game : Game) : (Int, Int, Int) = {
        val (food, wood, lore) = game.controlled(f)./(EventsExpansion.harvest).foldLeft((0, 0, 0))((a, b) => (a._1 + b._1, a._2 + b._2, a._3 + b._3))
        // Clan Fame upgrades: Boar's Legacy (Altars of Kings), Stag's Glory of the Clan (Food Silos)
        val (xf, xw, xl) = FameUpgradesExpansion.harvest(f)
        (food + xf, wood + xw, lore + xl)
    }

    // Leaves out the choices made during the harvest: Snake's Scorched Earth and the New Blood clan powers' extra resource
    def forecast(f : Faction)(implicit game : Game) : HarvestForecast = {
        // Dragon Clan harvests only after a sacrifice on its Pyre: nothing if it chose not to, or has nothing to sacrifice or place
        // (not in Robotos's Dragon variant, DragonVariant)
        if (f == Dragon && NewBloodExpansion.variant.not && (game.dragonHarvest.has(false) || (game.dragonHarvest.none && NewBloodExpansion.sacrificeOptions(f).not)))
            return HarvestForecast(0, 0, 0, 0)

        val (food, wood, lore) = resources(f)
        val (wildFame, wildFood) = game.has(Wilderness).?(WildernessExpansion.forecast(f)).|((0, 0))
        val (wasteFame, wasteFood, wasteLore) = game.has(Wastelands).?(WastelandsExpansion.forecast(f)).|((0, 0, 0))

        HarvestForecast(food + wildFood + wasteFood, wood, lore + wasteLore + LionExpansion.chapelLore(f), territoryFame(f) + altarFame(f) + FameUpgradesExpansion.foraging(f) + LionExpansion.chapelFame(f) + wildFame + wasteFame, LionExpansion.chapelFaith(f))
    }
}


case class StartAction(version : String) extends StartGameAction with GameVersion
case class ShuffledEarlyAction(shuffled : $[Card]) extends ShuffledAction[Card]
case class ShuffledAdvancedAction(shuffled : $[Card]) extends ShuffledAction[Card]
case class ShuffledAchievementsAction(shuffled : $[Card]) extends ShuffledAction[Card]
case class ShuffleStartingDecksAction(l : $[Faction]) extends ForcedAction
case class ShuffledStartingDeckAction(f : Faction, shuffled : $[Card], l : $[Faction]) extends ShuffledAction[Card]
case class FirstPlayerAction(random : Faction) extends RandomAction[Faction]

case class DrawCardsAction(f : Faction, n : Int, then : ForcedAction) extends ForcedAction
case class DrawTempAction(f : Faction, n : Int, then : ForcedAction) extends ForcedAction
case class ShuffledDiscardAction(f : Faction, shuffled : $[Card], then : ForcedAction) extends ShuffledAction[Card]

case object StartYearAction extends ForcedAction
case object RevealDevelopmentsAction extends ForcedAction
case object ActionsPhaseAction extends ForcedAction
// stage 0: start of the turn, 1: a Flash card was played, 2: the main card was played
case class TurnAction(f : Faction, stage : Int) extends ForcedAction
case class NextTurnAction(f : Faction) extends ForcedAction

// The six choices at the start of a turn; all but Pass then show the hand, where tapping a card does it
trait TurnMode extends NamedToString with Record
case object PlayMode extends TurnMode
case object WaitMode extends TurnMode
case object ReplaceMode extends TurnMode
case object RemoveMode extends TurnMode
case object UpgradeMode extends TurnMode

object LoreIcon {
    def apply() : Elem = Lore.elem
}

// A number and its icon ("3 [food]"), which never wrap apart; numbers and icons given separately to log() and actions are glued the same way
object Amount {
    def apply(n : Elem, e : Elem) : Elem = GluesToNumber(n, e)
    def apply(n : Int, e : Elem) : Elem = GluesToNumber(n.hl, e)
}

// Fame, shown as the crown of the fame tokens
object FameIcon {
    def apply() : Elem = Image("ui-fame", styles.inlineIcon).alt("fame")
}

// Combat points and casualties, shown as the axe and the skull of the battle die
object CombatIcon {
    def axe : Elem = Image("ui-axe", styles.inlineIcon).alt("combat points")
    def skull : Elem = Image("ui-skull", styles.inlineIcon).alt("casualties")

    // n combat points or n casualties, for counts in sentences
    def axes(n : Int) : Elem = Amount(n.hl, axe)
    def skulls(n : Int) : Elem = Amount(n.hl, skull)
}

// Rules text with its combat words drawn as the die icons: "combat point(s)", "point(s)" after a number, "any", "bonus" or "more",
// "casualty", "casualties", "axe(s)" and "skull(s)"; any other "point" (a starting point) stays a word
object CombatText {
    private val words = """\b((?:\d+ |any |bonus |more )?)(combat points?|points?|casualty|casualties|axes?|skulls?)\b""".r

    def apply(s : String) : Elem = {
        var at = 0
        val parts = words.findAllMatchIn(s).toList.flatMap { m =>
            val word = m.group(2)
            val icon =
                if (word.startsWith("casualt") || word.startsWith("skull")) |(CombatIcon.skull)
                else if (word.startsWith("combat") || word.startsWith("axe") || m.group(1).nonEmpty) |(CombatIcon.axe)
                else None
            icon./ { i =>
                val n = m.group(1).trim
                val number = n.nonEmpty && n.forall(_.isDigit)
                // A number stays on the same line as its icon
                val before = Text(s.substring(at, number.?(m.start(1)).|(m.start(2))))
                at = m.end(2)
                $(before, number.?(Amount(Text(n), i)).|(i))
            }.|($)
        }
        (parts :+ Text(s.substring(at))).filter(_ != Text("")).merge
    }
}

// The player panels' icons: a unit (the figure on the Recruit card), the cards to draw (yellow), in hand (green), played this year (white) and discarded (red), and the first player marker
object UnitIcon {
    def apply() : Elem = Image("ui-unit", styles.inlineIcon).alt("units")
}

// The units left in the supply: the unit figure's silhouette
object SupplyIcon {
    def apply() : Elem = Image("ui-unit-supply", styles.inlineIcon).alt("units in the supply")
}

// The units away on Raids (Sea module): a longship
object ShipIcon {
    def apply() : Elem = Image("ui-ship", styles.inlineIcon).alt("raiding")
}

object CardIcon {
    def draw : Elem = Image("ui-card-draw", styles.inlineIcon, styles.cardIcon).alt("to draw")
    def hand : Elem = Image("ui-card-hand", styles.inlineIcon, styles.cardIcon).alt("in hand")
    def active : Elem = Image("ui-card-played", styles.inlineIcon, styles.cardIcon).alt("played this year")
    def discard : Elem = Image("ui-card-discard", styles.inlineIcon, styles.cardIcon).alt("discarded")
}

// The player panels' Harvest and Winter rows: a wheat sheaf and a snowflake (drawn by nort/tools/panel-icons.py)
object SeasonIcon {
    def harvest : Elem = Image("ui-harvest", styles.inlineIcon).alt("Harvest")
    def winter : Elem = Image("ui-winter", styles.inlineIcon).alt("Winter")
}

// A clan played by a bot: before its name in the player panel (nort/tools/player-type-icons.py)
object BotIcon {
    def apply() : Elem = Image("ui-bot", styles.inlineIcon).alt("Bot")
}

object FirstPlayerIcon {
    def apply() : Elem = Image("ui-first-player", styles.inlineIcon).alt("First player")
}

object TurnModeLabel {
    def apply(m : TurnMode) : Elem = m match {
        case PlayMode => "Play cards".txt ~ " (" ~ 1.hl ~ " + any " ~ "⚡".hl ~ ")"
        case WaitMode => "Wait".txt
        case ReplaceMode => "Replace card for".txt ~ " " ~ Amount(1.hl, LoreIcon())
        case RemoveMode => "Remove card for".txt ~ " " ~ Amount(2.hl, LoreIcon())
        case UpgradeMode => "Upgrade for".txt ~ " " ~ Amount(3.hl, LoreIcon())
    }
}

// The same for f: the Lion Kingdom's upgrades cost Faith (LionFaith), and Robotos's 2
case class TurnModeText(f : Faction, m : TurnMode) extends GameElementary {
    def elem(implicit game : Game) = m match {
        case UpgradeMode => "Upgrade for".txt ~ " " ~ Amount(game.upgradeCost(f).hl, LionExpansion.upgradeResource(f).elem)
        case m => TurnModeLabel(m)
    }
}

case class TurnModeAction(self : Faction, mode : TurnMode) extends BaseAction("Your turn")(TurnModeText(self, mode)) with Soft

// Cards in hand once a choice is made, shown as their images: tapping one does it (no full screen view until the turn ends)
trait HandChoice

// A card in f's hand, with its copies stacked behind it (Card.handStack)
object InHand {
    def apply(f : Faction, c : Card) = (g : Game) => c.handStack(g.states.get(f)./(_.hand.count(c)).|(1))
}

// stage 0: the first card of the turn, 1: after a Flash card, 2: after the main card (only Flash cards left)
case class PlayCardAction(self : Faction, card : Card, stage : Int) extends BaseAction((stage == 2).?("Play a Flash card").|("Play a card"))(InHand(self, card)) with ViewObject[Card] with HandChoice { def obj = card }
case class WaitCardAction(self : Faction, card : Card) extends BaseAction("Wait with a card")(InHand(self, card)) with ViewObject[Card] with HandChoice { def obj = card }
case class ReplaceCardAction(self : Faction, card : Card) extends BaseAction("Replace a card for", 1.hl, LoreIcon())(InHand(self, card)) with ViewObject[Card] with HandChoice { def obj = card }
case class RemoveCardAction(self : Faction, card : Card) extends BaseAction("Remove a card from the game for", 2.hl, LoreIcon())(InHand(self, card)) with ViewObject[Card] with HandChoice { def obj = card }
// Upgrade: first the clan upgrade to take, then the card from hand (one row), then Remove or Wait with it
case class UpgradePickAction(self : Faction, upgrade : Card) extends BaseAction("Upgrade for", 3.hl, LoreIcon(), Comma, "take")(upgrade.handImg) with Soft with ViewObject[Card] with HandChoice { def obj = upgrade }
case class UpgradeSacrificeAction(self : Faction, card : Card, upgrade : Card) extends BaseAction("Upgrade to", upgrade, Comma, "choose a card to remove or wait with")(InHand(self, card)) with Soft with ViewObject[Card] with HandChoice { def obj = card }
case class UpgradeCardAction(self : Faction, card : Card, upgrade : Card, remove : Boolean) extends BaseAction("Upgrade to", upgrade, Comma, "with", card)(remove.?("Remove".txt ~ " (out of the game)").|("Wait".txt ~ " (to the played cards)"))
// Cards in hand while they can't be tapped: during your turn once a choice is made, they don't open full screen
case class HandInfoAction(self : Faction, title : Elem, card : Card, n : Int = 1) extends BaseInfo(title)(card.handStack(n)) with ViewObject[Card] { def obj = card }
// The Winter cost chart, opened from a player panel
case class WinterChart(f : Faction)
case class RobotosInfo(f : Faction)
// Tapping the bot icon before a clan's name in its panel: the bot's level
case class PlayerTypeInfo(f : Faction)
// Tapping a player's name or clan in its panel shows the clan's abilities, upgrades and warchief, as the clan picker's i button does
case class ClanInfo(f : Faction)
// Tapping a piece on the map: a clan token (Kaija, Brundr and Kaelinn, High Tide, Scorched Earth) shows the clan's cards, a warchief its board and card
case class ClanAbilityInfo(f : Faction)
case class WarchiefInfo(f : Faction)

// The fold tab on the shared cards strip (ui.scala)
case object CourtToggle

// A player's discard pile, opened from the action pane
case class DiscardPile(f : Faction)
// A player's active cards (played this year), opened from the white card in its panel
case class ActiveCards(f : Faction)
// A player's Lore Tree (the clan upgrades left), opened from the lore in its panel
case class LoreTree(f : Faction)
// A card of a pile shown full screen, and the pile to go back to (DiscardPile, ActiveCards, LoreTree)
case class PileCard(card : Card, back : Any)
// Tapping a clan's fame in its panel: the Development cards, Achievements and clan upgrades it took (with Alternative fame gains, then that view)
case class CardsTaken(f : Faction)
// Tapping Dragon Clan's Sacrificial Pyre in its panel shows it full size
case object PyreView
// Tapping Ox Clan's Ancestral Equipment tokens in its panel shows all seven, what each does and where it is
case object GearView
// Tapping an Ancestral Equipment token on the map says what it does and how Ox Clan takes it
case class GearTokenInfo(space : SpaceRef, n : Int)
// Tapping Kraken Clan's High Tide tokens in its panel shows what they do and where they are
case object TideView
// Cards shown while there is nothing to do with them; clicking one opens it full screen
case class CardInfoAction(self : Faction, title : Elem, card : Card, n : Int = 1) extends BaseInfo(title)(card.handStack(n)) with ViewObject[Card] with OnClickInfo { def obj = card ; def param = card }
case class PassAction(self : Faction) extends BaseAction("Your turn")("Pass")
case class EndTurnAction(self : Faction) extends BaseAction("Actions")("End turn")
// Resolve a played card that nobody cancelled
case class PlayResolveAction(f : Faction, card : Card, stage : Int) extends ForcedAction
// Resolve a card's effect (also for effects copied from other cards)
case class ResolveEffectAction(f : Faction, e : Effect, then : ForcedAction) extends ForcedAction

case class ResolveDrawnAction(f : Faction, keep : Int, discard : Int, back : Int, then : ForcedAction) extends ForcedAction
case class KeepDrawnAction(self : Faction, card : Card, keep : Int, discard : Int, back : Int, then : ForcedAction) extends BaseAction("Keep", (keep > 1).?(keep.hl ~ " cards").|("a card"))(card)
case class DiscardDrawnAction(self : Faction, card : Card, keep : Int, discard : Int, back : Int, then : ForcedAction) extends BaseAction("Discard", (discard > 1).?(discard.hl ~ " cards").|("a card"))(card)
case class ReturnDrawnAction(self : Faction, card : Card, keep : Int, discard : Int, back : Int, then : ForcedAction) extends BaseAction("Return to the top of the draw pile", "(the last one ends on top)")(card)
case class NegotiationTakeAction(self : Faction, card : Card, then : ForcedAction) extends BaseAction("Negociation", "take a card from the discard pile")(card)
case class NegotiationDrawAction(self : Faction, then : ForcedAction) extends BaseAction("Negociation")("Draw a card")
case class ResourcefulAction(f : Faction, then : ForcedAction) extends ForcedAction
case class ResourcefulPayAction(self : Faction, pay : $[Resource], then : ForcedAction) extends BaseAction("Resourceful People", "pay any 3 resources to draw 1 more card")("Pay", pay./(_.elem).join(" "))
case class PickCardAction(self : Faction, card : Card) extends BaseAction("Take a card")(card.handImg) with ViewObject[Card] { def obj = card }

// Snake Clan may take one resource from the territory with its Scorched Earth token
case object ScorchedHarvestAction extends ForcedAction
case object CreaturePhaseAction extends ForcedAction
case class PassedAction(f : Faction) extends ForcedAction
case class ScorchedTakeAction(self : Faction, r : |[Resource]) extends BaseAction("Scorched Earth".hl, "take one resource from", ScorchedEarthPlace)(r./(_.elem).|("Take nothing".txt))
case class HarvestAction(take : |[Resource]) extends ForcedAction
case class AfterHarvestAction(then : ForcedAction) extends ForcedAction
case class TradeAction(f : Faction, then : ForcedAction) extends ForcedAction
case class TradeForAction(self : Faction, pay : $[Resource], gain : Resource, then : ForcedAction) extends BaseAction("Trade", "three resources for one")("Pay", pay./(_.elem).join(" "), "for", gain)
// Team play: one resource for one of a teammate's
case class TeamTradeAction(self : Faction, mate : Faction, give : Resource, take : Resource, then : ForcedAction) extends BaseAction("Trade with", mate, "one for one")("Give", give, "for", take)
// The trades, every player at once: each trades until "Done trading"; done holds those who are done
case class TradePhaseAction(done : $[Faction], then : ForcedAction) extends ForcedAction
case class TradeDoneAction(self : Faction, then : TradePhaseAction) extends BaseAction(None)("Done trading")
// Team play in the trading phase: a 1:1 trade with a teammate is an offer, made only if the teammate accepts it
// (from gives give and gets take); the proposer waits for the answer
case class TeamOfferAction(self : Faction, mate : Faction, give : Resource, take : Resource, then : TradePhaseAction) extends BaseAction("Offer", mate, "a trade, one for one")("Give", give, "for", take)
case class TeamAcceptAction(self : Faction, from : Faction, give : Resource, take : Resource, then : TradePhaseAction) extends BaseAction(from, "offers you", 1.hl, give, "for your", 1.hl, take)("Accept")
case class TeamDeclineAction(self : Faction, from : Faction, give : Resource, take : Resource, then : TradePhaseAction) extends BaseAction(from, "offers you", 1.hl, give, "for your", 1.hl, take)("Decline")
// A pending offer (game state only, never recorded)
case class TradeOffer(from : Faction, to : Faction, give : Resource, take : Resource)
case object WinterAction extends ForcedAction
// Winter, clan by clan in turn order, with the TakeUnrestCard option: a clan that can't pay takes its Unrest card by tapping it
// (or, with none left, UnrestGoneAction: taps to lose 5 fame and discard the top card of its draw pile)
case class WinterPayAction(l : $[Faction]) extends ForcedAction
case class TakeUnrestAction(self : Faction, units : Int, rest : $[Faction]) extends BaseAction("Winter: not enough to pay for", units.hl, "units", Comma, "take an", UnrestCard, "card")(UnrestCard.handImg) with ViewObject[Card] { def obj = UnrestCard }
case class UnrestGoneAction(self : Faction, units : Int, rest : $[Faction]) extends BaseAction("Winter: not enough to pay for", units.hl, "units", Comma, "and no", UnrestCard, "cards left")("Lose", 5.hl, FameIcon(), "and discard the top card of your draw pile")
// A one-time fix for games started before ChooseCasualties, added to a live game's log by hand (an hrf-games fix): turns the
// option on from here, then goes on with then. Turning it on for the whole game would change its earlier fights
case class ChooseCasualtiesAction(then : ForcedAction) extends ForcedAction with SkipValidate
// The same for KnowledgeEachTerritory (Kraken's Knowledge from Beyond as printed, newblood.scala)
case class KnowledgeEachTerritoryAction(then : ForcedAction) extends ForcedAction with SkipValidate
// The same for KrakenMovesTide (newblood.scala)
case class KrakenMovesTideAction(then : ForcedAction) extends ForcedAction with SkipValidate
// The same for AchievementsAside (Future Sight's and Mimirsbrunn's Achievements kept aside, effects.scala)
case class AchievementsAsideAction(then : ForcedAction) extends ForcedAction with SkipValidate
// The same for EndOfYearAfterGeysers (the End of the Year goes on through every expansion after the Geysers, wilderness.scala)
case class EndOfYearAfterGeysersAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to MielikkiAgainstCreatures (an hrf-games fix)
case class MielikkiAgainstCreaturesAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to SailOnFromPort (an hrf-games fix)
case class SailOnFromPortAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to PCVedrfolnirReveal (an hrf-games fix)
case class PCVedrfolnirRevealAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to PCVedrfolnirNoTile (an hrf-games fix)
case class PCVedrfolnirNoTileAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to PCMineChoice (an hrf-games fix)
case class PCMineChoiceAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Turns Alternative fame gains on in a running game (an hrf-games fix; Winter for Clan, 2026-11-13): each clan gets the fame
// the module would have given it so far (worked out from the game's log), then the Achievements are dealt as at setup
case class FameGainsOnAction(clans : $[Faction], fame : $[Int], then : ForcedAction) extends ForcedAction with SkipValidate
// Turns Clan Fame upgrades off in a running game (an hrf-games fix; Valhalla in Fame, 2026-12-13: the prototype Eagle Clan has no
// upgrades): the abilities, sheep and tamed creature go, and the fame the module gave for cards and took for Unrest is put back, as the
// game now counts them at the end (finalFame)
case class FameUpgradesOffAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to PCNavalPort, PCHallShield or PCHallSafe (an hrf-games fix)
case class PCNavalPortAction(then : ForcedAction) extends ForcedAction with SkipValidate
case class PCArmyCapAction(then : ForcedAction) extends ForcedAction with SkipValidate
case class PCScoutFameAction(then : ForcedAction) extends ForcedAction with SkipValidate
case class PCScorchedSeenAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to CreaturesMoveFirst (an hrf-games fix)
case class CreaturesMoveFirstAction(then : ForcedAction) extends ForcedAction with SkipValidate

// Switches a running game to PCJotnarCamp (an hrf-games fix): Jötunn Blainn goes to his camp if the map has it
case class PCJotnarCampAction(then : ForcedAction) extends ForcedAction with SkipValidate
case class PCTowerPointsAction(then : ForcedAction) extends ForcedAction with SkipValidate
case class PCHallShieldAction(then : ForcedAction) extends ForcedAction with SkipValidate
case class PCHallSafeAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to PCMinePerMine (an hrf-games fix)
case class PCMinePerMineAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to GloryCollectFirst (an hrf-games fix)
case class GloryCollectFirstAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to CardRecruitsCompanions (an hrf-games fix)
case class CardRecruitsCompanionsAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to HiddenWaysCreatures (an hrf-games fix)
case class HiddenWaysCreaturesAction(then : ForcedAction) extends ForcedAction with SkipValidate
// An hrf-games fix: offers f the creature fight a Hidden Ways move into area missed in a game without HiddenWaysCreatures,
// as after a Move (attack or not, Brand's step 1, food), then goes on with then
case class MissedCreatureFightAction(f : Faction, area : AreaRef, then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to BuildOrUpgrade (an hrf-games fix)
case class BuildOrUpgradeAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to PCOneUpgrade (an hrf-games fix)
case class PCOneUpgradeAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to PCSeenOnly (an hrf-games fix)
case class PCSeenOnlyAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to PCRangersScout (an hrf-games fix)
case class PCRangersScoutAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to ChiefMoveFromHeld (an hrf-games fix)
case class ChiefMoveFromHeldAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to ChiefMoveAfterMove (an hrf-games fix)
case class ChiefMoveAfterMoveAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to PCChiefCampPays (an hrf-games fix)
case class PCChiefCampPaysAction(then : ForcedAction) extends ForcedAction with SkipValidate

// Switches a running game to HorseTwoGuards (an hrf-games fix): Brok gets his bodyguard if Horse is on the Leadership path
case class HorseTwoGuardsAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to ScorchedAfterEvents (an hrf-games fix), and puts any food, wood or lore left below 0 back to 0
case class ScorchedAfterEventsAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to GuardBeforeChief (an hrf-games fix)
case class GuardBeforeChiefAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to PickLoneLoss (an hrf-games fix)
case class PickLoneLossAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to TeamVictoryAllCards (an hrf-games fix): a team needs every Alternative victory card
case class TeamVictoryAllCardsAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to MilitaryRerollCreatures (an hrf-games fix)
case class MilitaryRerollCreaturesAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to BothRerolls (an hrf-games fix)
case class BothRerollsAction(then : ForcedAction) extends ForcedAction with SkipValidate
// Switches a running game to FameUpgradesEagleDragon (an hrf-games fix): the Eagle's and the Dragon's Clan Fame upgrades
case class FameUpgradesEagleDragonAction(then : ForcedAction) extends ForcedAction with SkipValidate
// The same for OxPicksSpace (Ox's Ancestral Equipment token on a small building space or a Carved Stone space, picked by Ox);
// wrapped around Ox's ExploreTurnAction, it also asks for the token of that tile
case class OxPicksSpaceAction(then : ForcedAction) extends ForcedAction with SkipValidate
// The same for LynxCampRecruitsLynx (a Lynx Training Camp's extra recruit may be Brundr or Kaelinn, map.scala)
case class LynxCampRecruitsLynxAction(then : ForcedAction) extends ForcedAction with SkipValidate
case object EndOfYearAction extends ForcedAction
case object GameEndAction extends ForcedAction
case object NewYearAction extends ForcedAction
case class DominationAction(rulers : $[Faction]) extends ForcedAction

// Fame at the end of the game, by where it came from
case class FinalFame(tokens : Int, cards : Int, sets : Int, unrest : Int) {
    def total = tokens + cards + sets + unrest
}

// Where fame tokens came from (FactionState.addFame, game.fameFrom), for the end screen's table (asked for on Discord, 2026-11-21)
sealed abstract class FameSource(val name : String)
case object FameExplore extends FameSource("Exploring")
case object FameHarvest extends FameSource("Harvests")
case object FameFights extends FameSource("Fights")
case object FameCreatures extends FameSource("Creatures")
case object FameEffects extends FameSource("Card and clan effects")
case object FameEvents extends FameSource("Events")
case object FameTrades extends FameSource("Trading")
case object FameRaids extends FameSource("Raids")
case object FameDeeds extends FameSource("Fame gains")
case object FameOther extends FameSource("Other")
// Counted with the cards' and Unrest's fame at the end (Clan Fame upgrades counts them when taken)
case object FameCards extends FameSource("Cards")
case object FameUnrest extends FameSource("Unrest")

object FameSource {
    val tokens = $[FameSource](FameExplore, FameHarvest, FameFights, FameCreatures, FameEffects, FameEvents, FameTrades, FameRaids, FameDeeds)
}

// The end screen: the winners' clan cards (and warchief cards), the Jarl line and how they won
case class GameOverWonAction(self : Faction, winners : $[Faction], message : Elem) extends BaseInfo("Game Over")(message)


case object ScorchedEarthPlace extends GameElementary {
    def elem(implicit game : Game) = game.scorched./(_.elem).|(Empty)
}


trait Expansion {
    def perform(a : Action, soft : Void)(implicit game : Game) : Continue

    implicit class ActionMatch(val a : Action) {
        def @@(t : Action => Continue) = t(a)
        def @@(t : Action => Boolean) = t(a)
    }
}

// players: the clans, or in an Adset game the seats, who draft their clans during setup (adset.scala)
class Game(val players : $[Player], val initialOptions : $[Meta.O]) extends BaseGame with ContinueGame with LoggedGame {
    private implicit val game = this

    def arity = players.num

    // Adset: the clans come with the draft, and the second and third seats add Wilderness or Wastelands and the central tile to the options
    val adset = players.exists(_.is[Seat])

    var options : $[Meta.O] = initialOptions

    // The card versions in play (editions.scala) follow this game's options
    CardVersions.options = options

    // The clans in play, in seating order (in an Adset game, filled in as they are drafted)
    var setup : $[Faction] = players.of[Faction]

    // Each clan's player, and each player's clan (the same without Adset)
    var ftp : Map[Faction, Player] = setup./(f => f -> (f : Player)).toMap
    var ptf : Map[Player, Faction] = setup./(f => (f : Player) -> f).toMap

    var isOver = false

    // Uncharted Horizons' Training Fields duel (training.scala), played instead of the usual game
    val training = options.has(TrainingFieldsOption)

    // Modules and expansions turned on in the options
    // New Blood is on whenever one of its clans plays; Training Fields leaves every other module out
    // Adset: New Blood is always on, as any clan can be drafted
    def computeModules : $[Module] =
        if (training)
            $(TrainingFields)
        else
            Module.all.%(m => Meta.has(options, m) || (m == NewBlood && (adset || setup.exists(NewBlood.clans.has))) || (m == Solo && setup.has(Automa)) || (m == LionKingdom && setup.has(Lion)))

    var modules : $[Module] = computeModules

    def has(m : Module) = modules.has(m)

    // Clans played by the cheating Robotos bot (robotos.scala); in an Adset game, the clans drafted by its seats (AdsetExpansion.assign)
    def computeCheaters : $[Faction] = options.of[RobotosOption]./(_.clan).%(setup.has) ++ options.of[RobotosSeatOption]./~(o => ptf.get(o.seat))

    var cheaters : $[Faction] = computeCheaters

    def robotos(f : Faction) : Boolean = cheaters.has(f)

    // Played by a person: not a bot's clan (BotClanOption, or an Adset seat's, BotSeatOption) nor the Automa.
    // Games started before those options know only the Robotos bots
    def human(f : Faction) : Boolean = f != Automa && robotos(f).not && options.has(BotClanOption(f)).not && options.of[BotSeatOption].exists(o => ptf.get(o.seat).has(f)).not

    // Robotos upgrades for 2 lore
    def upgradeCost(f : Faction) : Int = robotos(f).?(2).|(3)

    // Module expansions come first, so they can take over any core action; before them the Uncharted Horizons
    // Development cards, which only act on their own actions and specials (and in an Adset game, its draft)
    // Robotos goes first after the draft: it takes over what creatures do to its clans
    def computeExpansions : $[Expansion] = options.has(CreaturesMoveFirst).$(CreaturesMoveFirstExpansion) ++ adset.$(AdsetExpansion) ++ (cheaters.any || options.of[RobotosSeatOption].any).$(RobotosExpansion) ++ modules.has(FameUpgradesModule).$(FameCreaturesExpansion) ++ $(HorizonDevsExpansion) ++ (setup.has(Eagle) || adset).$(EagleExpansion) ++ modules.sortBy(_.priority)./~(_.expansion) ++ $(MapExpansion, CardsExpansion, CommonExpansion)

    var expansions : $[Expansion] = computeExpansions

    // An Adset choice turned an option on (Wilderness or Wastelands, the central tile)
    def addOption(o : Meta.O) {
        options :+= o
        CardVersions.options = options
        modules = computeModules
        expansions = computeExpansions
    }

    // A fix turned an option off (FameUpgradesOffAction)
    def removeOption(o : Meta.O) {
        options = options.but(o)
        CardVersions.options = options
        modules = computeModules
        expansions = computeExpansions
    }

    var seating : $[Faction] = setup

    var factions : $[Faction] = setup
    var states = Map[Faction, FactionState]()

    // Colors chosen on the setup screen; clans without one get the free colors in seating order
    // (Adset: each player's color by player number, given to the clan they draft)
    var colors : Map[Faction, PlayerColor] = {
        val chosen = options.of[ColorOption].%(o => setup.has(o.clan)).groupBy(_.clan)./{ case (f, l) => f -> l.head.color }.toMap
        val free = PlayerColor.all.diff(chosen.values.$)
        chosen ++ setup.%(f => chosen.contains(f).not).zip(free).toMap
    }

    val lastYear = options.of[YearsOption].single./(_.years).|(YearsOption.standard.years)

    // One Development card per player each year but the last; about a third are Early cards (2 + 4 in the standard 7-year game, 3 + 6 in the 10-year one)
    val earlyPerPlayer = (lastYear - 1 + 2) / 3
    val advancedPerPlayer = lastYear - 1 - earlyPerPlayer

    // Development cards revealed in a year: one per player, one more with ExtraDevelopment, one fewer after the first with
    // FewerDevelopments (not against the Automa)
    def devsIn(year : Int) = DevelopmentsChoice.in(options, arity, setup.has(Automa), year)

    // Early cards for the first years, Advanced ones for the rest but the last
    def earlyDevs = DevelopmentsChoice.total(options, arity, setup.has(Automa), 1, 1 + earlyPerPlayer)
    def advancedDevs = DevelopmentsChoice.total(options, arity, setup.has(Automa), 1 + earlyPerPlayer, lastYear)

    // The Uncharted Horizons Development cards: chosen, or added when the extra card would empty the core decks early
    val horizonsDevelopments = options.has(HorizonsDevelopments) || (players.has(Automa).not && ExtraDevelopment.needsHorizons(options, players.num, lastYear))

    // The Warchiefs box's extra clan upgrade cards
    val warchiefCards = has(Warchiefs) && options.has(WarchiefPawns).not || options.has(WarchiefCards)

    // Three closed territories with large buildings win at the end of a year (not with the Alternative victory module)
    val domination = options.has(FameOnly).not && options.has(DominationOnly).not && has(VictoryModule).not && has(FameGainsModule).not && (setup.has(Automa).not || options.has(AutomaLevelOption(1)))

    // Team play: each player on the team picked on its row of the setup screen (TeamPlay, TeamOption)
    val teamPlay : Boolean = options.has(TeamPlay)

    // Games made with the old fixed variants (2v2 with four players, 3v3 or 2v2v2 with six): seats go round the teams in turn,
    // so teammates sit opposite each other
    val teamModule : |[Module] = if (teamPlay) None else Module.teams.toList.%{ case (m, n) => has(m) && setup.num == n }.map(_._1).headOption

    val teams : Boolean = teamPlay || teamModule.any

    // The number of teams in the old variants (each player alone without team play)
    def teamCount : Int = teamModule./(Module.sides).|(setup.num)

    def team(f : Faction) : Int = teamPlay.?(Meta.teamOf(setup, options, f)).|(setup.indexOf(f) % teamCount)

    def allied(f : Faction, g : Faction) : Boolean = f == g || (teams && team(f) == team(g))

    def enemy(f : Faction, g : Faction) : Boolean = allied(f, g).not

    // f's teammates, in seating order
    def mates(f : Faction) : $[Faction] = setup.%(g => g != f && allied(f, g))

    // The teams in seating order of their first player (each player alone without team play)
    def sides : $[$[Faction]] = setup./(team).distinct./(n => setup.%(team(_) == n))

    def teamName(f : Faction) : Elem = ("Team " + TeamOption.letter(team(f))).hl

    // ADSET (adset.scala): the players in seat order, the clans drafted and banned, each player's three tiles before they
    // pick a clan, where the setup goes on after a placement, and the tiles left over for the bottom of the pile
    var seats : $[Player] = $
    var draft : $[Faction] = $
    var banned : $[Faction] = $
    var seatTiles : Map[Player, $[String]] = Map()
    var adsetNext : |[(Int, $[Player])] = None
    var leftovers : $[String] = $

    var year = 0
    var first : Faction = setup.headOption.orNull
    // Who went first this year (the first player marker moves to the first to pass during the year); the player panels start with them
    var yearFirst : |[Faction] = None
    // the first player of the first year, for the rankings' turn order stats (Meta.rankSeat)
    var firstYearFirst : |[Faction] = None

    val board = new Board

    // Map tiles still to be drawn, and each player's tiles during setup
    var pile : $[String] = $
    var tileHand : Map[Faction, $[String]] = Map()
    // Tiles drawn by an Explore action, before one is placed
    var exploring : $[String] = $

    var units : Map[AreaRef, Map[Faction, Int]] = Map()

    // A space that loses its building, or gets another one, loses its Stone upgrade (Minerals module): the stones go back to the box
    private var placed : Map[SpaceRef, Building] = Map()

    def buildings : Map[SpaceRef, Building] = placed

    def buildings_=(m : Map[SpaceRef, Building]) {
        upgraded = upgraded.%(s => m.get(s).any && m.get(s) == placed.get(s))
        placed = m
    }

    // MINERALS MODULE (minerals.scala): the minerals left in the supply, the buildings upgraded with Stone, the year the Mines
    // were last rolled, whether this Build has used its upgrade, and in the fight being resolved, who was asked about Iron and who uses it
    var mineralBank : Map[Mineral, Int] = if (has(MineralsModule)) MineralsExpansion.supply(arity) else Map()
    var upgraded : $[SpaceRef] = $
    var minedYear = 0
    var stoneUsed = false
    // BuildOrUpgrade: this Build has placed a building, so it offers no upgrade
    var builtThisBuild = false
    // Glory of the Clan: the territory collected before this Build, where it then builds
    var gloryFirst : |[AreaRef] = None
    var ironAsked : $[Faction] = $
    var ironFight : $[Faction] = $

    // TOWER PC VERSION (towers.scala): the clan holding each Defense Tower's territory, the fight whose towers have fired,
    // whether Shieldbearers cancelled that kill, and the creature whose entering was offered to the towers
    var towerHolder : Map[SpaceRef, Faction] = Map()
    var volleyed : |[AreaRef] = None
    var towerShield = false
    var towerAsked : |[Creature] = None

    // Military paths module (military.scala): each clan's MXP and path, the bodyguards alive (Leadership), the Militia on the map
    // (Guardian), the year of each clan's free Fortress (Guardian 3); in a fight, whether the kills before it are done, the Defense Towers
    // that killed then and what each side killed then, and who rerolled
    var mxp : Map[Faction, Int] = Map()
    var paths : Map[Faction, MilitaryPath] = Map()
    var guards : $[Faction] = $
    // Horse Clan's second bodyguard, Brok's (HorseTwoGuards)
    var brokGuard = false
    // Units (or Militia) lost one at a time outside a fight, which their clan may swap for the bodyguard or a Militia there
    // (PickLoneLoss): clan, the area the figure was in, "unit" or "militia"; asked right after the action (loggedPerform)
    var loneLosses : $[(Faction, AreaRef, String)] = $
    var militia : Map[AreaRef, Map[Faction, Int]] = Map()
    var militiaGiven : $[Faction] = $
    var militiaBack : $[Faction] = $
    var fightSize : Map[Faction, Int] = Map()
    var fortressYear : Map[Faction, Int] = Map()
    var militaryYear = 0
    // The year whose Geysers were placed (EndOfYearAfterGeysers, wilderness.scala)
    var geysersYear = 0
    var fightStarted = false
    var towersUsed = 0
    var fightKills : Map[Faction, Int] = Map()
    // Alternative fame gains (FameRetreatKills): the winner of the fight against a clan whose loser is retreating
    var retreatWinner : |[Faction] = None
    var rerolled : $[Faction] = $
    // BothRerolls: the clans whose die was just rerolled with their Military path, to be offered Liv's or Ox's reroll after it
    var pathRerolled : $[Faction] = $

    // Alternative fame gains (fame-gains.scala): whether the Achievements were dealt, each clan's kept Achievement until resolved, the ones resolved
    var fameDealt = false
    // Fame tokens gained and lost by each clan, by where they came from (FactionState.addFame), for the end screen's table
    var fameFrom : Map[(Faction, FameSource), Int] = Map()
    var fameKept : Map[Faction, Card] = Map()
    var fameResolved : $[(Faction, Card)] = $

    // Clan Fame upgrades (fame-upgrades.scala): the abilities each clan unlocked, the year each once-a-year one was last used, and
    // the fight Signy's Guerilla Tactics already killed before (its territory and game.fights then)
    var fameUnlocked : $[FameUpgrade] = $
    var fameUsed : Map[(Faction, String), Int] = Map()
    var guerillaAt : |[(AreaRef, Int)] = None
    // Goat's Shepherd: its sheep (one area each, repeated), those to place, the last year one was gained, those moved with this
    // Move card, and the Move card whose sheep were already moved (MoveStartAction then goes on); Boar's tamed creature (Taming)
    var sheep : $[AreaRef] = $
    var sheepDue : Int = 0
    var sheepYear : Int = 0
    var sheepMoved : $[AreaRef] = $
    var sheepAsked : Boolean = false
    var tamed : |[Creature] = None
    // Eagle's Boneyard (FameUpgradesEagleDragon): where its token is, and the territory of the fight it just won, where it may go;
    // Dragon's Capture: the fight's territory, the enemy, its units lost and the room the Pyre had for them
    var boneyard : |[AreaRef] = None
    var boneyardOffer : |[AreaRef] = None
    var captureDue : |[(AreaRef, Faction, Int, Int)] = None
    // New Blood upgrades (FameUpgradesNewBlood): Kraken's unit kept on the Move card (Spectral Warriors), the fight a High Tide token
    // was already offered for (Howl of the Sea Master), the Recruit whose extra units were asked (Kitchen Nightmare), the cards Forges
    // built this Build draw (Quality of Life)
    var spectral : Int = 0
    var howlAt : |[(AreaRef, Int)] = None
    var kitchenAsked : Boolean = false
    var qolDraws : Int = 0
    var extraMoved = false
    // Leadership 2 (ChiefMoveAfterMove): the warchief moved during this Move
    var chiefMoved = false

    // Territories where a Move action started a fight
    var combats : $[AreaRef] = $
    // PC version (PCNavalPort): those of them attacked by sea, Port to Port
    var navalFights : $[AreaRef] = $

    // The territory of the fight being resolved, drawn pink on the map
    var battle : |[AreaRef] = None

    // Warchief upgrade cards: the areas the mover controlled before the Move action (Halvard's Craft),
    // its casualties waiting to come back (Svarn's Menders), and who picks the loser's retreat (Brand's Bravery)
    var heldBefore : $[AreaRef] = $
    var mended = 0
    // and its warchief, companion and Jötunn Blainn among them ("chief", "companion", "blainn"; MendFigures)
    var mendedFigures : $[String] = $
    var retreatBy : |[Faction] = None

    // Casualties their players chose (ChooseCasualties): the units, companion, warchief and Blainn each clan loses in the fight
    // being decided; taken by removeCasualties
    var casualtyPicks = Map[Faction, (Int, Boolean, Boolean, Boolean)]()
    // Clans whose pick loses both lynxes (CasualtyBothLynxAction)
    var casualtyBothLynx = Set[Faction]()
    // Clans whose pick loses the bodyguard before the units (CasualtyGuardAction)
    var casualtyGuard = Set[Faction]()

    // The combat report of the fight just decided, until everyone shown it has tapped OK (CombatReportAction)
    var fightReport : |[FightReport] = None

    // what happened to whom, for Ratatoskr's jests (display only: nort/jests.scala), and the last fight noted
    var jests : $[String] = $
    var jestFight : |[FightReport] = None

    // Clan powers that went off by themselves since the last clan power report (ClanPowerReports, ClanPowers in map.scala)
    var powerNotes : $[PowerNote] = $

    // Where the last Recruit action placed units (Raven Mercenaries)
    var recruited : $[AreaRef] = $

    // Fights so far, for statistics
    var fights = 0

    // Rule events for the headless host's summary (Kaija recruited, cards resolved, ...)
    var events : Map[String, Int] = Map()

    def note(k : String) { events += k -> (events.getOrElse(k, 0) + 1) }

    // Units per player (ten in the Training Fields)
    val unitLimit = training.?(Training.units).|(14)

    // Robotos has 25 units
    // PC version (PCArmyCap): 22
    def unitLimit(f : Faction) : Int = robotos(f).?(25).|(Winter.armyCap(this).?(22).|(unitLimit))

    // TRAINING FIELDS (training.scala): the tiles still face down, and each player's face-up Action cards
    var hiddenTiles : $[Placement] = $
    var drills : Map[Faction, $[Drill]] = Map()

    // Bear Clan's Kaija: where it is (None while in the reserve), and whether it may enter enemy territories this year
    var kaija : |[AreaRef] = None
    var awakened = false

    // Robotos's border Bear (BearBorder, bear-border.scala): Kaija as a token on the border between two territories (an area of each,
    // so it stays put when the territories grow), and the clans that discarded a resource to cross it this Move action
    var kaijaBorder : |[(AreaRef, AreaRef)] = None
    var kaijaToll : $[Faction] = $

    // Kaija lies on the border between t and o
    def kaijaBetween(t : Territory, o : Territory) : Boolean = kaijaBorder.exists { case (a, b) => (t.areas.has(a) && o.areas.has(b)) || (t.areas.has(b) && o.areas.has(a)) }

    // The territories next to t for f's figures, true when a regular border connects them: Kaija's border is Rough for every clan,
    // unless it paid to cross it this Move action, or for Bear after The Bear Awakens
    def links(f : Faction, t : Territory) : $[(Territory, Boolean)] =
        if (kaijaBorder.none) board.adjacent(t)
        else board.adjacent(t)./{ case (o, regular) => o -> (regular && (kaijaBetween(t, o) && kaijaToll.has(f).not && (f == Bear && awakened).not).not) }

    // The Lion Kingdom's Ost: for the rest of the year its Lords join the combats it starts next to them
    var lionOst = false

    // Snake Clan's Scorched Earth token
    var scorched : |[AreaRef] = None

    // NEW BLOOD (newblood.scala)
    // Dragon Clan's Sacrificial Pyre: the owner of each unit on it (at most 2)
    var pyre : $[Faction] = $
    // Dragon Clan may harvest this year (it sacrificed or placed a unit on the Pyre); None until it has chosen
    var dragonHarvest : |[Boolean] = None
    // What Snake's Scorched Earth took at this harvest, and from whom
    var scorchedTook : |[(Faction, Resource)] = None
    // This year's harvest is collected (the player panels gray out their harvest row until the next year); display only
    var harvested : Boolean = false
    // Kraken Clan's High Tide tokens (2 at most), each in a territory with Kraken figures
    var tides : $[AreaRef] = $

    // The Lion Kingdom's Lords: the spaces of the Defense Towers they are on (LionExpansion.lords leaves out those gone)
    var lordSpaces : $[SpaceRef] = $
    // Hildegard, the Lion's warchief, is in the fight being resolved (LionExpansion)
    var hildegard = false
    // The Lion's Lords add their combat points to the fight being resolved (LionFaith: they then bring Faith)
    var lionLords = false
    // Ox Clan's Ancestral Equipment tokens: on the map (face up), the face-down pile, face up in the reserve, and used this year
    var gear : Map[SpaceRef, Int] = Map()
    var gearPile : $[Int] = 1.to(7).$
    var gearReady : $[Int] = $
    var gearUsed : $[Int] = $
    // The tokens Ox Clan uses in the fight being resolved
    var gearFight : $[Int] = $
    // The tile placed by the last Explore action (Warcraft)
    var explored : |[String] = None
    // Howl from the Sea: Kraken's first retreating group adds a unit where it goes
    var howl = false
    // PrintedNewBlood: the building the last Build placed (City Builder), whether Mielikki's Wisdom gave its lore this card,
    // the combat points Surtr's Wrath bought for the fight being resolved, and whether Lynx forwent its bonus Move (Lynx Clan's redraw)
    var lastBuilt : |[Building] = None
    var wisdomTaken = false
    var surtrPoints = 0
    var lynxForgone = false

    def tideIn(t : Territory) : Boolean = tides.exists(t.areas.contains)

    // SOLO MODULE (automa.scala): the Automa's pile and discard pile, the cards drawn this year (its Actions deck)
    // and those played, whether it drew this year, and the spot of its first tile
    var automaDeck : $[AutomaCard] = $
    var automaDiscard : $[AutomaCard] = $
    var automaActions : $[AutomaCard] = $
    var automaPlayed : $[AutomaCard] = $
    var automaDrawn = false
    var automaStart : |[Spot] = None

    // EVENTS MODULE (horizons.scala): the face-up deck, the event of this year, the steps already resolved this year,
    // and the Harvest changes the players chose (territories by their first area at the time)
    var eventDeck : $[EventCard] = $
    var event : |[EventCard] = None
    var eventsShuffled = false
    var eventSteps : $[String] = $
    var harvestSkip : $[AreaRef] = $
    var harvestDouble : $[AreaRef] = $
    var harvestLessFood : $[AreaRef] = $

    def eventIs(id : String) = event.exists(_.id == id)

    // The trading phase: teammates' offers waiting for an answer, and the ones declined (not offered again this harvest)
    var tradeOffers : $[TradeOffer] = $
    var tradeDeclined : $[TradeOffer] = $

    // The buildings of a kind left in the supply
    def buildingsLeft(b : Building) : Int = Building.tokens - buildings.values.count(_ == b)

    // Uncharted Horizons' Sea module (sea.scala): the Ports (the Beach tiles' land areas), their Raids, the Raid deck
    var raidDeck : $[RaidCard] = $
    // PC version (pc.scala): each clan's Town Hall (its Port area) and home areas, the territories each clan has scouted (their
    // anchors), the upgraded Town Halls, the clans out of the game, where each Wolf came back to, and the years done
    var halls : Map[Faction, AreaRef] = Map()
    var homes : Map[Faction, $[AreaRef]] = Map()
    var scouted : Map[Faction, $[AreaRef]] = Map()
    var hallsUpgraded : $[Faction] = $
    var out : $[Faction] = $
    var wolfHomes : Map[Creature, AreaRef] = Map()
    var wolvesBack = 0
    var hallsChecked = 0

    var raidsShuffled = false
    var ports : $[AreaRef] = $
    var raids : Map[AreaRef, Raid] = Map()
    var beached : $[Faction] = $
    var raidKept : $[RaidKept] = $
    var raidSteps : $[String] = $
    // Uncharted Journey: exploring from open neutral territories too
    var raidExplore = false
    // The Eagle Clan card's Explore (eagle.scala): the tile may also go next to a neutral territory adjacent to the Eagle's
    var eagleExplore = false

    // ALTERNATIVE VICTORY MODULE: the cards in play, the validation counts (they never go down) and who validated each card
    var victory : $[VictoryCard] = $
    var progress : Map[Faction, Map[String, Int]] = Map()

    def progressOf(f : Faction, k : String) : Int = progress.getOrElse(f, Map()).getOrElse(k, 0)

    def advance(f : Faction, k : String, n : Int = 1) {
        if (n > 0 && has(VictoryModule))
            progress += f -> (progress.getOrElse(f, Map()) + (k -> (progressOf(f, k) + n)))
    }

    // Creatures module: the draw and discard piles, the creature line (the creatures on the map, in activation order),
    // where each one is, and the creatures attacked by the current Move action
    var creatureDeck : $[Creature] = $
    var creatureDiscard : $[Creature] = $
    var creatureLine : $[Creature] = $
    var creatureAt : Map[Creature, AreaRef] = Map()
    var creatureFights : $[CreatureFight] = $

    // CreaturesMoveFirst: the creatures that have moved (or stayed) this Creature phase and act once all have
    var creaturesToAct : $[Creature] = $
    var creaturesShuffled = false

    def creaturesIn(t : Territory) : $[Creature] = creatureLine.%(c => t.areas.contains(creatureAt(c)))

    // Marzaus's Aggressive creatures (fan content): no creature has its ability, and every one is aggressive
    def noAbilities = has(AggressiveCreatures)

    // A creature that doesn't share its territory (a Fallen Valkyrie; with Aggressive creatures, all of them)
    def aggressive(c : Creature) : Boolean = c.kind.shares.not || noAbilities

    // A Fallen Valkyrie: units can't stay there without fighting it
    def hostileIn(t : Territory) : Boolean = creaturesIn(t).exists(aggressive) && robotosIn(t).not

    // A Brown Bear: no building, recruiting, exploring or moving out
    def bearIn(t : Territory) : Boolean = creaturesIn(t).exists(_.kind == BrownBear) && robotosIn(t).not && noAbilities.not

    // A Wolf: no fame or resources at harvest except from buildings
    def wolfIn(t : Territory) : Boolean = creaturesIn(t).exists(_.kind == CreatureWolf) && robotosIn(t).not && noAbilities.not

    // Wastelands: a territory with a Kobold gives no fame at the Harvest
    def koboldIn(t : Territory) : Boolean = creaturesIn(t).exists(_.kind == Kobold) && robotosIn(t).not && noAbilities.not

    // A Spectral Warrior (Wilderness): the buildings in its territory have no effect
    def ghostIn(t : Territory) : Boolean = creaturesIn(t).exists(_.kind == SpectralWarrior) && robotosIn(t).not && noAbilities.not

    // Creatures ignore a Robotos clan (robotos.scala): where it has units, a creature blocks nothing and takes nothing
    // Boar's Taming (Clan Fame upgrades, fame-upgrades.scala): creatures are neutral to Boar the same way
    def robotosIn(t : Territory) : Boolean = (cheaters.any && present(t).exists(robotos)) || FameUpgradesExpansion.tamerIn(t)(this)

    // Wilderness: the Spectral Warriors not yet placed by the Ancestral Graveyard
    var spectrals : $[Creature] = $

    // WASTELANDS (wastelands.scala): the central tile; Jötunn Blainn's owner and area once recruited, and the Jötnar Camp
    // he waits on; the Naströnd tiles whose 2 wood nobody has taken yet; the year the Start of Year steps were made and the
    // steps done this year; the Wyvern placed on the central Wyvern's Den
    var central = "start"
    var blainn : |[(Faction, AreaRef)] = None
    var jotnarCamp : |[Spot] = None
    var nastrond : $[Spot] = $
    var wasteYear = 0
    var wasteSteps : $[String] = $
    var denWyvern = false

    // Wilderness and Wastelands together: the twelve Environment tiles drawn from both
    var environment : |[$[String]] = None

    def blainnOf(f : Faction) : |[AreaRef] = blainn.%(_._1 == f)./(_._2)

    def blainnIn(t : Territory, f : Faction) : Boolean = blainnOf(f).exists(t.areas.contains)

    // The Swamp (Wilderness): units may pass through it but not stay
    def swampIn(t : Territory) : Boolean = t.areas.exists(Wild.swamp)

    // Units of f may only pass through t: a teammate's territory or the Swamp
    def passOnly(f : Faction, t : Territory) : Boolean = mateHeld(f, t) || swampIn(t)

    // Buildings that work: none where a Spectral Warrior is
    def working(t : Territory) : $[Building] = ghostIn(t).not.??(counted(t))

    // The buildings in a territory, a building upgraded with Stone twice (Minerals module: it counts as two of its kind)
    def counted(t : Territory) : $[Building] = { val k = FameUpgradesExpansion.overcrowded(t)(this).?(2).|(1) ; buildingsIn(t)./~((s, b) => upgraded.has(s).?($(b, b)).|($(b)))./~(b => k.times(b)) }

    def unitsAt(a : AreaRef) : Map[Faction, Int] = units.getOrElse(a, Map())

    // Units only; Kaija is counted separately
    def count(t : Territory, f : Faction) : Int = t.areas./(a => unitsAt(a).getOrElse(f, 0)).sum

    def kaijaIn(t : Territory, f : Faction) : Boolean = companion(f).exists(t.areas.contains) || (f == Lynx && lynx2.exists(t.areas.contains))

    // PrintedNewBlood: Brundr and Kaelinn are two figures (the board as printed). The first is the companion (lynx), the second lynx2,
    // only ever on the map with the first: when the first is removed the second takes its place, so the slots don't say which is which
    var lynx2 : |[AreaRef] = None

    // Which lynx is which (2026-11-02: "The cats are two separate units"): the slots say where the figures are and the
    // second slot is always the one that leaves a pair, so the names are a label on the slots, swapped by LynxFirstAction when
    // the player picks the first slot's lynx, and when the first slot is emptied and the second moves into it
    var lynxSwapped = false
    def lynxName(second : Boolean) : String = (second != lynxSwapped).?("Kaelinn").|("Brundr")
    // The lynx in t that goes or is lost first: the second slot's when both are there
    def lynxNameIn(t : Territory) : String = lynxName(lynx2.exists(t.areas.contains) || lynx.exists(t.areas.contains).not)

    def lynxesIn(t : Territory) : Int = lynx.exists(t.areas.contains).??(1) + lynx2.exists(t.areas.contains).??(1)

    // Both lynxes in t: the second one is lost like a unit (after the units), the first like a companion
    def extraLynx(t : Territory, f : Faction) : Int = (f == Lynx && lynxesIn(t) == 2).??(1)

    // Lynx's figures, wherever they are
    def lynxes : $[AreaRef] = lynx.$ ++ lynx2.$

    // The companion recruited or placed: the second lynx once the first is out
    def placeCompanion(f : Faction, a : AreaRef) =
        if (f == Lynx && lynx.any)
            lynx2 = |(a)
        else
            setCompanion(f, |(a))

    // The companion (both lynxes there) going from t to a
    def moveCompanion(f : Faction, t : Territory, a : AreaRef) {
        if (f == Lynx && lynx2.exists(t.areas.contains))
            lynx2 = |(a)
        if (f != Lynx || lynx.exists(t.areas.contains))
            setCompanion(f, |(a))
    }

    // The companion removed from t (one lynx)
    def dropCompanion(t : Territory, f : Faction) {
        if (f == Lynx && lynx2.exists(t.areas.contains))
            lynx2 = None
        else
        if (f == Lynx) {
            if (lynx.exists(t.areas.contains)) {
                if (lynx2.any)
                    lynxSwapped = lynxSwapped.not
                lynx = lynx2
                lynx2 = None
            }
        }
        else
            setCompanion(f, None)
    }

    // New Blood: Lynx Clan's Brundr and Kaelinn token, and Horse Clan's second warchief, Brok (Warchiefs module),
    // follow Kaija's rules as each clan's companion figure (moved, recruited and removed like it)
    var lynx : |[AreaRef] = None
    var brok : |[AreaRef] = None
    // The Automa's Leader 2 (Leader 1 is its warchief, in chiefs)
    var leader2 : |[AreaRef] = None

    def companion(f : Faction) : |[AreaRef] = f match {
        case Bear => kaija
        case Lynx => lynx
        case Horse => brok
        case Automa => leader2
        case _ => None
    }

    def setCompanion(f : Faction, a : |[AreaRef]) = f match {
        case Bear => kaija = a
        case Lynx => lynx = a
        case Horse => brok = a
        case Automa => leader2 = a
        case _ =>
    }

    // Every companion on the map, with its clan
    def companions : $[(Faction, AreaRef)] = $(Bear, Lynx, Horse, Automa)./~(f => companion(f)./(f -> _))

    // Combat points of the companion: Kaija 2, Brundr and Kaelinn 1, Brok 2 (Eitria and Brok together are worth 3)
    def companionStrength(t : Territory, f : Faction) : Int =
        if (kaijaIn(t, f).not) 0
        else f match {
            case Lynx => lynxesIn(t)
            case Horse => chiefIn(t, f).?(1).|(2)
            case Automa => AutomaExpansion.leaderStrength
            case _ => 2
        }

    // Kaija's rule: no entering enemy territories unless awakened (the other companions may)
    def restrained(f : Faction) : Boolean = f == Bear && awakened.not

    // Warchiefs module: where each clan's warchief is (none while in the reserve)
    var chiefs : Map[Faction, AreaRef] = Map()

    // Warchiefs PC version (PCChiefCampPays): where the warchief was recruited this Recruit, its Training Camp's extra unit paying for it
    var chiefCamp : |[AreaRef] = None

    // Legal tile placements by game state (Rules.placements)
    val placementCache = scala.collection.mutable.Map[Any, $[(Spot, Int)]]()

    def chiefIn(t : Territory, f : Faction) : Boolean = chiefs.get(f).exists(t.areas.contains)

    // The warchief is in the reserve and can be recruited
    // The Automa's Leader 1 plays as its warchief, with or without the module
    def chiefReady(f : Faction) : Boolean = (has(Warchiefs) || f == Automa) && chiefs.contains(f).not && setup.has(f)

    // Warchiefs PC version (fan-made): f's warchief takes 2 casualties to kill, isn't placed at setup, is recruited for 2 units
    // into a territory with a Training Camp and doesn't count for Winter; the Automa's Leader plays as usual
    def pcChief(f : Faction) : Boolean = has(WarchiefsPC) && f != Automa

    // The casualties it takes to remove all of f's figures in t: one each, two for a PC version warchief
    def toughness(t : Territory, f : Faction) : Int = figures(t, f) + chiefIn(t, f).??(chiefCost(f) - 1)

    // The casualties that kill f's warchief: 1, 2 for a PC version warchief, 1 more with Stag's Valorous Leader (Clan Fame upgrades)
    def chiefCost(f : Faction) : Int = pcChief(f).?(2).|(1) + FameUpgradesExpansion.valorous(f)(this).??(1)

    // Units, Kaija and the warchief (and the Military paths' Militia and bodyguard)
    def figures(t : Territory, f : Faction) : Int = count(t, f) + kaijaIn(t, f).??(1) + extraLynx(t, f) + chiefIn(t, f).??(1) + blainnIn(t, f).??(1) + MilitaryExpansion.figures(t, f)

    // Combat points of the figures: Kaija is worth 2, a warchief 2 or 3 depending on its power
    // Jötunn Blainn (Wastelands) is worth 2
    // Sea module: +1 defending a Port; Military paths: the Militia, the bodyguard, the paths' points
    def strength(t : Territory, f : Faction, attacking : Boolean) : Int = count(t, f) + companionStrength(t, f) + Warchief.strength(t, f, attacking) + blainnIn(t, f).??(2) + SeaExpansion.defense(t, f, attacking) + MilitaryExpansion.strength(t, f, attacking) + FameUpgradesExpansion.strength(t, f, attacking)(this)

    // Kaija is in Bear Clan's reserve and can be recruited
    // Brundr and Kaelinn likewise; Brok only with the Warchiefs module
    // The Automa's Leader 2 likewise, always
    // PrintedNewBlood: the second lynx too
    def kaijaReady(f : Faction) : Boolean = (f == Bear && has(BearBorder).not || f == Lynx || f == Automa || f == Horse && has(Warchiefs)) && (companion(f).none || f == Lynx && lynx2.none && options.has(PrintedNewBlood)) && setup.has(f)

    def scorchedIn(t : Territory) : Boolean = scorched.exists(t.areas.contains)

    def present(t : Territory) : $[Faction] = seating.%(f => figures(t, f) > 0)

    // Units or Kaija anywhere on the map
    def anyOnMap(f : Faction) : Boolean = onMap(f) > 0 || companion(f).any || chiefs.contains(f) || MilitaryExpansion.militiaOnMap(f) > 0

    def controlled(f : Faction) : $[Territory] = board.territories.%(t => present(t) == $(f))

    // Team play: a territory held by a teammate of f (f's units can only pass through it)
    def mateHeld(f : Faction, t : Territory) : Boolean = present(t).exists(g => g != f && allied(f, g))

    // Teammates' territories and the Swamp with f's figures passing through during a Move
    def passing(f : Faction) : $[Territory] = board.territories.%(t => figures(t, f) > 0 && passOnly(f, t))

    def onMap(f : Faction) : Int = units.values./(_.getOrElse(f, 0)).sum

    // Units on Dragon Clan's Sacrificial Pyre are neither on the map nor in the reserve
    // Sea module: units away on Raids neither
    def reserve(f : Faction) : Int = unitLimit(f) - onMap(f) - pyre.count(f) - SeaExpansion.raiders(f)

    // Adding no units (a warchief or Kaija moving or retreating alone) leaves no entry: a clan with 0 units
    // listed in a territory counted as present there for tile placements, and blocked every explore
    def addUnits(a : AreaRef, f : Faction, n : Int) {
        val m = unitsAt(a)
        val v = m.getOrElse(f, 0) + n
        units += a -> ((v > 0).?(m + (f -> v)).|(m - f))
    }

    // Casualties: units first (Military paths: then the Militia and the bodyguard), then the warchief, Jötunn Blainn (back to his camp), Kaija last
    // (a PC version warchief takes 2, so a single removal passes it by)
    // fight: a fight's casualties or a lost retreat, which aren't asked again (PickLoneLoss)
    def removeFigures(t : Territory, f : Faction, n : Int, fight : Boolean = false) {
        if (n == 1 && fight.not)
            MilitaryExpansion.noteLoss(t, f)(this)
        val k = math.min(n, count(t, f))
        removeUnits(t, f, k)
        var left = n - k
        left -= MilitaryExpansion.removeExtra(t, f, left)
        val cost = chiefCost(f)
        if (left >= cost && chiefIn(t, f)) {
            chiefs -= f
            left -= cost
        }
        else
        if (left > 0 && chiefIn(t, f))
            note("pc-chief-spared")
        if (left > 0 && blainnIn(t, f)) {
            blainn = None
            left -= 1
        }
        if (left > 0 && kaijaIn(t, f))
            dropCompanion(t, f)
    }

    // Svarn's Menders (MendFigures): f's warchief, companion and Jötunn Blainn in t, to see which were casualties
    def specialsIn(t : Territory, f : Faction) : $[String] =
        chiefIn(t, f).$("chief") ++ kaijaIn(t, f).$("companion") ++ blainnIn(t, f).$("blainn")

    // A fight's casualties: those f's player picked (casualtyPicks), else units first, then the warchief, Blainn and the companion
    def removeCasualties(t : Territory, f : Faction, n : Int) {
        casualtyPicks.get(f) match {
            case Some((units, kaija, chief, blainnToo)) =>
                casualtyPicks -= f
                if (casualtyGuard.contains(f)) {
                    casualtyGuard -= f
                    MilitaryExpansion.removeGuards(t, f, 1)
                }
                MilitaryExpansion.kill(t, f, units)
                if (chief)
                    chiefs -= f
                if (chief.not && chiefIn(t, f) && chiefCost(f) > 1)
                    note("pc-chief-spared")
                if (blainnToo)
                    blainn = None
                if (kaija)
                    dropCompanion(t, f)
                if (casualtyBothLynx.contains(f)) {
                    casualtyBothLynx -= f
                    dropCompanion(t, f)
                }
            case None =>
                removeFigures(t, f, n, true)
        }
    }

    def removeUnits(t : Territory, f : Faction, n : Int) {
        var left = n
        t.areas.foreach { a =>
            val m = unitsAt(a)
            val k = math.min(left, m.getOrElse(f, 0))
            if (k > 0) {
                left -= k
                val v = m.getOrElse(f, 0) - k
                units += a -> ((v > 0).?(m + (f -> v)).|(m - f))
            }
        }
    }

    def buildingsIn(t : Territory) : $[(SpaceRef, Building)] = buildings.toList.%{ case (s, _) => t.areas.contains(s.area) }.sortBy(_._2.toString)

    // An area as printed; games without NastrondWood keep Naströnd's two areas without their wood
    def areaSpec(a : AreaRef) : AreaSpec = {
        val s = board.spec(a)
        if (s.wood > 0 && options.has(NastrondWood).not && board.at(a.x, a.y).exists(_.tile == "waste-nastrond"))
            s.copy(wood = 0)
        else
            s
    }

    // Food, wood and lore shown on a territory and its buildings
    def produce(t : Territory) : (Int, Int, Int) = {
        val specs = t.areas./(areaSpec)
        val here = working(t)
        (specs./(_.food).sum + here.count(_ == FoodSilo), specs./(_.wood).sum + here.count(_ == WoodcutterLodge), specs./(_.lore).sum + here.count(_ == CarvedStone))
    }

    // What a territory gives at harvest (and when collecting as at harvest): a Wolf leaves only the buildings' resources
    def harvest(t : Territory) : (Int, Int, Int) = {
        if (wolfIn(t).not)
            return produce(t)

        val here = working(t)
        (here.count(_ == FoodSilo), here.count(_ == WoodcutterLodge), here.count(_ == CarvedStone))
    }

    // Against the Automa, level 1 is won with four such territories, and other levels have no sudden win
    val strongholdsToWin = setup.has(Automa).?(4).|(3)

    // Closed controlled territories with at least one large building
    def strongholds(f : Faction) : $[Territory] = controlled(f).%(board.closed).%(t => buildingsIn(t).exists(_._2.large))

    var developments : $[Card] = $
    var achievements : $[Card] = $
    var display : $[Card] = $

    // LIMITED UNDO (LimitedUndo, undoBlocked in ui.scala): the face-down piles, top first, and how often hidden cards were seen
    // without leaving them (drawn and put back on top, a hand looked at). A pile that no longer ends with what it held earlier had
    // cards taken from its top, so something was revealed
    var peeked = 0

    def hiddenPiles : Map[String, $[Any]] = Map(
        "tiles" -> pile, "developments" -> developments, "creatures" -> creatureDeck, "events" -> eventDeck, "raids" -> raidDeck,
        "automa" -> automaDeck, "gear" -> gearPile, "training" -> hiddenTiles
    ) ++ states./{ case (f, s) => ("draw " + f) -> s.draw }

    def revealedSince(before : Game) : Boolean = peeked != before.peeked || before.hiddenPiles.exists { case (k, l) => hiddenPiles.get(k).|($).endsWith(l).not }

    // the last action that asked a question (display only: the Discord turn pings' reason, nort/turn-reasons.scala)
    var asker : Action = null

    object highlight {
        var faction : $[Player] = $
        var current : |[Faction] = None
    }

    // Seating order starting with f
    def from(f : Faction) = seating.dropWhile(_ != f) ++ seating.takeWhile(_ != f)

    def info(waiting : $[Player], player : |[Player], actions : $[UserAction]) : $[Info] = {
        // Adset: the player's clan once drafted; the draft while it lasts
        val self : |[Faction] = player./~(ptf.get)

        // Adset: the seats and the clans left in the draft
        val draftInfo : $[Info] = (adset && AdsetExpansion.drafting(this)).??(AdsetExpansion.info(player, actions)(this))

        // The developments and achievements are shown in the court pane (UI.drawCards);
        // your hand is in the action pane, as choices on your turn and as pictures otherwise
        def shown(a : UserAction) : Action = a.as[UnavailableReasonAction]./(_.action : Action).|(a.unwrap)
        // The hand is shown as choices once a turn's choice is made
        val choosing = actions.exists(a => shown(a).is[HandChoice] && shown(a).is[UpgradePickAction].not)
        // The clan upgrades are the choices after picking Upgrade
        val inLoreTree = actions.exists(a => shown(a).is[UpgradePickAction])
        // During your turn, past the six choices, cards in hand don't open full screen
        val turn = game.highlight.current == self && actions.exists(_.unwrap.is[PassAction]).not

        // Training Fields: the Action cards, face up and face down (on your turn they are the choices),
        // and what a Refresh would score the opponent
        if (training)
            return self.%(states.contains)./~(f =>
                $(Info("Victory points".styled(colors(f)), f.fame.hlb, "of", Training.goal.hl)) ++
                $(Info("A Refresh now scores", Training.opponent(f)(this), Training.score(Training.opponent(f)(this))(this).hlb, "VP")) ++
                actions.exists(a => shown(a).is[DrillPickAction] || shown(a).is[DrillPlayAction]).not.??(
                    Drill.all./(d => DrillInfoAction(f, "Action cards".styled(colors(f)) ~ " (" ~ drills(f).num.hl ~ " face up)", d)))
            )

        draftInfo ++
        (year > 0).$(Info("Year", year.hlb, (year > lastYear).?("(past the last, " ~ lastYear.hl ~ ")").|("of " ~ lastYear.hl))) ++
        self.%(states.contains)./~(f =>
            (choosing || inLoreTree).not.??(f.hand.distinct./(c => turn.?(HandInfoAction(f, "Your hand".styled(colors(f)), c, f.hand.count(c)) : Info).|(CardInfoAction(f, "Your hand".styled(colors(f)), c, f.hand.count(c))))) ++
            // Fame isn't repeated here: the player panel shows it (Discord, 2026-11-23)
            f.active.distinct./(c => CardInfoAction(f, "Played".styled(colors(f)), c, f.active.count(c)))
        )
    }

    def convertForLog(s : $[Any]) : $[Any] = s./~{
        case Empty => None
        case NotInLog(_) => None
        case AltInLog(_, m) => |(m)
        // Cards (played developments, clan and warchief cards, events, creatures...) can be tapped in the log to see them
        case c : Card => |(OnClick(c, c.elem.spn(styles.tappable)(xlo.pointer)))
        case l : $[Any] => convertForLog(l)
        case x => |(x)
    }

    override def log(s : Any*) {
        super.log(convertForLog(s.$) : _*)
    }

    def loggedPerform(action : Action, soft : Void) : Continue = {
        // Adset: a clan's choices go to its player
        def fix(f : Player) : Player = f match {
            case f : Faction => ftp.get(f).|(f)
            case f => f
        }

        // Tower PC version: towers whose territory was captured or abandoned are destroyed (before too, as a replay stops at soft actions)
        if (has(TowersModule))
            TowersExpansion.sweep(this)

        // PC version: the territories a clan has figures in stay seen
        if (has(PCVersion))
            PCExpansion.sweep(this)

        // Clan Fame upgrades: abilities unlocked by the fame reached (before too, as a replay stops at soft actions)
        if (has(FameUpgradesModule))
            FameUpgradesExpansion.sweep(this)

        // (noted before the action changes the board: Ratatoskr's jests, display only, nort/jests.scala)
        Jests.see(action)(this)

        val raw = action.as[SelfPerform]./(_.perform(soft)).|(internalPerform(action, soft))

        // Military paths: a unit lost outside a fight may be swapped for the bodyguard or a Militia (PickLoneLoss), asked before
        // the game goes on; a loss waits for an action that goes straight on (an Ask asks first)
        val swapped = raw match {
            case Then(next : ForcedAction) if loneLosses.any && action.isSoft.not => MilitaryExpansion.lossAsk(next)(this)
            case c => c
        }

        val c = swapped match {
            case c : Ask if adset => c.copy(faction = fix(c.faction))
            case c : MultiAsk if adset => c.copy(asks = c.asks./(a => a.copy(faction = fix(a.faction))))
            case c => c
        }

        if (has(TowersModule))
            TowersExpansion.sweep(this)

        if (has(PCVersion))
            PCExpansion.sweep(this)

        if (has(FameUpgradesModule))
            FameUpgradesExpansion.sweep(this)

        // Alternative fame gains: 120 fame and an Altar of Kings win at once
        if (has(FameGainsModule) && isOver.not && c.is[GameOver].not && FameGainsExpansion.winners(this).any)
            return Then(FameWinAction(FameGainsExpansion.winners(this)))

        highlight.faction = c match {
            case Ask(f, _) => $(f) ++ ptf.get(f).$
            case MultiAsk(a, _) => a./~(a => $(a.faction) ++ ptf.get(a.faction).$)
            case _ => Nil
        }

        c
    }

    def internalPerform(action : Action, soft : Void) : Continue = {
        expansions.foreach { e =>
            e.perform(action, soft) @@ {
                case UnknownContinue =>
                case Force(another) =>
                    if (action.isSoft.not && another.isSoft)
                        soft()

                    return another.as[SelfPerform]./(_.perform(soft)).|(internalPerform(another, soft))
                case TryAgain => return internalPerform(action, soft)
                case c =>
                    // the action that asked (the Discord turn pings' reason, TurnReasons)
                    c @@ { case _ : Ask | _ : MultiAsk => asker = action ; case _ => }
                    return c
            }
        }

        throw new Error("unknown continue on " + action)
    }
}

// Set by the headless host to print a summary of each game
object Debug {
    var stats = false

    // Headless testing only: starting decks also hold both clan upgrades
    var upgradesInDeck = false

    // Military paths module: MXP gains multiplied, to test the higher levels in bot games (NORT_MXP in host.scala)
    var mxpTimes = 1
    // Alternative fame gains: the fame to win, lowered to test the win in bot games (NORT_FAME_GOAL in host.scala)
    var fameGoal = 120
    // Clan Fame upgrades: the thresholds divided by this, for bot games (NORT_FAMEUP_DIV)
    var fameUpgradeDiv = 1
    // and the years past the last one it may go on for, before the bot games stop (NORT_FAME_YEARS in host.scala)
    var fameExtraYears = Int.MaxValue / 2

    def summary(g : Game) {
        if (stats)
            println("  year " + g.year + ", " + g.board.placements.size + " tiles, " + g.buildings.size + " buildings, " + g.fights + " fights, " +
                g.factions.map(f => f.name + " " + g.onMap(f) + "u " + g.states(f).fame + "f " + g.strongholds(f).size + "s").mkString(", ") +
                g.events.any.??("\n    " + g.events.toList.sortBy(_._1).map { case (k, n) => k + " " + n }.mkString(", ")))
    }
}

object CommonExpansion extends Expansion {
    // All ways to pay n (3 by default) resources out of what f has
    // (rs: the resources that may be paid, the Lion's Faith too in its harvest trades)
    def payments(f : Faction, n : Int = 3, rs : $[Resource] = Resource.all)(implicit game : Game) : $[$[Resource]] =
        1.to(n).foldLeft($($[Resource]()))((l, _) => l./~(p => rs./(r => p :+ r)))
            ./(_.sortBy(rs.indexOf(_))).distinct
            .%(p => rs.forall(r => p.count(_ == r) <= f.has(r)))

    def available(f : Faction)(implicit game : Game) = f.draw.num + f.discard.num

    // Winter: f pays its food and wood; true when it could not pay it all (it then pays what it can and takes an Unrest card)
    // After Winter: the printed New Blood cards add a step (Squirrel Clan's move); older games go straight to the end of the year
    def afterWinter(implicit game : Game) : ForcedAction = game.options.has(PrintedNewBlood).?(AfterWinterAction(EndOfYearAction) : ForcedAction).|(EndOfYearAction)

    def payWinter(f : Faction)(implicit game : Game) : Boolean = {
        // Events: Harsh Winter and Blizzard
        val (food, wood) = EventsExpansion.winterCost(f)

        if (game.robotos(f)) {
            f.log("pays no Winter costs", "(Robotos)".hl)
            game.note("robotos-winter")
            false
        }
        else
        if (food + wood == 0) {
            f.log("owed nothing for", f.winterUnits.hl, "units")
            false
        }
        else
        if (f.food >= food && f.wood >= wood) {
            f.food -= food
            f.wood -= wood

            f.log("paid", food.hl, Food, (wood > 0).?("and " ~ Amount(wood.hl, Wood.elem)).|(Empty), "for", f.winterUnits.hl, "units")
            false
        }
        else {
            f.food = math.max(0, f.food - food)
            f.wood = math.max(0, f.wood - wood)
            true
        }
    }

    // Ten Unrest cards
    def unrestLeft(implicit game : Game) = game.factions./(_.unrest).sum < UnrestCard.supply

    // An unpaid Winter: an Unrest card on top of the draw pile; with none left, lose 5 fame and discard the top card of the draw pile
    def takeUnrest(f : Faction)(implicit game : Game) {
        if (unrestLeft) {
            f.draw = UnrestCard +: f.draw

            f.log("could not pay for", f.winterUnits.hl, "units and took", UnrestCard)

            // Clan Fame upgrades: its fame is lost now, not at the end
            FameUpgradesExpansion.unrest(f)
        }
        else {
            f.addFame(-5, FameUnrest)
            f.discard ++= f.draw.take(1)
            f.draw = f.draw.drop(1)

            f.log("could not pay for", f.winterUnits.hl, "units; with no", UnrestCard, "left, lost", 5.hl, FameIcon(), "and discarded the top card of their draw pile")
        }
    }

    // The harvest trades f can make: 3 resources for 1 (only for a resource not paid in, except with the Ceremonial Bonfire, which also
    // allows 2 wood for 1 lore), and 1 for 1 with the teammates in mates
    def tradeChoices(f : Faction, mates : $[Faction], then : ForcedAction)(implicit game : Game) : $[UserAction] = {
        val bonfire = game.eventIs("ceremonial-bonfire")
        // The Lion Kingdom's Faith trades like the other resources (LionFaith); a teammate gets it only if it has Faith too
        val rs = Resource.of(f)
        val pp = payments(f, FameUpgradesExpansion.tradeRate(f), rs)./(p => p -> rs.%(r => bonfire || p.has(r).not)).%((_, l) => l.any)
        val swaps = mates./~(g => rs.%(Resource.of(g).has).%(f.has(_) > 0)./~(r => rs.%(Resource.of(g).has).%(_ != r).%(g.has(_) > 0)./(x => TeamTradeAction(f, g, r, x, then))))

        pp./~((p, l) => l./(r => TradeForAction(f, p, r, then))) ++ (bonfire && f.wood >= 2).$(BonfireTradeAction(f, then)) ++ MineralsExpansion.trades(f, then) ++ swaps
    }

    // f's choices in the trading phase: answers to teammates' offers, trades with the supply, and new offers to the teammates
    // still trading (none while an answer is owed; none repeating a declined offer)
    def phaseChoices(f : Faction, done : $[Faction], next : TradePhaseAction)(implicit game : Game) : $[UserAction] = {
        val incoming = game.tradeOffers.%(_.to == f)
        val answers = incoming./~(o => $(TeamAcceptAction(f, o.from, o.give, o.take, next), TeamDeclineAction(f, o.from, o.give, o.take, next)))
        def shared(g : Faction) = Resource.of(f).%(Resource.of(g).has)
        val offers = incoming.none.??(game.mates(f).diff(done)./~(g => shared(g).%(f.has(_) > 0)./~(r => shared(g).%(_ != r).%(g.has(_) > 0)
            .%(x => game.tradeDeclined.has(TradeOffer(f, g, r, x)).not)./(x => TeamOfferAction(f, g, r, x, next)))))

        answers ++ tradeChoices(f, $, next) ++ offers
    }

    // After a trade: back to every player's trades, or (old games) to the same player's
    def afterTrade(f : Faction, then : ForcedAction) : ForcedAction = then match {
        case p : TradePhaseAction => p
        case _ => TradeAction(f, then)
    }

    // The sides (teams, or players alone) with the best sums of the first key, then of the next ones for ties
    def best(sides : $[$[Faction]], keys : $[Faction => Int]) : $[$[Faction]] =
        keys.foldLeft(sides)((l, k) => l.%(s => s./(k).sum == l./(_./(k).sum).max))

    def buildings(f : Faction)(implicit game : Game) = game.controlled(f)./~(game.buildingsIn).num

    // Final fame: (fame tokens, cards, resources, Unrest)
    def finalFame(f : Faction)(implicit game : Game) : FinalFame =
        // Clan Fame upgrades: the cards' fame, Unrest too, was already counted when each card was taken (2026-11-12)
        FinalFame(f.fame, FameUpgradesExpansion.on.?(0).|(f.deck./(c => cardFame(f, c)).sum), (f.resources + 2 * f.mineralCount) / 3, FameUpgradesExpansion.on.?(0).|(-5 * f.unrest))

    // The tie-breaks after fame, as said on the end screen
    val tieBreaks = $("territories controlled", "units", "buildings")

    // How a clan's fame adds up, for the end screen
    def fameWhy(f : Faction)(implicit game : Game) : Elem = {
        val FinalFame(tokens, cards, sets, unrest) = finalFame(f)
        $(
            Some(tokens.hl ~ " from fame tokens"),
            (cards != 0).?(cards.hl ~ " from cards"),
            (sets != 0).?(sets.hl ~ " from resources (" ~ 1.hl ~ " per " ~ 3.hl ~ game.has(MineralsModule).??(", " + 2 + " for a mineral") ~ ")"),
            (unrest != 0).?(unrest.hl ~ " from " ~ f.unrest.hl ~ " " ~ UnrestCard.elem ~ " card" ~ (f.unrest > 1).??("s"))
        ).flatten.join(", ")
    }

    // Clans as "A, B and C"
    def and(l : $[Faction])(implicit game : Game) : Elem = (l.num > 1).?(l.dropRight(1)./(_.elem).join(", ") ~ " and " ~ l.last.elem).|(l.head.elem)

    // The end screen's table: each clan's fame by where it came from, the cards, resources and Unrest, and the total, the winners'
    // columns in gold (asked for on Discord, 2026-11-21). Rows no clan has anything in are left out; "Other" is the fame tokens
    // no source was noted for
    def fameTable(winners : $[Faction])(implicit game : Game) : Elem = {
        val l = factions
        val last = l./(f => f -> finalFame(f)).toMap
        def from(f : Faction, s : FameSource) = game.fameFrom.getOrElse((f, s), 0)
        def other(f : Faction) = f.fame - game.fameFrom.filter(_._1._1 == f).values.sum + from(f, FameOther)

        val rows = FameSource.tokens./(s => (s.name.txt : Elem, (f : Faction) => from(f, s))) ++ $[(Elem, Faction => Int)](
            ("Other".txt, f => other(f)),
            ("Cards".txt, f => last(f).cards + from(f, FameCards)),
            ("Resources".txt, f => last(f).sets),
            (UnrestCard.elem, f => last(f).unrest + from(f, FameUnrest))
        )
        val shown = rows.filter { case (_, value) => l.exists(f => value(f) != 0) }

        def cell(e : Elem, f : |[Faction], extra : $[Style] = $) : Elem =
            (extra ++ f.%(winners.has).$./(_ => styles.fameWinner : Style)).foldLeft(e.div(styles.fameCell))((d, x) => d(x))

        val cols = l.num + 1
        val table = $[Style](styles.fameCols2, styles.fameCols3, styles.fameCols4, styles.fameCols5, styles.fameCols6, styles.fameCols7)(math.min(cols, 7) - 2)

        val header = cell(Empty, None) +: l./(f => cell(winners.has(f).?("★".styled(styles.fameStar).div ~ f.elem.div).|(f.elem.div), |(f), $(styles.fameHead)))
        val body = shown./~ { case (name, value) => cell(name, None, $(styles.fameLabel)) +: l./(f => cell((value(f) == 0).?("–".spn(styles.ledgerNone)).|(value(f).hl), |(f))) }
        val total = cell("Total".hlb, None, $(styles.fameLabel, styles.fameTotal)) +: l./(f => cell(Amount(last(f).total.hlb, FameIcon()), |(f), $(styles.fameTotal)))

        (header ++ body ++ total).merge.div(styles.fameTable)(table)
    }

    // The end of the game: the winners' clan cards (and warchief cards), the Jarl line, how they won, then every clan's fame
    def victory(winners : $[Faction], how : $[Elem], table : Boolean = true)(implicit game : Game) : Continue = {
        val cards = winners.but(Automa)./~(f => $(ClanCard(f, 0)) ++ game.warchiefCards.$(ClanCard(f, 3)))./(c => Image(c.info.image, styles.winnerCard))
        val who = and(winners)
        val line = (winners.num > 1).?(who ~ " tame these lands and triumph as the supreme " ~ "Jarls".hl).|(who ~ " tames these lands and triumphs as the supreme " ~ "Jarl".hl)

        val message = cards.join(" ").div ~ line.div(styles.winnerLine) ~ how./(_.div).merge ~ table.?(fameTable(winners)).|(Empty)

        GameOver(winners, "Game Over" ~ Break ~ winners./(_.elem).join(Break) ~ Break ~ "won", $(GameOverWonAction(null, winners, message)))
    }

    // A card's fame at the end of the game (the Achievements count what f has then)
    def cardFame(f : Faction, c : Card)(implicit game : Game) : Int = {
        val territories = game.controlled(f)
        val built = territories./~(game.counted)
        lazy val spaces = territories./~(_.areas)./~(a => game.board.spec(a).spaces.indices./(i => SpaceRef(a, i))).%(s => game.buildings.contains(s).not)
        lazy val (food, wood, lore) = territories./(game.produce).foldLeft((0, 0, 0))((a, b) => (a._1 + b._1, a._2 + b._2, a._3 + b._3))

        c match {
            case Achievement("builder") => built.count(_.large.not) + 3 * built.count(_.large)
            case Achievement("explorer") => spaces.count(s => game.board.spec(s.area).spaces(s.index).kind != LargeSpace) + 3 * spaces.count(s => game.board.spec(s.area).spaces(s.index).kind == LargeSpace)
            case Achievement("food-trader") => 2 * food
            case Achievement("wood-trader") => 2 * wood
            case Achievement("scholar") => 2 * lore
            case Achievement("trapper") => 3 * territories./~(_.areas).count(a => game.board.spec(a).lair)
            case Achievement("warlord") => game.states(f).units
            case Achievement("mountaineer") => 2 * territories.count(HorizonDevsExpansion.rough)
            case Achievement("sailor") => 2 * territories.count(game.board.open)
            case c if FameGainsExpansion.scoresLater(c).not => 0
            case c => c.fame
        }
    }

    // Each team, or each player without team play
    def sides(l : $[Faction])(implicit game : Game) : $[$[Faction]] = game.teams.?(game.sides./(_.%(l.has)).%(_.any)).|(l./(f => $(f)))

    // Only cards whose effect is implemented can be played
    def playable(f : Faction, c : Card)(implicit game : Game) : Boolean = playableEffect(f, c.effect)

    // The start of a turn: play cards, wait, replace, remove, upgrade or pass
    def turnModes(f : Faction)(implicit game : Game) : Continue =
        Ask(f)
            .add(TurnModeAction(f, PlayMode).!(f.hand.exists(playable(f, _)).not, "no card can be played"))
            .add(TurnModeAction(f, WaitMode).!(f.hand.none, "no cards"))
            .add(TurnModeAction(f, ReplaceMode).!(f.hand.none || f.lore < 1, "needs 1 lore"))
            .add(TurnModeAction(f, RemoveMode).!(f.hand.exists(_.removable).not || f.lore < 2, "needs 2 lore"))
            .add(TurnModeAction(f, UpgradeMode).!(f.hand.none || f.upgrades.none || f.has(LionExpansion.upgradeResource(f)) < game.upgradeCost(f), "needs " + game.upgradeCost(f) + " " + LionExpansion.upgradeResource(f).name.toLowerCase))
            .add(PassAction(f))
            .add(FameGainsExpansion.resolve(f, TurnAction(f, 0)))
            .add(FameUpgradesExpansion.actions(f, 0))

    // The hand after a choice: tapping a card does it; Cancel goes back to the six choices
    def modeChoices(f : Faction, m : TurnMode)(implicit game : Game) : Continue = m match {
        case PlayMode => playChoices(f, 0).cancel
        case WaitMode => Ask(f).each(f.hand.distinct)(c => WaitCardAction(f, c)).cancel
        case ReplaceMode => Ask(f).each(f.hand.distinct)(c => ReplaceCardAction(f, c)).cancel
        case RemoveMode => Ask(f).each(f.hand.distinct)(c => RemoveCardAction(f, c).!(c.removable.not, "can't be removed")).cancel
        case UpgradeMode => Ask(f).each(f.upgrades)(u => UpgradePickAction(f, u)).cancel
    }

    // The cards in hand to play, the ones that can't be played now dimmed
    def playChoices(f : Faction, stage : Int)(implicit game : Game) : Ask = {
        val l = handChoices(f, stage).%(playable(f, _))
        // Minerals module: a Gem before or after the cards played
        Ask(f).each(f.hand.distinct)(c => PlayCardAction(f, c, stage).!(l.has(c).not, (stage == 2 && c.flash.not).?("only Flash cards now").|(unplayable(f, c.effect).|("can't be played now")))).add(MineralsExpansion.gems(f, stage))
    }

    // The cards in hand that can be chosen on a turn: any at the start, then only playable ones (only Flash cards after the first)
    def handChoices(f : Faction, stage : Int)(implicit game : Game) : $[Card] =
        f.hand.distinct.%(c => stage == 0 || (playable(f, c) && (stage == 1 || c.flash)))

    // Why a card with effect e can't be played now, if a reason is known
    def unplayable(f : Faction, e : Effect)(implicit game : Game) : |[String] = e match {
        case DrawEffect(n, _, _, _) => |("no cards left to draw")
        case NegotiationEffect | ResourcefulEffect => |("not enough cards left to draw")
        case e => MapExpansion.unplayable(f, e)
    }

    def playableEffect(f : Faction, e : Effect)(implicit game : Game) : Boolean = e match {
        case DrawEffect(n, _, _, _) => available(f) >= n
        case CollectEffect(_, _) => true
        case NegotiationEffect => available(f) > 0
        case ResourcefulEffect => available(f) >= 2
        case e => MapExpansion.playable(f, e)
    }

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // SETUP
        case StartAction(version) =>
            log("HRF".hl, "version", gaming.version.hlb)
            log("Northgard: Uncharted Lands".hlb.styled(styles.title))

            if (version != gaming.version)
                log("Saved game version", version.hlb)

            // Colors and teams are told with each clan below ("plays Red in Team B"); the hidden options (rules every new game gets,
            // the bots' options) are not told: a hand-kept list of them missed new ones ("Bots Boar Clan", seen 2026-10-18)
            // (Games from before the Warchiefs module section could have the module with Warchief pawns only: just the latter is told)
            options.%(o => o.is[ColorOption].not && o.is[TeamOption].not && ((Meta.hiddenOptions.contains(o) || MetaAdset.hiddenOptions.contains(o)).not || Meta.retired.has(o))).%(o => o != ModuleOption(Warchiefs) || options.has(WarchiefPawns).not).foreach { o =>
                log(o.group, o.valueOn)
            }

            if (game.horizonsDevelopments && options.has(HorizonsDevelopments).not)
                log(HorizonsDevelopments.group, HorizonsDevelopments.valueOn, "(added for the extra card each year)")

            game.setup.foreach { f =>
                game.states += f -> new FactionState(f)
            }

            Shuffle[Card]((Cards.earlyCards ++ game.horizonsDevelopments.??(Cards.horizonsEarlyCards)).diff(BanDevelopment.cards(options)), ShuffledEarlyAction(_))

        case ShuffledEarlyAction(l) =>
            game.developments = l.take(game.earlyDevs)

            Shuffle[Card]((Cards.advancedCards ++ game.horizonsDevelopments.??(Cards.horizonsAdvancedCards)).diff(BanDevelopment.cards(options)), ShuffledAdvancedAction(_))

        case ShuffledAdvancedAction(l) =>
            // With six players in a long game there aren't enough Early cards: Advanced ones make up the difference
            val short = game.earlyDevs - game.developments.num
            game.developments ++= l.take(game.advancedDevs + short)

            Shuffle[Card](Cards.achievementCards ++ game.horizonsDevelopments.??(Cards.horizonsAchievementCards), ShuffledAchievementsAction(_))

        case ShuffledAchievementsAction(l) =>
            game.achievements = l.take(game.arity + options.has(ExtraAchievement).??(1))

            Then(ShuffleStartingDecksAction(factions))

        case ShuffleStartingDecksAction(Nil) =>
            // A random action must come from Random, even with one choice: the client can't perform it directly
            if (options.has(FirstSeatStarts))
                Random[Faction]($(game.seating.first), FirstPlayerAction(_))
            else
                Random[Faction](factions, FirstPlayerAction(_))

        case ShuffleStartingDecksAction(f :: rest) =>
            f.upgrades = $(ClanCard(f, 1), ClanCard(f, 2)) ++ game.warchiefCards.$(ClanCard(f, 3))

            val upgrades = f.upgrades

            if (Debug.upgradesInDeck)
                f.upgrades = $

            Shuffle[Card]((LionExpansion.starting(f) :+ ClanCard(f, 0)) ++ Debug.upgradesInDeck.??(upgrades), ShuffledStartingDeckAction(f, _, rest))

        case ShuffledStartingDeckAction(f, l, rest) =>
            f.draw = l

            Then(ShuffleStartingDecksAction(rest))

        case FirstPlayerAction(f) =>
            game.first = f

            log(f, "goes first")

            // Players 4 to 6 start with one more food
            game.from(f).zipWithIndex.foreach { case (f, i) =>
                f.food = (i < 3).?(2).|(3)
                f.wood = 2

                // Robotos starts with 2 more food and 2 more wood
                if (game.robotos(f)) {
                    f.food += 2
                    f.wood += 2
                }

                f.log("plays", game.colors(f), game.teams.?("in " ~ game.teamName(f)).|(Empty), "and starts with", f.food.hl, Food, "and", f.wood.hl, Wood)
            }

            // Adset: the map is already set up; the pile stays as it is
            if (game.adset)
                game.internalPerform(ShuffledTilesBackAction(game.pile), soft)
            else
                Shuffle[String](Tiles.regular./(_.id) ++ options.has(HorizonsTiles).??(Tiles.horizons./(_.id)), ShuffledTilesAction(_))

        // DRAWING
        case DrawTempAction(f, n, then) =>
            if (n <= 0)
                Then(then)
            else
            if (f.draw.any) {
                f.drawn :+= f.draw.head
                f.draw = f.draw.drop(1)

                Then(DrawTempAction(f, n - 1, then))
            }
            else
            if (f.discard.any)
                Shuffle[Card](f.discard, ShuffledDiscardAction(f, _, DrawTempAction(f, n, then)))
            else
                Then(then)

        case ResolveDrawnAction(f, k, d, b, then) =>
            val n = f.drawn.num

            if (n == 0)
                Then(then)
            else
            if (k >= n) {
                f.hand ++= f.drawn
                f.drawn = $

                f.log("kept", n.cards)

                Then(then)
            }
            else
            if (k == 0 && d >= n) {
                f.discard ++= f.drawn
                f.log("discarded", f.drawn./(_.elem).join(", "))
                f.drawn = $

                Then(then)
            }
            else
            if (k == 0 && d == 0 && f.drawn.distinct.num == 1) {
                f.draw = f.drawn ++ f.draw
                f.drawn = $
                game.peeked += 1

                f.log("returned", n.cards, "to the top of their draw pile")

                Then(then)
            }
            else
            if (k > 0)
                Ask(f).each(f.drawn.distinct)(c => KeepDrawnAction(f, c, k, d, b, then))
            else
            if (d > 0)
                Ask(f).each(f.drawn.distinct)(c => DiscardDrawnAction(f, c, k, d, b, then))
            else
                Ask(f).each(f.drawn.distinct)(c => ReturnDrawnAction(f, c, k, d, b, then))

        case KeepDrawnAction(f, c, k, d, b, then) =>
            f.drawn = f.drawn.diff($(c))
            f.hand :+= c

            f.log("kept a card")

            Then(ResolveDrawnAction(f, k - 1, d, b, then))

        case DiscardDrawnAction(f, c, k, d, b, then) =>
            f.drawn = f.drawn.diff($(c))
            f.discard :+= c

            f.log("discarded", c)

            Then(ResolveDrawnAction(f, k, d - 1, b, then))

        case ReturnDrawnAction(f, c, k, d, b, then) =>
            f.drawn = f.drawn.diff($(c))
            f.draw = c +: f.draw

            f.log("returned a card to the top of their draw pile")

            Then(ResolveDrawnAction(f, k, d, b - 1, then))

        case NegotiationTakeAction(f, c, then) =>
            f.discard = f.discard.diff($(c))
            f.hand :+= c

            f.log("took", c, "from their discard pile")

            Then(then)

        case NegotiationDrawAction(f, then) =>
            f.log("drew a card")

            Then(DrawCardsAction(f, 1, then))

        case ResourcefulAction(f, then) =>
            val pp = payments(f)

            if (pp.none || f.draw.none && f.discard.none)
                Then(then)
            else
                Ask(f).each(pp)(p => ResourcefulPayAction(f, p, then)).skip(then)

        case ResourcefulPayAction(f, p, then) =>
            p.foreach(x => f.gain(x, -1))

            f.log("paid", p./(_.elem).join(" "), "to draw another card")

            Then(DrawCardsAction(f, 1, then))

        case DrawCardsAction(f, n, then) =>
            if (n <= 0)
                Then(then)
            else
            if (f.draw.any) {
                f.hand :+= f.draw.head
                f.draw = f.draw.drop(1)

                Then(DrawCardsAction(f, n - 1, then))
            }
            else
            if (f.discard.any)
                Shuffle[Card](f.discard, ShuffledDiscardAction(f, _, DrawCardsAction(f, n, then)))
            else
                Then(then)

        case ShuffledDiscardAction(f, l, then) =>
            f.log("shuffled their discard pile into a new draw pile")

            f.discard = $
            f.draw = l

            Then(then)

        // 1. START OF YEAR
        case StartYearAction =>
            game.year += 1
            game.yearFirst = Some(game.first)
            if (game.year == 1)
                game.firstYearFirst = Some(game.first)
            game.harvested = false

            log(DoubleLine)
            log("Year", game.year.hlb)

            factions.foreach { f =>
                f.passed = false
                f.played = $
                f.foresaw = false
                f.conqueror = false
            }

            game.awakened = false
            game.lionOst = false

            // Each controlled Forge draws one more card; the Automa draws its own cards (automa.scala)
            Then(game.from(game.first).but(Automa).foldRight(RevealDevelopmentsAction : ForcedAction)((f, then) => DrawCardsAction(f, 4 + game.robotos(f).??(1) + game.controlled(f)./~(game.working).count(_ == Forge) + game.has(Wastelands).??(WastelandsExpansion.extraDraw(f)), then)))

        case RevealDevelopmentsAction =>
            if (game.year == game.lastYear) {
                game.display = game.achievements
                game.achievements = $

                if (game.display.any)
                    log("Achievement cards", game.display./(_.elem).join(", "), "are available")
            }
            else {
                game.display = game.developments.take(game.devsIn(game.year))
                game.developments = game.developments.drop(game.devsIn(game.year))

                if (game.display.any)
                    log("Development cards", game.display./(_.elem).join(", "), "are available")
            }

            Then(ActionsPhaseAction)

        // 2. ACTIONS
        case ActionsPhaseAction =>
            Then(TurnAction(game.first, 0))

        case TurnAction(f, stage) =>
            game.highlight.current = |(f)

            if (stage == 0)
                turnModes(f)
            else
                playChoices(f, stage).add(EndTurnAction(f)).add(FameGainsExpansion.resolve(f, TurnAction(f, stage))).add(FameUpgradesExpansion.actions(f, stage))

        case TurnModeAction(f, m) =>
            modeChoices(f, m)

        case UpgradePickAction(f, u) =>
            Ask(f).each(f.hand.distinct)(c => UpgradeSacrificeAction(f, c, u)).cancel

        case UpgradeSacrificeAction(f, c, u) =>
            Ask(f)
                .add(UpgradeCardAction(f, c, u, true).!(c.removable.not, "can't be removed from the game"))
                .add(UpgradeCardAction(f, c, u, false))
                .cancel

        case PlayCardAction(f, c, stage) =>
            f.hand = f.hand.diff($(c))
            f.active :+= c

            f.played :+= c

            f.log("played", c)

            game.note(c.name.replace(" ", "-"))

            // Opponents holding Defensive Strategy may cancel the card
            Then(DefensiveAskAction(f, c, stage, game.from(f).drop(1).%(game.enemy(f, _))))

        case PlayResolveAction(f, c, stage) =>
            val after = TurnAction(f, (c.flash && stage < 2).?(1).|(2))

            // Snake Clan may move the Scorched Earth token before resolving a clan card
            if (f == Snake && c.is[ClanCard] && MapExpansion.scorchable(f).any)
                Then(ScorchedAction(f, ResolveEffectAction(f, c.effect, after)))
            else
                Then(ResolveEffectAction(f, c.effect, after))

        case ResolveEffectAction(f, e, after) =>
            e match {
                case DrawEffect(n, k, d, b) =>
                    Then(DrawTempAction(f, n, ResolveDrawnAction(f, k, d, b, after)))

                case CollectEffect(r, n) =>
                    f.gain(r, n)

                    f.log("collected", n.hl, r)

                    Then(after)

                case NegotiationEffect =>
                    Ask(f)
                        .each(f.discard.distinct)(c => NegotiationTakeAction(f, c, after))
                        .when(f.draw.any || f.discard.any)(NegotiationDrawAction(f, after))

                case ResourcefulEffect =>
                    Then(DrawCardsAction(f, 2, ResourcefulAction(f, after)))

                case e =>
                    MapExpansion.resolve(f, e, after)
            }

        case EndTurnAction(f) =>
            Then(NextTurnAction(f))

        case WaitCardAction(f, c) =>
            f.hand = f.hand.diff($(c))
            f.active :+= c

            f.log("waited")

            Then(NextTurnAction(f))

        case ReplaceCardAction(f, c) =>
            f.hand = f.hand.diff($(c))
            f.active :+= c
            f.lore -= 1

            f.log("replaced a card for", 1.hl, Lore)

            Then(DrawCardsAction(f, 1, NextTurnAction(f)))

        case RemoveCardAction(f, c) =>
            f.hand = f.hand.diff($(c))
            f.lore -= 2

            f.log("removed", c, "from the game for", 2.hl, Lore)

            Then(DrawCardsAction(f, 2, NextTurnAction(f)))

        case UpgradeCardAction(f, c, u, remove) =>
            f.hand = f.hand.diff($(c))

            if (remove)
                f.log("removed", c, "from the game")
            else
                f.active :+= c

            f.gain(LionExpansion.upgradeResource(f), -game.upgradeCost(f))
            f.upgrades = f.upgrades.diff($(u))
            f.hand :+= u
            f.taken :+= u

            f.log("upgraded to", u, "for", game.upgradeCost(f).hl, LionExpansion.upgradeResource(f), game.robotos(f).?("(Robotos)".hl).|(Empty))

            FameGainsExpansion.upgraded(f, u)

            Then(NextTurnAction(f))

        case PassAction(f) =>
            f.discard ++= f.hand ++ f.active
            f.hand = $
            f.active = $

            if (factions.forall(_.passed.not)) {
                game.first = f

                f.log("passed and took the first player marker")
            }
            else
                f.log("passed")

            f.passed = true

            // After Future Sight there is no card to take; the last card left is still offered, so the player sees what they take
            if (game.display.any && f.foresaw.not)
                Ask(f).each(game.display)(c => PickCardAction(f, c)).when(game.display.num == 1)(HiddenOkAction)
            else
                Then(PassedAction(f))

        case PickCardAction(f, c) =>
            game.display = game.display.diff($(c))
            f.draw = c +: f.draw
            f.taken :+= c

            f.log("took", c, "and placed it on top of their draw pile")

            FameGainsExpansion.taken(f, c)
            FameUpgradesExpansion.taken(f, c)

            Then(PassedAction(f))

        // After passing (the More Creatures variant may add a creature here)
        case PassedAction(f) =>
            Then(NextTurnAction(f))

        case NextTurnAction(f) =>
            game.from(f).drop(1).:+(f).%(_.passed.not).headOption match {
                case Some(n) => Then(TurnAction(n, 0))
                case None =>
                    game.highlight.current = None
                    game.display = $
                    Then(CreaturePhaseAction)
            }

        // 2.5 CREATURE PHASE (Creatures module, CreaturesExpansion)
        case CreaturePhaseAction =>
            Then(ScorchedHarvestAction)

        // 3. HARVEST
        case ScorchedHarvestAction =>
            val owner = game.scorched./(game.board.territory)./(game.present).|($).single.%(game.enemy(Snake, _))
            // with ScorchedAfterEvents, what the territory gives at this harvest (Infestation, a skipped or doubled harvest)
            val gives = (t : Territory) => game.options.has(ScorchedAfterEvents).?(EventsExpansion.harvest(t)).|(game.harvest(t))
            val (food, wood, lore) = game.scorched./(game.board.territory)./(gives).|((0, 0, 0))
            val l = $[(Resource, Int)](Food -> food, Wood -> wood, Lore -> lore).filter(_._2 > 0).map(_._1)

            if (factions.has(Snake) && owner.any && l.any)
                Ask(Snake).each(l)(r => ScorchedTakeAction(Snake, |(r))).add(ScorchedTakeAction(Snake, None))
            else
                Then(HarvestAction(None))

        case ScorchedTakeAction(f, r) =>
            Then(HarvestAction(r))

        case HarvestAction(take) =>
            log(SingleLine)
            log("Harvest")

            game.harvested = true

            val victim = take.any.??(game.scorched./(game.board.territory)./(game.present).|($).single)
            game.scorchedTook = victim.flatMap(f => take.map(f -> _))

            // Dragon Clan harvests nothing without a sacrifice on its Pyre
            game.from(game.first).%(f => f != Dragon || game.dragonHarvest.has(false).not).foreach { f =>
                val fame = Harvest.territoryFame(f)
                if (fame > 0) {
                    f.addFame(fame, FameHarvest)
                    f.log("gained", fame.hl, FameIcon(), "from closed territories")
                }

                val altars = Harvest.altarFame(f)
                if (altars > 0) {
                    f.addFame(altars, FameHarvest)
                    f.log("gained", altars.hl, FameIcon(), "from", AltarOfKings)
                }

                // Clan Fame upgrades: Eagle's Foraging, 1 fame for each territory with a creature lair
                val foraging = FameUpgradesExpansion.foraging(f)
                if (foraging > 0) {
                    f.addFame(foraging, FameHarvest)
                    f.log("gained", foraging.hl, FameIcon(), "from creature lairs with", "Foraging".hl)
                }

                // The Lion Kingdom's Chapels
                val chapels = LionExpansion.chapelFame(f)
                if (chapels > 0) {
                    f.addFame(chapels, FameHarvest)
                    f.log("gained", chapels.hl, FameIcon(), "from", (chapels == 1).?(Chapel.elem).|("Chapels".hl))
                }

                val chapelLore = LionExpansion.chapelLore(f)
                if (chapelLore > 0) {
                    f.lore += chapelLore
                    f.log("collected", chapelLore.hl, Lore, "from", (chapelLore == 1).?(Chapel.elem).|("Chapels".hl))
                }

                val chapelFaith = LionExpansion.chapelFaith(f)
                if (chapelFaith > 0) {
                    f.faith += chapelFaith
                    f.log("collected", chapelFaith.hl, Faith, "from", (chapelFaith == 1).?(Chapel.elem).|("Chapels".hl))
                }

                val (food, wood, lore) = Harvest.resources(f)
                f.food += food
                f.wood += wood
                f.lore += lore
                f.log("collected", food.hl, Food, Comma, wood.hl, Wood, "and", lore.hl, Lore)

                // Environment tiles (Wilderness): Ruins and the Wyvern's Den give fame, the Great Lake food
                if (game.has(Wilderness))
                    WildernessExpansion.harvest(f)

                // Wastelands: Yggdrasil and the central Wyvern's Den give fame, the Great Lake food, the Relic of the Gods lore
                if (game.has(Wastelands))
                    WastelandsExpansion.harvest(f)

                // The Scorched Earth resource goes to Snake Clan instead
                if (victim.has(f))
                    take.foreach { r =>
                        game.note("scorched-harvest")
                        f.gain(r, -1)
                        Snake.gain(r, 1)
                        Snake.log("took", 1.hl, r, "from", f, "with the", "Scorched Earth".hl, "token")
                    }
            }

            // New Blood's powers after harvesting (Dragon, Squirrel), then the trades
            Then(AfterHarvestAction(TradePhaseAction($, WinterAction)))

        case AfterHarvestAction(then) =>
            Then(then)

        // Printed New Blood: Squirrel's move after Winter (NewBloodExpansion)
        case AfterWinterAction(then) =>
            Then(then)

        // The trades, every player at once (the Automa first, by itself); TradeAction is the old one-player-at-a-time trading, kept for old games
        case TradePhaseAction(done, then) =>
            if (game.factions.has(Automa) && done.has(Automa).not)
                Then(TradeAction(Automa, TradePhaseAction(done :+ Automa, then)))
            else {
                val next = TradePhaseAction(done, then)

                // Offers drop when either player is done trading or no longer has the resource
                game.tradeOffers = game.tradeOffers.%(o => done.has(o.from).not && done.has(o.to).not && o.from.has(o.give) > 0 && o.to.has(o.take) > 0)

                // A player waiting for a teammate's answer isn't asked
                def asks = game.from(game.first).diff(done).%(f => game.tradeOffers.exists(_.from == f).not)./(f => f -> phaseChoices(f, done, next)).%((_, l) => l.any)

                // Never stuck on offers nobody can answer: drop them, so their players are asked again
                if (asks.none)
                    game.tradeOffers = $

                if (asks.none) {
                    game.tradeOffers = $
                    game.tradeDeclined = $
                    Then(then)
                }
                else
                    MultiAsk(asks./((f, l) => Ask(f).add(l).add(TradeDoneAction(f, next))))
            }

        case TradeDoneAction(f, TradePhaseAction(done, then)) =>
            Then(TradePhaseAction(done :+ f, then))

        case TeamOfferAction(f, g, r, x, then) =>
            game.tradeOffers :+= TradeOffer(f, g, r, x)
            f.log("offered", g, 1.hl, r, "for", 1.hl, x)
            Then(then)

        case TeamAcceptAction(f, g, r, x, then) =>
            game.tradeOffers = game.tradeOffers.but(TradeOffer(g, f, r, x))
            Then(TeamTradeAction(g, f, r, x, then))

        case TeamDeclineAction(f, g, r, x, then) =>
            game.tradeOffers = game.tradeOffers.but(TradeOffer(g, f, r, x))
            game.tradeDeclined :+= TradeOffer(g, f, r, x)
            f.log("declined", g, "'s offer of", 1.hl, r, "for", 1.hl, x)
            Then(then)

        case TradeAction(f, then) =>
            val l = tradeChoices(f, game.mates(f), then)

            if (l.none)
                Then(then)
            else
                Ask(f).add(l).done(then)

        case TeamTradeAction(f, g, r, x, then) =>
            f.gain(r, -1)
            g.gain(r, 1)
            g.gain(x, -1)
            f.gain(x, 1)

            f.log("gave", 1.hl, r, "to", g, "for", 1.hl, x)

            game.note("team-trade")

            Then(afterTrade(f, then))

        case TradeForAction(f, p, r, then) =>
            p.foreach(x => f.gain(x, -1))
            f.gain(r, 1)

            f.log("traded", p./(_.elem).join(" "), "for", r)

            Then(afterTrade(f, then))

        // 4. WINTER
        case WinterAction =>
            log(SingleLine)
            log("Winter")

            // The Automa pays no Winter costs
            val payers = game.from(game.first).but(Automa)

            // With TakeUnrestCard each clan that can't pay takes its Unrest card itself (WinterPayAction); older games gave it
            if (game.options.has(TakeUnrestCard))
                Then(WinterPayAction(payers))
            else {
                payers.foreach { f =>
                    if (payWinter(f))
                        takeUnrest(f)
                }

                Then(afterWinter)
            }

        case WinterPayAction(l) =>
            l match {
                case f :: rest =>
                    if (payWinter(f))
                        // needOk: an Ask with a single choice is otherwise taken by the runner without showing it
                        Ask(f).add(unrestLeft.?(TakeUnrestAction(f, f.winterUnits, rest)).|(UnrestGoneAction(f, f.winterUnits, rest))).needOk
                    else
                        Then(WinterPayAction(rest))

                case _ =>
                    Then(afterWinter)
            }

        case TakeUnrestAction(f, _, rest) =>
            takeUnrest(f)
            game.note("unrest-taken")

            Then(WinterPayAction(rest))

        case UnrestGoneAction(f, _, rest) =>
            takeUnrest(f)
            game.note("unrest-gone")

            Then(WinterPayAction(rest))

        case LynxFirstAction(f, a) =>
            game.lynxSwapped = game.lynxSwapped.not
            Then(a)

        case ChooseCasualtiesAction(then) =>
            if (game.options.has(ChooseCasualties).not)
                game.addOption(ChooseCasualties)

            Then(then)

        case KnowledgeEachTerritoryAction(then) =>
            if (game.options.has(KnowledgeEachTerritory).not)
                game.addOption(KnowledgeEachTerritory)

            Then(then)

        case KrakenMovesTideAction(then) =>
            if (game.options.has(KrakenMovesTide).not)
                game.addOption(KrakenMovesTide)

            Then(then)

        case AchievementsAsideAction(then) =>
            if (game.options.has(AchievementsAside).not)
                game.addOption(AchievementsAside)

            Then(then)

        case MielikkiAgainstCreaturesAction(then) =>
            if (game.options.has(MielikkiAgainstCreatures).not)
                game.addOption(MielikkiAgainstCreatures)

            Then(then)

        case ChiefMoveAfterMoveAction(then) =>
            if (game.options.has(ChiefMoveAfterMove).not)
                game.addOption(ChiefMoveAfterMove)

            Then(then)

        case PCChiefCampPaysAction(then) =>
            if (game.options.has(PCChiefCampPays).not)
                game.addOption(PCChiefCampPays)

            Then(then)

        case HorseTwoGuardsAction(then) =>
            if (game.options.has(HorseTwoGuards).not) {
                game.addOption(HorseTwoGuards)
                if (game.paths.get(Horse).has(Leadership))
                    game.brokGuard = true
            }

            Then(then)

        case ScorchedAfterEventsAction(then) =>
            if (game.options.has(ScorchedAfterEvents).not)
                game.addOption(ScorchedAfterEvents)

            factions.foreach { f =>
                $[Resource](Food, Wood, Lore).foreach { r =>
                    val n = f.has(r)
                    if (n < 0) {
                        f.gain(r, -n)
                        f.log("had", n.hl, r, "and now has", 0.hl)
                    }
                }
            }

            Then(then)

        case GuardBeforeChiefAction(then) =>
            if (game.options.has(GuardBeforeChief).not)
                game.addOption(GuardBeforeChief)

            Then(then)

        case PickLoneLossAction(then) =>
            if (game.options.has(PickLoneLoss).not)
                game.addOption(PickLoneLoss)

            Then(then)

        case TeamVictoryAllCardsAction(then) =>
            if (game.options.has(TeamVictoryAllCards).not)
                game.addOption(TeamVictoryAllCards)

            Then(then)

        case MilitaryRerollCreaturesAction(then) =>
            if (game.options.has(MilitaryRerollCreatures).not)
                game.addOption(MilitaryRerollCreatures)

            Then(then)

        case BothRerollsAction(then) =>
            if (game.options.has(BothRerolls).not)
                game.addOption(BothRerolls)

            Then(then)

        case FameUpgradesEagleDragonAction(then) =>
            if (game.options.has(FameUpgradesEagleDragon).not)
                game.addOption(FameUpgradesEagleDragon)

            Then(then)

        case SailOnFromPortAction(then) =>
            if (game.options.has(SailOnFromPort).not)
                game.addOption(SailOnFromPort)

            Then(then)

        case PCVedrfolnirRevealAction(then) =>
            if (game.options.has(PCVedrfolnirReveal).not)
                game.addOption(PCVedrfolnirReveal)

            Then(then)

        case PCVedrfolnirNoTileAction(then) =>
            if (game.options.has(PCVedrfolnirNoTile).not)
                game.addOption(PCVedrfolnirNoTile)

            Then(then)

        case PCMineChoiceAction(then) =>
            if (game.options.has(PCMineChoice).not)
                game.addOption(PCMineChoice)

            Then(then)

        case FameUpgradesOffAction(then) =>
            if (game.has(FameUpgradesModule)) {
                game.factions.%(_ != Automa).foreach { f =>
                    val cards = FameGainsExpansion.on.not.??(game.fameFrom.getOrElse((f, FameCards), 0))
                    val unrest = -5 * f.unrest
                    if (cards != 0)
                        f.addFame(-cards, FameCards)
                    if (unrest != 0)
                        f.addFame(-unrest, FameUnrest)
                }

                game.tamed.foreach { c => game.creatureDiscard :+= c }
                game.tamed = None
                game.boneyard = None
                game.sheep = $
                game.sheepDue = 0
                game.fameUnlocked = $

                game.removeOption(ModuleOption(FameUpgradesModule))

                log("Clan Fame upgrades were turned off; the cards' fame counts at the end of the game again")
            }

            Then(then)

        case FameGainsOnAction(clans, fame, then) =>
            if (game.has(FameGainsModule).not)
                game.addOption(ModuleOption(FameGainsModule))

            FameGainsExpansion.switchedOn(clans.zip(fame), then)

        case PCTowerPointsAction(then) =>
            if (game.options.has(PCTowerPoints).not)
                game.addOption(PCTowerPoints)

            Then(then)

        case PCScoutFameAction(then) =>
            if (game.options.has(PCScoutFame).not)
                game.addOption(PCScoutFame)

            Then(then)

        case PCScorchedSeenAction(then) =>
            if (game.options.has(PCScorchedSeen).not)
                game.addOption(PCScorchedSeen)

            Then(then)

        case CreaturesMoveFirstAction(then) =>
            if (game.options.has(CreaturesMoveFirst).not)
                game.addOption(CreaturesMoveFirst)

            Then(then)

        case PCJotnarCampAction(then) =>
            if (game.options.has(PCJotnarCamp).not) {
                game.addOption(PCJotnarCamp)
                PCExpansion.jotnarCamp()
            }

            Then(then)

        case PCArmyCapAction(then) =>
            if (game.options.has(PCArmyCap).not)
                game.addOption(PCArmyCap)

            Then(then)

        case PCNavalPortAction(then) =>
            if (game.options.has(PCNavalPort).not)
                game.addOption(PCNavalPort)

            Then(then)

        case PCHallShieldAction(then) =>
            if (game.options.has(PCHallShield).not)
                game.addOption(PCHallShield)

            Then(then)

        case PCHallSafeAction(then) =>
            if (game.options.has(PCHallSafe).not)
                game.addOption(PCHallSafe)

            Then(then)

        case PCMinePerMineAction(then) =>
            if (game.options.has(PCMinePerMine).not)
                game.addOption(PCMinePerMine)

            Then(then)

        case GloryCollectFirstAction(then) =>
            if (game.options.has(GloryCollectFirst).not)
                game.addOption(GloryCollectFirst)

            Then(then)

        case CardRecruitsCompanionsAction(then) =>
            if (game.options.has(CardRecruitsCompanions).not)
                game.addOption(CardRecruitsCompanions)

            Then(then)

        case HiddenWaysCreaturesAction(then) =>
            if (game.options.has(HiddenWaysCreatures).not)
                game.addOption(HiddenWaysCreatures)

            Then(then)

        case MissedCreatureFightAction(f, area, then) =>
            val t = game.board.territory(area)

            if (game.present(t) == $(f) && game.creaturesIn(t).any)
                Then(CreatureDeclareAction(f, MoveEffect(0), $(t.anchor), then))
            else
                Then(then)

        case BuildOrUpgradeAction(then) =>
            if (game.options.has(BuildOrUpgrade).not)
                game.addOption(BuildOrUpgrade)

            Then(then)

        case PCOneUpgradeAction(then) =>
            if (game.options.has(PCOneUpgrade).not)
                game.addOption(PCOneUpgrade)

            Then(then)

        case PCSeenOnlyAction(then) =>
            if (game.options.has(PCSeenOnly).not)
                game.addOption(PCSeenOnly)

            Then(then)

        case PCRangersScoutAction(then) =>
            if (game.options.has(PCRangersScout).not)
                game.addOption(PCRangersScout)

            Then(then)

        case ChiefMoveFromHeldAction(then) =>
            if (game.options.has(ChiefMoveFromHeld).not)
                game.addOption(ChiefMoveFromHeld)

            Then(then)

        case EndOfYearAfterGeysersAction(then) =>
            if (game.options.has(EndOfYearAfterGeysers).not)
                game.addOption(EndOfYearAfterGeysers)

            Then(then)

        case OxPicksSpaceAction(then) =>
            if (game.options.has(OxPicksSpace).not)
                game.addOption(OxPicksSpace)

            Then(then)

        case LynxCampRecruitsLynxAction(then) =>
            if (game.options.has(LynxCampRecruitsLynx).not)
                game.addOption(LynxCampRecruitsLynx)

            Then(then)

        // 5. END OF YEAR
        case EndOfYearAction =>
            val rulers = game.domination.??(factions.%(f => game.strongholds(f).num >= game.strongholdsToWin))

            if (rulers.any)
                Then(DominationAction(rulers))
            else
            if (game.year >= game.lastYear)
                Then(GameEndAction)
            else
                Then(game.from(game.first).foldRight(NewYearAction : ForcedAction)((f, then) => ReturnUnitsAction(f, then)))

        case NewYearAction =>
            Milestone(StartYearAction)

        case DominationAction(rulers) =>
            log(DoubleLine)

            rulers.foreach(f => f.log("controls three closed territories with large buildings"))

            // Team play: the rulers' teams win, with their teammates
            val contenders = game.teams.?(sides(factions).%(_.exists(rulers.has))).|(sides(rulers))

            // Ties: fame, then territories controlled, then units, then buildings (added up for teams)
            val winners = best(contenders, $(f => f.fame, f => game.controlled(f).num, f => f.units, f => buildings(f))).flatten

            game.isOver = true
            game.highlight.current = winners.single

            winners.foreach(f => f.log("won"))

            Debug.summary(game)

            val held = winners.%(rulers.has)./(f => f.elem ~ " held " ~ game.strongholds(f)./(_.areas.head.elem).join(", "))
            val tied = (contenders.num > 1).?(("Several clans did, so the most fame decided" + game.teams.??(" (added up for teams)") + ".").txt)

            victory(winners, $("Won in year " ~ game.year.hl ~ " by controlling " ~ game.strongholdsToWin.hl ~ " closed territories with large buildings.") ++ held ++ tied)

        case GameEndAction =>
            log(DoubleLine)
            log("End of the game")

            val totals = factions./{ f =>
                val FinalFame(tokens, cards, sets, unrest) = finalFame(f)
                val total = finalFame(f).total

                f.log("scored", Amount(total.hlb, FameIcon()) ~ ":", tokens.hl, "from tokens,", cards.hl, "from cards,", sets.hl, "from resources,", unrest.hl, "from", UnrestCard)

                f -> total
            }.toMap

            // Team play: teammates add their scores together
            if (game.teams)
                sides(factions).foreach { l =>
                    log(game.teamName(l.head), l./(_.elem).join(", "), "scored", l./(totals).sum.hlb, FameIcon(), "together")
                }

            // Ties: territories controlled, then units, then buildings (added up for teams)
            val keys = $[Faction => Int](f => totals(f), f => game.controlled(f).num, f => f.units, f => buildings(f))
            val winners = best(sides(factions), keys).flatten

            game.isOver = true
            game.highlight.current = winners.single

            winners.foreach(f => f.log("won"))

            Debug.summary(game)

            // How they won: their fame and where it came from, the runner-up, and the tie-break that decided it
            val side = sides(factions).%(_.exists(winners.has))
            val others = sides(factions).diff(side)
            val score = winners./(totals).sum
            val runner = others.any.?(others.maxBy(_./(totals).sum))
            val decider = 1.until(keys.num).find(i => best(sides(factions), keys.take(i)).num > 1 && best(sides(factions), keys.take(i + 1)).num < best(sides(factions), keys.take(i)).num)

            val how =
                (winners.num > 1 || game.teams).?(
                    $("Won with the most fame: " ~ score.hlb ~ " together.") ++ winners./(f => f.elem ~ ": " ~ totals(f).hlb ~ " fame, " ~ fameWhy(f) ~ ".")
                ).|(
                    $("Won with the most fame, " ~ score.hlb ~ ": " ~ fameWhy(winners.head) ~ ".")
                ) ++
                runner./(l => decider./(i => "Tied with " ~ and(l) ~ ", and won on " ~ tieBreaks(i - 1).hl ~ ".").|("Next: " ~ and(l) ~ " with " ~ l./(totals).sum.hl ~ " fame.")).$

            victory(winners, how)

        case _ => UnknownContinue
    }
}
