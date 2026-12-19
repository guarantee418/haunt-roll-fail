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

import hrf.elem._
import root.elem._

// LOGICAL LIZARDS (Law of Rootbotics 8): the Lizard Cult as a bot. Its order is the most common suit in its Lost Souls (bird on a tie);
// its acolytes are spent on the conspiracies the marker reaches (Convert, Crusade, Convert, Crusade, Sanctify, round and round), its
// Daylight rituals are the top cards of its Lost Souls, and it scores the Gardens track of its order each Evening.
//
// Readings:
// - the top of the Lost Souls is the card put there last
// - the conspiracy marker stops once it has gone round the track (five moves) without a conspiracy it can perform, acolytes kept
// - a ritual's warrior goes in a matching clearing it can place in (free building slots, then most enemy buildings, then priority)
// - Robot Revenge (the board: outside its turn) puts one of the warriors of each removal in the Acolytes box
// - the three Lost Souls cards of its setup are drawn at its first Birdsong, as the deck is dealt after the factions' setup
// - a Frog card revealed for a ritual does nothing and is returned with the others

case object LizardsSpiteful extends CWTrait {
    val name = "Spiteful"
    val image = "trait-lizards-spiteful"
    val text = "Whenever you Crusade, score one extra victory point if you remove any tokens.".txt
}

case object LizardsErratic extends CWTrait {
    val name = "Erratic"
    val image = "trait-lizards-erratic"
    val text = "At the end of your turn, draw a card and add it to your Lost Souls.".txt
}

case object LizardsFanatics extends CWTrait {
    val name = "Fanatics"
    val image = "trait-lizards-fanatics"
    val text = "Whenever you Convert, battle in that clearing after converting the warrior. In this battle, deal an extra hit.".txt
}

case object LizardsMartyrs extends CWTrait {
    val name = "Martyrs"
    val image = "trait-lizards-martyrs"
    val text = "Whenever you perform a bird ritual, also place a warrior from your supply into your Acolytes box.".txt
}

case object RobotRevenge extends FactionEffect {
    val name = "Robot Revenge"
}

trait LogicalLizards extends Fanatic with Clockwork {
    def human = LC
    def difficultyCards = "lizards"
    val traitList = $[CWTrait](LizardsSpiteful, LizardsErratic, LizardsFanatics, LizardsMartyrs)

    override def abilities(options : $[Meta.O]) : $[Effect] = $(LostSouls, RobotRevenge, PoorManualDexterity, HatesSurprises)

    override def note : Elem = SpacedDash ~ "Clockwork".hh ~ " bot"

    override def motto = "Convert".styled(this)
}

case object CWLC extends LogicalLizards {
    val name = "Logical Lizards"
    val short = "CWLC"
    val style = "lc"
    val priority = "F"
}

class LogicalLizardsPlayer(f : LogicalLizards)(implicit game : Game) extends FanaticPlayer(f) with ClockworkState {
    var outcastOrder : |[Suit] = None

    // the conspiracy marker: 0 to 4, Convert, Crusade, Convert, Crusade, Sanctify
    var marker = 4

    // the three Lost Souls drawn at setup are drawn at its first Birdsong, once the deck is dealt
    var souls = false

    override def orderSuit = outcastOrder

    def top = lost.$.lastOption
}

object LogicalLizards {
    val conspiracies = $("Convert", "Crusade", "Convert", "Crusade", "Sanctify")

    def gardenVP(n : Int) = $(4, 3, 2, 2, 0, 0).lift(n).|(0)
}

case class LLSetupCornerAction(f : LogicalLizards, random : Clearing) extends RandomAction[Clearing]
case class LLConspiraciesAction(f : LogicalLizards, idle : Int, then : ForcedAction) extends ForcedAction
case class LLConvertDoneAction(f : LogicalLizards, c : Clearing, then : ForcedAction) extends ForcedAction
case class LLCrusadeAction(f : LogicalLizards, l : $[Clearing], tokens : Int, then : ForcedAction) extends ForcedAction
case class LLRitualsAction(f : LogicalLizards, n : Int, then : ForcedAction) extends ForcedAction
case class LLCraftAction(f : LogicalLizards, then : ForcedAction) extends ForcedAction
case class LLDrawSoulsAction(f : LogicalLizards, n : Int, then : ForcedAction) extends ForcedAction
case class LLErraticAction(f : LogicalLizards, then : ForcedAction) extends ForcedAction

object ClockworkLizardsExpansion extends FactionExpansion[LogicalLizards] {
    import Clockwork._

    def ordered(f : LogicalLizards)(implicit game : Game) = clearings.%(c => f.orderSuit.exists(matches(c, _)))

    def printed(c : Clearing)(implicit game : Game) : |[BaseSuit] = c.suits.of[BaseSuit].starting

    def enemyTokens(f : Faction)(implicit game : Game) = enemies(f)./(e => clearings./(c => e.at(c).of[Token].num).sum).sum

    def perform(action : Action, soft : Void)(implicit game : Game) = action match {
        case CreatePlayerAction(f : LogicalLizards) =>
            game.states += f -> new LogicalLizardsPlayer(f)

            FactionInitAction(f)

        case FactionSetupAction(f : LogicalLizards) =>
            val bots = factions.of[Clockwork].but(f).%(_.is[Hero].not)./~(e => board.corners.%(c => e.at(c).any))
            val free = board.corners.diff(game.corners).diff(bots).%(f.canPlace).%(c => game.freeSlots(c) > 0)
            val opposite = free.%(c => board.opposite(c).exists(game.corners.has))
            val l = opposite.some.|(free).some.|(board.corners.diff(bots)).some.|(board.corners)

            Random[Clearing](l, LLSetupCornerAction(f, _))

        case LLSetupCornerAction(f, c) =>
            game.corners :+= c

            printed(c).foreach(s => f.reserve --> Garden(s) --> c)
            f.reserve --> 4.times(Lizard) --> c

            f.log("placed", printed(c)./(s => Garden(s).of(f)), "and", 4.times(Lizard.of(f)).comma, "in", c)

            game.connected(c).%(f.canPlace).foreach { x =>
                f.reserve --> Lizard --> x

                f.log("placed", Lizard.of(f), "in", x)
            }

            SetupFactionsAction

        // ROBOT REVENGE
        case BattlePostHitInAction(b, e, f : LogicalLizards, Lizard, then) =>
            e.log("smashed", Lizard.of(f))

            then

        case ForcedRemoveProcessAction(f : LogicalLizards, then) =>
            if (game.current != f) {
                game.limboClearings./~(c => f.limbo(c).$.%(_.piece == Lizard)).starting.foreach { x =>
                    $(x) --> f.acolytes

                    f.log("got", Acolytes.of(f, 1), "with", RobotRevenge.of(f))
                }
            }

            then

        // GARDENS: the top card of the Lost Souls is discarded
        case ForcedRemoveTargetEffectAction(e, c, f : LogicalLizards, p : Garden, then) =>
            f.top.foreach { d =>
                f.lost --> d --> discard.direct

                f.log("discarded", d, "from its", "Lost Souls".styled(f))
            }

            then

        // BIRDSONG
        case BirdsongNAction(40, f : LogicalLizards) if f.souls == false =>
            f.souls = true

            LLDrawSoulsAction(f, 3, BirdsongNAction(40, f))

        case LLDrawSoulsAction(f, n, then) if n <= 0 =>
            then

        case LLDrawSoulsAction(f, n, then) =>
            if (deck.none && pile.any)
                Shuffle[DeckCard](pile, ShufflePileAction(_, LLDrawSoulsAction(f, n, then)))
            else
            deck.$.starting match {
                case Some(d) =>
                    deck --> d --> f.lost

                    f.log("put", d, "in its", "Lost Souls".styled(f))

                    LLDrawSoulsAction(f, n - 1, then)

                case None =>
                    then
            }

        case BirdsongNAction(40, f : LogicalLizards) =>
            val ss = f.lost.$./(_.suit)
            val suits = $[Suit](Fox, Rabbit, Mouse, Bird)
            val most = suits.map(s => ss.count(s)).maxOr(0)
            val top = suits.filter(s => ss.count(s) == most)

            f.outcastOrder = Some((top.num == 1).?(top.head).|(Bird))

            f.log("set its order to", f.outcastOrder.get)

            LLConspiraciesAction(f, 0, Next)

        case BirdsongNAction(n, f : LogicalLizards) if n > 10 && n < 98 =>
            Next

        case LLConspiraciesAction(f, idle, then) if f.acolytes.none || idle >= 5 =>
            then

        case LLConspiraciesAction(f, idle, then) =>
            f.marker = (f.marker + 1) % 5

            val done = LLConspiraciesAction(f, 0, then)
            val skip = LLConspiraciesAction(f, idle + 1, then)

            def spend() {
                f.acolytes --> Lizard --> f.reserve
            }

            LogicalLizards.conspiracies(f.marker) match {
                case "Convert" =>
                    val targets = enemies(f).%(e => ordered(f).exists(c => f.canPlace(c) && f.canRemove(c)(e) && e.at(c).of[Warrior].notOf[Tenacious].%(KnavesExpansion.replaceable(_)).any))

                    bestFaction(targets)(e => -e.vp) match {
                        case Some(e) =>
                            val l = ordered(f).%(c => f.canPlace(c) && f.canRemove(c)(e) && e.at(c).of[Warrior].notOf[Tenacious].%(KnavesExpansion.replaceable(_)).any)
                            val c = best(l)(c => -enemyBuildings(f, c)).get
                            val p = e.at(c).of[Warrior].notOf[Tenacious].%(KnavesExpansion.replaceable(_)).head

                            spend()

                            f.log("converted", p.of(e), "in", c, "with", Acolytes.of(f, 1))

                            TryForcedRemoveAction(f, c, e, p, p.is[Scoring].??(1), NoMessage, FanaticConvertPlaceAction(f, c, Lizard, ForcedRemoveFinishedAction(e, LLConvertDoneAction(f, c, done))), done)

                        case None =>
                            skip
                    }

                case "Crusade" =>
                    val l = byPriority(ordered(f).%(c => f.at(c).count(Lizard) >= 2).%(c => enemies(f).exists(e => canBattle(f, c, e))))

                    if (l.any) {
                        spend()

                        f.log("went on", "Crusade".styled(f), "with", Acolytes.of(f, 1))

                        LLCrusadeAction(f, l, enemyTokens(f), done)
                    }
                    else
                        skip

                case _ =>
                    def buildings(e : Faction, c : Clearing) = e.at(c).of[Building].%(_.is[Ruins].not)

                    val l0 = ordered(f).%(c => printed(c).exists(s => f.pool(Garden(s)))).%(f.canPlace)
                    val targets = enemies(f).%(e => l0.exists(c => f.canRemove(c)(e) && buildings(e, c).any))

                    bestFaction(targets)(e => -e.vp) match {
                        case Some(e) =>
                            val c = best(l0.%(c => f.canRemove(c)(e) && buildings(e, c).any))(c => enemyWarriors(f, c)).get
                            val p = buildings(e, c).head
                            val s = printed(c).get

                            spend()

                            f.log("sanctified", p.of(e), "in", c, "with", Acolytes.of(f, 1))

                            TryForcedRemoveAction(f, c, e, p, p.is[Scoring].??(1), Sanctifying, FanaticSanctifyPlaceAction(f, c, Garden(s), ForcedRemoveFinishedAction(e, done)), done)

                        case None =>
                            skip
                    }
            }

        case FanaticConvertPlaceAction(f : LogicalLizards, c, p, then) =>
            if (f.pool(p))
                f.reserve --> p --> c

            then

        case FanaticSanctifyPlaceAction(f : LogicalLizards, c, p, then) =>
            if (f.pool(p))
                f.reserve --> p --> c

            then

        case LLConvertDoneAction(f, c, then) =>
            if (f.hasTrait(LizardsFanatics)) {
                defender(f, c, e => -e.vp) match {
                    case Some(e) =>
                        f.extraHits = 1

                        BattleStartAction(f, f, f, NoMessage, c, e, None, then)

                    case None =>
                        then
                }
            }
            else
                then

        case LLCrusadeAction(f, Nil, tokens, then) =>
            if (f.hasTrait(LizardsSpiteful) && enemyTokens(f) < tokens)
                f.oscore(1)("removing tokens on", "Crusade".styled(f))

            then

        case LLCrusadeAction(f, c :: rest, tokens, then) =>
            defender(f, c, e => -e.vp) match {
                case Some(e) if f.at(c).count(Lizard) >= 2 =>
                    BattleStartAction(f, f, f, NoMessage, c, e, None, LLCrusadeAction(f, rest, tokens, then))

                case _ =>
                    LLCrusadeAction(f, rest, tokens, then)
            }

        // DAYLIGHT
        case DaylightNAction(40, f : LogicalLizards) =>
            val n = f.difficulty match {
                case CWEasy => 3
                case CWChallenging | CWNightmare => 5
                case _ => 4
            }

            LLRitualsAction(f, n, Next)

        case DaylightNAction(n, f : LogicalLizards) if n > 0 && n < 98 =>
            Next

        case LLRitualsAction(f, n, then) if n <= 0 || f.top.none =>
            then

        case LLRitualsAction(f, n, then) =>
            val d = f.top.get

            f.lost --> d --> f.revealed

            d.suit match {
                case s : BaseSuit if FoxRabbitMouse.has(s) =>
                    val l = clearings.%(matches(_, s)).%(placeable(f, _))

                    best(l)(c => (game.freeSlots(c) > 0).?(0).|(1), c => -enemyBuildings(f, c)) match {
                        case Some(c) =>
                            f.log("revealed", d, "for a ritual")

                            if (place(f, Lizard, 1, c) > 0 && f.rules(c) && f.pool(Garden(s)) && f.canBuild(c) && game.freeSlots(c) > 0) {
                                f.reserve --> Garden(s) --> c

                                f.log("placed", Garden(s).of(f), "in", c)
                            }

                        case None =>
                            f.log("revealed", d, "for a ritual, but had nowhere to place a warrior")
                    }

                case Bird =>
                    f.revealed --> d --> discard.direct

                    f.log("revealed", d, "for a bird ritual")

                    byPriority(f.all(Lizard)).sortBy(c => -f.at(c).count(Lizard)).starting.foreach { c =>
                        f.from(c) --> Lizard --> f.acolytes

                        f.log("moved", Lizard.of(f), "from", c, "to its", Acolytes.of(f, 2))
                    }

                    if (f.hasTrait(LizardsMartyrs) && f.pool(Lizard)) {
                        f.reserve --> Lizard --> f.acolytes

                        f.log("got", Acolytes.of(f, 1), "with", LizardsMartyrs.elem)
                    }

                case _ =>
                    f.log("revealed", d, "and did nothing")
            }

            LLRitualsAction(f, n - 1, then)

        // EVENING
        case EveningNAction(40, f : LogicalLizards) =>
            val vp = f.orderSuit match {
                case Some(s : BaseSuit) if FoxRabbitMouse.has(s) => LogicalLizards.gardenVP(f.pooled(Garden(s)))
                case _ => FoxRabbitMouse./(s => LogicalLizards.gardenVP(f.pooled(Garden(s)))).maxOr(0)
            }

            f.oscore(vp)("from the", "Gardens".styled(f))

            if (f.lost.any) {
                f.lost --> f.lost.$ --> discard.direct

                f.log("discarded its", "Lost Souls".styled(f))
            }

            f.revealed --> f.revealed.$.reverse --> f.lost

            LLCraftAction(f, CWNightmareAction(f, LLErraticAction(f, Next)))

        case EveningNAction(n, f : LogicalLizards) if n > 0 && n < 98 =>
            Next

        case LLCraftAction(f, then) =>
            if (deck.none && pile.any)
                Shuffle[DeckCard](pile, ShufflePileAction(_, LLCraftAction(f, then)))
            else
            deck.$.starting match {
                case Some(d) =>
                    deck --> d --> f.lost

                    d match {
                        case d : CraftItemCard if game.uncrafted.has(d.item) =>
                            game.uncrafted :-= d.item
                            f.forTrade +:= d.item.pristine

                            f.nscore(1)("crafting", d.item)(f, "revealed and crafted", d.item, d, ForVP)

                            AnotherPlayerCraftsItemAction(f, then)

                        case _ =>
                            f.log("revealed", d, "and put it in its", "Lost Souls".styled(f))

                            then
                    }

                case None =>
                    then
            }

        case LLErraticAction(f, then) =>
            if (f.hasTrait(LizardsErratic) && deck.any) {
                val d = deck.$.head

                deck --> d --> f.lost

                f.log("put", d, "in its", "Lost Souls".styled(f), "with", LizardsErratic.elem)
            }

            then

        case _ => UnknownContinue
    }
}
