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

// RIVERFOLK ROBOTS (Law of Rootbotics 9): the Riverfolk Company as a bot. Its hand is the Market, five face-up cards other players
// buy as the Hand Card service; its services cost 2, 3 or 4 warriors by the buyer's score. It builds a trade post a turn, recruits in
// the ordered clearings and, when no one pays it (shield) or its supply is empty (sword), it organizes, battles and racketeers.
// The Riverfolk's Basic Services for the other bots are here too (ClockworkServices).
//
// Readings:
// - the Market is the bot's hand, cards added at its right end, the rightmost the order
// - the five Market cards of its setup are drawn at its first Birdsong, as the deck is dealt after the factions' setup
// - a trade post goes in an ordered clearing it can place in, of one of the clearing's suits it still has
// - Score takes the warriors of the player with the most in Payments (priority on a tie), the Riverfolk's own included
// - Involved: the Riverfolk's warriors are its Mercenaries for every enemy of a human who bought no Mercenaries in Birdsong,
//   until that human's turn ends
// - Basic Services: bots buy the Hand Card when crafting fails and Mercenaries before battling with two or fewer warriors where
//   Riverfolk warriors are; they never buy Mercenaries to place a building, nor Riverboats; the Logical Lizards buy nothing

case object RiverfolkGreedy extends CWTrait {
    val name = "Greedy"
    val image = "trait-riverfolk-greedy"
    val text = "Score 1 VP whenever the player with the most points buys any number of your services.".txt
}

case object RiverfolkInvolved extends CWTrait {
    val name = "Involved"
    val image = "trait-riverfolk-involved"
    val text = "If a human does not buy your Mercenaries service on their turn, treat your warriors as if all of that player's enemies bought Mercenaries. The Vagabond can buy Mercenaries to avoid this penalty but does not benefit from the service.".txt
}

case object RiverfolkGarrison extends CWTrait {
    val name = "Garrison"
    val image = "trait-riverfolk-garrison"
    val text = "As defender in battle, you are never defenseless, and your trade posts each add one to your maximum rolled hits.".txt
}

case object RiverfolkFerocious extends CWTrait {
    val name = "Ferocious"
    val image = "trait-riverfolk-ferocious"
    val text = "As attacker in battle, your maximum rolled hits is always three.".txt
}

trait RiverfolkRobots extends Trader with Clockwork {
    def human = RF
    def difficultyCards = "riverfolk"
    val traitList = $[CWTrait](RiverfolkGreedy, RiverfolkInvolved, RiverfolkGarrison, RiverfolkFerocious)

    def abilities(options : $[Meta.O]) : $[Effect] = $(Swimmers, Protectionism, PoorManualDexterity, HatesSurprises)

    val warrior = Otter

    def recruitIn(implicit game : Game) : $[Clearing] = game.riverside

    override val transports : $[$[Transport]] = $($(RuledMove), $(Waterway))

    val services : $[Service] = $(BuyCard, Riverboats, Mercenaries(this))

    override def note : Elem = SpacedDash ~ "Clockwork".hh ~ " bot"
}

case object CWRF extends RiverfolkRobots {
    val name = "Riverfolk Robots"
    val short = "CWRF"
    val style = "rf"
    val priority = "G"
}

class RiverfolkRobotsPlayer(f : RiverfolkRobots)(implicit game : Game) extends TraderPlayer(f) with ClockworkState {
    var shield = false
    var sword = false

    // the Market cards added this turn
    var added : $[DeckCard] = $

    // Involved: the factions given Mercenaries for the current human's turn
    var involved : $[Faction] = $

    // the battle its Garrison already counted
    var garrisoned : |[Battle] = None

    override def orderSuit = hand.$.lastOption./(_.suit)

    override def pricelist(e : Faction) = super.pricelist(e)./{ o =>
        o.purchase match {
            case Mercenaries(_) if e.is[Hero] => o.copy(cost = RiverfolkRobots.cost(e), available = hasTrait(RiverfolkInvolved))
            case _ => o.copy(cost = RiverfolkRobots.cost(e))
        }
    }
}

object RiverfolkRobots {
    // a service's price, by the buyer's score
    def cost(e : Faction)(implicit game : Game) = (e.vp >= 20).?(4).|((e.vp >= 10).?(3).|(2))
}

case class RRStockAction(f : RiverfolkRobots, then : ForcedAction) extends ForcedAction
case class RRBattlesAction(f : RiverfolkRobots, l : $[Clearing], then : ForcedAction) extends ForcedAction
case class RRSwordAction(f : RiverfolkRobots) extends ForcedAction
case class RRHandCardAction(f : Clockwork, s : Trader, random : DeckCard, then : ForcedAction) extends RandomAction[DeckCard]

object ClockworkServices {
    import Clockwork._

    // Basic Services 1: bots that may buy from that Riverfolk now, and how many more services they may buy from it this turn
    def sellers(f : Clockwork)(implicit game : Game) : $[Trader] = if (f.is[LogicalLizards]) $ else traders.%(s => (s : Faction) != f && f.vp >= s.vp)

    def price(f : Faction, s : Trader, v : Service)(implicit game : Game) = s match {
        case s : RiverfolkRobots => RiverfolkRobots.cost(f)
        case s => s.prices(v)
    }

    def room(f : Clockwork, s : Trader)(implicit game : Game) = s match {
        case s : RiverfolkRobots => 99
        case s => 1 + s.tradeposts.%(f.present).num - f.bought.count(s)
    }

    def affords(f : Clockwork, s : Trader, n : Int)(implicit game : Game) = f match {
        case f : Vagabot => f.inv.ready.any
        case f : AutomatedAlliance => true
        case f : WarriorFaction => f.pooled(f.warrior) >= n
        case _ => false
    }

    def pay(f : Clockwork, s : Trader, n : Int)(implicit game : Game) {
        f.bought :+= s

        f match {
            case f : Vagabot =>
                ClockworkVagabotExpansion.spend(f, 1)

                val k = min(n, s.pooled(s.warrior))
                s.reserve --> k.times(s.warrior) --> s.payments

            case f : AutomatedAlliance =>
                val k = min(n, s.pooled(s.warrior))
                s.reserve --> k.times(s.warrior) --> s.payments

            case f : WarriorFaction =>
                f.reserve --> n.times(f.warrior) --> s.payments

            case _ =>
        }

        f.log("paid", s, n.hl, "for a service")
    }

    def greedy(f : Faction, s : Trader)(implicit game : Game) {
        s match {
            case s : RiverfolkRobots if s.hasTrait(RiverfolkGreedy) && factions.but(f).forall(_.vp <= f.vp) =>
                s.oscore(1)("with", RiverfolkGreedy.elem)

            case _ =>
        }
    }

    // Hand Card: a Market card with an available item, bought when the order card has none
    def handCards(f : Clockwork)(implicit game : Game) : $[(Trader, $[DeckCard])] =
        sellers(f).%(s => affords(f, s, price(f, s, BuyCard)) && room(f, s) > 0).map { s =>
            val l = s.hand.$.of[CraftItemCard].%(d => craftable(f, d))
            val top = l./(_.vp).maxOr(0)
            (s, l.%(_.vp == top) : $[DeckCard])
        }.filter(x => x._2.nonEmpty)

    // Mercenaries: before battling with two or fewer warriors where the Riverfolk's warriors are
    def mercenaries(f : Clockwork, c : Clearing)(implicit game : Game) : |[Trader] =
        f.is[Vagabot].not.??(sellers(f).%(s => f.has(Mercenaries(s)).not && s.at(c).of[Warrior].any && f.at(c).of[Warrior].num <= 2 && affords(f, s, price(f, s, Mercenaries(s))) && room(f, s) > 0).starting)
}

object ClockworkRiverfolkExpansion extends FactionExpansion[RiverfolkRobots] {
    import Clockwork._
    import ClockworkServices._

    def robots(implicit game : Game) = factions.of[RiverfolkRobots]

    def ordered(f : RiverfolkRobots)(implicit game : Game) = clearings.%(c => f.orderSuit.exists(matches(c, _)))

    def paid(f : RiverfolkRobots, e : Faction)(implicit game : Game) = f.payments.$.count(_.faction == e)

    def perform(action : Action, soft : Void)(implicit game : Game) = action match {
        // SERVICES FOR THE OTHER BOTS (Basic Services)
        case CWCraftOrderAction(f, then) if f.orderCard.exists(d => craftable(f, d).not) && handCards(f).any =>
            val (s, l) = handCards(f).head

            Random[DeckCard](l, RRHandCardAction(f, s, _, then))

        case RRHandCardAction(f, s, d, then) =>
            pay(f, s, price(f, s, BuyCard))

            greedy(f, s)

            f.order --> discard.quiet

            s.hand --> d --> f.order

            f.log("bought", d, "from", s, "as its", OrderCard)

            CWCraftOrderAction(f, then)

        case BattleStartAction(self, f : Clockwork, a, m, c, o, i, then) if o.is[Trader].not && mercenaries(f, c).any =>
            val s = mercenaries(f, c).get

            pay(f, s, price(f, s, Mercenaries(s)))

            greedy(f, s)

            f.services :+= Mercenaries(s)

            f.log("hired", Mercenaries(s).of(s), "from", s)

            BattleStartAction(self, f, a, m, c, o, i, then)

        case BirdsongNAction(20, f : Clockwork) =>
            f.bought = $

            Next

        // GREEDY
        case BuyServicesAction(f, s : RiverfolkRobots, l) =>
            if (l.any)
                greedy(f, s)

            PayForServicesAction(f, s, l, GetServicesAction(f, s, l))

        // INVOLVED
        case BirdsongNAction(26, f) if f.is[Clockwork].not && robots.exists(r => r.hasTrait(RiverfolkInvolved) && r.involved.none && f.has(Mercenaries(r)).not && r != f) =>
            robots.%(r => r.hasTrait(RiverfolkInvolved) && r.involved.none && f.has(Mercenaries(r)).not && r != f).foreach { r =>
                val l = factions.but(f).but(r).%!(f.friends).%(e => e.has(Mercenaries(r)).not)

                l.foreach(e => e.services :+= Mercenaries(r))

                r.involved = f +: l

                r.log("joined the enemies of", f, "with", RiverfolkInvolved.elem)
            }

            BirdsongNAction(26, f)

        case FactionCleanUpAction(f) if robots.exists(_.involved.starting.has(f)) =>
            robots.%(_.involved.starting.has(f)).foreach { r =>
                r.involved.drop(1).foreach(e => e.services = e.services.but(Mercenaries(r)))

                r.involved = $
            }

            FactionCleanUpAction(f)

        // GARRISON AND FEROCIOUS
        case BattleAdjustRollAction(b, f : RiverfolkRobots, o, fs, os, fr, or) if f.hasTrait(RiverfolkFerocious) && fs != 3 && fs > 0 =>
            BattleAdjustRollAction(b, f, o, 3, os, fr, or)

        case BattleAdjustRollAction(b, f, o : RiverfolkRobots, fs, os, fr, or) if o.hasTrait(RiverfolkGarrison) && o.garrisoned.exists(_ eq b).not =>
            o.garrisoned = Some(b)

            if (o.used.has(Defenseless).not)
                o.used :+= Defenseless

            BattleAdjustRollAction(b, f, o, fs, os + o.tradeposts.count(b.clearing), fr, or)

        // SETUP
        case CreatePlayerAction(f : RiverfolkRobots) =>
            game.states += f -> new RiverfolkRobotsPlayer(f)

            FactionInitAction(f)

        case FactionSetupAction(f : RiverfolkRobots) =>
            game.riverside.%(f.canPlace).foreach { c =>
                if (f.pool(Otter)) {
                    f.reserve --> Otter --> c

                    f.log("placed", Otter.of(f), "in", c)
                }
            }

            f.reserve --> Otter --> f.payments

            f.log("placed", Otter.of(f), "in", "Payments".styled(f))

            SetupFactionsAction

        case BattlePostHitInAction(b, e, f : RiverfolkRobots, p, then) =>
            p match {
                case Otter => e.log("short-circuited", Otter.of(f))
                case p => e.log("scrapped", p.of(f))
            }

            then

        // trade posts removed go back to the board
        case ForcedRemoveTargetEffectAction(e, c, f : RiverfolkRobots, TradePost(s), then) =>
            then

        // BIRDSONG
        case BirdsongNAction(40, f : RiverfolkRobots) =>
            f.added = $
            f.shield = false
            f.sword = false

            RRStockAction(f, Next)

        case RRStockAction(f, then) if f.hand.num < 5 && (deck.any || pile.any) =>
            if (deck.none)
                Shuffle[DeckCard](pile, ShufflePileAction(_, RRStockAction(f, then)))
            else {
                val d = deck.$.head

                deck --> d --> f.hand

                f.added :+= d

                f.log("added", d, "to its", "Market".styled(f))

                RRStockAction(f, then)
            }

        case RRStockAction(f, then) =>
            f.added.%(f.hand.has).%(d => craftable(f, d)).starting match {
                case Some(d : CraftItemCard) =>
                    game.uncrafted :-= d.item

                    f.forTrade +:= d.item.pristine

                    f.hand --> d --> discard.quiet

                    f.nscore(1)("crafting", d.item)(f, "crafted", d.item, d, ForVP)

                    f.orderSuit.foreach(s => f.log("set its order to", s))

                    AnotherPlayerCraftsItemAction(f, then)

                case _ =>
                    f.orderSuit.foreach(s => f.log("set its order to", s))

                    then
            }

        case BirdsongNAction(n, f : RiverfolkRobots) if n > 10 && n < 98 =>
            Next

        // DAYLIGHT
        case DaylightNAction(40, f : RiverfolkRobots) =>
            // Build and Garrison
            val l = ordered(f).%(c => f.at(c).of[TradePost].none).%(placeable(f, _)).%(c => suits(c).exists(s => f.pool(TradePost(s))))
            val top = bestFaction(factions.but(f).%(e => paid(f, e) > 0))(e => -paid(f, e))

            best(l)(c => top.exists(_.at(c).any).?(0).|(1)) match {
                case Some(c) if snared(f, c).any =>
                    removeSnare(f, c)

                case Some(c) =>
                    val s = suits(c).%(s => f.pool(TradePost(s))).head

                    f.reserve --> TradePost(s) --> c

                    f.log("built", TradePost(s).of(f), "in", c)

                    val n = f.difficulty match {
                        case CWEasy => 0
                        case CWChallenging | CWNightmare => 2
                        case _ => 1
                    }

                    place(f, Otter, n, c)

                case None =>
            }

            // Recruit
            val r = f.escalated.?(game.riverside).|(ordered(f))

            byPriority(r).foreach(c => place(f, Otter, 1, c))

            // Organize
            f.shield = f.payments.$.none
            f.sword = f.pool(Otter).not

            if (f.shield)
                f.log("had an empty", "Payments".styled(f), "box")

            if (f.sword)
                f.log("had no warriors in its supply")

            if (f.shield || f.sword) {
                f.oscore(1)("organizing")

                best(clearings.%(c => f.at(c).any).%(placeable(f, _)))(c => -enemyPieces(f, c)).foreach(c => place(f, Otter, 2, c))
            }

            // Battle
            if (f.shield)
                RRBattlesAction(f, byPriority(clearings), Next)
            else
                RRSwordAction(f)

        case RRSwordAction(f) =>
            if (f.sword)
                RRBattlesAction(f, byPriority(ordered(f)), Next)
            else
                Next

        case DaylightNAction(n, f : RiverfolkRobots) if n > 0 && n < 98 =>
            Next

        case RRBattlesAction(f, Nil, then) =>
            then

        case RRBattlesAction(f, c :: rest, then) =>
            defender(f, c, e => paid(f, e)) match {
                case Some(e) =>
                    BattleStartAction(f, f, f, NoMessage, c, e, None, RRBattlesAction(f, rest, then))

                case None =>
                    RRBattlesAction(f, rest, then)
            }

        // EVENING
        case EveningNAction(40, f : RiverfolkRobots) =>
            // Score
            bestFaction(factions.%(e => paid(f, e) > 0))(e => -paid(f, e)).foreach { e =>
                val l = f.payments.$.%(_.faction == e)

                f.oscore(l.num)("from", "Payments".styled(f))

                l --> game.recycle

                f.log("returned", l./(_.elem).comma)
            }

            // Racketeering
            if (f.shield || f.sword)
                clearings.foreach { c =>
                    val k = f.at(c).count(Otter) - 2

                    if (k > 0) {
                        f.from(c) --> k.times(Otter) --> f.payments

                        f.log("took", k.times(Otter.of(f)).comma, "from", c, "to", "Payments".styled(f))
                    }
                }

            // Discard
            1.to(f.shield.?(2).|(1)).foreach { _ =>
                f.hand.$.starting.foreach { d =>
                    f.hand --> d --> discard.quiet

                    f.log("discarded", d, "from its", "Market".styled(f))
                }
            }

            CWNightmareAction(f, Next)

        case EveningNAction(n, f : RiverfolkRobots) if n > 0 && n < 98 =>
            Next

        case EveningEndAction(f : RiverfolkRobots) =>
            FactionCleanUpAction(f)

        case _ => UnknownContinue
    }
}
