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

// DRILLBIT DUCHY (Law of Rootbotics 10): the Underground Duchy as a bot. It recruits into the Burrow, digs tunnels in the ordered
// clearings, battles, builds a citadel or a market, then takes the actions of its swayed ministers; in Evening it rallies, scores its
// markets and sways one minister of the order's suit.
//
// Readings:
// - its board's ministers, top to bottom: Captain, Marshal, Foremole (fox, rabbit, mouse), Brigadier, Banker, Mayor, then the Earl of Stone,
//   the Baron of Dirt and the Duchess of Mud; a crown removed by Cost of Errors may be placed again by a later Sway
// - the Moles showing are those of the citadel spaces left empty: 1, 2 and 4 with 1, 2 and 3 citadels on the map
// - the two setup cards are drawn at its first Birdsong, as the deck is dealt after the factions' setup; a bird sways the topmost minister
// - Build picks the clearing first (ruled, most Duchy warriors); with no citadel (or market) left it places the other kind
// - a Dig with fewer warriors than it moves (the Brigadier's) moves all those in the Burrow; a snared target only loses the snare
// - Rally moves only where the move is legal (ruling one of the clearings), else to the Burrow
// - Investors applies when the Duchy's buildings are removed on a human's turn, after the crown is removed
// - Invaders' battles, when the Build clearing has no open slot, are in each clearing it rules

case object DuchyFoundations extends CWTrait {
    val name = "Foundations"
    val image = "trait-duchy-foundations"
    val text = "Whenever Cost of Errors triggers, it now removes the crown from the bottommost swayed minister whose suit matches a clearing from which a building was removed.".txt
}

case object DuchyInvestors extends CWTrait {
    val name = "Investors"
    val image = "trait-duchy-investors"
    val text = "Whenever a human triggers Cost of Errors, they must discard a card that matches a clearing from which a Duchy building was removed. If they discard a matching card, the Duchy loses one victory point. If they cannot, the Duchy sways a minister, as in the Sway action, but the minister must also match a clearing of removal.".txt
}

case object DuchyOverwhelm extends CWTrait {
    val name = "Overwhelm"
    val image = "trait-duchy-overwhelm"
    val text = "You now Dig twice per turn, and it now requires and moves only three warriors (not four).".txt
}

case object DuchyInvaders extends CWTrait {
    val name = "Invaders"
    val image = "trait-duchy-invaders"
    val text = "The clearing tie for the Dig action is now \"such a clearing that has the most enemy buildings, then the fewest enemy warriors.\" If you cannot build because no building slots are open, battle in each clearing instead.".txt
}

case object CostOfErrors extends FactionEffect {
    val name = "Cost of Errors"
}

trait DrillbitDuchy extends Underground with Clockwork {
    def human = UD
    def difficultyCards = "duchy"
    val traitList = $[CWTrait](DuchyFoundations, DuchyInvestors, DuchyOverwhelm, DuchyInvaders)

    override def abilities(options : $[Meta.O]) : $[Effect] = $(CostOfErrors, PoorManualDexterity, HatesSurprises)

    override val ministers : $[Minister] = DrillbitDuchy.board

    override def note : Elem = SpacedDash ~ "Clockwork".hh ~ " bot"

    override def motto = "Dig".styled(this)
}

case object CWUD extends DrillbitDuchy {
    val name = "Drillbit Duchy"
    val short = "CWUD"
    val style = "ud"
    val priority = "G"

    def advertising = 3.times(Tunnel.img(this)).merge
}

object DrillbitDuchy {
    val board : $[Minister] = $(Captain, Marshal, Foremole, Brigadier, Banker, Mayor, Earl, Baron, Duchess)

    def suit(m : Minister) : BaseSuit = $[BaseSuit](Fox, Rabbit, Mouse)(board.indexOf(m) % 3)

    def moles(citadels : Int) = $(0, 1, 2, 4).lift(citadels).|(4)
}

class DrillbitDuchyPlayer(f : DrillbitDuchy)(implicit game : Game) extends UndergroundPlayer(f) with ClockworkState {
    // the two ministers of its setup are swayed at its first Birdsong, once the deck is dealt
    var started = false

    def unswayed = DrillbitDuchy.board.diff(swayed)
}

case class DDSetupCornerAction(f : DrillbitDuchy, random : Clearing) extends RandomAction[Clearing]
case class DDStartAction(f : DrillbitDuchy, n : Int, then : ForcedAction) extends ForcedAction
case class DDDigAction(f : DrillbitDuchy, need : Int, move : Int, brigadier : Boolean, then : ForcedAction) extends ForcedAction
case class DDBattlesAction(f : DrillbitDuchy, l : $[Clearing], then : ForcedAction) extends ForcedAction
case class DDBuildAction(f : DrillbitDuchy, then : ForcedAction) extends ForcedAction
case class DDMinistersAction(f : DrillbitDuchy, l : $[Minister], then : ForcedAction) extends ForcedAction
case class DDRallyAction(f : DrillbitDuchy, l : $[Clearing], then : ForcedAction) extends ForcedAction
case class DDEveningAction(f : DrillbitDuchy) extends ForcedAction
case class DDInvestorsAction(e : Faction, f : DrillbitDuchy, l : $[Clearing], then : ForcedAction) extends ForcedAction
case class DDInvestorsDiscardAction(self : Faction, f : DrillbitDuchy, d : DeckCard, then : ForcedAction) extends BaseAction("Discard for", DuchyInvestors.name.styled(f))(d.img) with ViewCard

object ClockworkDuchyExpansion extends FactionExpansion[DrillbitDuchy] {
    import Clockwork._

    def sway(f : DrillbitDuchy, m : Minister)(implicit game : Game) : Unit = {
        f.swayed :+= m

        f.log("swayed", m.of(f))
    }

    // the topmost unswayed minister matching one of the suits (all of them for a bird)
    def topmost(f : DrillbitDuchy, s : $[Suit])(implicit game : Game) = f.unswayed.%(m => s.has(Bird) || s.has(DrillbitDuchy.suit(m))).starting

    def tunnels(f : DrillbitDuchy)(implicit game : Game) = f.all(Tunnel)

    def recruit(f : DrillbitDuchy)(implicit game : Game) : Unit = {
        val base = f.difficulty match {
            case CWEasy => 1
            case CWChallenging | CWNightmare => 3
            case _ => 2
        }

        val n = base + DrillbitDuchy.moles(f.all(Citadel).num) + f.swayed.has(Foremole).??(1)
        val k = min(n, f.pooled(Mole))

        if (k > 0) {
            f.reserve --> k.times(Mole) --> f.burrow

            f.log("recruited", k.times(Mole.of(f)).comma, "in", f.burrow)
        }
    }

    def battle(f : DrillbitDuchy, c : Clearing, then : ForcedAction)(implicit game : Game) : Continue =
        defender(f, c, e => -e.at(c).of[Building].num) match {
            case Some(e) =>
                f.extraHits = (f.swayed.has(Captain) && f.at(c).has(Tunnel)).??(1)

                BattleStartAction(f, f, f, NoMessage, c, e, None, then)

            case None =>
                then
        }

    def perform(action : Action, soft : Void)(implicit game : Game) = action match {
        case CreatePlayerAction(f : DrillbitDuchy) =>
            game.states += f -> new DrillbitDuchyPlayer(f)

            FactionInitAction(f)

        case FactionSetupAction(f : DrillbitDuchy) =>
            val bots = factions.of[Clockwork].but(f).%(_.is[Hero].not)./~(e => board.corners.%(c => e.at(c).any))
            val free = board.corners.diff(game.corners).diff(bots).%(f.canPlace)
            val l = free.some.|(board.corners.diff(bots)).some.|(board.corners)

            Random[Clearing](l, DDSetupCornerAction(f, _))

        case DDSetupCornerAction(f, c) =>
            game.corners :+= c

            f.reserve --> Tunnel --> c
            f.reserve --> 2.times(Mole) --> c

            f.log("placed", Tunnel.of(f), "and", Mole.sof(f), "in", c)

            game.connected(c).%(f.canPlace).foreach { x =>
                val k = min(2, f.pooled(Mole))

                if (k > 0) {
                    f.reserve --> k.times(Mole) --> x

                    f.log("placed", k.times(Mole.of(f)).comma, "in", x)
                }
            }

            SetupFactionsAction

        // COST OF ERRORS
        case BattlePostHitInAction(b, e, f : DrillbitDuchy, p, then) =>
            p match {
                case Mole => e.log("smashed", Mole.of(f))
                case Tunnel => e.log("collapsed", Tunnel.of(f))
                case p => e.log("wrecked", p.of(f))
            }

            then

        case ForcedRemoveProcessAction(f : DrillbitDuchy, then) =>
            val where = game.limboClearings.%(c => f.limbo(c).$.exists(_.piece.is[Building]))

            if (where.any) {
                val ss = where./~(Clockwork.suits(_)).distinct

                val m = f.hasTrait(DuchyFoundations).?(f.swayed.%(m => ss.has(DrillbitDuchy.suit(m))).lastOption).|(f.swayed.lastOption)

                m.foreach { m =>
                    f.swayed :-= m

                    f.log("lost the crown of", m.of(f), "with", CostOfErrors.of(f))
                }

                val e = game.current

                if (f.hasTrait(DuchyInvestors) && e != f && e.is[Clockwork].not && factions.has(e))
                    DDInvestorsAction(e, f, where, then)
                else
                    then
            }
            else
                then

        case DDInvestorsAction(e, f, where, then) =>
            val l = e.hand.%(d => where.exists(c => d.matches(c.cost)))

            if (l.any)
                Ask(e).each(l)(d => DDInvestorsDiscardAction(e, f, d, then)).needOk
            else {
                e.log("had no matching card for", DuchyInvestors.elem)

                topmost(f, where./~(suits(_)).distinct) match {
                    case Some(m) => sway(f, m)
                    case None =>
                }

                then
            }

        case DDInvestorsDiscardAction(e, f, d, then) =>
            e.hand --> d --> discard(e)

            e.log("discarded", d, "for", DuchyInvestors.elem)

            f.oscore(-1)("from", DuchyInvestors.elem)

            then

        // BIRDSONG
        case BirdsongNAction(40, f : DrillbitDuchy) if f.started.not =>
            f.started = true

            DDStartAction(f, 2, BirdsongNAction(40, f))

        case DDStartAction(f, n, then) if n <= 0 =>
            then

        case DDStartAction(f, n, then) =>
            if (deck.none && pile.any)
                Shuffle[DeckCard](pile, ShufflePileAction(_, DDStartAction(f, n, then)))
            else
            deck.$.starting match {
                case Some(d) =>
                    deck --> d --> discard.quiet

                    f.log("drew", d)

                    topmost(f, $(d.suit)).foreach(sway(f, _))

                    DDStartAction(f, n - 1, then)

                case None =>
                    then
            }

        case BirdsongNAction(40, f : DrillbitDuchy) =>
            CWRevealOrderAction(f, CWCraftOrderAction(f, Next))

        case BirdsongNAction(50, f : DrillbitDuchy) =>
            recruit(f)

            Next

        case BirdsongNAction(n, f : DrillbitDuchy) if n > 10 && n < 98 =>
            Next

        // DAYLIGHT
        case DaylightNAction(40, f : DrillbitDuchy) =>
            val battles = DDBattlesAction(f, byPriority(ordered(f)), DDBuildAction(f, DDMinistersAction(f, DrillbitDuchy.board, Next)))

            if (f.hasTrait(DuchyOverwhelm))
                DDDigAction(f, 3, 3, false, DDDigAction(f, 3, 3, false, battles))
            else
                DDDigAction(f, 4, 4, false, battles)

        case DaylightNAction(n, f : DrillbitDuchy) if n > 0 && n < 98 =>
            Next

        case DDDigAction(f, need, n, brigadier, then) =>
            val bird = brigadier || f.escalated
            val l0 = brigadier.?(clearings).|(ordered(f)).%(c => f.at(c).has(Tunnel).not && f.at(c).of[Building].none).%(placeable(f, _))
            val l = (f.pooled(Tunnel) > 0 || tunnels(f).any).??(l0)

            def enemyTokens(c : Clearing) = enemies(f)./(_.at(c).of[Token].num).sum

            val target =
                if (f.at(f.burrow).num < need)
                    None
                else
                if (f.hasTrait(DuchyInvaders))
                    best(l)(c => -enemyBuildings(f, c), c => enemyWarriors(f, c))
                else
                if (bird)
                    best(l)(c => -(enemyBuildings(f, c) + enemyTokens(c)))
                else
                    best(l)(c => -game.freeSlots(c), c => enemyWarriors(f, c))

            target match {
                case Some(c) if snared(f, c).any =>
                    removeSnare(f, c)

                    then

                case Some(c) =>
                    if (f.pooled(Tunnel) > 0) {
                        f.reserve --> Tunnel --> c

                        f.log("dug", Tunnel.of(f), "in", c)
                    }
                    else {
                        val o = best(tunnels(f))(o => f.at(o).count(Mole)).get

                        f.from(o) --> Tunnel --> c

                        f.log("rerouted", Tunnel.of(f), "to", c, "from", o)
                    }

                    val l = f.at(f.burrow).take(n)

                    f.from(f.burrow) --> l --> c

                    f.log("moved", l./(_.of(f)).comma, "from", f.burrow, "to", c)

                    MoveCompleteAction(f, f, f.burrow, c, l, $, then)

                case None =>
                    then
            }

        case DDBattlesAction(f, Nil, then) =>
            then

        case DDBattlesAction(f, c :: rest, then) =>
            battle(f, c, DDBattlesAction(f, rest, then))

        case DDBuildAction(f, then) =>
            best(clearings.%(f.rules))(c => -f.at(c).count(Mole)) match {
                case Some(c) if f.canBuild(c) && f.pooled(Citadel) + f.pooled(Market) > 0 =>
                    val p = (f.pooled(Mole) >= 9).?(Citadel).|(Market)
                    val q = (f.pooled(p) > 0).?(p).|((p == Citadel).?(Market).|(Citadel))

                    f.reserve --> q --> c

                    f.log("built", q.of(f), "in", c)

                    then

                case o =>
                    if (f.pooled(Citadel) + f.pooled(Market) > 0)
                        f.oscore(1)("unable to build")

                    if (f.hasTrait(DuchyInvaders) && o.exists(c => game.freeSlots(c) <= 0))
                        DDBattlesAction(f, byPriority(clearings.%(f.rules)), then)
                    else
                        then
            }

        case DDMinistersAction(f, Nil, then) =>
            then

        case DDMinistersAction(f, m :: rest, then) if f.swayed.has(m).not =>
            DDMinistersAction(f, rest, then)

        case DDMinistersAction(f, m :: rest, then) =>
            val next = DDMinistersAction(f, rest, then)

            m match {
                case Marshal =>
                    best(clearings.%(c => f.at(c).of[Building].any).%(placeable(f, _)))(c => f.at(c).count(Mole)) match {
                        case Some(c) =>
                            f.log("acted with", m.of(f))

                            place(f, Mole, 1, c)

                        case None =>
                    }

                    next

                case Brigadier =>
                    if (f.at(f.burrow).num >= 3) {
                        f.log("acted with", m.of(f))

                        DDDigAction(f, 3, f.hasTrait(DuchyOverwhelm).?(3).|(4), true, next)
                    }
                    else
                        next

                case Banker =>
                    f.log("acted with", m.of(f))

                    DDBuildAction(f, next)

                case Mayor =>
                    best(clearings.%(f.rules).%(c => f.at(c).has(Mole)))(c => -f.at(c).count(Mole)) match {
                        case Some(c) =>
                            f.from(c) --> Mole --> f.reserve

                            f.nscore(1)("with", m.of(f))(m.of(f), "removed", Mole.of(f), "from", c, ForVP)

                        case None =>
                    }

                    next

                case Earl =>
                    if (f.all(Citadel).any)
                        f.oscore(f.all(Citadel).num)("with", m.of(f))

                    next

                case Baron =>
                    if (f.all(Market).any)
                        f.oscore(f.all(Market).num)("with", m.of(f))

                    next

                case Duchess =>
                    if (f.pooled(Tunnel) == 0)
                        f.oscore(2)("with", m.of(f))

                    next

                case _ =>
                    next
            }

        // EVENING
        case EveningNAction(40, f : DrillbitDuchy) =>
            DDRallyAction(f, byPriority(ordered(f).%(c => f.at(c).of[Building].none && f.at(c).count(Mole).in(1, 2))), DDEveningAction(f))

        case EveningNAction(n, f : DrillbitDuchy) if n > 0 && n < 98 =>
            Next

        case DDRallyAction(f, Nil, then) =>
            clearings.%(f.rules).foreach { c =>
                val k = f.at(c).count(Mole) - 4

                if (k > 0) {
                    f.from(c) --> k.times(Mole) --> f.burrow

                    f.log("rallied", k.times(Mole.of(f)).comma, "from", c, "to", f.burrow)
                }
            }

            then

        case DDRallyAction(f, c :: rest, then) =>
            val l = f.at(c).%(_ == Mole)

            if (l.none)
                DDRallyAction(f, rest, then)
            else
            best(adjacent(c).%(d => f.at(d).of[Building].any).%(d => canMove(f, c, d)))(d => f.at(d).count(Mole)) match {
                case Some(d) =>
                    move(f, c, d, l, DDRallyAction(f, rest, then))

                case None =>
                    f.from(c) --> l --> f.burrow

                    f.log("rallied", l./(_.of(f)).comma, "from", c, "to", f.burrow)

                    DDRallyAction(f, rest, then)
            }

        case DDEveningAction(f) =>
            if (f.all(Market).any)
                f.oscore(f.all(Market).num)("for", Market.sof(f))

            val m = f.orderSuit.%(_ != Bird)./~(s => f.unswayed.%(m => DrillbitDuchy.suit(m) == s).starting).||(f.unswayed.lastOption)

            m.foreach(sway(f, _))

            CWNightmareAction(f, CWDiscardOrderAction(f, Next))

        case _ => UnknownContinue
    }
}
