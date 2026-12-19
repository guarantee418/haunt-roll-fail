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

// ELECTRIC EYRIE (Law of Rootbotics 5): the Eyrie as a bot. Shares the Eyrie's pieces and Lords of the Forest (an Aviary with no leader);
// its Decree has a column for each suit (fox, rabbit, mouse, bird, left to right), and each card added goes in the column of its suit.
//
// Readings:
// - Recruit, Move and Battle of a column with no legal target do nothing; a bird column matches every clearing
// - Move leaves enough warriors to rule the origin (its warriors and roosts tied with each other player's warriors and buildings),
//   or as many as the column's cards, whichever is more; with no warrior to spare that column moves nothing
// - EyrieRelentless removes the buildings and tokens of the players with no warriors in each clearing with Eyrie warriors
// - War Tax: the owner of a building or token the Eyrie removes loses 1 VP, never going below 0

case object EyrieNobility extends CWTrait {
    val name = "Nobility"
    val image = "trait-eyrie-nobility"
    val text = "Turmoil is now triggered if you are unable to place a roost or if you are unable to place a warrior. When turmoil occurs, no victory points are lost and instead a point is scored for every bird card in your decree.".txt
}

case object EyrieRelentless extends CWTrait {
    val name = "Relentless"
    val image = "trait-eyrie-relentless"
    val text = "After resolving the Decree, remove all defenseless buildings and tokens in any clearings where you have warriors.".txt
}

case object EyrieSwoop extends CWTrait {
    val name = "Swoop"
    val image = "trait-eyrie-swoop"
    val text = "At the end of Daylight, recruit two warriors in the highest priority clearing in which you have no pieces.".txt
}

case object EyrieWarTax extends CWTrait {
    val name = "War Tax"
    val image = "trait-eyrie-wartax"
    val text = "Whenever you destroy a token or building, the owner of the token loses 1 VP.".txt
}

case object EyrieFocused extends CWTrait {
    val name = "Focused"
    val image = "trait-eyrie-focused"
    val text = "In battle, deal the extra hit even if the Battle column is tied for most cards.".txt
}

trait ElectricEyrie extends Aviary with Clockwork {
    def human = ED
    def difficultyCards = "eyrie"
    val traitList = $[CWTrait](EyrieNobility, EyrieRelentless, EyrieSwoop, EyrieWarTax, EyrieFocused)

    override def abilities(options : $[Meta.O]) = $(RuleIfTied, PoorManualDexterity, HatesSurprises)

    override def note : Elem = SpacedDash ~ "Clockwork".hh ~ " bot"

    override def motto = "Dominate".styled(this)

    def advertising = ED.advertising
}

case object CWED extends ElectricEyrie {
    val name = "Electric Eyrie"
    override def funName = NameReference(name, this) ~ " Eyrie"
    val short = "CWED"
    val style = "ed"
    val priority = "B"
}

class ElectricEyriePlayer(f : ElectricEyrie)(implicit game : Game) extends AviaryPlayer(f) with ClockworkState {
    val columns = ElectricEyrie.columns./(s => s -> game.cards.another[Card]("ee-" + s.name.toLowerCase + "-" + f.short)).toMap

    def count(s : Suit) = columns(s).num

    // the victory points the rightmost empty space of the Roosts track shows
    def track = $(0, 0, 1, 2, 3, 4, 4, 5).lift(all(Roost).num).|(5)
}

object ElectricEyrie {
    val columns = $[Suit](Fox, Rabbit, Mouse, Bird)
}

case class CWEESetupCornerAction(f : ElectricEyrie, random : Clearing) extends RandomAction[Clearing]
case class CWEEAddToDecreeAction(f : ElectricEyrie, then : ForcedAction) extends ForcedAction
case class CWEENewRoostAction(f : ElectricEyrie, then : ForcedAction) extends ForcedAction
case class CWEERecruitAction(f : ElectricEyrie, l : $[Suit], then : ForcedAction) extends ForcedAction
case class CWEEMoveAction(f : ElectricEyrie, l : $[Suit], then : ForcedAction) extends ForcedAction
case class CWEEBattleAction(f : ElectricEyrie, l : $[Suit], then : ForcedAction) extends ForcedAction
case class CWEEBuildAction(f : ElectricEyrie, then : ForcedAction) extends ForcedAction
case class CWEERelentlessAction(f : ElectricEyrie, l : $[Clearing], then : ForcedAction) extends ForcedAction
case class CWEESwoopAction(f : ElectricEyrie, then : ForcedAction) extends ForcedAction
case class CWEETurmoilAction(f : ElectricEyrie) extends ForcedAction
case class CWEEExtraHitAction(f : ElectricEyrie, then : ForcedAction) extends ForcedAction

object ClockworkEyrieExpansion extends FactionExpansion[ElectricEyrie] {
    import Clockwork._

    def suited(s : Suit)(implicit game : Game) = clearings.%(matches(_, s))

    def perform(action : Action, soft : Void)(implicit game : Game) = action match {
        case CreatePlayerAction(f : ElectricEyrie) =>
            game.states += f -> new ElectricEyriePlayer(f)

            FactionInitAction(f)

        case FactionSetupAction(f : ElectricEyrie) =>
            val bots = factions.of[Clockwork].but(f).%(_.is[Hero].not)./~(e => board.corners.%(c => e.at(c).any))
            val free = board.corners.diff(game.corners).diff(bots).%(f.canPlace).%(c => game.freeSlots(c) > 0)
            val opposite = free.%(c => board.opposite(c).exists(game.corners.has))
            val l = opposite.some.|(free).some.|(board.corners.diff(bots)).some.|(board.corners)

            Random[Clearing](l, CWEESetupCornerAction(f, _))

        case CWEESetupCornerAction(f, c) =>
            game.corners :+= c

            f.reserve --> Roost --> c
            f.reserve --> 6.times(Hawk) --> c

            f.log("placed", Roost.of(f), "and", 6.times(Hawk.of(f)).comma, "in", c)

            val viziers = (f.difficulty == CWEasy).?(1).|(2)

            viziers.times(()).foreach(_ => f.viziers --> LoyalVizier --> f.columns(Bird))

            if (f.difficulty == CWChallenging || f.difficulty == CWNightmare) {
                (deck.$ ++ pile.$).of[Ambush].%(_.suit == Bird).starting.foreach { d =>
                    if (deck.has(d))
                        deck --> d --> f.columns(Bird)
                    else
                        pile --> d --> f.columns(Bird)

                    f.log("added", d, "to its", Decree.of(f))
                }
            }

            SetupFactionsAction

        // BIRDSONG
        case BirdsongNAction(40, f : ElectricEyrie) =>
            CWRevealOrderAction(f, CWCraftOrderAction(f, CWEEAddToDecreeAction(f, CWEENewRoostAction(f, Next))))

        case BirdsongNAction(n, f : ElectricEyrie) if n > 10 && n < 98 =>
            Next

        case CWEEAddToDecreeAction(f, then) =>
            f.order.$.foreach { d =>
                f.order --> d --> f.columns(d.suit)
                f.log("added", d, "to the", d.suit.elem, "column of its", Decree.of(f))
            }

            then

        case CWEENewRoostAction(f, then) =>
            if (f.all(Roost).none && f.pooled(Roost) > 0) {
                val l = byPriority(f.orderSuit./(s => suited(s)).|(clearings)).%(c => f.canPlace(c) && game.freeSlots(c) > 0 && snared(f, c).none)

                if (f.pooled(Hawk) >= 4)
                    l.starting.foreach { c =>
                        f.reserve --> Roost --> c
                        f.reserve --> 4.times(Hawk) --> c

                        f.log("placed a new", Roost.of(f), "and", 4.times(Hawk.of(f)).comma, "in", c)
                    }
            }

            then

        // DAYLIGHT
        case DaylightNAction(40, f : ElectricEyrie) =>
            val l = ElectricEyrie.columns.%(f.count(_) > 0)

            CWEERecruitAction(f, l, CWEEMoveAction(f, l, CWEEBattleAction(f, l, CWEERelentlessAction(f, f.hasTrait(EyrieRelentless).??(byPriority(clearings).%(c => f.at(c).has(Hawk))), CWEEBuildAction(f, CWEESwoopAction(f, Next))))))

        case DaylightNAction(n, f : ElectricEyrie) if n > 0 && n < 98 =>
            Next

        case CWEERecruitAction(f, Nil, then) =>
            then

        case CWEERecruitAction(f, s :: rest, then) =>
            val n = f.count(s)
            val l = suited(s).%(c => f.at(c).has(Roost)).%(placeable(f, _))

            val target = best(l)(c => -enemyPieces(f, c), c => f.at(c).count(Hawk), c => pass(c).?(-100).|(-prio(c)))

            target match {
                case Some(c) =>
                    val k = place(f, Hawk, n, c)

                    if (k < n && snared(f, c).none && f.hasTrait(EyrieNobility))
                        CWEETurmoilAction(f)
                    else
                        CWEERecruitAction(f, rest, then)

                case None if f.hasTrait(EyrieNobility) =>
                    CWEETurmoilAction(f)

                case None =>
                    CWEERecruitAction(f, rest, then)
            }

        case CWEEMoveAction(f, Nil, then) =>
            then

        case CWEEMoveAction(f, s :: rest, then) =>
            val n = f.count(s)

            def leave(c : Clearing) = {
                val others = (factions ++ hirelings).but(f)./(e => e.at(c).%(p => p.is[Warrior] || p.is[Building]).num).maxOr(0)
                val r = f.at(c).count(Roost)
                val rule = max(0, others - r) + (others == 0 && r == 0).??(1)
                max(rule, n)
            }

            def spare(c : Clearing) = f.at(c).count(Hawk) - leave(c)

            val origins = suited(s).%(f.rules).%(c => spare(c) > 0).%(c => adjacent(c).exists(d => canMove(f, c, d)))

            best(origins)(c => -f.at(c).count(Hawk)) match {
                case Some(o) =>
                    val dests = adjacent(o).%(d => canMove(f, o, d))
                    val noRoost = dests.%(d => f.at(d).has(Roost).not)
                    val d = best(noRoost.some.|(dests))(d => enemyPieces(f, d), d => pass(d).?(-100).|(-prio(d))).get

                    if (snared(f, o).any) {
                        removeSnare(f, o)
                        CWEEMoveAction(f, rest, then)
                    }
                    else
                        move(f, o, d, spare(o).times(Hawk), CWEEMoveAction(f, rest, then))

                case None =>
                    CWEEMoveAction(f, rest, then)
            }

        case CWEEBattleAction(f, Nil, then) =>
            then

        case CWEEBattleAction(f, s :: rest, then) =>
            def defenseless(c : Clearing) = enemies(f).%(e => e.at(c).of[Warrior].none)./(_.at(c).of[Building].num).sum

            val l = suited(s).%(c => defender(f, c).any)

            best(l)(c => f.at(c).count(Roost), c => -defenseless(c), c => pass(c).?(-100).|(-prio(c))) match {
                case Some(c) =>
                    val e = defender(f, c, e => -e.at(c).of[Building].num).get
                    val most = ElectricEyrie.columns.but(s).forall(x => f.count(s) > f.count(x) || (f.hasTrait(EyrieFocused) && f.count(s) >= f.count(x)))

                    if (most)
                        f.log("deals an extra", "Hit".hh, "with the most cards in a column")

                    if (snared(f, c).any) {
                        removeSnare(f, c)
                        CWEEBattleAction(f, rest, then)
                    }
                    else {
                        f.extraHits = 0
                        val a = BattleStartAction(f, f, f, NoMessage, c, e, None, CWEEBattleAction(f, rest, then))
                        if (most) CWEEExtraHitAction(f, a) else a
                    }

                case None =>
                    CWEEBattleAction(f, rest, then)
            }

        case CWEEExtraHitAction(f, then) =>
            f.extraHits += 1

            then

        case CWEERelentlessAction(f, Nil, then) =>
            then

        case CWEERelentlessAction(f, c :: rest, then) =>
            val l = enemies(f).%(e => e.at(c).of[Warrior].none && e.at(c).exists(p => p.is[Building] || p.is[Token]))

            if (l.any)
                NukeAction(f, l, $(c), NukeType.AntiMaterial, CWEERelentlessAction(f, rest, then))
            else
                CWEERelentlessAction(f, rest, then)

        case CWEEBuildAction(f, then) =>
            val l = byPriority(clearings.%(f.rules).%(c => f.at(c).has(Roost).not)).%(c => game.freeSlots(c) > 0 && f.canPlace(c) || snared(f, c).any)

            l.starting match {
                case Some(c) if snared(f, c).any =>
                    removeSnare(f, c)
                    then

                case Some(c) if f.pooled(Roost) > 0 =>
                    f.reserve --> Roost --> c
                    f.log("built", Roost.of(f), "in", c)
                    then

                case _ =>
                    CWEETurmoilAction(f)
            }

        case CWEESwoopAction(f, then) =>
            if (f.hasTrait(EyrieSwoop))
                highest(clearings.%(c => f.at(c).none).%(placeable(f, _))).foreach { c =>
                    place(f, Hawk, 2, c)
                }

            then

        case CWEETurmoilAction(f) =>
            f.log("fell into", "Turmoil".styled(f))

            val birds = f.columns.values.$./~(_.$).%(_.suit == Bird).num

            if (f.hasTrait(EyrieNobility))
                f.oscore(birds)("for bird cards in", Decree.of(f))
            else
                f.oscore(-min(birds, f.vp))("due to", "Turmoil".hl)

            f.columns.values.foreach { col =>
                col.$.foreach {
                    case LoyalVizier => col --> LoyalVizier --> f.columns(Bird)
                    case d : DeckCard => col --> d --> discard.quiet
                    case _ =>
                }
            }

            Then(EveningStartAction(f))

        // EVENING
        case EveningNAction(40, f : ElectricEyrie) =>
            f.oscore(f.track)("for", f.all(Roost).num.hl, Roost.sof(f))

            CWNightmareAction(f, Next)

        case EveningNAction(n, f : ElectricEyrie) if n > 0 && n < 98 =>
            Next

        // WAR TAX
        case ForcedRemoveScoreAction(e : ElectricEyrie, c, f, p, n, m, then) if e.hasTrait(EyrieWarTax) && f != e && (p.is[Building] || p.is[Token]) && f.vp > 0 =>
            f.oscore(-1)("to the", EyrieWarTax.elem)

            e.oscore(n)(m, p.ofg(f))

            then

        case _ => UnknownContinue
    }
}
