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

// MECHANICAL MARQUISE 2.0 (Law of Rootbotics 4): the Marquise as a bot. Shares the Marquise's pieces, keep and buildings (a Feline), so the
// keep keeps the other players out of its clearing; its turn is played by ClockworkMarquiseExpansion, before the Marquise's own.
//
// Readings:
// - Recruit with more ordered clearings it rules than warriors to place: one in each, highest priority first
// - Escalated Move: from each clearing, highest priority first, to the adjacent clearing with the most enemy pieces, then a battle in each
//   clearing moved into, highest priority first
// - Blitz: the destination is the adjacent clearing with the most enemy pieces, as in Move
// - Hospitals: counts the warriors it had in the clearing when the battle started and after it ended

case object Blitz extends CWTrait {
    val name = "Blitz"
    val image = "trait-marquise-blitz"
    val text = "After your move action, select the highest priority clearing you rule without any enemy pieces. Move all but one warrior from the clearing and battle in the destination if opponents are present.".txt
}

case object Fortified extends CWTrait {
    val name = "Fortified"
    val image = "trait-marquise-fortified"
    val text = "Opponents require two hits to destroy each of your buildings. Assigning a single hit to a building has no effect.".txt
}

case object Hospitals extends CWTrait {
    val name = "Hospitals"
    val image = "trait-marquise-hospitals"
    val text = "After each battle as defender in which you lost at least 2 warriors, immediately recruit 2 warriors in the clearing with the keep token.".txt
}

case object IronWill extends CWTrait {
    val name = "Iron Will"
    val image = "trait-marquise-ironwill"
    val text = "In Escalated Daylight, recruit twice as many warriors.".txt
}

case object Overwhelming extends CWTrait {
    val name = "Overwhelming"
    val image = "trait-marquise-overwhelming"
    val text = ("Whenever you " ~ "Recruit".hh ~ ", score one point for every two warriors you cannot place because your supply is empty or because there are no legal clearings to place them in. " ~ "Expand".hh ~ " can only trigger once per turn.")
}

trait MechanicalMarquise extends Feline with Clockwork {
    def human = MC
    def difficultyCards = "marquise"
    val traitList = $[CWTrait](Blitz, Fortified, Hospitals, IronWill, Overwhelming)

    override def abilities(options : $[Meta.O]) = $(PoorManualDexterity, HatesSurprises)

    override def pieces(options : $[Meta.O]) = Cat *** 25 ++ Keep *** 1 ++ Sawmill *** 6 ++ Workshop *** 6 ++ Recruiter *** 6

    override def initialDamagePriorities(options : $[Meta.O]) = $(Cat, Keep, Sawmill, Workshop, Recruiter)

    override def note : Elem = SpacedDash ~ "Clockwork".hh ~ " bot"

    override def motto = "Expand".styled(this)
}

case object CWMC extends MechanicalMarquise {
    val name = "Mechanical Marquise 2.0"
    override def funName = NameReference(name, this) ~ " " ~ Span("2.0", styles.block)
    val short = "CWMC"
    val style = "mc"
    val priority = "A"
}

class MechanicalMarquisePlayer(f : MechanicalMarquise)(implicit game : Game) extends FelinePlayer(f) with ClockworkState {
    var built = false
    var hospital : |[(Clearing, Int)] = None

    // the victory points the rightmost empty space of a buildings track shows: +0 to +5
    def track(b : Building) = max(0, 6 - pooled(b) - 1)
}

object MechanicalMarquise {
    def building(s : Suit) : |[Building] = s match {
        case Fox => |(Sawmill)
        case Rabbit => |(Workshop)
        case Mouse => |(Recruiter)
        case _ => None
    }
}

case class MMBuildingsShuffledAction(f : MechanicalMarquise, shuffled : $[Clearing]) extends ShuffledAction[Clearing]
case class MMDaylightAction(f : MechanicalMarquise) extends ForcedAction
case class MMRecruitAction(f : MechanicalMarquise, then : ForcedAction) extends ForcedAction
case class MMBuildAction(f : MechanicalMarquise, then : ForcedAction) extends ForcedAction
case class MMMovesAction(f : MechanicalMarquise, l : $[Clearing], into : $[Clearing], then : ForcedAction) extends ForcedAction
case class MMMovedIntoAction(f : MechanicalMarquise, into : $[Clearing], then : ForcedAction) extends ForcedAction
case class MMBlitzAction(f : MechanicalMarquise, then : ForcedAction) extends ForcedAction
case class MMExpandAction(f : MechanicalMarquise) extends ForcedAction
case class MMHospitalsAction(f : MechanicalMarquise, then : ForcedAction) extends ForcedAction

object ClockworkMarquiseExpansion extends FactionExpansion[MechanicalMarquise] {
    import Clockwork._

    def perform(action : Action, soft : Void)(implicit game : Game) = action match {
        case CreatePlayerAction(f : MechanicalMarquise) =>
            game.states += f -> new MechanicalMarquisePlayer(f)

            FactionInitAction(f)

        case FactionSetupAction(f : MechanicalMarquise) =>
            val l = board.corners.diff(game.corners).%(f.canPlace).some.|(board.corners.diff(game.corners)).some.|(board.corners)

            Random[Clearing](l, CWRandomCornerAction(f, _))

        case CWRandomCornerAction(f : MechanicalMarquise, c) =>
            game.corners :+= c

            f.reserve --> Keep --> c
            f.keep = Some(c)

            f.log("placed", Keep.of(f), "in", c)

            clearings.but(board.opposite(c)).foreach { x =>
                f.reserve --> Cat --> x
            }

            f.reserve --> Cat --> c

            f.log("placed", Cat.sof(f), "through the forest")

            val l = (c +: game.connected(c)).%(x => game.freeSlots(x) > 0)

            Shuffle[Clearing](l, MMBuildingsShuffledAction(f, _))

        case MMBuildingsShuffledAction(f, l) =>
            val slots = l./~(c => min(game.freeSlots(c), 1).times(c)) ++ l./~(c => max(0, game.freeSlots(c) - 1).times(c))

            $(Sawmill, Workshop, Recruiter).lazyZip(slots).foreach { (b, c) =>
                f.reserve --> b --> c
                f.log("placed", b.of(f), "in", c)
            }

            SetupFactionsAction

        // BIRDSONG
        case BirdsongNAction(40, f : MechanicalMarquise) =>
            f.built = false
            f.expands = 0

            CWRevealOrderAction(f, CWCraftOrderAction(f, Next))

        case BirdsongNAction(n, f : MechanicalMarquise) if n > 10 && n < 98 =>
            Next

        // DAYLIGHT
        case DaylightNAction(40, f : MechanicalMarquise) =>
            MMDaylightAction(f)

        case DaylightNAction(n, f : MechanicalMarquise) if n > 0 && n < 98 =>
            Next

        case MMDaylightAction(f) if f.escalated =>
            f.log("resolved", "Escalated Daylight".styled(f))

            CWBattlesAction(f, byPriority(clearings), 0, MMRecruitAction(f, MMBuildAction(f, MMMovesAction(f, byPriority(clearings), $, Next))))

        case MMDaylightAction(f) =>
            val o = byPriority(ordered(f))

            CWBattlesAction(f, o, 0, MMRecruitAction(f, MMBuildAction(f, MMMovesAction(f, o, $, MMBlitzAction(f, MMExpandAction(f))))))

        case MMRecruitAction(f, then) =>
            var missed = 0

            if (f.escalated) {
                val n = f.hasTrait(IronWill).?(4).|(2)
                val ruled = clearings.%(f.rules).%(placeable(f, _))
                val l = ruled.%(pass) ++ ruled.%!(pass).sortBy(c => -prio(c))

                if (l.num == 1)
                    missed += 2 * n - place(f, Cat, 2 * n, l(0))
                else
                if (l.num >= 2)
                    l.take(2).foreach(c => missed += n - place(f, Cat, n, c))
                else
                    missed += 2 * n
            }
            else {
                val n = (f.difficulty == CWEasy).?(2).|(4)
                val l = byPriority(ordered(f).%(f.rules).%(placeable(f, _)))

                if (l.any) {
                    val base = n / l.num
                    val rem = n % l.num

                    l.indexed.foreach { (c, i) =>
                        val k = base + (i < rem).??(1)
                        missed += k - place(f, Cat, k, c)
                    }
                }
                else
                    missed += n

                if (f.difficulty == CWChallenging || f.difficulty == CWNightmare) {
                    highest(ordered(f).%(f.rules).%(placeable(f, _))) match {
                        case Some(c) => missed += 2 - place(f, Cat, 2, c)
                        case None => missed += 2
                    }
                }
            }

            if (f.hasTrait(Overwhelming) && missed >= 2)
                f.oscore(missed / 2)("with", Overwhelming.elem)

            then

        case MMBuildAction(f, then) =>
            val b : |[Building] =
                if (f.escalated) {
                    val counts : $[(Building, Int)] = $[Building](Sawmill, Workshop, Recruiter)./(b => (b, 6 - f.pooled(b)))
                    val m = counts.map(_._2).max
                    val top = counts.filter(_._2 == m).map(_._1)

                    if (top.has(Sawmill))
                        |(Sawmill)
                    else
                    if (top.has(Recruiter))
                        |(Recruiter)
                    else
                        top.starting
                }
                else
                    f.orderSuit./~(MechanicalMarquise.building)

            b.filter(f.pool) match {
                case Some(b) =>
                    best(clearings.%(f.rules).%(c => game.freeSlots(c) > 0).%(placeable(f, _)))(c => -f.at(c).count(Cat)) match {
                        case Some(c) =>
                            if (place(f, b, 1, c) > 0)
                                f.built = true
                        case None =>
                            f.log("could not build", b.of(f))
                    }
                case None =>
            }

            then

        case MMMovesAction(f, Nil, into, then) =>
            MMMovedIntoAction(f, into, then)

        case MMMovesAction(f, o :: l, into, then) =>
            val n = f.at(o).count(Cat) - 3

            if (n <= 0)
                MMMovesAction(f, l, into, then)
            else
            if (snared(f, o).any) {
                removeSnare(f, o)
                MMMovesAction(f, l, into, then)
            }
            else
                best(adjacent(o).%(d => canMove(f, o, d)))(d => -enemyPieces(f, d)) match {
                    case Some(d) =>
                        move(f, o, d, n.times(Cat), MMMovesAction(f, l, (into :+ d).distinct, then))
                    case None =>
                        MMMovesAction(f, l, into, then)
                }

        case MMMovedIntoAction(f, into, then) =>
            if (f.escalated)
                CWBattlesAction(f, byPriority(into), 0, then)
            else
                then

        case MMBlitzAction(f, then) if f.hasTrait(Blitz) =>
            highest(clearings.%(f.rules).%(c => enemyPieces(f, c) == 0).%(c => f.at(c).count(Cat) > 1)) match {
                case Some(o) if snared(f, o).any =>
                    removeSnare(f, o)
                    then
                case Some(o) =>
                    best(adjacent(o).%(d => canMove(f, o, d)))(d => -enemyPieces(f, d)) match {
                        case Some(d) =>
                            f.log("used", Blitz.elem)
                            move(f, o, d, (f.at(o).count(Cat) - 1).times(Cat), CWBattlesAction(f, $(d), 0, then))
                        case None =>
                            then
                    }
                case None =>
                    then
            }

        case MMBlitzAction(f, then) =>
            then

        case MMExpandAction(f) =>
            val limit = f.hasTrait(Overwhelming).?(1).|(5)
            val buildings = $(Sawmill, Workshop, Recruiter)./(b => 6 - f.pooled(b)).sum

            if (f.built.not && buildings <= 5 && f.expands < limit) {
                f.expands += 1

                f.log("expanded")

                CWDiscardOrderAction(f, CWRevealOrderAction(f, MMDaylightAction(f)))
            }
            else
                Next

        // HOSPITALS
        case BattleStartedAction(b) if b.defender.is[MechanicalMarquise] && b.defender.as[MechanicalMarquise].get.hasTrait(Hospitals) && b.defender.as[MechanicalMarquise].get.hospital.none =>
            val f = b.defender.as[MechanicalMarquise].get

            f.hospital = |(b.clearing -> f.at(b.clearing).count(Cat))

            BattleStartedAction(b)

        case BattleFinishedAction(b) if b.defender.is[MechanicalMarquise] && b.defender.as[MechanicalMarquise].get.hospital.any =>
            val f = b.defender.as[MechanicalMarquise].get
            val (c, n) = f.hospital.get

            f.hospital = None

            if (n - f.at(c).count(Cat) >= 2)
                f.keep.foreach { k =>
                    f.log("used", Hospitals.elem)
                    place(f, Cat, 2, k)
                }

            BattleFinishedAction(b)

        // EVENING
        case EveningNAction(40, f : MechanicalMarquise) =>
            val l = f.escalated.?($[Building](Sawmill, Workshop, Recruiter)).|(f.orderSuit./~(MechanicalMarquise.building).$)

            l.maxByOption(f.track).foreach { b =>
                val vp = f.track(b)

                if (vp > 0)
                    f.oscore(vp)("from the", b.of(f), "track")
            }

            CWNightmareAction(f, CWDiscardOrderAction(f, Next))

        case EveningNAction(n, f : MechanicalMarquise) if n > 0 && n < 98 =>
            Next

        case FactionCleanUpAction(f : MechanicalMarquise) =>
            CleanUpAction(f)

        case _ => UnknownContinue
    }
}
