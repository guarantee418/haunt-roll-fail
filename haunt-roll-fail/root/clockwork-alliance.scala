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

// AUTOMATED ALLIANCE (Law of Rootbotics 6): the Alliance as a bot. Shares the Alliance's warriors, sympathy and bases (an Insurgent with
// no supporters or officers); it never battles.
//
// Readings:
// - Revolt needs the base it would place on the faction board, and a clearing matching it; its building slot freed by the revolt
// - Spread Sympathy scores the space its token uncovers (0, 1, 1, 1, 1, 2, 2, 3, 3, 4 for the 1st to 10th token on the map)
// - Automated Outrage asks the human to discard a matching card (a bird card matches); a bot causes none

case object AutomatedAmbush extends BattleEffect with FactionEffect {
    val name = "Automated Ambush"
}

case object AutomatedOutrage extends FactionEffect {
    val name = "Automated Outrage"
}

case object Crackdown extends FactionEffect {
    val name = "Crackdown"
}

case object AllianceInformants extends CWTrait {
    val name = "Informants"
    val image = "trait-woodland-informants"
    val text = "Defenseless sympathy tokens benefit from Automated Ambush when attacked.".txt
}

case object AlliancePopularity extends CWTrait {
    val name = "Popularity"
    val image = "trait-woodland-popularity"
    val text = "Destroying sympathy tokens grants no victory points for your opponents.".txt
}

case object AllianceVeterans extends CWTrait {
    val name = "Veterans"
    val image = "trait-woodland-veterans"
    val text = "In battle as defender, you use the higher roll and the attacker uses the lower roll.".txt
}

case object AllianceWildfire extends CWTrait {
    val name = "Wildfire"
    val image = "trait-woodland-wildfire"
    val text = ("At the end of Evening, " ~ "Spread Sympathy".hh ~ ". Do not score points for placing this sympathy token.")
}

case object AllianceSteadfast extends CWTrait {
    val name = "Steadfast"
    val image = "trait-woodland-steadfast"
    val text = ("Skip " ~ "Public Pity".hh ~ " if Surprise Revolt will happen this turn. Ignore " ~ "Martial Law".hh ~ ".")
}

trait AutomatedAlliance extends Insurgent with Clockwork {
    def human = WA
    def difficultyCards = "woodland"
    val traitList = $[CWTrait](AllianceInformants, AlliancePopularity, AllianceVeterans, AllianceWildfire, AllianceSteadfast)

    override def abilities(options : $[Meta.O]) = $(MoveOutrage, RemoveOutrage, AutomatedOutrage, AutomatedAmbush, Crackdown, PoorManualDexterity)

    override def note : Elem = SpacedDash ~ "Clockwork".hh ~ " bot"
}

case object CWWA extends AutomatedAlliance {
    val name = "Automated Alliance"
    override def funName = NameReference(name, this) ~ " Alliance"
    val short = "CWWA"
    val style = "wa"
    val priority = "C"
}

class AutomatedAlliancePlayer(f : AutomatedAlliance)(implicit game : Game) extends InsurgentPlayer(f) with ClockworkState {
    var revolted = false

    // the points the space a new sympathy token uncovers shows
    def track = $(0, 1, 1, 1, 1, 2, 2, 3, 3, 4).lift(9 - pooled(Sympathy)).|(0)
}

case class AAPublicPityAction(f : AutomatedAlliance, then : ForcedAction) extends ForcedAction
case class AARevoltAction(f : AutomatedAlliance, surprise : Boolean, then : ForcedAction) extends ForcedAction
case class AARevoltBaseAction(f : AutomatedAlliance, c : Clearing, s : BaseSuit, then : ForcedAction) extends ForcedAction
case class AASpreadAction(f : AutomatedAlliance, n : Int, score : Boolean, then : ForcedAction) extends ForcedAction
case class AAOrganizeAction(f : AutomatedAlliance, l : $[Clearing], then : ForcedAction) extends ForcedAction
case class AARecruitAction(f : AutomatedAlliance, then : ForcedAction) extends ForcedAction
case class AAOutrageDiscardAction(self : Faction, f : AutomatedAlliance, d : DeckCard, then : ForcedAction) extends BaseAction(self, "discards a card for", "Automated Outrage".styled(f))(d.img) with ViewCard

object ClockworkAllianceExpansion extends FactionExpansion[AutomatedAlliance] {
    import Clockwork._

    def suited(s : Suit)(implicit game : Game) = clearings.%(matches(_, s))

    // the revolt's clearing and base, if any
    def revolt(f : AutomatedAlliance, surprise : Boolean)(implicit game : Game) : |[(Clearing, BaseSuit)] = {
        val bases = FoxRabbitMouse.%(s => f.pool(Base(s)))
        val allowed = surprise.?(bases).|(f.orderSuit.$.of[BaseSuit].intersect(bases))

        val l = f.all(Sympathy).%(c => allowed.exists(s => matches(c, s))).%(c => game.freeSlots(c) + enemies(f)./(_.at(c).of[Building].num).sum > 0)

        best(l)(c => -enemyPieces(f, c))./(c => c -> allowed.%(s => matches(c, s)).head)
    }

    def organizeAt(f : AutomatedAlliance)(implicit game : Game) = f.difficulty match {
        case CWEasy => 4
        case CWChallenging | CWNightmare => 2
        case _ => 3
    }

    def perform(action : Action, soft : Void)(implicit game : Game) = action match {
        case CreatePlayerAction(f : AutomatedAlliance) =>
            game.states += f -> new AutomatedAlliancePlayer(f)

            FactionInitAction(f)

        case FactionSetupAction(f : AutomatedAlliance) =>
            SetupFactionsAction

        // BIRDSONG
        case BirdsongNAction(40, f : AutomatedAlliance) =>
            f.revolted = false

            CWRevealOrderAction(f, CWCraftOrderAction(f, AARevoltAction(f, false, AAPublicPityAction(f, Next))))

        case BirdsongNAction(n, f : AutomatedAlliance) if n > 10 && n < 98 =>
            Next

        case AARevoltAction(f, surprise, then) =>
            if (f.escalated != surprise)
                then
            else
            revolt(f, surprise) match {
                case Some((c, s)) =>
                    f.revolted = true

                    f.log("started", "Revolt".styled(f), "in", c)

                    val base : ForcedAction = AARevoltBaseAction(f, c, s, then)
                    // the Vagabot's Full Removal: three items damaged
                    val next = enemies(f).of[Vagabot].%(_.at(c).any).foldLeft(base)((t, v) => VBTDamageAction(v, 3, t))

                    NukeAction(f, enemies(f).%(f.canRemove(c)), $(c), NukeType.ClearSector, next)

                case None =>
                    then
            }

        case AARevoltBaseAction(f, c, s, then) =>
            if (f.pool(Base(s)) && f.canBuild(c)) {
                f.reserve --> Base(s) --> c

                f.log("placed a", (c.suits.num > 1).?(s), "Base".styled(f), "in", c)
            }

            then

        case AAPublicPityAction(f, then) =>
            if (f.revolted)
                then
            else
            if (f.hasTrait(AllianceSteadfast) && f.escalated && revolt(f, true).any)
                then
            else
                AASpreadAction(f, (f.all(Sympathy).num <= 4).?(2).|(1), true, then)

        // DAYLIGHT
        case DaylightNAction(40, f : AutomatedAlliance) =>
            AASpreadAction(f, 1, true, AARevoltAction(f, true, Next))

        case DaylightNAction(n, f : AutomatedAlliance) if n > 0 && n < 98 =>
            Next

        case AASpreadAction(f, n, score, then) if n <= 0 =>
            then

        case AASpreadAction(f, n, score, then) =>
            val open = clearings.%(c => f.at(c).has(Sympathy).not).%(placeable(f, _))
            val sympathetic = f.all(Sympathy)
            val near = open.%(c => sympathetic.exists(s => adjacent(s).has(c))).%(c => f.orderSuit./(matches(c, _)).|(true))

            val target = best(near)(c => enemyWarriors(f, c)) || best(open)(c => enemyPieces(f, c))

            target match {
                case Some(c) if f.pool(Sympathy) && snared(f, c).none =>
                    f.reserve --> Sympathy --> c

                    f.log("spread", Sympathy.of(f), "to", c)

                    if (score) {
                        val martial = f.hasTrait(AllianceSteadfast).not && enemies(f).exists(_.at(c).of[Warrior].num >= 3)
                        val v = max(0, f.track - martial.??(1))

                        f.oscore(v)("spreading", Sympathy.of(f), martial.?(("with", "Martial Law".hh)))
                    }

                case Some(c) if f.pool(Sympathy) =>
                    removeSnare(f, c)

                case _ =>
                    if (score)
                        f.oscore(5)("unable to spread", Sympathy.of(f))
            }

            AASpreadAction(f, n - 1, score, then)

        // EVENING
        case EveningNAction(40, f : AutomatedAlliance) =>
            val l = byPriority(f.bases).%(c => f.at(c).count(Critter) >= organizeAt(f))

            AAOrganizeAction(f, l, AARecruitAction(f, CWDiscardOrderAction(f, CWNightmareAction(f, AASpreadAction(f, f.hasTrait(AllianceWildfire).??(1), false, Next)))))

        case EveningNAction(n, f : AutomatedAlliance) if n > 0 && n < 98 =>
            Next

        case AAOrganizeAction(f, Nil, then) =>
            then

        case AAOrganizeAction(f, c :: rest, then) =>
            val n = f.at(c).count(Critter)

            if (n > 0) {
                f.from(c) --> n.times(Critter) --> f.reserve

                f.log("organized", n.times(Critter.of(f)).comma, "in", c)
            }

            AASpreadAction(f, 1, true, AAOrganizeAction(f, rest, then))

        case AARecruitAction(f, then) =>
            byPriority(f.bases).foreach { c =>
                place(f, Critter, 1, c)
            }

            then

        // AUTOMATED OUTRAGE
        case RemoveSympathyAction(f : AutomatedAlliance, o, c, then) =>
            if (o.is[Clockwork].not && o != f)
                OutrageAction(f, o, c, then)
            else
                then

        case OutrageAction(f : AutomatedAlliance, o, c, then) =>
            if (o.is[Clockwork] || o == f)
                then
            else {
                o.log("caused", "Outrage".styled(f), "in", c)

                val h = o.hand.%(_.matches(c.cost))

                if (h.any) {
                    soft()

                    Ask(o).each(h)(d => AAOutrageDiscardAction(o, f, d, then)).needOk
                }
                else {
                    if (o.hand.any)
                        f.log(PeekedHandView.link(f, o, o.hand.$), o, "cards, no", c.suits, "cards")
                    else
                        o.log("had no cards")

                    f.oscore(1)("for", "Automated Outrage".styled(f))

                    NoAsk(o)(then)
                }
            }

        case AAOutrageDiscardAction(o, f, d, then) =>
            o.hand --> d --> discard.quiet

            o.log("discarded", d, "for", "Outrage".styled(f))

            then

        // CRACKDOWN
        case DestroyBaseSuitAction(f : AutomatedAlliance, s, then) =>
            val l = f.all(Sympathy).%(_.cost.matched(s))

            l.foreach { c =>
                f.from(c) --> Sympathy --> f.reserve
            }

            if (l.any)
                f.log("lost", Sympathy.of(f), "in", l./(_.elem).comma, "to", Crackdown.name.styled(f))

            then

        // AUTOMATED AMBUSH
        case BattleBonusAction(b, f, o : AutomatedAlliance, fs, os, fr, or, fh, oh, fe, oe) if o.can(AutomatedAmbush) && (o.at(b.clearing).has(Critter) || (o.hasTrait(AllianceInformants) && o.at(b.clearing).has(Sympathy))) =>
            o.used :+= AutomatedAmbush

            o.log("dealt an extra", 1.hit, "with", AutomatedAmbush.name.styled(o))

            BattleBonusAction(b, f, o, fs, os, fr, or, fh, oh, fe, oe + 1)

        case BattleAdjustRollAction(b, f, o, fs, os, fr, or) if fr > or && b.defender.as[AutomatedAlliance].exists(_.hasTrait(AllianceVeterans)) =>
            BattleAdjustRollAction(b, f, o, fs, os, or, fr)

        // POPULARITY
        case ForcedRemoveScoreAction(e, c, f : AutomatedAlliance, Sympathy, n, m, then) if f.hasTrait(AlliancePopularity) =>
            then

        case _ => UnknownContinue
    }
}
