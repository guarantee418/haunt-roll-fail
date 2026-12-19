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

// COGWHEEL CORVIDS (Law of Rootbotics 11): the Corvid Conspiracy as a bot. It recruits two warriors in each of two ordered clearings,
// flips every face-down plot each Birdsong, battles where it has two warriors, moves crowds out of face-up plots and plots a random
// face-down plot where it has the most warriors. The Corvid Bot Interactions (11.8) are here too: a bomb, the human Corvids' too,
// removes only two pieces of each bot, warriors first (the Vagabot damages two items).
//
// Readings:
// - Extortion: each other player with pieces there discards a card of its choice; the Riverfolk Robots discard the leftmost Market card,
//   other bots none
// - Vendetta: every flipped plot also removes the enemy pieces there as a bomb does, before its own effect; only a Bomb is swapped
// - Gamble: the human with the most pieces there (priority on a tie) guesses; a right guess flips and scores the plot with no effect, then
//   removes it, scoring the human a point; a wrong one scores the Corvids a point and the plot flips as usual
// - Backup Plans: also for a plot exposed by a human
// - the Plot Thickens of the Recruit, when the supply runs out, is done once; a warrior that can't be placed is lost

case object CorvidsGamble extends CWTrait {
    val name = "Gamble"
    val image = "trait-corvids-gamble"
    val text = "Whenever a plot would be flipped, the human with the most faction pieces in the clearing must first guess the plot type. If they're correct the plot flips and scores but does not resolve its When Flipped effect. Then they remove the plot (scoring a point). If they're incorrect, you score 1VP.".txt
}

case object CorvidsBackupPlans extends CWTrait {
    val name = "Backup Plans"
    val image = "trait-corvids-backup-plans"
    val text = "Whenever a plot token is removed, place a warrior in the clearing from which the plot was removed.".txt
}

case object CorvidsMastermind extends CWTrait {
    val name = "Mastermind"
    val image = "trait-corvids-mastermind"
    val text = "You now Plot twice per turn.".txt
}

case object CorvidsVendetta extends CWTrait {
    val name = "Vendetta"
    val image = "trait-corvids-vendetta"
    val text = "Whenever any plot token is flipped, it has the When Flipped effect of a Bomb plot.".txt
}

trait CogwheelCorvids extends Mischief with Clockwork {
    def human = CC
    def difficultyCards = "corvids"
    val traitList = $[CWTrait](CorvidsGamble, CorvidsBackupPlans, CorvidsMastermind, CorvidsVendetta)

    override def abilities(options : $[Meta.O]) : $[Effect] = $(Nimble, EmbeddedAgents, PoorManualDexterity, HatesSurprises)

    override def note : Elem = SpacedDash ~ "Clockwork".hh ~ " bot"
}

case object CWCC extends CogwheelCorvids {
    val name = "Cogwheel Corvids"
    val short = "CWCC"
    val style = "cc"
    val priority = "I"
}

class CogwheelCorvidsPlayer(f : CogwheelCorvids)(implicit game : Game) extends MischiefPlayer(f) with ClockworkState {
    // the Plot Thickens of this turn's Recruit was done
    var thickened = false

    def available : $[RealPlot] = Plot.guessable./~(p => (pooled(p) - secret.values.$.count(p)).times(p))

    def faceUp = plots.diff(hidden)
}

case class CCRecruitAction(f : CogwheelCorvids, l : $[Clearing], then : ForcedAction) extends ForcedAction
case class CCRecruitPlaceAction(f : CogwheelCorvids, c : Clearing, n : Int, then : ForcedAction) extends ForcedAction
case class CCFlipsAction(f : CogwheelCorvids, l : $[Clearing], then : ForcedAction) extends ForcedAction
case class CCFlipAction(f : CogwheelCorvids, c : Clearing, then : ForcedAction) extends ForcedAction
case class CCFlipEffectAction(f : CogwheelCorvids, c : Clearing, p : RealPlot, then : ForcedAction) extends ForcedAction
case class CCSwapCheckAction(f : CogwheelCorvids, c : Clearing, then : ForcedAction) extends ForcedAction
case class CCSwapBombAction(f : CogwheelCorvids, c : Clearing, random : RealPlot, then : ForcedAction) extends RandomAction[RealPlot]
case class CCExtortionAction(f : Mischief, c : Clearing, l : $[Faction], then : ForcedAction) extends ForcedAction
case class CCExtortDiscardAction(self : Faction, f : Mischief, d : DeckCard, then : ForcedAction) extends BaseAction("Discard a card to", Extortion.of(f))(d.img) with ViewCard
case class CCGambleAction(self : Faction, f : CogwheelCorvids, c : Clearing, p : RealPlot, then : ForcedAction) extends BaseAction("Guess the", HiddenPlot.of(f), "in", c)(p.of(f), p.img(f))
case class CCBattlesAction(f : CogwheelCorvids, l : $[Clearing], then : ForcedAction) extends ForcedAction
case class CCMovesAction(f : CogwheelCorvids, l : $[Clearing], then : ForcedAction) extends ForcedAction
case class CCPlotAction(f : CogwheelCorvids, n : Int, then : ForcedAction) extends ForcedAction
case class CCThickenAction(f : CogwheelCorvids, then : ForcedAction) extends ForcedAction
case class CCPlacePlotAction(f : CogwheelCorvids, c : Clearing, random : RealPlot, then : ForcedAction) extends RandomAction[RealPlot]
case class CCBackupAction(f : CogwheelCorvids, c : Clearing, then : ForcedAction) extends ForcedAction
case class CCBombAction(f : Mischief, c : Clearing, then : ForcedAction) extends ForcedAction
case class CCBotBombAction(f : Mischief, c : Clearing, l : $[Faction], then : ForcedAction) extends ForcedAction

object ClockworkCorvidsExpansion extends FactionExpansion[CogwheelCorvids] {
    import Clockwork._

    // the Corvids' enemies: the bots' coop rules for a bot, the human's own enemies otherwise
    def victims(f : Mischief)(implicit game : Game) : $[Faction] = f.is[Clockwork].?(enemies(f)).|(f.enemies)

    def plotted(c : Clearing)(implicit game : Game) = factions.of[Mischief].exists(_.plots.has(c))

    def perform(action : Action, soft : Void)(implicit game : Game) = action match {
        // CORVID BOT INTERACTIONS: the bomb of any Corvids, against bots
        case FlipAction(f, Bomb, c) if f.is[CogwheelCorvids].not && victims(f).of[Clockwork].exists(_.at(c).any) =>
            game.highlights :+= PlaceHighlight($(c))

            f.from(c) --> HiddenPlot --> f.reserve
            f.reserve --> Bomb --> c
            f.secret -= c

            f.nscore(f.plots.diff(f.hidden).num)("flipping", Bomb.of(f))(f, "bombed", c, ForVP)

            CCBombAction(f, c, ClearBombAction(f, c))

        case CCBombAction(f, c, then) =>
            val l = victims(f).%(f.canRemove(c))
            val (bots, others) = l.partition(_.is[Clockwork])

            NukeAction(f, others, $(c), NukeType.ClearSector, CCBotBombAction(f, c, bots.%(_.at(c).any), then))

        case CCBotBombAction(f, c, Nil, then) =>
            then

        case CCBotBombAction(f, c, (e : Vagabot) :: rest, then) =>
            VBTDamageAction(e, 2, CCBotBombAction(f, c, rest, then))

        case CCBotBombAction(f, c, e :: rest, then) =>
            val next = CCBotBombAction(f, c, rest, then)
            val l = (e.at(c).of[Warrior] ++ e.at(c).notOf[Warrior]).notOf[Tenacious].take(2)

            l.foreach(p => f.log("bombed", p.of(e), "in", c))

            l.reverse.foldLeft[ForcedAction](ForcedRemoveFinishedAction(f, next))((t, p) => TryForcedRemoveAction(f, c, e, p, p.is[Scoring].??(1), NoMessage, t, t))

        // SETUP
        case CreatePlayerAction(f : CogwheelCorvids) =>
            game.states += f -> new CogwheelCorvidsPlayer(f)

            FactionInitAction(f)

        case FactionSetupAction(f : CogwheelCorvids) =>
            FoxRabbitMouse.foreach { s =>
                lowest(clearings.%(matches(_, s)).%(f.canPlace)).foreach { c =>
                    f.reserve --> Raven --> c

                    f.log("placed", Raven.of(f), "in", c)
                }
            }

            SetupFactionsAction

        // PLOTS REMOVED: Backup Plans
        case ForcedRemoveTargetEffectAction(e, c, f : CogwheelCorvids, p : Plot, then) if f.hasTrait(CorvidsBackupPlans) =>
            val q = CCBackupAction(f, c, then)

            p match {
                case Raid => MischiefRaidMainAction(f, c, q)
                case HiddenPlot if f.secret.get(c).has(Raid) => PlotRemovedAction(f, c, MischiefRaidMainAction(f, c, q))
                case HiddenPlot => PlotRemovedAction(f, c, q)
                case _ => q
            }

        case ExposeAction(e, f : CogwheelCorvids, c, p, then) if f.hasTrait(CorvidsBackupPlans) && f.secret.get(c).has(p) && then.is[CCBackupAction].not =>
            ExposeAction(e, f, c, p, CCBackupAction(f, c, then))

        case CCBackupAction(f, c, then) =>
            if (f.plots.has(c).not && f.pool(Raven) && f.canPlace(c)) {
                f.reserve --> Raven --> c

                f.log("placed", Raven.of(f), "in", c, "with", CorvidsBackupPlans.elem)
            }

            then

        // the Raid: where there are too few warriors, the highest priority clearings
        case MischiefRaidMainAction(f : CogwheelCorvids, c, then) =>
            if (f.limbo(c).has(HiddenPlot)) {
                f.limbo(c) --> HiddenPlot --> f.reserve
                f.reserve --> Raid --> f.limbo(c)
            }

            f.limbo(c) --> Raid --> c

            val l = f.connectedFor(c).%(f.canPlace)

            while (f.pooled(Raven) < l.num && f.limbo(c).$.pieces.has(Raven))
                f.limbo(c) --> Raven --> game.recycle

            Force(MischiefRaidAction(f, c, byPriority(l.of[Clearing]).take(f.pooled(Raven)), then))

        // BIRDSONG
        case BirdsongNAction(40, f : CogwheelCorvids) =>
            f.thickened = false

            CWRevealOrderAction(f, CWCraftOrderAction(f, CCRecruitAction(f, $, CCFlipsAction(f, byPriority(f.hidden), Next))))

        case CCRecruitAction(f, done, then) if done.num >= 2 =>
            then

        case CCRecruitAction(f, done, then) =>
            val n = f.difficulty match {
                case CWEasy => 1
                case CWChallenging | CWNightmare => 3
                case _ => 2
            }

            best(ordered(f).diff(done).%(placeable(f, _)))(c => plotted(c).?(1).|(0), c => -f.at(c).count(Raven)) match {
                case Some(c) =>
                    if (snared(f, c).any) {
                        removeSnare(f, c)

                        CCRecruitAction(f, done :+ c, then)
                    }
                    else {
                        val k = place(f, Raven, n, c)

                        if (k < n && f.thickened.not) {
                            f.thickened = true

                            CCThickenAction(f, CCRecruitPlaceAction(f, c, n - k, CCRecruitAction(f, done :+ c, then)))
                        }
                        else
                            CCRecruitAction(f, done :+ c, then)
                    }

                case None =>
                    then
            }

        case CCRecruitPlaceAction(f, c, n, then) =>
            place(f, Raven, n, c)

            then

        case CCFlipsAction(f, Nil, then) =>
            then

        case CCFlipsAction(f, c :: rest, then) =>
            if (f.hidden.has(c))
                CCFlipAction(f, c, CCFlipsAction(f, rest, then))
            else
                CCFlipsAction(f, rest, then)

        case CCFlipAction(f, c, then) =>
            val p = f.secret(c)

            val humans = factions.%(_.is[Clockwork].not).but(f).%(_.at(c).any)

            if (f.hasTrait(CorvidsGamble) && humans.any) {
                val e = bestFaction(humans)(e => -e.at(c).num).get

                Ask(e).each(Plot.guessable)(q => CCGambleAction(e, f, c, q, then)).needOk
            }
            else
                CCFlipEffectAction(f, c, p, then)

        case CCGambleAction(e, f, c, q, then) =>
            val p = f.secret(c)

            if (p == q) {
                e.log("guessed", p.of(f), "in", c)

                f.from(c) --> HiddenPlot --> f.reserve
                f.reserve --> p --> c
                f.secret -= c

                f.nscore(f.faceUp.num)("flipping", p.of(f))(f, "flipped", p.of(f), "in", c, ForVP)

                f.from(c) --> p --> f.reserve

                e.oscore(1)("removing", p.of(f), "in", c)

                if (f.hasTrait(CorvidsBackupPlans))
                    CCBackupAction(f, c, then)
                else
                    then
            }
            else {
                e.log("guessed", q.of(f), "in", c, "wrong")

                f.oscore(1)("with", CorvidsGamble.elem)

                CCFlipEffectAction(f, c, p, then)
            }

        case CCFlipEffectAction(f, c, p, then) =>
            game.highlights :+= PlaceHighlight($(c))

            f.from(c) --> HiddenPlot --> f.reserve
            f.reserve --> p --> c
            f.secret -= c

            f.nscore(f.faceUp.num)("flipping", p.of(f))(f, "flipped", p.of(f), "in", c, ForVP)

            val effect : ForcedAction = p match {
                case Bomb => CCBombAction(f, c, CCSwapCheckAction(f, c, then))
                case Extortion => CCExtortionAction(f, c, factions.but(f).%(_.at(c).any), then)
                case _ => then
            }

            if (f.hasTrait(CorvidsVendetta) && p != Bomb)
                CCBombAction(f, c, effect)
            else
                effect

        case CCSwapCheckAction(f, c, then) =>
            if (f.available.any && f.at(c).has(Bomb))
                Random[RealPlot](f.available, CCSwapBombAction(f, c, _, then))
            else
                then

        case CCSwapBombAction(f, c, p, then) =>
            if (f.at(c).has(Bomb)) {
                f.from(c) --> Bomb --> f.reserve
                f.reserve --> p --> c

                f.log("swapped", Bomb.of(f), "in", c, "for", p.of(f))
            }

            then

        case CCExtortionAction(f, c, Nil, then) =>
            then

        case CCExtortionAction(f, c, (e : RiverfolkRobots) :: rest, then) =>
            e.hand.$.starting.foreach { d =>
                e.hand --> d --> discard.quiet

                e.log("discarded", d, "from its", "Market".styled(e))
            }

            CCExtortionAction(f, c, rest, then)

        case CCExtortionAction(f, c, e :: rest, then) =>
            if (e.is[Clockwork] || e.hand.none)
                CCExtortionAction(f, c, rest, then)
            else
                Ask(e).each(e.hand)(d => CCExtortDiscardAction(e, f, d, CCExtortionAction(f, c, rest, then))).needOk

        case CCExtortDiscardAction(e, f, d, then) =>
            e.hand --> d --> discard(e)

            e.log("discarded", d, "to", Extortion.of(f))

            then

        case BirdsongNAction(n, f : CogwheelCorvids) if n > 10 && n < 98 =>
            Next

        // DAYLIGHT
        case DaylightNAction(40, f : CogwheelCorvids) =>
            val plot = CCPlotAction(f, f.hasTrait(CorvidsMastermind).?(2).|(1), CCThickenAction(f, Next))

            CCBattlesAction(f, byPriority(ordered(f).%(c => f.at(c).count(Raven) >= 2)), CCMovesAction(f, byPriority(ordered(f).%(c => f.at(c).of[RealPlot].any)), plot))

        case DaylightNAction(n, f : CogwheelCorvids) if n > 0 && n < 98 =>
            Next

        case CCBattlesAction(f, Nil, then) =>
            then

        case CCBattlesAction(f, c :: rest, then) =>
            defender(f, c, e => -(e.at(c).of[Building].num + e.at(c).of[Token].num)) match {
                case Some(e) if f.at(c).count(Raven) >= 2 =>
                    BattleStartAction(f, f, f, NoMessage, c, e, None, CCBattlesAction(f, rest, then))

                case _ =>
                    CCBattlesAction(f, rest, then)
            }

        case CCMovesAction(f, Nil, then) =>
            then

        case CCMovesAction(f, c :: rest, then) =>
            val k = f.at(c).count(Raven) - 2
            val next = CCMovesAction(f, rest, then)

            if (k <= 0)
                next
            else
            if (snared(f, c).any) {
                removeSnare(f, c)

                next
            }
            else {
                val adj = adjacent(c)
                val free = adj.%(plotted(_).not)

                best(free)(d => -f.at(d).count(Raven)).orElse(lowest(adj)) match {
                    case Some(d) => move(f, c, d, k.times(Raven), next)
                    case None => next
                }
            }

        case CCPlotAction(f, n, then) if n <= 0 =>
            then

        case CCPlotAction(f, n, then) =>
            best(ordered(f).%(c => plotted(c).not && f.at(c).has(Raven)).%(f.canPlace))(c => -f.at(c).count(Raven)) match {
                case Some(c) if f.available.any =>
                    f.from(c) --> Raven --> game.removed

                    f.log("removed", Raven.of(f), "in", c, "to plot")

                    Random[RealPlot](f.available, CCPlacePlotAction(f, c, _, CCPlotAction(f, n - 1, then)))

                case _ =>
                    then
            }

        case CCThickenAction(f, then) =>
            best(clearings.%(c => plotted(c).not && f.at(c).count(Raven) >= 3).%(f.canPlace))(c => -f.at(c).count(Raven)) match {
                case Some(c) if f.available.any =>
                    f.from(c) --> Raven --> game.removed

                    f.log("removed", Raven.of(f), "in", c, "as", "The Plot Thickens".styled(f))

                    Random[RealPlot](f.available, CCPlacePlotAction(f, c, _, then))

                case _ =>
                    then
            }

        case CCPlacePlotAction(f, c, p, then) =>
            f.reserve --> HiddenPlot --> c
            f.secret += (c -> p)

            f.log("placed a", HiddenPlot.of(f), "in", c)

            then

        // EVENING
        case EveningNAction(40, f : CogwheelCorvids) =>
            val n = f.all(Extortion).num

            if (n > 0)
                f.oscore(n)("for", Extortion.of(f))

            CWNightmareAction(f, CWDiscardOrderAction(f, Next))

        case EveningNAction(n, f : CogwheelCorvids) if n > 0 && n < 98 =>
            Next

        case _ => UnknownContinue
    }
}
