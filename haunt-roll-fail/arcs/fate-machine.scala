package arcs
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

import hrf.tracker4._
import hrf.tracker4.implicits._
import hrf.elem._

import arcs.elem._


// The Machine, from the Blighted Reach "New Campaign" kit (a playtest prototype): Act III.
// Its Machine action cards are action cards numbered 8 (ActionCard(suit, 8, 2)), waiting in MachineStack until the
// Machine draws them; the cards it tucks into the Machine Age are in MachineMind. The Introspection card (a suit of its
// own) and the stack's Event card aren't played.
case object Machine extends Fate("Machine", "fate-ma", 3) {
    override def expansion : FateExpansion = MachineExpansion
}

case object DemonstrateMachineSupremacy extends Objective("ma01b", "Demonstrate Machine Supremacy")

case object MachineLaws extends Ability("ma02", "Machine Laws")
case object MachineAge extends Ability("ma03", "Machine Age")

case object MachineStack extends DeckCardLocation
case object MachineMind extends DeckCardLocation


case class ExpandMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class ExpandTuckAction(self : Faction, cost : Cost, d : DeckCard, then : ForcedAction) extends ForcedAction
case class ExpandPayAction(self : Faction, left : Int, resources : $[Resource], captives : $[Faction], trophies : $[Color], then : ForcedAction) extends ForcedAction
case class ExpandResourceAction(self : Faction, x : Cost, r : Resource, left : Int, resources : $[Resource], captives : $[Faction], trophies : $[Color], then : ForcedAction) extends ForcedAction
case class ExpandCaptiveAction(self : Faction, e : Faction, left : Int, resources : $[Resource], captives : $[Faction], trophies : $[Color], then : ForcedAction) extends ForcedAction
case class ExpandTrophyAction(self : Faction, e : Color, left : Int, resources : $[Resource], captives : $[Faction], trophies : $[Color], then : ForcedAction) extends ForcedAction
case class ExpandDrawAction(self : Faction, d : DeckCard, then : ForcedAction) extends ForcedAction
case class MachineResolveAction(self : Faction, p : Faction, then : ForcedAction) extends ForcedAction
case class MachineDoneAction(p : Faction, key : Int, then : ForcedAction) extends ForcedAction


object Machines {
    val cards = $[DeckCard](ActionCard(Construction, 8, 2), ActionCard(Administration, 8, 2), ActionCard(Aggression, 8, 2), ActionCard(Mobilization, 8, 2))

    def in(implicit game : Game) = game.expansions.has(Machine.expansion)

    def machine(implicit game : Game) = factions.%(_.abilities.has(MachineAge)).single

    def key(p : Faction)(implicit game : Game) = game.act * 1000000 + game.chapter * 10000 + game.round * 100 + factions.indexOf(p)

    def canSurpass(f : Faction, d : ActionCard)(implicit game : Game) = game.lead.exists { lead =>
        game.supplicants.forall(_ == f) &&
        (game.mandate || d.suit.sub.has(lead.suit)) &&
        (game.mandate || d.strength >= lead.strength || factions.first.zeroed)
    }

    // Machine Laws: must surpass when it can
    def mustSurpass(f : Faction)(implicit game : Game) = f.abilities.has(MachineLaws) && f.hand.$.of[ActionCard].exists(d => canSurpass(f, d))

    // the different items to spend: a resource of each kind, a Captive of each player, a Trophy of each color
    // the ambitions the Machine declares with the initiative get a Machine Ambition token (three at most)
    def watch(action : Action)(implicit game : Game) {
        if (in.not)
            return

        action @@ {
            case DeclareAmbitionAction(f, a, _, _, _, _) if f.abilities.has(MachineLaws) && factions.first == f && game.declared.contains(a) && game.machineMarked.has(a).not && game.machineMarked.num < 3 =>
                game.machineMarked :+= a

                f.log("placed a", "Machine Ambition".hh, "token on", a)

            case _ =>
        }
    }

    def buildAlt(f : Faction, x : Cost, then : ForcedAction)(implicit builder : ActionCollector, group : Elem, game : Game) {
        if (f.abilities.has(MachineAge))
            + ExpandMainAction(f, x, then).as("Expand the Machine Mind".styled(f), x)(group).!(f.hand.$.of[ActionCard].none, "no action cards").!(items(f, $, $, $) < MachineMind.$.num + 1, "can't pay")
    }

    def items(f : Faction, resources : $[Resource], captives : $[Faction], trophies : $[Color])(implicit game : Game) =
        f.spendable.resources.lefts./~(_.as[ResourceToken])./(_.resource).distinct.diff(resources).num +
        f.captives.$./(_.faction).of[Faction].distinct.diff(captives).num +
        f.trophies.$./(_.faction).distinct.diff(trophies).num
}


object MachineExpansion extends FateExpansion(Machine) {
    val deck = $()

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // MACHINE III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(DemonstrateMachineSupremacy)

            f.progress = 30

            f.log("objective was set to", f.progress.hlb)

            f.abilities :+= MachineLaws
            f.abilities :+= MachineAge

            f.log("gained", MachineLaws, "and", MachineAge)

            Then(then)

        // EXPAND THE MACHINE MIND (Build)
        case ExpandMainAction(f, x, then) =>
            Ask(f).group("Expand the Machine Mind".hh, x)
                .each(f.hand.$.of[ActionCard]./~(d => (Machines.items(f, $, $, $) >= MachineMind.$.num + 1).?(d)))(d => ExpandTuckAction(f, x, d, then).as("Tuck", d))
                .cancel

        case ExpandTuckAction(f, x, d, then) =>
            f.pay(x)

            f.hand --> d --> MachineMind

            f.log("tucked", d, "into the", MachineAge, x)

            ExpandPayAction(f, MachineMind.$.num, $, $, $, then)

        case ExpandPayAction(f, left, resources, captives, trophies, then) =>
            if (left <= 0) {
                if (f.objective.has(DemonstrateMachineSupremacy))
                    f.advance(3, $("expanding the Machine Mind"))

                if (MachineStack.$.any)
                    Ask(f).group("Draw a", "Machine".hh, "action card")
                        .each(MachineStack.$)(d => ExpandDrawAction(f, d, then).as(d))
                else
                    Then(AdjustResourcesAction(then))
            }
            else
                Ask(f).group("Expand the Machine Mind".hh, "spend", left.hlb, "more")
                    .each(f.spendable.resources.%<(t => t.as[ResourceToken].exists(t => resources.has(t.resource).not))) { case (t, k) =>
                        ExpandResourceAction(f, PayResource(t, k), t.as[ResourceToken].get.resource, left, resources, captives, trophies, then).as(t -> k)
                    }
                    .each(f.captives.$./(_.faction).of[Faction].distinct.diff(captives))(e => ExpandCaptiveAction(f, e, left, resources, captives, trophies, then).as("Captive".styled(e)))
                    .each(f.trophies.$./(_.faction).distinct.diff(trophies))(e => ExpandTrophyAction(f, e, left, resources, captives, trophies, then).as("Trophy".styled(e)))
                    .bailout(AdjustResourcesAction(then).as("Can't pay"))

        case ExpandResourceAction(f, x, r, left, resources, captives, trophies, then) =>
            f.pay(x)

            f.log("spent", x)

            ExpandPayAction(f, left - 1, resources :+ r, captives, trophies, then)

        case ExpandCaptiveAction(f, e, left, resources, captives, trophies, then) =>
            f.captives.$.%(_.faction == e).first --> e.reserve

            f.log("returned a", "Captive".styled(e))

            ExpandPayAction(f, left - 1, resources, captives :+ e, trophies, then)

        case ExpandTrophyAction(f, e, left, resources, captives, trophies, then) =>
            val u = f.trophies.$.%(_.faction == e).first

            e match {
                case e : Faction => u --> e.reserve
                case _ => u --> Reserve(e)
            }

            f.log("returned a", "Trophy".styled(e))

            ExpandPayAction(f, left - 1, resources, captives, trophies :+ e, then)

        case ExpandDrawAction(f, d, then) =>
            (MachineStack : DeckCardLocation) --> d --> f.hand

            f.log("drew a", "Machine".hh, "action card")

            AdjustResourcesAction(then)

        // a Rival plays a Machine action card: the Machine resolves a matching action first
        case MainTurnAction(p, s, 0, n) if Machines.machine.exists(m => m != p && p.played.$.exists(Machines.cards.has)) && game.machineTurns.has(Machines.key(p)).not =>
            val m = Machines.machine.get
            val d = p.played.$.%(Machines.cards.has).first
            val then = MachineDoneAction(p, Machines.key(p), MainTurnAction(p, s, 0, n))

            implicit val ask = builder
            implicit val group : Elem = m.elem ~ " resolves " ~ d.elem

            d.suit @@ {
                case Construction =>
                    game.build(m, NoCost, then)
                    game.repair(m, NoCost, then)
                case Administration =>
                    game.tax(m, NoCost, then)
                    game.repair(m, NoCost, then)
                    game.influence(m, NoCost, then)
                case Aggression =>
                    game.battle(m, NoCost, then)
                    game.move(m, NoCost, then)
                    game.secure(m, NoCost, then)
                case Mobilization =>
                    game.move(m, NoCost, then)
                    game.influence(m, NoCost, then)
                case _ =>
            }

            ask(m).skip(then)

        case MachineDoneAction(p, key, then) =>
            game.machineTurns :+= key

            then

        // Machine Laws: must declare with the initiative, marking the ambition
        case DeclareAmbitionMainAction(f, None, ambitions, marker, zero, faithful, extra, then) if extra.any && f.abilities.has(MachineLaws) && factions.first == f && Heralds.unblocked(f, ambitions).any =>
            DeclareAmbitionMainAction(f, |(MachineLaws), ambitions, marker, zero, faithful, $, then)

        // the objective, as ambitions are scored
        case CleanUpChapterAction(then) if game.machineCleaned != game.act * 100 + game.chapter =>
            game.machineCleaned = game.act * 100 + game.chapter

            Machines.machine.foreach { m =>
                game.machineMarked.distinct.foreach { a =>
                    val p = game.declared.get(a).|($)./(_.high).sum

                    game.winners.get(a).foreach { w =>
                        if (m.objective.has(DemonstrateMachineSupremacy) && p > 0) {
                            if (w == m)
                                m.advance(p, $("winning", a))
                            else {
                                m.progress += p

                                m.log("lost", p.hlb, "progress as", w, "won", a)
                            }
                        }
                    }
                }
            }

            game.machineMarked = $

            Then(CleanUpChapterAction(then))

        // ...
        case _ => UnknownContinue
    }
}
