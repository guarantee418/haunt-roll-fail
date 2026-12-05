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


case object Admiral extends Fate("Admiral", "fate07", 1) {
    override val expansion = AdmiralExpansion
}


case object ProveYourself extends Objective("f07-01b", "Prove Yourself")

case object UseImperialFoundries extends Edict("f07-03", "Use Imperial Foundries", "55")
case object RequisitionShips extends Edict("f07-03", "Requisition Ships", "55")
case object ImperialOfficers extends GuildEffect("Imperial Officers", Weapon, 999)
case object HonorGuard extends GuildEffect("Honor Guard", Weapon, 999)
case object RogueAdmirals extends GuildEffect("Rogue Admirals", Weapon, 2)
// the new kit's Rogue Admirals: a crisis to bury a guild card held
case object RogueAdmiralsCrisis extends Effect with FateCrisis with Elementary {
    def elem = "Rogue Admirals".styled(Weapon)
}
case class RogueAdmiralsBuryAction(self : Faction, c : GuildCard, then : ForcedAction) extends ForcedAction
case object ImperialDefectors extends VoxEffect("Imperial Defectors")


case class UseImperialFoundriesMainAction(self : Faction, l : $[System], then : ForcedAction) extends ForcedAction with Soft
case class UseImperialFoundriesAction(self : Faction, u : Figure, s : System, l : $[System], then : ForcedAction) extends ForcedAction

case class RequisitionShipsMainAction(self : Faction, l : $[Faction], then : ForcedAction) extends ForcedAction with Soft
case class RequisitionShipAction(self : Faction, e : Faction, u : Figure, s : System, l : $[Faction], then : ForcedAction) extends ForcedAction

case class ImperialDefectorsMainAction(cluster : Int, then : ForcedAction) extends ForcedAction with Soft
case class ImperialDefectorsAction(self : Faction, e : Faction, l : $[Figure], then : ForcedAction) extends ForcedAction

case class BuryOrDiscardVoxCardAction(self : Faction, v : VoxCard, then : ForcedAction) extends ForcedAction with Soft

case class ImperialShipsInSystemMainAction(self : Faction, l : $[System], then : ForcedAction) extends ForcedAction with Soft
case class ImperialShipsInSystemsAction(self : Faction, l : $[System], then : ForcedAction) extends ForcedAction


case object ExpandTheNavysHoldings extends Objective("f07-12b", "Expand the Navy's Holdings")
case object CommandChaos extends VoxEffect("Command Chaos")
case object MassUprising extends VoxEffect("Mass Uprising")

case object KeepTheMonopolyOnForce extends Objective("f07-19b", "Keep the Monopoly on Force")
case object MartialLaw extends Law("f07-20", "Martial Law")

case class CommandChaosRegentAction(self : Faction, then : ForcedAction) extends ForcedAction
case class ShuffleCourtCardAction(c : CourtCard, then : ForcedAction) extends ForcedAction
case class MassUprisingAction(self : Faction, cluster : Int, then : ForcedAction) extends ForcedAction


object Navy {
    // the updated Admiral I objective: an Imperial ship placed
    def placed(n : Int)(implicit game : Game) {
        if (game.updated && n > 0)
            factions.%(_.objective.has(ProveYourself)).foreach { f =>
                f.advance(n, $("for imperial ships"))
            }
    }

    def winning(f : Faction)(implicit game : Game) = game.declared.keys.exists(a => game.declared(a).any && f.ambitionValue(a) > f.rivals./(_.ambitionValue(a)).max)

    // Martial Law (Admiral III): Regents other than the Admiral command the Imperial Fleet only with Imperial Officers or Rogue Admirals
    def commands(f : Faction)(implicit game : Game) = game.laws.has(MartialLaw).not || f.fates.has(Admiral) || f.hasGuild(ImperialOfficers) || f.hasGuild(RogueAdmirals)

    // the Admiral II objective: Outlaw trophies and Regent captives while a Regent
    def trophy(f : Faction, u : Figure)(implicit game : Game) {
        if (f.objective.has(ExpandTheNavysHoldings) && f.regent && u.faction.as[Faction].?(_.regent.not))
            f.advance(2, $("taking an", "Outlaw".hh, "trophy"))
    }

    def captive(f : Faction, u : Figure)(implicit game : Game) {
        if (f.objective.has(ExpandTheNavysHoldings) && f.regent && u.piece == Agent && u.faction.as[Faction].?(_.regent))
            f.advance(2, $("capturing a", "Regent".hh, "agent"))
    }
}


object AdmiralExpansion extends FateExpansion(Admiral) {
    val deck = $(
        GuildCard("f07-02", ImperialOfficers),
        GuildCard("f07-05", HonorGuard),
        GuildCard("f07-06", RogueAdmirals),
        GuildCard("f07-07", RogueAdmirals),
        GuildCard("f07-08", CourtEnforcers),
        GuildCard("f07-09", CourtEnforcers),
        VoxCard("f07-10", ImperialDefectors),
        VoxCard("f07-11", ImperialDefectors),
        VoxCard("f07-13", CommandChaos),
        VoxCard("f07-15", ImperialDefectors),
        VoxCard("f07-16", ImperialDefectors),
        VoxCard("f07-17", MassUprising),
        VoxCard("f07-18", MassUprising),
    )

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // ADMIRAL I
        case FateInitAction(f, `fate`, 1, then) =>
            f.objective = |(ProveYourself)

            f.progress = game.updated.?(20).|(13)

            f.log("objective was set to", f.progress.hlb)

            if (game.updated) {
                f.senior = true

                f.log("became a", SeniorRegent)
            }

            if (factions.%(_.fates.has(Steward)).none) {
                f.primus = true
                f.recalculateSlots()

                f.log("became", "the First Regent".styled(Empire))
            }

            game.edicts :+= game.updated.?(RequisitionShips).|(UseImperialFoundries)

            f.log("added", game.edicts.last, "edict")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(ImperialOfficers)) --> f.loyal

            f.log("took", f.loyal.last)

            Then(then)

        case ResolveEdictAction(priority, then) if priority == UseImperialFoundries.priority && game.edicts.has(RequisitionShips).not =>
            val next = ResolveNextEdictAction(priority, then)

            val officer = factions.%(_.hasGuild(ImperialOfficers)).single

            if (officer.any) {
                val f = officer.get
                val l = systems./~(s => f.at(s).starports./(_ => s)) ++ f.flagship./~(s => Flagship.scheme(f).%(_.$.starports.any).num.times(s.system))

                f.log("could", UseImperialFoundries)

                UseImperialFoundriesMainAction(f, l, next)
            }
            else
                next

        // the new kit's Requisition Ships, in place of Use Imperial Foundries
        case ResolveEdictAction(priority, then) if priority == RequisitionShips.priority && game.edicts.has(RequisitionShips) =>
            val next = ResolveNextEdictAction(priority, then)

            factions.%(_.hasGuild(ImperialOfficers)).single match {
                case Some(f) if Navy.winning(f) =>
                    f.log("could", RequisitionShips)

                    RequisitionShipsMainAction(f, factions.%(_.regent), next)

                case _ => next
            }

        case RequisitionShipsMainAction(f, l, then) =>
            Ask(f).group(RequisitionShips)
                .some(l) { e =>
                    systems.%(s => e.at(s).starports.any).distinct./~ { s =>
                        e.at(s).ships.take(1)./(u => RequisitionShipAction(f, e, u, s, l.but(e), then).as(u, game.showFigure(u))(s).!(Empire.reserve.$.ships.none))
                    }
                }
                .done(then)
                .needOk

        case RequisitionShipAction(f, e, u, s, l, then) =>
            val damaged = e.damaged.has(u)

            val n = Empire.reserve.$.ships.first

            n --> s

            u --> e.reserve

            if (damaged) {
                n.faction.damaged :+= n
                e.damaged :-= u
            }

            f.log("replaced", u, "with", n, "in", s, "with", RequisitionShips)

            Navy.placed(1)

            RequisitionShipsMainAction(f, l, then)

        case FateCrisisAction(f, RogueAdmiralsCrisis, cluster, symbol, then) =>
            val l = f.loyal.$.of[GuildCard]

            if (l.any)
                Ask(f).group(RogueAdmiralsCrisis, "bury a", "Guild".hh, "card")
                    .each(l)(c => RogueAdmiralsBuryAction(f, c, then).as(c))
            else
                Then(then)

        case RogueAdmiralsBuryAction(f, c, then) =>
            f.loyal --> c --> game.court

            f.recalculateSlots()

            f.log("buried", c, "with", RogueAdmiralsCrisis)

            then

        case UseImperialFoundriesMainAction(f, ss, then) =>
            Ask(f).group(UseImperialFoundries)
                .some(ss.distinct) { s =>
                    val l = f.at(s).ships
                    l./(u => UseImperialFoundriesAction(f, u, s, ss :- s, then).as(u, game.showFigure(u))(s).!(Empire.reserve.$.ships.none))
                }
                .done(then)
                .needOk

        case UseImperialFoundriesAction(f, u, s, ss, then) =>
            val damaged = u.faction.damaged.has(u)

            val n = Empire.reserve.$.ships.first

            n --> s

            u --> u.faction.reserve

            if (damaged)
                n.faction.damaged :+= n

            f.log("replaced", u, "with", n, "in", s)

            if (damaged)
                u.faction.damaged :-= u

            factions.%(_.objective.has(ProveYourself)).foreach { f =>
                if (game.declared.keys.exists(a => game.declared(a).any && f.ambitionValue(a) > factions.but(f)./(_.ambitionValue(a)).max))
                    f.advance(1, $("for imperial ship placed"))
            }

            UseImperialFoundriesMainAction(f, ss, then)

        case FateFailAction(f, `fate`, 1, then) =>
            game.edicts.%(e => e == UseImperialFoundries || e == RequisitionShips).foreach { e =>
                game.edicts :-= e

                f.log("removed", e, "edict")
            }

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(CourtEnforcers)) --> game.court

            f.log("added", game.court.last, "to the court deck")
            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(ImperialDefectors)) --> game.court

            f.log("added", game.court.last, "to the court deck")
            f.log("added", game.court.last, "to the court deck")

            Then(then)

        case FateDoneAction(f, `fate`, 1, then) =>
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(HonorGuard)) --> f.loyal

            f.log("took", f.loyal.last)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(RogueAdmirals)) --> game.court

            f.log("added", game.court.last, "to the court deck")
            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(CourtEnforcers)) --> game.court

            f.log("added", game.court.last, "to the court deck")
            f.log("added", game.court.last, "to the court deck")

            Then(then)

        // ADMIRAL I LEGACY
        case GainCourtCardAction(f, c @ GuildCard(_, RogueAdmirals), _, _, then) if f.regent.not =>
            (c : CourtCard) --> game.court

            f.log("buried", c, "as", "Outlaw".hh)

            then

        case ImperialShipsInSystemMainAction(f, l, then) =>
            Ask(f).group("Place", 3.hi(Empire.pooled(Ship)).hlb, Ship.sof(f), "in")
                .each(l)(s => ImperialShipsInSystemsAction(f, $(s, s, s), then).as(s))
                .needOk
                .cancel

        case ImperialShipsInSystemsAction(f, ss, then) =>
            ss.distinct.foreach { s =>
                val l = Empire.reserve.$.ships.take(ss.count(s))

                l --> s

                f.log("placed", l.comma, "in", s)
            }

            then


        // ADMIRAL II
        case FateInitAction(f, `fate`, 2, then) =>
            f.objective = |(ExpandTheNavysHoldings)

            f.progress = 30

            f.log("objective was set to", f.progress.hlb)

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(CommandChaos)) --> game.court

            f.log("shuffled", game.court.last, "into the court deck")

            ShuffleCourtDeckAction(then)

        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, CommandChaos), then) =>
            log("Crisis", v)

            factions./~(e => e.loyal.of[GuildCard].%(_.effect == ImperialOfficers)./(c => (e, c))).foreach { case (e, c) =>
                e.loyal --> c --> Market(lane)

                e.recalculateSlots()

                log(c, "was attached to", v)
            }

            CourtDiscard.%(_.as[GuildCard]./(_.effect).has(RogueAdmirals)).foreach { c =>
                c --> game.court

                log(c, "was shuffled into the court deck")
            }

            ShuffleCourtDeckAction(CourtCrisesContinueAction(cluster, symbol, lane, skip + 1, then))

        case GainCourtCardAction(f, v @ VoxCard(_, CommandChaos), lane, main, then) =>
            val next = ShuffleCourtCardAction(v, then)

            MayInfluenceAction(f, |(CommandChaos), f.regent.?(next).|(CommandChaosRegentAction(f, next)))

        case CommandChaosRegentAction(f, then) =>
            Ask(f).group(CommandChaos)
                .add(BecomeRegentAction(f, then).as("Become a", "Regent".styled(Empire)))
                .skip(then)

        case ShuffleCourtCardAction(c, then) =>
            c --> game.court

            log(c, "was shuffled into the court deck")

            ShuffleCourtDeckAction(then)

        // MASS UPRISING
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, MassUprising), then) =>
            val next : ForcedAction = BuryCrisisVoxCardAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log("Crisis", v)

            systems.foreach { s =>
                val l = s.$.ships.%(_.damaged)

                l.foreach { u =>
                    u.faction.damaged :-= u
                    u --> u.faction.reserve
                }

                if (l.any)
                    log(v, "destroyed", l.comma, "in", s)
            }

            next

        case GainCourtCardAction(f, v @ VoxCard(_, MassUprising), lane, main, then) =>
            val next = DiscardVoxCardAction(f, v, then)

            Ask(f).group(v, "place", Ship.sof(f), "in")
                .each(1.to(6).$)(i => MassUprisingAction(f, i, next).as(systems.%(_.cluster == i).intersperse(Comma)))
                .skip(next)

        case MassUprisingAction(f, i, then) =>
            systems.%(_.cluster == i).foreach { s =>
                if (f.pool(Ship)) {
                    val u = f.reserve --> Ship

                    u --> s

                    f.log("placed", u, "in", s)
                }
            }

            then

        case FateFailAction(f, `fate`, 2, then) =>
            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(MassUprising)) --> CourtScrap

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(ImperialDefectors)).foreach { c =>
                FateDeck(fate) --> c --> game.court

                f.log("added", c, "to the court deck")
            }

            Then(then)

        case FateDoneAction(f, `fate`, 2, then) =>
            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(ImperialDefectors)) --> CourtScrap

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(MassUprising)).foreach { c =>
                FateDeck(fate) --> c --> game.court

                f.log("added", c, "to the court deck")
            }

            Then(then)

        // ADMIRAL III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(KeepTheMonopolyOnForce)

            f.progress = 0

            game.laws :+= MartialLaw

            f.log("set", game.laws.last)

            Then(then)

        case CheckGrandAmbitionsAction(f, then) if f.fates.has(fate) && f.objective.has(KeepTheMonopolyOnForce) =>
            if (f.regent) {
                val planets = systems.%!(_.gate).%(f.rulesAOE).num

                if (planets >= 9) {
                    f.grand += 1

                    f.log("fulfilled a grand ambition controlling", planets.hlb, "planets")
                }

                val ships = systems./(f.at(_).ships.num).sum

                if (f.rivals.forall(e => systems./(e.at(_).ships.num).sum < ships)) {
                    f.grand += 1

                    f.log("fulfilled a grand ambition with the most ships")
                }
            }

            Then(then)

        case FateFailAction(f, `fate`, 3, then) =>
            Then(then)

        case FateDoneAction(f, `fate`, 3, then) =>
            Then(then)

        // ...
        case _ => UnknownContinue
    }
}
