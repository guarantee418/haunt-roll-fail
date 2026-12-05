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


case object Founder extends Fate("Founder", "fate02", 1) {
    override val expansion = FounderExpansion
}


case object InspireConfidence extends Objective("f02-01b", "Inspire Confidence")

case object ParadeFleets extends GuildEffect("Parade Fleets", Fuel, 999)
case object BookOfLiberation extends Lore("f02-04", "Book of Liberation")
case object PoliticalIntrigue extends VoxEffect("Political Intrigue")


case class ParadeFleetsMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class ParadeFleetsNoShipsAction(self : Faction, then : ForcedAction) extends ForcedAction
case class CanBecomeOutlawAction(self : Faction, then : ForcedAction) extends ForcedAction


case object DistributePowerFairly extends Objective("f02-12b", "Distribute Power Fairly")
case object FounderOfTheCommonwealth extends Ability("f02-13", "Founder of the Commonwealth")
case object CommonwealthAmbition extends Law("f02-14", "Commonwealth Ambition")
case object CallForArmistice extends Edict("f02-15", "Call for Armistice", "25")
case object Armistice extends VoxEffect("Armistice")
case class CommonwealthMember(n : Int) extends Ability("f02-" + (17 + n), "Member of the Commonwealth")
case object CommonwealthMembership extends Law("f02-22", "Commonwealth Membership")
case object SpiritOfFreedom extends Lore("f02-24", "Spirit of Freedom")

case object SecureFreedomForAll extends Objective("f02-25b", "Secure Freedom for All")
case object MassCallForArmistice extends Edict("f02-26", "Mass Call for Armistice", "25")
case object FreedomFighters extends GuildEffect("Freedom Fighters", Weapon, 999)

case class CommonwealthMarkerAction(self : Faction, a : Ambition, then : ForcedAction) extends ForcedAction
case class ArmisticeOfferAction(self : Faction, then : ForcedAction) extends ForcedAction
case class ArmisticeAttachAction(self : Faction, c : VoxCard, index : Int, then : ForcedAction) extends ForcedAction
case class ArmisticeAgentsAction(self : Faction, lane : Int, then : ForcedAction) extends ForcedAction
case class ArmisticeAgentAction(self : Faction, lane : Int, to : Int, then : ForcedAction) extends ForcedAction
case class InciteRevoltMainAction(self : Faction, l : $[System], x : Cost, then : ForcedAction) extends ForcedAction with Soft
case class InciteRevoltAction(self : Faction, s : System, x : Cost, then : ForcedAction) extends ForcedAction


// Founder II and III: the Commonwealth
object Commonwealth {
    def member(f : Faction)(implicit game : Game) = game.members.has(f)

    // the systems whose Free buildings the Members use as if Loyal: not controlled by the Empire
    def privileged(implicit game : Game) = game.members.any.??(systems.%(s => Free.at(s).buildings.any).%!(Empire.rules))

    def armistice(implicit game : Game) = game.market.exists(_.exists(_.as[VoxCard]./(_.effect).has(Armistice)))

    // Spirit of Freedom: secure where tied for most agents (not zero) with Rivals who aren't Members
    def spiritTie(f : Faction, l : $[Figure])(implicit game : Game) = f.hasLore(SpiritOfFreedom) && {
        val own = l.%(_.faction == f).num
        val most = f.rivals./(e => l.%(_.faction == e).num).maxOr(0)
        own > 0 && own == most && f.rivals.%(e => l.%(_.faction == e).num == own).forall(e => member(e).not)
    }

    def disgrace(f : Faction)(implicit game : Game) {
        game.members :-= f
        game.disgraced :+= f
        f.abilities = f.abilities.%!(_.is[CommonwealthMember])

        f.log("harmed a", "Free".styled(Free), "city and lost the", "Member of the Commonwealth".hh, "title for good")
    }

    // Commonwealth Ambition law: the Members' ambition values combine; Power only for first place, no tie
    def score(ambition : Ambition)(implicit game : Game) : Boolean = {
        if (game.laws.has(CommonwealthAmbition).not || game.commonwealth.has(ambition).not || game.declared.contains(ambition).not || game.members.none)
            return false

        val markers = game.declared(ambition)
        val total = markers./(_.high).sum + markers./(_.low).sum

        val entrants : List[(Option[Faction], Int)] = (None, game.members.map(_.ambitionValue(ambition)).sum) :: factions.%!(member).map(f => (Some(f) : Option[Faction], f.ambitionValue(ambition))).toList

        val max = entrants.map(_._2).max

        log(ambition, "was the", "Commonwealth".hh, "ambition")

        if (max <= 0)
            log("No one scored", ambition)
        else
        if (entrants.count(_._2 == max) > 1)
            log("Tie for first place in", ambition, "scored nothing")
        else
        entrants.filter(_._2 == max).head._1 match {
            case None =>
                val share = total / game.members.num

                game.members.foreach { f =>
                    f.power += share

                    f.log("scored", share.power, "as a", "Member".hh, "of the winning", "Commonwealth".hh)
                }

                game.commonwealthWon = true

                factions.%(_.objective.has(DistributePowerFairly)).foreach { f =>
                    f.advance(2 * game.members.num, $("distributing power fairly"))
                }

            case Some(f) =>
                game.winners = game.winners + (ambition -> f)

                f.power += 2 * total

                f.log("scored first place", ambition, "against the", "Commonwealth".hh, "for", (2 * total).power)
        }

        true
    }
}


object FounderExpansion extends FateExpansion(Founder) {
    val deck = $(
        GuildCard("f02-02", ParadeFleets),
        BookOfLiberation,
        VoxCard("f02-05", PoliticalIntrigue),
        VoxCard("f02-06", PoliticalIntrigue),
        VoxCard("f02-07", PoliticalIntrigue),
        GuildCard("f02-08", ConstructionUnion),
        GuildCard("f02-09", ConstructionUnion),
        GuildCard("f02-10", AdminUnion),
        GuildCard("f02-11", AdminUnion),
        VoxCard("f02-16", Armistice),
        VoxCard("f02-17", Armistice),
        SpiritOfFreedom,
        GuildCard("f02-27", FreedomFighters),
    )

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // FOUNDER I
        case FateInitAction(f, `fate`, 1, then) =>
            f.objective = |(InspireConfidence)

            f.progress = game.factions.num @@ {
                case 2 => 18
                case 3 => 16
                case 4 => 14
            }

            f.log("objective was set to", f.progress.hlb)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(ParadeFleets)) --> f.loyal

            f.log("took", f.loyal.last)

            Then(then)

        case ParadeFleetsMainAction(f, then) =>
            if (f.pool(Ship))
                Ask(f).group("Place", min(2, f.pooled(Ship)).hlb, Ship.sof(f), "in")
                    .each(systems.%(Free.at(_).cities.any))(s => ShipsInSystemsAction(f, $(s, s), CanBecomeOutlawAction(f, then)).as(s))
                    .needOk
            else
                Then(ParadeFleetsNoShipsAction(f, then))

        case ParadeFleetsNoShipsAction(f, then) =>
            f.log("had no", Ship.of(f), "for", ParadeFleets)

            Then(then)

        case CanBecomeOutlawAction(f, then) =>
            Ask(f)
                .add(BecomeOutlawAction(f, then).as("Become Outlaw".hh)("Outlaw".styled(styles.title)).!(f.regent.not))
                .skip(then)

        case FateFailAction(f, `fate`, 1, then) =>
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(ConstructionUnion)) --> game.court

            f.log("added", game.court.last, "to the court deck")
            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(AdminUnion)) --> game.court

            f.log("added", game.court.last, "to the court deck")
            f.log("added", game.court.last, "to the court deck")

            Then(then)

        case FateDoneAction(f, `fate`, 1, then) =>
            FateDeck(fate) --> BookOfLiberation --> f.lores

            f.log("got", f.lores.last)

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(PoliticalIntrigue)) --> game.court

            f.log("added", game.court.last, "to the court deck")
            f.log("added", game.court.last, "to the court deck")
            f.log("added", game.court.last, "to the court deck")

            Then(then)

        // FOUNDER II
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, PoliticalIntrigue), then) =>
            val next : ForcedAction = BuryCrisisVoxCardAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log("Crisis", v)

            if (symbol != Arrow) {
                factions.zp(factions.drop(1) ++ factions.take(1)).foreach { (f, e) =>
                    if (e.pool(Agent)) {
                        e.reserve --> Agent --> f.favors

                        f.log("took", "Favor".styled(e), "from", e)
                    }
                }
            }

            if (symbol != Hex) {
                factions.zp(factions.drop(1) ++ factions.take(1)).foreach { (e, f) =>
                    if (e.pool(Agent)) {
                        e.reserve --> Agent --> f.favors

                        f.log("took", "Favor".styled(e), "from", e)
                    }
                }
            }

            next

        case GainCourtCardAction(f, v @ VoxCard(_, PoliticalIntrigue), lane, main, then) =>
            var next : ForcedAction = DiscardVoxCardAction(f, v, then)

            f.rivals.foreach { e =>
                if (e.pool(Agent)) {
                    e.reserve --> Agent --> f.favors

                    f.log("took", "Favor".styled(e), "from", e)
                }
            }

            next


        // FOUNDER II
        case FateInitAction(f, `fate`, 2, then) =>
            f.objective = |(DistributePowerFairly)

            f.progress = game.factions.num @@ {
                case 2 => 12
                case 3 => 14
                case _ => 16
            }

            f.log("objective was set to", f.progress.hlb)

            f.abilities :+= FounderOfTheCommonwealth

            f.log("gained", f.abilities.last)

            game.laws :+= CommonwealthAmbition

            f.log("set", game.laws.last)

            game.edicts :+= CallForArmistice

            f.log("added", game.edicts.last, "edict")

            factions.zipWithIndex.foreach { case (e, i) =>
                if (game.disgraced.has(e).not && game.members.has(e).not) {
                    game.members :+= e

                    e.abilities :+= CommonwealthMember(i + 1)

                    e.log("became a", "Member of the Commonwealth".hh)
                }
            }

            game.laws :+= CommonwealthMembership

            f.log("set", game.laws.last)

            Then(then)

        case CommonwealthMarkerAction(f, a, then) =>
            game.commonwealth = |(a)

            f.log("placed the", "Commonwealth".hh, "marker on", a)

            then

        case ResolveEdictAction(priority, then) if priority == CallForArmistice.priority =>
            val next = ResolveNextEdictAction(priority, then)

            if (game.members.none) {
                game.edicts = game.edicts.%!(e => e == CallForArmistice || e == MassCallForArmistice)

                log("Call for Armistice".hh, "was scrapped with no", "Members".hh)

                next
            }
            else {
                val least = game.members.%(_.power == game.members./(_.power).min)
                val founder = game.edicts.has(MassCallForArmistice).??(factions.%(_.fates.has(fate)))

                val l = least.single.$ ++ founder.%!(least.single.has)

                l.reverse.foldLeft(next : ForcedAction)((q, e) => ArmisticeOfferAction(e, q))
            }

        case ArmisticeOfferAction(f, then) =>
            val cards = FateDeck(fate).$.of[VoxCard].%(_.effect == Armistice)

            if (cards.none)
                then
            else
                Ask(f).group("Attach", cards.first, "to")
                    .each(game.market.%(_.any).%!(_.exists(_.as[VoxCard]./(_.effect).has(Armistice))))(m => ArmisticeAttachAction(f, cards.first, m.index, then).as(m.$.intersperse("|")))
                    .skip(then)

        case ArmisticeAttachAction(f, c, index, then) =>
            FateDeck(fate) --> c --> Market(index)

            f.log("attached", c, "to", Market(index).first)

            then

        case GainCourtCardAction(f, v @ VoxCard(_, Armistice), lane, main, then) =>
            (v : CourtCard) --> FateDeck(fate)

            f.log("tucked", v, "back behind", "Call for Armistice".hh)

            ArmisticeAgentsAction(f, lane, then)

        case ArmisticeAgentsAction(f, lane, then) =>
            val others = game.market.%(_.index != lane).%(_.any).%!(_.has(ImperialCouncilDecided))

            Influence(lane).$.starting./ { u => (
                if (others.none) {
                    Influence(lane).foreach(u => u --> u.faction.reserve)

                    then
                }
                else
                    Ask(f).group("Place", u, "from the", "Armistice".hh, "on")
                        .each(others)(m => ArmisticeAgentAction(f, lane, m.index, then).as(m.$.intersperse("|")))
                        .needOk
                ) : Continue
            }.|(then)

        case ArmisticeAgentAction(f, lane, to, then) =>
            val u = Influence(lane).$.first

            u --> Influence(to)

            f.log("placed", u, "on", Market(to).first)

            ArmisticeAgentsAction(f, lane, then)

        case IntermissionClearCourtAction if game.market.exists(_.exists(_.as[VoxCard]./(_.effect).has(Armistice))) =>
            game.market.foreach { m =>
                m.$.of[VoxCard].%(_.effect == Armistice).foreach { c =>
                    (c : CourtCard) --> FateDeck(fate)
                }
            }

            IntermissionClearCourtAction

        case HarmAction(f, Free, s, then) if Commonwealth.member(f) && Free.at(s).cities.any =>
            Commonwealth.disgrace(f)

            HarmAction(f, Free, s, then)

        case FateFailAction(f, `fate`, 2, then) =>
            f.abilities :-= FounderOfTheCommonwealth

            game.commonwealth = None

            f.log("scrapped", FounderOfTheCommonwealth, "and the", "Commonwealth".hh, "marker")

            FateDeck(fate) --> SpiritOfFreedom --> CourtScrap

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).use(e => e.has(ConstructionUnion) || e.has(AdminUnion))).foreach { c =>
                FateDeck(fate) --> c --> game.court

                f.log("added", c, "to the court deck")
            }

            Then(then)

        case FateDoneAction(f, `fate`, 2, then) =>
            FateDeck(fate) --> SpiritOfFreedom --> f.lores

            f.log("got", f.lores.last)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).use(e => e.has(ConstructionUnion) || e.has(AdminUnion))) --> CourtScrap

            Then(then)

        // FOUNDER III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(SecureFreedomForAll)

            f.progress = 0

            game.edicts = game.edicts.but(CallForArmistice) :+ MassCallForArmistice

            f.log("added", game.edicts.last, "edict")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(FreedomFighters)) --> f.loyal

            f.log("took", f.loyal.last)

            Then(then)

        case InciteRevoltMainAction(f, l, x, then) =>
            Ask(f).group("Incite Revolt".hl, x, "in")
                .each(l)(s => InciteRevoltAction(f, s, x, then).as(s).!(s.$.ships.damaged.%(_.faction != f).%(u => u.faction == Empire || u.faction.is[Faction]).none, "no damaged ships"))
                .cancel

        case InciteRevoltAction(f, s, x, then) =>
            f.pay(x)

            val l = s.$.ships.damaged.%(_.faction != f).%(u => u.faction == Empire || u.faction.is[Faction])

            l.foreach { u =>
                u.faction.damaged :-= u
                u --> u.faction.reserve
            }

            f.log("incited revolt in", s, "destroying", l.comma, x)

            then

        case CheckGrandAmbitionsAction(f, then) if f.fates.has(fate) && f.objective.has(SecureFreedomForAll) =>
            if (game.commonwealthWon) {
                val n = systems.%!(Empire.rules).%(s => factions.%!(Commonwealth.member).exists(_.rules(s)).not)./(s => Free.at(s).cities.num).sum

                if (n >= 3) {
                    f.grand += 1

                    f.log("fulfilled a grand ambition with", 3.hlb, "free cities")
                }

                if (n >= 7) {
                    f.grand += 1

                    f.log("fulfilled a grand ambition with", 7.hlb, "free cities")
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
