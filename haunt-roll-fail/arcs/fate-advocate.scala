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


case object Advocate extends Fate("Advocate", "fate04", 1) {
    override val expansion = AdvocateExpansion
}


case object ProveYourselfToOverseers extends Objective("f04-01b", "Prove Yourself to the Overseers")

case object GuildInvestigators extends GuildEffect("Guild Investigators", Psionic, 999)
case object GuildOverseers extends GuildEffect("Guild Overseers", Relic, 999)
case object GuildStruggle extends VoxEffect("Guild Struggle")

case class RecoverMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class RecoverAction(self : Faction, cost : Cost, index : Int, then : ForcedAction) extends ForcedAction

case class GuildOverseersMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class GuildOverseersMoreAction(self : Faction, then : ForcedAction) extends ForcedAction
case class GuildOverseersAction(self : Faction, c : GuildCard, shuffle : Boolean, then : ForcedAction) extends ForcedAction

case class GiveAwayGuildCardAction(self : Faction, e : Faction, l : $[GuildCard], then : ForcedAction) extends ForcedAction


case object ConnectWithTheGuilds extends Objective("f04-12b", "Connect with the Guilds")
case object AdvocatesDemand extends Edict("f04-13", "Advocate's Demand", "45")
case object GuildNegotiations extends Law("f04-14", "Guild Negotiations")
case object GuildFair extends VoxEffect("Guild Fair")
abstract class Guildmasters(val r : Resource, val a : Ambition) extends GuildEffect(r.name + " Guildmasters", r, 3)
case object MaterialGuildmasters extends Guildmasters(Material, Tycoon)
case object FuelGuildmasters extends Guildmasters(Fuel, Tycoon)
case object WeaponGuildmasters extends Guildmasters(Weapon, Warlord)
case object RelicGuildmasters extends Guildmasters(Relic, Keeper)
case object PsionicGuildmasters extends Guildmasters(Psionic, Empath)
case object GuildsWithdraw extends VoxEffect("Guilds Withdraw")

case object ConsolidateGuildSupremacy extends Objective("f04-23b", "Consolidate Guild Supremacy")
case object GuildLoyalty extends Lore("f04-24", "Guild Loyalty")
case object GuildmastersHook extends Effect
case object GuildSupremacy extends Law("f04-25", "Guild Supremacy")

case class AdvocatesDemandAction(self : Faction, e : Faction, c : GuildCard, then : ForcedAction) extends ForcedAction
case class DemandGiveCardAction(self : Faction, e : Faction, c : GuildCard, then : ForcedAction) extends ForcedAction
case class DemandGiveFavorAction(self : Faction, e : Faction, then : ForcedAction) extends ForcedAction
case class GuildFairSecureAction(l : $[Faction], then : ForcedAction) extends ForcedAction
case class GuildFairReturnAction(self : Faction, then : ForcedAction) extends ForcedAction
case class GuildmastersAction(self : Faction, a : Ambition, used : $[Effect], then : ForcedAction) extends ForcedAction
case class GuildsWithdrawAction(l : $[Faction], then : ForcedAction) extends ForcedAction
case class BuryOwnGuildCardAction(self : Faction, c : GuildCard, then : ForcedAction) extends ForcedAction


object Guilds {
    def suits(f : Faction)(implicit game : Game) = f.loyal.of[GuildCard]./(_.suit).distinct

    def secureable(f : Faction)(implicit game : Game) = game.market.%(_.$.starting.exists(_.is[GuildCard])).%(m => Influence(m.index).$.use(l => l.%(_.faction == f).num > f.rivals./(e => l.%(_.faction == e).num).max))
}


object AdvocateExpansion extends FateExpansion(Advocate) {
    val deck = $(
        GuildCard("f04-02", GuildInvestigators),
        GuildCard("f04-03", GuildOverseers),
        GuildCard("f04-05", MaterialLiaisons),
        GuildCard("f04-06", FuelLiaisons),
        GuildCard("f04-07", WeaponLiaisons),
        GuildCard("f04-08", RelicLiaisons),
        GuildCard("f04-09", PsionicLiaisons),
        VoxCard("f04-10", DiplomaticFiasco),
        VoxCard("f04-11", GuildStruggle),
        VoxCard("f04-16", GuildFair),
        GuildCard("f04-17", MaterialGuildmasters),
        GuildCard("f04-18", FuelGuildmasters),
        GuildCard("f04-19", WeaponGuildmasters),
        GuildCard("f04-20", RelicGuildmasters),
        GuildCard("f04-21", PsionicGuildmasters),
        VoxCard("f04-22", GuildsWithdraw),
        GuildLoyalty,
    )

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // ADVOCATE I
        case FateInitAction(f, `fate`, 1, then) =>
            f.objective = |(ProveYourselfToOverseers)

            f.progress = 18

            f.log("objective was set to", f.progress.hlb)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(GuildInvestigators)) --> f.loyal

            f.log("took", f.loyal.last)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(GuildOverseers)) --> f.loyal

            f.log("took", f.loyal.last)

            Then(then)

        case RecoverMainAction(f, x, then) =>
            Ask(f).group("Recover", CourtDiscard.$.of[GuildCard].last)
                .each(game.market) { m =>
                    RecoverAction(f, x, m.index, then).as(m.$)
                        .!(Influence(m.index).any, "agents")
                        .!(m.num > 1, "already attached")
                }
                .cancel
                .needOk

        case RecoverAction(f, x, n, then) =>
            f.pay(x)

            (CourtDiscard.$.of[GuildCard].last : CourtCard) --> Market(n)

            f.log("recovered", Market(n).last, "to", Market(n).first)

            if (f.objective.has(ProveYourselfToOverseers))
                if (f.hasGuild(GuildOverseers))
                    f.advance(2, $("recovering"))

            then

        case FateFailAction(f, `fate`, 1, then) =>
            f.loyal.%(_.as[GuildCard]./(_.effect).has(GuildOverseers)).foreach { c =>
                c --> game.court

                f.log("added", c, "to the court deck")
            }

            def guildSuit(e : Faction, r : Resource) = e.loyal./~(_.as[GuildCard]./(_.suit)).count(r)

            if (guildSuit(f, Material) > f.rivals./(guildSuit(_, Material)).max) {
                FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(MaterialLiaisons)) --> game.court

                f.log("added", game.court.last, "to the court deck")
            }

            if (guildSuit(f, Fuel) > f.rivals./(guildSuit(_, Fuel)).max) {
                FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(FuelLiaisons)) --> game.court

                f.log("added", game.court.last, "to the court deck")
            }

            if (guildSuit(f, Weapon) > f.rivals./(guildSuit(_, Weapon)).max) {
                FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(WeaponLiaisons)) --> game.court

                f.log("added", game.court.last, "to the court deck")
            }

            if (guildSuit(f, Relic) > f.rivals./(guildSuit(_, Relic)).max) {
                FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(RelicLiaisons)) --> game.court

                f.log("added", game.court.last, "to the court deck")
            }

            if (guildSuit(f, Psionic) > f.rivals./(guildSuit(_, Psionic)).max) {
                FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(PsionicLiaisons)) --> game.court

                f.log("added", game.court.last, "to the court deck")
            }

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(GuildStruggle)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            Then(then)

        case FateDoneAction(f, `fate`, 1, then) =>
            f.loyal.%(_.as[GuildCard]./(_.effect).has(GuildOverseers)).foreach { c =>
                c --> game.court

                f.log("added", c, "to the court deck")
            }

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(MaterialLiaisons)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(FuelLiaisons)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(WeaponLiaisons)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(RelicLiaisons)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(PsionicLiaisons)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(DiplomaticFiasco)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            Then(then)

        case GainCourtCardAction(f, c @ GuildCard(_, GuildOverseers), lane, main, then) =>
            (c : CourtCard) --> f.loyal

            f.recalculateSlots()

            GuildOverseersMainAction(f, then)

        case GuildOverseersMainAction(f, then) =>
            YYSelectObjectsAction(f, CourtDiscard.$)
                .withGroup(GuildOverseers)
                .withRule(_.is[GuildCard])
                .withThen(c => GuildOverseersAction(f, c.as[GuildCard].get, false, then).as("Take", c))("Take")
                .withExtras(GuildOverseersMoreAction(f, then).as("Search Court Deck")(" "))

        case GuildOverseersMoreAction(f, then) =>
            YYSelectObjectsAction(f, CourtDeck.$ ++ CourtDiscard.$)
                .withGroup(GuildOverseers)
                .withBreak({
                    case 0 => Empty
                    case _ => HorizontalBreak ~ "Discard" ~ HorizontalBreak
                })
                .withSplit($(CourtDeck.$.num))
                .withRule(_.is[GuildCard])
                .withThen(c => GuildOverseersAction(f, c.as[GuildCard].get, false, then).as("Take", c))("Take")
                .withExtra((CourtDeck.$ ++ CourtDiscard.$).of[GuildCard].none.$(then.as("Skip")) ++ $(HiddenOkAction))

        case GuildOverseersAction(f, c, shuffle, then) =>
            (c : CourtCard) --> f.loyal

            f.log("took", c, "with", GuildOverseers)

            f.recalculateSlots()

            if (shuffle)
                ShuffleCourtDeckAction(then)
            else
                then

        // ADVOCATE II
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, GuildStruggle), then) =>
            val next : ForcedAction = BuryCrisisVoxCardAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log("Crisis", v)

            factions.foldLeft(next)((q, f) => f.loyal.of[GuildCard].%(_.keys < 999).some./(l => GiveAwayGuildCardAction(f, (factions ++ factions).dropWhile(_ != f).drop(1).first, l, q)).|(q))

        case GiveAwayGuildCardAction(f, e, l, then) =>
            YYSelectObjectsAction(f, l)
                .withGroup("Give", e, "card due to", GuildStruggle)
                .withThen(c => GiveGuildCardAction(f, e, c, then).as("Give", c, "to", e))("Give to", e)

        case GainCourtCardAction(f, v @ VoxCard(_, GuildStruggle), lane, main, then) =>
            var next : ForcedAction = ShuffleCourtDiscardAction(BuryVoxCardAction(f, v, then))

            StealGuildCardMainAction(f, $(next.as("Skip")), next)


        case FateInitAction(f, `fate`, 2, then) =>
            f.objective = |(ConnectWithTheGuilds)

            f.progress = 12

            f.log("objective was set to", f.progress.hlb)

            game.edicts :+= AdvocatesDemand

            f.log("added", game.edicts.last, "edict")

            game.laws :+= GuildNegotiations

            f.log("set", game.laws.last)

            Then(then)

        case ResolveEdictAction(priority, then) if priority == AdvocatesDemand.priority =>
            val next = ResolveNextEdictAction(priority, then)

            factions.%(_.fates.has(fate)).single./ { f =>
                val l = f.rivals./~(e => e.loyal.of[GuildCard].%!(c => Guilds.suits(f).has(c.suit))./(c => (e, c)))

                (Ask(f).group(AdvocatesDemand)
                    .each(l)((e, c) => AdvocatesDemandAction(f, e, c, next).as(c, "from", e))
                    .skip(next) : Continue)
            }.|{
                game.edicts :-= AdvocatesDemand

                log(AdvocatesDemand, "was scrapped")

                next
            }

        case AdvocatesDemandAction(f, e, c, then) =>
            f.log("demanded", c, "from", e)

            if (c.keys >= 999 && e.pool(Agent).not) {
                e.log("could give neither the protected card nor a", "Favor".styled(e))

                then
            }
            else
            Ask(e).group(AdvocatesDemand)
                .add(DemandGiveCardAction(f, e, c, then).as("Give", c, "to", f, "and take a", "Favor".styled(f)).!(c.keys >= 999, "protected"))
                .add(DemandGiveFavorAction(f, e, then).as("Give a", "Favor".styled(e), "to", f).!(e.pool(Agent).not, "no agents"))
                .needOk

        case DemandGiveCardAction(f, e, c, then) =>
            e.loyal --> c --> f.loyal

            e.log("gave", c, "to", f)

            if (f.pool(Agent)) {
                f.reserve --> Agent --> e.favors

                e.log("took", "Favor".styled(f), "from", f)
            }

            GiveCourtCardAction(f, c, e, then)

        case DemandGiveFavorAction(f, e, then) =>
            e.reserve --> Agent --> f.favors

            f.log("took", "Favor".styled(e), "from", e)

            then

        // GUILD FAIR
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, GuildFair), then) =>
            val next : ForcedAction = BuryCrisisVoxCardAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log("Crisis", v)

            GuildFairSecureAction(factions, next)

        case GuildFairSecureAction(l, then) =>
            l.%(Guilds.secureable(_).any).starting./(f => SecureAction(f, NoCost, Guilds.secureable(f).first.index, |(GuildFair), GuildFairSecureAction(l, then)) : ForcedAction).|(then)

        case GainCourtCardAction(f, v @ VoxCard(_, GuildFair), lane, main, then) =>
            GuildFairReturnAction(f, BuryVoxCardAction(f, v, then))

        case GuildFairReturnAction(f, then) =>
            game.market.%(_.$.starting.exists(_.is[GuildCard])).foreach { m =>
                Influence(m.index).$.%(_.faction != f).some.foreach { l =>
                    l.foreach(u => u --> u.faction.reserve)

                    f.log("returned", l.comma, "from", m.first)
                }
            }

            GuildFairSecureAction($(f), then)

        // GUILDMASTERS
        case GuildmastersAction(f, a, used, then) =>
            val effects = f.loyal.of[GuildCard]./(_.effect).collect { case g : Guildmasters if g.a == a && used.has(g).not => g }

            effects.starting./ { g =>
                val next = GuildmastersAction(f, a, used :+ g, then)

                (Ask(f).group(g.name.hh, "steal a", g.r, "Guild card")
                    .some(f.rivals)(e => e.loyal.of[GuildCard].%(_.suit == g.r)./(c => StealGuildCardAction(f, e, c, next).as(c, "from", e)
                        .!(c.keys >= 999, "protected")
                        .!(e.loyal.but(c).exists(_.as[GuildCard].?(_.effect == SwornGuardians)), SwornGuardians.name)))
                    .skip(next) : Continue)
            }.|(then)

        // GUILDS WITHDRAW
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, GuildsWithdraw), then) =>
            val next : ForcedAction = BuryCrisisVoxCardAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log("Crisis", v)

            if (symbol == Hex || symbol == Arrow)
                GuildsWithdrawAction(factions, next)
            else
                next

        case GainCourtCardAction(f, v @ VoxCard(_, GuildsWithdraw), lane, main, then) =>
            GuildsWithdrawAction(f.rivals, BuryVoxCardAction(f, v, then))

        case GuildsWithdrawAction(l, then) =>
            l.starting./ { f =>
                val next = GuildsWithdrawAction(l.drop(1), then)

                f.loyal.of[GuildCard].some./(cards =>
                    Ask(f).group(GuildsWithdraw, "bury a", "Guild card".hh)
                        .each(cards)(c => BuryOwnGuildCardAction(f, c, next).as(c))
                        .needOk : Continue
                ).|(next)
            }.|(then)

        case BuryOwnGuildCardAction(f, c, then) =>
            f.loyal --> c --> game.court

            f.recalculateSlots()

            f.log("buried", c)

            then

        case FateFailAction(f, `fate`, 2, then) =>
            FateDeck(fate).%(c => c.as[VoxCard]./(_.effect).has(GuildFair) || c.as[GuildCard]./(_.effect.is[Guildmasters]).|(false)) --> CourtScrap

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(GuildsWithdraw)).foreach { c =>
                FateDeck(fate) --> c --> game.court

                f.log("added", c, "to the court deck")
            }

            game.edicts :-= AdvocatesDemand

            f.log("scrapped", AdvocatesDemand)

            Then(then)

        case FateDoneAction(f, `fate`, 2, then) =>
            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(GuildsWithdraw)) --> CourtScrap

            FateDeck(fate).%(c => c.as[VoxCard]./(_.effect).has(GuildFair) || c.as[GuildCard]./(_.effect.is[Guildmasters]).|(false)).foreach { c =>
                FateDeck(fate) --> c --> game.court

                f.log("added", c, "to the court deck")
            }

            Then(then)

        // ADVOCATE III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(ConsolidateGuildSupremacy)

            f.progress = 0

            FateDeck(fate) --> GuildLoyalty --> f.lores

            f.log("got", f.lores.last)

            game.laws :+= GuildSupremacy

            f.log("set", game.laws.last)

            Then(then)

        case CheckGrandAmbitionsAction(f, then) if f.fates.has(fate) && f.objective.has(ConsolidateGuildSupremacy) =>
            if (Guilds.suits(f).num > game.chapter) {
                f.grand += 1

                f.log("fulfilled a grand ambition with", Guilds.suits(f).num.hlb, "suits of", "Guild cards".hh)
            }

            val court = game.market./~(_.$)

            if (court.of[GuildCard].num * 2 > court.num) {
                f.grand += 1

                f.log("fulfilled a grand ambition with", "Guild cards".hh, "making up most of the court")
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
