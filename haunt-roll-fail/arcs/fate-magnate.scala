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


case object Magnate extends Fate("Magnate", "fate03", 1) {
    override val expansion = MagnateExpansion
}


case object MerchantLeagueSlots extends ResourceSlot with Elementary {
    override val tradeable = true
    override val stealable = true
    def elem = "Merchant League".styled(styles.titleW)
}


case object CloseDeals extends Objective("f03-01b", "Close Deals with Rivals")

case object MerchantLeague extends GuildEffect("Merchant League", Fuel, 999) with FateCrisis
// case object MaterialCartel extends GuildEffect("Material Cartel", Material, 2)
// case object FuelCartel extends GuildEffect("Fuel Cartel", Fuel, 2)
case object WeaponCartel extends GuildEffect("Weapon Cartel", Weapon, 2)
case object RelicCartel extends GuildEffect("Relic Cartel", Relic, 2)
case object PsionicCartel extends GuildEffect("Psionic Cartel", Psionic, 2)


case class MerchantLeagueMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class MerchantLeagueAction(self : Faction, l : $[Resource], then : ForcedAction) extends ForcedAction

case class ExportMainAction(self : Faction, then : ForcedAction) extends ForcedAction with Soft
case class ExportAction(self : Faction, l : $[ResourceToken], then : ForcedAction) extends ForcedAction


case object CornerTheMarket extends Objective("f03-12b", "Corner the Market")
abstract class Monopoly(id : String, val r : Resource) extends Ability(id, r.name + " Monopoly")
case object MaterialMonopoly extends Monopoly("f03-13", Material)
case object FuelMonopoly extends Monopoly("f03-14", Fuel)
case object RelicMonopoly extends Monopoly("f03-15", Relic)
case object PsionicMonopoly extends Monopoly("f03-16", Psionic)
case object WeaponMonopoly extends Monopoly("f03-17", Weapon)
case object GainMonopolies extends Edict("f03-18", "Gain Monopolies", "20")
case object MonopolyConsent extends Law("f03-19", "Monopoly Consent")
// the new kit's Monopolies rule (19), in place of Monopoly Consent: a crisis returns the Monopoly with the fewest resources
case object MonopoliesRule extends Law("f03-19", "Monopolies")
case object MonopoliesCrisis extends Effect with FateCrisis with Elementary {
    def elem = "Monopolies".hh
}
case class MonopolyReturnAction(self : Faction, m : Monopoly, then : ForcedAction) extends ForcedAction
case object WarProfiteeringLaw extends Law("f03-20", "War Profiteering")
case object Prospectors extends GuildEffect("Prospectors", Material, 999)
case object Extortion extends VoxEffect("Extortion")

case object EscapeTheReach extends Objective("f03-25b", "Escape the Reach, Content with Your Riches")
case object ClosedEconomy extends Law("f03-26a", "Closed Economy")
case object OpenEconomy extends Law("f03-26b", "Open Economy")
case object ClosedAndOpenEconomy extends Law("f03-27", "Closed & Open Economy")

case class ExtortionAction(l : $[(Faction, Resource)], then : ForcedAction) extends ForcedAction
case class ExtortionDiscardAction(self : Faction, x : ResourceLike, then : ForcedAction) extends ForcedAction
case class ScrapMonopolyAction(self : Faction, m : Monopoly, then : ForcedAction) extends ForcedAction


object Monopolies {
    val all = $[Monopoly](MaterialMonopoly, FuelMonopoly, RelicMonopoly, PsionicMonopoly, WeaponMonopoly)

    def of(r : Resource) = all.%(_.r == r).single

    def holder(r : Resource)(implicit game : Game) = factions.%(f => f.abilities.of[Monopoly].exists(_.r == r)).single

    def held(f : Faction)(implicit game : Game) = f.abilities.of[Monopoly]

    def magnate(implicit game : Game) = factions.%(_.fates.has(Magnate)).single

    // Closed & Open Economy (Magnate III)
    def closed(implicit game : Game) = game.laws.has(ClosedAndOpenEconomy) && magnate.exists(_.regent)
    def open(implicit game : Game) = game.laws.has(ClosedAndOpenEconomy) && magnate.exists(_.regent.not)

    def retax(f : Faction, loyal : Boolean)(implicit game : Game) = open && (loyal || magnate.has(f))

    def untaxable(f : Faction, s : System)(implicit game : Game) = closed && f.regent && magnate.has(f).not && Empire.rules(s) && game.resources(s).exists(r => holder(r).has(f)).not
}


object MagnateExpansion extends FateExpansion(Magnate) {
    val deck = $(
        GuildCard("f03-02", MerchantLeague),
        GuildCard("f03-04", ElderBroker),
        GuildCard("f03-05", RelicFence),
        GuildCard("f03-06", PrisonWardens),
        GuildCard("f03-07", MaterialCartel),
        GuildCard("f03-08", FuelCartel),
        GuildCard("f03-09", WeaponCartel),
        GuildCard("f03-10", PsionicCartel),
        GuildCard("f03-11", RelicCartel),
        GuildCard("f03-22", Prospectors),
        VoxCard("f03-23", Extortion),
        VoxCard("f03-24", Extortion),
        VoxCard("f03-25", Extortion),
    )

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // MAGNATE
        case FateInitAction(f, `fate`, 1, then) =>
            f.objective = |(CloseDeals)

            f.progress = 10

            f.log("objective was set to", f.progress.hlb)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(MerchantLeague)) --> f.loyal

            f.log("took", f.loyal.last)

            game.resources.register(MerchantLeagueSlots)

            Then(then)

        case MerchantLeagueMainAction(f, then) =>
            Ask(f).group(MerchantLeague, "gains resources")
                .some(Resources.all./~(a => Resources.all./(a :: _)) ++ Resources.all./(_ :: Nil))(l =>
                    l.distinct.forall(r => Supply(r).num >= l.count(r)).?(
                        MerchantLeagueAction(f, l, then).as(l./(r => ResourceRef(r, None)))
                    )
                )
                .cancel
                .needOk

        case MerchantLeagueAction(f, l, then) =>
            l.foreach { r =>
                Supply(r).take(1) --> MerchantLeagueSlots
            }

            f.log("gained", l./(r => ResourceRef(r, None)), "for", MerchantLeague)

            then

        case ExportMainAction(f, then) =>
            Ask(f).group("Export".hl)
                .each(f.spendable.resources.combinations(3).$)(l => ExportAction(f, l.lefts, then).as(l.intersperse(Comma)))
                .cancel

        case ExportAction(f, l, then) =>
            l.foreach { r =>
                r --> Supply(r.resource)
            }

            log(DottedLine)

            f.log("exported", l.intersperse(Comma))

            if (f.objective.has(CloseDeals))
                f.advance(2, $("exporting"))

            log(DottedLine)

            NegotiateCleanUpAction(then)

        case FateCrisisAction(f, MerchantLeague, cluster, symbol, then) =>
            val l = MerchantLeagueSlots.$

            l.foreach {
                case r : ResourceToken => r --> r.supply
            }

            if (l.any)
                f.log("discarded", l.intersperse(Comma), "from", MerchantLeague)

            then

        case FateFailAction(f, `fate`, 1, then) =>
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(MaterialCartel)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(FuelCartel)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(WeaponCartel)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(RelicCartel)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(PsionicCartel)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            Then(then)


        case FateDoneAction(f, `fate`, 1, then) =>
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(ElderBroker)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(RelicFence)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(PrisonWardens)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            CourtDiscard.%(_.as[GuildCard]./(_.effect).has(MiningInterest)).foreach { c =>
                c --> game.court

                f.log("returned", c, "to the court deck")
            }

            CourtDiscard.%(_.as[GuildCard]./(_.effect).has(ShippingInterest)).foreach { c =>
                c --> game.court

                f.log("returned", c, "to the court deck")
            }

            Then(then)


        // MAGNATE II
        case FateInitAction(f, `fate`, 2, then) =>
            f.objective = |(CornerTheMarket)

            f.progress = game.updated.?(11).|(12)

            f.log("objective was set to", f.progress.hlb)

            game.edicts :+= GainMonopolies

            f.log("added", game.edicts.last, "edict")

            val consent = game.updated.?(MonopoliesRule).|(MonopolyConsent)

            game.laws :+= consent
            game.laws :+= WarProfiteeringLaw

            game.warProfiteering = true

            f.log("set", consent, "and", WarProfiteeringLaw)

            Then(then)

        case ResolveEdictAction(priority, then) if priority == GainMonopolies.priority =>
            Monopolies.all.%!(m => game.scrappedMonopolies.has(m.r)).foreach { m =>
                val total = Supply(m.r).num + ImperialTrust.$.%(_.is(m.r)).num + factions./(_.numResources(m.r)).sum

                factions.%(e => e.numResources(m.r) * 2 > total).single.foreach { e =>
                    if (Monopolies.holder(m.r).has(e).not) {
                        val from = Monopolies.holder(m.r)

                        from.foreach(_.abilities :-= m)

                        e.abilities :+= m

                        e.log("gained the", m, from./(f => $("from", f)).|($("from the supply")))

                        if (from.none && e.objective.has(CornerTheMarket))
                            e.advance(1, $("cornering the market"))
                    }
                }
            }

            ResolveNextEdictAction(priority, then)

        case FateCrisisAction(f, MonopoliesCrisis, cluster, symbol, then) =>
            val held = Monopolies.all.%(m => Monopolies.holder(m.r).any)

            if (held.any) {
                val fewest = held.%(m => Supply(m.r).num == held./(m => Supply(m.r).num).min)

                if (fewest.num > 1)
                    Ask(f).group(MonopoliesCrisis, "return a", "Monopoly".hh, "to the supply")
                        .each(fewest)(m => MonopolyReturnAction(f, m, then).as(m))
                else
                    MonopolyReturnAction(f, fewest.only, then)
            }
            else
                Then(then)

        case MonopolyReturnAction(f, m, then) =>
            Monopolies.holder(m.r).foreach { e =>
                e.abilities :-= m

                e.log("returned the", m, "to the supply")
            }

            then

        // EXTORTION
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, Extortion), then) =>
            val next : ForcedAction = DiscardCrisisVoxCardAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log("Crisis", v)

            val l = Resources.all./~(r => factions./(_.numResources(r)).max.use(m => (m > 0).??(factions.%(_.numResources(r) == m)./(f => (f, r)))))

            ExtortionAction(l, next)

        case ExtortionAction(l, then) =>
            l.starting./ { case (f, r) =>
                val next = ExtortionAction(l.drop(1), then)

                (Ask(f).group(Extortion, "discard", ResourceRef(r, None))
                    .each(f.spendable.resources.%<(_.is(r)))((x, k) => ExtortionDiscardAction(f, x, next).as(x -> k))
                    .bail(next) : Continue)
            }.|(AdjustResourcesAction(then))

        case ExtortionDiscardAction(f, x, then) =>
            x --> x.as[ResourceToken].get.resource.supply

            f.log("discarded", x, "due to", Extortion)

            then

        case GainCourtCardAction(f, v @ VoxCard(_, Extortion), lane, main, then) =>
            val next = DiscardVoxCardAction(f, v, then)

            StealResourceMainAction(f, None, $(next.as("Skip")), next)

        case FateFailAction(f, `fate`, 2, then) =>
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(Prospectors)) --> CourtScrap

            Monopolies.all.%(m => Monopolies.holder(m.r).none).foreach { m =>
                game.scrappedMonopolies :+= m.r

                log(m, "was scrapped")
            }

            $(MaterialCartel, FuelCartel, WeaponCartel, RelicCartel, PsionicCartel).foreach { e =>
                FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(e)).foreach { c =>
                    if (game.scrappedMonopolies.has(e.suit)) {
                        FateDeck(fate) --> c --> game.court

                        f.log("added", c, "to the court deck")
                    }
                    else
                        FateDeck(fate) --> c --> CourtScrap
                }
            }

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(Extortion)).foreach { c =>
                FateDeck(fate) --> c --> game.court

                f.log("added", c, "to the court deck")
            }

            Then(then)

        case FateDoneAction(f, `fate`, 2, then) =>
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(Prospectors)) --> f.loyal

            f.log("took", f.loyal.last)

            FateDeck(fate).%(c => c.as[VoxCard]./(_.effect).has(Extortion) || c.as[GuildCard]./(_.effect.in(MaterialCartel, FuelCartel, WeaponCartel, RelicCartel, PsionicCartel)).|(false)) --> CourtScrap

            CourtDiscard.%(_.as[GuildCard]./(_.effect).use(e => e.has(MiningInterest) || e.has(ShippingInterest))).foreach { c =>
                c --> game.court

                f.log("returned", c, "to the court deck")
            }

            Then(then)

        // MAGNATE III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(EscapeTheReach)

            f.progress = 0

            game.laws :+= ClosedAndOpenEconomy

            f.log("set", game.laws.last)

            log("The Reach has", f.regent.?(ClosedEconomy).|(OpenEconomy))

            Then(then)

        case CheckGrandAmbitionsAction(f, then) if f.fates.has(fate) && f.objective.has(EscapeTheReach) =>
            val l = Monopolies.held(f)

            if (l.any) {
                f.grand += 1

                f.log("fulfilled a grand ambition with a", "Monopoly".hh)
            }

            if (l.num >= 2) {
                f.grand += 1

                f.log("fulfilled a grand ambition with", l.num.hlb, "Monopolies".hh)
            }

            if (l.any)
                Ask(f).group(EscapeTheReach, "scrap a", "Monopoly".hh)
                    .each(l)(m => ScrapMonopolyAction(f, m, then).as(m))
                    .needOk
            else
                Then(then)

        case ScrapMonopolyAction(f, m, then) =>
            f.abilities :-= m

            game.scrappedMonopolies :+= m.r

            val l = f.spendable.resources.lefts.%(_.is(m.r))

            l.foreach(x => x --> ScrappedResources)

            f.log("scrapped", m, l.any.$("and", l.comma))

            AdjustResourcesAction(then)

        case FateFailAction(f, `fate`, 3, then) =>
            Then(then)

        case FateDoneAction(f, `fate`, 3, then) =>
            Then(then)

        // ...
        case _ => UnknownContinue
    }
}
