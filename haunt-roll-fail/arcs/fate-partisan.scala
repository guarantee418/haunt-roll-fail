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


case object Partisan extends Fate("Partisan", "fate06", 1) {
    override val expansion = PartisanExpansion
}


case object SowDivision extends Objective("f06-01b", "Sow Division")

case object Informants extends GuildEffect("Informants", Psionic, 999)
case object PartisanSeizing extends Ability("f06-03", "Partisan Seizing")
case object OutrageSpreads extends VoxEffect("Outrage Spreads")


case class SpyMainAction(self : Faction, cost : Cost, then : ForcedAction) extends ForcedAction with Soft
case class SpyAction(self : Faction, cost : Cost, e : Faction, d : DeckCard, then : ForcedAction) extends ForcedAction
case class SpyBackAction(self : Faction, e : Faction, d : DeckCard, then : ForcedAction) extends ForcedAction

case class PartisanSeizeAction(self : Faction, r : Resource, then : ForcedAction) extends ForcedAction


case object ShowYourLeadership extends Objective("f06-15b", "Show Your Leadership")
case object PartisanSeizingLaw extends Law("f06-16", "Partisan Seizing")
case object PeoplesHero extends Lore("f06-17", "People's Hero")
case object GuildsDecryTerror extends Edict("f06-19", "Guilds Decry Terror", "75")
case object TerrorStrike extends VoxEffect("Terror Strike")

case object FormADominantPowerBloc extends Objective("f06-24b", "Form a Dominant Power Bloc")
case object SowerOfDivision extends Lore("f06-25", "Sower of Division")

case class PeoplesHeroAction(self : Faction, r : Resource, then : ForcedAction) extends ForcedAction
case class TerrorStrikeAction(self : |[Faction], then : ForcedAction) extends ForcedAction
case class ShuffleTerrorStrikeAction(v : VoxCard, lane : Int, then : ForcedAction) extends ForcedAction
case class SowerOfDivisionAction(self : Faction, e : Faction, r : Resource, then : ForcedAction) extends ForcedAction


object Partisans {
    def heroic(f : Faction)(implicit game : Game) = f.hasLore(PeoplesHero).??(f.outraged.%(r => f.loyal.of[GuildCard].count(_.suit == r) > f.rivals./(_.loyal.of[GuildCard].count(_.suit == r)).max))
}


object PartisanExpansion extends FateExpansion(Partisan) {
    val deck = $(
        GuildCard("f06-02", Informants),
        GuildCard("f06-05", LoyalEngineers),
        GuildCard("f06-06", LoyalPilots),
        GuildCard("f06-07", LoyalMarines),
        GuildCard("f06-08", LoyalEmpaths),
        GuildCard("f06-09", LoyalKeepers),
        GuildCard("f06-10", GalacticBards),
        GuildCard("f06-11", SpacingUnion),
        GuildCard("f06-12", ArmsUnion),
        VoxCard("f06-13", OutrageSpreads),
        VoxCard("f06-14", OutrageSpreads),
        PeoplesHero,
        VoxCard("f06-20", TerrorStrike),
        VoxCard("f06-21", TerrorStrike),
        GuildCard("f06-22", SpacingUnion),
        GuildCard("f06-23", ArmsUnion),
        SowerOfDivision,
    )

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // PARTISAN I
        case FateInitAction(f, `fate`, 1, then) =>
            f.objective = |(SowDivision)

            f.progress = game.factions.num @@ {
                case 2 => 12
                case 3 => 11
                case 4 => 10
            }

            f.log("objective was set to", f.progress.hlb)

            f.abilities :+= PartisanSeizing

            f.log("gained", f.abilities.last)

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(Informants)) --> f.loyal

            f.log("took", f.loyal.last)

            Then(then)

        case PartisanSeizeAction(f, r, then) =>
            game.seized = |(f)

            f.log("seized initiative with", r)

            if (f.objective.has(SowDivision))
                f.advance(1, $("seizing initative"))

            OutrageAction(f, r, None, then)

        case SpyMainAction(f, x, then) =>
            YYSelectObjectsAction(f, f.hand)
                .withGroup(Informants, "give highest card")
                .withRule(d => d.strength > 0 && f.hand.but(d).exists(_.strength > d.strength).not)
                .withThens(d => f.rivals./(e => SpyAction(f, x, e, d, then).as("Give", d, "to", e)))
                .withExtras(CancelAction)

        case SpyAction(f, x, e, d, then) =>
            f.pay(x)

            f.used :+= Informants

            d --> e.hand

            f.log("spied on", e, "and gave the highest card")

            YYSelectObjectsAction(e, e.hand)
                .withGroup(Informants, "give back highest card")
                .withRule(d => d.strength > 0 && e.hand.but(d).exists(_.strength > d.strength).not)
                .withThen(d => SpyBackAction(e, f, d, then).as("Give", d, "to", f))("~~~")

        case SpyBackAction(f, e, d, then) =>
            d --> e.hand

            f.log("gave back the highest card")

            then

        case FateFailAction(f, `fate`, 1, then) =>
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(GalacticBards)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(SpacingUnion)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(ArmsUnion)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(OutrageSpreads)) --> game.court

            f.log("added", game.court.last, "to the court deck")
            f.log("added", game.court.last, "to the court deck")

            f.abilities :-= PartisanSeizing

            f.log("lost", PartisanSeizing)

            if (f.outraged.any) {
                f.outraged = $

                f.log("cleared all", "Outrage".hh)
            }

            Then(then)

        case FateSetupAction(f, then) if f.abilities.has(PartisanSeizing) && f.fates.has(Partisan).not =>
            f.abilities :-= PartisanSeizing

            f.log("lost", PartisanSeizing)

            if (f.outraged.any) {
                f.outraged = $

                f.log("cleared all", "Outrage".hh)
            }

            FateSetupAction(f, then)

        case FateDoneAction(f, `fate`, 1, then) =>
            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(LoyalEngineers)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(LoyalPilots)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(LoyalMarines)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(LoyalEmpaths)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(LoyalKeepers)) --> game.court

            f.log("added", game.court.last, "to the court deck")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).has(GalacticBards)) --> f.loyal

            f.log("took", f.loyal.last)

            Then(then)

        // PARTISAN II
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, OutrageSpreads), then) =>
            val next : ForcedAction = DiscardCrisisVoxCardAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then))

            log("Crisis", v)

            game.resources(System(cluster, symbol)).foldLeft(next)((q, r) => OutrageSpreadsAction(factions.first, r, q))

        case GainCourtCardAction(f, v @ VoxCard(_, OutrageSpreads), lane, main, then) =>
            val next = DiscardVoxCardAction(f, v, then)

            Ask(f).group(v)
                .each(Resources.all)(r => OutrageSpreadsAction(f, r, next).as(ResourceRef(r, None)))
                .skip(next)

        case OutrageSpreadsAction(f, r, then) =>
            val l = factions.dropWhile(_ != f) ++ factions.takeWhile(_ != f)

            l.foldLeft(then)((q, e) => OutrageAction(e, r, None, q))


        case FateInitAction(f, `fate`, 2, then) =>
            f.objective = |(ShowYourLeadership)

            f.progress = game.factions.num @@ {
                case 2 => 18
                case 3 => 14
                case _ => 12
            }

            f.log("objective was set to", f.progress.hlb)

            f.abilities :-= PartisanSeizing

            game.laws :+= PartisanSeizingLaw

            f.log("set", game.laws.last)

            FateDeck(fate) --> PeoplesHero --> f.lores

            f.log("got", f.lores.last)

            Then(then)

        case CheckSeizeAction(f, then) if f.objective.has(ShowYourLeadership) && factions.starting.has(f) && f.used.has(ShowYourLeadership).not =>
            f.used :+= ShowYourLeadership

            f.advance(1, $("playing a card with the initiative"))

            CheckSeizeAction(f, then)

        case PeoplesHeroAction(f, r, then) =>
            f.outraged :-= r

            f.log("cleared", r, "outrage with", PeoplesHero)

            if (f.objective.has(ShowYourLeadership))
                f.advance(f.loyal.of[GuildCard].num, $("burnishing the image"))

            then

        // GUILDS DECRY TERROR
        case ResolveEdictAction(priority, then) if priority == GuildsDecryTerror.priority =>
            val next = ResolveNextEdictAction(priority, then)

            val inCourt = game.market.exists(_.exists(_.as[VoxCard]./(_.effect).has(DiplomaticFiasco)))

            game.court.$.of[VoxCard].%(_.effect == DiplomaticFiasco).starting.%(_ => inCourt.not).foreach { c =>
                val lane = (Market(0).num <= 1).?(0).|(game.market.%(_.index > 0).%(_.num == 1).starting./(_.index).|(0))

                game.court --> c --> Market(lane)

                log(GuildsDecryTerror, "attached", c, "to", Market(lane).first)

                if (game.council.has(ImperialCouncilDecided)) {
                    game.council --> ImperialCouncilDecided --> game.sidedeck

                    game.sidedeck --> ImperialCouncilInSession --> game.council

                    game.council.$.dropLast --> game.council

                    game.decided = None

                    log("Imperial Council".hh, "went in session")
                }
            }

            next

        // TERROR STRIKE
        case CourtCrisesPerformAction(cluster, symbol, lane, skip, main, v @ VoxCard(_, TerrorStrike), then) =>
            log("Crisis", v)

            TerrorStrikeAction(None, ShuffleTerrorStrikeAction(v, lane, CourtCrisesContinueAction(cluster, symbol, lane, skip + main.??(1), then)))

        case ShuffleTerrorStrikeAction(v, lane, then) =>
            (v : CourtCard) --> game.court

            log(v, "was shuffled into the court deck")

            ShuffleCourtDeckAction(then)

        case GainCourtCardAction(f, v @ VoxCard(_, TerrorStrike), lane, main, then) =>
            TerrorStrikeAction(|(f), ShuffleTerrorStrikeAction(v, lane, then))

        case TerrorStrikeAction(f, then) =>
            val outrage = factions./~(_.outraged).distinct

            systems.%!(_.gate).%(s => game.resources(s).exists(outrage.has)).foreach { s =>
                val l = s.$.%(_.damaged).%(u => f.forall(_ != u.faction))

                l.foreach { u =>
                    u.faction.damaged :-= u
                    u --> u.faction.reserve
                }

                if (l.any)
                    log(TerrorStrike, "destroyed", l.comma, "in", s)
            }

            then

        case FateFailAction(f, `fate`, 2, then) =>
            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(TerrorStrike)) --> CourtScrap

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).use(e => e.has(SpacingUnion) || e.has(ArmsUnion))).foreach { c =>
                FateDeck(fate) --> c --> game.court

                f.log("added", c, "to the court deck")
            }

            Then(then)

        case FateDoneAction(f, `fate`, 2, then) =>
            game.edicts :+= GuildsDecryTerror

            f.log("added", game.edicts.last, "edict")

            FateDeck(fate).%(_.as[GuildCard]./(_.effect).use(e => e.has(SpacingUnion) || e.has(ArmsUnion))) --> CourtScrap

            FateDeck(fate).%(_.as[VoxCard]./(_.effect).has(TerrorStrike)).foreach { c =>
                FateDeck(fate) --> c --> game.court

                f.log("added", c, "to the court deck")
            }

            Then(then)

        // PARTISAN III
        case FateInitAction(f, `fate`, 3, then) =>
            f.objective = |(FormADominantPowerBloc)

            f.progress = 0

            FateDeck(fate) --> SowerOfDivision --> f.lores

            f.log("got", f.lores.last)

            Then(then)

        case TransferInitiativeAction(f) if f.hasLore(SowerOfDivision) && game.seized.none && factions.starting.has(f).not && f.used.has(SowerOfDivision).not =>
            f.used :+= SowerOfDivision

            Ask(f).group(SowerOfDivision, "place an agent on an", "Outrage".hh, "slot of")
                .some(f.rivals)(e => Resources.all.%!(e.outraged.has)./(r => SowerOfDivisionAction(f, e, r, TransferInitiativeAction(f)).as(e, ResourceRef(r, None))))
                .skip(TransferInitiativeAction(f))

        case SowerOfDivisionAction(f, e, r, then) =>
            e.outraged :+= r

            f.log("placed an agent on the", r, "outrage slot of", e, "with", SowerOfDivision)

            then

        case CheckGrandAmbitionsAction(f, then) if f.fates.has(fate) && f.objective.has(FormADominantPowerBloc) =>
            if (f.loyal.of[GuildCard].num > f.rivals./(_.loyal.of[GuildCard].num).max) {
                f.grand += 1

                f.log("fulfilled a grand ambition with the most", "Guild cards".hh)
            }

            if (factions.starting.has(f)) {
                f.grand += 1

                f.log("fulfilled a grand ambition with the initiative")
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
